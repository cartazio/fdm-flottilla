{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}
-- Provisional Klipper-dialect frontend. No device IO or physical execution.
-- Author: Carter Schonwald
module Fleetholm.GCode.Interpret
    ( GCode, Session, Mode (..), Snapshot (..), initial, snapshot, run
    , interpretLine, interpretText, interpretBlock, lower
    ) where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT, runExceptT, throwE)
import Control.Monad.Trans.State.Strict (StateT, get, put, runStateT)
import Control.Monad.Trans.Writer.Strict (Writer, runWriter, tell)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Text qualified as T
import Data.Void (Void)
import Fleetholm.Diagnostic
import Fleetholm.GCode.Syntax
import Fleetholm.IR qualified as IR
import Text.Read (readMaybe)

data Mode = Absolute | Relative deriving (Eq, Show)
data Session = Session
    { current :: !IR.Position, base :: !(IR.XYZE Double), mode :: !Mode
    , absoluteExtrusionAllowed :: !Bool, modalSpeed :: !Double
    , feedFactor :: !Double, extrusionFactor :: !Double
    } deriving (Eq, Show)

data Snapshot = Snapshot
    { machinePosition :: !(IR.XYZE Double), logicalPosition :: !(IR.XYZE Double)
    , basePosition :: !(IR.XYZE Double), coordinateMode :: !Mode
    , absoluteExtrusion :: !Bool, feedMillimetersPerSecond :: !Double
    , feedOverride :: !Double, extrusionOverride :: !Double
    } deriving (Eq, Show)

initial :: Session
initial = Session IR.origin (pure 0) Absolute True 25 (1 / 60) 1

snapshot :: Session -> Snapshot
snapshot s = Snapshot (IR.coordinates (current s)) logical (base s) (mode s)
    (absoluteExtrusionAllowed s) (modalSpeed s) (feedFactor s * 60) (extrusionFactor s)
  where
    IR.XYZE x y z e = (-) <$> IR.coordinates (current s) <*> base s
    logical = IR.XYZE x y z (e / extrusionFactor s)

-- A run is a tentative frontend computation. On failure it returns diagnostics
-- without a new session or IR. The caller retains the previous session.
-- Call run per command for incremental acceptance, or per block for an atomic
-- frontend expansion. This cannot roll back already submitted device work.
newtype GCode a = GCode
    (StateT Session (ExceptT (NonEmpty Diagnostic) (Writer (Seq Diagnostic))) a)
    deriving newtype (Functor, Applicative, Monad)

run :: Session -> GCode a -> Report (a, Session)
run initialState (GCode action) =
    let (result, warnings) = runWriter (runExceptT (runStateT action initialState))
    in Report (toList warnings) result

consume :: Validate a -> GCode a
consume validation = GCode $ do
    let Report warnings result = runValidation validation
    lift (lift (tell (Seq.fromList warnings)))
    either (lift . throwE) pure result

interpretLine :: Source -> Text -> GCode (IR.Program Void)
interpretLine source' input = consume (parseLine source' input) >>= interpretBlock . Block

interpretText :: FilePath -> Text -> GCode (IR.Program Void)
interpretText name input = consume (parseBlockV name input) >>= interpretBlock

interpretBlock :: Block -> GCode (IR.Program Void)
interpretBlock (Block commands) = mconcat <$> traverse interpretCommand commands

-- G-code is an extension payload in a shared IR. Native moves update the
-- frontend's current position but leave its modal feed and origin unchanged.
lower :: IR.Program Block -> GCode (IR.Program Void)
lower (IR.Program nodes) = mconcat <$> traverse lowerNode nodes
  where
    lowerNode (Located span' node) = case node of
        IR.Embedded block -> interpretBlock block
        IR.Move motion -> do
            s <- GCode get
            commit span' s {current = IR.target motion}
            pure (one span' (IR.Move motion))
        IR.Dwell d -> pure (one span' (IR.Dwell d))
        IR.Barrier -> pure (one span' IR.Barrier)

one :: Span -> IR.Node Void -> IR.Program Void
one span' node = IR.Program [Located span' node]

-- These constructors describe the consumed language's commands. They do not
-- reify Haskell control flow or runtime operations into a free language.
data Instruction
    = Linear !(IR.XYZE (Maybe Double)) !(Maybe Double)
    | Origin !(IR.XYZE (Maybe Double))
    | CoordinateMode !Mode | AllowAbsoluteExtrusion !Bool
    | FeedOverride !Double | ExtrusionOverride !Double
    | Millimeters | Pause !Double | Synchronize

interpretCommand :: Command -> GCode (IR.Program Void)
interpretCommand command = do
    instruction <- consume (decode command)
    s <- GCode get
    let span' = commandSpan command
        change new = commit span' new >> pure mempty
    case instruction of
        Linear words' feed -> do
            let IR.XYZE x y z e = words'
                scaled = IR.XYZE x y z ((extrusionFactor s *) <$> e)
                relative = IR.XYZE (mode s == Relative) (mode s == Relative)
                    (mode s == Relative) (mode s == Relative || not (absoluteExtrusionAllowed s))
                coordinate old offset isRelative value = case value of
                    Nothing -> old
                    Just v -> v + if isRelative then old else offset
                newCoordinates = coordinate <$> IR.coordinates (current s) <*> base s
                    <*> relative <*> scaled
                newSpeed = maybe (modalSpeed s) (* feedFactor s) feed
            target' <- required span' "numeric-overflow" "position is not finite" (IR.position newCoordinates)
            speed' <- required span' "invalid-feed" "effective feed must be finite and positive" (IR.feedRate newSpeed)
            commit span' s {current = target', modalSpeed = newSpeed}
            pure (one span' (IR.Move (IR.Motion target' speed')))
        Origin words' -> do
            let IR.XYZE x y z e = words'
                scaled = IR.XYZE x y z ((extrusionFactor s *) <$> e)
                setOrigin old pos value = maybe old (pos -) value
                newBase = if all (== Nothing) words'
                    then IR.coordinates (current s)
                    else setOrigin <$> base s <*> IR.coordinates (current s) <*> scaled
            change s {base = newBase}
        CoordinateMode newMode -> change s {mode = newMode}
        AllowAbsoluteExtrusion allowed -> change s {absoluteExtrusionAllowed = allowed}
        FeedOverride percent ->
            let factor = percent / (60 * 100)
            in change s {feedFactor = factor, modalSpeed = (modalSpeed s / feedFactor s) * factor}
        ExtrusionOverride percent ->
            let factor = percent / 100
                IR.XYZE _ _ _ e = IR.coordinates (current s)
                IR.XYZE bx by bz be = base s
                logicalE = (e - be) / extrusionFactor s
            in change s {extrusionFactor = factor, base = IR.XYZE bx by bz (e - logicalE * factor)}
        Millimeters -> pure mempty
        Pause milliseconds -> do
            delay <- required span' "invalid-duration" "dwell must be finite and nonnegative"
                (IR.duration (milliseconds / 1000))
            pure (one span' (IR.Dwell delay))
        Synchronize -> pure (one span' IR.Barrier)

required :: Span -> Text -> Text -> Maybe a -> GCode a
required span' code message = consume . maybe (failure span' code message) pure

commit :: Span -> Session -> GCode ()
commit span' s
    | all finite (base s) && all finite (logicalPosition (snapshot s))
      && all (\v -> finite v && v > 0) [modalSpeed s, feedFactor s, extrusionFactor s] = GCode (put s)
    | otherwise = consume (failure span' "numeric-overflow" "modal arithmetic produced an invalid value")

decode :: Command -> Validate Instruction
decode command = case commandName command of
    "G0" -> moving
    "G1" -> moving
    "G90" -> checked [] (pure (CoordinateMode Absolute))
    "G91" -> checked [] (pure (CoordinateMode Relative))
    "M82" -> checked [] (pure (AllowAbsoluteExtrusion True))
    "M83" -> checked [] (pure (AllowAbsoluteExtrusion False))
    "G92" -> checked ["X","Y","Z","E"] (Origin <$> axes)
    "G20" -> failure span' "unsupported-units" "the Klipper dialect rejects inch mode (G20)"
    "G21" -> checked [] (pure Millimeters)
    "M220" -> checked ["S"] (FeedOverride <$> withDefault 100 "S" positive)
    "M221" -> checked ["S"] (ExtrusionOverride <$> withDefault 100 "S" positive)
    "G4" -> checked ["P"] (Pause <$> withDefault 0 "P" nonnegative)
    "M400" -> checked [] (pure Synchronize)
    name -> failure span' "unsupported-command" (name <> " is outside this Klipper-dialect slice")
  where
    span' = commandSpan command
    positive = (> 0)
    nonnegative = (>= 0)
    moving = checked ["X","Y","Z","E","F"] (Linear <$> axes <*> number "F" positive)
    axes = IR.XYZE <$> number "X" (const True) <*> number "Y" (const True)
        <*> number "Z" (const True) <*> number "E" (const True)
    withDefault fallback name predicate = maybe fallback id <$> number name predicate
    number name predicate = case reverse [p | p <- parameters command, parameterName p == name] of
        [] -> pure Nothing
        p : _ -> case decimal (parameterValue p) of
            Just value | finite value && predicate value -> pure (Just value)
            _ -> failure (parameterSpan p) "invalid-number"
                (name <> " has an invalid numeric value or range")
    checked allowed action = unused allowed *> action
    unused allowed = foldr (*>) (pure ())
        [warning (parameterSpan p) "unused-word" (parameterName p <> " is ignored by this command")
        | p <- parameters command, parameterName p `notElem` allowed]

finite :: Double -> Bool
finite x = not (isNaN x || isInfinite x)

-- Traditional Klipper tokenization splits at letters, including E; this
-- intentionally does not reinterpret an E word as a numeric exponent.
decimal :: Text -> Maybe Double
decimal raw =
    let text = T.unpack (T.strip raw)
        (sign, body) = case text of
            '+' : rest -> ("", rest)
            '-' : rest -> ("-", rest)
            _ -> ("", text)
        digits c = c >= '0' && c <= '9'
        valid = not (null body) && any digits body && all (\c -> digits c || c == '.') body
            && length (filter (== '.') body) <= 1
        leading = case body of '.' : _ -> '0' : body; _ -> body
        trailing = case reverse leading of '.' : _ -> leading ++ "0"; _ -> leading
    in if valid then readMaybe (sign ++ trailing) else Nothing
