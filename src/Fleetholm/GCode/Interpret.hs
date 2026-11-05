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
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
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
-- The adapter's modal state is separate from its named-save environment.
-- Saved values are finite records, not recursively captured interpreter sessions.
data Modal = Modal
    { current :: !IR.Position, base :: !(IR.XYZE Double), mode :: !Mode
    , absoluteExtrusionAllowed :: !Bool, modalSpeed :: !Double
    , feedFactor :: !Double, extrusionFactor :: !Double
    , homing :: !(IR.XYZE Double)
    } deriving (Eq, Show)
data Session = Session { modal :: !Modal, savedStates :: !(Map Text Modal) }
    deriving (Eq, Show)

data Snapshot = Snapshot
    { machinePosition :: !(IR.XYZE Double), logicalPosition :: !(IR.XYZE Double)
    , basePosition :: !(IR.XYZE Double), coordinateMode :: !Mode
    , absoluteExtrusion :: !Bool, feedMillimetersPerSecond :: !Double
    , feedOverride :: !Double, extrusionOverride :: !Double
    , homingPosition :: !(IR.XYZE Double)
    } deriving (Eq, Show)

initial :: Session
initial = Session (Modal IR.origin (pure 0) Absolute True 25 (1 / 60) 1 (pure 0)) Map.empty

snapshot :: Session -> Snapshot
snapshot session = Snapshot (IR.coordinates (current s)) logical (base s) (mode s)
    (absoluteExtrusionAllowed s) (modalSpeed s) (feedFactor s * 60) (extrusionFactor s) (homing s)
  where
    s = modal session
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
            commit span' s {modal = (modal s) {current = IR.target motion}}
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
    | SaveState !Text | RestoreState !Text !Reposition
    | Offset !(IR.XYZE OffsetChange) !Reposition
    | Millimeters | Pause !Double | Synchronize

data Reposition = Stay | Reposition !(Maybe Double)
data OffsetChange = KeepOffset | SetOffset !Double | AdjustOffset !Double

interpretCommand :: Command -> GCode (IR.Program Void)
interpretCommand command = do
    instruction <- consume (decode command)
    session <- GCode get
    let span' = commandSpan command
        s = modal session
        change new = commit span' session {modal = new} >> pure mempty
        moveTo proposed coords speedValue = do
            target' <- required span' "numeric-overflow" "position is not finite" (IR.position coords)
            speed' <- required span' "invalid-feed" "effective feed must be finite and positive" (IR.feedRate speedValue)
            commit span' session {modal = proposed {current = target'}}
            pure (one span' (IR.Move (IR.Motion target' speed')))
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
            moveTo s {modalSpeed = newSpeed} newCoordinates newSpeed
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
        SaveState name -> do
            GCode (put session {savedStates = Map.insert name s (savedStates session)})
            pure mempty
        RestoreState name reposition -> do
            saved <- required span' "unknown-state" ("unknown saved G-code state: " <> name)
                (Map.lookup name (savedStates session))
            let IR.XYZE _ _ _ nowE = IR.coordinates (current s)
                IR.XYZE oldX oldY oldZ oldE = IR.coordinates (current saved)
                IR.XYZE bx by bz be = base saved
                restored = saved {current = current s, base = IR.XYZE bx by bz (be + (nowE - oldE))}
            case reposition of
                Stay -> change restored
                Reposition speed' -> moveTo restored (IR.XYZE oldX oldY oldZ nowE)
                    (maybe (modalSpeed restored) id speed')
        Offset changes reposition -> do
            let applyChange old alteration = case alteration of
                    KeepOffset -> old
                    SetOffset value -> value
                    AdjustOffset value -> old + value
                newHoming = applyChange <$> homing s <*> changes
                delta = (-) <$> newHoming <*> homing s
                adjusted = s {base = (+) <$> base s <*> delta, homing = newHoming}
            case reposition of
                Stay -> change adjusted
                Reposition speed' -> moveTo adjusted ((+) <$> IR.coordinates (current s) <*> delta)
                    (maybe (modalSpeed s) id speed')
        Millimeters -> pure mempty
        Pause milliseconds -> do
            delay <- required span' "invalid-duration" "dwell must be finite and nonnegative"
                (IR.duration (milliseconds / 1000))
            pure (one span' (IR.Dwell delay))
        Synchronize -> pure (one span' IR.Barrier)

required :: Span -> Text -> Text -> Maybe a -> GCode a
required span' code message = consume . maybe (failure span' code message) pure

commit :: Span -> Session -> GCode ()
commit span' session
    | all finite (base s) && all finite (homing s) && all finite (logicalPosition (snapshot session))
      && all (\v -> finite v && v > 0) [modalSpeed s, feedFactor s, extrusionFactor s] = GCode (put session)
    | otherwise = consume (failure span' "numeric-overflow" "modal arithmetic produced an invalid value")
  where
    s = modal session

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
    "SAVE_GCODE_STATE" -> checked ["NAME"] (pure (SaveState stateName))
    "RESTORE_GCODE_STATE" -> checked ["NAME","MOVE","MOVE_SPEED"]
        (RestoreState stateName <$> reposition)
    "SET_GCODE_OFFSET" -> checked
        ["X","Y","Z","E","X_ADJUST","Y_ADJUST","Z_ADJUST","E_ADJUST","MOVE","MOVE_SPEED"]
        (Offset <$> (IR.XYZE <$> offset "X" <*> offset "Y" <*> offset "Z" <*> offset "E") <*> reposition)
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
    stateName = maybe "default" parameterValue (findParameter "NAME")
    offset name = case findParameter name of
        Just _ -> maybe KeepOffset SetOffset <$> number name (const True)
        Nothing -> maybe KeepOffset AdjustOffset <$> number (name <> "_ADJUST") (const True)
    reposition = case findParameter "MOVE" of
        Nothing -> pure Stay
        Just p -> case integer (parameterValue p) of
            Just 0 -> pure Stay
            Just _ -> Reposition <$> number "MOVE_SPEED" positive
            Nothing -> failure (parameterSpan p) "invalid-integer" "MOVE requires an integer"
    findParameter name = case reverse [p | p <- parameters command, parameterName p == name] of
        p : _ -> Just p
        [] -> Nothing
    withDefault fallback name predicate = maybe fallback id <$> number name predicate
    number name predicate = case findParameter name of
        Nothing -> pure Nothing
        Just p -> case decimal (parameterValue p) of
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
        (mantissa, suffix) = break (\c -> c == 'e' || c == 'E') body
        digits c = c >= '0' && c <= '9'
        valid = not (null mantissa) && any digits mantissa && all (\c -> digits c || c == '.') mantissa
            && length (filter (== '.') mantissa) <= 1
            && case suffix of
                [] -> True
                _ : expDigits -> case expDigits of
                    '+' : rest -> not (null rest) && all digits rest
                    '-' : rest -> not (null rest) && all digits rest
                    _ -> not (null expDigits) && all digits expDigits
        leading = case mantissa of '.' : _ -> '0' : mantissa; _ -> mantissa
        trailing = case reverse leading of '.' : _ -> leading ++ "0"; _ -> leading
    in if valid then readMaybe (sign ++ trailing ++ suffix) else Nothing

integer :: Text -> Maybe Integer
integer raw =
    let stripped = T.unpack (T.strip raw)
        value = case stripped of '+' : rest -> rest; _ -> stripped
        digits = case value of '-' : rest -> rest; _ -> value
    in if not (null digits) && all (\c -> c >= '0' && c <= '9') digits
        then readMaybe value else Nothing
