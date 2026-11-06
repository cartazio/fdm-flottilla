{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}
-- Provisional Klipper-dialect frontend. No device IO or physical execution.
-- Author: Carter Schonwald
module Fleetholm.GCode.Interpret
    ( GCode, Session, Mode (..), Snapshot (..), initial, snapshot, run
    , SavedState, RestoreMotion (..), capture, restore
    , interpretLine, interpretText, interpretBlock, interpretPrepared, lower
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
import Data.Void (Void)
import Fleetholm.Diagnostic
import Fleetholm.GCode.Decode
import Fleetholm.GCode.Syntax
import Fleetholm.IR qualified as IR

-- The adapter's modal state is separate from its named-save environment.
-- Saved values are finite records, not recursively captured interpreter sessions.
data Modal = Modal
    { current :: !IR.Position, base :: !(IR.XYZE Double), mode :: !Mode
    , absoluteExtrusionAllowed :: !Bool, modalSpeed :: !Double
    , feedFactor :: !Double, extrusionFactor :: !Double
    , homing :: !(IR.XYZE Double)
    } deriving (Eq, Show)
data Session = Session { modal :: !Modal, savedStates :: !(Map Text SavedState) }
    deriving (Eq, Show)

-- A modal value, not a copy of the session's named-save environment or any
-- physical reference knowledge. A library owner can retain it without reserving
-- a name in user G-code. The API remains provisional for Carter's review.
newtype SavedState = SavedState Modal deriving (Eq, Show)
data RestoreMotion = KeepPosition | ReturnToSaved !(Maybe IR.FeedRate)
    deriving (Eq, Show)

capture :: Session -> SavedState
capture = SavedState . modal

-- ReturnToSaved Nothing uses the saved modal feed. An explicit return speed
-- affects this return move only. Both variants retain intervening machine-coordinate
-- E displacement while restoring its logical origin, as the selected dialect does.
restore :: Span -> RestoreMotion -> SavedState -> GCode (IR.Program Void)
restore span' policy = restoreSaved span' $ case policy of
    KeepPosition -> Stay
    ReturnToSaved speed' -> Reposition (IR.millimetersPerSecond <$> speed')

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

-- Preparation has discharged syntax-local checks; state-dependent meaning is
-- still determined by this run's Session. Reusing a block does not capture it.
interpretPrepared :: PreparedBlock -> GCode (IR.Program Void)
interpretPrepared (PreparedBlock instructions) =
    mconcat <$> traverse (\(Located span' instruction) -> interpretInstruction span' instruction) instructions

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

interpretCommand :: Command -> GCode (IR.Program Void)
interpretCommand command = do
    instruction <- consume (decode command)
    interpretInstruction (commandSpan command) instruction

interpretInstruction :: Span -> Instruction -> GCode (IR.Program Void)
interpretInstruction span' instruction = do
    session <- GCode get
    let s = modal session
        change new = commit span' session {modal = new} >> pure mempty
        moveTo = moveToModal span' session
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
            GCode (put session {savedStates = Map.insert name (capture session) (savedStates session)})
            pure mempty
        RestoreState name reposition -> do
            saved <- required span' "unknown-state" ("unknown saved G-code state: " <> name)
                (Map.lookup name (savedStates session))
            restoreSaved span' reposition saved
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

restoreSaved :: Span -> Reposition -> SavedState -> GCode (IR.Program Void)
restoreSaved span' reposition (SavedState saved) = do
    session <- GCode get
    let s = modal session
        IR.XYZE _ _ _ nowE = IR.coordinates (current s)
        IR.XYZE oldX oldY oldZ oldE = IR.coordinates (current saved)
        IR.XYZE bx by bz be = base saved
        restored = saved {current = current s, base = IR.XYZE bx by bz (be + (nowE - oldE))}
    case reposition of
        Stay -> commit span' session {modal=restored} >> pure mempty
        Reposition speed' -> moveToModal span' session restored (IR.XYZE oldX oldY oldZ nowE)
            (maybe (modalSpeed restored) id speed')

moveToModal :: Span -> Session -> Modal -> IR.XYZE Double -> Double -> GCode (IR.Program Void)
moveToModal span' session proposed coords speedValue = do
    target' <- required span' "numeric-overflow" "position is not finite" (IR.position coords)
    speed' <- required span' "invalid-feed" "effective feed must be finite and positive" (IR.feedRate speedValue)
    commit span' session {modal=proposed {current=target'}}
    pure (one span' (IR.Move (IR.Motion target' speed')))

required :: Span -> Text -> Text -> Maybe a -> GCode a
required span' code message = consume . maybe (failure span' code message) pure

commit :: Span -> Session -> GCode ()
commit span' session
    | all finite (base s) && all finite (homing s) && all finite (logicalPosition (snapshot session))
      && all (\v -> finite v && v > 0) [modalSpeed s, feedFactor s, extrusionFactor s] = GCode (put session)
    | otherwise = consume (failure span' "numeric-overflow" "modal arithmetic produced an invalid value")
  where
    s = modal session
