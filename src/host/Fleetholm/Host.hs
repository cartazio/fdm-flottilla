-- Provisional offline composition of frontend, motion and device lowering.
-- Author: Carter Schonwald
module Fleetholm.Host
    ( Report (..), Notice (..), Problem (..), Plan, path, fromIR, gcode
    , Lowering (..), ChannelProblem (..), channel, schedule, scheduledChannel, jointChannel, Attribution (..)
    , Output, anchorTick, endTick, events, finalCursor, scheduledIndexAt, Event (..), Instruction (..), instructions
    ) where

import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Void (Void)
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Clock qualified as Clock
import Fleetholm.Diagnostic qualified as D
import Fleetholm.Diagnostic (Located (..), Span)
import Fleetholm.GCode.Klipper qualified as G
import Fleetholm.IR qualified as IR
import Fleetholm.Mechanics (Length)
import Fleetholm.Motion.Compile qualified as Compile
import Fleetholm.Motion.Audit qualified as Audit
import Fleetholm.Motion.Compression qualified as Compression
import Fleetholm.Motion.JointPath qualified as JointPath
import Fleetholm.Motion.Machine qualified as Machine
import Fleetholm.Motion.Path qualified as Path
import Fleetholm.Motion.Pulse qualified as Pulse
import Fleetholm.Motion.Pressure.Audit qualified as PressureAudit
import Fleetholm.Motion.Schedule qualified as Schedule
import Fleetholm.Motion.Steps qualified as Steps

data Notice = FrontendNotice !D.Diagnostic
    | PlanningNotice !(Located Compile.Notice) | PathNotice !(Located Path.Notice)
    deriving (Eq, Show)
data Problem = FrontendProblem !D.Diagnostic
    | PlanningProblem !(Located Compile.Problem) | PathProblem !(Located Path.Problem)
    deriving (Eq, Show)
data Report a = Report [Notice] (Either (NonEmpty Problem) a) deriving (Show, Functor)

-- The kinematics used for admission must also be used to generate motor steps.
-- Keeping them with the path prevents accidentally planning Cartesian motion
-- and subsequently lowering it as CoreXY (or vice versa).
data Plan = Plan !Machine.Machine !Path.Track deriving (Show)

path :: Plan -> Path.Track
path (Plan _ track) = track

fromIR :: Compile.Settings -> Path.Mode -> IR.Position -> IR.Program Void -> Report Plan
fromIR config mode start program = case Compile.run config start (Compile.emitProgram program) of
    Compile.Compilation notices result -> case result of
        Left problems -> Report (map PlanningNotice notices) (Left (fmap PlanningProblem problems))
        Right (_,trace) -> case Path.lower mode trace of
            Path.Report warnings lowered -> Report (map PlanningNotice notices ++ map PathNotice warnings)
                (Plan (Compile.configuredMachine config) <$> first (fmap PathProblem) lowered)

-- A fresh dialect session and its matching machine origin. Embedding clients
-- with an existing session can interpret it themselves and call fromIR.
gcode :: Compile.Settings -> Path.Mode -> FilePath -> Text -> Report (Plan,G.Session)
gcode config mode name input = case G.run G.initial (G.interpretText name input) of
    D.Report warnings result -> case result of
        Left problems -> Report (map FrontendNotice warnings) (Left (fmap FrontendProblem problems))
        Right (program,session) -> case fromIR config mode IR.origin program of
            Report notices planned -> Report (map FrontendNotice warnings ++ notices) ((,session) <$> planned)

data Lowering device = Lowering
    { printOrigin :: !(Clock.Instant Clock.Print)
    , deviceClock :: !(Clock.Clock Clock.Print device)
    , initialTick :: !(Clock.Tick device)
    , crossingPrecision :: !Steps.Precision
    , rounding :: !Pulse.Rounding
    , compressionChoice :: !Compression.Choice
    , compressionTolerance :: !(Compression.ErrorLimit device)
    } deriving (Show)

data ChannelProblem source device = StepProblem !Steps.Problem | ScheduleProblem !Schedule.StepProblem
    | QuantizationProblem !source !(Pulse.QuantizationProblem device)
    | CompressionProblem !(Compression.Problem device)
    deriving (Eq, Show)

data Attribution = Nominal !Span | Transformed !Schedule.Attribution deriving (Eq, Show)
type Run dimension source actuator device = Compression.Chunk actuator device (source,Steps.Crossing dimension actuator)
data Event dimension source actuator device = Run !(Run dimension source actuator device) | Await !(Located (Clock.Instant Clock.Print))
    deriving (Eq, Show)
data Output dimension source actuator device = Output !(Clock.Tick device) !(Clock.Tick device)
    [Event dimension source actuator device] !(Steps.Cursor dimension actuator)
    deriving (Show)

events :: Output dimension source actuator device -> [Event dimension source actuator device]
events (Output _ _ output _) = output
anchorTick :: Output dimension source actuator device -> Clock.Tick device
anchorTick (Output initial _ _ _) = initial
-- Inclusive device-clock bound covering the reset anchor, complete lowered
-- timeline (including dwell/support padding), and all encoded steps. Barriers
-- remain obligations in events; this is not a certificate of execution.
endTick :: Output dimension source actuator device -> Clock.Tick device
endTick (Output _ end _ _) = end
finalCursor :: Output dimension source actuator device -> Steps.Cursor dimension actuator
finalCursor (Output _ _ _ cursor) = cursor

-- Right-continuous step-index denotation of the emitted command schedule, with
-- constant exterior positions. Work is per compressed run, not per pulse.
-- Source waits remain execution obligations. This does not assert submission,
-- execution after a stop, GPIO timer tie order, or physical actuator position.
scheduledIndexAt :: Output dimension source actuator device -> Clock.Tick device -> Steps.StepIndex actuator
scheduledIndexAt output at = Steps.stepIndex (final - foldl' remaining 0 (events output))
  where
    final = Steps.stepCount (Steps.index (finalCursor output))
    remaining total (Await _) = total
    remaining total (Run chunk) = total + sign * toInteger future
      where
        run = Compression.command chunk
        future = Compression.pulseCount run - Compression.countThrough (Compression.anchor chunk) run at
        sign = case Compression.direction chunk of Steps.Forward -> 1; Steps.Backward -> -1

-- The nominal path is deliberately explicit: this entry point does not yet
-- compose input shaping or pressure advance. No pulse cancellation is hidden.
-- Every wait splits compression, so a run can never straddle a source barrier.
channel :: Lowering device -> Path.Channel -> Steps.Grid Length actuator -> Steps.StepIndex actuator
    -> Plan -> Either (NonEmpty (ChannelProblem Attribution device)) (Output Length Attribution actuator device)
channel config selected grid initial (Plan model track) = do
    (crossings,cursor) <- first ((:| []) . StepProblem)
        (Path.steps (Machine.transformOf model) selected (crossingPrecision config) grid initial (printOrigin config) track)
    lower config (map convert crossings) cursor
  where
    convert (Located loc event) = case event of
        Path.Cross crossing -> Cross (Nominal loc) crossing
        Path.Await time -> Marker (Located loc time)

-- Workspace constraints come from the same machine that admitted the nominal
-- path. Additional spatial and filament limits are explicit caller choices.
schedule :: Schedule.Transforms -> Audit.JoinPolicy -> Audit.Limits -> PressureAudit.Limits
    -> Plan -> Schedule.Report Schedule.Schedule
schedule transforms joins spatial extrusion (Plan model track) = Schedule.compile transforms
    (Schedule.Admission (Machine.transformOf model) (Audit.fromMachine model <> spatial) extrusion joins) track

scheduledChannel :: Lowering device -> Path.Channel -> Steps.Grid Length actuator -> Steps.StepIndex actuator
    -> Schedule.Schedule -> Either (NonEmpty (ChannelProblem Attribution device)) (Output Length Attribution actuator device)
scheduledChannel config selected grid initial compiled = do
    (crossings,cursor) <- first ((:| []) . ScheduleProblem)
        (Schedule.steps selected (crossingPrecision config) grid initial (printOrigin config) compiled)
    lower config (map convert crossings) cursor
  where
    convert (Schedule.Crossing sources crossing) = Cross (Transformed sources) crossing
    convert (Schedule.Await marker) = Marker marker

-- Admission owns the coordinate law and its limits. This entry point only
-- lowers that retained law, using the same quantization/compression and command
-- emission as printer channels. Attribution belongs to the embedding client;
-- a programmatic joint path need not invent a G-code source span.
jointChannel :: Lowering device -> source -> Steps.Grid q actuator -> Steps.StepIndex actuator
    -> JointPath.Admitted q v a
    -> Either (NonEmpty (ChannelProblem source device)) (Output q source actuator device)
jointChannel config source grid initial admitted = do
    (crossings,cursor) <- first ((:| []) . StepProblem)
        (JointPath.steps (crossingPrecision config) grid initial (printOrigin config) admitted)
    lower config (map (Cross source) crossings) cursor

data CrossingEvent dimension source actuator = Cross !source !(Steps.Crossing dimension actuator)
    | Marker !(Located (Clock.Instant Clock.Print))

lower :: Lowering device -> [CrossingEvent dimension source actuator] -> Steps.Cursor dimension actuator
    -> Either (NonEmpty (ChannelProblem source device)) (Output dimension source actuator device)
lower config crossings cursor = do
    output <- batches (initialTick config) crossings
    let timelineEnd = Clock.ceilingTick (Clock.toTicks (deviceClock config) (Steps.time cursor))
        encodedEnds = [Compression.lastTick (Compression.anchor run) (Compression.command run) | Run run <- output]
        end = maximum (initialTick config : timelineEnd : encodedEnds)
    pure (Output (initialTick config) end output cursor)
  where
    batches _ [] = Right []
    batches anchor remaining = do
        let (prefix,boundary) = split remaining
        requests <- traverse quantize prefix
        runs <- first (fmap CompressionProblem)
            (Compression.compress (compressionChoice config) (compressionTolerance config) anchor requests)
        let nextAnchor = foldl (\_ run -> Compression.lastTick (Compression.anchor run) (Compression.command run)) anchor runs
        rest <- case boundary of
            Nothing -> pure []
            Just (marker,more) -> (Await marker :) <$> batches nextAnchor more
        pure (map Run runs ++ rest)
    split [] = ([],Nothing)
    split (event:rest) = case event of
        Marker marker -> ([],Just (marker,rest))
        Cross sources crossing -> let (prefix,boundary) = split rest in ((sources,crossing):prefix,boundary)
    quantize (sources,crossing) =
        fmap (sources,) <$> first ((:| []) . QuantizationProblem sources)
            (Pulse.quantize (rounding config) (deviceClock config) crossing)

-- Commands describe an offline initialized stepper. Reset is emitted once,
-- never at a barrier. Runtime ownership must authorize actual transmission.
data Instruction actuator device = Device !(Command.Command actuator device)
    | WaitUntil !(Located (Clock.Instant Clock.Print)) deriving (Eq, Show)

instructions :: Output dimension source actuator device -> [Instruction actuator device]
instructions (Output initial _ output _) = Device (Command.ResetClock (Clock.lowWord initial)) : go Nothing output
  where
    go _ [] = []
    go direction (Await t:rest) = WaitUntil t : go direction rest
    go direction (Run run:rest) =
        [Device (Command.SetDirection next) | direction /= Just next]
        ++ Device (Command.QueueSteps (Compression.command run)) : go (Just next) rest
      where next = Compression.direction run
