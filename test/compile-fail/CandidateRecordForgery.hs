module CandidateRecordForgery where

import Fleetholm.Motion.Compile qualified as C
import Fleetholm.Motion.Envelope qualified as E
import Fleetholm.Motion.Junction qualified as J
import Fleetholm.Motion.Machine qualified as M
import Fleetholm.Motion.Prepare qualified as O
import Fleetholm.Motion.Pressure.Advance qualified as P
import Fleetholm.Motion.Trajectory qualified as T
import Fleetholm.Mechanics
import Data.List.NonEmpty (NonEmpty)

pressure :: P.Window -> P.Window
pressure w = w { P.halfWidth = seconds 0 }

geometry :: J.Segment -> J.Segment
geometry s = s { J.segmentLength = millimetres 0 }

direction :: J.Segment -> J.Segment
direction s = s { J.unitDirection = J.Vector3 0 0 0 }

acceleration :: J.Segment -> J.Segment
acceleration s = s { J.cruiseAcceleration = millimetresPerSecondSquared (-1) }

joinedGeometry :: J.Segment -> J.Joined -> J.Joined
joinedGeometry s j = j { J.segmentOf = s }

joinedMotion :: O.Prepared -> O.Joined -> O.Joined
joinedMotion p j = j { O.preparedOf = p }

timing :: T.Timed -> T.Timed
timing t = t { T.phaseDurations = T.Parts (seconds (-1)) (seconds 0) (seconds 0) }

phase :: T.Phase -> T.Phase
phase p = p { T.phaseDuration = seconds (-1) }

resolution :: E.Resolution -> E.Resolution
resolution r = r { E.entrySquared = squareMillimetresPerSquareSecond (-1) }

envelope :: NonEmpty E.Resolution -> E.Envelope -> E.Envelope
envelope rs e = e { E.resolved = rs }

offset :: C.PrintOffset -> C.PrintOffset
offset t = t { C.offsetTime = seconds (-1) }

scheduled :: C.PrintOffset -> C.Scheduled -> C.Scheduled
scheduled t s = s { C.endsAt = t }

trace :: C.Trace -> C.Trace
trace t = t { C.duration = seconds (-1) }

machine :: M.Machine -> M.Machine
machine m = m { M.transformOf = M.CoreXY }
