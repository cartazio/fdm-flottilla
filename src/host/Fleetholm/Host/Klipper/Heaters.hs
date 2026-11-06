-- Provisional Klipper heater selection and command execution.
-- Author: Carter Schonwald
module Fleetholm.Host.Klipper.Heaters
    ( Heaters, Problem (..), Wait, waitingOn, heaters, activate, setTarget, setAndWait, observe, ready, status ) where

import Data.Bifunctor (first)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Numeric.Natural (Natural)
import Fleetholm.Host.Klipper.Program qualified as P
import Fleetholm.Runtime.Thermal.Heater qualified as H
import Fleetholm.Runtime.Thermal.Output qualified as O
import Fleetholm.Runtime.Thermal.Types qualified as T

data Heaters = Heaters !(Map Text H.Heater) !(Map Natural Text) !(Maybe Natural) !(Maybe Text)
data Problem = UnknownHeater !Text | UnknownExtruder !Natural | NoActiveExtruder | NoBed
    | HeaterProblem !Text !H.Problem deriving (Eq, Show)

-- A wait refers to the resolved heater, not a tool selection or captured target.
-- It belongs to this registry's lifetime. An IO owner must cancel outstanding
-- waits on stop/restart; a wait is not a cross-restart capability.
newtype Wait = Wait Text deriving (Eq, Show)
waitingOn :: Wait -> Text
waitingOn (Wait name) = name

heaters :: Map Text H.Heater -> Map Natural Text -> Maybe Natural -> Maybe Text -> Either Problem Heaters
heaters devices extruders active bed = do
    mapM_ (lookupHeater registry) (Map.elems extruders ++ maybe [] (:[]) bed)
    mapM_ (\index -> resolve (P.Extruder index) registry) active
    pure registry
  where
    registry = Heaters devices extruders active bed

activate :: Natural -> Heaters -> Either Problem Heaters
activate index registry@(Heaters devices extruders _ bed) = do
    _ <- resolve (P.Extruder index) registry
    pure (Heaters devices extruders (Just index) bed)

resolve :: P.Heater -> Heaters -> Either Problem Text
resolve selector registry@(Heaters _ extruders active bed) = case selector of
    P.Named name -> lookupHeater registry name >> pure name
    P.Bed -> maybe (Left NoBed) Right bed
    P.Extruder index -> maybe (Left (UnknownExtruder index)) Right (Map.lookup index extruders)
    P.ActiveExtruder -> maybe (Left NoActiveExtruder) (\index -> resolve (P.Extruder index) registry) active

lookupHeater :: Heaters -> Text -> Either Problem H.Heater
lookupHeater (Heaters devices _ _ _) name = maybe (Left (UnknownHeater name)) Right (Map.lookup name devices)

replace :: Text -> H.Heater -> Heaters -> Heaters
replace name heater (Heaters devices extruders active bed) = Heaters (Map.insert name heater devices) extruders active bed

setTarget :: P.Heater -> H.Target -> Heaters -> Either Problem Heaters
setTarget selector target registry = snd <$> change False selector target registry

setAndWait :: P.Heater -> T.Temperature -> Heaters -> Either Problem (Maybe Wait,Heaters)
setAndWait selector degrees = change True selector (if T.celsius degrees == 0 then H.Off else H.Temperature degrees)

change :: Bool -> P.Heater -> H.Target -> Heaters -> Either Problem (Maybe Wait,Heaters)
change wait selector target registry = case resolve selector registry of
    -- Pinned M104/M109 quietly ignore an absent explicitly indexed extruder
    -- when S <= 0. Missing named heaters and active tools remain errors.
    Left (UnknownExtruder _) | nonpositive target -> Right (Nothing,registry)
    Left problem -> Left problem
    Right name -> do
        heater <- lookupHeater registry name
        next <- first (HeaterProblem name) (H.setTarget target heater)
        pure (if wait && nonzero target then Just (Wait name) else Nothing,replace name next registry)
  where
    nonpositive H.Off = True
    nonpositive (H.Temperature degrees) = T.celsius degrees <= 0
    nonzero H.Off = False
    nonzero (H.Temperature degrees) = T.celsius degrees /= 0

observe :: Text -> O.Permission -> T.Sample -> Heaters -> Either Problem (Maybe O.Scheduled,Heaters)
observe name permission sample registry = do
    heater <- lookupHeater registry name
    -- Klipper's <= 0 convention is a compatibility rule, not a physical limit
    -- on temperature setpoints in the reusable heater service.
    let effectivePermission = case H.target (H.status heater) of
            H.Temperature degrees | T.celsius degrees <= 0 -> O.Inhibit
            _ -> permission
    (output,next) <- first (HeaterProblem name) (H.observe effectivePermission sample heater)
    pure (output,replace name next registry)

ready :: Wait -> Heaters -> Either Problem Bool
ready (Wait name) registry = H.ready <$> lookupHeater registry name

status :: Heaters -> Map Text H.Snapshot
status (Heaters devices _ _ _) = H.status <$> devices
