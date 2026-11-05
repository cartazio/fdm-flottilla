module StepActuatorCoercion where
import Fleetholm.Motion.Steps qualified as S
import Data.Coerce (coerce)
data FirstMotor
data SecondMotor
forge :: S.StepIndex FirstMotor -> S.StepIndex SecondMotor
forge = coerce
