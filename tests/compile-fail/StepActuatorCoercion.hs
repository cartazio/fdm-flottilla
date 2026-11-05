module StepActuatorCoercion where
import Candidate.Steps qualified as S
import Data.Coerce (coerce)
data FirstMotor
data SecondMotor
forge :: S.StepIndex FirstMotor -> S.StepIndex SecondMotor
forge = coerce
