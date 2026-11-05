module ClockDomainCoercion where

import Candidate.Clock qualified as C
import Data.Coerce (coerce)

forge :: C.Instant C.Host -> C.Instant C.Print
forge = coerce
