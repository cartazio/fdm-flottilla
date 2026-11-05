module HistoryForgery where

import Fleetholm.Runtime.History qualified as H
import Fleetholm.Mechanics

-- An external client must not bypass the nonnegative support constructor.
forge :: H.Requirements -> H.Requirements
forge requirement = requirement { H.past = seconds (-1) }
