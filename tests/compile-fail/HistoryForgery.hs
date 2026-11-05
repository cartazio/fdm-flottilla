module HistoryForgery where

import Candidate.History qualified as H
import Candidate.Mechanics

-- An external client must not bypass the nonnegative support constructor.
forge :: H.Requirements -> H.Requirements
forge requirement = requirement { H.past = seconds (-1) }
