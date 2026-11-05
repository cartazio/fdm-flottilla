module HistoryPublicationForgery where

import Candidate.History qualified as H
import Candidate.Mechanics

-- A client must publish actual pieces to advance the available frontier.
forge :: H.History key a -> H.History key a
forge history = history { H.publishedUntil = H.at (seconds 100) }
