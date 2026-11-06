-- Klipper dispatch completion as evidence for resource reservations.
-- Author: Carter Schonwald
module Fleetholm.Runtime.Klipper.Reservation (observe) where

import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Reservation qualified as R

-- Select this pool's tickets from the immutable metadata of an original frame.
-- A frame may contain multiple allocations; other traffic selects no tickets.
-- Under the continuing ordered Klipper dispatch contract, NotificationReady
-- confirms completed dispatch. Accepted alone does not: a data response can
-- carry the new sequence while its frame is still being dispatched.
--
-- This supplies processing evidence only. Release bounds/witnesses remain caller-owned.
-- All tickets in one notice are checked atomically. On failure the input pool
-- is unchanged; the caller must retain the notice for diagnosis/reconciliation,
-- since the connection may already have consumed its underlying wire input.
observe :: (a -> [R.Ticket pool]) -> Link.Notice link a -> R.State pool device
    -> Either (R.Problem pool device) ([R.Ticket pool],R.State pool device)
observe select notice state = case notice of
    Link.NotificationReady _ metadata -> go [] state (select metadata)
    _ -> Right ([],state)
  where
    go retired current [] = Right (reverse retired,current)
    go retired current (ticket:rest) = do
        (released,next) <- R.processed ticket current
        go (reverse released ++ retired) next rest
