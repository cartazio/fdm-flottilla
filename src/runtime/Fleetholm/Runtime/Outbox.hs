{-# LANGUAGE RoleAnnotations #-}
-- Ordered transfer from unissued work to the link's replay ledger.
-- Author: Carter Schonwald
module Fleetholm.Runtime.Outbox (Outbox, empty, enqueue, pending, publish, publishWith, service) where

import Data.Foldable (toList)
import Data.Sequence qualified as Q
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Runtime.Dispatch qualified as D
import Fleetholm.Runtime.Link qualified as L
import Fleetholm.Runtime.Replay qualified as R

data Item device a = Item !W.Payload ![D.Window device] a deriving (Eq, Show)
type role Outbox nominal representational
newtype Outbox device a = Outbox (Q.Seq (Item device a)) deriving (Eq, Show)

empty :: Outbox device a
empty = Outbox Q.empty

-- Windows constrain frame initiation, including later retries. Device buffer
-- admission, frame packing and order selection precede this boundary.
enqueue :: W.Payload -> [D.Window device] -> a -> Outbox device a -> Outbox device a
enqueue body windows value (Outbox queue) = Outbox (queue Q.|> Item body windows value)

-- Unissued metadata only. An empty outbox does not mean peer acceptance or
-- execution: issued entries remain owned by the link until acknowledged.
pending :: Outbox device a -> [a]
pending (Outbox queue) = [value | Item _ _ value <- toList queue]

-- One attempted FIFO publication. Only original emission transfers ownership;
-- every wait or error retains the head. Link operations keep their normal state
-- semantics, including retained time observations on rejected attempts. Replay
-- and driver callbacks continue through Link.Control, without touching Outbox.
publish :: C.Instant C.Host -> Outbox device a
    -> L.Control link device a (Either (L.Problem link) (L.Decision link),Outbox device a)
publish now = publishWith (L.send now)

-- The supplied action attempts an ORIGINAL publication through its owning
-- connection. It must not service replay: only original emission transfers the
-- head. This shares queue semantics without exposing the queue representation.
publishWith :: Monad m => (W.Payload -> [D.Window device] -> a -> m (Either problem (L.Decision link)))
    -> Outbox device a -> m (Either problem (L.Decision link),Outbox device a)
publishWith issue outbox@(Outbox queue) = case Q.viewl queue of
    Q.EmptyL -> pure (Right L.NoOutput,outbox)
    Item body windows value Q.:< rest -> do
        result <- issue body windows value
        pure (result,case result of Right (L.Emit _) -> Outbox rest; _ -> outbox)

-- Candidate arbitration policy: existing link work has priority when ready.
-- Only a fresh original publication can remove an outbox item. The caller
-- services input/completions and wakes at the earlier of a returned WaitUntil
-- and Link.nextWake; frame credit may also require an incoming acknowledgement.
service :: C.Instant C.Host -> R.Mode -> Outbox device a
    -> L.Control link device a (Either (L.Problem link) (L.Decision link),Outbox device a)
service now mode outbox = do
    existing <- L.service now mode
    case existing of
        Right L.NoOutput -> publish now outbox
        _ -> pure (existing,outbox)
