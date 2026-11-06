-- Provisional application retry ownership for firmware identification.
-- Author: Carter Schonwald
module Fleetholm.Runtime.Identify.Exchange
    ( Exchange, Attempt, start, request, submitted, acknowledge, receive
    , result, nextWake, Problem (..)
    ) where

import Data.Bifunctor (first)
import Fleetholm.Backend.Klipper.Dictionary (Dictionary)
import Fleetholm.Backend.Klipper.Identify qualified as Codec
import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics
import Fleetholm.Runtime.Identify qualified as I

newtype Attempt = Attempt Integer deriving (Eq, Show)
data Phase = Ready | AwaitAck !Attempt | AwaitResponse !Attempt !(C.Instant C.Host)
    deriving (Eq, Show)
data Exchange = Exchange !I.Transfer !Integer !Phase ![Quantity Time Rational]
    deriving (Eq, Show)
data Problem = StaleAttempt | ResponseTimeout | Collection !I.Problem deriving (Eq, Show)

-- The pinned host permits five fresh retries after an ACK without response.
-- Transport retransmission is separate and consumes none of these delays.
delays :: [Quantity Time Rational]
delays = map (seconds . (/1000)) [10,20,40,80,160]

start :: Exchange
start = Exchange I.start 0 Ready delays

result :: Exchange -> Maybe Dictionary
result (Exchange transfer _ _ _) = I.result transfer

-- An offer is stable until submission or response progress. Inspecting it does
-- not consume credit. The owner calls submitted only after Link.send emits the
-- original frame, and carries Attempt as that frame's acknowledgement metadata.
-- One owner supplies monotone host timestamps; this is not a transport driver.
request :: C.Instant C.Host -> Exchange -> Either Problem (Maybe (Attempt,Codec.Request))
request now (Exchange transfer serial phase remaining) = case I.request transfer of
    Nothing -> Right Nothing
    Just body -> case phase of
        Ready -> offer body
        AwaitAck _ -> Right Nothing
        AwaitResponse _ deadline
            | now < deadline -> Right Nothing
            | null remaining -> Left ResponseTimeout
            | otherwise -> offer body
  where offer body = Right (Just (Attempt serial,body))

submitted :: C.Instant C.Host -> Attempt -> Exchange -> Either Problem Exchange
submitted now token state@(Exchange transfer serial phase remaining) = do
    offered <- request now state
    case offered of
        Just (expected,_) | expected == token ->
            Right (Exchange transfer (serial+1) (AwaitAck token) (case phase of
                AwaitResponse _ _ -> drop 1 remaining
                _ -> remaining))
        _ -> Left StaleAttempt

-- A duplicate/obsolete ACK cannot arm or move a deadline. On the final attempt
-- the deadline is immediate, matching upstream's exhaustion after the ACK.
-- Deliver all responses from a receive batch before inspecting request: an ACK
-- and its response may arrive together, including on that final attempt.
acknowledge :: C.Instant C.Host -> Attempt -> Exchange -> Exchange
acknowledge now token (Exchange transfer serial (AwaitAck expected) remaining)
    | token == expected = Exchange transfer serial
        (AwaitResponse token (C.after (case remaining of [] -> seconds 0; delay:_ -> delay) now)) remaining
acknowledge _ _ state = state

-- The response offset, rather than an attempt identifier absent from the wire,
-- determines useful progress. A late response to an earlier retry remains valid
-- if it supplies the chunk still wanted. Progress resets the per-chunk budget.
receive :: Codec.Response -> Exchange -> Either Problem Exchange
receive response state@(Exchange transfer serial _ _) = do
    next <- first Collection (I.receive response transfer)
    pure $ if I.request next == I.request transfer then state
        else Exchange next (serial+1) Ready delays

nextWake :: Exchange -> Maybe (C.Instant C.Host)
nextWake (Exchange _ _ (AwaitResponse _ deadline) _) = Just deadline
nextWake _ = Nothing
