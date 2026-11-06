-- Sequential collection of one connection's firmware identity data.
-- Author: Carter Schonwald
module Fleetholm.Runtime.Identify
    ( Transfer, start, request, receive, result, Problem (..) ) where

import Data.Bifunctor (first)
import Data.ByteString qualified as B
import Data.Foldable (toList)
import Data.Sequence (Seq, (|>))
import Data.Sequence qualified as Seq
import Data.Word (Word32)
import Fleetholm.Backend.Klipper.Dictionary qualified as D
import Fleetholm.Backend.Klipper.Identify qualified as I

data Transfer = Collecting !Word32 !(Seq B.ByteString) | Complete !D.Dictionary deriving (Eq, Show)
data Problem = AlreadyComplete | OversizedResponse !Int | OffsetExhausted | InvalidDictionary !D.Problem
    deriving (Eq, Show)

start :: Transfer
start = Collecting 0 Seq.empty

-- Inspection does not enqueue anything. The caller submits once, lets Link own
-- unacknowledged frame replay, and may resubmit after an application response
-- timeout even when the previous request was acknowledged. Only matching data
-- advances this offset. The pinned host asks for forty bytes at a time.
request :: Transfer -> Maybe I.Request
request (Collecting offset _) = Just (I.Request offset 40)
request (Complete _) = Nothing

result :: Transfer -> Maybe D.Dictionary
result (Collecting _ _) = Nothing
result (Complete dictionary) = Just dictionary

-- Ignore duplicate/out-of-order offsets, as the pinned collector does. A short
-- nonempty chunk is progress, not EOF; only a matching empty response ends the
-- stream. Chunks accumulate without repeatedly copying the entire dictionary.
receive :: I.Response -> Transfer -> Either Problem Transfer
receive _ (Complete _) = Left AlreadyComplete
receive (I.Response offset chunk) state@(Collecting expected chunks)
    | offset /= expected = Right state
    | B.length chunk > 40 = Left (OversizedResponse (B.length chunk))
    | B.null chunk = Complete <$> first InvalidDictionary (D.identify (B.concat (toList chunks)))
    | next > toInteger (maxBound :: Word32) = Left OffsetExhausted
    | otherwise = Right (Collecting (fromInteger next) (chunks |> chunk))
  where next = toInteger expected + toInteger (B.length chunk)
