-- Chunk-independent framing and recovery. Author: Carter Schonwald
module Fleetholm.Runtime.Stream (State, empty, feed, buffered, position, Event (..), Tail (..), finish) where

import Fleetholm.Backend.Klipper.Wire qualified as W
import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.List.NonEmpty (NonEmpty (..))

-- Collect retains only an incomplete frame prefix (at most 63 bytes).
-- Recover counts discarded bytes without retaining their backing storage.
data State = Collect !Integer !ByteString | Recover !Integer !Integer deriving (Eq, Show)
data Event = Received !Integer !W.Frame | Corrupt !Integer !(NonEmpty W.FrameProblem)
    | Discarded !Integer !Integer deriving (Eq, Show)
data Tail = AtBoundary !Integer | PartialFrame !Integer !Int !ByteString
    | UnfinishedRecovery !Integer !Integer deriving (Eq, Show)

empty :: State
empty = Collect 0 B.empty

buffered :: State -> ByteString
buffered (Collect _ bytes) = bytes
buffered (Recover _ _) = B.empty

-- Absolute end of the bytes supplied so far, including partial/skipped input.
position :: State -> Integer
position (Collect start bytes) = start + fromIntegral (B.length bytes)
position (Recover start count) = start+count

-- Inspection only: EOF is never silently turned into a complete frame.
finish :: State -> Tail
finish (Collect start bytes) = case B.uncons bytes of
    Nothing -> AtBoundary start
    Just (size,_) -> PartialFrame start (fromIntegral size) bytes
finish (Recover start count) = UnfinishedRecovery start count

-- A monoidal input action: feeding x<>y equals feeding x and then y, including
-- event order and final state. Corruption is reported when knowable; its complete
-- discard span is reported when a sync delimiter closes the recovery region.
feed :: ByteString -> State -> ([Event],State)
feed bytes state | B.null bytes = ([],state)
                 | otherwise = let (out,next) = go state bytes [] in (reverse out,next)
  where
    go (Recover start count) input out = case B.elemIndex 126 input of
        Nothing -> (out,Recover start (count+fromIntegral (B.length input)))
        Just index ->
            let skipped = count+fromIntegral (index+1)
            in go (Collect (start+skipped) B.empty) (B.drop (index+1) input) (Discarded start skipped:out)
    go (Collect start prefix) input out =
        let (header,afterFirst) = supply 1 prefix input
        in case B.uncons header of
            Nothing -> (out,Collect start B.empty)
            Just (size,_)
                -- A sync byte at a frame boundary is permitted framing padding.
                | size == 126 -> go (Collect (start+1) (B.drop 1 header)) afterFirst (Discarded start 1:out)
                | size < 5 || size > 64 -> reject start header afterFirst (W.InvalidLength size :| []) out
                | otherwise ->
                    let (headed,afterHeader) = supply 2 header afterFirst
                    in if B.length headed < 2 then (out,Collect start (B.copy headed)) else
                        let destination = B.index headed 1
                        in if destination .&. 240 /= 16 then
                            reject start headed afterHeader (W.InvalidDestination destination :| []) out
                        else
                            let len = fromIntegral size
                                (packet,rest) = supply len headed afterHeader
                            in if B.length packet < len then (out,Collect start (B.copy packet)) else
                                case W.decodeFrame (B.copy (B.take len packet)) of
                                    Left faults -> reject start packet rest faults out
                                    Right (frame,_) -> go (Collect (start+fromIntegral len) (B.drop len packet)) rest (Received start frame:out)

    reject start prefix input faults out =
        let diagnosed = Corrupt start faults:out
        in case B.elemIndex 126 prefix of
            Nothing -> go (Recover start (fromIntegral (B.length prefix))) input diagnosed
            Just index ->
                let skipped = fromIntegral (index+1)
                in go (Collect (start+skipped) (B.drop (index+1) prefix)) input (Discarded start skipped:diagnosed)

    -- Copy only enough bytes to decide the next header/frame obligation. This
    -- avoids retaining an arbitrarily large read chunk through a tiny slice.
    supply wanted prefix input
        | B.length prefix >= wanted = (prefix,input)
        | otherwise = let needed = wanted-B.length prefix
                      in (prefix <> B.copy (B.take needed input),B.drop needed input)
