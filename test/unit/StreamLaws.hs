-- Author: Carter Schonwald
module StreamLaws (run) where

import Fleetholm.Runtime.Stream qualified as S
import Fleetholm.Backend.Klipper.Wire qualified as W
import Control.Monad (forM_, unless)
import Data.ByteString qualified as B
import Data.List (isPrefixOf)
import Data.Word (Word8)
import Text.Read (readMaybe)

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: IO ()
run = do
    sequence' <- right (W.sequenceNumber 3)
    body <- right (W.payload (B.pack [126,0,126]))
    let frame = W.frame sequence' body
        wire = W.encodeFrame frame
        stream = B.pack [0,0,126] <> wire <> wire
        (events,final) = S.feed stream S.empty
    check "sync bytes in a valid payload are data" ([(offset,f) | S.Received offset f <- events] == [(3,frame),(11,frame)])
    check "clean boundary is explicit" (S.finish final == S.AtBoundary 19)
    forM_ [0..B.length stream] $ \cut -> do
        let (first,middle) = S.feed (B.take cut stream) S.empty
            (second,end) = S.feed (B.drop cut stream) middle
        check "feed composition is independent of read boundaries" (first ++ second == events && end == final)
    forM_ [0..B.length wire-1] $ \count -> do
        let (partial,state) = S.feed (B.take count wire) S.empty
        check "proper frame prefix stays buffered" (null partial && B.length (S.buffered state) == count)
        let (completed,end) = S.feed (B.drop count wire) state
        check "partial frame resumes without loss" (completed == [S.Received 0 frame] && S.finish end == S.AtBoundary 8)
    let (_,corrupt) = S.feed (B.replicate 100000 0) S.empty
    check "unbounded corruption retains no byte buffer"
        (B.null (S.buffered corrupt) && S.finish corrupt == S.UnfinishedRecovery 0 100000)
    let (resumed,_) = S.feed (B.singleton 126 <> wire) corrupt
    check "recovery span includes all skipped bytes and delimiter"
        (resumed == [S.Discarded 0 100001,S.Received 100001 frame])
    forM_ [[],[0],[0,126],[5,16],[126,5,16],B.unpack wire] $ \bytes ->
        forM_ (partitions bytes) $ \chunks -> do
            let expected = S.feed (B.pack bytes) S.empty
                actual = feedChunks (map B.pack chunks)
            check "all short-stream partitions preserve complete observations" (actual == expected)
    rows <- readFile "research/generated/stream_reference_v1_20261105T040957NYC_edaf168ab573.txt"
        >>= traverse (maybe (fail "invalid stream fixture") pure . readMaybe)
            . filter (not . isPrefixOf "#") . lines
    check "native stream corpus complete" (length rows == 840)
    forM_ rows reference
    let nativeTails = [(needSync,pending) | (7,_,_,needSync,pending) <- rows]
    check "native recovery residual depends on read chunking"
        ((1,[]) `elem` nativeTails && (1,[0,0,0]) `elem` nativeTails)
    putStrLn "stream: 92 native cases / 840 chunk variants, exact chunk composition, embedded sync, partial resume and bounded corruption retention passed; native EOF residual difference retained"

type Reference = (Int,[[Word8]],[(Integer,[Word8])],Int,[Word8])

reference :: Reference -> IO ()
reference (caseId,chunks,frames,_,_) = do
    let pieces = map B.pack chunks
        whole = B.concat pieces
        actual@(events,final) = feedChunks pieces
        label = "stream native case " ++ show caseId ++ " chunks " ++ show (map length chunks)
    check (label ++ " recovered frame bytes/offsets")
        ([(offset,B.unpack (W.encodeFrame frame)) | S.Received offset frame <- events] == frames)
    check (label ++ " chunk composition") (actual == S.feed whole S.empty)
    check (label ++ " full input accounted") (S.position final == fromIntegral (B.length whole))
    let states = scanl (\state bytes -> snd (S.feed bytes state)) S.empty pieces
        lengths = scanl (+) 0 (map (fromIntegral . B.length) pieces)
    forM_ (zip states lengths) $ \(state,count) -> do
        check (label ++ " prefix position") (S.position state == count)
        check (label ++ " bounded retained prefix") (B.length (S.buffered state) <= 63)
        check (label ++ " empty feed identity") (S.feed B.empty state == ([],state))

feedChunks :: [B.ByteString] -> ([S.Event],S.State)
feedChunks = foldl' step ([],S.empty)
  where
    step (out,state) bytes = let (events,next) = S.feed bytes state in (out ++ events,next)

partitions :: [Word8] -> [[[Word8]]]
partitions [] = [[]]
partitions xs = [take n xs : rest | n <- [1..length xs], rest <- partitions (drop n xs)]
