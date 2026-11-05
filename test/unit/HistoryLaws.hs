-- Author: Carter Schonwald
module HistoryLaws (run) where

import Fleetholm.Runtime.History qualified as H
import Fleetholm.Motion.InputShaper qualified as S
import Fleetholm.Mechanics
import Control.Monad (foldM, forM_, unless)
import Data.List (find, isInfixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Ratio ((%))
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

right :: Show e => Either e a -> IO a
right = either (fail . show) pure

time :: Rational -> H.PrintTime
time = H.at . seconds

tick :: Int -> H.PrintTime
tick n = time (fromIntegral n/100)

data Action = Publish | Fast | Slow | Reclaim deriving (Eq, Show)
data Model = Model !Int !Int !Int !Int deriving Show

-- Independent discrete oracle: payload n occupies tick [n,n+1). The fast
-- reader needs one tick either side, the slow reader two past and zero future.
explore :: Int -> H.History String Int -> Model -> IO Int
explore 0 _ _ = pure 0
explore depth history model@(Model producer fast slow kept) = do
    counts <- traverse step [Publish,Fast,Slow,Reclaim]
    pure (sum counts)
  where
    step action = do
        (next,nextModel) <- case action of
            Publish -> do
                h <- right (H.publish (seconds (1%100)) producer history)
                pure (h,Model (producer+1) fast slow kept)
            Reclaim -> do
                let cutoff = min (fast-1) (slow-2)
                    (released,h) = H.reclaim history
                check ("discrete retirement oracle: " ++ show model)
                    (map H.payload released == [kept..cutoff-1] && H.retainedFrom h == tick cutoff)
                pure (h,Model producer fast slow cutoff)
            _ -> do
                let (name,current,before,after) = if action == Fast then ("fast",fast,1,1) else ("slow",slow,2,0)
                    target = current+1
                if target+after > producer then do
                    check "unpublished future is refused" $ case H.window name (tick target) history of
                        Left (H.FutureUnavailable _ _ :| []) -> True
                        _ -> False
                    pure (history,model)
                else do
                    batch <- right (H.window name (tick target) history)
                    check "reclaimed and complete history give identical reads"
                        (map H.payload (H.pieces batch) == [current-before..target+after-1])
                    h <- right (H.completeThrough name (tick target) history)
                    pure (h,if action == Fast then Model producer target slow kept else Model producer fast target kept)
        check "publication and consumer frontiers follow the independent oracle" $
            case nextModel of
                Model p f s _ -> H.publishedUntil next == tick p
                    && H.cursor "fast" next == Just (tick f) && H.cursor "slow" next == Just (tick s)
        count <- explore (depth-1) next nextModel
        pure (count+1)

type Polynomial = (Quantity Length Rational,Quantity Speed Rational,Quantity Acceleration Rational)

-- A 2.5 mm path: 50ms accelerate, 50ms cruise, 50ms decelerate, then rest.
-- Rest before and after motion is explicitly published by this test's producer.
polynomial :: Quantity Time Rational -> Polynomial
polynomial t
    | t < seconds 0 = (millimetres 0,millimetresPerSecond 0,millimetresPerSecondSquared 0)
    | t < seconds (1%20) = atLocal (millimetres 0) (millimetresPerSecond 0) (millimetresPerSecondSquared 500) t
    | t < seconds (1%10) = atLocal (millimetres (5%8)) (millimetresPerSecond 25) (millimetresPerSecondSquared 0) (difference t (seconds (1%20)))
    | t < seconds (3%20) = atLocal (millimetres (15%8)) (millimetresPerSecond 25) (millimetresPerSecondSquared (-500)) (difference t (seconds (1%10)))
    | otherwise = (millimetres (5%2),millimetresPerSecond 0,millimetresPerSecondSquared 0)
  where
    atLocal p v a u = (add p (acceleratedDistance v a u),advanceSpeed v a u,a)

position :: Quantity Time Rational -> Quantity Length Rational
position t = let (p,_,_) = polynomial t in p

streamedShaping :: IO ()
streamedShaping = do
    kernel <- right (S.kernel ((seconds 0,1) :| [(seconds (1%50),2)]))
    let S.Support before after = S.support kernel
        firstOutput = time (negate (inSeconds after))
        lastOutput = time (3%20+inSeconds before)
        append h = right (H.publish (seconds (1%100)) (polynomial (H.printTime (H.publishedUntil h))) h)
    needs <- right (H.requirements before after)
    initial <- foldM (\h _ -> append h) (H.empty (time (-1%50))) ([1,2] :: [Int])
        >>= right . H.register "shape" needs firstOutput
    let consume (h,n,retired) _ = do
            published <- append h
            ready <- right (H.readiness "shape" published)
            case ready of
                H.AwaitPublication -> pure (published,n,retired)
                H.Exhausted -> fail "producer unexpectedly closed during stream"
                H.ReadyThrough available -> do
                    let target = min available lastOutput
                    batch <- right (H.window "shape" target published)
                    let start = H.printTime (H.outputFrom batch)
                        duration = difference (H.printTime target) start
                        bounded t = case find (\p -> H.begins p <= H.at t && H.at t < H.ends p) (H.pieces batch) of
                            Nothing -> error ("missing published sample at " ++ show t)
                            Just p -> let (origin,speed,acceleration) = H.payload p
                                      in add origin (acceleratedDistance speed acceleration (difference t (H.printTime (H.begins p))))
                    if duration == seconds 0 then pure (published,n,retired) else do
                        forM_ [0,1%4,1%2,3%4] $ \fraction -> do
                            let t = add start (scale fraction duration)
                            check "incremental retained input gives exact whole-trajectory shaped output"
                                (S.shape kernel bounded t == S.shape kernel position t)
                        completed <- right (H.completeThrough "shape" target published)
                        let (released,retained) = H.reclaim completed
                        pure (retained,n+4,retired+length released)
    (final,count,released) <- foldM consume (initial,0 :: Int,0 :: Int) ([1..18] :: [Int])
    check "stream includes anticipatory onset and output tail" (H.cursor "shape" final == Just lastOutput && count > 0)
    check "stream actually reclaimed input while computing" (released > 0)
    putStrLn ("history/shaper: " ++ show count ++ " exact streamed observations equal whole-trajectory evaluation; reclaimed pieces=" ++ show released)

run :: IO ()
run = do
    needs <- right (H.requirements (seconds (1%100)) (seconds (1%50)))
    store <- foldM (\s n -> right (H.publish (seconds (1%100)) n s))
        (H.empty (time (-1%50))) ([0..11] :: [Int])
    subscribed <- right (H.register "shaper" needs (time 0) store)
    check "future support bounds generation" (H.readiness "shaper" subscribed == Right (H.ReadyThrough (time (2%25))))
    batch <- right (H.window "shaper" (time (1%25)) subscribed)
    check "window includes declared past and future" (H.inputFrom batch == time (-1%100) && H.inputUntil batch == time (3%50))
    check "window selects intersecting pieces" (map H.payload (H.pieces batch) == [1..7])
    advanced <- right (H.completeThrough "shaper" (time (1%25)) subscribed)
    let (freed,kept) = H.reclaim advanced
    check "only whole pieces before the retention boundary are reclaimed" (map H.payload freed == [0..4] && H.retainedFrom kept == time (3%100))
    check "reclamation is idempotent" (null (fst (H.reclaim kept)))
    check "future publication is required before advancement" $
        case H.completeThrough "shaper" (time (9%100)) kept of
            Left (H.FutureUnavailable _ _ :| []) -> True
            _ -> False
    check "producer closure does not invent future support" $
        H.readiness "shaper" (H.close kept) == H.readiness "shaper" kept
    check "closed producer rejects append" $
        case H.publish (seconds 1) 99 (H.close kept) of
            Left (H.ProducerClosed :| []) -> True
            _ -> False
    check "independent support errors accumulate" (H.requirements (seconds (-1)) (seconds (-2)) == Left (H.NegativePast :| [H.NegativeFuture]))
    check "read leaves progress unchanged" (H.cursor "shaper" subscribed == Just (time 0))
    check "consumer progress cannot regress" $ case H.completeThrough "shaper" (time 0) kept of
        Left (H.CursorRegression _ _ :| []) -> True
        _ -> False
    check "duplicate registration cannot overwrite progress" $ case H.register "shaper" needs (time (1%25)) kept of
        Left (H.DuplicateConsumer :| []) -> True
        _ -> False
    check "late subscriber cannot resurrect reclaimed history" $ case H.register "late" needs (time 0) kept of
        Left (H.HistoryUnavailable _ _ :| []) -> True
        _ -> False
    emptyBatch <- right (H.window "shaper" (time (1%25)) kept)
    check "empty output needs no speculative future" (null (H.pieces emptyBatch))
    retired <- right (H.retire "shaper" kept)
    check "no readers leaves all remaining data reclaimable" (length (fst (H.reclaim retired)) == 7)
    check "retired consumer is absent" (H.readiness "shaper" retired == Left (H.UnknownConsumer :| []))
    drained <- right (H.completeThrough "shaper" (time (2%25)) kept)
    check "waiting and exhausted publication are distinct"
        (H.readiness "shaper" drained == Right H.AwaitPublication
            && H.readiness "shaper" (H.close drained) == Right H.Exhausted)
    fastNeeds <- right (H.requirements (seconds (1%100)) (seconds (1%100)))
    slowNeeds <- right (H.requirements (seconds (1%50)) (seconds 0))
    seed <- foldM (\h n -> right (H.publish (seconds (1%100)) n h)) (H.empty (tick (-2))) [-2,-1]
        >>= right . H.register "fast" fastNeeds (tick 0)
        >>= right . H.register "slow" slowNeeds (tick 0)
    transitions <- explore 6 seed (Model 0 0 0 (-2))
    check "enumerated all publication/completion/reclamation interleavings" (transitions == 5460)
    forM_ [("HistoryForgery","past"),("HistoryPublicationForgery","publishedUntil")] $ \(name,field) -> do
        (exit,_,errors) <- readProcessWithExitCode "ghc"
            ["-v0","-fno-code","-XGHC2024","-isrc/core","-isrc/frontend","-isrc/motion","-isrc/backend","-isrc/runtime","-ireference","test/compile-fail/" ++ name ++ ".hs"] ""
        check ("opaque history boundary rejects " ++ name)
            (exit /= ExitSuccess && "does not export record field" `isInfixOf` errors && field `isInfixOf` errors)
    putStrLn "history: explicit lookahead, whole-piece reclamation and closed-producer boundaries passed"
    putStrLn "history: GHC rejects external record updates that forge support or publication"
    putStrLn ("history: " ++ show transitions ++ " transitions match independent two-consumer retention/read oracle")
    streamedShaping
