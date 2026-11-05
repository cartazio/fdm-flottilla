{-# LANGUAGE OverloadedStrings #-}
-- A second, relative-path frontend witnesses composition independently of G-code.
-- Author: Carter Schonwald
module CompositionLaws (run) where

import Fleetholm.Reference.Composition qualified as C
import Control.Monad (forM_, unless)
import Data.Void (Void)
import Fleetholm.Diagnostic
import Fleetholm.IR qualified as IR

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

here :: Span
here = Span (Source "relative-path" 1) 1 2

-- Input is a path of relative XYZE displacements, not reified Haskell effects.
type Path = [Located (IR.XYZE Double)]

path :: [IR.XYZE Double] -> Path
path = map (Located here)

target :: Span -> IR.Position -> IR.XYZE Double -> Validate IR.Position
target loc start delta = notice *> result
  where
    notice | all (== 0) delta = warning loc "stationary" "zero displacement retained"
           | otherwise = pure ()
    result = maybe (failure loc "overflow" "relative target must be finite") pure
        (IR.position ((+) <$> IR.coordinates start <*> delta))

-- Alternative A: return a complete fragment. This frontend threads its own
-- temporary position while constructing that fragment.
fragment :: C.Fragment IR.FeedRate Path
fragment start feed = go start [] []
  where
    go _ warnings nodes [] = Report warnings (Right (feed, IR.Program (reverse nodes)))
    go pos warnings nodes (Located loc delta : rest) = case runValidation (target loc pos delta) of
        Report notes (Left errors) -> Report (warnings ++ notes) (Left errors)
        Report notes (Right next) -> go next (warnings ++ notes)
            (Located loc (IR.Move (IR.Motion next feed)) : nodes) rest

-- Alternative B: ordinary Haskell control flow in an opaque newtype. Every
-- iteration observes the compiler's cursor after preceding emitted movement.
walk :: Path -> C.Frontend IR.FeedRate ()
walk deltas = forM_ deltas $ \(Located loc delta) -> do
    feed <- C.local
    C.liftCompile $ do
        pos <- C.position
        next <- C.check (target loc pos delta)
        C.emit (Located loc (IR.Move (IR.Motion next feed)))

wordsOf :: Int -> [a] -> [[a]]
wordsOf 0 _ = [[]]
wordsOf n alphabet = [x : xs | x <- alphabet, xs <- wordsOf (n - 1) alphabet]

success :: Report a -> IO a
success (Report _ (Right value)) = pure value
success report = fail (show (reportDiagnostics report))

targets :: IR.Program Void -> [(IR.XYZE Double, Double)]
targets (IR.Program nodes) =
    [(IR.coordinates (IR.target move), IR.millimetersPerSecond (IR.speed move))
    | Located _ (IR.Move move) <- nodes]

run :: IO ()
run = do
    fast <- maybe (fail "fast") pure (IR.feedRate 10)
    slow <- maybe (fail "slow") pure (IR.feedRate 2)
    p10 <- maybe (fail "p10") pure (IR.position (IR.XYZE 10 0 0 0))
    p20 <- maybe (fail "p20") pure (IR.position (IR.XYZE 20 0 0 0))
    let native = C.emit (Located here (IR.Move (IR.Motion p20 slow)))
        one = path [IR.XYZE 1 0 0 0]
        fragments = C.run p10 $ do
            native
            C.expand fragment fast one
        emitted = C.run p10 $ do
            native
            (_, state) <- C.withFrontend fast (walk one)
            pure state
    check "both ownership interfaces observe native movement" (fragments == emitted)
    (_, pos, output) <- success emitted
    check "native X20 then relative X1 emits X21 with frontend-local feed"
        (IR.coordinates pos == IR.XYZE 21 0 0 0
            && targets output == [(IR.XYZE 20 0 0 0,2),(IR.XYZE 21 0 0 0,10)])
    let alphabet = [IR.XYZE (-2) 0 0 0, IR.XYZE 0 0 0 0,
                    IR.XYZE 2 0 0 0, IR.XYZE 0 1 0 1]
        cases = concatMap (`wordsOf` alphabet) [0 .. 4]
    forM_ cases $ \deltas -> do
        let input = path deltas
            a = C.run p10 (C.expand fragment fast input)
            b = C.run p10 $ snd <$> C.withFrontend fast (walk input)
        check "fragment and effect frontend agree on outputs, state and warnings" (a == b)
        forM_ [0 .. length input] $ \cut -> do
            let (left, right) = splitAt cut input
                split = C.run p10 $ do
                    state <- C.expand fragment fast left
                    C.expand fragment state right
            check "successful source partitioning preserves the complete report" (a == split)
    (_, _, interleaved) <- success $ C.run IR.origin $ do
        (_, feedA) <- C.withFrontend fast (walk one)
        (_, feedB) <- C.withFrontend slow (walk one)
        _ <- C.withFrontend feedA (walk one)
        C.withFrontend feedB (walk one)
    check "two frontend-local states share movement but retain distinct feeds"
        (targets interleaved == [(IR.XYZE 1 0 0 0,10),(IR.XYZE 2 0 0 0,2),
            (IR.XYZE 3 0 0 0,10),(IR.XYZE 4 0 0 0,2)])
    ((observed, updated), finalPos, _) <- success $ C.run p10 $ do
        C.withFrontend fast $ do
            C.putLocal slow
            walk one
            C.liftCompile C.position
    check "frontend-local mutation is returned without becoming shared cursor state"
        (updated == slow && observed == finalPos && IR.coordinates finalPos == IR.XYZE 11 0 0 0)
    pause <- maybe (fail "duration") pure (IR.duration 0.25)
    (_, stationary, stationaryOutput) <- success $ C.run p10 $ do
        C.emit (Located here (IR.Dwell pause))
        C.emit (Located here IR.Barrier)
    check "non-motion output retains cursor and remains in emitted program"
        (stationary == p10 && case stationaryOutput of
            IR.Program [Located _ (IR.Dwell _), Located _ IR.Barrier] -> True
            _ -> False)
    let bad = path [pure 0, IR.XYZE 1.7e308 0 0 0, IR.XYZE 1.7e308 0 0 0]
        badA = C.run IR.origin (C.expand fragment fast bad)
        badB = C.run IR.origin $ snd <$> C.withFrontend fast (walk bad)
    check "failure gives the same warnings/errors and no tentative output" (badA == badB)
    check "warning before failure survives" (length (reportWarnings badB) == 1)
    check "overflow failed" (case badB of Report _ (Left _) -> True; _ -> False)
    (_, acceptedPos, acceptedOutput) <- success $ C.run IR.origin
        (C.expand fragment fast (take 2 bad))
    let suffix = C.run acceptedPos (C.expand fragment fast (drop 2 bad))
    check "separate acceptance boundary retains successful prefix outside failed run"
        (length (targets acceptedOutput) == 2
            && case suffix of Report _ (Left _) -> True; _ -> False)
    let beforeFailure = C.run p10 $ do
            native
            C.expand fragment fast bad
    check "fragment atomicity does not create an inner commit boundary"
        (case beforeFailure of Report _ (Left _) -> True; _ -> False)
    putStrLn "composition: native/relative input interleaving, separate local states, fragment/emission agreement"
    putStrLn "composition: warnings survive; tentative output fails atomically; accepted prefixes require separate runs"
