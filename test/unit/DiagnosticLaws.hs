{-# LANGUAGE OverloadedStrings #-}
module DiagnosticLaws (run) where

import Fleetholm.Reference.Command
import Fleetholm.Reference.Diagnostic
import Fleetholm.Reference.Transactional qualified as T
import Fleetholm.Reference.Retaining qualified as R
import Control.Monad (unless)
import Data.List.NonEmpty (NonEmpty (..))
import Fleetholm.Diagnostic qualified as D

assert :: String -> Bool -> IO ()
assert label ok = unless ok (fail label)

run :: IO ()
run = do
    let loc = D.Span (D.Source "configuration" 1) 1 2
        notice = D.Diagnostic D.Warning loc "notice" "retained warning"
        fault1 = D.Diagnostic D.Error loc "first" "first error"
        fault2 = D.Diagnostic D.Error loc "second" "second error"
        reports = [D.Report [notice] (Right (3 :: Int)), D.Report [notice] (Left (fault1 :| [fault2]))]
    mapM_ (\r -> assert "report-to-validation round trip preserves all diagnostics"
        (D.runValidation (D.fromReport r) == r)) reports
    assert "independent dependent-stage reports retain warnings and accumulate errors"
        (D.runValidation ((,) <$> D.fromReport (D.Report [notice] (Left (fault1 :| []) :: Either (NonEmpty D.Diagnostic) Int))
            <*> D.fromReport (D.Report [] (Left (fault2 :| []) :: Either (NonEmpty D.Diagnostic) Int)))
            == D.Report [notice] (Left (fault1 :| [fault2])))
    let w = Warning "source" "warning before failure"
        e1 = Diagnostic "X" "first invalid field"
        e2 = Diagnostic "F" "second invalid field"
        a = warning w *> failure e1 :: Validate Int
        b = failure e2 :: Validate Int
    assert "independent errors accumulate and warning survives"
        (runValidate ((,) <$> a <*> b) == ([w], Left (e1 :| [e2])))
    assert "applicative identity preserves diagnostics"
        (runValidate (pure id <*> a) == runValidate a)
    let functions = warning w *> pure (+ 1)
        values = [pure 2, a, b]
    mapM_ (\v -> assert "applicative composition with errors and warnings"
        (runValidate (pure (.) <*> functions <*> pure (* 2) <*> v)
            == runValidate (functions <*> (pure (* 2) <*> v)))) values
    let start = Modal Absolute 10 20
        input = MoveSyntax (Just 25) (Just 60)
        policy = Policy 0 100 50
        expected = Motion 10 25 50
        clipped = Warning "F" "feed limited by configured maximum"
    assert "transactional elaboration clamps with a retained warning"
        (T.run start (T.elaborate policy input)
            == ([clipped], Right (expected, Modal Absolute 25 50)))
    assert "retaining candidate agrees on successful elaboration"
        (R.run start (R.elaborate policy input)
            == ([clipped], (Right expected, Modal Absolute 25 50)))
    let bad = MoveSyntax (Just 200) (Just (-1))
    assert "invalid independent fields both reported"
        (case runValidate (validate policy start bad) of
            (_, Left (_ :| [_])) -> True
            _ -> False)
    let fault = Diagnostic "downstream" "synthetic late rejection"
        transaction = T.elaborate policy input >> T.reject fault
        retaining = R.elaborate policy input >> R.reject fault
    assert "transactional candidate discards tentative state, preserves warnings"
        (T.run start (transaction :: T.Elaborate ()) == ([clipped], Left (fault :| [])))
    assert "retaining candidate returns tentative state with failure and warnings"
        (R.run start (retaining :: R.Elaborate ())
            == ([clipped], (Left (fault :| []), Modal Absolute 25 50)))
    let relative = Modal Relative 10 20
    assert "relative syntax elaborates against modal position"
        (T.run relative (T.elaborate policy (MoveSyntax (Just 5) Nothing))
            == ([], Right (Motion 10 15 20, Modal Relative 15 20)))
    putStrLn "diagnostics: accumulating validation, applicative laws, modal elaboration, warning retention and failure-state alternatives passed"
