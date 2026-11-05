{-# LANGUAGE RoleAnnotations #-}
-- Duration estimates and single-flight sample correlation. Author: Carter Schonwald
module Fleetholm.Runtime.RoundTrip
    ( Initialization (..), Config, config, ConfigProblem (..)
    , Estimate, start, timeout, Statistics, statistics, mean, deviation
    , SampleProblem (..), sample, backoff
    , Sampling, noSample, transmitted, replayed, acknowledged
    ) where

import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics
import Fleetholm.Runtime.Reliable qualified as R
import Data.List.NonEmpty (NonEmpty (..))

data Initialization = MeasuredFirst | TenfoldFirst deriving (Eq, Show)
data Config = Config !Initialization !(Quantity Time Rational) !(Quantity Time Rational)
    !(Quantity Time Rational) deriving (Eq, Show)
data ConfigProblem = NonPositiveMinimum | NonPositiveMaximum | ReversedBounds
    | NonPositiveGranularity deriving (Eq, Show)

-- These are estimator policy inputs, not measurements of transport guarantees.
config :: Initialization -> Quantity Time Rational -> Quantity Time Rational
    -> Quantity Time Rational -> Either (NonEmpty ConfigProblem) Config
config initialization lower upper granularity = case
    [NonPositiveMinimum | lower <= seconds 0] ++ [NonPositiveMaximum | upper <= seconds 0]
    ++ [ReversedBounds | lower > upper] ++ [NonPositiveGranularity | granularity <= seconds 0] of
        [] -> Right (Config initialization lower upper granularity)
        p:ps -> Left (p :| ps)

data Statistics = Statistics !(Quantity Time Rational) !(Quantity Time Rational) deriving (Eq, Show)
data Estimate = Estimate !Config !(Maybe Statistics) !(Quantity Time Rational) deriving (Eq, Show)
mean, deviation :: Statistics -> Quantity Time Rational
mean (Statistics m _) = m
deviation (Statistics _ d) = d
statistics :: Estimate -> Maybe Statistics
statistics (Estimate _ observed _) = observed
timeout :: Estimate -> Quantity Time Rational
timeout (Estimate _ _ t) = t

start :: Config -> Estimate
start configuration@(Config _ lower _ _) = Estimate configuration Nothing lower

data SampleProblem = NegativeRoundTrip deriving (Eq, Show)

-- Statistics consume the old mean together: d'=(3d+|m-r|)/4, m'=(7m+r)/8.
-- Zero is a valid coarse-clock observation; absence of measurements is explicit.
sample :: Quantity Time Rational -> Estimate -> Either SampleProblem Estimate
sample delta (Estimate configuration@(Config initialization lower upper granularity) previous _)
    | delta < seconds 0 = Left NegativeRoundTrip
    | otherwise = Right (Estimate configuration (Just next) retry)
  where
    next = case previous of
        Nothing -> Statistics (scale (case initialization of MeasuredFirst -> 1; TenfoldFirst -> 10) delta) (scale (1/2) delta)
        Just (Statistics m d) -> Statistics (scale (1/8) (add (scale 7 m) delta))
            (scale (1/4) (add (scale 3 d) (seconds (abs (inSeconds (difference m delta))))))
    retry = max lower (min upper (add (mean next) (max granularity (scale 4 (deviation next)))))

-- Timeout backoff does not fabricate a sample or alter its statistics.
backoff :: Estimate -> Estimate
backoff (Estimate configuration@(Config _ _ upper _) observed current) =
    Estimate configuration observed (min upper (scale 2 current))

type role Sampling nominal
newtype Sampling link = Sampling (Maybe (R.Ticket link,C.Instant C.Host)) deriving (Eq, Show)

noSample :: Sampling link
noSample = Sampling Nothing

-- Record the completion of an ORIGINAL transmission; the caller supplies that
-- evidence. Merely issuing a ledger entry or scheduling a write is insufficient.
-- Keep one selected frame's own completion time, even for a cumulative ACK.
transmitted :: R.Entry link a -> C.Instant C.Host -> Sampling link -> Sampling link
transmitted entry completed (Sampling Nothing) = Sampling (Just (R.ticket entry,completed))
transmitted _ _ selected = selected

-- Any replay makes a current observation ambiguous. The caller must invoke this
-- before attempting replay, including a failed/partial replay write. Subsequent
-- original sends may arm a fresh probe. This does not implement retry policy.
replayed :: Sampling link -> Sampling link
replayed _ = noSample

-- Consume a probe only when the ledger first accepts its selected ticket.
-- Notification eligibility and duplicate ACKs do not supply fresh acceptance.
-- Freshness inherits the established ledger's connection/sequence assumptions.
acknowledged :: C.Instant C.Host -> R.Receipt link a -> Sampling link
    -> Either SampleProblem (Maybe (Quantity Time Rational),Sampling link)
acknowledged now receipt selected@(Sampling probe) = case probe of
    Just (ticket,completed) | any ((== ticket) . R.ticket) (R.accepted receipt) ->
        let delta = C.elapsed now completed
        in if delta < seconds 0 then Left NegativeRoundTrip else Right (Just delta,noSample)
    _ -> Right (Nothing,selected)
