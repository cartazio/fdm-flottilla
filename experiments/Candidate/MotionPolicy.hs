-- Shared meaning for piecewise acceleration admission. Author: Carter Schonwald
module Candidate.MotionPolicy (JoinPolicy (..)) where

-- A piecewise acceleration bound alone says nothing about velocity jumps.
-- Choose whether such jumps are retained warnings or admission failures.
data JoinPolicy = WarnVelocityJumps | RequireContinuousVelocity deriving (Eq, Show)
