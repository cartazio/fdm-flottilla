-- Author: Carter Schonwald
module Main (main) where

import BrakingProbe qualified
import HeadKinematicsLaws qualified
import FrameLaws qualified

main :: IO ()
main = BrakingProbe.run >> HeadKinematicsLaws.run >> FrameLaws.run
