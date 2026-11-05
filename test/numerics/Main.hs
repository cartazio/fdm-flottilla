-- Author: Carter Schonwald
module Main (main) where

import BrakingProbe qualified
import HeadKinematicsLaws qualified

main :: IO ()
main = BrakingProbe.run >> HeadKinematicsLaws.run
