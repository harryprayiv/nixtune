module Main (main) where

import ApiSpec qualified
import MachineSpec qualified
import PaceSpec qualified
import ProbeSpec qualified
import PsqlSpec qualified
import ReportSpec qualified
import Test.Hspec (hspec)
import WalkSpec qualified

main :: IO ()
main = hspec $ do
  PaceSpec.spec
  MachineSpec.spec
  ProbeSpec.spec
  WalkSpec.spec
  PsqlSpec.spec
  ReportSpec.spec
  ApiSpec.spec