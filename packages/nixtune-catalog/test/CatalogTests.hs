module Main (main) where

import AnalyseSpec qualified
import ApiSpec qualified
import JsonSpec qualified
import MachineSpec qualified
import PaceSpec qualified
import ProbeSpec qualified
import PsqlSpec qualified
import ReportSpec qualified
import SoundSpec qualified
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
  JsonSpec.spec
  SoundSpec.spec
  AnalyseSpec.spec
  ApiSpec.spec