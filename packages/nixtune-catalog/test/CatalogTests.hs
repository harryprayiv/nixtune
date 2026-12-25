module Main (main) where

import AnalyseSpec qualified
import ApiSpec qualified
import AskSpec qualified
import JsonSpec qualified
import FlacSpec qualified
import IdentifySpec qualified
import MachineSpec qualified
import NameSpec qualified
import PaceSpec qualified
import LevelsSpec qualified
import PrintSpec qualified
import ProbeSpec qualified
import PsqlSpec qualified
import ReportSpec qualified
import RetagSpec qualified
import SettingsSpec qualified
import ShelveSpec qualified
import SoundSpec qualified
import Test.Hspec (hspec)
import TidySpec qualified
import VerdictSpec qualified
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
  SettingsSpec.spec
  LevelsSpec.spec
  PrintSpec.spec
  AskSpec.spec
  VerdictSpec.spec
  NameSpec.spec
  ShelveSpec.spec
  FlacSpec.spec
  IdentifySpec.spec
  RetagSpec.spec
  TidySpec.spec