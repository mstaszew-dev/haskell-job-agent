module Main (main) where

import ApplicationsSpec qualified
import BrowserSpec qualified
import CdpSpec qualified
import LiveApplySpec qualified
import MongoConnectSpec qualified
import SmokeSpec qualified
import Test.Hspec

main :: IO ()
main = hspec (MongoConnectSpec.spec >> ApplicationsSpec.spec >> CdpSpec.spec >> BrowserSpec.spec >> SmokeSpec.spec >> LiveApplySpec.spec)
