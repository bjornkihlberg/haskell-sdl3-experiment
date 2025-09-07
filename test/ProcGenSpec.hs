module ProcGenSpec (spec) where

import Control.Monad.IO.Class (liftIO)
import ProcGen qualified
import Test.Hspec (Spec)
import Test.Hspec qualified as Hspec

spec :: Spec
spec =
  Hspec.describe "procedural generation" do
    Hspec.it "backtracking search" do
      let mx :: ProcGen.SearchT Int IO Int
          mx = do
            a <- ProcGen.searchList [4, 7, 5]
            b <- ProcGen.searchList [5]
            let c = a + b
            ProcGen.ensure $ even c
            pure c
      actual :: Maybe Int <- liftIO $ ProcGen.runSearchT mx
      Hspec.shouldBe actual $ Just 12
