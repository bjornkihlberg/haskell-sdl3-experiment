module DunaiSpec (spec) where

import Control.Arrow ((>>>))
import Control.Monad.IO.Class (liftIO)
import Data.MonadicStreamFunction qualified as Dunai
import Data.MonadicStreamFunction.Core qualified as Dunai.Core
import Test.Hspec (Spec)
import Test.Hspec qualified as Hspec

spec :: Spec
spec =
  Hspec.describe "reactimation architecture" do
    Hspec.it "experimentation" do
      let
        sf0 :: Dunai.Core.MSF IO () [String]
        sf0 = Dunai.constM (pure ["Huey", "Dewey", "Louie"])
        sf1 :: Dunai.Core.MSF IO () (Maybe String)
        sf1 = sf0 >>> Dunai.fifo

      actual :: [Maybe String] <- liftIO $ Dunai.embed sf1 [(), (), (), ()]

      let
        expected :: [Maybe String]
        expected = [Just "Huey", Just "Dewey", Just "Louie", Just "Huey"]

      Hspec.shouldBe actual expected
