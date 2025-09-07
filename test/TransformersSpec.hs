module TransformersSpec (spec) where

import Control.Applicative (Alternative, (<|>))
import Control.Applicative qualified as Applicative
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Cont (ContT (..), evalContT)
import Control.Monad.Trans.Maybe (MaybeT (runMaybeT))
import Control.Monad.Trans.Select (SelectT (SelectT), runSelectT)
import Data.Monoid (Alt (..))
import Test.Hspec (Spec)
import Test.Hspec qualified as Hspec

spec :: Spec
spec =
  Hspec.describe "transformers" do
    Hspec.it "SelectT amb experiment" do
      let
        amb :: forall a f r. (Alternative f) => [a] -> SelectT r f a
        amb xs = SelectT \k ->
          let loop :: [a] -> f a = \case
                [] -> Applicative.empty
                h : t -> (h <$ k h) <|> loop t
           in loop xs

        mx :: SelectT Bool (MaybeT IO) (String, String)
        mx = do
          eng :: String <- amb ["Huey", "Dewey", "Fnatte", "Louie"]
          swe :: String <- amb ["Knatte", "Fnatte", "Tjatte"]
          pure (eng, swe)

      actual <- liftIO $ runMaybeT $ runSelectT mx (\(x, y) -> if x == y then pure undefined else Applicative.empty)
      Hspec.shouldBe actual (Just ("Fnatte", "Fnatte"))

    Hspec.it "ContT amb 1" do
      let
        amb :: forall t a m r. (Foldable t, Alternative m) => t a -> ContT r m a
        amb xs = ContT \k -> getAlt $ foldMap (Alt . k) xs

        ensure :: (Alternative f) => Bool -> ContT r f ()
        ensure x = ContT \k -> if x then k () else Applicative.empty

        mx :: ContT r [] (String, String)
        mx = do
          eng :: String <- amb @[] ["Huey", "Dewey", "Fnatte", "Louie"]
          swe :: String <- amb @[] ["Knatte", "Fnatte", "Tjatte", "Huey"]
          ensure (eng == swe)
          pure (eng, swe)

      let actual = evalContT mx

      Hspec.shouldBe actual [("Huey", "Huey"), ("Fnatte", "Fnatte")]
