module ProcGen (
  SearchT,
  searchList,
  ensure,
  runSearchT,
) where

import Control.Applicative qualified as Applicative
import Control.Monad.Trans.Cont (ContT (ContT), evalContT)
import Control.Monad.Trans.Maybe (MaybeT (runMaybeT))

type SearchT r m = ContT r (MaybeT m)

searchList :: forall a m r. (Monad m) => [a] -> SearchT r m a
searchList xs = ContT \k ->
  let loop :: [a] -> MaybeT m r
      loop = \case
        [] -> Applicative.empty
        h : t -> k h Applicative.<|> loop t
   in loop xs

ensure :: (Monad m) => Bool -> SearchT r m ()
ensure x = ContT \k ->
  if x then k () else Applicative.empty

runSearchT :: (Monad m) => SearchT r m r -> m (Maybe r)
runSearchT = runMaybeT . evalContT

-- https://hackage-content.haskell.org/package/random-1.3.1/docs/System-Random.html#v:uniformShuffleList
