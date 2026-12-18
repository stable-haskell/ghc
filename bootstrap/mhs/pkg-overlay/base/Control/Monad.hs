module Control.Monad
  ( module Control.Monad.Internal
  , mapM, mapM_, forM, forM_, sequence, sequence_, msum
  , zipWithM, zipWithM_, foldM, foldM_, (<$!>)
  ) where

import qualified Prelude ()
import Control.Applicative (Applicative)
import Control.Monad.Internal hiding
  (mapM, mapM_, forM, forM_, sequence, sequence_, msum,
   zipWithM, zipWithM_, foldM, foldM_)
import Data.Foldable
  (Foldable, foldlM, forM_, mapM_, msum, sequence_, sequenceA_)
import Data.Function (($!))
import Data.List.Internal (zipWith)
import Data.Traversable (forM, mapM, sequence, sequenceA)

foldM :: (Foldable t, Monad m) => (b -> a -> m b) -> b -> t a -> m b
foldM = foldlM

foldM_ :: (Foldable t, Monad m) => (b -> a -> m b) -> b -> t a -> m ()
foldM_ f z xs = void (foldlM f z xs)

zipWithM :: Applicative f => (a -> b -> f c) -> [a] -> [b] -> f [c]
zipWithM f xs ys = sequenceA (zipWith f xs ys)

zipWithM_ :: Applicative f => (a -> b -> f c) -> [a] -> [b] -> f ()
zipWithM_ f xs ys = sequenceA_ (zipWith f xs ys)

infixl 4 <$!>

(<$!>) :: Monad m => (a -> b) -> m a -> m b
f <$!> action = action >>= \x -> return $! f x
