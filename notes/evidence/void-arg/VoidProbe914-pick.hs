{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- SPDX-License-Identifier: Apache-2.0
-- Preserved evidence for the void-arg note (VN-6 k3 arity variants).
module Main (main) where
import GHC.Exts
import GHC.IO (IO(..), unIO)
import Data.IORef
import System.IO.Unsafe (unsafePerformIO)
import System.Environment (getArgs)

counter :: IORef Int
counter = unsafePerformIO (newIORef 0)
{-# NOINLINE counter #-}

bump :: State# RealWorld -> State# RealWorld
bump s = case unIO (modifyIORef' counter (+1)) s of (# s', () #) -> s'
{-# NOINLINE bump #-}

cnt :: IO Int
cnt = readIORef counter

-- k = \x s -> x
k :: Int -> State# RealWorld -> Int#
k (I# x) _ = x
{-# NOINLINE k #-}
-- effectful k: \x s -> bump; x
kE :: Int -> State# RealWorld -> (# State# RealWorld, Int #)
kE x s = case bump s of s' -> (# s', x #)
{-# NOINLINE kE #-}

u2 :: (a -> State# RealWorld -> Int#) -> a -> State# RealWorld -> Int#
u2 f x s = f x s
{-# NOINLINE u2 #-}
u3 :: (a -> State# RealWorld -> r) -> a -> State# RealWorld -> r
u3 f x s = f x s
{-# NOINLINE u3 #-}

fident :: a -> a
fident x = x
{-# NOINLINE fident #-}

-- k3 x s = inner (inner is an action with an effect)
inner :: State# RealWorld -> (# State# RealWorld, Int #)
inner s = case bump s of s' -> (# s', 7 #)
{-# NOINLINE inner #-}
k3 :: Int -> State# RealWorld -> (State# RealWorld -> (# State# RealWorld, Int #))
k3 x _ = pick x
{-# NOINLINE k3 #-}
pick :: Int -> (State# RealWorld -> (# State# RealWorld, Int #))
pick x = if x > 100 then (\s -> (# s, 0 #)) else inner
{-# NOINLINE pick #-}

mkAct :: Int -> State# RealWorld -> Int#
mkAct (I# n) _ = n +# 35#
{-# NOINLINE mkAct #-}

-- multi-void: \x s t -> bump; x
k2v :: Int -> State# RealWorld -> State# RealWorld -> (# State# RealWorld, Int #)
k2v x s _ = case bump s of s' -> (# s', x #)
{-# NOINLINE k2v #-}
-- leading void then lane
kl :: State# RealWorld -> Int -> (# State# RealWorld, Int #)
kl s x = case bump s of s' -> (# s', x #)
{-# NOINLINE kl #-}
-- unboxed tuple of voids formal (one void arg post-unarise)
kt :: Int -> (# State# RealWorld, State# RealWorld #) -> (# State# RealWorld, Int #)
kt x (# s, _ #) = case bump s of s' -> (# s', x #)
{-# NOINLINE kt #-}
-- interleaved void between lanes
kv :: Int -> State# RealWorld -> Int -> (# State# RealWorld, Int #)
kv x s y = case bump s of s' -> (# s', x + y #)
{-# NOINLINE kv #-}
uv :: (Int -> State# RealWorld -> Int -> (# State# RealWorld, Int #)) -> Int -> Int -> State# RealWorld -> (# State# RealWorld, Int #)
uv f x y s = f x s y
{-# NOINLINE uv #-}

apV :: (State# RealWorld -> (# State# RealWorld, a #)) -> IO a
apV f = IO f
{-# NOINLINE apV #-}

report :: String -> IO () -> IO ()
report name act = do
  writeIORef counter 0
  putStr (name ++ "=")
  act
  putStrLn ""

main :: IO ()
main = do
  [a] <- getArgs
  let n = read a :: Int
  report "uk" $ putStr (show (I# (u2 k n realWorld#)))
  report "fk" $ putStr (show (I# (fident k n realWorld#)))
  report "ek" $ let p = k n in putStr (show (I# (p realWorld#)))
  report "pu" $ let pu = k n in putStr (show (I# (fident pu realWorld#)))
  report "iu" $ do
    act <- IO (\s -> (# s, u3 k3 n realWorld# #))
    c0 <- cnt
    v <- apV act
    c1 <- cnt
    putStr (show c0 ++ "," ++ show v ++ "," ++ show c1)
  report "gu" $ do
    let p = fident kE n
    c0 <- cnt
    v <- apV p
    c1 <- cnt
    putStr (show c0 ++ "," ++ show v ++ "," ++ show c1)
  report "entry" $ putStr (show (I# (u2 mkAct n realWorld#)))
  report "mv" $ do
    let p = fident k2v n realWorld#
    c0 <- cnt
    v <- apV p
    c1 <- cnt
    putStr (show c0 ++ "," ++ show v ++ "," ++ show c1)
  report "lv" $ do
    v <- apV (\s -> fident kl s n)
    c1 <- cnt
    putStr (show v ++ "," ++ show c1)
  report "tv" $ do
    v <- apV (\s -> fident kt n (# s, s #))
    c1 <- cnt
    putStr (show v ++ "," ++ show c1)
  report "iv" $ do
    v <- apV (uv kv n 5)
    c1 <- cnt
    putStr (show v ++ "," ++ show c1)
