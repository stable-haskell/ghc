-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main where

import Control.Exception (evaluate)
import Data.IORef (IORef, newIORef, readIORef)
import GHC.Exts
import GHC.IO (IO (..))
import System.Mem.StableName (eqStableName, makeStableName)

data Leaf = Leaf Int#
data Pair = Pair Leaf Leaf

-- Keep the region outside the graph passed to either compactAdd primop.
data Copied a = Copied Compact# a

{-# NOINLINE mkLeaf #-}
mkLeaf :: Int# -> Leaf
mkLeaf n = Leaf n

{-# NOINLINE mkPair #-}
mkPair :: Leaf -> Leaf -> Pair
mkPair a b = Pair a b

-- Store the lazy application before its first force. Neither this annotation
-- nor a later IORef read proves that compiled output retains an ordinary IND:
-- fresh producer/JSTG dataflow inspection is required for that branch claim.
{-# NOINLINE newStored #-}
newStored :: Int# -> IO (IORef Leaf)
newStored n = newIORef (mkLeaf n)

{-# NOINLINE reread #-}
reread :: IORef a -> IO a
reread cell = readIORef cell

require :: String -> Bool -> IO ()
require label ok = if ok then pure () else error label

leafValue :: Leaf -> Int
leafValue (Leaf n) = I# n

{-# NOINLINE prepareStored #-}
prepareStored :: IO (IORef Leaf)
prepareStored = do
  cell <- newStored 37#
  first <- reread cell
  settled <- evaluate first
  require "initial leaf payload" (leafValue settled == 37)
  pure cell

{-# NOINLINE addPlain #-}
addPlain :: a -> IO (Copied a)
addPlain graph = IO $ \s0 -> case compactNew# 0## s0 of
  (# s1, region #) -> case compactAdd# region graph s1 of
    (# s2, copied #) -> (# s2, Copied region copied #)

{-# NOINLINE addSharing #-}
addSharing :: a -> IO (Copied a)
addSharing graph = IO $ \s0 -> case compactNew# 0## s0 of
  (# s1, region #) -> case compactAddWithSharing# region graph s1 of
    (# s2, copied #) -> (# s2, Copied region copied #)

{-# NOINLINE copyGraph #-}
copyGraph :: Bool -> a -> IO (Copied a)
copyGraph sharing graph =
  if sharing then addSharing graph else addPlain graph

{-# NOINLINE contains #-}
contains :: Compact# -> a -> IO Bool
contains region value = IO $ \s0 -> case compactContains# region value s0 of
  (# s1, bit #) -> (# s1, isTrue# (bit ==# 1#) #)

checkOriginal :: IORef Leaf -> IO ()
checkOriginal cell = do
  original <- reread cell
  require "original leaf payload unchanged" (leafValue original == 37)

checkRoot :: Bool -> IO ()
checkRoot sharing = do
  cell <- prepareStored
  -- Deliberately do not case/evaluate this second read before compaction.
  root <- reread cell
  result <- copyGraph sharing root
  case result of
    Copied region copied -> do
      require "copied root payload" (leafValue copied == 37)
      member <- contains region copied
      require "copied root membership" member
      checkOriginal cell
  putStrLn (if sharing
    then "ok settled root copies with sharing"
    else "ok settled root copies without sharing")

checkChildren :: Bool -> IO ()
checkChildren sharing = do
  cell <- prepareStored
  left <- reread cell
  right <- reread cell
  -- Force ONLY the Pair root, leaving its reread children unentered here.
  case mkPair left right of
    root@(Pair _ _) -> do
      result <- copyGraph sharing root
      case result of
        Copied region copied@(Pair a b) -> do
          require "copied child payloads"
            (leafValue a == 37 && leafValue b == 37)
          rootMember <- contains region copied
          leftMember <- contains region a
          rightMember <- contains region b
          require "copied pair and child membership"
            (rootMember && leftMember && rightMember)
          if sharing then do
            nameA <- makeStableName a
            nameB <- makeStableName b
            require "shared copied children retain identity"
              (eqStableName nameA nameB)
          else pure ()
          -- Plain copying has no assertion that the child identities differ.
          checkOriginal cell
  putStrLn (if sharing
    then "ok settled children copy with sharing and preserve identity"
    else "ok settled children copy without sharing")

main :: IO ()
main = do
  checkRoot False
  checkRoot True
  checkChildren False
  checkChildren True
