-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE UnboxedTuples #-}
module Main (main) where

import Control.Concurrent (forkIO, forkIOWithUnmask, killThread, myThreadId, yield)
import Control.Concurrent.MVar
  ( MVar, newEmptyMVar, putMVar, readMVar, takeMVar, tryPutMVar, tryReadMVar )
import Control.Exception
  ( Exception, bracket, catch, evaluate, mask_, throwIO, toException, try, uninterruptibleMask_ )
import Control.Monad (unless)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import GHC.Conc.Sync (BlockReason (BlockedOnException, BlockedOnMVar), ThreadId (..), ThreadStatus (..), threadStatus)
import GHC.Exts (Int (I#))
import GHC.IO (IO (..))
import KillThreadEntry (killThreadEntry)
import System.Mem.StableName (eqStableName, makeStableName)
import System.Timeout (timeout)

data Probe = Probe deriving (Show)

instance Exception Probe

emit :: String -> Int -> IO ()
emit name value = putStrLn (name ++ "=" ++ show value)

require :: String -> Bool -> IO ()
require message ok = unless ok (throwIO (userError message))

within :: String -> IO a -> IO a
within label action = do
  result <- timeout 2000000 action
  case result of
    Nothing -> throwIO (userError ("timeout: " ++ label))
    Just value -> pure value

awaitStatus :: String -> ThreadId -> (ThreadStatus -> Bool) -> IO ThreadStatus
awaitStatus label tid predicate = within label loop
  where
    loop = do
      status <- threadStatus tid
      if predicate status
        then pure status
        else yield >> loop

invoke :: ThreadId -> IORef Int -> Int -> IO (IORef Int, Int)
invoke (ThreadId tid) live (I# value) =
  IO $ \state0 ->
    case killThreadEntry tid (toException Probe) live value state0 of
      (# state1, returned, answer #) -> (# state1, (returned, I# answer) #)

reportResult :: String -> IORef Int -> Int -> (IORef Int, Int) -> IO ()
reportResult label expectedRef expectedWord (returnedRef, actualWord) = do
  _ <- evaluate returnedRef
  expectedName <- makeStableName expectedRef
  returnedName <- makeStableName returnedRef
  let sameRef = eqStableName expectedName returnedName
  emit (label ++ ".ref") (if sameRef then 1 else 0)
  emit (label ++ ".word") actualWord
  require (label ++ ": returned reference identity") sameRef
  require (label ++ ": returned word") (actualWord == expectedWord)

deadTarget :: IO ()
deadTarget = bracket (forkIO (pure ())) killThread $ \target -> do
  _ <- awaitStatus "dead target completion" target (== ThreadFinished)
  live <- newIORef 37
  result <- invoke target live 4099
  reportResult "dead" live 4106 result

selfKill :: String -> Int -> IO ()
selfKill label mode = do
  target <- myThreadId
  live <- newIORef 37
  after <- newIORef (0 :: Int)
  let action = do
        _ <- invoke target live 41
        modifyIORef' after (+ 1)
  outcome <- (try $ case mode of
    0 -> action
    1 -> mask_ action
    _ -> uninterruptibleMask_ action) :: IO (Either Probe ())
  postCount <- readIORef after
  let caught = case outcome of
        Left Probe -> 1
        Right _ -> 0
  emit (label ++ ".caught") caught
  emit (label ++ ".post") postCount
  require (label ++ ": self-kill caught Probe") (caught == 1)
  require (label ++ ": code after self-kill did not run") (postCount == 0)

blockedTarget :: MVar () -> MVar () -> MVar () -> MVar () -> IO ThreadId
blockedTarget ready gate never caught =
  forkIOWithUnmask $ \unmask -> do
    (uninterruptibleMask_ (putMVar ready () >> takeMVar gate)
      >> unmask (takeMVar never >> pure ()))
      `catch` \Probe -> putMVar caught ()

blockedDelivery :: IO ()
blockedDelivery = do
  ready <- newEmptyMVar
  gate <- newEmptyMVar
  never <- newEmptyMVar
  caught <- newEmptyMVar
  outcome <- newEmptyMVar
  after <- newIORef (0 :: Int)
  bracket (blockedTarget ready gate never caught) (\tid -> do
    _ <- tryPutMVar gate ()
    killThread tid) $ \targetTid -> do
    _ <- within "target ready" (takeMVar ready)
    _ <- awaitStatus "target blocked on MVar" targetTid $ \case
      ThreadBlocked BlockedOnMVar -> True
      _ -> False
    live <- newIORef 37
    bracket (forkIOWithUnmask $ \unmask -> do
      result <- unmask $ do
        value <- invoke targetTid live (-1003)
        modifyIORef' after (+ 1)
        pure value
      putMVar outcome result) (\senderTid -> do
      _ <- tryPutMVar gate ()
      killThread targetTid
      killThread senderTid) $ \senderTid -> do
        _ <- awaitStatus "sender waiting for throwTo acknowledgement" senderTid $ \case
          ThreadBlocked BlockedOnException -> True
          _ -> False
        early <- tryReadMVar outcome
        let returnedEarly = maybe 0 (const 1) early
        emit "blocked.sender-parked" 1
        emit "blocked.early-return" returnedEarly
        require "sender returned before target exception was handled" (returnedEarly == 0)
        putMVar gate ()
        _ <- within "target caught Probe" (takeMVar caught)
        returned <- within "sender resumed" (readMVar outcome)
        _ <- awaitStatus "sender completion" senderTid (== ThreadFinished)
        _ <- awaitStatus "target completion" targetTid (== ThreadFinished)
        reportResult "blocked" live (-996) returned
        postCount <- readIORef after
        emit "blocked.caught" 1
        emit "blocked.post" postCount
        require "sender continuation ran once after acknowledgement" (postCount == 1)

runAll :: IO ()
runAll = do
  deadTarget
  selfKill "self.unmasked" 0
  selfKill "self.masked" 1
  selfKill "self.uninterruptible" 2
  blockedDelivery

main :: IO ()
main = do
  result <- timeout 10000000 runAll
  case result of
    Nothing -> throwIO (userError "timeout: killThread# native cases")
    Just () -> pure ()
