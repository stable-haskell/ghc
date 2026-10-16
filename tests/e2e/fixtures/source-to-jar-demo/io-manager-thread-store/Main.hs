-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

import Control.Concurrent (ThreadId)
import Control.Concurrent.MVar (MVar, newMVar, readMVar)
import Control.Exception (mask_)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.StablePtr (StablePtr, newStablePtr, deRefStablePtr,
                          freeStablePtr, castStablePtrToPtr)

foreign import ccall unsafe "getOrSetSystemEventThreadIOManagerThreadStore"
  eventThread :: Ptr () -> IO (Ptr ())
foreign import ccall unsafe "getOrSetSystemTimerThreadIOManagerThreadStore"
  timerThread :: Ptr () -> IO (Ptr ())
foreign import ccall unsafe "getOrSetSystemEventThreadEventManagerStore"
  eventManager :: Ptr () -> IO (Ptr ())
foreign import ccall unsafe "getOrSetSystemTimerThreadEventManagerStore"
  timerManager :: Ptr () -> IO (Ptr ())

preserved :: Ptr () -> Ptr () -> Bool
preserved before after = before == nullPtr || before == after

distinct :: [Ptr ()] -> Bool
distinct [] = True
distinct (p:ps) = p /= nullPtr && all (/= p) ps && distinct ps

probe :: (Ptr () -> IO (Ptr ())) -> StablePtr a -> StablePtr a
      -> IO (Ptr (), Bool)
probe store a b = do
  before <- store nullPtr
  first <- store (castStablePtrToPtr a)
  second <- store (castStablePtrToPtr b)
  got <- store nullPtr
  again <- store (castStablePtrToPtr a)
  return (first, first /= nullPtr && preserved before first &&
                 second == first && got == first && again == first)

loserLive :: Ptr () -> (a -> Bool) -> StablePtr (MVar a) -> IO Bool
loserLive winner matches candidate
  | castStablePtrToPtr candidate == winner = return True
  | otherwise = do
      value <- deRefStablePtr candidate >>= readMVar
      return (matches value)

freeLoser :: Ptr () -> StablePtr a -> IO ()
freeLoser winner candidate
  | castStablePtrToPtr candidate == winner = return ()
  | otherwise = freeStablePtr candidate

isNothing :: Maybe a -> Bool
isNothing Nothing = True
isNothing _ = False

main :: IO ()
main = mask_ $ do
  e1 <- newMVar () >>= newStablePtr
  e2 <- newMVar () >>= newStablePtr
  t1 <- newMVar (Nothing :: Maybe ThreadId) >>= newStablePtr
  t2 <- newMVar (Nothing :: Maybe ThreadId) >>= newStablePtr
  em0 <- eventManager nullPtr
  tm0 <- timerManager nullPtr
  t0 <- timerThread nullPtr
  (ew, eventOK) <- probe eventThread e1 e2
  tAfterEvent <- timerThread nullPtr
  (tw, timerOK) <- probe timerThread t1 t2
  eAfterTimer <- eventThread nullPtr
  em1 <- eventManager nullPtr
  tm1 <- timerManager nullPtr
  liveE1 <- loserLive ew (== ()) e1
  liveE2 <- loserLive ew (== ()) e2
  liveT1 <- loserLive tw isNothing t1
  liveT2 <- loserLive tw isNothing t2
  let ok = eventOK && timerOK &&
           distinct (map castStablePtrToPtr [e1,e2]) &&
           distinct (map castStablePtrToPtr [t1,t2]) &&
           castStablePtrToPtr e1 /= castStablePtrToPtr t1 &&
           castStablePtrToPtr e1 /= castStablePtrToPtr t2 &&
           castStablePtrToPtr e2 /= castStablePtrToPtr t1 &&
           castStablePtrToPtr e2 /= castStablePtrToPtr t2 &&
           ew /= tw && ew /= em1 && ew /= tm1 &&
           tw /= em1 && tw /= tm1 &&
           preserved t0 tAfterEvent && eAfterTimer == ew &&
           preserved em0 em1 && preserved tm0 tm1 &&
           liveE1 && liveE2 && liveT1 && liveT2
      cleanup = do
        freeLoser ew e1
        freeLoser ew e2
        freeLoser tw t1
        freeLoser tw t2
  if ok
    then cleanup >> putStrLn "store:ok"
    else cleanup >> error "store:failed"
