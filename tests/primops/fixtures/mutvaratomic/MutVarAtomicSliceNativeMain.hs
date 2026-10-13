-- SPDX-License-Identifier: Apache-2.0
module Main where

import Control.Exception (SomeException, evaluate, try)
import MutVarAtomicSlice

-- Native oracle driver for MutVarAtomicSlice (contract cases 1-6). Each line is
-- deterministic: values print directly, throws print as THROW <shown>.
sh :: Show a => Either SomeException a -> String
sh (Left e) = "THROW " ++ show e
sh (Right v) = "OK " ++ show v

shTry :: Show a => IO a -> IO String
shTry act = fmap sh (try act)

main :: IO ()
main = do
  (old1, z1, ref1) <- c1
  print ("c1.old", old1)
  s1z <- shTry (evaluate z1)
  print ("c1.z", s1z)
  v1 <- ref1
  s1r <- shTry (evaluate v1)
  print ("c1.ref", s1r)
  (new2, b2, ref2) <- c2lazy
  print ("c2.new", new2)
  s2b <- shTry (evaluate b2)
  print ("c2.b", s2b)
  s2r <- shTry ref2
  print ("c2.ref", s2r)
  (res2s, ref2s) <- c2strict
  ss2 <- shTry res2s
  print ("c2s.result", ss2)
  sr2 <- shTry ref2s
  print ("c2s.ref", sr2)
  (old3, ref3) <- c3lazy
  print ("c3.old", old3)
  s3r <- shTry ref3
  print ("c3.ref", s3r)
  (res3s, ref3s) <- c3strict
  ss3 <- shTry res3s
  print ("c3s.result", ss3)
  sr3 <- shTry ref3s
  print ("c3s.ref", sr3)
  ref4 <- c4
  s4r <- shTry ref4
  print ("c4.ref", s4r)
  (old5e, new5e, ref5e) <- c5err
  print ("c5e.old", old5e)
  sn5 <- shTry new5e
  print ("c5e.new", sn5)
  sr5 <- shTry ref5e
  print ("c5e.ref", sr5)
  (o5, n5, r5) <- c5inc
  print ("c5inc", (o5, n5, r5))
  (o5s, r5s, out5s) <- c5swap
  print ("c5swap", (o5s, r5s))
  so5 <- shTry out5s
  print ("c5swap.out", so5)
  b5 <- c5box
  print ("c5box", b5)
  (a6, w6, b6, r6) <- c6rec
  print ("c6rec", (a6, w6, b6, r6))
  (a6s, r6s) <- c6solo
  print ("c6solo", (a6s, r6s))
  (a6t, b6t, r6t) <- c6strict
  print ("c6strict", (a6t, b6t, r6t))
