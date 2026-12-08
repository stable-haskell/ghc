{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Twelve-program nofib-style LLVM suite for Phase B.
--
-- Each 'NofibProg' pairs a complete @module Main (main) where@ oracle
-- program (GHC @-O2@, @base@ only) with an 'LlvmModule' built via
-- 'mkGhcModule' that prints byte-identical stdout: the @main@ body
-- direct-calls the kernel, prints the result(s), then repeats the same
-- print(s) through a @callGot@ slot-0 indirect call.
module LlvmPhaseBNofibSuite
  ( NofibProg (..)
  , nofibProgs
  , nofibProgIndexB3
  , lookupNofibB3
  , nofibProgCountB3
  , nofibProgNameSetB3
  , memberNofibB3
  ) where

import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Word (Word64)
import LlvmPhaseBExpandedCorpus (timedOracleFooter)
import LlvmBitcodeAst
  ( Binop (BFDiv)
  , CallConv (CCFast)
  , ICmpPred (ICmpEq, ICmpSge, ICmpSgt, ICmpSle, ICmpSlt, ICmpUgt)
  , LlvmFunc
  , LlvmInst (IBinop)
  , LlvmModule
  , LlvmType (TyDouble, TyFun)
  , LlvmValue
  )
import LlvmPhaseBExpandedEmitter
  ( B
  , GotEntry (GotEntry)
  , add64
  , allocaArray
  , and64
  , arg
  , buildFunc
  , c32
  , c64
  , callGlobal
  , callGot
  , callMustTail
  , condBrTo
  , defSpec
  , doubleConst
  , emitT
  , fadd
  , fmul
  , fpToSI
  , gepArray
  , i64
  , icmp64
  , load64
  , lshr64
  , mkGhcModule
  , mkTimedMain
  , mul64
  , opaqueI64
  , opaqueI64Decl
  , or64
  , printI64Ln
  , ptr
  , retV
  , sdiv64
  , shl64
  , siToFP
  , store64
  , startBlock
  , sub64
  , udiv64
  , urem64
  , val
  , xor64
  , unreachable
  )

-- | One nofib-style program: oracle source plus LLVM module.
data NofibProg = NofibProg
  { npName :: !String
  , npCategory :: !String
  , npOracle :: !String
  , npModule :: !LlvmModule
  }

-- | Build a GOT entry with a distinct info-table tag.
mkEntry :: String -> LlvmFunc -> Word64 -> GotEntry
mkEntry name func tag = GotEntry name func (tag, 0, 0, 0)

-- | Direct @CCFast@ call returning an @i64@-or-wider value.
-- Non-void callees always produce a result, so the 'Nothing'
-- branch is generation-time dead.
callE :: String -> LlvmType -> [LlvmValue] -> B LlvmValue
callE name ty args = do
  mr <- callGlobal name CCFast ty args
  case mr of
    Just r -> return (val r)
    Nothing -> do
      unreachable
      return (c64 0)

-- ---------------------------------------------------------------------------
-- * 1. tak (imaginary): tak 24 16 8, twice
-- ---------------------------------------------------------------------------

takTy :: LlvmType
takTy = TyFun i64 [i64, i64, i64] False

takFunc :: LlvmFunc
takFunc = buildFunc (defSpec "tak" i64 [(i64, []), (i64, []), (i64, [])]) $ do
  leT <- icmp64 ICmpSle (arg 0) (arg 1)
  condBrTo leT "takBase" "takRec"
  startBlock "takBase"
  retV i64 (arg 2)
  startBlock "takRec"
  xmT <- sub64 (arg 0) (c64 1)
  aT <- callE "tak" takTy [xmT, arg 1, arg 2]
  ymT <- sub64 (arg 1) (c64 1)
  bT <- callE "tak" takTy [ymT, arg 2, arg 0]
  zmT <- sub64 (arg 2) (c64 1)
  cT <- callE "tak" takTy [zmT, arg 0, arg 1]
  rT <- callE "tak" takTy [aT, bT, cT]
  retV i64 rT

takWrapFunc :: LlvmFunc
takWrapFunc = buildFunc (defSpec "tak_kernel2" i64 []) $ do
  rW <- callE "tak" takTy [c64 24, c64 16, c64 8]
  retV i64 rW

takBody :: B ()
takBody = do
  r1T <- callE "tak" takTy [c64 24, c64 16, c64 8]
  printI64Ln r1T
  mGT <- callGot 2 (c32 0) CCFast takTy [c64 24, c64 16, c64 8]
  case mGT of
    Just gT -> printI64Ln (val gT)
    Nothing -> unreachable

takOracle :: String
takOracle = unlines
  [ "module Main (main) where"
  , "import GHC.Clock (getMonotonicTimeNSec)"
  , "import System.Environment (getArgs)"
  , "tak :: Int -> Int -> Int -> Int"
  , "tak x y z = if x <= y then z else tak (tak (x - 1) y z) (tak (y - 1) z x) (tak (z - 1) x y)"
  , "printOracle :: IO ()"
  , "printOracle = do"
  , "  let r = tak 24 16 8"
  , "  print r"
  , "  print r"
  , "{-# NOINLINE runTimed #-}"
  , "runTimed :: Int -> IO Int"
  , "runTimed salt = return $! tak 24 16 (8 + (salt `mod` 2))"
  ]
  ++ timedOracleFooter

-- | Timed unit: the third argument varies with the seed (@8 + sj mod 2@)
-- through the linked @wo60_opaque_i64@ barrier, so @opt -O2@ cannot
-- compile-time-evaluate the tree recursion to a constant.
takTimed :: LlvmValue -> B LlvmValue
takTimed s = do
  z <- opaqueI64 (c64 0)
  sO <- add64 s z
  m <- urem64 sO (c64 2)
  z3 <- add64 (c64 8) m
  callE "tak" takTy [c64 24, c64 16, z3]

takProg :: NofibProg
takProg = NofibProg
  { npName = "tak"
  , npCategory = "imaginary"
  , npOracle = takOracle
  , npModule = mkGhcModule "tak"
      [ mkEntry "tak" takFunc 1
      , mkEntry "tak_kernel2" takWrapFunc 2
      ]
      [mkTimedMain takBody takTimed 1]
      []
      [opaqueI64Decl]
  }

-- ---------------------------------------------------------------------------
-- * 2. fibheaps (imaginary): sorted-list heap, sum then count, group twice
--
-- LLVM fills [1500 x i64] reversed, insertion-sorts it, then folds the
-- (already sorted) array for the sum and the count. The kernel takes a
-- selector (0 = sum, 1 = count) so both outputs print per call.
-- ---------------------------------------------------------------------------

heapFillTy :: LlvmType
heapFillTy = TyFun i64 [i64, ptr] False

heapOuterTy :: LlvmType
heapOuterTy = TyFun i64 [i64, ptr] False

heapInsTy :: LlvmType
heapInsTy = TyFun i64 [i64, i64, ptr] False

heapSumTy :: LlvmType
heapSumTy = TyFun i64 [i64, i64, ptr] False

heapCntTy :: LlvmType
heapCntTy = TyFun i64 [i64, i64, ptr] False

heapKTy :: LlvmType
heapKTy = TyFun i64 [i64] False

heapFillFunc :: LlvmFunc
heapFillFunc = buildFunc (defSpec "heap_fill" i64 [(i64, []), (ptr, [])]) $ do
  doneH <- icmp64 ICmpSge (arg 0) (c64 1500)
  condBrTo doneH "hfillDone" "hfillStep"
  startBlock "hfillDone"
  retV i64 (c64 0)
  startBlock "hfillStep"
  vH <- sub64 (c64 1500) (arg 0)
  pH <- gepArray 1500 (arg 1) (arg 0)
  store64 vH pH
  iH <- add64 (arg 0) (c64 1)
  mH <- callMustTail "heap_fill" CCFast heapFillTy [iH, arg 1]
  case mH of
    Just rH -> retV i64 (val rH)
    Nothing -> unreachable

heapInsFunc :: LlvmFunc
heapInsFunc = buildFunc (defSpec "heap_ins" i64 [(i64, []), (i64, []), (ptr, [])]) $ do
  negH <- icmp64 ICmpSlt (arg 1) (c64 0)
  condBrTo negH "hinsFront" "hinsCmp"
  startBlock "hinsFront"
  p0H <- gepArray 1500 (arg 2) (c64 0)
  store64 (arg 0) p0H
  retV i64 (c64 0)
  startBlock "hinsCmp"
  pJH <- gepArray 1500 (arg 2) (arg 1)
  yH <- load64 pJH
  leH <- icmp64 ICmpSle yH (arg 0)
  condBrTo leH "hinsPlace" "hinsShift"
  startBlock "hinsPlace"
  j1H <- add64 (arg 1) (c64 1)
  p1H <- gepArray 1500 (arg 2) j1H
  store64 (arg 0) p1H
  retV i64 (c64 0)
  startBlock "hinsShift"
  j1S <- add64 (arg 1) (c64 1)
  p1S <- gepArray 1500 (arg 2) j1S
  store64 yH p1S
  jmH <- sub64 (arg 1) (c64 1)
  mI <- callMustTail "heap_ins" CCFast heapInsTy [arg 0, jmH, arg 2]
  case mI of
    Just rI -> retV i64 (val rI)
    Nothing -> unreachable

heapOuterFunc :: LlvmFunc
heapOuterFunc = buildFunc (defSpec "heap_outer" i64 [(i64, []), (ptr, [])]) $ do
  doneO <- icmp64 ICmpSge (arg 0) (c64 1500)
  condBrTo doneO "houtDone" "houtStep"
  startBlock "houtDone"
  retV i64 (c64 0)
  startBlock "houtStep"
  pOH <- gepArray 1500 (arg 1) (arg 0)
  xO <- load64 pOH
  jmO <- sub64 (arg 0) (c64 1)
  _ <- callE "heap_ins" heapInsTy [xO, jmO, arg 1]
  iO <- add64 (arg 0) (c64 1)
  mO <- callMustTail "heap_outer" CCFast heapOuterTy [iO, arg 1]
  case mO of
    Just rO -> retV i64 (val rO)
    Nothing -> unreachable

heapSumFunc :: LlvmFunc
heapSumFunc = buildFunc (defSpec "heap_sum" i64 [(i64, []), (i64, []), (ptr, [])]) $ do
  doneS <- icmp64 ICmpSge (arg 0) (c64 1500)
  condBrTo doneS "hsumDone" "hsumStep"
  startBlock "hsumDone"
  retV i64 (arg 1)
  startBlock "hsumStep"
  pSH <- gepArray 1500 (arg 2) (arg 0)
  vS <- load64 pSH
  aS <- add64 (arg 1) vS
  iS <- add64 (arg 0) (c64 1)
  mS <- callMustTail "heap_sum" CCFast heapSumTy [iS, aS, arg 2]
  case mS of
    Just rS -> retV i64 (val rS)
    Nothing -> unreachable

heapCntFunc :: LlvmFunc
heapCntFunc = buildFunc (defSpec "heap_cnt" i64 [(i64, []), (i64, []), (ptr, [])]) $ do
  doneC <- icmp64 ICmpSge (arg 0) (c64 1500)
  condBrTo doneC "hcntDone" "hcntStep"
  startBlock "hcntDone"
  retV i64 (arg 1)
  startBlock "hcntStep"
  aC <- add64 (arg 1) (c64 1)
  iC <- add64 (arg 0) (c64 1)
  mC <- callMustTail "heap_cnt" CCFast heapCntTy [iC, aC, arg 2]
  case mC of
    Just rC -> retV i64 (val rC)
    Nothing -> unreachable

heapKFunc :: LlvmFunc
heapKFunc = buildFunc (defSpec "heap_kernel" i64 [(i64, [])]) $ do
  arrH <- allocaArray 1500
  _ <- callE "heap_fill" heapFillTy [c64 0, arrH]
  _ <- callE "heap_outer" heapOuterTy [c64 1, arrH]
  selH <- icmp64 ICmpEq (arg 0) (c64 0)
  condBrTo selH "heapSumB" "heapCntB"
  startBlock "heapSumB"
  sH <- callE "heap_sum" heapSumTy [c64 0, c64 0, arrH]
  retV i64 sH
  startBlock "heapCntB"
  cH <- callE "heap_cnt" heapCntTy [c64 0, c64 0, arrH]
  retV i64 cH

heapWrapFunc :: LlvmFunc
heapWrapFunc = buildFunc (defSpec "heap_kernel2" i64 []) $ do
  rHW <- callE "heap_kernel" heapKTy [c64 0]
  retV i64 rHW

heapBody :: B ()
heapBody = do
  s1H <- callE "heap_kernel" heapKTy [c64 0]
  printI64Ln s1H
  c1H <- callE "heap_kernel" heapKTy [c64 1]
  printI64Ln c1H
  g0H <- callGot 2 (c32 0) CCFast heapKTy [c64 0]
  case g0H of
    Just v0H -> printI64Ln (val v0H)
    Nothing -> unreachable
  g1H <- callGot 2 (c32 0) CCFast heapKTy [c64 1]
  case g1H of
    Just v1H -> printI64Ln (val v1H)
    Nothing -> unreachable

heapOracle :: String
heapOracle = unlines
  [ "module Main (main) where"
  , "import GHC.Clock (getMonotonicTimeNSec)"
  , "import System.Environment (getArgs)"
  , "insertSorted :: Int -> [Int] -> [Int]"
  , "insertSorted x [] = [x]"
  , "insertSorted x (y : ys)"
  , "  | x <= y = x : y : ys"
  , "  | otherwise = y : insertSorted x ys"
  , "heap :: [Int]"
  , "heap = foldl (flip insertSorted) [] [1500,1499 .. 1]"
  , "printOracle :: IO ()"
  , "printOracle = do"
  , "  let s = sum heap"
  , "      c = length heap"
  , "  print s"
  , "  print c"
  , "  print s"
  , "  print c"
  , "{-# NOINLINE runTimed #-}"
  , "runTimed :: Int -> IO Int"
  , "runTimed salt = return $! sum"
  , "  [ sum hJ + length hJ"
  , "  | j <- [1 .. 10 :: Int]"
  , "  , let hJ = foldl (flip insertSorted) [] [1500 + salt + j, 1499 + salt + j .. 1 + salt + j] ]"
  ]
  ++ timedOracleFooter

-- | Timed unit: sum and count passes over the sorted heap. Stores
-- defeat folding; the salt is unused (chaining keeps it live).
heapTimed :: LlvmValue -> B LlvmValue
heapTimed _s = do
  s1 <- callE "heap_kernel" heapKTy [c64 0]
  s2 <- callE "heap_kernel" heapKTy [c64 1]
  add64 s1 s2

heapProg :: NofibProg
heapProg = NofibProg
  { npName = "fibheaps"
  , npCategory = "imaginary"
  , npOracle = heapOracle
  , npModule = mkGhcModule "fibheaps"
      [ mkEntry "heap_kernel" heapKFunc 3
      , mkEntry "heap_kernel2" heapWrapFunc 4
      ]
      [ mkTimedMain heapBody heapTimed 1
      , heapFillFunc
      , heapOuterFunc
      , heapInsFunc
      , heapSumFunc
      , heapCntFunc
      ]
      []
      []
  }

-- ---------------------------------------------------------------------------
-- * 3. queens (imaginary): bitwise solver, list queens 9 = 352, twice
-- ---------------------------------------------------------------------------

qCountTy :: LlvmType
qCountTy = TyFun i64 [i64, i64, i64, i64] False

qLoopTy :: LlvmType
qLoopTy = TyFun i64 [i64, i64, i64, i64, i64, i64] False

qCountFunc :: LlvmFunc
qCountFunc = buildFunc (defSpec "q_count" i64 [(i64, []), (i64, []), (i64, []), (i64, [])]) $ do
  dQ <- icmp64 ICmpEq (arg 3) (c64 9)
  condBrTo dQ "qSolved" "qRecurse"
  startBlock "qSolved"
  retV i64 (c64 1)
  startBlock "qRecurse"
  o1Q <- or64 (arg 0) (arg 1)
  o2Q <- or64 o1Q (arg 2)
  nQ <- xor64 o2Q (c64 511)
  possQ <- and64 (c64 511) nQ
  nQQ <- callE "q_loop" qLoopTy [possQ, arg 0, arg 1, arg 2, arg 3, c64 0]
  retV i64 nQQ

qLoopFunc :: LlvmFunc
qLoopFunc = buildFunc
  (defSpec "q_loop" i64 [(i64, []), (i64, []), (i64, []), (i64, []), (i64, []), (i64, [])]) $ do
    emptyQ <- icmp64 ICmpEq (arg 0) (c64 0)
    condBrTo emptyQ "qDone" "qStep"
    startBlock "qDone"
    retV i64 (arg 5)
    startBlock "qStep"
    negQ <- sub64 (c64 0) (arg 0)
    bitQ <- and64 (arg 0) negQ
    restQ <- xor64 (arg 0) bitQ
    ldQ <- or64 (arg 1) bitQ
    ldS <- shl64 ldQ (c64 1)
    colQ <- or64 (arg 2) bitQ
    rdQ <- or64 (arg 3) bitQ
    rdS <- lshr64 rdQ (c64 1)
    dpQ <- add64 (arg 4) (c64 1)
    subQ <- callE "q_count" qCountTy [ldS, colQ, rdS, dpQ]
    accQ <- add64 (arg 5) subQ
    mQ <- callMustTail "q_loop" CCFast qLoopTy [restQ, arg 1, arg 2, arg 3, arg 4, accQ]
    case mQ of
      Just rQ -> retV i64 (val rQ)
      Nothing -> unreachable

qWrapFunc :: LlvmFunc
qWrapFunc = buildFunc (defSpec "q_count2" i64 []) $ do
  rQW <- callE "q_count" qCountTy [c64 0, c64 0, c64 0, c64 0]
  retV i64 rQW

qBody :: B ()
qBody = do
  r1Q <- callE "q_count" qCountTy [c64 0, c64 0, c64 0, c64 0]
  printI64Ln r1Q
  mGQ <- callGot 2 (c32 0) CCFast qCountTy [c64 0, c64 0, c64 0, c64 0]
  case mGQ of
    Just gQ -> printI64Ln (val gQ)
    Nothing -> unreachable

qOracle :: String
qOracle = unlines
  [ "module Main (main) where"
  , "import GHC.Clock (getMonotonicTimeNSec)"
  , "import System.Environment (getArgs)"
  , "solve :: Int -> Int -> [Int] -> [[Int]]"
  , "solve n r placed"
  , "  | r == n = [reverse placed]"
  , "  | otherwise = [ sol | c <- [0 .. n - 1], safeC c placed, sol <- solve n (r + 1) (c : placed) ]"
  , "  where"
  , "    safeC c ps = and [ c /= p && abs (c - p) /= k | (k, p) <- zip [1 ..] ps ]"
  , "printOracle :: IO ()"
  , "printOracle = do"
  , "  let c = length (solve 9 0 [])"
  , "  print c"
  , "  print c"
  , "{-# NOINLINE runTimed #-}"
  , "runTimed :: Int -> IO Int"
  , "runTimed salt = return $! length (solve (9 + (salt `mod` 2)) 0 [])"
  ]
  ++ timedOracleFooter

-- | Timed unit: the start depth varies with the seed (@sj mod 2@) through
-- the linked @wo60_opaque_i64@ barrier, so @opt -O2@ cannot
-- compile-time-evaluate the bitmask search to a constant.
qTimed :: LlvmValue -> B LlvmValue
qTimed s = do
  z <- opaqueI64 (c64 0)
  sO <- add64 s z
  m <- urem64 sO (c64 2)
  callE "q_count" qCountTy [c64 0, c64 0, c64 0, m]

qProg :: NofibProg
qProg = NofibProg
  { npName = "queens"
  , npCategory = "imaginary"
  , npOracle = qOracle
  , npModule = mkGhcModule "queens"
      [ mkEntry "q_count" qCountFunc 5
      , mkEntry "q_count2" qWrapFunc 6
      ]
      [mkTimedMain qBody qTimed 2, qLoopFunc]
      []
      [opaqueI64Decl]
  }

-- ---------------------------------------------------------------------------
-- * 4. primes (imaginary): trial-division count of primes below 20000
-- ---------------------------------------------------------------------------

isPrimeTy :: LlvmType
isPrimeTy = TyFun i64 [i64, i64] False

primeCountTy :: LlvmType
primeCountTy = TyFun i64 [i64, i64, i64] False

isPrimeFunc :: LlvmFunc
isPrimeFunc = buildFunc (defSpec "prime_isprime" i64 [(i64, []), (i64, [])]) $ do
  ddP <- mul64 (arg 1) (arg 1)
  bigP <- icmp64 ICmpUgt ddP (arg 0)
  condBrTo bigP "ispPrime" "ispChk"
  startBlock "ispPrime"
  retV i64 (c64 1)
  startBlock "ispChk"
  rP <- urem64 (arg 0) (arg 1)
  zP <- icmp64 ICmpEq rP (c64 0)
  condBrTo zP "ispComp" "ispNext"
  startBlock "ispComp"
  retV i64 (c64 0)
  startBlock "ispNext"
  d2P <- add64 (arg 1) (c64 2)
  mP <- callMustTail "prime_isprime" CCFast isPrimeTy [arg 0, d2P]
  case mP of
    Just rPI -> retV i64 (val rPI)
    Nothing -> unreachable

primeCountFunc :: LlvmFunc
primeCountFunc = buildFunc
  (defSpec "prime_count" i64 [(i64, []), (i64, []), (i64, [])]) $ do
    donePC <- icmp64 ICmpSge (arg 0) (arg 1)
    condBrTo donePC "pcDone" "pcTest"
    startBlock "pcDone"
    retV i64 (arg 2)
    startBlock "pcTest"
    pPC <- callE "prime_isprime" isPrimeTy [arg 0, c64 3]
    onePC <- icmp64 ICmpEq pPC (c64 1)
    condBrTo onePC "pcYes" "pcNo"
    startBlock "pcYes"
    aPC <- add64 (arg 2) (c64 1)
    xPC <- add64 (arg 0) (c64 2)
    mY <- callMustTail "prime_count" CCFast primeCountTy [xPC, arg 1, aPC]
    case mY of
      Just rY -> retV i64 (val rY)
      Nothing -> unreachable
    startBlock "pcNo"
    xN <- add64 (arg 0) (c64 2)
    mN <- callMustTail "prime_count" CCFast primeCountTy [xN, arg 1, arg 2]
    case mN of
      Just rN -> retV i64 (val rN)
      Nothing -> unreachable

primeWrapFunc :: LlvmFunc
primeWrapFunc = buildFunc (defSpec "prime_count2" i64 []) $ do
  rPW <- callE "prime_count" primeCountTy [c64 3, c64 20000, c64 1]
  retV i64 rPW

primeBody :: B ()
primeBody = do
  r1P <- callE "prime_count" primeCountTy [c64 3, c64 20000, c64 1]
  printI64Ln r1P
  mGP <- callGot 2 (c32 0) CCFast primeCountTy [c64 3, c64 20000, c64 1]
  case mGP of
    Just gP -> printI64Ln (val gP)
    Nothing -> unreachable

primeOracle :: String
primeOracle = unlines
  [ "module Main (main) where"
  , "import GHC.Clock (getMonotonicTimeNSec)"
  , "import System.Environment (getArgs)"
  , "isPrime :: Int -> Bool"
  , "isPrime x"
  , "  | x < 2 = False"
  , "  | x == 2 = True"
  , "  | even x = False"
  , "  | otherwise = go 3"
  , "  where"
  , "    go d"
  , "      | d * d > x = True"
  , "      | x `mod` d == 0 = False"
  , "      | otherwise = go (d + 2)"
  , "printOracle :: IO ()"
  , "printOracle = do"
  , "  let c = length (filter isPrime [2 .. 19999])"
  , "  print c"
  , "  print c"
  , "{-# NOINLINE runTimed #-}"
  , "runTimed :: Int -> IO Int"
  , "runTimed _salt = return $! length (filter isPrime [2 .. 19999])"
  ]
  ++ timedOracleFooter

primeTimed :: LlvmValue -> B LlvmValue
primeTimed _s = callE "prime_count" primeCountTy [c64 3, c64 20000, c64 1]

primeProg :: NofibProg
primeProg = NofibProg
  { npName = "primes"
  , npCategory = "imaginary"
  , npOracle = primeOracle
  , npModule = mkGhcModule "primes"
      [ mkEntry "prime_count" primeCountFunc 7
      , mkEntry "prime_count2" primeWrapFunc 8
      ]
      [mkTimedMain primeBody primeTimed 1, isPrimeFunc]
      []
      []
  }

-- ---------------------------------------------------------------------------
-- * 5. wheel-sieve1 (imaginary): odd-only sieve count of primes <= 100000
-- ---------------------------------------------------------------------------

svFillTy :: LlvmType
svFillTy = TyFun i64 [i64, ptr] False

svStrikeTy :: LlvmType
svStrikeTy = TyFun i64 [i64, i64, i64, ptr] False

svMarkTy :: LlvmType
svMarkTy = TyFun i64 [i64, i64, ptr] False

svSweepTy :: LlvmType
svSweepTy = TyFun i64 [i64, i64, i64, ptr] False

svKTy :: LlvmType
svKTy = TyFun i64 [] False

svFillFunc :: LlvmFunc
svFillFunc = buildFunc (defSpec "sv_fill" i64 [(i64, []), (ptr, [])]) $ do
  doneF <- icmp64 ICmpSge (arg 0) (c64 100000)
  condBrTo doneF "svfDone" "svfStep"
  startBlock "svfDone"
  retV i64 (c64 0)
  startBlock "svfStep"
  pF <- gepArray 100000 (arg 1) (arg 0)
  store64 (c64 0) pF
  iF <- add64 (arg 0) (c64 1)
  mF <- callMustTail "sv_fill" CCFast svFillTy [iF, arg 1]
  case mF of
    Just rF -> retV i64 (val rF)
    Nothing -> unreachable

svStrikeFunc :: LlvmFunc
svStrikeFunc = buildFunc
  (defSpec "sv_strike" i64 [(i64, []), (i64, []), (i64, []), (ptr, [])]) $ do
    overT <- icmp64 ICmpSgt (arg 0) (arg 1)
    condBrTo overT "svtDone" "svtStep"
    startBlock "svtDone"
    retV i64 (c64 0)
    startBlock "svtStep"
    pT <- gepArray 100000 (arg 3) (arg 0)
    store64 (c64 1) pT
    stT <- mul64 (c64 2) (arg 2)
    jT <- add64 (arg 0) stT
    mT <- callMustTail "sv_strike" CCFast svStrikeTy [jT, arg 1, arg 2, arg 3]
    case mT of
      Just rT -> retV i64 (val rT)
      Nothing -> unreachable

svMarkFunc :: LlvmFunc
svMarkFunc = buildFunc (defSpec "sv_mark" i64 [(i64, []), (i64, []), (ptr, [])]) $ do
  sqM <- mul64 (arg 0) (arg 0)
  doneM <- icmp64 ICmpUgt sqM (arg 1)
  condBrTo doneM "svmDone" "svmChk"
  startBlock "svmDone"
  retV i64 (c64 0)
  startBlock "svmChk"
  pM <- gepArray 100000 (arg 2) (arg 0)
  fM <- load64 pM
  zM <- icmp64 ICmpEq fM (c64 0)
  condBrTo zM "svmPrime" "svmSkip"
  startBlock "svmPrime"
  _ <- callE "sv_strike" svStrikeTy [sqM, arg 1, arg 0, arg 2]
  iM <- add64 (arg 0) (c64 2)
  mP <- callMustTail "sv_mark" CCFast svMarkTy [iM, arg 1, arg 2]
  case mP of
    Just rMP -> retV i64 (val rMP)
    Nothing -> unreachable
  startBlock "svmSkip"
  iMS <- add64 (arg 0) (c64 2)
  mS <- callMustTail "sv_mark" CCFast svMarkTy [iMS, arg 1, arg 2]
  case mS of
    Just rMS -> retV i64 (val rMS)
    Nothing -> unreachable

svSweepFunc :: LlvmFunc
svSweepFunc = buildFunc
  (defSpec "sv_sweep" i64 [(i64, []), (i64, []), (i64, []), (ptr, [])]) $ do
    overW <- icmp64 ICmpSgt (arg 0) (arg 1)
    condBrTo overW "svwDone" "svwChk"
    startBlock "svwDone"
    retV i64 (arg 2)
    startBlock "svwChk"
    pW <- gepArray 100000 (arg 3) (arg 0)
    fW <- load64 pW
    zW <- icmp64 ICmpEq fW (c64 0)
    condBrTo zW "svwYes" "svwNo"
    startBlock "svwYes"
    aW <- add64 (arg 2) (c64 1)
    iW <- add64 (arg 0) (c64 2)
    mY <- callMustTail "sv_sweep" CCFast svSweepTy [iW, arg 1, aW, arg 3]
    case mY of
      Just rWY -> retV i64 (val rWY)
      Nothing -> unreachable
    startBlock "svwNo"
    iWN <- add64 (arg 0) (c64 2)
    mN <- callMustTail "sv_sweep" CCFast svSweepTy [iWN, arg 1, arg 2, arg 3]
    case mN of
      Just rWN -> retV i64 (val rWN)
      Nothing -> unreachable

svKFunc :: LlvmFunc
svKFunc = buildFunc (defSpec "sv_kernel" i64 []) $ do
  arrV <- allocaArray 100000
  _ <- callE "sv_fill" svFillTy [c64 0, arrV]
  _ <- callE "sv_mark" svMarkTy [c64 3, c64 100000, arrV]
  rV <- callE "sv_sweep" svSweepTy [c64 3, c64 100000, c64 1, arrV]
  retV i64 rV

svWrapFunc :: LlvmFunc
svWrapFunc = buildFunc (defSpec "sv_kernel2" i64 []) $ do
  rVW <- callE "sv_kernel" svKTy []
  retV i64 rVW

svBody :: B ()
svBody = do
  r1V <- callE "sv_kernel" svKTy []
  printI64Ln r1V
  mGV <- callGot 2 (c32 0) CCFast svKTy []
  case mGV of
    Just gV -> printI64Ln (val gV)
    Nothing -> unreachable

svOracle :: String
svOracle = unlines
  [ "module Main (main) where"
  , "import GHC.Clock (getMonotonicTimeNSec)"
  , "import System.Environment (getArgs)"
  , "sieve :: [Int] -> [Int]"
  , "sieve [] = []"
  , "sieve (p : xs) = p : sieve [ x | x <- xs, x `mod` p /= 0 ]"
  , "printOracle :: IO ()"
  , "printOracle = do"
  , "  let c = 1 + length (sieve [3, 5 .. 100000])"
  , "  print c"
  , "  print c"
  , "{-# NOINLINE runTimed #-}"
  , "runTimed :: Int -> IO Int"
  , "runTimed _salt = return $! (1 + length (sieve [3, 5 .. 100000]))"
  ]
  ++ timedOracleFooter

svTimed :: LlvmValue -> B LlvmValue
svTimed _s = callE "sv_kernel" svKTy []

svProg :: NofibProg
svProg = NofibProg
  { npName = "wheel-sieve1"
  , npCategory = "imaginary"
  , npOracle = svOracle
  , npModule = mkGhcModule "wheel-sieve1"
      [ mkEntry "sv_kernel" svKFunc 9
      , mkEntry "sv_kernel2" svWrapFunc 10
      ]
      [ mkTimedMain svBody svTimed 1
      , svFillFunc
      , svMarkFunc
      , svStrikeFunc
      , svSweepFunc
      ]
      []
      []
  }

-- ---------------------------------------------------------------------------
-- * 6. bernoulli (imaginary): Bernoulli B10 = 5/66 via the same recurrence
--
-- Both oracle (Integer pairs with gcd) and LLVM (i64 with bgcd normalize)
-- run B_m = -1/(m+1) * sum_{k<m} C(m+1,k) B_k over even m, so they agree
-- by construction. Only even indices are computed; odd m > 1 stay (0, 1).
-- ---------------------------------------------------------------------------

bernGcdTy :: LlvmType
bernGcdTy = TyFun i64 [i64, i64] False

bernAbsTy :: LlvmType
bernAbsTy = TyFun i64 [i64] False

bernBclTy :: LlvmType
bernBclTy = TyFun i64 [i64, i64, i64, i64] False

bernBchooseTy :: LlvmType
bernBchooseTy = TyFun i64 [i64, i64] False

bernBSumTy :: LlvmType
bernBSumTy = TyFun i64 [i64, i64, ptr, ptr] False

bernOuterTy :: LlvmType
bernOuterTy = TyFun i64 [i64, i64, ptr, ptr] False

bernKTy :: LlvmType
bernKTy = TyFun i64 [i64, i64] False

bernGcdFunc :: LlvmFunc
bernGcdFunc = buildFunc (defSpec "bern_gcd" i64 [(i64, []), (i64, [])]) $ do
  zG <- icmp64 ICmpEq (arg 1) (c64 0)
  condBrTo zG "bgDone" "bgStep"
  startBlock "bgDone"
  retV i64 (arg 0)
  startBlock "bgStep"
  rG <- urem64 (arg 0) (arg 1)
  mG <- callMustTail "bern_gcd" CCFast bernGcdTy [arg 1, rG]
  case mG of
    Just rGG -> retV i64 (val rGG)
    Nothing -> unreachable

bernAbsFunc :: LlvmFunc
bernAbsFunc = buildFunc (defSpec "bern_abs" i64 [(i64, [])]) $ do
  negB <- icmp64 ICmpSlt (arg 0) (c64 0)
  condBrTo negB "baNeg" "baPos"
  startBlock "baNeg"
  vBN <- sub64 (c64 0) (arg 0)
  retV i64 vBN
  startBlock "baPos"
  retV i64 (arg 0)

bernBclFunc :: LlvmFunc
bernBclFunc = buildFunc
  (defSpec "bern_bcl" i64 [(i64, []), (i64, []), (i64, []), (i64, [])]) $ do
    overL <- icmp64 ICmpSgt (arg 2) (arg 1)
    condBrTo overL "bclDone" "bclStep"
    startBlock "bclDone"
    retV i64 (arg 3)
    startBlock "bclStep"
    dL <- sub64 (arg 0) (arg 2)
    mL <- add64 dL (c64 1)
    pL <- mul64 (arg 3) mL
    qL <- udiv64 pL (arg 2)
    iL <- add64 (arg 2) (c64 1)
    mLL <- callMustTail "bern_bcl" CCFast bernBclTy [arg 0, arg 1, iL, qL]
    case mLL of
      Just rLL -> retV i64 (val rLL)
      Nothing -> unreachable

bernBchooseFunc :: LlvmFunc
bernBchooseFunc = buildFunc (defSpec "bern_bchoose" i64 [(i64, []), (i64, [])]) $ do
  rBC <- callE "bern_bcl" bernBclTy [arg 0, arg 1, c64 1, c64 1]
  retV i64 rBC

bernBSumFunc :: LlvmFunc
bernBSumFunc = buildFunc
  (defSpec "bern_bsum" i64 [(i64, []), (i64, []), (ptr, []), (ptr, [])]) $ do
    doneU <- icmp64 ICmpSge (arg 1) (arg 0)
    condBrTo doneU "bsFin" "bsStep"
    startBlock "bsFin"
    pNF <- gepArray 22 (arg 2) (arg 0)
    anF <- load64 pNF
    pDF <- gepArray 22 (arg 3) (arg 0)
    adF <- load64 pDF
    nnF <- sub64 (c64 0) anF
    mpF <- add64 (arg 0) (c64 1)
    ndF <- mul64 adF mpF
    nanF <- callE "bern_abs" bernAbsTy [nnF]
    nadF <- callE "bern_abs" bernAbsTy [ndF]
    gF <- callE "bern_gcd" bernGcdTy [nanF, nadF]
    fnF <- sdiv64 nnF gF
    fdF <- sdiv64 ndF gF
    store64 fnF pNF
    store64 fdF pDF
    retV i64 (c64 0)
    startBlock "bsStep"
    pNK <- gepArray 22 (arg 2) (arg 1)
    nkU <- load64 pNK
    pDK <- gepArray 22 (arg 3) (arg 1)
    dkU <- load64 pDK
    mpU <- add64 (arg 0) (c64 1)
    cU <- callE "bern_bchoose" bernBchooseTy [mpU, arg 1]
    tnU <- mul64 cU nkU
    pNM <- gepArray 22 (arg 2) (arg 0)
    anU <- load64 pNM
    pDM <- gepArray 22 (arg 3) (arg 0)
    adU <- load64 pDM
    n1U <- mul64 anU dkU
    n2U <- mul64 tnU adU
    sNU <- add64 n1U n2U
    sDU <- mul64 adU dkU
    sanU <- callE "bern_abs" bernAbsTy [sNU]
    sadU <- callE "bern_abs" bernAbsTy [sDU]
    gU <- callE "bern_gcd" bernGcdTy [sanU, sadU]
    qnU <- sdiv64 sNU gU
    qdU <- sdiv64 sDU gU
    store64 qnU pNM
    store64 qdU pDM
    kU <- add64 (arg 1) (c64 1)
    mU <- callMustTail "bern_bsum" CCFast bernBSumTy [arg 0, kU, arg 2, arg 3]
    case mU of
      Just rU -> retV i64 (val rU)
      Nothing -> unreachable

-- | Outer recurrence @bern_outer i lim arrN arrD@: the depth limit @lim@
-- is an opaque kernel argument (runtime @10 + m@), so @opt -O2@ cannot
-- compile-time-evaluate the Bernoulli table to constants.
bernOuterFunc :: LlvmFunc
bernOuterFunc = buildFunc
  (defSpec "bern_outer" i64 [(i64, []), (i64, []), (ptr, []), (ptr, [])]) $ do
    overO <- icmp64 ICmpSgt (arg 0) (arg 1)
    condBrTo overO "boDone" "boChk0"
    startBlock "boDone"
    retV i64 (c64 0)
    startBlock "boChk0"
    zO <- icmp64 ICmpEq (arg 0) (c64 0)
    condBrTo zO "boB0" "boChk1"
    startBlock "boB0"
    pN0 <- gepArray 22 (arg 2) (arg 0)
    store64 (c64 1) pN0
    pD0 <- gepArray 22 (arg 3) (arg 0)
    store64 (c64 1) pD0
    m0O <- add64 (arg 0) (c64 1)
    m00 <- callMustTail "bern_outer" CCFast bernOuterTy [m0O, arg 1, arg 2, arg 3]
    case m00 of
      Just r00 -> retV i64 (val r00)
      Nothing -> unreachable
    startBlock "boChk1"
    oneO <- icmp64 ICmpEq (arg 0) (c64 1)
    condBrTo oneO "boB1" "boChk2"
    startBlock "boB1"
    pN1 <- gepArray 22 (arg 2) (arg 0)
    store64 (c64 (-1)) pN1
    pD1 <- gepArray 22 (arg 3) (arg 0)
    store64 (c64 2) pD1
    m1O <- add64 (arg 0) (c64 1)
    m01 <- callMustTail "bern_outer" CCFast bernOuterTy [m1O, arg 1, arg 2, arg 3]
    case m01 of
      Just r01 -> retV i64 (val r01)
      Nothing -> unreachable
    startBlock "boChk2"
    odO <- urem64 (arg 0) (c64 2)
    oO <- icmp64 ICmpEq odO (c64 1)
    condBrTo oO "boOdd" "boEven"
    startBlock "boOdd"
    pNO <- gepArray 22 (arg 2) (arg 0)
    store64 (c64 0) pNO
    pDO <- gepArray 22 (arg 3) (arg 0)
    store64 (c64 1) pDO
    mOO <- add64 (arg 0) (c64 1)
    m02 <- callMustTail "bern_outer" CCFast bernOuterTy [mOO, arg 1, arg 2, arg 3]
    case m02 of
      Just r02 -> retV i64 (val r02)
      Nothing -> unreachable
    startBlock "boEven"
    pNE <- gepArray 22 (arg 2) (arg 0)
    store64 (c64 0) pNE
    pDE <- gepArray 22 (arg 3) (arg 0)
    store64 (c64 1) pDE
    _ <- callE "bern_bsum" bernBSumTy [arg 0, c64 0, arg 2, arg 3]
    mOE <- add64 (arg 0) (c64 1)
    m03 <- callMustTail "bern_outer" CCFast bernOuterTy [mOE, arg 1, arg 2, arg 3]
    case m03 of
      Just r03 -> retV i64 (val r03)
      Nothing -> unreachable

bernKFunc :: LlvmFunc
bernKFunc = buildFunc (defSpec "bern_kernel" i64 [(i64, []), (i64, [])]) $ do
  arrBN <- allocaArray 22
  arrBD <- allocaArray 22
  _ <- callE "bern_outer" bernOuterTy [c64 0, arg 1, arrBN, arrBD]
  selB <- icmp64 ICmpEq (arg 0) (c64 0)
  condBrTo selB "bernNum" "bernDen"
  startBlock "bernNum"
  pNB <- gepArray 22 arrBN (arg 1)
  vNB <- load64 pNB
  retV i64 vNB
  startBlock "bernDen"
  pDB <- gepArray 22 arrBD (arg 1)
  vDB <- load64 pDB
  retV i64 vDB

bernWrapFunc :: LlvmFunc
bernWrapFunc = buildFunc (defSpec "bern_kernel2" i64 []) $ do
  rBW <- callE "bern_kernel" bernKTy [c64 0, c64 10]
  retV i64 rBW

bernBody :: B ()
bernBody = do
  n1B <- callE "bern_kernel" bernKTy [c64 0, c64 10]
  printI64Ln n1B
  d1B <- callE "bern_kernel" bernKTy [c64 1, c64 10]
  printI64Ln d1B
  g0B <- callGot 2 (c32 0) CCFast bernKTy [c64 0, c64 10]
  case g0B of
    Just v0B -> printI64Ln (val v0B)
    Nothing -> unreachable
  g1B <- callGot 2 (c32 0) CCFast bernKTy [c64 1, c64 10]
  case g1B of
    Just v1B -> printI64Ln (val v1B)
    Nothing -> unreachable

bernOracle :: String
bernOracle = unlines
  [ "module Main (main) where"
  , "import GHC.Clock (getMonotonicTimeNSec)"
  , "import System.Environment (getArgs)"
  , "safeIdxB :: [(Integer, Integer)] -> Int -> (Integer, Integer)"
  , "safeIdxB xs i"
  , "  | i < 0 = error \"bernoulli: negative index\""
  , "  | otherwise = goB xs i"
  , "  where"
  , "    goB (y : _) 0 = y"
  , "    goB (_ : ys) n = goB ys (n - 1)"
  , "    goB [] _ = error \"bernoulli: index out of bounds\""
  , "choose :: Integer -> Integer -> Integer"
  , "choose n k"
  , "  | k < 0 || k > n = 0"
  , "  | k == 0 = 1"
  , "  | otherwise = product [n - k + 1 .. n] `div` product [1 .. k]"
  , "norm :: (Integer, Integer) -> (Integer, Integer)"
  , "norm (n, d) = let g = gcd n d in (n `div` g, d `div` g)"
  , "addR :: (Integer, Integer) -> (Integer, Integer) -> (Integer, Integer)"
  , "addR (a, b) (c, d) = norm (a * d + c * b, b * d)"
  , "bns :: [(Integer, Integer)]"
  , "bns = (1, 1) : (-1, 2) : map bm [2 ..]"
  , "  where"
  , "    bm m"
  , "      | odd m = (0, 1)"
  , "      | otherwise ="
  , "          let ks = [0 .. m - 1] :: [Int]"
  , "              s = foldl addR (0, 1) [ (choose (fromIntegral m + 1) (fromIntegral k) * fst (safeIdxB bns k), snd (safeIdxB bns k)) | k <- ks ]"
  , "          in norm (-fst s, snd s * (fromIntegral m + 1))"
  , "printOracle :: IO ()"
  , "printOracle = do"
  , "  let (n, d) = safeIdxB bns 10"
  , "  print n"
  , "  print d"
  , "  print n"
  , "  print d"
  , "{-# NOINLINE runTimed #-}"
  , "runTimed :: Int -> IO Int"
  , "runTimed salt = return $! sum"
  , "  [ fromIntegral n + fromIntegral d"
  , "  | j <- [1 .. 200 :: Int]"
  , "  , let (n, d) = safeIdxB (bnsU (salt + j)) (10 + ((salt + j) `mod` 2)) ]"
  , "  where"
  , "    bnsU _ = (1, 1) : (-1, 2) : map bmT [2 ..]"
  , "    bmT m"
  , "      | odd m = (0, 1)"
  , "      | otherwise ="
  , "          let ks = [0 .. m - 1] :: [Int]"
  , "              s = foldl addR (0, 1) [ (choose (fromIntegral m + 1) (fromIntegral k) * fst (safeIdxB (bnsU 0) k), snd (safeIdxB (bnsU 0) k)) | k <- ks ]"
  , "          in norm (-fst s, snd s * (fromIntegral m + 1))"
  ]
  ++ timedOracleFooter

-- | Timed unit: the table index varies with the seed (@10 + sj mod 2@)
-- through the linked @wo60_opaque_i64@ barrier, so @opt -O2@ cannot
-- compile-time-evaluate the Bernoulli table; each timed iteration runs
-- 200 evaluations so the cell measures well above 0.1 ms on both sides.
bernTimed :: LlvmValue -> B LlvmValue
bernTimed s = do
  z <- opaqueI64 (c64 0)
  sO <- add64 s z
  m <- urem64 sO (c64 2)
  idx <- add64 (c64 10) m
  n <- callE "bern_kernel" bernKTy [c64 0, idx]
  d <- callE "bern_kernel" bernKTy [c64 1, idx]
  add64 n d

bernProg :: NofibProg
bernProg = NofibProg
  { npName = "bernoulli"
  , npCategory = "imaginary"
  , npOracle = bernOracle
  , npModule = mkGhcModule "bernoulli"
      [ mkEntry "bern_kernel" bernKFunc 11
      , mkEntry "bern_kernel2" bernWrapFunc 12
      ]
      [ mkTimedMain bernBody bernTimed 200
      , bernGcdFunc
      , bernAbsFunc
      , bernBclFunc
      , bernBchooseFunc
      , bernBSumFunc
      , bernOuterFunc
      ]
      []
      [opaqueI64Decl]
  }

-- ---------------------------------------------------------------------------
-- * 7. digits-of-e1 (imaginary): S = sum_{k=0..20} 10^9 div k!
-- ---------------------------------------------------------------------------

e9FactTy :: LlvmType
e9FactTy = TyFun i64 [i64, i64] False

e9SumTy :: LlvmType
e9SumTy = TyFun i64 [i64, i64] False

e9FactFunc :: LlvmFunc
e9FactFunc = buildFunc (defSpec "e9_fact" i64 [(i64, []), (i64, [])]) $ do
  smallE <- icmp64 ICmpSle (arg 0) (c64 1)
  condBrTo smallE "e9fDone" "e9fStep"
  startBlock "e9fDone"
  retV i64 (arg 1)
  startBlock "e9fStep"
  aE <- mul64 (arg 1) (arg 0)
  kE <- sub64 (arg 0) (c64 1)
  mE <- callMustTail "e9_fact" CCFast e9FactTy [kE, aE]
  case mE of
    Just rE -> retV i64 (val rE)
    Nothing -> unreachable

e9SumFunc :: LlvmFunc
e9SumFunc = buildFunc (defSpec "e9_sum" i64 [(i64, []), (i64, [])]) $ do
  overE <- icmp64 ICmpSgt (arg 0) (c64 20)
  condBrTo overE "e9sDone" "e9sStep"
  startBlock "e9sDone"
  retV i64 (arg 1)
  startBlock "e9sStep"
  fE <- callE "e9_fact" e9FactTy [arg 0, c64 1]
  tE <- udiv64 (c64 1000000000) fE
  a2E <- add64 (arg 1) tE
  k2E <- add64 (arg 0) (c64 1)
  m2E <- callMustTail "e9_sum" CCFast e9SumTy [k2E, a2E]
  case m2E of
    Just r2E -> retV i64 (val r2E)
    Nothing -> unreachable

e9WrapFunc :: LlvmFunc
e9WrapFunc = buildFunc (defSpec "e9_sum2" i64 []) $ do
  rEW <- callE "e9_sum" e9SumTy [c64 0, c64 0]
  retV i64 rEW

e9Body :: B ()
e9Body = do
  r1E <- callE "e9_sum" e9SumTy [c64 0, c64 0]
  printI64Ln r1E
  mGE <- callGot 2 (c32 0) CCFast e9SumTy [c64 0, c64 0]
  case mGE of
    Just gE -> printI64Ln (val gE)
    Nothing -> unreachable

e9Oracle :: String
e9Oracle = unlines
  [ "module Main (main) where"
  , "import GHC.Clock (getMonotonicTimeNSec)"
  , "import System.Environment (getArgs)"
  , "fact :: Integer -> Integer"
  , "fact k = product [1 .. k]"
  , "printOracle :: IO ()"
  , "printOracle = do"
  , "  let s = sum [ 1000000000 `div` fact k | k <- [0 .. 20] ]"
  , "  print s"
  , "  print s"
  , "factInt :: Int -> Int"
  , "factInt k = product [1 .. k]"
  , "{-# NOINLINE runTimed #-}"
  , "runTimed :: Int -> IO Int"
  , "runTimed salt ="
  , "  return $! sum [foldl (\\a k -> a + (1000000000 `quot` factInt k)) (salt + j) [0 .. 20 :: Int] | j <- [1 .. 1000 :: Int]]"
  ]
  ++ timedOracleFooter

-- | Timed unit: seed-mixed accumulator, identical trip count. The
-- 21-term sum is tiny, so each timed iteration repeats it 1000 times
-- (well above 0.1 ms on both sides).
e9Timed :: LlvmValue -> B LlvmValue
e9Timed s = callE "e9_sum" e9SumTy [c64 0, s]

e9Prog :: NofibProg
e9Prog = NofibProg
  { npName = "digits-of-e1"
  , npCategory = "imaginary"
  , npOracle = e9Oracle
  , npModule = mkGhcModule "digits-of-e1"
      [ mkEntry "e9_sum" e9SumFunc 13
      , mkEntry "e9_sum2" e9WrapFunc 14
      ]
      [mkTimedMain e9Body e9Timed 1000, e9FactFunc]
      []
      []
  }

-- ---------------------------------------------------------------------------
-- * 8. integrate (spectral): Riemann sum for ∫0..1 x²dx, n = 10000000
--
-- NOTE: the term is ((h*h)*x)*x and the sum folds i = 1..n in order on
-- both sides. GHC Double and LLVM double are both IEEE-754 double with
-- the same operation order, so the final bits agree exactly.
-- ---------------------------------------------------------------------------

intLoopTy :: LlvmType
intLoopTy = TyFun TyDouble [i64, i64, TyDouble] False

intKTy :: LlvmType
intKTy = TyFun i64 [] False

intLoopFunc :: LlvmFunc
intLoopFunc = buildFunc
  (defSpec "int_loop" TyDouble [(i64, []), (i64, []), (TyDouble, [])]) $ do
    doneL <- icmp64 ICmpSgt (arg 0) (arg 1)
    condBrTo doneL "intDone" "intStep"
    startBlock "intDone"
    retV TyDouble (arg 2)
    startBlock "intStep"
    xdL <- siToFP (arg 0)
    ndL <- siToFP (arg 1)
    xiL <- emitT (IBinop BFDiv [] TyDouble xdL ndL)
    t1L <- fmul (doubleConst 0.0000001) (doubleConst 0.0000001)
    t2L <- fmul t1L (val xiL)
    tL <- fmul t2L (val xiL)
    aL <- fadd (arg 2) tL
    iL <- add64 (arg 0) (c64 1)
    mL <- callMustTail "int_loop" CCFast intLoopTy [iL, arg 1, aL]
    case mL of
      Just rL -> retV TyDouble (val rL)
      Nothing -> unreachable

intKFunc :: LlvmFunc
intKFunc = buildFunc (defSpec "int_kernel" i64 []) $ do
  sK <- callE "int_loop" intLoopTy [c64 1, c64 10000000, doubleConst 0]
  scK <- fmul sK (doubleConst 1000000000)
  rK <- fpToSI scK
  retV i64 rK

intBody :: B ()
intBody = do
  r1L <- callE "int_kernel" intKTy []
  printI64Ln r1L
  mGL <- callGot 1 (c32 0) CCFast intKTy []
  case mGL of
    Just gL -> printI64Ln (val gL)
    Nothing -> unreachable

intOracle :: String
intOracle = unlines
  [ "module Main (main) where"
  , "import GHC.Clock (getMonotonicTimeNSec)"
  , "import System.Environment (getArgs)"
  , "-- Term ((h*h)*x)*x and fold order i = 1..n match the LLVM loop exactly,"
  , "-- so the IEEE-754 double bits agree."
  , "printOracle :: IO ()"
  , "printOracle = do"
  , "  let n = 10000000 :: Int"
  , "      h = 1e-7 :: Double"
  , "      s = foldl (\\a i -> let x = fromIntegral i / fromIntegral n in a + ((h * h * x) * x)) 0 [1 .. n]"
  , "      r = floor (s * 1e9) :: Int"
  , "  print r"
  , "  print r"
  , "{-# NOINLINE runTimed #-}"
  , "runTimed :: Int -> IO Int"
  , "runTimed salt ="
  , "  let n = 10000000 :: Int"
  , "      h = 1e-7 :: Double"
  , "      s = foldl (\\a i -> let x = fromIntegral i / fromIntegral n in a + ((h * h * x) * x)) (fromIntegral salt) [1 .. n]"
  , "      r = floor (s * 1e9) :: Int"
  , "  in return $! r"
  ]
  ++ timedOracleFooter

-- | Timed unit: the same 10M-iteration double loop with a
-- seed-converted accumulator (identical trip count).
intTimed :: LlvmValue -> B LlvmValue
intTimed s = do
  accD <- siToFP s
  r <- callE "int_loop" intLoopTy [c64 1, c64 10000000, accD]
  fpToSI r

intProg :: NofibProg
intProg = NofibProg
  { npName = "integrate"
  , npCategory = "spectral"
  , npOracle = intOracle
  , npModule = mkGhcModule "integrate"
      [mkEntry "int_kernel" intKFunc 15]
      [mkTimedMain intBody intTimed 1, intLoopFunc]
      []
      []
  }

-- ---------------------------------------------------------------------------
-- * 9. rfib (imaginary): naive fib 29, twice
-- ---------------------------------------------------------------------------

fibTy :: LlvmType
fibTy = TyFun i64 [i64] False

fibFunc :: LlvmFunc
fibFunc = buildFunc (defSpec "rfib" i64 [(i64, [])]) $ do
  smallR <- icmp64 ICmpSle (arg 0) (c64 1)
  condBrTo smallR "fibBase" "fibRec"
  startBlock "fibBase"
  retV i64 (arg 0)
  startBlock "fibRec"
  aR <- sub64 (arg 0) (c64 1)
  bR <- sub64 (arg 0) (c64 2)
  f1R <- callE "rfib" fibTy [aR]
  f2R <- callE "rfib" fibTy [bR]
  sR <- add64 f1R f2R
  retV i64 sR

fibWrapFunc :: LlvmFunc
fibWrapFunc = buildFunc (defSpec "rfib2" i64 []) $ do
  rFW <- callE "rfib" fibTy [c64 29]
  retV i64 rFW

fibBody :: B ()
fibBody = do
  r1R <- callE "rfib" fibTy [c64 29]
  printI64Ln r1R
  mGR <- callGot 2 (c32 0) CCFast fibTy [c64 29]
  case mGR of
    Just gR -> printI64Ln (val gR)
    Nothing -> unreachable

fibOracle :: String
fibOracle = unlines
  [ "module Main (main) where"
  , "import GHC.Clock (getMonotonicTimeNSec)"
  , "import System.Environment (getArgs)"
  , "fib :: Int -> Int"
  , "fib n"
  , "  | n <= 1 = n"
  , "  | otherwise = fib (n - 1) + fib (n - 2)"
  , "printOracle :: IO ()"
  , "printOracle = do"
  , "  let r = fib 29"
  , "  print r"
  , "  print r"
  , "{-# NOINLINE runTimed #-}"
  , "runTimed :: Int -> IO Int"
  , "runTimed salt = return $! fib (29 + (salt `mod` 2))"
  ]
  ++ timedOracleFooter

-- | Timed unit: the argument varies with the seed (@29 + sj mod 2@)
-- through the linked @wo60_opaque_i64@ barrier, so @opt -O2@ cannot
-- compile-time-evaluate the tree recursion to a constant.
fibTimed :: LlvmValue -> B LlvmValue
fibTimed s = do
  z <- opaqueI64 (c64 0)
  sO <- add64 s z
  m <- urem64 sO (c64 2)
  n <- add64 (c64 29) m
  callE "rfib" fibTy [n]

fibProg :: NofibProg
fibProg = NofibProg
  { npName = "rfib"
  , npCategory = "imaginary"
  , npOracle = fibOracle
  , npModule = mkGhcModule "rfib"
      [ mkEntry "rfib" fibFunc 16
      , mkEntry "rfib2" fibWrapFunc 17
      ]
      [mkTimedMain fibBody fibTimed 1]
      []
      [opaqueI64Decl]
  }

-- ---------------------------------------------------------------------------
-- * 10. exp3_8 (imaginary): 3^18 = 387420489, twice
-- ---------------------------------------------------------------------------

expPowTy :: LlvmType
expPowTy = TyFun i64 [i64, i64, i64] False

expKTy :: LlvmType
expKTy = TyFun i64 [] False

expPowFunc :: LlvmFunc
expPowFunc = buildFunc
  (defSpec "exp_pow" i64 [(i64, []), (i64, []), (i64, [])]) $ do
    zX <- icmp64 ICmpEq (arg 1) (c64 0)
    condBrTo zX "expDone" "expStep"
    startBlock "expDone"
    retV i64 (arg 2)
    startBlock "expStep"
    aX <- mul64 (arg 2) (arg 0)
    eX <- sub64 (arg 1) (c64 1)
    mX <- callMustTail "exp_pow" CCFast expPowTy [arg 0, eX, aX]
    case mX of
      Just rX -> retV i64 (val rX)
      Nothing -> unreachable

expKFunc :: LlvmFunc
expKFunc = buildFunc (defSpec "exp_kernel" i64 []) $ do
  rXK <- callE "exp_pow" expPowTy [c64 3, c64 18, c64 1]
  retV i64 rXK

expBody :: B ()
expBody = do
  r1X <- callE "exp_kernel" expKTy []
  printI64Ln r1X
  mGX <- callGot 1 (c32 0) CCFast expKTy []
  case mGX of
    Just gX -> printI64Ln (val gX)
    Nothing -> unreachable

expOracle :: String
expOracle = unlines
  [ "module Main (main) where"
  , "import GHC.Clock (getMonotonicTimeNSec)"
  , "import System.Environment (getArgs)"
  , "pow3 :: Int -> Int -> Int"
  , "pow3 _ 0 = 1"
  , "pow3 b e = b * pow3 b (e - 1)"
  , "printOracle :: IO ()"
  , "printOracle = do"
  , "  let r = pow3 3 18"
  , "  print r"
  , "  print r"
  , "{-# NOINLINE runTimed #-}"
  , "runTimed :: Int -> IO Int"
  , "runTimed salt = return $! sum [pow3 (3 + salt + j) 18 | j <- [1 .. 8000 :: Int]]"
  ]
  ++ timedOracleFooter

-- | Timed unit: the base varies with the seed (@3 + sj mod 2@) through
-- the linked @wo60_opaque_i64@ barrier, so @opt -O2@ cannot
-- compile-time-evaluate the 18-mult chain; repeated 8000 times per
-- iteration (well above 0.1 ms on both sides).
expTimed :: LlvmValue -> B LlvmValue
expTimed s = do
  z <- opaqueI64 (c64 0)
  sO <- add64 s z
  m <- urem64 sO (c64 2)
  base <- add64 (c64 3) m
  callE "exp_pow" expPowTy [base, c64 18, s]

expProg :: NofibProg
expProg = NofibProg
  { npName = "exp3_8"
  , npCategory = "imaginary"
  , npOracle = expOracle
  , npModule = mkGhcModule "exp3_8"
      [mkEntry "exp_kernel" expKFunc 18]
      [mkTimedMain expBody expTimed 8000, expPowFunc]
      []
      [opaqueI64Decl]
  }

-- ---------------------------------------------------------------------------
-- * 11. ackermann (imaginary): A(3,7), twice
--
-- NOTE: the standard recurrence below yields A(3,7) = 2^10 - 3 = 1021.
-- Both oracle and LLVM implement this same recurrence, so they agree
-- byte-identically by construction.
-- ---------------------------------------------------------------------------

ackTy :: LlvmType
ackTy = TyFun i64 [i64, i64] False

ackFunc :: LlvmFunc
ackFunc = buildFunc (defSpec "ack" i64 [(i64, []), (i64, [])]) $ do
  mzA <- icmp64 ICmpEq (arg 0) (c64 0)
  condBrTo mzA "ackM0" "ackC1"
  startBlock "ackM0"
  rA0 <- add64 (arg 1) (c64 1)
  retV i64 rA0
  startBlock "ackC1"
  nzA <- icmp64 ICmpEq (arg 1) (c64 0)
  condBrTo nzA "ackN0" "ackE"
  startBlock "ackN0"
  m1A <- sub64 (arg 0) (c64 1)
  mAA <- callMustTail "ack" CCFast ackTy [m1A, c64 1]
  case mAA of
    Just rAA -> retV i64 (val rAA)
    Nothing -> unreachable
  startBlock "ackE"
  n1A <- sub64 (arg 1) (c64 1)
  inA <- callE "ack" ackTy [arg 0, n1A]
  m1B <- sub64 (arg 0) (c64 1)
  mAB <- callMustTail "ack" CCFast ackTy [m1B, inA]
  case mAB of
    Just rAB -> retV i64 (val rAB)
    Nothing -> unreachable

ackWrapFunc :: LlvmFunc
ackWrapFunc = buildFunc (defSpec "ack2" i64 []) $ do
  rAW <- callE "ack" ackTy [c64 3, c64 7]
  retV i64 rAW

ackBody :: B ()
ackBody = do
  r1A <- callE "ack" ackTy [c64 3, c64 7]
  printI64Ln r1A
  mGA <- callGot 2 (c32 0) CCFast ackTy [c64 3, c64 7]
  case mGA of
    Just gA -> printI64Ln (val gA)
    Nothing -> unreachable

ackOracle :: String
ackOracle = unlines
  [ "module Main (main) where"
  , "import GHC.Clock (getMonotonicTimeNSec)"
  , "import System.Environment (getArgs)"
  , "-- NOTE: this recurrence gives A(3,7) = 2^10 - 3 = 1021."
  , "ack :: Int -> Int -> Int"
  , "ack m n"
  , "  | m == 0 = n + 1"
  , "  | n == 0 = ack (m - 1) 1"
  , "  | otherwise = ack (m - 1) (ack m (n - 1))"
  , "printOracle :: IO ()"
  , "printOracle = do"
  , "  let r = ack 3 7"
  , "  print r"
  , "  print r"
  , "{-# NOINLINE runTimed #-}"
  , "runTimed :: Int -> IO Int"
  , "runTimed salt = return $! (ack 3 (7 + (salt `mod` 2)) + ack 3 7)"
  ]
  ++ timedOracleFooter

-- | Timed unit: the second argument varies with the seed (@7 + sj mod 2@)
-- through the linked @wo60_opaque_i64@ barrier, so @opt -O2@ cannot
-- compile-time-evaluate the nested recursion to a constant.
ackTimed :: LlvmValue -> B LlvmValue
ackTimed s = do
  z <- opaqueI64 (c64 0)
  sO <- add64 s z
  m <- urem64 sO (c64 2)
  n2 <- add64 (c64 7) m
  callE "ack" ackTy [c64 3, n2]

ackProg :: NofibProg
ackProg = NofibProg
  { npName = "ackermann"
  , npCategory = "imaginary"
  , npOracle = ackOracle
  , npModule = mkGhcModule "ackermann"
      [ mkEntry "ack" ackFunc 19
      , mkEntry "ack2" ackWrapFunc 20
      ]
      [mkTimedMain ackBody ackTimed 2]
      []
      [opaqueI64Decl]
  }

-- ---------------------------------------------------------------------------
-- * 12. x2n1 (imaginary): 2^40 - 1 via loop, twice
-- ---------------------------------------------------------------------------

pow2Ty :: LlvmType
pow2Ty = TyFun i64 [i64, i64, i64] False

pow2Func :: LlvmFunc
pow2Func = buildFunc (defSpec "p2_loop" i64 [(i64, []), (i64, []), (i64, [])]) $ do
  done2 <- icmp64 ICmpSge (arg 0) (c64 40)
  condBrTo done2 "p2Done" "p2Step"
  startBlock "p2Done"
  retV i64 (arg 1)
  startBlock "p2Step"
  d2 <- add64 (arg 1) (arg 1)
  a2 <- add64 d2 (c64 1)
  -- Non-affine accumulator: the geometric doubling recurrence would
  -- otherwise close-form to @s * 2^k + (2^k - 1)@; @a2 ^ z@ with
  -- runtime @z == 0@ is the identity value-wise but keeps the loop live.
  a2x <- xor64 a2 (arg 2)
  i2 <- add64 (arg 0) (c64 1)
  m2 <- callMustTail "p2_loop" CCFast pow2Ty [i2, a2x, arg 2]
  case m2 of
    Just r2 -> retV i64 (val r2)
    Nothing -> unreachable

pow2WrapFunc :: LlvmFunc
pow2WrapFunc = buildFunc (defSpec "p2_loop2" i64 []) $ do
  r2W <- callE "p2_loop" pow2Ty [c64 0, c64 0, c64 0]
  retV i64 r2W

pow2Body :: B ()
pow2Body = do
  r12 <- callE "p2_loop" pow2Ty [c64 0, c64 0, c64 0]
  printI64Ln r12
  mG2 <- callGot 2 (c32 0) CCFast pow2Ty [c64 0, c64 0, c64 0]
  case mG2 of
    Just g2 -> printI64Ln (val g2)
    Nothing -> unreachable

pow2Oracle :: String
pow2Oracle = unlines
  [ "module Main (main) where"
  , "import GHC.Clock (getMonotonicTimeNSec)"
  , "import System.Environment (getArgs)"
  , "go :: Int -> Int -> Int"
  , "go i acc"
  , "  | i >= 40 = acc"
  , "  | otherwise = go (i + 1) (2 * acc + 1)"
  , "printOracle :: IO ()"
  , "printOracle = do"
  , "  let r = go 0 0"
  , "  print r"
  , "  print r"
  , "{-# NOINLINE runTimed #-}"
  , "runTimed :: Int -> IO Int"
  , "runTimed salt = return $! sum [go 0 (fromIntegral (salt + j)) | j <- [1 .. 8000 :: Int]]"
  ]
  ++ timedOracleFooter

-- | Timed unit: seed-mixed accumulator over the 40-step doubling chain
-- with the linked-opaque zero mask, repeated 8000 times per iteration
-- (well above 0.1 ms on both sides).
pow2Timed :: LlvmValue -> B LlvmValue
pow2Timed s = do
  z <- opaqueI64 (c64 0)
  callE "p2_loop" pow2Ty [c64 0, s, z]

pow2Prog :: NofibProg
pow2Prog = NofibProg
  { npName = "x2n1"
  , npCategory = "imaginary"
  , npOracle = pow2Oracle
  , npModule = mkGhcModule "x2n1"
      [ mkEntry "p2_loop" pow2Func 21
      , mkEntry "p2_loop2" pow2WrapFunc 22
      ]
      [mkTimedMain pow2Body pow2Timed 8000]
      []
      [opaqueI64Decl]
  }

-- ---------------------------------------------------------------------------
-- * Suite
-- ---------------------------------------------------------------------------

-- | The twelve nofib programs, in order.
nofibProgs :: [NofibProg]
nofibProgs =
  [ takProg
  , heapProg
  , qProg
  , primeProg
  , svProg
  , bernProg
  , e9Prog
  , intProg
  , fibProg
  , expProg
  , ackProg
  , pow2Prog
  ]

-- | Strict single-pass program census: explicit total recursion
-- instead of repeated 'length' traversals by campaign tooling.
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
nofibProgCountB3 :: Int
nofibProgCountB3 = go 0 nofibProgs
  where
    go :: Int -> [NofibProg] -> Int
    go !n [] = n
    go !n (_ : rest) = go (n + 1) rest

-- | Strict single-pass name set: O(log N) membership probes for
-- campaign tooling instead of repeated list 'elem' scans.
-- Explicit recursion keeps the set-build total with no
-- qualified-list fold import.
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
nofibProgNameSetB3 :: Set String
nofibProgNameSetB3 = go Set.empty nofibProgs
  where
    go :: Set String -> [NofibProg] -> Set String
    go !s [] = s
    go !s (p : rest) = go (Set.insert (npName p) s) rest

-- | O(log N) membership probe over 'nofibProgNameSetB3'.
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
memberNofibB3 :: String -> Bool
memberNofibB3 name = Set.member name nofibProgNameSetB3

-- | Strict single-pass index from program name to program: O(log N)
-- probes instead of repeated linear scans. It does NOT replace the
-- 'nofibProgs' traversal (duplicate names collapse in a 'Map');
-- the check pins their agreement on the duplicate-free suite list.
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
nofibProgIndexB3 :: Map.Map String NofibProg
nofibProgIndexB3 = go Map.empty nofibProgs
  where
    go :: Map.Map String NofibProg -> [NofibProg] -> Map.Map String NofibProg
    go !m [] = m
    go !m (p : rest) = go (Map.insert (npName p) p m) rest

-- | O(log N) program probe. 'Nothing' on unknown names.
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
lookupNofibB3 :: String -> Maybe NofibProg
lookupNofibB3 name = Map.lookup name nofibProgIndexB3
