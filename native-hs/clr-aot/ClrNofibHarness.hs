-- SPDX-License-Identifier: Apache-2.0
-- | Pure-Haskell CLR NoFib kernel and differential conformance harness.
--
-- Twelve representative NoFib benchmark kernels (@imaginary@: @rfib@,
-- @tak@, @primes@, @queens@, @exp3_8@, @wheel-sieve1@; @spectral@:
-- @fibheaps@, @integer@, @gcd@; @real@\/@shootout@: @binary-trees@,
-- @fannkuch-redux@, @pidigits@-step) are built directly as CIL
-- assemblies, run through 'CilDllWriter.writeDll' ->
-- 'PeCliVerifier.verifyDll' -> 'CilSimOracle.evalMethod', and checked
-- byte-for-byte against native Haskell reference oracles, in BOTH
-- standard CoreCLR multi-cap mode AND 'IsFixedSingleCap' @-N1@
-- NativeAOT mode (via 'ClrAotSingleCapOpt'). The CIL uses only the
-- oracle-covered integer\/branch\/call\/object subset (no integer
-- arrays, which the oracle loudly refuses), so every kernel genuinely
-- computes: recursive @rfib@\/@tak@, trial-division prime sieves,
-- backtracking 7-queens (40 solutions), power loops, iterative
-- Fibonacci, factorial, Euclid loops, a heap-allocated binary tree
-- (15 nodes) with checksum, swap-based 7-permutation fannkuch (16
-- max flips), and a BBP hex-digit-of-pi step (digit 3 = 15).
--
-- A 'JstgToCil' integration leg lowers a minimal synthetic JSTG
-- identity binding through the real frontend path and checks it the
-- same way. 'nofibReportJson' emits a JSON report compatible with
-- @scripts\/perf_dashboard.py --ingest-clr-nofib-json@.
module ClrNofibHarness
  ( NofibMode (..)
  , NofibKernel (..)
  , NofibResult (..)
  , nofibKernels
  , nofibKernelNames
  , runNofibKernel
  , runNofibSuite
  , nofibReportJson
  , jstgIdentityDoc
  , runJstgIdentityLeg
  , expectedNofibValue
  , modeName
  ) where

import CilAst
  ( CilAssembly (..)
  , CilField (..)
  , CilInstr (..)
  , CilLocal (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  , CilTypeRef (..)
  , CallSite (..)
  , ConvKind (..)
  , FieldRefSite (..)
  , Label (..)
  , mscorlibRef
  , sysObject
  , version0000
  )
import CilDllWriter (writeDll)
import CilSimOracle (OracleValue (..), evalMethod)
import ClrAotSingleCapOpt (optimizeCilForAotSingleCap)
import qualified Data.ByteString as BS
import Data.Int (Int32)
import Data.List (isInfixOf, nub, permutations, sort)
import Data.Word (Word32)
import qualified Jstg.Ast as Ast
import JstgToCil (lowerDocWithName)
import PeCliVerifier (listMethods, verifyDll)

-- | Conformance mode under test.
data NofibMode = NofibMultiCap | NofibAotSingleCap
  deriving (Eq, Show)

-- | Report-stable mode name.
modeName :: NofibMode -> String
modeName NofibMultiCap = "multicap"
modeName NofibAotSingleCap = "aot-singlecap-N1"

-- | One representative kernel: CIL assembly plus native reference.
data NofibKernel = NofibKernel
  { nkName :: String
  , nkArgs :: [Integer]
  , nkRef :: OracleValue
  , nkAsm :: CilAssembly
  }

-- | Outcome of one kernel run in one mode.
data NofibResult = NofibResult
  { nrName :: String
  , nrMode :: String
  , nrExpected :: OracleValue
  , nrGot :: OracleValue
  , nrDllBytes :: Int
  , nrPass :: Bool
  }

-- ------------------------------------------------------------ builders

nsNofib :: String
nsNofib = "Nofib"

kernelsRef :: CilTypeRef
kernelsRef = CilTypeRef Nothing nsNofib "Kernels"

-- | Static call site on the kernels class.
kCall :: String -> [CilType] -> CilType -> CallSite
kCall name params ret = CallSite kernelsRef name False [] ret params

-- | Plain public static method with initlocals and writer-computed maxstack.
mkStatic :: String -> CilType -> [(String, CilType)] -> [CilType] -> [CilInstr] -> CilMethod
mkStatic name ret params locals body =
  CilMethod name ret params True True False True
    (map (`CilLocal` False) locals) Nothing body Nothing False

-- | One class holding the given static methods (plus optional statics).
mkKernelsClass :: [CilField] -> [CilMethod] -> CilTypeDef
mkKernelsClass fields methods = CilTypeDef
  { tdNamespace = nsNofib
  , tdName = "Kernels"
  , tdPublic = True
  , tdSealed = True
  , tdAbstract = False
  , tdExtends = sysObject
  , tdFields = fields
  , tdMethods = methods
  }

-- | Single-class kernel assembly.
mkKernelAsm :: String -> [CilField] -> [CilMethod] -> CilAssembly
mkKernelAsm name fields methods =
  CilAssembly name version0000 [mkKernelsClass fields methods] Nothing

i4 :: Int -> CilInstr
i4 k = ILdcI4 (fromIntegral k :: Int32)

arg :: Int -> CilInstr
arg k = ILdArg (fromIntegral k :: Word32)

-- ------------------------------------------------------------ references

rfibRef :: Integer -> Integer
rfibRef n
  | n < 2 = n
  | otherwise = rfibRef (n - 1) + rfibRef (n - 2)

takRef :: Integer -> Integer -> Integer -> Integer
takRef x y z
  | x <= y = z
  | otherwise = takRef (takRef (x - 1) y z) (takRef (y - 1) z x) (takRef (z - 1) x y)

isPrimeRef :: Integer -> Bool
isPrimeRef k
  | k < 2 = False
  | k == 2 = True
  | even k = False
  | otherwise = all (\d -> k `rem` d /= 0) [3, 5 .. isqrt k]
  where
    isqrt :: Integer -> Integer
    isqrt = floor . sqrt . (fromIntegral :: Integer -> Double)

primesLeRef :: Integer -> Integer
primesLeRef n = fromIntegral (length (filter isPrimeRef [2 .. n]))

queensRef :: Integer -> Integer
queensRef n = count 0 []
  where
    count :: Integer -> [Integer] -> Integer
    count row placed
      | row == n = 1
      | otherwise = sum
          [ if safe c 0 placed then count (row + 1) (c : placed) else 0
          | c <- [0 .. n - 1]
          ]
    safe :: Integer -> Integer -> [Integer] -> Bool
    safe _ _ [] = True
    safe c d (col : rest) =
      c /= col && abs (c - col) /= d + 1 && safe c (d + 1) rest

powRef :: Integer -> Integer -> Integer
powRef _ 0 = 1
powRef b e = b * powRef b (e - 1)

fibIterRef :: Integer -> Integer
fibIterRef n = go n 0 1
  where
    go 0 a _ = a
    go k a b = go (k - 1) b (a + b)

factRef :: Integer -> Integer
factRef n = product [1 .. n]

treeNodesRef :: Int -> Integer
treeNodesRef d = 2 ^ d - 1

flipsCountRef :: [Int] -> Int
flipsCountRef xs = go xs 0
  where
    go :: [Int] -> Int -> Int
    go zs c = case zs of
      (0 : _) -> c
      (k : _) -> go (revPrefix (k + 1) zs) (c + 1)
      [] -> c
    revPrefix :: Int -> [Int] -> [Int]
    revPrefix n zs = let (pre, post) = splitAt n zs in reverse pre ++ post

fannkRef :: Int -> Integer
fannkRef n = fromIntegral (go (permutations [0 .. n - 1]) 0)
  where
    go :: [[Int]] -> Int -> Int
    go [] acc = acc
    go (p : ps) acc = go ps (max acc (flipsCountRef p))

powmodRef :: Int -> Int -> Int
powmodRef e m = go e 1 16
  where
    go 0 r _ = r `rem` m
    go k r b
      | odd k = go (k - 1) ((r * b) `rem` m) b
      | otherwise = go (k `div` 2) r ((b * b) `rem` m)

bbpSRef :: Int -> Double
bbpSRef j =
  sum [ fromIntegral (powmodRef (3 - k) (8 * k + j)) / fromIntegral (8 * k + j)
      | k <- [0 .. 3]
      ]
  + sum [ sixteenth (k - 3) / fromIntegral (8 * k + j) | k <- [4 .. 33] ]
  where
    sixteenth :: Int -> Double
    sixteenth e = go e 1.0
      where
        go 0 p = p
        go k p = go (k - 1) (p / 16.0)

bbpDigitRef :: Int -> Integer
bbpDigitRef _ =
  let x = 4.0 * bbpSRef 1 - 2.0 * bbpSRef 4 - bbpSRef 5 - bbpSRef 6
      -- Shift positive: the combination can be a negative near-integer
      -- (digit 3 sits at ~-0.04), where truncation is not floor.
      xPos = x + 1000.0
      frac = xPos - fromIntegral (truncate xPos :: Int)
  in floor (16.0 * frac :: Double)

-- ------------------------------------------------------------ kernels

-- | @rfib 11 = 89@: naive double recursion through a static call.
rfibAsm :: CilAssembly
rfibAsm = mkKernelAsm "nofib-rfib" []
  [ mkStatic "rfib" TInt32 [("n", TInt32)] []
      [ arg 0, i4 2, IClt, IBrTrue (Label "rfib_base")
      , arg 0, i4 1, ISub, ICall (kCall "rfib" [TInt32] TInt32)
      , arg 0, i4 2, ISub, ICall (kCall "rfib" [TInt32] TInt32)
      , IAdd, IRet
      , ILabel (Label "rfib_base"), arg 0, IRet
      ]
  ]

-- | @tak 18 12 6 = 7@: triple-nested static recursion.
takAsm :: CilAssembly
takAsm = mkKernelAsm "nofib-tak" []
  [ mkStatic "tak" TInt32
      [("x", TInt32), ("y", TInt32), ("z", TInt32)] []
      [ arg 0, arg 1, ICgt, IBrFalse (Label "tak_ret")
      , arg 0, i4 1, ISub, arg 1, arg 2, ICall takSite
      , arg 1, i4 1, ISub, arg 2, arg 0, ICall takSite
      , arg 2, i4 1, ISub, arg 0, arg 1, ICall takSite
      , ICall takSite, IRet
      , ILabel (Label "tak_ret"), arg 2, IRet
      ]
  ]
  where
    takSite = kCall "tak" [TInt32, TInt32, TInt32] TInt32

-- | Primes @<= 100@ (25): trial division with even skip.
primesAsm :: CilAssembly
primesAsm = mkKernelAsm "nofib-primes" []
  [ mkStatic "primes" TInt32 [] [TInt32, TInt32, TInt32]
      [ i4 0, IStLoc 0, i4 2, IStLoc 1
      , ILabel (Label "loop_i")
      , ILdLoc 1, i4 100, ICgt, IBrTrue (Label "done")
      , ILdLoc 1, i4 2, ICeq, IBrTrue (Label "prime")
      , ILdLoc 1, i4 2, IRem, IBrFalse (Label "next")
      , i4 3, IStLoc 2
      , ILabel (Label "loop_d")
      , ILdLoc 2, ILdLoc 2, IMul, ILdLoc 1, ICgt, IBrTrue (Label "prime")
      , ILdLoc 1, ILdLoc 2, IRem, IBrFalse (Label "next")
      , ILdLoc 2, i4 2, IAdd, IStLoc 2
      , IBr (Label "loop_d")
      , ILabel (Label "prime")
      , ILdLoc 0, i4 1, IAdd, IStLoc 0
      , ILabel (Label "next")
      , ILdLoc 1, i4 1, IAdd, IStLoc 1
      , IBr (Label "loop_i")
      , ILabel (Label "done")
      , ILdLoc 0, IRet
      ]
  ]

-- | 7-queens (40 solutions): one static method per row @q0..q7@ plus
-- the @queens@ entry. Row @k@ tries every column, checks the @k@
-- statically-placed predecessors (equality plus both diagonals), and
-- recurses with the candidate slotted in position @k@.
queensN :: Int
queensN = 7

queensAsm :: CilAssembly
queensAsm = mkKernelAsm "nofib-queens" []
  (queensEntry : [ qMethod k | k <- [0 .. queensN] ])
  where
    paramsN = [("c" ++ show i, TInt32) | i <- [0 .. queensN - 1]]
    queensEntry = mkStatic "queens" TInt32 [] []
      (replicate queensN (i4 (-1)) ++ [ICall (kCall "q0" (map snd paramsN) TInt32), IRet])
    qMethod :: Int -> CilMethod
    qMethod k
      | k == queensN = mkStatic ("q" ++ show k) TInt32 paramsN [] [i4 1, IRet]
      | otherwise = mkStatic ("q" ++ show k) TInt32 paramsN [TInt32] (body k)
    body :: Int -> [CilInstr]
    body k =
      [i4 0, IStLoc 0]
      ++ concat [cand c | c <- [0 .. queensN - 1]]
      ++ [ILdLoc 0, IRet]
      where
        failL c = Label ("q" ++ show k ++ "_c" ++ show c ++ "_fail")
        cand :: Int -> [CilInstr]
        cand c =
          concat [check j c | j <- [0 .. k - 1]]
          ++ [arg j | j <- [0 .. k - 1]]
          ++ [i4 c]
          ++ replicate (queensN - 1 - k) (i4 (-1))
          ++ [ ICall (kCall ("q" ++ show (k + 1)) (map snd paramsN) TInt32)
             , ILdLoc 0, IAdd, IStLoc 0
             , ILabel (failL c)
             ]
        check :: Int -> Int -> [CilInstr]
        check j c =
          [ arg j, i4 c, ICeq, IBrTrue (failL c)
          , arg j, i4 c, ISub, i4 (k - j), ICeq, IBrTrue (failL c)
          , arg j, i4 c, ISub, i4 (j - k), ICeq, IBrTrue (failL c)
          ]

-- | @3^8 = 6561@: counted power loop.
expAsm :: CilAssembly
expAsm = mkKernelAsm "nofib-exp3_8" []
  [ mkStatic "exp3_8" TInt32 [] [TInt32, TInt32]
      [ i4 1, IStLoc 0, i4 0, IStLoc 1
      , ILabel (Label "loop")
      , ILdLoc 1, i4 8, ICeq, IBrTrue (Label "done")
      , ILdLoc 0, i4 3, IMul, IStLoc 0
      , ILdLoc 1, i4 1, IAdd, IStLoc 1
      , IBr (Label "loop")
      , ILabel (Label "done")
      , ILdLoc 0, IRet
      ]
  ]

-- | Primes @<= 1000@ (168): odd-only trial division sieve analogue.
sieveAsm :: CilAssembly
sieveAsm = mkKernelAsm "nofib-wheel-sieve1" []
  [ mkStatic "wheelSieve" TInt32 [] [TInt32, TInt32, TInt32]
      [ i4 1, IStLoc 0, i4 3, IStLoc 1
      , ILabel (Label "loop_i")
      , ILdLoc 1, i4 1000, ICgt, IBrTrue (Label "done")
      , i4 3, IStLoc 2
      , ILabel (Label "loop_d")
      , ILdLoc 2, ILdLoc 2, IMul, ILdLoc 1, ICgt, IBrTrue (Label "prime")
      , ILdLoc 1, ILdLoc 2, IRem, IBrFalse (Label "next")
      , ILdLoc 2, i4 2, IAdd, IStLoc 2
      , IBr (Label "loop_d")
      , ILabel (Label "prime")
      , ILdLoc 0, i4 1, IAdd, IStLoc 0
      , ILabel (Label "next")
      , ILdLoc 1, i4 2, IAdd, IStLoc 1
      , IBr (Label "loop_i")
      , ILabel (Label "done")
      , ILdLoc 0, IRet
      ]
  ]

-- | Iterative @fib 20 = 6765@ (fibheaps spine analogue).
fibheapsAsm :: CilAssembly
fibheapsAsm = mkKernelAsm "nofib-fibheaps" []
  [ mkStatic "fibheaps" TInt32 [] [TInt32, TInt32, TInt32, TInt32]
      [ i4 0, IStLoc 0, i4 1, IStLoc 1, i4 0, IStLoc 2
      , ILabel (Label "loop")
      , ILdLoc 2, i4 20, ICeq, IBrTrue (Label "done")
      , ILdLoc 0, ILdLoc 1, IAdd, IStLoc 3
      , ILdLoc 1, IStLoc 0
      , ILdLoc 3, IStLoc 1
      , ILdLoc 2, i4 1, IAdd, IStLoc 2
      , IBr (Label "loop")
      , ILabel (Label "done")
      , ILdLoc 0, IRet
      ]
  ]

-- | @12! = 479001600@ (spectral integer-arithmetic analogue).
integerAsm :: CilAssembly
integerAsm = mkKernelAsm "nofib-integer" []
  [ mkStatic "integer" TInt32 [] [TInt32, TInt32]
      [ i4 1, IStLoc 0, i4 2, IStLoc 1
      , ILabel (Label "loop")
      , ILdLoc 1, i4 12, ICgt, IBrTrue (Label "done")
      , ILdLoc 0, ILdLoc 1, IMul, IStLoc 0
      , ILdLoc 1, i4 1, IAdd, IStLoc 1
      , IBr (Label "loop")
      , ILabel (Label "done")
      , ILdLoc 0, IRet
      ]
  ]

-- | @gcd 1071 462 = 21@: Euclid remainder loop over two arguments.
gcdAsm :: CilAssembly
gcdAsm = mkKernelAsm "nofib-gcd" []
  [ mkStatic "gcd" TInt32 [("a", TInt32), ("b", TInt32)]
      [TInt32, TInt32, TInt32]
      [ arg 0, IStLoc 0, arg 1, IStLoc 1
      , ILabel (Label "loop")
      , ILdLoc 1, IBrFalse (Label "done")
      , ILdLoc 0, ILdLoc 1, IRem, IStLoc 2
      , ILdLoc 1, IStLoc 0
      , ILdLoc 2, IStLoc 1
      , IBr (Label "loop")
      , ILabel (Label "done")
      , ILdLoc 0, IRet
      ]
  ]

-- ------------------------------------------------------------ binary trees

nodeRef :: CilTypeRef
nodeRef = CilTypeRef Nothing nsNofib "Node"

nodeVal :: FieldRefSite
nodeVal = FieldRefSite nodeRef "val" TInt32

nodeLeft :: FieldRefSite
nodeLeft = FieldRefSite nodeRef "left" TObject

nodeRight :: FieldRefSite
nodeRight = FieldRefSite nodeRef "right" TObject

objCtorSite :: CallSite
objCtorSite = CallSite (mscorlibRef "System" "Object") ".ctor" True [] TVoid []

nodeCtorSite :: CallSite
nodeCtorSite = CallSite nodeRef ".ctor" True [] TVoid [TInt32, TObject, TObject]

nodeDef :: CilTypeDef
nodeDef = CilTypeDef
  { tdNamespace = nsNofib
  , tdName = "Node"
  , tdPublic = True
  , tdSealed = True
  , tdAbstract = False
  , tdExtends = sysObject
  , tdFields =
      [ CilField "val" TInt32 False True False
      , CilField "left" TObject False True False
      , CilField "right" TObject False True False
      ]
  , tdMethods =
      [ CilMethod ".ctor" TVoid [("v", TInt32), ("l", TObject), ("r", TObject)]
          False True False True [] Nothing
          [ ILdArg 0, ICall objCtorSite
          , ILdArg 0, ILdArg 1, IStFld nodeVal
          , ILdArg 0, ILdArg 2, IStFld nodeLeft
          , ILdArg 0, ILdArg 3, IStFld nodeRight
          , IRet
          ] Nothing False
      ]
  }

buildSite :: CallSite
buildSite = kCall "build" [TInt32] TObject

csumSite :: CallSite
csumSite = kCall "csum" [TObject] TInt32

-- | Perfect tree of depth 4 (15 nodes) with value checksum.
binaryTreesAsm :: CilAssembly
binaryTreesAsm = CilAssembly "nofib-binary-trees" version0000
  [ nodeDef
  , mkKernelsClass []
      [ mkStatic "build" TObject [("d", TInt32)] [TObject, TObject]
          [ arg 0, IBrFalse (Label "leaf")
          , arg 0, i4 1, ISub, ICall buildSite, IStLoc 0
          , arg 0, i4 1, ISub, ICall buildSite, IStLoc 1
          , i4 1, ILdLoc 0, ILdLoc 1, INewObj nodeCtorSite, IRet
          , ILabel (Label "leaf"), ILdNull, IRet
          ]
      , mkStatic "csum" TInt32 [("t", TObject)] [TInt32, TInt32]
          [ arg 0, ILdNull, ICeq, IBrTrue (Label "null")
          , arg 0, ILdFld nodeLeft, ICall csumSite, IStLoc 0
          , arg 0, ILdFld nodeRight, ICall csumSite, IStLoc 1
          , arg 0, ILdFld nodeVal, ILdLoc 0, IAdd, ILdLoc 1, IAdd, IRet
          , ILabel (Label "null"), i4 0, IRet
          ]
      , mkStatic "binaryTrees" TInt32 [] []
          [ i4 4, ICall buildSite, ICall csumSite, IRet ]
      ]
  ] Nothing

-- ------------------------------------------------------------ fannkuch

fannN :: Int
fannN = 7

bestSite :: FieldRefSite
bestSite = FieldRefSite kernelsRef "best" TInt32

permSite :: CallSite
permSite = kCall "perm" (replicate fannN TInt32 ++ [TInt32]) TVoid

flipsSite :: CallSite
flipsSite = kCall "flips" (replicate fannN TInt32) TInt32

-- | Dynamic-index load of @p[idx]@ (index already on the stack).
loadAtArgs :: String -> [CilInstr]
loadAtArgs tag =
  [ISwitch [Label (tag ++ "_ld" ++ show i) | i <- [0 .. fannN - 1]]]
  ++ concat
      [ [ ILabel (Label (tag ++ "_ld" ++ show i))
        , ILdArg (fromIntegral i :: Word32)
        , IBr (Label (tag ++ "_ldEnd"))
        ]
      | i <- [0 .. fannN - 1]
      ]
  ++ [ILabel (Label (tag ++ "_ldEnd"))]

-- | Dynamic-index store @p[idx] = v@ (value then index on the stack).
storeAtArgs :: String -> [CilInstr]
storeAtArgs tag =
  [ISwitch [Label (tag ++ "_st" ++ show i) | i <- [0 .. fannN - 1]]]
  ++ concat
      [ [ ILabel (Label (tag ++ "_st" ++ show i))
        , IStArg (fromIntegral i :: Word32)
        , IBr (Label (tag ++ "_stEnd"))
        ]
      | i <- [0 .. fannN - 1]
      ]
  ++ [ILabel (Label (tag ++ "_stEnd"))]

-- | Swap positions @a@ and @b@ (index code each); scratch is loc 2.
swapAt :: String -> [CilInstr] -> [CilInstr] -> [CilInstr]
swapAt tag idxA idxB =
  idxA ++ loadAtArgs (tag ++ "l") ++ [IStLoc 2]
  ++ idxB ++ loadAtArgs (tag ++ "m") ++ idxA ++ storeAtArgs (tag ++ "n")
  ++ [ILdLoc 2] ++ idxB ++ storeAtArgs (tag ++ "o")

-- | Flip-count of one permutation (prefix reversals, in place on the
-- parameter slots): while @p0 /= 0@, reverse the first @p0+1@
-- elements and count. Locals are @k@, @n@, scratch, @i@, @j@.
flipsMethod :: CilMethod
flipsMethod = mkStatic "flips" TInt32
  [( "p" ++ show i, TInt32) | i <- [0 .. fannN - 1]]
  [TInt32, TInt32, TInt32, TInt32, TInt32]
  ( [ arg 0, IStLoc 0, i4 0, IStLoc 1
    , ILabel (Label "f_loop")
    , ILdLoc 0, IBrFalse (Label "f_done")
    , i4 0, IStLoc 3
    , ILdLoc 0, IStLoc 4
    , ILabel (Label "f_rev")
    , ILdLoc 3, ILdLoc 4, IClt, IBrFalse (Label "f_revDone")
    ] ++ swapAt "fr" [ILdLoc 3] [ILdLoc 4] ++
    [ ILdLoc 3, i4 1, IAdd, IStLoc 3
    , ILdLoc 4, i4 (-1), IAdd, IStLoc 4
    , IBr (Label "f_rev")
    , ILabel (Label "f_revDone")
    , ILdLoc 1, i4 1, IAdd, IStLoc 1
    , arg 0, IStLoc 0
    , IBr (Label "f_loop")
    , ILabel (Label "f_done")
    , ILdLoc 1, IRet
    ]
  )

-- | Recursive permutation generator tracking the max in @best@.
permMethod :: CilMethod
permMethod = mkStatic "perm" TVoid
  ([("p" ++ show i, TInt32) | i <- [0 .. fannN - 1]] ++ [("k", TInt32)])
  [TInt32, TInt32, TInt32]
  ( [ arg 7, i4 7, ICeq, IBrFalse (Label "p_rec")
    ] ++ [arg i | i <- [0 .. fannN - 1]] ++
    [ ICall flipsSite, IStLoc 0
    , ILdLoc 0, ILdSFld bestSite, ICgt, IBrFalse (Label "p_done")
    , ILdLoc 0, IStSFld bestSite
    , ILabel (Label "p_done"), IRet
    , ILabel (Label "p_rec")
    , arg 7, IStLoc 1
    , ILabel (Label "p_loop")
    , ILdLoc 1, i4 7, IClt, IBrFalse (Label "p_end")
    ] ++ swapAt "s1" [arg 7] [ILdLoc 1]
    ++ [arg i | i <- [0 .. fannN - 1]]
    ++ [ arg 7, i4 1, IAdd, ICall permSite ]
    ++ swapAt "s2" [arg 7] [ILdLoc 1]
    ++ [ ILdLoc 1, i4 1, IAdd, IStLoc 1
       , IBr (Label "p_loop")
       , ILabel (Label "p_end"), IRet
       ]
  )

-- | @fannkuch(7) = 16@: max flips over all 5040 permutations.
fannkuchAsm :: CilAssembly
fannkuchAsm = mkKernelAsm "nofib-fannkuch"
  [CilField "best" TInt32 True True False]
  [ flipsMethod
  , permMethod
  , mkStatic "fannkuch" TInt32 [] []
      ( [i4 0, IStSFld bestSite]
        ++ [i4 i | i <- [0 .. fannN - 1]]
        ++ [i4 0, ICall permSite, ILdSFld bestSite, IRet]
      )
  ]

-- ------------------------------------------------------------ pidigits (BBP)

powmodSite :: CallSite
powmodSite = kCall "powmod" [TInt32, TInt32] TInt32

ssumSite :: CallSite
ssumSite = kCall "ssum" [TInt32] TFloat64

-- | @r = 16^e mod m@ (all values stay in int32 range for our inputs).
powmodMethod :: CilMethod
powmodMethod = mkStatic "powmod" TInt32 [("e", TInt32), ("m", TInt32)]
  [TInt32, TInt32, TInt32]
  [ i4 1, IStLoc 0, i4 16, IStLoc 1, arg 0, IStLoc 2
  , ILabel (Label "w_loop")
  , ILdLoc 2, IBrFalse (Label "w_done")
  , ILdLoc 2, i4 2, IRem, IBrFalse (Label "w_sq")
  , ILdLoc 0, ILdLoc 1, IMul, arg 1, IRem, IStLoc 0
  , ILabel (Label "w_sq")
  , ILdLoc 1, ILdLoc 1, IMul, arg 1, IRem, IStLoc 1
  , ILdLoc 2, i4 2, IDiv, IStLoc 2
  , IBr (Label "w_loop")
  , ILabel (Label "w_done")
  , ILdLoc 0, IRet
  ]

-- | One BBP series @S(j)@: head sum @k=0..3@ plus 30 tail terms.
ssumMethod :: CilMethod
ssumMethod = mkStatic "ssum" TFloat64 [("j", TInt32)]
  [TFloat64, TInt32, TFloat64, TInt32, TInt32, TFloat64, TInt32]
  ( [ ILdcR8 0.0, IStLoc 0, i4 0, IStLoc 1
    , ILabel (Label "s_loop1")
    , ILdLoc 1, i4 3, ICgt, IBrTrue (Label "s_tail")
    -- d = 8k+j
    , ILdLoc 1, i4 8, IMul, arg 0, IAdd, IStLoc 4
    -- pw = powmod(3-k, d)
    , i4 3, ILdLoc 1, ISub, ILdLoc 4, ICall powmodSite, IStLoc 3
    -- acc += double(pw)/double(d)
    , ILdLoc 0
    , ILdLoc 3, IConv ConvR8, ILdLoc 4, IConv ConvR8, IDiv
    , IAdd, IStLoc 0
    , ILdLoc 1, i4 1, IAdd, IStLoc 1
    , IBr (Label "s_loop1")
    , ILabel (Label "s_tail")
    , i4 4, IStLoc 1
    , ILabel (Label "s_loop2")
    , ILdLoc 1, i4 33, ICgt, IBrTrue (Label "s_done")
    , ILdLoc 1, i4 8, IMul, arg 0, IAdd, IStLoc 4
    -- p = 16.0^(3-k): repeated division
    , ILdcR8 1.0, IStLoc 5, i4 0, IStLoc 6
    , ILabel (Label "s_pow")
    , ILdLoc 6, ILdLoc 1, i4 3, ISub, IClt, IBrFalse (Label "s_powDone")
    , ILdLoc 5, ILdcR8 16.0, IDiv, IStLoc 5
    , ILdLoc 6, i4 1, IAdd, IStLoc 6
    , IBr (Label "s_pow")
    , ILabel (Label "s_powDone")
    , ILdLoc 0, ILdLoc 5, ILdLoc 4, IConv ConvR8, IDiv, IAdd, IStLoc 0
    , ILdLoc 1, i4 1, IAdd, IStLoc 1
    , IBr (Label "s_loop2")
    , ILabel (Label "s_done")
    , ILdLoc 0, IRet
    ]
  )

-- | BBP hex digit of pi at position 3 (@0xF = 15@).
pidigitsAsm :: CilAssembly
pidigitsAsm = mkKernelAsm "nofib-pidigits" []
  [ powmodMethod
  , ssumMethod
  , mkStatic "pidigits" TInt32 [] []
      [ ILdcR8 4.0, i4 1, ICall ssumSite, IMul
      , ILdcR8 2.0, i4 4, ICall ssumSite, IMul
      , ISub
      , i4 5, ICall ssumSite, ISub
      , i4 6, ICall ssumSite, ISub
      -- Shift positive (the digit-3 combination is a negative
      -- near-integer, where truncation is not floor).
      , ILdcR8 1000.0, IAdd
      -- frac = x - trunc(x)
      , IDup, IConv ConvI4, IConv ConvR8, ISub
      -- digit = trunc(16*frac)
      , ILdcR8 16.0, IMul, IConv ConvI4, IRet
      ]
  ]

-- ------------------------------------------------------------ suite table

-- | All twelve representative kernels with native references.
nofibKernels :: [NofibKernel]
nofibKernels =
  [ NofibKernel "rfib" [11] (VInt (rfibRef 11)) rfibAsm
  , NofibKernel "tak" [18, 12, 6] (VInt (takRef 18 12 6)) takAsm
  , NofibKernel "primes" [] (VInt (primesLeRef 100)) primesAsm
  , NofibKernel "queens" [] (VInt (queensRef (fromIntegral queensN))) queensAsm
  , NofibKernel "exp3_8" [] (VInt (powRef 3 8)) expAsm
  , NofibKernel "wheelSieve" [] (VInt (primesLeRef 1000)) sieveAsm
  , NofibKernel "fibheaps" [] (VInt (fibIterRef 20)) fibheapsAsm
  , NofibKernel "integer" [] (VInt (factRef 12)) integerAsm
  , NofibKernel "gcd" [1071, 462] (VInt 21) gcdAsm
  , NofibKernel "binaryTrees" [] (VInt (treeNodesRef 4)) binaryTreesAsm
  , NofibKernel "fannkuch" [] (VInt (fannkRef fannN)) fannkuchAsm
  , NofibKernel "pidigits" [] (VInt (bbpDigitRef 3)) pidigitsAsm
  ]

-- | Kernel names in suite order.
nofibKernelNames :: [String]
nofibKernelNames = map nkName nofibKernels

-- | Expected native reference value for a kernel name.
expectedNofibValue :: String -> Maybe OracleValue
expectedNofibValue name = nkRef <$> findKernel name
  where
    findKernel :: String -> Maybe NofibKernel
    findKernel n = case filter ((== n) . nkName) nofibKernels of
      [k] -> Just k
      _ -> Nothing

-- | Run one kernel in one mode through the full binary pipeline.
runNofibKernel :: NofibMode -> NofibKernel -> Either String NofibResult
runNofibKernel mode kernel = do
  let asm = case mode of
        NofibMultiCap -> nkAsm kernel
        NofibAotSingleCap ->
          optimizeCilForAotSingleCap True ["-N1"] (nkAsm kernel)
  bytes <- writeDll asm
  _ <- verifyDll bytes
  got <- evalMethod bytes (nkName kernel) (nkArgs kernel)
  let pass = got == nkRef kernel
  if pass
    then Right (NofibResult (nkName kernel) (modeName mode)
      (nkRef kernel) got (BS.length bytes) True)
    else Left ("ClrNofibHarness: kernel " ++ nkName kernel ++ " in mode "
      ++ modeName mode ++ " evaluated to " ++ show got
      ++ " (expected " ++ show (nkRef kernel) ++ ")")

-- | Run the whole suite in one mode.
runNofibSuite :: NofibMode -> [(String, Either String NofibResult)]
runNofibSuite mode = [(nkName k, runNofibKernel mode k) | k <- nofibKernels]

-- | Render an @OracleValue@ as JSON (integers only in this harness).
oracleJson :: OracleValue -> String
oracleJson (VInt k) = show k
oracleJson (VDouble d) = show d
oracleJson (VStr s) = show s
oracleJson VUnit = "null"
oracleJson VNull = "null"
oracleJson (VRef r) = show r

-- | Escape a JSON string (kernel\/mode names are simple, but be total).
jsonStr :: String -> String
jsonStr s = show s

-- | JSON report compatible with
-- @scripts\/perf_dashboard.py --ingest-clr-nofib-json@: tool, target,
-- per-kernel rows, and a summary.
nofibReportJson :: [NofibResult] -> String
nofibReportJson results =
  "{"
  ++ "\"tool\":" ++ jsonStr "clr-nofib-harness"
  ++ ",\"target\":" ++ jsonStr "clr-unknown-net10"
  ++ ",\"modes\":" ++ show (sort (nub (map nrMode results)))
  ++ ",\"kernels\":["
  ++ kernelsJson
  ++ "],\"summary\":{\"total\":" ++ show (length results)
  ++ ",\"passed\":" ++ show (length (filter nrPass results)) ++ "}}"
  where
    kernelsJson = concat (intersperse "," (map rowJson results))
    rowJson :: NofibResult -> String
    rowJson r =
      "{\"name\":" ++ jsonStr (nrName r)
      ++ ",\"mode\":" ++ jsonStr (nrMode r)
      ++ ",\"expected\":" ++ oracleJson (nrExpected r)
      ++ ",\"actual\":" ++ oracleJson (nrGot r)
      ++ ",\"pass\":" ++ (if nrPass r then "true" else "false")
      ++ ",\"dllBytes\":" ++ show (nrDllBytes r) ++ "}"
    intersperse :: a -> [a] -> [a]
    intersperse _ [] = []
    intersperse _ [x] = [x]
    intersperse s (x : xs) = x : s : intersperse s xs

-- ------------------------------------------------------------ JSTG leg

-- | Minimal synthetic JSTG identity binding (@\\n -> n +# 0#@): the
-- documented variable-return-through-primop shape the lowerer accepts.
jstgIdentityDoc :: Ast.AstDoc
jstgIdentityDoc = Ast.AstDoc "2.2-draft" "clr-nofib" "Kernels" []
  [Ast.AstBindGroup False [bind]] [] [] []
  where
    bind = Ast.AstBind top bindRhs
    top = Ast.AstBinder
      (Ast.AstIdent Ast.BindingEntity (Just "clr-nofib") (Just "Kernels")
        "v" "jstgIdentity" Nothing Nothing)
      [Ast.AstRep "lifted"] (Just True)
    localN = Ast.AstIdent Ast.BindingEntity Nothing Nothing
      "v" "n" Nothing (Just 0)
    bindRhs = Ast.AstClosure "reentrant" "current" []
      [Ast.AstBinder localN [Ast.AstRep "int"] Nothing]
      (Ast.AstOp (Ast.PrimOp "+#")
        [Ast.AstVar localN, Ast.AstLitArg (Ast.NumberLiteral "int" "0")]
        [Ast.AstRep "int"] Nothing)
      (Just [Ast.AstRep "int"]) Nothing

-- | Lower the identity doc through 'JstgToCil', verify the DLL, and
-- evaluate the @jstgIdentity@-named method on @7@. The emitted method
-- name may carry the lowerer's wrapper suffix, so the entry is
-- resolved by substring match over 'listMethods'.
runJstgIdentityLeg :: Either String (String, OracleValue)
runJstgIdentityLeg = do
  asm <- lowerDocWithName "clr-nofib" jstgIdentityDoc
  bytes <- writeDll asm
  ds <- verifyDll bytes
  entry <- case filter (isInfixOf "jstgIdentity" . fst) (listMethods ds) of
    ((name, _) : _) -> Right name
    [] -> Left "ClrNofibHarness: no jstgIdentity method emitted"
  got <- evalMethod bytes entry [7]
  if got == VInt 7
    then Right (entry, got)
    else Left ("ClrNofibHarness: jstgIdentity evaluated to " ++ show got)
