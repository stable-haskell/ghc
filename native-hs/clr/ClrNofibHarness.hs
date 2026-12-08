-- SPDX-License-Identifier: Apache-2.0
-- | Pure-Haskell CLR NoFib kernel and differential conformance harness.
--
-- Thirty-two NoFib benchmark kernels across four categories
-- (@imaginary@: @rfib@, @tak@, @primes@, @queens@, @exp3_8@,
-- @wheel-sieve1@, @sieve10k@, @ackermann@, @hanoi@, @catalan@,
-- @fibSum@, @integrate@, @lifeStep@; @spectral@: @fibheaps@,
-- @integer@, @gcd@, @gcdWide@, @fib50@, @fact15@, @totient@,
-- @mandelFixed@, @collatzMax@, @sigma840@; @shootout@:
-- @binaryTrees@, @binaryTrees5@, @fannkuch@, @selsort64@, @lcgSum@,
-- @pidigits@-step; @real@: @rsaToy@, @rpnEval@, @gcdArray@) are built
-- directly as CIL assemblies, run through 'CilDllWriter.writeDll' ->
-- 'PeCliVerifier.verifyDll' -> 'CilSimOracle.evalMethod', and checked
-- byte-for-byte against native Haskell reference oracles, in BOTH
-- standard CoreCLR multi-cap mode AND 'IsFixedSingleCap' @-N1@
-- NativeAOT mode (via 'ClrAotSingleCapOpt'). The CIL uses only the
-- general oracle-covered integer\/int64\/branch\/call\/object\/array
-- subset, so every kernel genuinely computes: naive and tail
-- recursion, nested Euclid loops, trial-division and flag sieves,
-- backtracking N-queens, power and factorial loops, fixed-point
-- Mandelbrot escape counts, Collatz maxima, divisor sums, selection
-- sort and RPN evaluation over @int32@ arrays, an LCG stream, a
-- heap-allocated binary tree with checksum, swap-based 7-permutation
-- fannkuch (16 max flips), a one-step Game-of-Life glider, modular
-- exponentiation, and a BBP hex-digit-of-pi step (digit 3 = 15).
--
-- Every kernel additionally carries its NoFib category, its exact
-- expected console stdout, and a genuine standalone Haskell oracle
-- program ('nkNativeSrc'); 'ClrNofibLiveExe' wraps the same CIL into
-- runnable console assemblies so live @dotnet@ output diffs
-- byte-for-byte against both the native binary and 'nkStdout'.
--
-- A 'JstgToCil' integration leg lowers a minimal synthetic JSTG
-- identity binding through the real frontend path and checks it the
-- same way. 'nofibReportJson' emits a JSON report compatible with
-- @scripts\/perf_dashboard.py --ingest-clr-nofib-json@.
--
-- Note [Tier9 B3 NoFib Builders]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The Tier-9 slice replaces the two quadratic @sort . nub@
-- canonicalizations (kernel categories and report modes) with the
-- single-pass 'sortNubB9' (sort, then adjacent deduplication) behind
-- the exact legacy shapes (INV-QUAL-006: no benchmark-name
-- special-casing anywhere; the reference oracles such as 'rpnRef'
-- are untouched ground truth).
module ClrNofibHarness
  ( NofibMode (..)
  , NofibKernel (..)
  , NofibResult (..)
  , nofibKernels
  , nofibKernelNames
  , nofibKernelCategories
  , sortNubB9
  , nofibKernelClass
  , nofibKernelClassB10
  , findKernelB10
  , runNofibKernel
  , runNofibSuite
  , nofibReportJson
  , nofibReportJsonB10
  , reportCountsB3
  , rowJsonB10
  , queensAsmN
  , findJstgEntryB3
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
  , ElemKind (..)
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
import Data.List (isInfixOf, permutations, sort)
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

-- | One representative kernel: CIL assembly plus native reference,
-- NoFib category, exact console stdout, and standalone oracle source.
data NofibKernel = NofibKernel
  { nkName :: String
  , nkArgs :: [Integer]
  , nkRef :: OracleValue
  , nkAsm :: CilAssembly
  , nkCategory :: String
  , nkStdout :: String
  , nkNativeSrc :: String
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

i8 :: Integer -> CilInstr
i8 k = ILdcI8 (fromInteger k)

arg :: Int -> CilInstr
arg k = ILdArg (fromIntegral k :: Word32)

-- | Standalone native oracle program printing @kernelValue@: @typ@
-- is the value type, @helpers@ are top-level declarations, @expr@
-- defines the value. The printed digits are the byte-identical live
-- oracle stdout ('nkStdout').
nativeProg :: String -> [String] -> String -> String
nativeProg typ helpers expr = unlines $
  [ "module Main (main) where"
  , ""
  ]
  ++ helpers
  ++ [ ""
     , "kernelValue :: " ++ typ
     , "kernelValue = " ++ expr
     , ""
     , "main :: IO ()"
     , "main = print kernelValue"
     ]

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
queensAsm = queensAsmN "queens" queensN

-- | Backtracking N-queens counter with one static method per row.
queensAsmN :: String -> Int -> CilAssembly
queensAsmN entry n = mkKernelAsm ("nofib-" ++ entry) []
  (queensEntry : [ qMethod k | k <- [0 .. n] ])
  where
    paramsN = [("c" ++ show i, TInt32) | i <- [0 .. n - 1]]
    queensEntry = mkStatic entry TInt32 [] []
      (replicate n (i4 (-1)) ++ [ICall (kCall "q0" (map snd paramsN) TInt32), IRet])
    qMethod :: Int -> CilMethod
    qMethod k
      | k == n = mkStatic ("q" ++ show k) TInt32 paramsN [] [i4 1, IRet]
      | otherwise = mkStatic ("q" ++ show k) TInt32 paramsN [TInt32] (body k)
    body :: Int -> [CilInstr]
    body k = bodyB3 k []
    -- | Difference-list row body: right-nested composition replaces
    -- the @concat@-over-comprehension plus @(++)@-chain assembly
    -- with a single linear materialization
    -- (see Note [B3 CLR Runner Perf] in 'ClrLiveRunner').
    bodyB3 :: Int -> [CilInstr] -> [CilInstr]
    bodyB3 k = ([i4 0, IStLoc 0] ++) . candsB3 . ([ILdLoc 0, IRet] ++)
      where
        failL c = Label ("q" ++ show k ++ "_c" ++ show c ++ "_fail")
        candsB3 :: [CilInstr] -> [CilInstr]
        candsB3 = foldr (.) id [candB3 c | c <- [0 .. queensN - 1]]
        candB3 :: Int -> [CilInstr] -> [CilInstr]
        candB3 c =
          checksB3 c
            . ([arg j | j <- [0 .. k - 1]] ++)
            . ([i4 c] ++)
            . (replicate (n - 1 - k) (i4 (-1)) ++)
            . ([ ICall (kCall ("q" ++ show (k + 1)) (map snd paramsN) TInt32)
               , ILdLoc 0, IAdd, IStLoc 0
               , ILabel (failL c)
               ] ++)
        checksB3 :: Int -> [CilInstr] -> [CilInstr]
        checksB3 c = foldr (.) id [checkD j | j <- [0 .. k - 1]]
          where
            checkD j = ([ arg j, i4 c, ICeq, IBrTrue (failL c)
                        , arg j, i4 c, ISub, i4 (k - j), ICeq, IBrTrue (failL c)
                        , arg j, i4 c, ISub, i4 (j - k), ICeq, IBrTrue (failL c)
                        ] ++)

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

gcdAsm :: CilAssembly
gcdAsm = gcdAsmFor "gcd"

-- | @gcd a b@: Euclid remainder loop over two arguments.
gcdAsmFor :: String -> CilAssembly
gcdAsmFor name = mkKernelAsm ("nofib-" ++ name) []
  [ mkStatic name TInt32 [("a", TInt32), ("b", TInt32)]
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

binaryTreesAsm :: CilAssembly
binaryTreesAsm = binaryTreesAsmND "binaryTrees" 4

-- | Perfect tree of the given depth with value checksum.
binaryTreesAsmND :: String -> Int -> CilAssembly
binaryTreesAsmND name depth = CilAssembly ("nofib-" ++ name) version0000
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
      , mkStatic name TInt32 [] []
          [ i4 depth, ICall buildSite, ICall csumSite, IRet ]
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

-- ------------------------------------------------------------ broad corpus refs

ackRef :: Integer -> Integer -> Integer
ackRef 0 n = n + 1
ackRef m 0 = ackRef (m - 1) 1
ackRef m n = ackRef (m - 1) (ackRef m (n - 1))

hanoiRef :: Integer -> Integer
hanoiRef 0 = 0
hanoiRef n = 2 * hanoiRef (n - 1) + 1

catalanRef :: Integer
catalanRef = go 0 1
  where
    go :: Integer -> Integer -> Integer
    go 10 c = c
    go n c = go (n + 1) (c * 2 * (2 * n + 1) `div` (n + 2))

fibSumRef :: Integer
fibSumRef = sum [fibIterRef k | k <- [0 .. 20]]

integrateRef :: Integer
integrateRef = sum [k * k | k <- [0 .. 999]]

lifeRef :: Integer
lifeRef = sum [r * 8 + c + 1 | r <- [0 .. 7], c <- [0 .. 7], alive r c]
  where
    live = [(0, 1), (1, 2), (2, 0), (2, 1), (2, 2)] :: [(Integer, Integer)]
    ncount r c = length
      [(dr, dc) | dr <- [-1 .. 1], dc <- [-1 .. 1]
                , (dr, dc) /= (0, 0), (r + dr, c + dc) `elem` live]
    alive r c =
      ((r, c) `elem` live && ncount r c `elem` [2, 3])
        || ((r, c) `notElem` live && ncount r c == 3)

totientRef :: Integer
totientRef =
  sum [fromIntegral (length [j | j <- [1 .. k], gcd j k == 1]) | k <- [1 .. 100] :: [Integer]]

-- | Fixed-point Mandelbrot escape count: scale 1024, @c = (cx, cy)@,
-- at most @limit@ iterations. Divisions truncate toward zero, exactly
-- matching CIL @div@.
mandelRef :: Integer -> Integer -> Integer -> Integer
mandelRef cx cy limit = go 0 0 0
  where
    go zx zy i
      | i >= limit = i
      | zx * zx + zy * zy > 4 * 1024 * 1024 = i
      | otherwise =
          go ((zx * zx - zy * zy) `quot` 1024 + cx)
            ((2 * zx * zy) `quot` 1024 + cy) (i + 1)

collatzRef :: Integer -> Integer
collatzRef 1 = 0
collatzRef n = 1 + collatzRef (if even n then n `div` 2 else 3 * n + 1)

sigmaRef :: Integer
sigmaRef = sum [i | i <- [1 .. 840], 840 `rem` i == 0]

selSortRef :: Integer
selSortRef = sum (zipWith (*) (sort fill) [1 ..])
  where
    fill = [(63663 * i + 12345) `rem` 1000 | i <- [0 .. 63]]

lcgRef :: Integer
lcgRef = go 42 0 0
  where
    go :: Integer -> Integer -> Integer -> Integer
    go _ acc 1000 = acc
    go s acc k =
      let s2 = (1103515245 * s + 12345) `rem` 2147483648
      in go s2 (acc + (s2 `div` 65536) `rem` 32768) (k + 1)

modexpRef :: Integer -> Integer -> Integer -> Integer
modexpRef b e m = go e 1 b
  where
    go 0 r _ = r `rem` m
    go k r x
      | odd k = go (k - 1) ((r * x) `rem` m) x
      | otherwise = go (k `div` 2) r ((x * x) `rem` m)

rpnRef :: Integer
rpnRef = case runStack step [] [3, 4, -1, 5, -3, 2, -2] of
  [v] -> v
  _ -> 0
  where
    step (b : a : rest) (-1) = (a + b) : rest
    step (b : a : rest) (-2) = (a - b) : rest
    step (b : a : rest) _ = (a * b) : rest
    step st t = t : st
    -- Total: strict left fold over stack tokens (no lazy 'foldl').
    runStack :: ([Integer] -> Integer -> [Integer])
      -> [Integer] -> [Integer] -> [Integer]
    runStack _ acc [] = acc
    runStack f acc (t : ts) =
      let acc' = f acc t
      in acc' `seq` runStack f acc' ts

-- | Total strict gcd census over array elements (no lazy 'foldl').
gcdAll :: Integer -> [Integer] -> Integer
gcdAll acc [] = acc
gcdAll acc (x : xs) =
  let acc' = gcd acc x
  in acc' `seq` gcdAll acc' xs

-- ------------------------------------------------------------ broad corpus asms

-- | @ack 3 3 = 61@: doubly-nested recursion over two arguments.
ackermannAsm :: CilAssembly
ackermannAsm = mkKernelAsm "nofib-ackermann" []
  [ mkStatic "ackermann" TInt32 [("m", TInt32), ("n", TInt32)] []
      [ arg 0, i4 0, ICeq, IBrTrue (Label "ack_m0")
      , arg 1, i4 0, ICeq, IBrTrue (Label "ack_n0")
      , arg 0, i4 1, ISub
      , arg 0, arg 1, i4 1, ISub, ICall ackSite
      , ICall ackSite, IRet
      , ILabel (Label "ack_n0")
      , arg 0, i4 1, ISub, i4 1, ICall ackSite, IRet
      , ILabel (Label "ack_m0")
      , arg 1, i4 1, IAdd, IRet
      ]
  ]
  where
    ackSite = kCall "ackermann" [TInt32, TInt32] TInt32

-- | @hanoi 10 = 1023@: move count @h(n) = 2*h(n-1)+1@.
hanoiAsm :: CilAssembly
hanoiAsm = mkKernelAsm "nofib-hanoi" []
  [ mkStatic "hanoi" TInt32 [("n", TInt32)] []
      [ arg 0, IBrFalse (Label "hanoi_base")
      , arg 0, i4 1, ISub, ICall hanoiSite
      , i4 2, IMul, i4 1, IAdd, IRet
      , ILabel (Label "hanoi_base")
      , i4 0, IRet
      ]
  ]
  where
    hanoiSite = kCall "hanoi" [TInt32] TInt32

-- | Catalan @C10 = 16796@ via the exact recurrence
-- @C(n+1) = C(n)*2*(2n+1)/(n+2)@.
catalanAsm :: CilAssembly
catalanAsm = mkKernelAsm "nofib-catalan" []
  [ mkStatic "catalan" TInt32 [] [TInt32, TInt32]
      [ i4 1, IStLoc 0, i4 0, IStLoc 1
      , ILabel (Label "cat_loop")
      , ILdLoc 1, i4 10, ICeq, IBrTrue (Label "cat_done")
      , ILdLoc 0, i4 2, IMul
      , ILdLoc 1, i4 2, IMul, i4 1, IAdd, IMul
      , ILdLoc 1, i4 2, IAdd, IDiv, IStLoc 0
      , ILdLoc 1, i4 1, IAdd, IStLoc 1
      , IBr (Label "cat_loop")
      , ILabel (Label "cat_done")
      , ILdLoc 0, IRet
      ]
  ]

-- | Primes @<= 10000@ (1229): odd-only trial division, wider instance
-- of the @wheel-sieve1@ shape.
sieve10kAsm :: CilAssembly
sieve10kAsm = mkKernelAsm "nofib-sieve10k" []
  [ mkStatic "sieve10k" TInt32 [] [TInt32, TInt32, TInt32]
      [ i4 1, IStLoc 0, i4 3, IStLoc 1
      , ILabel (Label "sk_loop_i")
      , ILdLoc 1, i4 10000, ICgt, IBrTrue (Label "sk_done")
      , i4 3, IStLoc 2
      , ILabel (Label "sk_loop_d")
      , ILdLoc 2, ILdLoc 2, IMul, ILdLoc 1, ICgt, IBrTrue (Label "sk_prime")
      , ILdLoc 1, ILdLoc 2, IRem, IBrFalse (Label "sk_next")
      , ILdLoc 2, i4 2, IAdd, IStLoc 2
      , IBr (Label "sk_loop_d")
      , ILabel (Label "sk_prime")
      , ILdLoc 0, i4 1, IAdd, IStLoc 0
      , ILabel (Label "sk_next")
      , ILdLoc 1, i4 2, IAdd, IStLoc 1
      , IBr (Label "sk_loop_i")
      , ILabel (Label "sk_done")
      , ILdLoc 0, IRet
      ]
  ]

-- | @sum fib(0..20) = 17710@: iterative Fibonacci spine plus a
-- running total.
fibSumAsm :: CilAssembly
fibSumAsm = mkKernelAsm "nofib-fibSum" []
  [ mkStatic "fibSum" TInt32 [] [TInt32, TInt32, TInt32, TInt32, TInt32]
      [ i4 0, IStLoc 0, i4 1, IStLoc 1, i4 0, IStLoc 2, i4 0, IStLoc 3
      , ILabel (Label "fs_loop")
      , ILdLoc 2, i4 20, ICgt, IBrTrue (Label "fs_done")
      , ILdLoc 3, ILdLoc 0, IAdd, IStLoc 3
      , ILdLoc 0, ILdLoc 1, IAdd, IStLoc 4
      , ILdLoc 1, IStLoc 0
      , ILdLoc 4, IStLoc 1
      , ILdLoc 2, i4 1, IAdd, IStLoc 2
      , IBr (Label "fs_loop")
      , ILabel (Label "fs_done")
      , ILdLoc 3, IRet
      ]
  ]

-- | @sum i^2 (0..999) = 332833500@: scaled Riemann sum of @x^2@.
integrateAsm :: CilAssembly
integrateAsm = mkKernelAsm "nofib-integrate" []
  [ mkStatic "integrate" TInt32 [] [TInt32, TInt32]
      [ i4 0, IStLoc 0, i4 0, IStLoc 1
      , ILabel (Label "ig_loop")
      , ILdLoc 1, i4 1000, ICeq, IBrTrue (Label "ig_done")
      , ILdLoc 0, ILdLoc 1, ILdLoc 1, IMul, IAdd, IStLoc 0
      , ILdLoc 1, i4 1, IAdd, IStLoc 1
      , IBr (Label "ig_loop")
      , ILabel (Label "ig_done")
      , ILdLoc 0, IRet
      ]
  ]

-- | One Game-of-Life step over an 8x8 glider (83 weighted
-- checksum): two @int32[64]@ arrays, nested neighbour loops with
-- bounds checks, and a checksum accumulation.
lifeStepAsm :: CilAssembly
lifeStepAsm = mkKernelAsm "nofib-lifeStep" []
  [ mkStatic "lifeStep" TInt32 []
      [TSzArray TInt32, TSzArray TInt32
      , TInt32, TInt32, TInt32, TInt32, TInt32, TInt32, TInt32, TInt32
      , TInt32, TInt32]
      ( [ i4 64, INewArr TInt32, IStLoc 0
        , i4 64, INewArr TInt32, IStLoc 1
        , i4 0, IStLoc 2
        , ILabel (Label "lf_zero")
        , ILdLoc 2, i4 64, ICeq, IBrTrue (Label "lf_zeroDone")
        , ILdLoc 0, ILdLoc 2, i4 0, IStElem ElemI4
        , ILdLoc 1, ILdLoc 2, i4 0, IStElem ElemI4
        , ILdLoc 2, i4 1, IAdd, IStLoc 2
        , IBr (Label "lf_zero")
        , ILabel (Label "lf_zeroDone")
        , ILdLoc 0, i4 1, i4 1, IStElem ElemI4
        , ILdLoc 0, i4 10, i4 1, IStElem ElemI4
        , ILdLoc 0, i4 16, i4 1, IStElem ElemI4
        , ILdLoc 0, i4 17, i4 1, IStElem ElemI4
        , ILdLoc 0, i4 18, i4 1, IStElem ElemI4
        , i4 0, IStLoc 9
        , i4 0, IStLoc 2
        , ILabel (Label "lf_r")
        , ILdLoc 2, i4 8, ICeq, IBrTrue (Label "lf_done")
        , i4 0, IStLoc 3
        , ILabel (Label "lf_c")
        , ILdLoc 3, i4 8, ICeq, IBrTrue (Label "lf_cDone")
        , i4 0, IStLoc 8
        , i4 (-1), IStLoc 4
        , ILabel (Label "lf_dr")
        , ILdLoc 4, i4 1, ICgt, IBrTrue (Label "lf_drDone")
        , i4 (-1), IStLoc 5
        , ILabel (Label "lf_dc")
        , ILdLoc 5, i4 1, ICgt, IBrTrue (Label "lf_dcDone")
        , ILdLoc 4, IBrFalse (Label "lf_chkDc")
        , IBr (Label "lf_use")
        , ILabel (Label "lf_chkDc")
        , ILdLoc 5, IBrFalse (Label "lf_skip")
        , ILabel (Label "lf_use")
        , ILdLoc 2, ILdLoc 4, IAdd, IStLoc 6
        , ILdLoc 3, ILdLoc 5, IAdd, IStLoc 7
        , ILdLoc 6, i4 0, IClt, IBrTrue (Label "lf_skip")
        , ILdLoc 6, i4 7, ICgt, IBrTrue (Label "lf_skip")
        , ILdLoc 7, i4 0, IClt, IBrTrue (Label "lf_skip")
        , ILdLoc 7, i4 7, ICgt, IBrTrue (Label "lf_skip")
        , ILdLoc 8
        , ILdLoc 0, ILdLoc 6, i4 8, IMul, ILdLoc 7, IAdd
        , ILdElem ElemI4, IAdd, IStLoc 8
        , ILabel (Label "lf_skip")
        , ILdLoc 5, i4 1, IAdd, IStLoc 5
        , IBr (Label "lf_dc")
        , ILabel (Label "lf_dcDone")
        , ILdLoc 4, i4 1, IAdd, IStLoc 4
        , IBr (Label "lf_dr")
        , ILabel (Label "lf_drDone")
        , ILdLoc 0, ILdLoc 2, i4 8, IMul, ILdLoc 3, IAdd
        , ILdElem ElemI4, IStLoc 10
        , ILdLoc 10, IBrFalse (Label "lf_dead")
        , ILdLoc 8, i4 2, ICeq, IBrTrue (Label "lf_live")
        , ILdLoc 8, i4 3, ICeq, IBrTrue (Label "lf_live")
        , IBr (Label "lf_store0")
        , ILabel (Label "lf_dead")
        , ILdLoc 8, i4 3, ICeq, IBrTrue (Label "lf_live")
        , IBr (Label "lf_store0")
        , ILabel (Label "lf_live")
        , i4 1, IStLoc 11
        , IBr (Label "lf_store")
        , ILabel (Label "lf_store0")
        , i4 0, IStLoc 11
        , ILabel (Label "lf_store")
        , ILdLoc 1, ILdLoc 2, i4 8, IMul, ILdLoc 3, IAdd
        , ILdLoc 11, IStElem ElemI4
        , ILdLoc 9, ILdLoc 11
        , ILdLoc 2, i4 8, IMul, ILdLoc 3, IAdd, i4 1, IAdd
        , IMul, IAdd, IStLoc 9
        , ILdLoc 3, i4 1, IAdd, IStLoc 3
        , IBr (Label "lf_c")
        , ILabel (Label "lf_cDone")
        , ILdLoc 2, i4 1, IAdd, IStLoc 2
        , IBr (Label "lf_r")
        , ILabel (Label "lf_done")
        , ILdLoc 9, IRet
        ]
      )
  ]

-- | @sum phi(1..100) = 3044@: nested loops with an inline Euclid
-- test for coprimality.
totientAsm :: CilAssembly
totientAsm = mkKernelAsm "nofib-totient" []
  [ mkStatic "totient" TInt32 []
      [TInt32, TInt32, TInt32, TInt32, TInt32, TInt32, TInt32]
      [ i4 0, IStLoc 0, i4 1, IStLoc 1
      , ILabel (Label "to_k")
      , ILdLoc 1, i4 100, ICgt, IBrTrue (Label "to_done")
      , i4 0, IStLoc 6, i4 1, IStLoc 2
      , ILabel (Label "to_j")
      , ILdLoc 2, ILdLoc 1, ICgt, IBrTrue (Label "to_jDone")
      , ILdLoc 2, IStLoc 3, ILdLoc 1, IStLoc 4
      , ILabel (Label "to_e")
      , ILdLoc 4, IBrFalse (Label "to_eDone")
      , ILdLoc 3, ILdLoc 4, IRem, IStLoc 5
      , ILdLoc 4, IStLoc 3
      , ILdLoc 5, IStLoc 4
      , IBr (Label "to_e")
      , ILabel (Label "to_eDone")
      , ILdLoc 3, i4 1, ICeq, IBrFalse (Label "to_noInc")
      , ILdLoc 6, i4 1, IAdd, IStLoc 6
      , ILabel (Label "to_noInc")
      , ILdLoc 2, i4 1, IAdd, IStLoc 2
      , IBr (Label "to_j")
      , ILabel (Label "to_jDone")
      , ILdLoc 0, ILdLoc 6, IAdd, IStLoc 0
      , ILdLoc 1, i4 1, IAdd, IStLoc 1
      , IBr (Label "to_k")
      , ILabel (Label "to_done")
      , ILdLoc 0, IRet
      ]
  ]

-- | Fixed-point Mandelbrot escape count (scale 1024,
-- @c = (292, 10)@, 18 iterations): @int32@ arithmetic with
-- truncating division, exactly matching 'mandelRef'.
mandelFixedAsm :: CilAssembly
mandelFixedAsm = mkKernelAsm "nofib-mandelFixed" []
  [ mkStatic "mandelFixed" TInt32 []
      [TInt32, TInt32, TInt32, TInt32, TInt32]
      [ i4 0, IStLoc 0, i4 0, IStLoc 1, i4 0, IStLoc 2
      , ILabel (Label "md_loop")
      , ILdLoc 2, i4 100, ICeq, IBrTrue (Label "md_done")
      , ILdLoc 0, ILdLoc 0, IMul
      , ILdLoc 1, ILdLoc 1, IMul, IAdd
      , i4 4194304, ICgt, IBrTrue (Label "md_done")
      , ILdLoc 0, ILdLoc 0, IMul
      , ILdLoc 1, ILdLoc 1, IMul, ISub
      , i4 1024, IDiv, IStLoc 3
      , i4 2, ILdLoc 0, IMul, ILdLoc 1, IMul
      , i4 1024, IDiv, IStLoc 4
      , ILdLoc 3, i4 292, IAdd, IStLoc 0
      , ILdLoc 4, i4 10, IAdd, IStLoc 1
      , ILdLoc 2, i4 1, IAdd, IStLoc 2
      , IBr (Label "md_loop")
      , ILabel (Label "md_done")
      , ILdLoc 2, IRet
      ]
  ]

-- | Iterative @fib 50 = 12586269025@ in @int64@: the wide-arithmetic
-- analogue of the @fibheaps@ spine.
fib50Asm :: CilAssembly
fib50Asm = mkKernelAsm "nofib-fib50" []
  [ mkStatic "fib50" TInt64 [] [TInt64, TInt64, TInt64, TInt64]
      [ i8 0, IStLoc 0, i8 1, IStLoc 1, i8 0, IStLoc 2
      , ILabel (Label "f5_loop")
      , ILdLoc 2, i8 50, ICeq, IBrTrue (Label "f5_done")
      , ILdLoc 0, ILdLoc 1, IAdd, IStLoc 3
      , ILdLoc 1, IStLoc 0
      , ILdLoc 3, IStLoc 1
      , ILdLoc 2, i8 1, IAdd, IStLoc 2
      , IBr (Label "f5_loop")
      , ILabel (Label "f5_done")
      , ILdLoc 0, IRet
      ]
  ]

-- | @15! = 1307674368000@ in @int64@: the wide-arithmetic analogue
-- of the @integer@ loop.
fact15Asm :: CilAssembly
fact15Asm = mkKernelAsm "nofib-fact15" []
  [ mkStatic "fact15" TInt64 [] [TInt64, TInt64]
      [ i8 1, IStLoc 0, i8 2, IStLoc 1
      , ILabel (Label "f1_loop")
      , ILdLoc 1, i8 15, ICgt, IBrTrue (Label "f1_done")
      , ILdLoc 0, ILdLoc 1, IMul, IStLoc 0
      , ILdLoc 1, i8 1, IAdd, IStLoc 1
      , IBr (Label "f1_loop")
      , ILabel (Label "f1_done")
      , ILdLoc 0, IRet
      ]
  ]

gcdWideAsm :: CilAssembly
gcdWideAsm = gcdAsmFor "gcdWide"

-- | @collatz 27 = 111@: step count to 1 over one trajectory.
collatzAsm :: CilAssembly
collatzAsm = mkKernelAsm "nofib-collatz27" []
  [ mkStatic "collatz27" TInt32 [("n", TInt32)] [TInt32, TInt32]
      [ arg 0, IStLoc 0, i4 0, IStLoc 1
      , ILabel (Label "co_loop")
      , ILdLoc 0, i4 1, ICeq, IBrTrue (Label "co_done")
      , ILdLoc 0, i4 2, IRem, IBrFalse (Label "co_even")
      , ILdLoc 0, i4 3, IMul, i4 1, IAdd, IStLoc 0
      , IBr (Label "co_inc")
      , ILabel (Label "co_even")
      , ILdLoc 0, i4 2, IDiv, IStLoc 0
      , ILabel (Label "co_inc")
      , ILdLoc 1, i4 1, IAdd, IStLoc 1
      , IBr (Label "co_loop")
      , ILabel (Label "co_done")
      , ILdLoc 1, IRet
      ]
  ]

-- | @sigma(840) = 2880@: divisor-sum loop.
sigmaAsm :: CilAssembly
sigmaAsm = mkKernelAsm "nofib-sigma840" []
  [ mkStatic "sigma840" TInt32 [] [TInt32, TInt32]
      [ i4 0, IStLoc 0, i4 1, IStLoc 1
      , ILabel (Label "sg_loop")
      , ILdLoc 1, i4 840, ICgt, IBrTrue (Label "sg_done")
      , i4 840, ILdLoc 1, IRem, IBrFalse (Label "sg_add")
      , IBr (Label "sg_next")
      , ILabel (Label "sg_add")
      , ILdLoc 0, ILdLoc 1, IAdd, IStLoc 0
      , ILabel (Label "sg_next")
      , ILdLoc 1, i4 1, IAdd, IStLoc 1
      , IBr (Label "sg_loop")
      , ILabel (Label "sg_done")
      , ILdLoc 0, IRet
      ]
  ]

binaryTrees5Asm :: CilAssembly
binaryTrees5Asm = binaryTreesAsmND "binaryTrees5" 5

-- | Selection sort over @int32[64]@ (1462025 weighted checksum):
-- fill, quadratic sort with index minimum tracking, and a weighted
-- accumulation.
selsortAsm :: CilAssembly
selsortAsm = mkKernelAsm "nofib-selsort64" []
  [ mkStatic "selsort64" TInt32 []
      [TSzArray TInt32, TInt32, TInt32, TInt32, TInt32, TInt32]
      [ i4 64, INewArr TInt32, IStLoc 0
      , i4 0, IStLoc 1
      , ILabel (Label "ss_fill")
      , ILdLoc 1, i4 64, ICeq, IBrTrue (Label "ss_fillDone")
      , ILdLoc 0, ILdLoc 1
      , i4 63663, ILdLoc 1, IMul, i4 12345, IAdd, i4 1000, IRem
      , IStElem ElemI4
      , ILdLoc 1, i4 1, IAdd, IStLoc 1
      , IBr (Label "ss_fill")
      , ILabel (Label "ss_fillDone")
      , i4 0, IStLoc 1
      , ILabel (Label "ss_i")
      , ILdLoc 1, i4 63, ICeq, IBrTrue (Label "ss_iDone")
      , ILdLoc 1, IStLoc 3
      , ILdLoc 1, i4 1, IAdd, IStLoc 2
      , ILabel (Label "ss_j")
      , ILdLoc 2, i4 64, ICeq, IBrTrue (Label "ss_jDone")
      , ILdLoc 0, ILdLoc 2, ILdElem ElemI4
      , ILdLoc 0, ILdLoc 3, ILdElem ElemI4
      , IClt, IBrFalse (Label "ss_noMin")
      , ILdLoc 2, IStLoc 3
      , ILabel (Label "ss_noMin")
      , ILdLoc 2, i4 1, IAdd, IStLoc 2
      , IBr (Label "ss_j")
      , ILabel (Label "ss_jDone")
      , ILdLoc 0, ILdLoc 1, ILdElem ElemI4, IStLoc 4
      , ILdLoc 0, ILdLoc 1
      , ILdLoc 0, ILdLoc 3, ILdElem ElemI4
      , IStElem ElemI4
      , ILdLoc 0, ILdLoc 3, ILdLoc 4, IStElem ElemI4
      , ILdLoc 1, i4 1, IAdd, IStLoc 1
      , IBr (Label "ss_i")
      , ILabel (Label "ss_iDone")
      , i4 0, IStLoc 5
      , i4 0, IStLoc 1
      , ILabel (Label "ss_chk")
      , ILdLoc 1, i4 64, ICeq, IBrTrue (Label "ss_chkDone")
      , ILdLoc 5
      , ILdLoc 0, ILdLoc 1, ILdElem ElemI4
      , ILdLoc 1, i4 1, IAdd, IMul, IAdd, IStLoc 5
      , ILdLoc 1, i4 1, IAdd, IStLoc 1
      , IBr (Label "ss_chk")
      , ILabel (Label "ss_chkDone")
      , ILdLoc 5, IRet
      ]
  ]

-- | @glibc@-LCG stream sum (16653487) in @int64@: 1000 outputs of
-- @(1103515245*s+12345) mod 2^31@ folded through the @rand()@
-- output projection.
lcgSumAsm :: CilAssembly
lcgSumAsm = mkKernelAsm "nofib-lcgSum" []
  [ mkStatic "lcgSum" TInt64 [] [TInt64, TInt64, TInt64]
      [ i8 42, IStLoc 0, i8 0, IStLoc 1, i8 0, IStLoc 2
      , ILabel (Label "lc_loop")
      , ILdLoc 2, i8 1000, ICeq, IBrTrue (Label "lc_done")
      , ILdLoc 0, i8 1103515245, IMul, i8 12345, IAdd
      , i8 2147483648, IRem, IStLoc 0
      , ILdLoc 1, ILdLoc 0, i8 65536, IDiv, i8 32768, IRem
      , IAdd, IStLoc 1
      , ILdLoc 2, i8 1, IAdd, IStLoc 2
      , IBr (Label "lc_loop")
      , ILabel (Label "lc_done")
      , ILdLoc 1, IRet
      ]
  ]

-- | @987^1234 mod 10007 = 4308@: square-and-multiply modular
-- exponentiation (real-@rsa@ shape).
rsaToyAsm :: CilAssembly
rsaToyAsm = mkKernelAsm "nofib-rsaToy" []
  [ mkStatic "rsaToy" TInt32 [] [TInt32, TInt32, TInt32]
      [ i4 1, IStLoc 0, i4 987, IStLoc 1, i4 1234, IStLoc 2
      , ILabel (Label "rsa_loop")
      , ILdLoc 2, IBrFalse (Label "rsa_done")
      , ILdLoc 2, i4 2, IRem, IBrFalse (Label "rsa_sq")
      , ILdLoc 0, ILdLoc 1, IMul, i4 10007, IRem, IStLoc 0
      , ILabel (Label "rsa_sq")
      , ILdLoc 1, ILdLoc 1, IMul, i4 10007, IRem, IStLoc 1
      , ILdLoc 2, i4 2, IDiv, IStLoc 2
      , IBr (Label "rsa_loop")
      , ILabel (Label "rsa_done")
      , ILdLoc 0, IRet
      ]
  ]

-- | RPN @[3,4,+,5,*,2,-] = 33@ over an @int32@ token array with an
-- explicit value stack (real-parser shape; @-1@\/@-2@\/@-3@ encode
-- @+@\/@-@\/@*@).
rpnEvalAsm :: CilAssembly
rpnEvalAsm = mkKernelAsm "nofib-rpnEval" []
  [ mkStatic "rpnEval" TInt32 []
      [TSzArray TInt32, TSzArray TInt32
      , TInt32, TInt32, TInt32, TInt32, TInt32]
      [ i4 7, INewArr TInt32, IStLoc 0
      , i4 8, INewArr TInt32, IStLoc 1
      , ILdLoc 0, i4 0, i4 3, IStElem ElemI4
      , ILdLoc 0, i4 1, i4 4, IStElem ElemI4
      , ILdLoc 0, i4 2, i4 (-1), IStElem ElemI4
      , ILdLoc 0, i4 3, i4 5, IStElem ElemI4
      , ILdLoc 0, i4 4, i4 (-3), IStElem ElemI4
      , ILdLoc 0, i4 5, i4 2, IStElem ElemI4
      , ILdLoc 0, i4 6, i4 (-2), IStElem ElemI4
      , i4 0, IStLoc 2
      , i4 0, IStLoc 3
      , ILabel (Label "rpn_loop")
      , ILdLoc 3, i4 7, ICeq, IBrTrue (Label "rpn_done")
      , ILdLoc 0, ILdLoc 3, ILdElem ElemI4, IStLoc 4
      , ILdLoc 4, i4 0, IClt, IBrTrue (Label "rpn_op")
      , ILdLoc 1, ILdLoc 2, ILdLoc 4, IStElem ElemI4
      , ILdLoc 2, i4 1, IAdd, IStLoc 2
      , IBr (Label "rpn_next")
      , ILabel (Label "rpn_op")
      , ILdLoc 2, i4 1, ISub, IStLoc 2
      , ILdLoc 1, ILdLoc 2, ILdElem ElemI4, IStLoc 6
      , ILdLoc 2, i4 1, ISub, IStLoc 2
      , ILdLoc 1, ILdLoc 2, ILdElem ElemI4, IStLoc 5
      , ILdLoc 4, i4 (-1), ICeq, IBrTrue (Label "rpn_add")
      , ILdLoc 4, i4 (-2), ICeq, IBrTrue (Label "rpn_sub")
      , ILdLoc 5, ILdLoc 6, IMul, IStLoc 4
      , IBr (Label "rpn_push")
      , ILabel (Label "rpn_add")
      , ILdLoc 5, ILdLoc 6, IAdd, IStLoc 4
      , IBr (Label "rpn_push")
      , ILabel (Label "rpn_sub")
      , ILdLoc 5, ILdLoc 6, ISub, IStLoc 4
      , ILabel (Label "rpn_push")
      , ILdLoc 1, ILdLoc 2, ILdLoc 4, IStElem ElemI4
      , ILdLoc 2, i4 1, IAdd, IStLoc 2
      , ILabel (Label "rpn_next")
      , ILdLoc 3, i4 1, IAdd, IStLoc 3
      , IBr (Label "rpn_loop")
      , ILabel (Label "rpn_done")
      , ILdLoc 1, i4 0, ILdElem ElemI4, IRet
      ]
  ]

-- | @gcd(48,180,252,300) = 12@: Euclid fold over an @int32@ list.
gcdArrayAsm :: CilAssembly
gcdArrayAsm = mkKernelAsm "nofib-gcdArray" []
  [ mkStatic "gcdArray" TInt32 []
      [TSzArray TInt32, TInt32, TInt32, TInt32, TInt32, TInt32]
      [ i4 4, INewArr TInt32, IStLoc 0
      , ILdLoc 0, i4 0, i4 48, IStElem ElemI4
      , ILdLoc 0, i4 1, i4 180, IStElem ElemI4
      , ILdLoc 0, i4 2, i4 252, IStElem ElemI4
      , ILdLoc 0, i4 3, i4 300, IStElem ElemI4
      , ILdLoc 0, i4 0, ILdElem ElemI4, IStLoc 1
      , i4 1, IStLoc 2
      , ILabel (Label "ga_loop")
      , ILdLoc 2, i4 4, ICeq, IBrTrue (Label "ga_done")
      , ILdLoc 0, ILdLoc 2, ILdElem ElemI4, IStLoc 4
      , ILdLoc 1, IStLoc 3
      , ILabel (Label "ga_e")
      , ILdLoc 4, IBrFalse (Label "ga_eDone")
      , ILdLoc 3, ILdLoc 4, IRem, IStLoc 5
      , ILdLoc 4, IStLoc 3
      , ILdLoc 5, IStLoc 4
      , IBr (Label "ga_e")
      , ILabel (Label "ga_eDone")
      , ILdLoc 3, IStLoc 1
      , ILdLoc 2, i4 1, IAdd, IStLoc 2
      , IBr (Label "ga_loop")
      , ILabel (Label "ga_done")
      , ILdLoc 1, IRet
      ]
  ]

-- ------------------------------------------------------------ suite table

-- | All thirty-two kernels with native references, categories,
-- exact console stdout, and standalone oracle programs.
nofibKernels :: [NofibKernel]
nofibKernels =
  [ NofibKernel "rfib" [11] (VInt (rfibRef 11)) rfibAsm
      "imaginary" "89\n"
      (nativeProg "Int"
        ["rfib n | n < 2 = n", "rfib n = rfib (n - 1) + rfib (n - 2)"]
        "rfib 11")
  , NofibKernel "tak" [18, 12, 6] (VInt (takRef 18 12 6)) takAsm
      "imaginary" "7\n"
      (nativeProg "Int"
        ["tak x y z | x <= y = z"
        , "tak x y z = tak (tak (x - 1) y z) (tak (y - 1) z x) (tak (z - 1) x y)"]
        "tak 18 12 6")
  , NofibKernel "primes" [] (VInt (primesLeRef 100)) primesAsm
      "imaginary" "25\n"
      (nativeProg "Int"
        ["isPrime n | n < 2 = False"
        , "isPrime 2 = True"
        , "isPrime n | even n = False"
        , "isPrime n = all (\\d -> n `rem` d /= 0) [3, 5 .. isqrt n]"
        , "  where isqrt = floor . sqrt . (fromIntegral :: Int -> Double)"]
        "length (filter isPrime [2 .. 100])")
  , NofibKernel "queens" [] (VInt (queensRef (fromIntegral queensN))) queensAsm
      "imaginary" "40\n"
      (nativeProg "Int"
        ["queens n = count 0 []"
        , "  where count row placed | row == n = 1"
        , "        count row placed = sum [ if safe c 0 placed then count (row + 1) (c : placed) else 0 | c <- [0 .. n - 1] ]"
        , "        safe _ _ [] = True"
        , "        safe c d (col : rest) = c /= col && abs (c - col) /= d + 1 && safe c (d + 1) rest"]
        "queens 7")
  , NofibKernel "exp3_8" [] (VInt (powRef 3 8)) expAsm
      "imaginary" "6561\n"
      (nativeProg "Int"
        ["power _ 0 = 1", "power b e = b * power b (e - 1)"]
        "power 3 8")
  , NofibKernel "wheelSieve" [] (VInt (primesLeRef 1000)) sieveAsm
      "imaginary" "168\n"
      (nativeProg "Int"
        ["isPrime n | n == 2 = True"
        , "isPrime n | even n = False"
        , "isPrime n = go 3"
        , "  where go d | d * d > n = True"
        , "        go d | n `rem` d == 0 = False"
        , "        go d = go (d + 2)"]
        "length (filter isPrime [2 .. 1000])")
  , NofibKernel "fibheaps" [] (VInt (fibIterRef 20)) fibheapsAsm
      "imaginary" "6765\n"
      (nativeProg "Int"
        ["fib 0 a _ = a", "fib k a b = fib (k - 1) b (a + b)"]
        "fib 20 0 1")
  , NofibKernel "integer" [] (VInt (factRef 12)) integerAsm
      "spectral" "479001600\n"
      (nativeProg "Int" [] "product [1 .. 12]")
  , NofibKernel "gcd" [1071, 462] (VInt 21) gcdAsm
      "spectral" "21\n"
      (nativeProg "Int" [] "gcd 1071 462")
  , NofibKernel "binaryTrees" [] (VInt (treeNodesRef 4)) binaryTreesAsm
      "shootout" "15\n"
      (nativeProg "Int"
        ["data Tree = Leaf | Node Tree Tree"
        , "build 0 = Leaf"
        , "build d = Node (build (d - 1)) (build (d - 1))"
        , "count Leaf = 0"
        , "count (Node l r) = 1 + count l + count r"]
        "count (build 4)")
  , NofibKernel "fannkuch" [] (VInt (fannkRef fannN)) fannkuchAsm
      "shootout" "16\n"
      (nativeProg "Int"
        ["import Data.List (permutations)"
        , ""
        , "flipsCount :: [Int] -> Int"
        , "flipsCount = go 0"
        , "  where go c (0 : _) = c"
        , "        go c xs@(k : _) = go (c + 1) (reverse pre ++ post)"
        , "          where (pre, post) = splitAt (k + 1) xs"
        , "        go _ [] = 0"
        , "maxList (x : xs) = foldl max x xs"
        , "maxList [] = 0"]
        "maxList (map flipsCount (permutations [0 .. 6]))")
  , NofibKernel "pidigits" [] (VInt (bbpDigitRef 3)) pidigitsAsm
      "shootout" "15\n"
      (nativeProg "Int"
        ["powmod e m = go e 1 16"
        , "  where go 0 r _ = r `rem` m"
        , "        go k r b | odd k = go (k - 1) ((r * b) `rem` m) b"
        , "        go k r b = go (k `div` 2) r ((b * b) `rem` m)"
        , "ssum j = sum [ fromIntegral (powmod (3 - k) (8 * k + j)) / fromIntegral (8 * k + j) | k <- [0 .. 3] ]"
        , "  + sum [ sixteenth (k - 3) / fromIntegral (8 * k + j) | k <- [4 .. 33] ]"
        , "  where sixteenth e = go e 1.0 where go 0 p = p; go k p = go (k - 1) (p / 16.0)"
        , "xPos = 4.0 * ssum 1 - 2.0 * ssum 4 - ssum 5 - ssum 6 + 1000.0"
        , "frac = xPos - fromIntegral (truncate xPos :: Int)"]
        "floor (16.0 * frac :: Double)")
  -- Broad Phase-4 corpus: seven more imaginary kernels.
  , NofibKernel "ackermann" [3, 3] (VInt (ackRef 3 3)) ackermannAsm
      "imaginary" "61\n"
      (nativeProg "Int"
        ["ack 0 n = n + 1", "ack m 0 = ack (m - 1) 1"
        , "ack m n = ack (m - 1) (ack m (n - 1))"]
        "ack 3 3")
  , NofibKernel "hanoi" [10] (VInt (hanoiRef 10)) hanoiAsm
      "imaginary" "1023\n"
      (nativeProg "Int"
        ["hanoi 0 = 0", "hanoi n = 2 * hanoi (n - 1) + 1"]
        "hanoi 10")
  , NofibKernel "catalan" [] (VInt catalanRef) catalanAsm
      "imaginary" "16796\n"
      (nativeProg "Int"
        ["catalan = go 0 1"
        , "  where go 10 c = c"
        , "        go n c = go (n + 1) (c * 2 * (2 * n + 1) `div` (n + 2))"]
        "catalan")
  , NofibKernel "sieve10k" [] (VInt (primesLeRef 10000)) sieve10kAsm
      "imaginary" "1229\n"
      (nativeProg "Int"
        ["isPrime n | n == 2 = True"
        , "isPrime n | even n = False"
        , "isPrime n = go 3"
        , "  where go d | d * d > n = True"
        , "        go d | n `rem` d == 0 = False"
        , "        go d = go (d + 2)"]
        "length (filter isPrime [2 .. 10000])")
  , NofibKernel "fibSum" [] (VInt fibSumRef) fibSumAsm
      "imaginary" "17710\n"
      (nativeProg "Int"
        ["fib 0 a _ = a", "fib k a b = fib (k - 1) b (a + b)"]
        "sum [fib k 0 1 | k <- [0 .. 20]]")
  , NofibKernel "integrate" [] (VInt integrateRef) integrateAsm
      "imaginary" "332833500\n"
      (nativeProg "Int" [] "sum [k * k | k <- [0 .. 999]]")
  , NofibKernel "lifeStep" [] (VInt lifeRef) lifeStepAsm
      "imaginary" "83\n"
      (nativeProg "Integer"
        ["live = [(0, 1), (1, 2), (2, 0), (2, 1), (2, 2)]"
        , "ncount r c = length [(dr, dc) | dr <- [-1 .. 1], dc <- [-1 .. 1], (dr, dc) /= (0, 0), (r + dr, c + dc) `elem` live]"
        , "alive r c = ((r, c) `elem` live && ncount r c `elem` [2, 3]) || ((r, c) `notElem` live && ncount r c == 3)"]
        "sum [r * 8 + c + 1 | r <- [0 .. 7], c <- [0 .. 7], alive r c]")
  -- Seven more spectral kernels (integer arithmetic, loops, int64).
  , NofibKernel "totient" [] (VInt totientRef) totientAsm
      "spectral" "3044\n"
      (nativeProg "Int"
        ["totient = sum [length [j | j <- [1 .. k], gcd j k == 1] | k <- [1 .. 100]]"]
        "totient")
  , NofibKernel "mandelFixed" [] (VInt (mandelRef 292 10 100)) mandelFixedAsm
      "spectral" "18\n"
      (nativeProg "Int"
        ["mandel = go 0 0 0"
        , "  where go zx zy i | i >= 100 = i"
        , "        go zx zy i | zx * zx + zy * zy > 4 * 1024 * 1024 = i"
        , "        go zx zy i = go ((zx * zx - zy * zy) `quot` 1024 + 292) ((2 * zx * zy) `quot` 1024 + 10) (i + 1)"]
        "mandel")
  , NofibKernel "fib50" [] (VInt (fibIterRef 50)) fib50Asm
      "spectral" "12586269025\n"
      (nativeProg "Integer"
        ["fib 0 a _ = a", "fib k a b = fib (k - 1) b (a + b)"]
        "fib 50 0 1")
  , NofibKernel "fact15" [] (VInt (factRef 15)) fact15Asm
      "spectral" "1307674368000\n"
      (nativeProg "Integer" [] "product [1 .. 15]")
  , NofibKernel "gcdWide" [123456, 789012] (VInt 12) gcdWideAsm
      "spectral" "12\n"
      (nativeProg "Int" [] "gcd 123456 789012")
  , NofibKernel "collatz27" [27] (VInt (collatzRef 27)) collatzAsm
      "spectral" "111\n"
      (nativeProg "Int"
        ["collatz 1 = 0"
        , "collatz n = 1 + collatz (if even n then n `div` 2 else 3 * n + 1)"]
        "collatz 27")
  , NofibKernel "sigma840" [] (VInt sigmaRef) sigmaAsm
      "spectral" "2880\n"
      (nativeProg "Int" [] "sum [i | i <- [1 .. 840], 840 `rem` i == 0]")
  -- Three more shootout kernels (trees, sorting, RNG streams).
  , NofibKernel "binaryTrees5" [] (VInt (treeNodesRef 5)) binaryTrees5Asm
      "shootout" "31\n"
      (nativeProg "Int"
        ["data Tree = Leaf | Node Tree Tree"
        , "build 0 = Leaf"
        , "build d = Node (build (d - 1)) (build (d - 1))"
        , "count Leaf = 0"
        , "count (Node l r) = 1 + count l + count r"]
        "count (build 5)")
  , NofibKernel "selsort64" [] (VInt selSortRef) selsortAsm
      "shootout" "1462025\n"
      (nativeProg "Integer"
        ["import Data.List (sort)"
        , ""
        , "fill = [(63663 * i + 12345) `rem` 1000 | i <- [0 .. 63]]"]
        "sum (zipWith (*) (sort fill) [1 ..])")
  , NofibKernel "lcgSum" [] (VInt lcgRef) lcgSumAsm
      "shootout" "16653487\n"
      (nativeProg "Integer"
        ["lcg = go 42 0 0"
        , "  where go _ acc 1000 = acc"
        , "        go s acc k = let s2 = (1103515245 * s + 12345) `rem` 2147483648"
        , "                    in go s2 (acc + (s2 `div` 65536) `rem` 32768) (k + 1)"]
        "lcg")
  -- Three real-suite kernels (crypto, parsing, list aggregation).
  , NofibKernel "rsaToy" [] (VInt (modexpRef 987 1234 10007)) rsaToyAsm
      "real" "4308\n"
      (nativeProg "Int"
        ["modexp b e m = go e 1 b"
        , "  where go 0 r _ = r `rem` m"
        , "        go k r x | odd k = go (k - 1) ((r * x) `rem` m) x"
        , "        go k r x = go (k `div` 2) r ((x * x) `rem` m)"]
        "modexp 987 1234 10007")
  , NofibKernel "rpnEval" [] (VInt rpnRef) rpnEvalAsm
      "real" "33\n"
      (nativeProg "Int"
        ["rpn = case foldl step [] [3, 4, -1, 5, -3, 2, -2] of [v] -> v; _ -> 0"
        , "  where step (b : a : rest) (-1) = (a + b) : rest"
        , "        step (b : a : rest) (-2) = (a - b) : rest"
        , "        step (b : a : rest) _ = (a * b) : rest"
        , "        step st t = t : st"]
        "rpn")
  , NofibKernel "gcdArray" [] (VInt (gcdAll 48 [180, 252, 300])) gcdArrayAsm
      "real" "12\n"
      (nativeProg "Int" [] "foldl gcd 48 [180, 252, 300]")
  ]

-- | Kernel names in suite order.
nofibKernelNames :: [String]
nofibKernelNames = map nkName nofibKernels

-- | Sorted unique elements: sort once, then drop adjacent
-- duplicates in a single pass (the legacy @sort . nub@ compared
-- every pair). Sorting first makes this exactly the legacy set in
-- the legacy order.
-- (see Note [Tier9 B3 NoFib Builders]).
sortNubB9 :: Ord a => [a] -> [a]
sortNubB9 = dedup . sort
  where
    dedup :: Eq a => [a] -> [a]
    dedup [] = []
    dedup [x] = [x]
    dedup (x : y : rest)
      | x == y = dedup (y : rest)
      | otherwise = x : dedup (y : rest)

-- | Kernel categories in sorted order.
-- (see Note [Tier9 B3 NoFib Builders]).
nofibKernelCategories :: [String]
nofibKernelCategories = sortNubB9 (map nkCategory nofibKernels)

-- | The kernels class defining a kernel's entry method (used by the
-- live-exe wrapper to resolve the entry signature).
-- (see Note [Tier10 B3 NoFib Linearization]).
nofibKernelClass :: NofibKernel -> Either String CilTypeDef
nofibKernelClass = nofibKernelClassB10

-- | Single-pass class resolution with exact-unique semantics: one
-- walk carries the first defining class and fails closed on a
-- second hit, replacing the legacy @filter@-then-match build that
-- retained the whole candidate list
-- (see Note [Tier10 B3 NoFib Linearization]).
nofibKernelClassB10 :: NofibKernel -> Either String CilTypeDef
nofibKernelClassB10 kernel = seek (caTypes (nkAsm kernel)) Nothing
  where
    msg :: String
    msg = "ClrNofibHarness: no unique kernels class for " ++ nkName kernel
    defines :: CilTypeDef -> Bool
    defines td = any ((== nkName kernel) . metName) (tdMethods td)
    seek :: [CilTypeDef] -> Maybe CilTypeDef -> Either String CilTypeDef
    seek [] (Just td) = Right td
    seek [] Nothing = Left msg
    seek (td : rest) acc
      | defines td = case acc of
          Just _ -> Left msg
          Nothing -> seek rest (Just td)
      | otherwise = seek rest acc

-- | Single-pass kernel search with exact-unique semantics: the first
-- hit is returned only when no second hit follows, matching the
-- legacy @filter@-then-singleton-match shape without retaining the
-- intermediate match list
-- (see Note [Tier10 B3 NoFib Linearization]).
findKernelB10 :: String -> [NofibKernel] -> Maybe NofibKernel
findKernelB10 want kernels = case firstHit kernels of
  Nothing -> Nothing
  Just (k, rest)
    | any ((== want) . nkName) rest -> Nothing
    | otherwise -> Just k
  where
    firstHit :: [NofibKernel] -> Maybe (NofibKernel, [NofibKernel])
    firstHit [] = Nothing
    firstHit (k : rest)
      | nkName k == want = Just (k, rest)
      | otherwise = firstHit rest

-- | Expected native reference value for a kernel name.
-- (see Note [Tier10 B3 NoFib Linearization]).
expectedNofibValue :: String -> Maybe OracleValue
expectedNofibValue name = nkRef <$> findKernelB10 name nofibKernels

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

-- | Render an @OracleValue@ as JSON (integers, doubles, and exact
-- @VBigNat@ carriers; references render as heap ids).
oracleJson :: OracleValue -> String
oracleJson (VInt k) = show k
oracleJson (VDouble d) = show d
oracleJson (VStr s) = show s
oracleJson VUnit = "null"
oracleJson VNull = "null"
oracleJson (VRef r) = show r
oracleJson (VBigNat n) = show n

-- | Escape a JSON string (kernel\/mode names are simple, but be total).
jsonStr :: String -> String
jsonStr s = show s

-- | JSON report compatible with
-- @scripts\/perf_dashboard.py --ingest-clr-nofib-json@: tool, target,
-- per-kernel rows, and a summary.
-- (see Note [Tier10 B3 NoFib Linearization]).
nofibReportJson :: [NofibResult] -> String
nofibReportJson = nofibReportJsonB10

-- | Difference-list report behind the exact legacy string shape: the
-- kernel rows render through one right-nested 'ShowS' composition
-- instead of the legacy row-list-plus-separator-spine build, which
-- retained the full row list plus the separator spine
-- (see Note [Tier10 B3 NoFib Linearization]).
nofibReportJsonB10 :: [NofibResult] -> String
nofibReportJsonB10 results =
  ( showString "{\"tool\":" . showString (jsonStr "clr-nofib-harness")
    . showString ",\"target\":" . showString (jsonStr "clr-unknown-net10")
    . showString ",\"modes\":" . shows (sortNubB9 (map nrMode results))
    . showString ",\"kernels\":[" . kernelsJsonB10 results
    . showString "],\"summary\":{\"total\":" . shows totalB3
    . showString ",\"passed\":" . shows passedB3
    . showString "}}"
  ) ""
  where
    -- | One strict fold reports @(total, passed)@ behind the legacy
    -- separate @length@ and @length . filter@ traversals
    -- (see Note [B3 CLR Runner Perf] in 'ClrLiveRunner').
    (totalB3, passedB3) = reportCountsB3 results
    -- | Rows over an explicit result list (difference-list join).
    kernelsJsonB10 :: [NofibResult] -> ShowS
    kernelsJsonB10 [] = id
    kernelsJsonB10 (r : rest) = rowJsonB10 r . joinRest rest
    joinRest :: [NofibResult] -> ShowS
    joinRest [] = id
    joinRest (r : rest) = showChar ',' . rowJsonB10 r . joinRest rest

-- | Strict single-pass @(total, passed)@ census over harness rows:
-- one walk replaces the @length@ plus @length . filter nrPass@
-- pair (see Note [B3 CLR Runner Perf] in 'ClrLiveRunner').
reportCountsB3 :: [NofibResult] -> (Int, Int)
reportCountsB3 = go 0 0
  where
    -- Total: explicit strict recursion over result rows (no bare 'foldl'').
    go :: Int -> Int -> [NofibResult] -> (Int, Int)
    go total passed [] = (total, passed)
    go total passed (r : rest) =
      let total' = total + 1
          passed' = if nrPass r then passed + 1 else passed
      in total' `seq` passed' `seq` go total' passed' rest

-- | One report row as a difference-list composition, value-identical
-- to the legacy @rowJson@ @(++)@ chain
-- (see Note [Tier10 B3 NoFib Linearization]).
rowJsonB10 :: NofibResult -> ShowS
rowJsonB10 r =
  showString "{\"name\":" . showString (jsonStr (nrName r))
  . showString ",\"category\":" . showString (jsonStr (catOf (nrName r)))
  . showString ",\"mode\":" . showString (jsonStr (nrMode r))
  . showString ",\"expected\":" . showString (oracleJson (nrExpected r))
  . showString ",\"actual\":" . showString (oracleJson (nrGot r))
  . showString ",\"pass\":" . showString (if nrPass r then "true" else "false")
  . showString ",\"dllBytes\":" . shows (nrDllBytes r)
  . showString "}"
  where
    -- | Category through the single-pass exact-unique search.
    catOf :: String -> String
    catOf name = case findKernelB10 name nofibKernels of
      Just k -> nkCategory k
      Nothing -> "unknown"

-- Note [Tier10 B3 NoFib Linearization]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'nofibKernelClassB10', 'findKernelB10', 'nofibReportJsonB10', and
-- 'rowJsonB10' are the Tier-10 linearizations of the NoFib harness
-- queries and rendering: single-pass exact-unique searches replace
-- the @filter@-then-singleton-match builds, and the dashboard
-- report renders through one right-nested 'ShowS' composition
-- instead of retaining the row list plus the separator spine. All
-- four are benchmark-agnostic (INV-QUAL-006): they branch on name
-- equality only and carry no per-kernel paths. The legacy entry
-- points delegate, so every existing caller observes byte-identical
-- output. The canonical MSTG->CIL lowering path is untouched
-- (INV-TEST-004).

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
  entry <- case findJstgEntryB3 (listMethods ds) of
    Just name -> Right name
    Nothing -> Left "ClrNofibHarness: no jstgIdentity method emitted"
  got <- evalMethod bytes entry [7]
  if got == VInt 7
    then Right (entry, got)
    else Left ("ClrNofibHarness: jstgIdentity evaluated to " ++ show got)

-- | First-hit method-name walk: stops at the first entry whose name
-- contains @jstgIdentity@ instead of building the whole @filter@
-- match list (see Note [B3 CLR Runner Perf] in 'ClrLiveRunner').
findJstgEntryB3 :: [(String, a)] -> Maybe String
findJstgEntryB3 [] = Nothing
findJstgEntryB3 ((name, _) : rest)
  | "jstgIdentity" `isInfixOf` name = Just name
  | otherwise = findJstgEntryB3 rest
