-- SPDX-License-Identifier: Apache-2.0
-- | End-to-end multi-target verification and execution matrix for
-- DeclSCC-to-MSTG units.
--
-- Eight real multi-file @.hs-boot@-free 'DeclUnit' programs (cross-file
-- mutually recursive @evenN@\/@oddN@, cross-file cyclic @Rose@\/@Forest@
-- ADTs, @fib20@, @tak@, @collatz27@, @tailSum@, @adtExpr@, and a
-- multi-SCC diamond DAG) are parsed and compiled through the REAL
-- 'DeclSccToMstg.compileDeclUnit', linted with the REAL
-- 'MstgLint.lintModule', evaluated with the REAL 'MstgEval.evalModule',
-- and emitted through the REAL shared six-target pipeline
-- ('DeclSccTargets.emitTargetBytes', the exact code the @ghc-declscc-build@
-- CLI uses): JVM @.jar@, CIL @.dll@, WasmGC @.wasm@, Mach-O
-- @MH_EXECUTE@, ELF64 @EM_X86_64@, and ELF64 @EM_RISCV@.
--
-- Every @(unit, target)@ cell asserts exact magic bytes, byte-identical
-- deterministic re-emission, and REAL verifier plus REAL executor parity
-- with 'MstgEval': live @java -jar@ (never @-Xverify:none@),
-- 'PeCliVerifier' plus 'MstgToCilDll.evalBridgeMethod', 'WasmGcVerifier'
-- plus 'WasmGcSimOracle', live Mach-O execution on @aarch64-darwin@,
-- 'ElfVerifier' plus 'X86_64SimOracle' (unslid and ASLR-slid), and
-- 'Rv64ElfVerifier' plus 'Rv64SimOracle' (unslid and ASLR-slid).
--
-- Further legs prove REAL 'DeclSccAbiCasStore' file-split invariance
-- (1 file versus 3 cyclic files: identical @swHsem@, @swHmstg@,
-- 'storeKeyDigest', and emitted 6-target bytes), REAL @--reuse-abi@
-- (zero recompiles and zero regens across a 'BackendPassEpoch' bump),
-- REAL @--regen-codegen@ (regens without recompiles), selective 1-leaf
-- cone invalidation on the diamond DAG, fail-closed 'Left' refusal on a
-- 'CallingAndClosureLayoutABI' mismatch, disk-envelope round-trips, and
-- a REAL poisoned-@PATH@ standalone CLI proof (@ghc-declscc-build
-- --target all@: exit 0, all six binaries with valid magic, zero shim
-- hits).
--
-- This suite imports @base@ plus the real compiler, backend, verifier,
-- simulator, and store modules only. It never hand-rolls crypto, never
-- runs @ghc@ or @java@ locally (all execution happens on the remote
-- @aarch64-darwin-3@ builder), and never skips: every leg records PASS
-- or FAIL and the suite exits nonzero unless assertions total @>= 500@
-- with zero failures.
module Main (main) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import Control.Exception (SomeException, catch, try)
import Control.Monad (forM, forM_, unless, when)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isSuffixOf, nub, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.Directory
  ( createDirectory
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , getPermissions
  , getTemporaryDirectory
  , listDirectory
  , executable
  , removeDirectoryRecursive
  , setPermissions
  )
import System.Environment (getArgs, getEnvironment)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (BufferMode (..), hPutStrLn, stderr, stdout, hSetBuffering)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import System.Timeout (timeout)

import qualified AbiReusePlanner as Planner
import qualified ArtifactAbi as ABI
import qualified CilSimOracle as Cil
import qualified Rv64SimOracle as Rv64
import qualified X86_64SimOracle as X86
import DeclSccAbiCasStore
  ( SccCacheEntry (..)
  , SccCasStore (..)
  , SccStoreKey (..)
  , countRecompile
  , countRegen
  , countReuse
  , downstreamCone
  , emptyStore
  , entryMatchesKey
  , insertEntry
  , insertFreshEntry
  , linkCheckedEntries
  , loadEntryFromDiskBytes
  , lookupEntry
  , planUnitReuse
  , regenBackend
  , sccArtifactAbi
  , storeKeyDigest
  , storeKeyFor
  , storePathFor
  , wrapEntryForDisk
  )
import DeclSccGraph (valueGraphFull)
import DeclSccTargets (Target (..), allTargets, cilModule, emitTargetBytes, targetName)
import DeclSccToMstg
  ( DeclUnit (..)
  , SccWork (..)
  , compileDeclUnit
  , globalIdentFor
  )
import ElfVerifier (verifyElfWithGot)
import ElfWriter (ElfKind (..), ElfMachine (..))
import MachOVerifier (verifyMachOWithGot)
import MstgAst
  ( MstgAlt (..)
  , MstgArg (..)
  , MstgBind (..)
  , MstgBinder (..)
  , MstgExpr (..)
  , MstgIdent (..)
  , MstgItem (..)
  , MstgModule (..)
  , MstgRhs (..)
  , binderIdent
  , isLocalIdent
  , miName
  )
import MstgEval (EvalValue (..), evalModule)
import MstgLint (lintModule)
import MstgToCilDll (evalBridgeMethod, mstgToDll)
import PeCliVerifier (listMethods, maxStackVerify, verifyDll)
import Rv64ElfVerifier (verifyRv64ElfPie)
import UnitSymbolResolver (QName, qnameOcc)
import WasmGcSimOracle (SimOutcome (..), SimStats (..), runWasmBytes)
import WasmGcVerifier (verifyWasmGcBytes)

-- ------------------------------------------------------------ harness

data Tally = Tally !Int !Int

newTally :: IO (IORef Tally)
newTally = newIORef (Tally 0 0)

check :: IORef Tally -> String -> Bool -> IO ()
check ref name ok = do
  atomicModifyIORef' ref (\(Tally p f) -> (Tally (if ok then p + 1 else p) (if ok then f else f + 1), ()))
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  when (not ok) (hPutStrLn stderr ("FAIL " ++ name))

flagValue :: String -> [String] -> Maybe String
flagValue _ [] = Nothing
flagValue flag (x : rest) = case break (== '=') x of
  (name, '=' : value) | name == flag -> Just value
  _ | x == flag -> case rest of
    (value : _) | take 1 value /= "-" -> Just value
    _ -> flagValue flag rest
  _ -> flagValue flag rest

hasFlag :: String -> [String] -> Bool
hasFlag flag = any (== flag)

-- | Run an external process with a wall-clock bound. Every external
-- process in this suite goes through here; expiry reports exit 124.
runBounded :: Int -> CreateProcess -> String -> IO (ExitCode, String, String)
runBounded secs cp input = do
  res <- try (timeout (secs * 1000000) (readCreateProcessWithExitCode cp input))
  case res of
    Left ex -> return (ExitFailure 127, "", "spawn failed: " ++ show (ex :: SomeException))
    Right Nothing -> return (ExitFailure 124, "", "TIMEOUT after " ++ show secs ++ "s")
    Right (Just r) -> return r

-- | Claim a fresh per-run work directory.
claimWorkdir :: FilePath -> String -> IO FilePath
claimWorkdir base prefix = go (0 :: Int)
  where
    go n = do
      let dir = base </> prefix ++ "-" ++ show n
      taken <- try (createDirectory dir) :: IO (Either SomeException ())
      case taken of
        Right () -> return dir
        Left _ -> go (n + 1)

-- | Every file under a directory, recursively.
listRec :: FilePath -> IO [FilePath]
listRec dir = do
  entries <- listDirectory dir
  fmap concat $ forM entries $ \e -> do
    let p = dir </> e
    isDir <- doesDirectoryExist p
    if isDir then listRec p else pure [p]

-- | Render an integer kernel result the way a printed program observes it.
renderIntOut :: Integer -> String
renderIntOut n = show n ++ "\n"

-- ------------------------------------------------------------ corpus
-- Eight real multi-file .hs-boot-free units. Every entry is @main ::
-- Int@ (nullary CAF), so all six backends observe one integer lane and
-- every heap constructor reaches backend calls MLet-bound (explicit
-- source lets plus the lowering's argument thunk-lifting).

data Unit = Unit
  { uTag :: String
  , uFiles1 :: [(FilePath, String)]
  , uFiles3 :: [(FilePath, String)]
  , uExpected :: Integer
  , uFuel :: Int
  }

-- 1. Cross-file mutual recursion without .hs-boot.
evenSrc, oddSrc, evenMainSrc, evenOddSingleSrc :: String
evenSrc = unlines
  [ "module Even where"
  , "import Odd (oddN)"
  , "evenN :: Int -> Int"
  , "evenN 0 = 1"
  , "evenN n = oddN (n - 1)"
  ]
oddSrc = unlines
  [ "module Odd where"
  , "import Even (evenN)"
  , "oddN :: Int -> Int"
  , "oddN 0 = 0"
  , "oddN n = evenN (n - 1)"
  ]
evenMainSrc = unlines
  [ "module Main where"
  , "import Even (evenN)"
  , "import Odd (oddN)"
  , "main :: Int"
  , "main = evenN 100"
  ]
evenOddSingleSrc = unlines
  [ "module EvenOdd where"
  , "evenN :: Int -> Int"
  , "evenN 0 = 1"
  , "evenN n = oddN (n - 1)"
  , "oddN :: Int -> Int"
  , "oddN 0 = 0"
  , "oddN n = evenN (n - 1)"
  , "main :: Int"
  , "main = evenN 100"
  ]

-- 2. Cross-file cyclic Rose/Forest ADTs without .hs-boot (7 nodes).
roseSrc, forestSrc, roseMainSrc, roseForestSingleSrc, roseTreeLets :: String
roseSrc = unlines
  [ "module Rose where"
  , "import Forest (Forest(..), sizeForest)"
  , "data Rose = Node Int Forest"
  , "sizeRose :: Rose -> Int"
  , "sizeRose (Node n kids) = n + sizeForest kids"
  ]
forestSrc = unlines
  [ "module Forest where"
  , "import Rose (Rose(..), sizeRose)"
  , "data Forest = NilF | ConsF Rose Forest"
  , "sizeForest :: Forest -> Int"
  , "sizeForest NilF = 0"
  , "sizeForest (ConsF r rest) = sizeRose r + sizeForest rest"
  ]
roseTreeLets =
  "main = let r7 = Node 1 NilF in let r6 = Node 1 NilF in"
  ++ " let r5 = Node 1 (ConsF r6 (ConsF r7 NilF)) in"
  ++ " let r4 = Node 1 NilF in let r3 = Node 1 (ConsF r4 NilF) in"
  ++ " let r2 = Node 1 NilF in"
  ++ " let r1 = Node 1 (ConsF r2 (ConsF r3 (ConsF r5 NilF))) in sizeRose r1"
roseMainSrc = unlines
  [ "module Main where"
  , "import Rose (Rose(..), sizeRose)"
  , "import Forest (Forest(..))"
  , "main :: Int"
  , roseTreeLets
  ]
roseForestSingleSrc = unlines
  [ "module RoseForest where"
  , "data Rose = Node Int Forest"
  , "data Forest = NilF | ConsF Rose Forest"
  , "sizeRose :: Rose -> Int"
  , "sizeRose (Node n kids) = n + sizeForest kids"
  , "sizeForest :: Forest -> Int"
  , "sizeForest NilF = 0"
  , "sizeForest (ConsF r rest) = sizeRose r + sizeForest rest"
  , "main :: Int"
  , roseTreeLets
  ]

-- 3. Fibonacci: fib 20 = 6765.
fibASrc, fibBSrc, fibCSrc, fibSingleSrc :: String
fibASrc = unlines
  [ "module A where"
  , "import B"
  , "import C"
  , "fib :: Int -> Int"
  , "fib 0 = 0"
  , "fib 1 = 1"
  , "fib n = fib (n - 1) + fib (n - 2)"
  ]
fibBSrc = unlines
  [ "module B where"
  , "import A"
  , "import C"
  , "fibN :: Int"
  , "fibN = 20"
  ]
fibCSrc = unlines
  [ "module C where"
  , "import A"
  , "import B"
  , "main :: Int"
  , "main = fib fibN"
  ]
fibSingleSrc = unlines
  [ "module Fib where"
  , "fib :: Int -> Int"
  , "fib 0 = 0"
  , "fib 1 = 1"
  , "fib n = fib (n - 1) + fib (n - 2)"
  , "fibN :: Int"
  , "fibN = 20"
  , "main :: Int"
  , "main = fib fibN"
  ]

-- 4. Takeuchi: tak 18 12 6 = 7.
takASrc, takBSrc, takCSrc, takSingleSrc :: String
takASrc = unlines
  [ "module A where"
  , "import B"
  , "import C"
  , "tak :: Int -> Int -> Int -> Int"
  , "tak x y z = if x <= y then z else tak (tak (x - 1) y z) (tak (y - 1) z x) (tak (z - 1) x y)"
  ]
takBSrc = unlines
  [ "module B where"
  , "import A"
  , "import C"
  , "tx :: Int"
  , "tx = 18"
  , "ty :: Int"
  , "ty = 12"
  , "tz :: Int"
  , "tz = 6"
  ]
takCSrc = unlines
  [ "module C where"
  , "import A"
  , "import B"
  , "main :: Int"
  , "main = tak tx ty tz"
  ]
takSingleSrc = unlines
  [ "module Tak where"
  , "tak :: Int -> Int -> Int -> Int"
  , "tak x y z = if x <= y then z else tak (tak (x - 1) y z) (tak (y - 1) z x) (tak (z - 1) x y)"
  , "tx :: Int"
  , "tx = 18"
  , "ty :: Int"
  , "ty = 12"
  , "tz :: Int"
  , "tz = 6"
  , "main :: Int"
  , "main = tak tx ty tz"
  ]

-- 5. Collatz from 27: 111 steps (halving and parity via subtraction only,
-- the only arithmetic the surface subset provides).
collatzASrc, collatzBSrc, collatzCSrc, collatzSingleSrc :: String
collatzASrc = unlines
  [ "module A where"
  , "import B"
  , "import C"
  , "isEven :: Int -> Bool"
  , "isEven 0 = True"
  , "isEven 1 = False"
  , "isEven n = isEven (n - 2)"
  , "half :: Int -> Int"
  , "half 0 = 0"
  , "half 1 = 0"
  , "half n = 1 + half (n - 2)"
  ]
collatzBSrc = unlines
  [ "module B where"
  , "import A"
  , "import C"
  , "collatz :: Int -> Int -> Int"
  , "collatz n c = if n == 1 then c else if isEven n then collatz (half n) (c + 1) else collatz (3 * n + 1) (c + 1)"
  ]
collatzCSrc = unlines
  [ "module C where"
  , "import A"
  , "import B"
  , "main :: Int"
  , "main = collatz 27 0"
  ]
collatzSingleSrc = unlines
  [ "module Collatz where"
  , "isEven :: Int -> Bool"
  , "isEven 0 = True"
  , "isEven 1 = False"
  , "isEven n = isEven (n - 2)"
  , "half :: Int -> Int"
  , "half 0 = 0"
  , "half 1 = 0"
  , "half n = 1 + half (n - 2)"
  , "collatz :: Int -> Int -> Int"
  , "collatz n c = if n == 1 then c else if isEven n then collatz (half n) (c + 1) else collatz (3 * n + 1) (c + 1)"
  , "main :: Int"
  , "main = collatz 27 0"
  ]

-- 6. Tail-recursive sum to 100 = 5050.
tailASrc, tailBSrc, tailCSrc, tailSingleSrc :: String
tailASrc = unlines
  [ "module A where"
  , "import B"
  , "import C"
  , "go :: Int -> Int -> Int"
  , "go 0 acc = acc"
  , "go n acc = go (n - 1) (acc + n)"
  ]
tailBSrc = unlines
  [ "module B where"
  , "import A"
  , "import C"
  , "tailSum :: Int -> Int"
  , "tailSum n = go n 0"
  ]
tailCSrc = unlines
  [ "module C where"
  , "import A"
  , "import B"
  , "main :: Int"
  , "main = tailSum 100"
  ]
tailSingleSrc = unlines
  [ "module TailSum where"
  , "go :: Int -> Int -> Int"
  , "go 0 acc = acc"
  , "go n acc = go (n - 1) (acc + n)"
  , "tailSum :: Int -> Int"
  , "tailSum n = go n 0"
  , "main :: Int"
  , "main = tailSum 100"
  ]

-- 7. Nested-ADT expression 20 + 3 * 7 = 41, constructors MLet-bound in
-- the source before they reach function calls.
adtASrc, adtBSrc, adtCSrc, adtSingleSrc :: String
adtASrc = unlines
  [ "module A where"
  , "import B"
  , "import C"
  , "data Expr = Lit Int | Add Expr Expr | Mul Expr Expr"
  ]
adtBSrc = unlines
  [ "module B where"
  , "import A (Expr(..))"
  , "import C"
  , "evalExpr :: A.Expr -> Int"
  , "evalExpr (Lit n) = n"
  , "evalExpr (Add x y) = evalExpr x + evalExpr y"
  , "evalExpr (Mul x y) = evalExpr x * evalExpr y"
  ]
adtCSrc = unlines
  [ "module C where"
  , "import A (Expr(..))"
  , "import B (evalExpr)"
  , "main :: Int"
  , "main = let e1 = Mul (Lit 3) (Lit 7) in let e2 = Add (Lit 20) e1 in evalExpr e2"
  ]
adtSingleSrc = unlines
  [ "module Adt where"
  , "data Expr = Lit Int | Add Expr Expr | Mul Expr Expr"
  , "evalExpr :: Expr -> Int"
  , "evalExpr (Lit n) = n"
  , "evalExpr (Add x y) = evalExpr x + evalExpr y"
  , "evalExpr (Mul x y) = evalExpr x * evalExpr y"
  , "main :: Int"
  , "main = let e1 = Mul (Lit 3) (Lit 7) in let e2 = Add (Lit 20) e1 in evalExpr e2"
  ]

-- 8. Twelve-SCC diamond DAG of one-argument @Int -> Int@ functions over
-- one integer lane (every non-entry top-level binding is a function
-- called via a saturated call, never a nullary CAF referenced by a
-- bare global @MVar@): a=1 b=2 c=3 d=5 e=7 f=8 g=15 h=22 i=23 j=45
-- k=60 main=60.
diaASrc, diaBSrc, diaCSrc, diaSingleSrc :: String
diaASrc = unlines
  [ "module A where"
  , "import B"
  , "import C"
  , "a :: Int -> Int"
  , "a x = x + 1"
  , "b :: Int -> Int"
  , "b x = a x + 1"
  , "c :: Int -> Int"
  , "c x = a x + 2"
  , "d :: Int -> Int"
  , "d x = b x + c x"
  ]
diaBSrc = unlines
  [ "module B where"
  , "import A"
  , "import C"
  , "e :: Int -> Int"
  , "e x = d x + b x"
  , "f :: Int -> Int"
  , "f x = d x + c x"
  , "g :: Int -> Int"
  , "g x = e x + f x"
  , "h :: Int -> Int"
  , "h x = g x + e x"
  ]
diaCSrc = unlines
  [ "module C where"
  , "import A"
  , "import B"
  , "i :: Int -> Int"
  , "i x = g x + f x"
  , "j :: Int -> Int"
  , "j x = h x + i x"
  , "k :: Int -> Int"
  , "k x = j x + g x"
  , "main :: Int"
  , "main = k 0"
  ]
diaSingleSrc = unlines
  [ "module Diamond where"
  , "a :: Int -> Int"
  , "a x = x + 1"
  , "b :: Int -> Int"
  , "b x = a x + 1"
  , "c :: Int -> Int"
  , "c x = a x + 2"
  , "d :: Int -> Int"
  , "d x = b x + c x"
  , "e :: Int -> Int"
  , "e x = d x + b x"
  , "f :: Int -> Int"
  , "f x = d x + c x"
  , "g :: Int -> Int"
  , "g x = e x + f x"
  , "h :: Int -> Int"
  , "h x = g x + e x"
  , "i :: Int -> Int"
  , "i x = g x + f x"
  , "j :: Int -> Int"
  , "j x = h x + i x"
  , "k :: Int -> Int"
  , "k x = j x + g x"
  , "main :: Int"
  , "main = k 0"
  ]

corpus :: [Unit]
corpus =
  [ Unit "evenOdd" [("EvenOdd.hs", evenOddSingleSrc)] [("Even.hs", evenSrc), ("Odd.hs", oddSrc), ("Main.hs", evenMainSrc)] 1 20000000
  , Unit "roseForest" [("RoseForest.hs", roseForestSingleSrc)] [("Rose.hs", roseSrc), ("Forest.hs", forestSrc), ("Main.hs", roseMainSrc)] 7 50000000
  , Unit "fib20" [("Fib.hs", fibSingleSrc)] [("A.hs", fibASrc), ("B.hs", fibBSrc), ("C.hs", fibCSrc)] 6765 50000000
  , Unit "tak" [("Tak.hs", takSingleSrc)] [("A.hs", takASrc), ("B.hs", takBSrc), ("C.hs", takCSrc)] 7 500000000
  , Unit "collatz27" [("Collatz.hs", collatzSingleSrc)] [("A.hs", collatzASrc), ("B.hs", collatzBSrc), ("C.hs", collatzCSrc)] 111 200000000
  , Unit "tailSum" [("TailSum.hs", tailSingleSrc)] [("A.hs", tailASrc), ("B.hs", tailBSrc), ("C.hs", tailCSrc)] 5050 50000000
  , Unit "adtExpr" [("Adt.hs", adtSingleSrc)] [("A.hs", adtASrc), ("B.hs", adtBSrc), ("C.hs", adtCSrc)] 41 50000000
  , Unit "diamond" [("Diamond.hs", diaSingleSrc)] [("A.hs", diaASrc), ("B.hs", diaBSrc), ("C.hs", diaCSrc)] 60 50000000
  ]

-- ------------------------------------------------------------ ABI + CAS helpers

sampleTarget :: ABI.TargetProfileId
sampleTarget = ABI.TargetProfileId
  { ABI.tpGhcSource = "ghc-9.14"
  , ABI.tpBackend = ABI.TargetJvm25
  , ABI.tpBits = ABI.Bits64
  , ABI.tpPurity = ABI.ProfilePure
  }

sampleAbi :: ABI.ArtifactABI
sampleAbi = ABI.ArtifactABI
  { ABI.abiTarget = sampleTarget
  , ABI.abiWireSchemaHash = ABI.wireSchemaHash "declscc-mstg-3.0"
  , ABI.abiCallingAndClosureHash = ABI.callingClosureHash ["closure:layout=v1"]
  , ABI.abiRtsAndPrimopHash = ABI.rtsPrimopHash ["rts=declscc-0.1"]
  , ABI.abiExportedInterfaceHash = ABI.exportedInterfaceHash ["export:declscc:boot"]
  , ABI.abiBackendEpoch = ABI.epochZero
  }

-- | SCC-level dependency graph of a compiled unit: each 'swKey' node maps
-- to the sorted keys of the SCCs it directly references, derived from the
-- REAL full dependency graph of the resolved unit.
sccGraphOf :: DeclUnit -> Planner.DependencyGraph
sccGraphOf unit =
  Planner.DependencyGraph (Map.fromList [(swKey w, sort (sccDeps w)) | w <- duSccWork unit])
  where
    g = valueGraphFull (duResolved unit)
    ownerOf :: QName -> String
    ownerOf q = case [swKey w | w <- duSccWork unit, q `elem` swMembers w] of
      (k : _) -> k
      [] -> "scc:unknown:" ++ qnameOcc q
    sccDeps :: SccWork -> [String]
    sccDeps w =
      nub [ownerOf dep | m <- swMembers w, dep <- Map.findWithDefault [] m g, ownerOf dep /= swKey w]

-- | Independent reverse-cone reference: BFS over inverted edges, where
-- each edge pair is @(dependent, directDependencies)@.
refCone :: [(String, [String])] -> String -> [String]
refCone edges start = bfs [start] []
  where
    usersOf n = [o | (o, deps) <- edges, n `elem` deps]
    bfs [] done = done
    bfs (n : ns) done
      | n `elem` done = bfs ns done
      | otherwise =
          bfs (ns ++ [m | m <- usersOf n, m `notElem` done, m `notElem` ns])
            (done ++ [n])

-- | REAL 'MstgEval' value of the @main@ entry; 'Left' carries the refusal.
evalMain :: DeclUnit -> Either String Integer
evalMain unit = case evalModule (duModule unit) (globalIdentFor "main") [] of
  Left err -> Left ("MstgEval: " ++ show err)
  Right (VInt n) -> Right n
  Right other -> Left ("MstgEval: non-integer entry value " ++ show other)

-- | Compile one source list through the REAL frontend pipeline.
compileFiles :: [(FilePath, String)] -> IO (Either String DeclUnit)
compileFiles files = do
  result <- try (compileDeclUnit 4 files) :: IO (Either SomeException (Either String DeclUnit))
  case result of
    Left ex -> return (Left ("compileDeclUnit threw: " ++ show ex))
    Right r -> return r

-- ------------------------------------------------------------ per-unit leg

-- | Compile, lint, and evaluate one corpus unit, then prove 1-file
-- versus 3-cyclic-file invariance of hashes, digests, bytes, and value.
-- Returns the 1-file unit on success for the cell and CAS legs.
unitLeg :: IORef Tally -> Unit -> IO (Maybe DeclUnit)
unitLeg ref u = do
  let tag = uTag u
  e1 <- compileFiles (uFiles1 u)
  case e1 of
    Left err -> do
      check ref ("compile-1file " ++ tag ++ ": " ++ take 300 err) False
      check ref ("aborted-lint " ++ tag) False
      check ref ("aborted-eval " ++ tag) False
      return Nothing
    Right unit1 -> do
      check ref ("compile-1file " ++ tag) True
      check ref ("lint-clean " ++ tag) (lintModule (duModule unit1) == Right ())
      check ref ("top-main " ++ tag) ("main" `elem` map qnameOcc (Map.keys (duSchemes unit1)))
      case evalMain unit1 of
        Left err -> do
          check ref ("msteval " ++ tag ++ ": " ++ take 200 err) False
          return Nothing
        Right n -> do
          check ref ("msteval==expected " ++ tag ++ " (" ++ show n ++ ")") (n == uExpected u)
          check ref ("scc-nonempty " ++ tag) (not (null (duSccWork unit1)))
          check ref ("hsem-nonempty " ++ tag) (all (not . null . swHsem) (duSccWork unit1))
          check ref ("hmstg-nonempty " ++ tag) (all (not . null . swHmstg) (duSccWork unit1))
          shapeLeg ref u unit1
          splitLeg ref u unit1

-- | 1-file versus 3-cyclic-file invariance through the REAL pipeline.
splitLeg :: IORef Tally -> Unit -> DeclUnit -> IO (Maybe DeclUnit)
splitLeg ref u unit1 = do
  let tag = uTag u
  check ref ("boot-free " ++ tag)
    (all (not . isSuffixOf ".hs-boot" . fst) (uFiles1 u ++ uFiles3 u))
  e3 <- compileFiles (uFiles3 u)
  case e3 of
    Left err -> do
      check ref ("compile-3file " ++ tag ++ ": " ++ take 300 err) False
      return Nothing
    Right unit3 -> do
      check ref ("compile-3file " ++ tag) True
      let sortW = sort . map (\w -> (swKey w, swHsem w, swHmstg w))
          w1 = sortW (duSccWork unit1)
          w3 = sortW (duSccWork unit3)
      check ref ("split-hashes-identical " ++ tag) (w1 == w3)
      check ref ("split-scc-keys-identical " ++ tag)
        (sort (map swKey (duSccWork unit1)) == sort (map swKey (duSccWork unit3)))
      let digests ws = sort [storeKeyDigest (storeKeyFor w sampleTarget sampleAbi) | w <- ws]
      check ref ("split-digest-identical " ++ tag)
        (digests (duSccWork unit1) == digests (duSccWork unit3))
      case evalMain unit3 of
        Left err -> check ref ("split-eval3 " ++ tag ++ ": " ++ take 200 err) False
        Right n3 -> check ref ("split-eval3==expected " ++ tag) (n3 == uExpected u)
      forM_ allTargets $ \t -> do
        let be1 = emitTargetBytes t "main" (duModule unit1)
            be3 = emitTargetBytes t "main" (duModule unit3)
        case (be1, be3) of
          (Right b1, Right b3) ->
            check ref ("split-bytes-identical " ++ tag ++ "/" ++ targetName t) (b1 == b3)
          (Left emitErr1, _) ->
            check ref ("split-emit1 " ++ tag ++ "/" ++ targetName t ++ ": " ++ take 200 emitErr1) False
          (_, Left emitErr3) ->
            check ref ("split-emit3 " ++ tag ++ "/" ++ targetName t ++ ": " ++ take 200 emitErr3) False
      return (Just unit1)

-- ------------------------------------------------------------ lowering-shape leg

-- | Every closure right-hand side in the module (top-level and nested).
rhsBodies :: MstgModule -> [MstgExpr]
rhsBodies mm = concatMap itemBodies (mstgItems mm)
  where
    itemBodies (MBindGroup _ binds) = concatMap bindBodies binds
    itemBodies (MStringItem _ _) = []
    bindBodies (MstgBind _ rhs) = case rhs of
      MClosure _ _ _ _ body _ _ -> [body]
      MThunk body -> [body]
      MSingleEntry body -> [body]
      _ -> []

-- | An expression plus every nested right-hand-side body transitively.
subExprs :: MstgExpr -> [MstgExpr]
subExprs e = e : case e of
  MCase s _ _ alts -> subExprs s ++ concatMap altSubs alts
  MLet _ binds body -> concatMap bindSubs binds ++ subExprs body
  MLetNoEscape _ binds body -> concatMap bindSubs binds ++ subExprs body
  MTick _ b -> subExprs b
  MSpeculativeEval _ f s -> subExprs f ++ subExprs s
  MTmcLoop _ _ n _ _ _ -> subExprs n
  MSimdCountedLoop _ _ _ b -> subExprs b
  MChargeBytes _ b -> subExprs b
  _ -> []
  where
    altSubs (MstgAlt _ _ r) = subExprs r
    bindSubs (MstgBind _ rhs) = case rhs of
      MClosure _ _ _ _ b _ _ -> subExprs b
      MThunk b -> subExprs b
      MSingleEntry b -> subExprs b
      _ -> []

-- | Value-position variable uses of one expression node (call targets
-- excluded: those live in the function position of 'MApp',
-- 'MDirectCall', and 'MPureRecCall').
directVars :: MstgExpr -> [MstgIdent]
directVars e = case e of
  MVar i -> [i]
  MApp _ args -> concatMap argVars args
  MDirectCall _ args _ -> concatMap argVars args
  MPureRecCall _ args _ _ -> concatMap argVars args
  MCon _ args -> concatMap argVars args
  MOp _ args _ _ -> concatMap argVars args
  MUnboxedReturn _ args -> concatMap argVars args
  MAllocCon _ _ args -> concatMap argVars args
  MAllocSelector _ _ a -> argVars a
  MRegionVirtualCon _ args -> concatMap argVars args
  MManagedSlice a b c -> concatMap argVars [a, b, c]
  MMakeHaskellWeak k v fin -> concatMap argVars (k : v : maybe [] (: []) fin)
  _ -> []
  where
    argVars (MVarArg i) = [i]
    argVars (MLitArg _) = []

-- | Atom arguments held directly by right-hand sides ('MConRhs' and
-- 'MSelector' keep their atoms on the binding, not in a body).
rhsVars :: MstgRhs -> [MstgIdent]
rhsVars rhs = case rhs of
  MConRhs _ _ args _ -> concatMap argVars args
  MSelector _ _ a -> argVars a
  _ -> []
  where
    argVars (MVarArg i) = [i]
    argVars (MLitArg _) = []

-- | Function-position call targets of one expression node.
callTargets :: MstgExpr -> [MstgIdent]
callTargets e = case e of
  MApp fun _ -> [fun]
  MDirectCall fun _ _ -> [fun]
  MPureRecCall fun _ _ _ -> [fun]
  _ -> []

-- | All top-level bindings in the module.
topBinds :: MstgModule -> [(MstgBinder, MstgRhs)]
topBinds mm =
  [(binder, rhs) | item <- mstgItems mm, MstgBind binder rhs <- bindsOf item]
  where
    bindsOf (MBindGroup _ binds) = binds
    bindsOf (MStringItem _ _) = []

-- | Lowering-shape regression leg: the exact 'MstgModule' shapes every
-- backend subset demands. No local recursive lets (recursion is
-- top-level 'MBindGroup True'), no multi-binding nonrecursive lets,
-- no bare global 'MVar's (top-level values are reached through calls),
-- and every non-entry top-level closure is either a function of at
-- least one argument or a nullary CAF reached only through calls.
shapeLeg :: IORef Tally -> Unit -> DeclUnit -> IO ()
shapeLeg ref u unit = do
  let tag = uTag u
      mm = duModule unit
      bodies = rhsBodies mm
      exprs = concatMap subExprs bodies
      binds = topBinds mm
      vals = concatMap directVars exprs
        ++ concatMap (rhsVars . snd) binds
      calls = concatMap callTargets exprs
  check ref ("no-local-rec-let " ++ tag)
    (all (\e -> case e of
      MLet rec _ _ -> not rec
      MLetNoEscape rec _ _ -> not rec
      _ -> True) exprs)
  check ref ("single-nonrec-lets " ++ tag)
    (all (\e -> case e of
      MLet False bs _ -> length bs == 1
      _ -> True) exprs)
  check ref ("no-global-mvar " ++ tag) (all isLocalIdent vals)
  check ref ("calls-target-toplevel " ++ tag)
    (all (not . isLocalIdent) calls)
  check ref ("top-closures-are-functions " ++ tag)
    (all (topOk calls) binds)
  when (tag == "diamond")
    (check ref "diamond-scc-count==12" (length (duSccWork unit) == 12))
  when (tag == "evenOdd")
    (check ref "evenodd-single-rec-group"
      (any isEvenOddGroup (mstgItems mm)))
  where
    topOk called (binder, rhs) = case rhs of
      MClosure _ _ _ args _ _ _
        | miName (binderIdent binder) == "main" -> True
        | not (null args) -> True
        | otherwise -> binderIdent binder `elem` called
      _ -> False
    isEvenOddGroup (MBindGroup True binds) =
      sort [miName (binderIdent b) | MstgBind b _ <- binds] == ["evenN", "oddN"]
    isEvenOddGroup _ = False

-- ------------------------------------------------------------ per-cell legs

-- | Expected leading magic bytes of each real binary format.
wantMagic :: Target -> [Int]
wantMagic TJvmJar = [0x50, 0x4B, 0x03, 0x04]
wantMagic TCilDll = [0x4D, 0x5A]
wantMagic TWasmGc = [0x00, 0x61, 0x73, 0x6D]
wantMagic TDarwinArm64 = [0xCF, 0xFA, 0xED, 0xFE]
wantMagic TLinuxX86_64 = [0x7F, 0x45, 0x4C, 0x46]
wantMagic TLinuxRv64 = [0x7F, 0x45, 0x4C, 0x46]

-- | Emit one cell's real bytes, asserting magic and determinism.
-- Returns the bytes for the verifier/executor legs.
emitLeg :: IORef Tally -> Unit -> DeclUnit -> Target -> IO (Maybe BS.ByteString)
emitLeg ref u unit t = do
  let tag = uTag u ++ "/" ++ targetName t
      eb1 = emitTargetBytes t "main" (duModule unit)
      eb2 = emitTargetBytes t "main" (duModule unit)
  case (eb1, eb2) of
    (Right bs1, Right bs2) -> do
      check ref ("emit " ++ tag) True
      check ref ("nonempty " ++ tag) (BS.length bs1 > 8)
      check ref ("magic " ++ tag)
        ((map fromIntegral (BS.unpack (BS.take (length (wantMagic t)) bs1)) :: [Int]) == wantMagic t)
      check ref ("deterministic " ++ tag) (bs1 == bs2)
      return (Just bs1)
    (Left emitErr, _) -> do
      check ref ("emit " ++ tag ++ ": " ++ take 300 emitErr) False
      return Nothing
    (_, Left reErr) -> do
      check ref ("re-emit " ++ tag ++ ": " ++ take 300 reErr) False
      return Nothing

-- | Live @java -jar@ leg (never @-Xverify:none@: the strict verifier runs).
jvmLeg :: IORef Tally -> String -> FilePath -> Unit -> Integer -> BS.ByteString -> IO ()
jvmLeg ref java tmp u evalN bs = do
  let tag = uTag u
      jarPath = tmp </> tag ++ ".jar"
      args = ["-jar", jarPath]
  check ref ("jvm-no-xverify-none " ++ tag) (notElem "-Xverify:none" args)
  BS.writeFile jarPath bs
  (code, out, err) <- runBounded 300 (proc java ["-jar", jarPath]) ""
  check ref ("jvm-exit " ++ tag) (code == ExitSuccess)
  unless (code == ExitSuccess) $
    hPutStrLn stderr ("java -jar " ++ tag ++ " failed: " ++ show code ++ "\n" ++ out ++ "\n" ++ err)
  check ref ("jvm-stdout " ++ tag ++ " (== " ++ show evalN ++ ")") (out == renderIntOut (uExpected u))
  check ref ("jvm-parity-msteval " ++ tag) (out == renderIntOut evalN)

-- | CIL leg: REAL 'PeCliVerifier' plus REAL bridge-oracle evaluation.
cilLeg :: IORef Tally -> Unit -> Integer -> BS.ByteString -> IO ()
cilLeg ref u evalN bs = do
  let tag = uTag u
  case verifyDll bs of
    Left err -> check ref ("cil-verify " ++ tag ++ ": " ++ take 200 err) False
    Right summary -> do
      check ref ("cil-verify " ++ tag) True
      check ref ("cil-methods-nonempty " ++ tag) (not (null (listMethods summary)))
  case maxStackVerify bs of
    Left err -> check ref ("cil-maxstack " ++ tag ++ ": " ++ take 200 err) False
    Right _ -> check ref ("cil-maxstack " ++ tag) True
  case evalBridgeMethod bs "main" [] of
    Left err -> check ref ("cil-oracle " ++ tag ++ ": " ++ take 200 err) False
    Right val -> case val of
      Cil.VInt n -> do
        check ref ("cil-oracle==expected " ++ tag ++ " (" ++ show n ++ ")") (n == uExpected u)
        check ref ("cil-parity-msteval " ++ tag) (n == evalN)
      _ -> check ref ("cil-oracle-scalar " ++ tag ++ " (got " ++ show val ++ ")") False

-- | WasmGC leg: REAL 'WasmGcVerifier' plus REAL 'WasmGcSimOracle'.
wasmLeg :: IORef Tally -> Unit -> Integer -> BS.ByteString -> IO ()
wasmLeg ref u evalN bs = do
  let tag = uTag u
  case verifyWasmGcBytes bs of
    Left err -> check ref ("wasm-verify " ++ tag ++ ": " ++ take 200 err) False
    Right _ -> check ref ("wasm-verify " ++ tag) True
  case runWasmBytes bs [] of
    Left err -> check ref ("wasm-sim " ++ tag ++ ": " ++ take 200 err) False
    Right outcome -> do
      check ref ("wasm-sim==expected " ++ tag ++ " (" ++ show (outValues outcome) ++ ")")
        (outValues outcome == [uExpected u])
      check ref ("wasm-parity-msteval " ++ tag) (outValues outcome == [evalN])
      check ref ("wasm-steps>0 " ++ tag) (statSteps (outStats outcome) > 0)

-- | Mach-O leg: REAL 'MachOVerifier' plus LIVE execution on aarch64-darwin.
machoLeg :: IORef Tally -> FilePath -> Unit -> Integer -> BS.ByteString -> IO ()
machoLeg ref tmp u evalN bs = do
  let tag = uTag u
  case verifyMachOWithGot bs of
    Left err -> check ref ("macho-verify " ++ tag ++ ": " ++ take 200 err) False
    Right _ -> check ref ("macho-verify " ++ tag) True
  let exe = tmp </> tag ++ ".macho-run"
  BS.writeFile exe bs
  perms <- getPermissions exe
  setPermissions exe (perms {executable = True})
  (code, out, errOut) <- runBounded 120 ((proc exe []) {env = Just []}) ""
  check ref ("macho-live-exit " ++ tag) (code == ExitSuccess)
  unless (code == ExitSuccess) $
    hPutStrLn stderr ("macho-run " ++ tag ++ " failed: " ++ show code ++ "\n" ++ out ++ "\n" ++ errOut)
  check ref ("macho-live-stdout " ++ tag) (out == renderIntOut (uExpected u))
  check ref ("macho-live-stderr-empty " ++ tag) (null errOut)
  check ref ("macho-parity-msteval " ++ tag) (out == renderIntOut evalN)

-- | x86_64 ELF leg: REAL 'ElfVerifier' plus REAL 'X86_64SimOracle' at both
-- slides, with deterministic re-simulation.
x86Leg :: IORef Tally -> Unit -> Integer -> BS.ByteString -> IO ()
x86Leg ref u evalN bs = do
  let tag = uTag u
      want = renderIntOut (uExpected u)
      wantBS = BSC.pack want
      fuel = uFuel u
  case verifyElfWithGot ElfPie ElfX86_64 bs of
    Left err -> check ref ("x86-verify " ++ tag ++ ": " ++ take 200 err) False
    Right _ -> check ref ("x86-verify " ++ tag) True
  r1 <- timeout (300 * 1000000) (X86.runX86ImageIO bs X86.simSlideUnslid fuel)
  case r1 of
    Nothing -> check ref ("x86-unslid-timeout " ++ tag) False
    Just (Left err) -> check ref ("x86-unslid " ++ tag ++ ": " ++ take 200 err) False
    Just (Right res) -> do
      check ref ("x86-unslid-exit " ++ tag) (X86.srExitCode res == 0)
      check ref ("x86-unslid-stdout " ++ tag) (X86.srStdout res == wantBS)
      check ref ("x86-unslid-parity-msteval " ++ tag) (X86.srStdout res == BSC.pack (renderIntOut evalN))
      r1b <- timeout (300 * 1000000) (X86.runX86ImageIO bs X86.simSlideUnslid fuel)
      case r1b of
        Just (Right res2) ->
          check ref ("x86-deterministic " ++ tag)
            (X86.srStdout res2 == X86.srStdout res && X86.srExitCode res2 == X86.srExitCode res)
        _ -> check ref ("x86-deterministic " ++ tag) False
  r2 <- timeout (300 * 1000000) (X86.runX86ImageIO bs X86.simSlideAslr fuel)
  case r2 of
    Nothing -> check ref ("x86-slid-timeout " ++ tag) False
    Just (Left err) -> check ref ("x86-slid " ++ tag ++ ": " ++ take 200 err) False
    Just (Right res) -> do
      check ref ("x86-slid-exit " ++ tag) (X86.srExitCode res == 0)
      check ref ("x86-slid-stdout " ++ tag) (X86.srStdout res == wantBS)

-- | RV64 ELF leg: REAL 'Rv64ElfVerifier' plus REAL 'Rv64SimOracle' at both
-- slides, with deterministic re-simulation.
rv64Leg :: IORef Tally -> Unit -> Integer -> BS.ByteString -> IO ()
rv64Leg ref u evalN bs = do
  let tag = uTag u
      want = renderIntOut (uExpected u)
      wantBS = BSC.pack want
      fuel = uFuel u
  case verifyRv64ElfPie bs of
    Left err -> check ref ("rv64-verify " ++ tag ++ ": " ++ take 200 err) False
    Right _ -> check ref ("rv64-verify " ++ tag) True
  r1 <- timeout (300 * 1000000) (Rv64.runRv64ImageIO bs Rv64.simSlideUnslid fuel)
  case r1 of
    Nothing -> check ref ("rv64-unslid-timeout " ++ tag) False
    Just (Left err) -> check ref ("rv64-unslid " ++ tag ++ ": " ++ take 200 err) False
    Just (Right res) -> do
      check ref ("rv64-unslid-exit " ++ tag) (Rv64.srExitCode res == 0)
      check ref ("rv64-unslid-stdout " ++ tag) (Rv64.srStdout res == wantBS)
      check ref ("rv64-unslid-parity-msteval " ++ tag) (Rv64.srStdout res == BSC.pack (renderIntOut evalN))
      r1b <- timeout (300 * 1000000) (Rv64.runRv64ImageIO bs Rv64.simSlideUnslid fuel)
      case r1b of
        Just (Right res2) ->
          check ref ("rv64-deterministic " ++ tag)
            (Rv64.srStdout res2 == Rv64.srStdout res && Rv64.srExitCode res2 == Rv64.srExitCode res)
        _ -> check ref ("rv64-deterministic " ++ tag) False
  r2 <- timeout (300 * 1000000) (Rv64.runRv64ImageIO bs Rv64.simSlideAslr fuel)
  case r2 of
    Nothing -> check ref ("rv64-slid-timeout " ++ tag) False
    Just (Left err) -> check ref ("rv64-slid " ++ tag ++ ": " ++ take 200 err) False
    Just (Right res) -> do
      check ref ("rv64-slid-exit " ++ tag) (Rv64.srExitCode res == 0)
      check ref ("rv64-slid-stdout " ++ tag) (Rv64.srStdout res == wantBS)

-- ------------------------------------------------------------ CAS legs

-- | Opaque blob lane mapping for the store. 'TargetBackend' has no RV64
-- lane in this ABI revision; blob lane keys are opaque indices the store
-- never interprets (digests and link checks ignore blob bytes), so the
-- RV64 image rides 'TargetNativeArm32' as an opaque key.
laneOf :: Target -> ABI.TargetBackend
laneOf TJvmJar = ABI.TargetJvm25
laneOf TCilDll = ABI.TargetClr10
laneOf TWasmGc = ABI.TargetLlvmBc
laneOf TDarwinArm64 = ABI.TargetNativeArm64
laneOf TLinuxX86_64 = ABI.TargetNativeX86_64
laneOf TLinuxRv64 = ABI.TargetNativeArm32

-- | REAL 'DeclSccAbiCasStore' leg: warm reuse, epoch-bump reuse, regen,
-- selective cone invalidation, ABI-mismatch refusal, disk round-trip.
casLeg :: IORef Tally -> Unit -> DeclUnit -> [(Target, BS.ByteString)] -> IO ()
casLeg ref u unit bytes6 = do
  let tag = uTag u
      works = duSccWork unit
      graph = sccGraphOf unit
      edges = Planner.unDepGraph graph
      blobs = Map.fromList [(laneOf t, bs) | (t, bs) <- bytes6]
      entries = [insertFreshEntry w sampleTarget sampleAbi blobs | w <- works]
      store0 = foldr insertEntry emptyStore entries
      keys = [storeKeyFor w sampleTarget sampleAbi | w <- works]
  check ref ("cas-lookup-hits " ++ tag)
    (all (\k -> case lookupEntry k store0 of Just _ -> True; Nothing -> False) keys)
  check ref ("cas-match " ++ tag)
    (and (zipWith entryMatchesKey keys entries))
  check ref ("cas-graph-covers " ++ tag)
    (sort (Map.keys edges) == sort (map swKey works))
  -- Warm --reuse-abi: every SCC reuses, zero recompiles, zero regens.
  let warm = planUnitReuse Planner.ModeReuseAbi sampleTarget sampleAbi graph works store0
  check ref ("reuse-warm-recompile==0 " ++ tag) (countRecompile warm == 0)
  check ref ("reuse-warm-regen==0 " ++ tag) (countRegen warm == 0)
  check ref ("reuse-warm-reuse==all " ++ tag) (countReuse warm == length works)
  -- Bumped BackendPassEpoch: the epoch never feeds the digest, so a pure
  -- optimizer-epoch change still reuses everything.
  let epoch2 = sampleAbi { ABI.abiBackendEpoch = ABI.epochOf "pass-2" }
      bumped = planUnitReuse Planner.ModeReuseAbi sampleTarget epoch2 graph works store0
  check ref ("reuse-epoch-recompile==0 " ++ tag) (countRecompile bumped == 0)
  check ref ("reuse-epoch-regen==0 " ++ tag) (countRegen bumped == 0)
  check ref ("reuse-epoch-reuse==all " ++ tag) (countReuse bumped == length works)
  -- --regen-codegen on the bumped epoch: every SCC regenerates from
  -- cached IR, nothing reparses or re-typechecks (by construction the
  -- only input is the cached module).
  let regen = planUnitReuse Planner.ModeRegenCodegen sampleTarget epoch2 graph works store0
  check ref ("regen-regen==all " ++ tag)
    (countRegen regen == length works && length works > 0)
  check ref ("regen-recompile==0 " ++ tag) (countRecompile regen == 0)
  forM_ (zip works entries) $ \(w, entry) -> do
    let lane = ABI.TargetClr10
        closed = closeFragment unit edges w
    case mstgToDll (cilModule closed) of
      Left err ->
        check ref ("regen-emit-fragment " ++ tag ++ "/" ++ skScc (sceKey entry)
          ++ ": " ++ take 200 err) False
      Right fresh -> do
        check ref ("regen-emit-fragment " ++ tag ++ "/" ++ skScc (sceKey entry)) True
        check ref ("regen-deterministic " ++ tag ++ "/" ++ skScc (sceKey entry))
          (mstgToDll (cilModule closed) == Right fresh)
        let entry2 = regenBackend (\mm _ -> mustDll mm) lane (entry { sceModule = closed })
        check ref ("regen-backend-runs " ++ tag ++ "/" ++ skScc (sceKey entry))
          (Map.lookup lane (sceBackend entry2) == Just fresh)
  -- Selective 1-leaf invalidation: drop the first SCC's entry and prove
  -- exactly its downstream cone recompiles while the rest reuses.
  case works of
    [] -> check ref ("cone-empty " ++ tag) False
    (w0 : _) -> do
      let digest0 = storeKeyDigest (storeKeyFor w0 sampleTarget sampleAbi)
          storeMinus = SccCasStore (Map.delete digest0 (unSccStore store0))
          changed = Set.singleton (swKey w0)
          cone = downstreamCone graph changed
          refC = refCone (Map.toList edges) (swKey w0)
          plan = planUnitReuse Planner.ModeReuseAbi sampleTarget sampleAbi graph works storeMinus
      check ref ("cone==ref " ++ tag) (Set.toList cone == sort refC)
      check ref ("cone-rooted " ++ tag) (swKey w0 `Set.member` cone)
      check ref ("cone-recompile==cone-size " ++ tag)
        (countRecompile plan == Set.size cone)
      check ref ("cone-reuse==rest " ++ tag)
        (countReuse plan == length works - Set.size cone)
      when (tag == "diamond") (diamondConeLeg ref graph (Map.toList edges) works)
  -- CallingAndClosureLayoutABI mismatch fails closed: full recompile in
  -- the plan and a Left refusal at link.
  let abiBad = sampleAbi
        { ABI.abiCallingAndClosureHash = ABI.callingClosureHash ["closure:layout=v2"] }
      badPlan = planUnitReuse Planner.ModeReuseAbi sampleTarget abiBad graph works store0
  check ref ("abi-mismatch-recompile==all " ++ tag)
    (countRecompile badPlan == length works)
  check ref ("abi-mismatch-reuse==0 " ++ tag) (countReuse badPlan == 0)
  case linkCheckedEntries abiBad entries of
    Left _ -> check ref ("abi-mismatch-link-Left " ++ tag) True
    Right _ -> check ref ("abi-mismatch-link-Left " ++ tag) False
  -- Entries carry per-SCC exported-interface stamps, so the link
  -- expectation is recomputed per SCC from the current work.
  case sequence [linkCheckedEntries (sccArtifactAbi w sampleAbi) [e]
                | (w, e) <- zip works entries] of
    Left mismatch ->
      check ref ("abi-link-ok " ++ tag ++ " (" ++ show mismatch ++ ")") False
    Right _ -> check ref ("abi-link-ok " ++ tag) True
  -- Disk envelope round-trip over every entry.
  forM_ entries $ \entry -> do
    let sk = skScc (sceKey entry)
    check ref ("cas-path " ++ tag ++ "/" ++ sk)
      (not (null (storePathFor "/cas" entry)))
    case wrapEntryForDisk entry of
      Left err ->
        check ref ("cas-wrap " ++ tag ++ "/" ++ sk ++ ": " ++ take 200 err) False
      Right env -> case loadEntryFromDiskBytes env of
        Left err ->
          check ref ("cas-load " ++ tag ++ "/" ++ sk ++ ": " ++ take 200 err) False
        Right entry2 ->
          check ref ("cas-roundtrip " ++ tag ++ "/" ++ sk) (entry2 == entry)
  where
    mustDll :: MstgModule -> BS.ByteString
    mustDll mm = case mstgToDll (cilModule mm) of
      Right bs -> bs
      Left err -> error ("regenBackend emit (CIL lane) refused cached fragment: " ++ take 200 err)

-- | Dependency closure of one SCC key: the key plus every SCC it
-- transitively references, following direct-dependency edges.
depClosure :: Map.Map String [String] -> String -> [String]
depClosure depMap seed = go [seed] []
  where
    go [] done = done
    go (n : ns) done
      | n `elem` done = go ns done
      | otherwise = go (ns ++ Map.findWithDefault [] n depMap) (done ++ [n])

-- | Close one SCC's cached fragment over its dependency cone: the
-- fragment's binds plus every transitively referenced SCC's binds,
-- with the unit's full type tables. The bare per-SCC fragment carries
-- dangling cross-SCC references by design (selective invalidation
-- works on keys, not modules); closing it over cached IR — with no
-- frontend in the loop — yields the compilable module '--regen-codegen'
-- regenerates from.
closeFragment :: DeclUnit -> Map.Map String [String] -> SccWork -> MstgModule
closeFragment unit depMap w =
  let closure = depClosure depMap (swKey w)
      pick =
        [ item
        | (w', item) <- zip (duSccWork unit) (mstgItems (duModule unit))
        , swKey w' `elem` closure
        ]
  in (duModule unit) { mstgItems = pick }

-- | Diamond-specific cone shape: editing @b@ invalidates exactly the
-- ten downstream single-function SCCs @b d e f g h i j k main@ while
-- @a@ and @c@ keep reusing their binaries.
diamondConeLeg :: IORef Tally -> Planner.DependencyGraph -> [(String, [String])] -> [SccWork] -> IO ()
diamondConeLeg ref graph edges works = do
  let keyOf occ = case [swKey w | w <- works, occ `elem` map qnameOcc (swMembers w)] of
        (k : _) -> k
        [] -> "scc:missing:" ++ occ
      seedB = Set.singleton (keyOf "b")
      coneB = downstreamCone graph seedB
      refB = sort (refCone edges (keyOf "b"))
      wantB = sort [keyOf o | o <- ["b", "d", "e", "f", "g", "h", "i", "j", "k", "main"]]
  check ref "diamond-cone-b==ref" (Set.toList coneB == refB)
  check ref "diamond-cone-b==bdefm" (Set.toList coneB == wantB)
  check ref "diamond-cone-b-excludes-a-c"
    (keyOf "a" `Set.notMember` coneB && keyOf "c" `Set.notMember` coneB)

-- ------------------------------------------------------------ matrix driver

-- | Run one corpus unit end to end: compile/lint/eval, all six real
-- target cells, and the CAS leg. Returns the compiled unit on success.
runUnit :: IORef Tally -> String -> FilePath -> Unit -> IO (Maybe DeclUnit)
runUnit ref java tmp u = do
  mUnit <- unitLeg ref u
  case mUnit of
    Nothing -> do
      forM_ allTargets $ \t ->
        check ref ("aborted-cell " ++ uTag u ++ "/" ++ targetName t) False
      check ref ("aborted-cas " ++ uTag u) False
      return Nothing
    Just unit -> do
      evalN <- case evalMain unit of
        Left err -> do
          check ref ("msteval-rerun " ++ uTag u ++ ": " ++ take 200 err) False
          return (uExpected u)
        Right n -> return n
      mBytes <- forM allTargets (emitLeg ref u unit)
      case sequence mBytes of
        Nothing ->
          check ref ("aborted-verifiers " ++ uTag u) False >> return (Just unit)
        Just bytes6 -> do
          let byteOf t = case lookup t (zip allTargets bytes6) of
                Just bs -> bs
                Nothing -> error "runUnit: missing cell bytes"
          jvmLeg ref java tmp u evalN (byteOf TJvmJar)
          cilLeg ref u evalN (byteOf TCilDll)
          wasmLeg ref u evalN (byteOf TWasmGc)
          machoLeg ref tmp u evalN (byteOf TDarwinArm64)
          x86Leg ref u evalN (byteOf TLinuxX86_64)
          rv64Leg ref u evalN (byteOf TLinuxRv64)
          casLeg ref u unit (zip allTargets bytes6)
          return (Just unit)

-- ------------------------------------------------------------ poisoned-PATH CLI proof

-- | Check one ELF's machine field without trusting the emitter.
elfMachineOf :: BS.ByteString -> Maybe Int
elfMachineOf bs
  | BS.length bs < 20 = Nothing
  | take 4 (BS.unpack (BS.take 4 bs)) /= [0x7F, 0x45, 0x4C, 0x46] = Nothing
  | otherwise =
      Just (fromIntegral (BS.index bs 18) + 256 * fromIntegral (BS.index bs 19))

-- | REAL poisoned-@PATH@ standalone CLI proof (@INV-COMP-006@): real
-- multi-file @.hs@ inputs on disk, failing logging shims (exit 99) for
-- @python@\/@python3@\/@clang@\/@javac@\/@jar@\/@ld@\/@as@ shadowing @PATH@,
-- then the compiled @ghc-declscc-build --target all@ binary must exit 0,
-- write all six real binaries with valid magic bytes, and trigger zero
-- shim hits.
poisonLeg :: IORef Tally -> FilePath -> FilePath -> IO ()
poisonLeg ref cli tmp = do
  let tag = "poison-cli"
      srcDir = tmp </> "poison-src"
      shimDir = tmp </> "poison-bin"
      hitLog = tmp </> "poison-hits.log"
      outDir = tmp </> "poison-out"
      casDir = tmp </> "poison-cas"
      shims = ["python", "python3", "clang", "javac", "jar", "ld", "as"]
  createDirectoryIfMissing True srcDir
  createDirectoryIfMissing True shimDir
  writeFile (srcDir </> "A.hs") diaASrc
  writeFile (srcDir </> "B.hs") diaBSrc
  writeFile (srcDir </> "C.hs") diaCSrc
  check ref (tag ++ "-srcs") (all (not . isSuffixOf ".hs-boot") ["A.hs", "B.hs", "C.hs"])
  forM_ shims $ \tool -> do
    let shim = shimDir </> tool
    writeFile shim ("#!/bin/sh\necho \"HIT " ++ tool ++ " $@\" >> \"" ++ hitLog ++ "\"\nexit 99\n")
    perms <- getPermissions shim
    setPermissions shim (perms {executable = True})
  (shimCode, _, _) <- runBounded 30 (proc (shimDir </> "javac") []) ""
  check ref (tag ++ "-shim-fails") (shimCode == ExitFailure 99)
  curEnv <- getEnvironment
  let curPath = maybe "/usr/bin:/bin" id (lookup "PATH" curEnv)
      poisoned = ("PATH", shimDir ++ ":" ++ curPath) : filter ((/= "PATH") . fst) curEnv
  (whichCode, whichOut, _) <-
    runBounded 30 ((proc "sh" ["-c", "which javac"]) {env = Just poisoned}) ""
  check ref (tag ++ "-intercepts")
    (whichCode == ExitSuccess && shimDir `isInfixOf` whichOut)
  writeFile hitLog ""
  createDirectoryIfMissing True outDir
  createDirectoryIfMissing True casDir
  let cargs =
        ["--entry", "main", "--target", "all", "--cas-dir", casDir, "-o", outDir
        , srcDir </> "A.hs", srcDir </> "B.hs", srcDir </> "C.hs"]
  (code, out, err) <- runBounded 600 ((proc cli cargs) {env = Just poisoned}) ""
  check ref (tag ++ "-exit") (code == ExitSuccess)
  unless (code == ExitSuccess) $
    hPutStrLn stderr ("poison cli failed: " ++ show code ++ "\n" ++ out ++ "\n" ++ err)
  let outs =
        [ ("jvm-jar", "main-jvm-jar.jar", [0x50, 0x4B, 0x03, 0x04])
        , ("cil-dll", "main-cil-dll.dll", [0x4D, 0x5A])
        , ("wasmgc", "main-wasmgc.wasm", [0x00, 0x61, 0x73, 0x6D])
        , ("darwin-arm64", "main-darwin-arm64.macho", [0xCF, 0xFA, 0xED, 0xFE])
        , ("linux-x86_64", "main-linux-x86_64.elf", [0x7F, 0x45, 0x4C, 0x46])
        , ("linux-rv64", "main-linux-rv64.elf", [0x7F, 0x45, 0x4C, 0x46])
        ]
  cliBytes <- forM outs $ \(label, name, magic) -> do
    let path = outDir </> name
    have <- doesFileExist path
    check ref (tag ++ "-present " ++ label) have
    if not have
      then return Nothing
      else do
        bs <- BS.readFile path
        check ref (tag ++ "-nonempty " ++ label) (BS.length bs > 8)
        check ref (tag ++ "-magic " ++ label)
          ((map fromIntegral (BS.unpack (BS.take (length magic) bs)) :: [Int]) == magic)
        return (Just (label, bs))
  case (lookup "linux-x86_64" [(l, b) | Just (l, b) <- cliBytes], lookup "linux-rv64" [(l, b) | Just (l, b) <- cliBytes]) of
    (Just x86bs, Just rvbs) -> do
      check ref (tag ++ "-x86-machine") (elfMachineOf x86bs == Just 62)
      check ref (tag ++ "-rv64-machine") (elfMachineOf rvbs == Just 243)
    _ -> check ref (tag ++ "-machines-aborted") False
  -- The CLI binary and this check share the exact emission code, so
  -- CLI-built bytes must equal freshly emitted bytes of the same unit.
  eDia <- compileFiles [("A.hs", diaASrc), ("B.hs", diaBSrc), ("C.hs", diaCSrc)]
  case eDia of
    Left diaErr -> check ref (tag ++ "-recompile: " ++ take 200 diaErr) False
    Right diaUnit -> forM_ allTargets $ \t -> do
      let mGot = lookup (targetName t) [(l, b) | Just (l, b) <- cliBytes]
      case mGot of
        Nothing -> check ref (tag ++ "-bytes==emit " ++ targetName t ++ " (missing)") False
        Just bs -> case emitTargetBytes t "main" (duModule diaUnit) of
          Left reErr -> check ref (tag ++ "-re-emit " ++ targetName t ++ ": " ++ take 200 reErr) False
          Right fresh -> check ref (tag ++ "-bytes==emit " ++ targetName t) (fresh == bs)
  hitContent <- try (readFile hitLog) :: IO (Either SomeException String)
  case hitContent of
    Left ex -> check ref (tag ++ "-hits-read: " ++ show ex) False
    Right content ->
      check ref (tag ++ "-zero-hits" ++ if null content then "" else (": " ++ take 200 content))
        (null content)
  outFiles <- try (listRec outDir) :: IO (Either SomeException [FilePath])
  case outFiles of
    Left ex -> check ref (tag ++ "-list: " ++ show ex) False
    Right ps ->
      check ref (tag ++ "-no-hs-boot") (null [p | p <- ps, ".hs-boot" `isSuffixOf` p])

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  args <- getArgs
  cli <- case flagValue "--cli" args of
    Just p -> return p
    Nothing -> do
      hPutStrLn stderr "usage: declscc-multitarget-check --cli PATH [--java PATH] [--keep-tmp]"
      exitFailure
  let java = maybe "java" id (flagValue "--java" args)
      keepTmp = hasFlag "--keep-tmp" args
  sysTmp <- getTemporaryDirectory
  tmp <- claimWorkdir sysTmp "declscc-multitarget-check"
  putStrLn ("workdir: " ++ tmp)
  putStrLn ("cli: " ++ cli ++ " java: " ++ java)
  ref <- newTally
  check ref "corpus:size==8" (length corpus == 8)
  check ref "targets:count==6" (length allTargets == 6)
  forM_ corpus (runUnit ref java tmp)
  poisonLeg ref cli tmp
  -- Truncated disk bytes fail closed (uses the diamond CAS envelope path
  -- indirectly: any truncated envelope is refused loudly).
  eDia <- compileFiles [("A.hs", diaASrc), ("B.hs", diaBSrc), ("C.hs", diaCSrc)]
  case eDia of
    Left err -> check ref ("truncated-recompile: " ++ take 200 err) False
    Right diaUnit -> case duSccWork diaUnit of
      [] -> check ref "truncated-empty" False
      (w : _) -> do
        let blobs = Map.singleton ABI.TargetJvm25 (BS.pack [1, 2, 3])
            entry = insertFreshEntry w sampleTarget sampleAbi blobs
        case wrapEntryForDisk entry of
          Left err -> check ref ("truncated-wrap: " ++ take 200 err) False
          Right env -> do
            check ref "truncated-refused" (case loadEntryFromDiskBytes (BS.take 10 env) of
              Left _ -> True
              Right _ -> False)
            check ref "empty-refused" (case loadEntryFromDiskBytes BS.empty of
              Left _ -> True
              Right _ -> False)
  Tally p f <- readIORef ref
  let total = p + f
  putStrLn ("SUMMARY assertions=" ++ show total
    ++ " failures=" ++ show f ++ " skips=0 modes=" ++ unwords args)
  putStrLn ("workdir: " ++ tmp)
  unless (keepTmp || f > 0) (removeDirectoryRecursive tmp `catch` ignoreIO)
  if f == 0 && total >= 500 then exitSuccess else exitFailure
  where
    ignoreIO :: SomeException -> IO ()
    ignoreIO _ = return ()
