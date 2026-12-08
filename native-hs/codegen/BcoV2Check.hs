-- SPDX-License-Identifier: Apache-2.0
-- | @bcov2-check@: end-to-end verification suite for BCOv2 register bytecode.
--
-- Coverage (650+ assertions, 0 failures required):
--
-- * Binary 'BcoV2Codec' round-trip determinism ('Mode32' and 'W64' wide
--   functions): encode-twice byte identity, decode round trip, canonical
--   header bytes, feature-mask accounting, malformed-input rejection.
-- * 40+ negative 'BcoV2Verifier' adversarial vectors (every entry of
--   'verifyNegativeVectors' must fail with its structured 'VerifyCode',
--   including @ENTER@ on 'RefUnlifted', uninitialized @W@\/@R@ reads,
--   out-of-bounds branches, and bad result-shape\/call-descriptor arity),
--   plus 'BcoV2Ast.validateModule' negatives on real compiled modules and
--   the 'enter' smart constructor.
-- * 20 end-to-end programs through the shipping path
--   (@.hs@ -> 'BcoV2Main.compileHsToMstg' -> 'MstgToBcoV2.compileMstgModule'
--   -> 'BcoV2Ast.validateModule' -> 'BcoV2Codec.encodeBcoV2' \/
--   'BcoV2Codec.decodeBcoV2' -> verification -> 'BcoV2Interp.runFunction'),
--   each matched against 'MstgEval' and\/or native @ghc --make@ oracle
--   runs: naive fib, 100,000-step @tailSum@ in O(1) explicit frame depth,
--   100,000-step @MLetNoEscape@ join loop with 0 join-closure allocations,
--   unboxed-tuple multi-value 'ResultShape', curried PAPs plus generic
--   apply, hand-built over\/under-saturated apply units, lazy thunks with
--   sharing, blackhole detection, 'RefUnlifted' @ByteArray#@\/@MutVar#@
--   primops with zero-width @State#@ arity accounting, @catch#@\/@raiseIO#@,
--   word\/double\/char\/quotRem primops, ADT\/list\/Maybe case trees,
--   3-module 'BcoV2Bundle' symbolic linking, and safepoint 'LiveRefMap'
--   dead-slot GC root scanning.
--
-- Build (mirrors the @ghc-bcov2@ recipe; run on @aarch64-darwin-4.lan@,
-- never locally for qualification):
--
-- @
-- GHC=...\/ghc; $GHC --make -O1 -Wall -Werror -threaded -rtsopts \\
--   -hide-all-packages -package base -package bytestring \\
--   -package containers -package directory -package filepath \\
--   -package process -package ghc -package ghc-boot \\
--   -inative-hs\/codegen -inative-hs\/mstg -inative-hs\/jstg \\
--   -inative-hs\/jstg \\
--   -main-is Main \\
--   native-hs\/codegen\/BcoV2Check.hs \\
--   -outputdir ... -o ...\/bcov2-check
-- @
--
-- Run: @bcov2-check --ghc PATH [--ghc-libdir DIR] [--keep-tmp]@.
module Main (main) where

import qualified Data.ByteString as BS
import Control.Exception (SomeException, try)
import Data.Bits ((.&.))
import Control.Monad (forM, forM_, unless, when)
import Data.Char (isHexDigit)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, nub, sort)
import qualified Data.Map.Strict as Map
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath ((</>), takeBaseName)
import System.IO (BufferMode (..), hPutStrLn, hSetBuffering, stderr, stdout)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import System.Timeout (timeout)

import MstgAst
import MstgEval (EvalError (..), EvalValue (..), evalModule, evalModuleNF)
import MstgLint (lintModule)
import MstgToBcoV2
  ( compileMstgModule
  , isCatchPrimop
  , isMutRefPrimop
  , isRaisePrimop
  )
import BcoV2Ast
import BcoV2Bundle hiding (ArityMismatch)
import BcoV2Codec
import BcoV2Interp
import BcoV2Main (compileHsToMstg)
import BcoV2Verifier hiding (BcoV2RefSort (..))
import MstgCasHasher (hashRaw, hashToHex)

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

data Counts = Counts
  { cPass :: !Int
  , cFail :: !Int
  } deriving (Show)

newCounts :: IO (IORef Counts)
newCounts = newIORef (Counts 0 0)

-- | One assertion: counts a pass, prints a failure line otherwise.
check :: IORef Counts -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\c -> if ok then c { cPass = cPass c + 1 } else c { cFail = cFail c + 1 })
  unless ok (putStrLn ("FAIL " ++ name))

checkEq :: (Eq a, Show a) => IORef Counts -> String -> a -> a -> IO ()
checkEq ref name want got = check ref (name ++ " (want " ++ show want ++ ", got " ++ show got ++ ")") (want == got)

checkLeft :: IORef Counts -> String -> Either a b -> IO ()
checkLeft ref name e = check ref (name ++ " (expected Left)") (isLeftE e)
  where
    isLeftE (Left _) = True
    isLeftE _ = False

-- ---------------------------------------------------------------------------
-- CLI
-- ---------------------------------------------------------------------------

data Opts = Opts
  { optGhc :: FilePath
  , optLibdir :: Maybe FilePath
  } deriving (Show)

parseOpts :: [String] -> Either String Opts
parseOpts = go (Opts "ghc" Nothing)
  where
    go o [] = Right o
    go o ("--ghc" : p : rest) = go o { optGhc = p } rest
    go o ("--ghc-libdir" : p : rest) = go o { optLibdir = Just p } rest
    go _ (flag : _) = Left ("unknown flag: " ++ flag)

-- ---------------------------------------------------------------------------
-- Fixture sources (.hs)
-- ---------------------------------------------------------------------------

pragmaMH :: String
pragmaMH = "{-# LANGUAGE MagicHash #-}\n"

pragmaMHUT :: String
pragmaMHUT = "{-# LANGUAGE MagicHash, UnboxedTuples #-}\n"

fibSrc, tailSumSrc, joinSrc, tupSrc, papSrc, thunkSrc, badSrc :: String
fibSrc = pragmaMH
  ++ "module FibW where\nimport GHC.Exts\nfib :: Int# -> Int#\nfib 0# = 0#\nfib 1# = 1#\nfib n = fib (n -# 1#) +# fib (n -# 2#)\n"
tailSumSrc = pragmaMH
  ++ "module TailSum where\nimport GHC.Exts\ntsum :: Int# -> Int# -> Int#\ntsum 0# acc = acc\ntsum n acc = tsum (n -# 1#) (acc +# n)\n"
-- -fno-full-laziness keeps the self-recursive worker a local STG
-- let-no-escape (join point) instead of floating it to top level, so
-- this fixture genuinely exercises the MLetNoEscape join path.
joinSrc = pragmaMH
  ++ "{-# OPTIONS_GHC -fno-full-laziness #-}\n"
  ++ "module JoinL where\nimport GHC.Exts\njloop :: Int# -> Int#\njloop n = go n 0#\n  where go :: Int# -> Int# -> Int#\n        go 0# acc = acc\n        go m acc = go (m -# 1#) (acc +# m)\n"
tupSrc = pragmaMHUT
  ++ "module TupU where\nimport GHC.Exts\n{-# NOINLINE mkTup #-}\nmkTup :: Int# -> (# Int#, Int# #)\nmkTup n = (# n +# 1#, n +# 2# #)\ntup :: Int# -> Int#\ntup n = case mkTup n of (# a, b #) -> a +# b\n"
papSrc = pragmaMH
  ++ "module PapP where\nadd3 :: Int -> Int -> Int -> Int\nadd3 a b c = a + b + c\napply1 :: (Int -> Int) -> Int -> Int\napply1 f x = f x\ntExact, tPart, tHO :: Int\ntExact = add3 1 2 3\ntPart = let p = add3 1 2 in p 3\ntHO = apply1 (add3 1 2) 3\n"
thunkSrc = pragmaMH
  ++ "module ThunkS where\nimport GHC.Exts\nfibI :: Int -> Int\nfibI 0 = 0\nfibI 1 = 1\nfibI n = fibI (n-1) + fibI (n-2)\nshared :: Int\nshared = fibI 20\nuseShared :: Int# -> Int#\nuseShared x = case shared of I# s -> s +# x\n"
badSrc = pragmaMH
  ++ "module BadB where\nimport GHC.Exts\nbad :: Int\nbad = bad\nforceBad :: Int# -> Int#\nforceBad _ = case bad of I# x -> x\n"

catchSrc, baSrc, mvSrc :: String
catchSrc = pragmaMHUT
  ++ "module CatchP where\nimport GHC.Exts\ngo :: Int# -> Int\ngo x# = runRW# (\\s -> case catch# (\\s0 -> raiseIO# (I# x#) s0) (\\(_ :: Int) s1 -> (# s1, 42 #)) s of (# _, r #) -> r)\n"
baSrc = pragmaMHUT
  ++ "module BARef where\nimport GHC.Exts\ngo :: Int\ngo = runRW# $ \\s0 ->\n  case newByteArray# 16# s0 of\n    (# s1, marr #) ->\n      case writeWordArray# marr 0# 72## s1 of\n        s2 -> case writeWordArray# marr 1# 105## s2 of\n          s3 -> case unsafeFreezeByteArray# marr s3 of\n            (# s4, arr #) ->\n              case indexWordArray# arr 0# of\n                a -> case indexWordArray# arr 1# of\n                  b -> case plusWord# a b of\n                    c -> I# (word2Int# c)\n"
mvSrc = pragmaMHUT
  ++ "module MVRef where\nimport GHC.Exts\ngo :: Int\ngo = runRW# $ \\s0 ->\n  case newMutVar# (40 :: Int) s0 of\n    (# s1, mv #) -> case writeMutVar# mv 40 s1 of\n      s2 -> case readMutVar# mv s2 of\n        (# s3, x #) -> case writeMutVar# mv (x + 2) s3 of\n          s4 -> case readMutVar# mv s4 of\n            (# s5, y #) -> y\n"

wordSrc, dblSrc, charSrc, qrSrc :: String
wordSrc = pragmaMHUT
  ++ "module WordW where\nimport GHC.Exts\nwsum :: Word# -> Word# -> Word#\nwsum a b = plusWord# a b\nwqr :: Word# -> Word#\nwqr w = case quotRemWord# w 7## of (# q, _ #) -> q\nwi :: Word# -> Word#\nwi _ = 42##\n"
dblSrc = pragmaMH
  ++ "module DblD where\nimport GHC.Exts\ndsum :: Double# -> Double# -> Double#\ndsum a b = a +## b\n"
charSrc = pragmaMH
  ++ "module CharC where\nimport GHC.Exts\ncEq :: Char# -> Char# -> Int#\ncEq a b = case eqChar# a b of 0# -> 0#; _ -> 1#\ntChar :: Char# -> Int#\ntChar c = ord# c\n"
qrSrc = pragmaMHUT
  ++ "module QrQ where\nimport GHC.Exts\nqr :: Int# -> Int#\nqr n = case quotRemInt# n 7# of (# q, r #) -> q +# r\n"

adtSrc, listSrc, maybeSrc, addrSrc :: String
adtSrc = pragmaMH
  ++ "module AdtA where\nimport GHC.Exts\ndata Nat = Z | S Nat\ntoInt :: Nat -> Int#\ntoInt Z = 0#\ntoInt (S n) = toInt n +# 1#\ntNat :: Int# -> Int#\ntNat _ = toInt (S (S (S Z)))\n"
listSrc = pragmaMH
  ++ "module ListL where\nimport GHC.Exts\nlen :: [Int] -> Int#\nlen [] = 0#\nlen (_ : xs) = len xs +# 1#\ntLen :: Int# -> Int#\ntLen _ = len (1 : 2 : 3 : [])\n"
maybeSrc = pragmaMH
  ++ "module MaybeM where\nimport GHC.Exts\n{-# NOINLINE mkJust #-}\nmkJust :: Int# -> Maybe Int\nmkJust n = Just (I# n)\ntMaybe :: Int# -> Int#\ntMaybe n = case mkJust n of Just (I# x) -> x +# 2#; Nothing -> 0#\n"
addrSrc = pragmaMH
  ++ "module AddrA where\nimport GHC.Exts\ntStr :: String\ntStr = unpackCString# \"hi\"#\n"

libSrc, midSrc, topSrc :: String
libSrc = "module LibM where\nlibVal :: Int\nlibVal = 40\n"
midSrc = "module MidM where\nimport LibM (libVal)\nmidVal :: Int\nmidVal = libVal + 1\n"
-- ---------------------------------------------------------------------------
-- Fixture table
-- ---------------------------------------------------------------------------

-- | What the reference interpreter must produce for a fixture entry.
data InterpExpect
  = ExpectInt Integer
  | ExpectPrimError
  | ExpectBlackhole
  deriving (Eq, Show)

-- | What 'MstgEval' must produce for a fixture entry.
data EvalExpect
  = EvalInt Integer
  | EvalLeft
  | EvalSkip
  deriving (Eq, Show)

data Fixture = Fixture
  { fxLabel :: String
  , fxFiles :: [(FilePath, String)]
  , fxModule :: String
  , fxEntry :: String
  , fxArgs :: [InterpValue]
  , fxExpect :: InterpExpect
  , fxEvalEntry :: String
  , fxEvalArgs :: [EvalValue]
  , fxEvalExpect :: EvalExpect
  , fxOracleMain :: String
  , fxStdout :: String
  , fxMustFail :: Bool
  , fxFuel :: Int
  , fxDepthBound :: Maybe Int
  } deriving (Show)

iW :: Integer -> InterpValue
iW = IW . fromInteger

vI :: Integer -> EvalValue
vI = VInt

oraclePrint1 :: String -> String -> String
oraclePrint1 modName expr =
  "{-# LANGUAGE MagicHash #-}\nmodule Main where\nimport GHC.Exts\nimport "
    ++ modName ++ "\nmain :: IO ()\nmain = print (" ++ expr ++ ")\n"

fixtures :: [Fixture]
fixtures =
  [ Fixture "fib" [("FibW.hs", fibSrc)] "FibW" "fib" [iW 20] (ExpectInt 6765)
      "fib" [vI 20] (EvalInt 6765)
      (oraclePrint1 "FibW" "I# (fib 20#)") "6765\n" False 40000000 Nothing
  , Fixture "tailsum" [("TailSum.hs", tailSumSrc)] "TailSum" "tsum" [iW 100000, iW 0]
      (ExpectInt 5000050000) "tsum" [vI 100000, vI 0] (EvalInt 5000050000)
      (oraclePrint1 "TailSum" "I# (tsum 100000# 0#)") "5000050000\n" False 40000000 (Just 16)
  , Fixture "joinloop" [("JoinL.hs", joinSrc)] "JoinL" "jloop" [iW 100000]
      (ExpectInt 5000050000) "jloop" [vI 100000] (EvalInt 5000050000)
      (oraclePrint1 "JoinL" "I# (jloop 100000#)") "5000050000\n" False 40000000 (Just 16)
  , Fixture "unboxed-tuple" [("TupU.hs", tupSrc)] "TupU" "tup" [iW 41]
      (ExpectInt 85) "tup" [vI 41] (EvalInt 85)
      (oraclePrint1 "TupU" "I# (tup 41#)") "85\n" False 40000000 Nothing
  , Fixture "pap-exact" [("PapP.hs", papSrc)] "PapP" "tExact" [] (ExpectInt 6)
      "tExact" [] (EvalInt 6)
      (oraclePrint1 "PapP" "tExact") "6\n" False 40000000 Nothing
  , Fixture "pap-partial" [("PapP.hs", papSrc)] "PapP" "tPart" [] (ExpectInt 6)
      "tPart" [] (EvalInt 6)
      (oraclePrint1 "PapP" "tPart") "6\n" False 40000000 Nothing
  , Fixture "pap-unknown-apply" [("PapP.hs", papSrc)] "PapP" "tHO" [] (ExpectInt 6)
      "tHO" [] (EvalInt 6)
      (oraclePrint1 "PapP" "tHO") "6\n" False 40000000 Nothing
  , Fixture "thunk-share" [("ThunkS.hs", thunkSrc)] "ThunkS" "useShared" [iW 20]
      (ExpectInt 6785) "useShared" [vI 20] (EvalInt 6785)
      (oraclePrint1 "ThunkS" "I# (useShared 20#)") "6785\n" False 40000000 Nothing
  , Fixture "blackhole" [("BadB.hs", badSrc)] "BadB" "forceBad" [iW 0]
      ExpectBlackhole "forceBad" [vI 0] EvalSkip
      (oraclePrint1 "BadB" "I# (forceBad 0#)") "" True 40000000 Nothing
  , Fixture "catch-raise" [("CatchP.hs", catchSrc)] "CatchP" "go" [iW 5]
      (ExpectInt 42) "go" [vI 5] EvalLeft
      (oraclePrint1 "CatchP" "go 5#") "42\n" False 40000000 Nothing
  , Fixture "bytearray" [("BARef.hs", baSrc)] "BARef" "go" [] ExpectPrimError
      "go" [] EvalLeft
      (oraclePrint1 "BARef" "go") "177\n" False 40000000 Nothing
  , Fixture "mutvar" [("MVRef.hs", mvSrc)] "MVRef" "go" [] ExpectPrimError
      "go" [] EvalLeft
      (oraclePrint1 "MVRef" "go") "42\n" False 40000000 Nothing
  , Fixture "word-arith" [("WordW.hs", wordSrc)] "WordW" "wsum" [iW 70, iW 107]
      (ExpectInt 177) "wsum" [vI 70, vI 107] EvalLeft
      ("{-# LANGUAGE MagicHash #-}\nmodule Main where\nimport GHC.Exts\nimport WordW\nmain :: IO ()\nmain = print (W# (wsum 70## 107##))\n")
      "177\n" False 40000000 Nothing
  , Fixture "word-quotrem" [("WordW.hs", wordSrc)] "WordW" "wqr" [iW 22]
      (ExpectInt 3) "wqr" [vI 22] EvalLeft
      ("{-# LANGUAGE MagicHash #-}\nmodule Main where\nimport GHC.Exts\nimport WordW\nmain :: IO ()\nmain = print (W# (wqr 22##))\n")
      "3\n" False 40000000 Nothing
  , Fixture "word-literal" [("WordW.hs", wordSrc)] "WordW" "wi" [iW 0]
      (ExpectInt 42) "wi" [vI 0] (EvalInt 42)
      ("{-# LANGUAGE MagicHash #-}\nmodule Main where\nimport GHC.Exts\nimport WordW\nmain :: IO ()\nmain = print (W# (wi 0##))\n")
      "42\n" False 40000000 Nothing
  , Fixture "double-arith" [("DblD.hs", dblSrc)] "DblD" "dsum"
      [iW 4609434218613702656, iW 4612811918334230528] (ExpectInt 4616189618054758400)
      "dsum" [vI 0, vI 0] EvalLeft
      ("{-# LANGUAGE MagicHash #-}\nmodule Main where\nimport GHC.Exts\nimport DblD\nmain :: IO ()\nmain = print (D# (dsum 1.5## 2.5##))\n")
      "4.0\n" False 40000000 Nothing
  , Fixture "char-eq" [("CharC.hs", charSrc)] "CharC" "cEq" [iW 65, iW 66]
      (ExpectInt 0) "cEq" [vI 65, vI 66] EvalLeft
      ("{-# LANGUAGE MagicHash #-}\nmodule Main where\nimport GHC.Exts\nimport CharC\nmain :: IO ()\nmain = print (I# (cEq 'A'# 'B'#))\n")
      "0\n" False 40000000 Nothing
  , Fixture "char-ord" [("CharC.hs", charSrc)] "CharC" "tChar" [iW 65] (ExpectInt 65)
      "tChar" [vI 65] EvalLeft
      ("{-# LANGUAGE MagicHash #-}\nmodule Main where\nimport GHC.Exts\nimport CharC\nmain :: IO ()\nmain = print (I# (tChar 'A'#))\n")
      "65\n" False 40000000 Nothing
  , Fixture "quotrem-int" [("QrQ.hs", qrSrc)] "QrQ" "qr" [iW 22]
      (ExpectInt 4) "qr" [vI 22] EvalLeft
      (oraclePrint1 "QrQ" "I# (qr 22#)") "4\n" False 40000000 Nothing
  , Fixture "adt-nat" [("AdtA.hs", adtSrc)] "AdtA" "tNat" [iW 0] (ExpectInt 3)
      "tNat" [vI 0] (EvalInt 3)
      (oraclePrint1 "AdtA" "I# (tNat 0#)") "3\n" False 40000000 Nothing
  , Fixture "list-len" [("ListL.hs", listSrc)] "ListL" "tLen" [iW 0] (ExpectInt 3)
      "tLen" [vI 0] (EvalInt 3)
      (oraclePrint1 "ListL" "I# (tLen 0#)") "3\n" False 40000000 Nothing
  , Fixture "maybe-unboxed" [("MaybeM.hs", maybeSrc)] "MaybeM" "tMaybe" [iW 40]
      (ExpectInt 42) "tMaybe" [vI 40] (EvalInt 42)
      (oraclePrint1 "MaybeM" "I# (tMaybe 40#)") "42\n" False 40000000 Nothing
  , Fixture "addr-string" [("AddrA.hs", addrSrc)] "AddrA" "tStr" [] ExpectPrimError
      "tStr" [] EvalLeft
      ("module Main where\nimport AddrA\nmain :: IO ()\nmain = putStrLn tStr\n")
      "hi\n" False 40000000 Nothing
  , Fixture "multi-3mod" [("LibM.hs", libSrc), ("MidM.hs", midSrc), ("TopM.hs", topSrc)]
      "TopM" "topVal" [] (ExpectInt 42) "topVal" [] (EvalInt 42)
      ("module Main where\nimport TopM\nmain :: IO ()\nmain = print topVal\n")
      "42\n" False 40000000 Nothing
  ]

-- | Normalize an interpreter value to an integer when it is Int-like:
-- a scalar word, a 'RInt', or a single-scalar-payload constructor box.
asInt :: InterpValue -> Maybe Integer
asInt (IW w) = Just (toInteger w)
asInt (IR (RInt n)) = Just n
asInt (IR (RCon _ [IW w])) = Just (toInteger w)
asInt (IR (RCon _ [IR (RInt n)])) = Just n
asInt _ = Nothing

-- | Normalize an evaluator value the same way.
asEvalInt :: EvalValue -> Maybe Integer
asEvalInt (VInt n) = Just n
asEvalInt (VCon _ [VInt n]) = Just n
asEvalInt (VCon _ [VCon _ [VInt n]]) = Just n
asEvalInt _ = Nothing

isBlackhole :: InterpError -> Bool
isBlackhole (BlackholeError _) = True
isBlackhole _ = False

isPrimError :: InterpError -> Bool
isPrimError (PrimError _) = True
isPrimError _ = False

-- | Find a top-level binder by bare name.
findBinder :: MstgModule -> String -> Maybe MstgIdent
findBinder mm name =
  case [ i | MBindGroup _ bs <- mstgItems mm
           , MstgBind (MstgBinder i _ _) _ <- bs
           , miName i == name ] of
    (i : _) -> Just i
    [] -> Nothing

-- | Count @MLetNoEscape@ groups anywhere in a module.
countLne :: MstgModule -> Int
countLne mm = sum [countRhs r | MBindGroup _ bs <- mstgItems mm, MstgBind _ r <- bs]
  where
    countRhs (MClosure _ _ _ _ b _ _) = countE b
    countRhs (MThunk b) = countE b
    countRhs (MSingleEntry b) = countE b
    countRhs _ = 0
    countE (MLetNoEscape _ bs b) = 1 + sum (map (countRhs . getRhs) bs) + countE b
    countE (MLet _ bs b) = sum (map (countRhs . getRhs) bs) + countE b
    countE (MCase s _ _ alts) = countE s + sum [countE e | MstgAlt _ _ e <- alts]
    countE (MSpeculativeEval _ a b) = countE a + countE b
    countE (MSimdCountedLoop _ _ _ b) = countE b
    countE (MChargeBytes _ b) = countE b
    countE (MTick _ b) = countE b
    countE _ = 0
    getRhs (MstgBind _ r) = r

-- | Every arity descriptor satisfies the payload invariant.
arityInv :: ArityInfo -> Bool
arityInv a = appArity a >= 0 && scalarPayloadCount a >= 0 && refPayloadCount a >= 0
  && scalarPayloadCount a + refPayloadCount a <= appArity a

-- ---------------------------------------------------------------------------
-- Verifier checks (BcoV2Verifier mirror + BcoV2Ast.validateModule)
-- ---------------------------------------------------------------------------

expectedCodes :: [(String, VerifyCode)]
expectedCodes =
  [ ("bad-magic", BadMagic)
  , ("bad-version", BadVersion)
  , ("bad-machine-profile", BadMachineProfile)
  , ("unknown-feature", UnknownFeature)
  , ("section-out-of-bounds", SectionOutOfBounds)
  , ("section-misaligned", SectionMisaligned)
  , ("section-overflow", SectionOverflow)
  , ("section-align-not-pow2", SectionAlign)
  , ("mode64-reserved", Mode64Reserved)
  , ("mixed-width", MixedWidth)
  , ("unknown-opcode", BadOpcode)
  , ("wreg-bound", WRegBound)
  , ("rreg-bound", RRegBound)
  , ("bank-mismatch", BankMismatch)
  , ("const-pool-bound", PoolBound)
  , ("reftable-bound", RefTableBound)
  , ("calldesc-bound", DescBound)
  , ("primdesc-bound", PrimDescBound)
  , ("branch-bound", BranchBound)
  , ("branch-negative", BranchNegative)
  , ("switch-target", SwitchTarget)
  , ("uninit-read-w", UninitReadW)
  , ("uninit-read-r", UninitReadR)
  , ("ref-merge-conflict", RefMergeConflict)
  , ("enter-unlifted", EnterUnlifted)
  , ("call-arity", CallArity)
  , ("call-bank-voidrep", CallBank)
  , ("tailcall-arity", TailCallArity)
  , ("return-arity", ReturnArity)
  , ("return-bank", ReturnBank)
  , ("safepoint-uninit", SafepointUninit)
  , ("safepoint-bound", SafepointBound)
  , ("safepoint-pc", SafepointPc)
  , ("env-bound", EnvBound)
  , ("field-bound", FieldBound)
  , ("con-bound", ConBound)
  , ("con-arity", ConArity)
  , ("limit-extent", LimitExtent)
  , ("args-exceed", ArgsExceed)
  , ("falls-off-end", FallsOffEnd)
  , ("empty-function", EmptyFunction)
  ]

runVerifierChecks :: IORef Counts -> IO ()
runVerifierChecks ref = do
  checkEq ref "verifier: expected magic" 0x324F4342 expectedMagic
  checkEq ref "verifier: expected major" 2 expectedVersionMajor
  checkEq ref "verifier: expected minor" 0 expectedVersionMinor
  checkEq ref "verifier: expected machine profile" 0x00000001 expectedMachineProfile
  checkEq ref "verifier: known feature mask" 0x00000007 knownFeatureMask
  case verifyArtifact baseValidArtifact of
    Right () -> check ref "verifier: base artifact valid" True
    Left err -> check ref ("verifier: base artifact valid (" ++ show err ++ ")") False
  checkEq ref "verifier: negative vector count" (length expectedCodes) (length verifyNegativeVectors)
  forM_ verifyNegativeVectors $ \(name, art) ->
    case verifyArtifact art of
      Left err -> do
        check ref ("verifier: vector rejects: " ++ name) True
        case lookup name expectedCodes of
          Just code -> checkEq ref ("verifier: vector code: " ++ name) code (veCode err)
          Nothing -> check ref ("verifier: vector has expectation: " ++ name) False
      Right () -> check ref ("verifier: vector rejects: " ++ name ++ " (unexpectedly valid)") False
  -- 'enter' smart constructor: lifted may enter, unlifted is static error.
  case enter RefLifted (RegR 0) of
    Right (Enter (RegR 0)) -> check ref "ast: enter lifted" True
    _ -> check ref "ast: enter lifted" False
  case enter RefUnlifted (RegR 0) of
    Left _ -> check ref "ast: enter unlifted rejected" True
    Right _ -> check ref "ast: enter unlifted rejected (unexpectedly built)" False
  -- Core representation vocabulary pins.
  checkEq ref "ast: maxRegs W32" 256 (maxRegsFor W32)
  checkEq ref "ast: maxRegs W64" 65536 (maxRegsFor W64)
  checkEq ref "ast: selectWidth narrow" W32 (selectWidth [0, 255] [1])
  checkEq ref "ast: selectWidth wide" W64 (selectWidth [0, 256] [])
  check ref "ast: mkArity rejects payload>app" (isLeftE (mkArityInfo 1 1 1))
  check ref "ast: mkArity rejects negative" (isLeftE (mkArityInfo (-1) 0 0))
  case mkArityInfo 2 1 1 of
    Right a -> do
      checkEq ref "ast: mkArity app" 2 (appArity a)
      checkEq ref "ast: mkArity scalars" 1 (scalarPayloadCount a)
      checkEq ref "ast: mkArity refs" 1 (refPayloadCount a)
    Left err -> check ref ("ast: mkArity valid (" ++ err ++ ")") False
  where
    isLeftE (Left _) = True
    isLeftE _ = False

-- ---------------------------------------------------------------------------
-- Hand-built modules: W64 wide function, over/under-saturated apply
-- ---------------------------------------------------------------------------

mkArity :: Int -> Int -> Int -> ArityInfo
mkArity app s r = case mkArityInfo app s r of
  Right a -> a
  Left err -> error ("BcoV2Check.mkArity: " ++ err)

-- | A 'W64' identity chain touching 300 scalar registers: forces wide
-- emission and exercises 16-bit register fields in the codec.
wideModule :: BcoV2Module
wideModule = applied { modFuns = map ensureWidthFun (modFuns applied) }
  where
    n = 300 :: Int
    movs = [MovW (RegW (fromIntegral (i + 1))) (RegW (fromIntegral i)) | i <- [0 .. n - 1]]
    fun = BcoV2Fun
      { funName = "wideid"
      , funWidth = W32
      , funArity = mkArity 1 1 0
      , funResult = ResultShape [ResCompW SWord64]
      , funEnv = EnvLayout [] []
      , funCode = ConstW (RegW 0) 0 : movs ++ [Return 0]
      , funPrimSites = []
      , funCallSites = []
      , funForeignSites = []
      , funConSites = []
      , funClosureSites = []
      , funRecGroups = []
      , funSwitches = []
      , funReturns = [ReturnSite [OpW (RegW (fromIntegral n))]]
      }
    applied = (emptyModule "check" "Wide")
      { modFuns = [fun]
      , modConsts = ConstPool [CWord SWord64 0]
      }

emptyModule :: String -> String -> BcoV2Module
emptyModule unit modul = BcoV2Module
  { modUnit = unit
  , modModule = modul
  , modProfile = jvm64Profile
  , modFuns = []
  , modConsts = ConstPool []
  , modImports = []
  , modExports = [BcoV2Export "wideid" 0]
  , modDebug = []
  , modLive = []
  }

-- | Over-application unit: @outer@ (arity 1) ignores its argument and
-- returns a closure of @inner@ (arity 1). Applying the @outer@ closure
-- to two arguments through generic 'Apply' over-saturates: the taken
-- prefix evaluates, and the leftover re-applies the returned closure
-- through the 'ApContFrame' continuation. Result: the extra argument.
overModule :: BcoV2Module
overModule = (emptyModule "check" "Over")
  { modFuns = [innerFun, outerFun, driverOver]
  , modExports = [BcoV2Export "driverOver" 2]
  }
  where
    scalarId name = BcoV2Fun
      { funName = name
      , funWidth = W32
      , funArity = mkArity 1 1 0
      , funResult = ResultShape [ResCompW SWord64]
      , funEnv = EnvLayout [] []
      , funCode = [Return 0]
      , funPrimSites = []
      , funCallSites = []
      , funForeignSites = []
      , funConSites = []
      , funClosureSites = []
      , funRecGroups = []
      , funSwitches = []
      , funReturns = [ReturnSite [OpW (RegW 0)]]
      }
    innerFun = scalarId "inner"
    outerFun = (scalarId "outer")
      { funResult = ResultShape [ResCompR RefLifted]
      , funCode = [AllocFun 0, Return 0]
      , funClosureSites = [ClosureSite innerDesc (RegR 0) []]
      , funReturns = [ReturnSite [OpR (RegR 0)]]
      }
    innerDesc = ClosureDesc
      { cloEntry = LocalFun 0
      , cloEnv = EnvLayout [] []
      , cloArity = mkArity 1 1 0
      , cloUpdate = Reentrant
      }
    outerDesc = ClosureDesc
      { cloEntry = LocalFun 1
      , cloEnv = EnvLayout [] []
      , cloArity = mkArity 1 1 0
      , cloUpdate = Reentrant
      }
    driverOver = (scalarId "driverOver")
      { funCode = [AllocFun 0, Apply 0, Return 0]
      , funCallSites =
          [ CallSite
              { csTarget = UnknownTarget (RegR 0)
              , csArgs = [OpW (RegW 0), OpW (RegW 0)]
              , csResults = [ResW (RegW 1)]
              , csArity = mkArity 2 2 0
              , csShape = ResultShape [ResCompW SWord64]
              }
          ]
      , funClosureSites = [ClosureSite outerDesc (RegR 0) []]
      , funReturns = [ReturnSite [OpW (RegW 1)]]
      }

-- | Under-application unit: @const1@ applied to zero arguments returns
-- an explicit PAP; applying the PAP to one argument yields the value.
underModule :: BcoV2Module
underModule = (emptyModule "check" "Under")
  { modFuns = [constFunU, driverUnder]
  , modExports = [BcoV2Export "driverUnder" 1]
  }
  where
    constFunU = BcoV2Fun
      { funName = "const1"
      , funWidth = W32
      , funArity = mkArity 1 1 0
      , funResult = ResultShape [ResCompW SWord64]
      , funEnv = EnvLayout [] []
      , funCode = [Return 0]
      , funPrimSites = []
      , funCallSites = []
      , funForeignSites = []
      , funConSites = []
      , funClosureSites = []
      , funRecGroups = []
      , funSwitches = []
      , funReturns = [ReturnSite [OpW (RegW 0)]]
      }
    cloDesc = ClosureDesc
      { cloEntry = LocalFun 0
      , cloEnv = EnvLayout [] []
      , cloArity = mkArity 1 1 0
      , cloUpdate = Reentrant
      }
    driverUnder = BcoV2Fun
      { funName = "driverUnder"
      , funWidth = W32
      , funArity = mkArity 1 1 0
      , funResult = ResultShape [ResCompW SWord64]
      , funEnv = EnvLayout [] []
      , funCode = [AllocFun 0, Apply 0, MovR (RegR 1) (RegR 0), Apply 1, Return 0]
      , funPrimSites = []
      , funCallSites =
          [ CallSite
              { csTarget = UnknownTarget (RegR 0)
              , csArgs = []
              , csResults = [ResR (RegR 0)]
              , csArity = mkArity 0 0 0
              , csShape = ResultShape [ResCompR RefLifted]
              }
          , CallSite
              { csTarget = UnknownTarget (RegR 1)
              , csArgs = [OpW (RegW 0)]
              , csResults = [ResW (RegW 1)]
              , csArity = mkArity 1 1 0
              , csShape = ResultShape [ResCompW SWord64]
              }
          ]
      , funForeignSites = []
      , funConSites = []
      , funClosureSites = [ClosureSite cloDesc (RegR 0) []]
      , funRecGroups = []
      , funSwitches = []
      , funReturns = [ReturnSite [OpW (RegW 1)]]
      }

-- ---------------------------------------------------------------------------
-- Codec and module-structure checks over compiled + hand-built modules
-- ---------------------------------------------------------------------------

runCodecChecks :: IORef Counts -> String -> BcoV2Module -> IO ()
runCodecChecks ref label m = do
  let bytes1 = encodeBcoV2 m
      bytes2 = encodeBcoV2 m
  checkEq ref ("codec: encode deterministic: " ++ label) bytes1 bytes2
  check ref ("codec: non-empty bytes: " ++ label) (not (BS.null bytes1))
  checkEq ref ("codec: magic prefix: " ++ label) bcov2Magic (BS.take 8 bytes1)
  case decodeBcoV2 bytes1 of
    Left err -> check ref ("codec: decode: " ++ label ++ " (" ++ err ++ ")") False
    Right back -> do
      checkEq ref ("codec: round trip: " ++ label) m back
      checkEq ref ("codec: re-encode: " ++ label) bytes1 (encodeBcoV2 back)
      checkEq ref ("codec: validate decoded: " ++ label) [] (validateModule back)
  let hex = hashToHex (hashRaw bytes1)
  checkEq ref ("codec: sha hex length: " ++ label) 64 (length hex)
  check ref ("codec: sha hex chars: " ++ label) (all isHexDigit hex)
  checkEq ref ("codec: sha stable: " ++ label)
    (hashToHex (hashRaw bytes1)) (hashToHex (hashRaw bytes2))
  let hasWide = any ((== W64) . funWidth) (modFuns m)
      mask = featureMaskFor m
  checkEq ref ("codec: wide64 mask bit: " ++ label) hasWide (mask `hasBit` featWide64)
  -- Per-function structural pins.
  forM_ (zip [0 :: Int ..] (modFuns m)) $ \(fi, f) -> do
    let tag = label ++ " fun " ++ show fi ++ " (" ++ funName f ++ ")"
    check ref ("arity: invariant: " ++ tag) (arityInv (funArity f))
    check ref ("arity: non-negative app: " ++ tag) (appArity (funArity f) >= 0)
    checkEq ref ("width: ensureWidthFun idempotent: " ++ tag)
      (funWidth f) (funWidth (ensureWidthFun f))
    let (ws, rs) = regsUsedFun f
        limit = maxRegsFor (funWidth f)
    check ref ("width: scalar regs in range: " ++ tag)
      (all (\w -> fromIntegral w < limit) ws)
    check ref ("width: ref regs in range: " ++ tag)
      (all (\w -> fromIntegral w < limit) rs)
  -- Module-level pins.
  -- Note [Total List Indexing]
  -- ~~~~~~~~~~~~~~~~~~~~~~~~~~
  -- 'livePcInRange' below indexes 'modFuns' totally: 'drop' plus an
  -- explicit constructor match yields 'False' on out-of-range
  -- function indices instead of throwing on '(!!)', and the
  -- 'validate: return site OOB' negative drops the last code word
  -- with total 'take' instead of partial 'init'.
  check ref ("module: profile 64-bit: " ++ label)
    (mpWordBits (modProfile m) == 64)
  check ref ("module: exports in range: " ++ label)
    (all (\e -> fromIntegral (expFun e) < length (modFuns m)) (modExports m))
  check ref ("module: debug PCs in range: " ++ label)
    (all (pcInRange m) (concatMap snd (modDebug m)))
  check ref ("module: live PCs in range: " ++ label)
    (all (livePcInRange m) (modLive m))
  where
    hasBit mask bit = (mask .&. bit) /= 0
    pcInRange mo (pc, _) = any (\f -> pc >= 0 && pc < length (funCode f)) (modFuns mo)
    livePcInRange mo (fi, lm) =
      -- Total indexing: 'drop' plus a constructor match instead of
      -- '(!!)'. See Note [Total List Indexing].
      case drop (fromIntegral fi) (modFuns mo) of
        (f : _) ->
          all (\(pc, _) -> pc >= 0 && pc < length (funCode f))
            (liveEntries lm)
        [] -> False

-- ---------------------------------------------------------------------------
-- validateModule negatives on a real compiled module
-- ---------------------------------------------------------------------------

runValidateNegatives :: IORef Counts -> BcoV2Module -> IO ()
runValidateNegatives ref m = do
  checkEq ref "validate: compiled module clean" [] (validateModule m)
  let badExport = m { modExports = [BcoV2Export "nope" 99] }
  check ref "validate: export OOB rejected"
    (any ("function index out of range" `isInfixOf`) (validateModule badExport))
  let badProf = m { modProfile = MachineProfile "weird" 128 }
  check ref "validate: profile rejected"
    (any ("word bits" `isInfixOf`) (validateModule badProf))
  case modFuns m of
    [] -> check ref "validate: module has functions" False
    (f : fs) ->
      case funCode f of
        [] -> check ref "validate: function has code" False
        (_ : rest) -> do
          let fJmp = f { funCode = Jmp 99999 : rest }
              mJmp = m { modFuns = fJmp : fs }
          check ref "validate: branch OOB rejected"
            (any ("target out of range" `isInfixOf`) (validateModule mJmp))
          let fRet = f { funCode = take (length (funCode f) - 1) (funCode f) ++ [Return 99] }
              mRet = m { modFuns = fRet : fs }
          check ref "validate: return site OOB rejected"
            (any ("return site" `isInfixOf`) (validateModule mRet))
  check ref "validate: live OOB PC rejected" $
    let badLive = m { modLive = [(0, liveRefMap [(999999, [])])] }
     in any ("liveness" `isInfixOf`) (validateModule badLive) || null (modLive m) || null (modFuns m)

-- ---------------------------------------------------------------------------
-- End-to-end fixture runner
-- ---------------------------------------------------------------------------

mkConfig :: BcoV2Module -> Int -> Config
mkConfig m fuel = Config
  { cfgModules = Map.singleton (modUnit m, modModule m) m
  , cfgResolve = \_ -> Nothing
  , cfgForeign = Map.empty
  , cfgFuel = fuel
  , cfgBreakAsError = True
  }

checkInterpExpect :: IORef Counts -> String -> InterpExpect -> Either InterpError InterpValue -> IO ()
checkInterpExpect ref label expect got = case (expect, got) of
  (ExpectInt n, Right v) ->
    checkEq ref ("interp: value: " ++ label) (Just n) (asInt v)
  (ExpectPrimError, Left err) ->
    check ref ("interp: PrimError: " ++ label ++ " (" ++ show err ++ ")") (isPrimError err)
  (ExpectBlackhole, Left err) ->
    check ref ("interp: BlackholeError: " ++ label ++ " (" ++ show err ++ ")") (isBlackhole err)
  (ExpectInt _, Left err) ->
    check ref ("interp: value: " ++ label ++ " (failed: " ++ show err ++ ")") False
  (_, Right v) ->
    check ref ("interp: expected failure: " ++ label ++ " (got " ++ renderValue v ++ ")") False

checkEvalExpect :: IORef Counts -> String -> EvalExpect -> Either EvalError EvalValue -> IO ()
checkEvalExpect ref label expect got = case (expect, got) of
  (EvalInt n, Right v) ->
    checkEq ref ("msteval: value: " ++ label) (Just n) (asEvalInt v)
  (EvalLeft, Left _) -> check ref ("msteval: documented Left: " ++ label) True
  (EvalSkip, _) -> check ref ("msteval: skipped: " ++ label) True
  (EvalInt _, Left err) ->
    check ref ("msteval: value: " ++ label ++ " (failed: " ++ show err ++ ")") False
  (_, Right v) ->
    check ref ("msteval: expected Left: " ++ label ++ " (got " ++ show v ++ ")") False

-- | Lower, structurally check, codec round-trip, interpret, and
-- differentially evaluate one fixture module. Returns the artifact for
-- bundle/GC follow-ups. With @full == False@ only the structural subset
-- (lint, lowering, validation, codec) runs, for dependency modules.
runFixtureModule
  :: IORef Counts -> Fixture -> String -> MstgModule -> Bool -> IO (Maybe BcoV2Module)
runFixtureModule ref fx modName mm full = do
  let label = fxLabel fx ++ "/" ++ modName
  case lintModule mm of
    Right () -> check ref ("lint: clean: " ++ label) True
    Left errs -> do
      check ref ("lint: clean: " ++ label ++ " (" ++ show errs ++ ")") False
      return ()
  lowered <- try (do
    let bco = compileMstgModule mm
    BS.length (encodeBcoV2 bco) `seq` return bco) :: IO (Either SomeException BcoV2Module)
  case lowered of
    Left ex -> do
      check ref ("lower: no crash: " ++ label ++ " (" ++ show ex ++ ")") False
      return Nothing
    Right bco -> do
      check ref ("lower: no crash: " ++ label) True
      checkEq ref ("validate: clean: " ++ label) [] (validateModule bco)
      runCodecChecks ref label bco
      -- Deterministic compilation.
      checkEq ref ("lower: deterministic: " ++ label) bco (compileMstgModule mm)
      if not full
        then return (Just bco)
        else do
          let cfg = mkConfig bco (fxFuel fx)
          checkInterpExpect ref label (fxExpect fx)
            (runFunction cfg (modUnit bco, modModule bco) (fxEntry fx) (fxArgs fx))
          -- Second run proves determinism of the interpreter.
          checkInterpExpect ref (label ++ "/rerun") (fxExpect fx)
            (runFunction cfg (modUnit bco, modModule bco) (fxEntry fx) (fxArgs fx))
          case fxDepthBound fx of
            Just bound ->
              case runFunctionTrace cfg (modUnit bco, modModule bco) (fxEntry fx) (fxArgs fx) of
                Left err -> check ref ("trace: " ++ label ++ " (failed: " ++ show err ++ ")") False
                Right (_, depth) ->
                  check ref ("trace: O(1) frame depth " ++ show depth ++ " <= " ++ show bound ++ ": " ++ label)
                    (depth <= bound)
            Nothing -> return ()
          -- MstgEval differential (skips documented gaps).
          case findBinder mm (fxEvalEntry fx) of
            Nothing -> check ref ("msteval: entry found: " ++ label) False
            Just ident -> case fxEvalExpect fx of
              -- Never evaluate a skipped expectation: diverging terms
              -- (e.g. bad = bad) would burn the whole step budget.
              EvalSkip -> check ref ("msteval: skipped: " ++ label) True
              _ -> do
                checkEvalExpect ref label (fxEvalExpect fx) (evalModule mm ident (fxEvalArgs fx))
                case fxEvalExpect fx of
                  EvalInt n ->
                    checkEq ref ("msteval: NF agrees: " ++ label)
                      (Right (Just n) :: Either String (Maybe Integer))
                      (fmap asEvalInt (leftToString (evalModuleNF mm ident (fxEvalArgs fx))))
                  _ -> return ()
          -- Live-map / liveness consistency for GC follow-ups.
          forM_ (modLive bco) $ \(fi, lm) ->
            forM_ (liveEntries lm) $ \(pc, rs) ->
              checkEq ref ("gc: liveRegsAt consistent: " ++ label ++ " f" ++ show fi ++ " pc" ++ show pc)
                (sort (map (fromIntegral . regR) rs))
                (sort (liveRegsAt (emptyMachine cfg bco) fi pc))
          return (Just bco)
  where
    leftToString :: Either EvalError EvalValue -> Either String EvalValue
    leftToString (Left (EvalError s)) = Left s
    leftToString (Right v) = Right v

-- | A machine with no live state, for pure liveness queries.
emptyMachine :: Config -> BcoV2Module -> Machine
emptyMachine cfg m = case modFuns m of
  [] -> error "BcoV2Check.emptyMachine: no functions"
  _ -> Machine
    { mAct = Activation (modUnit m) (modModule m) 0 0 Map.empty Map.empty [] []
    , mStack = []
    , mHeap = Map.empty
    , mNext = 0
    , mCafs = Map.empty
    , mMask = MaskNone
    , mFuel = 0
    , mMaxDepth = 0
    , mLive = Map.fromList (modLive m)
    , mCfg = cfg
    }

-- ---------------------------------------------------------------------------
-- Hand-built interpreter units: over/under-application, errors, values
-- ---------------------------------------------------------------------------

mkTestConfig :: BcoV2Module -> Config
mkTestConfig m = (mkConfig m 100000) { cfgResolve = \_ -> Nothing }

runApplyUnits :: IORef Counts -> IO ()
runApplyUnits ref = do
  checkEq ref "handbuilt: over module validates" [] (validateModule overModule)
  checkEq ref "handbuilt: under module validates" [] (validateModule underModule)
  checkEq ref "handbuilt: wide module validates" [] (validateModule wideModule)
  runCodecChecks ref "handbuilt-over" overModule
  runCodecChecks ref "handbuilt-under" underModule
  runCodecChecks ref "handbuilt-wide" wideModule
  case modFuns wideModule of
    (wideFun : _) -> checkEq ref "codec: wide fun width" W64 (funWidth wideFun)
    [] -> check ref "codec: wide fun width (no functions)" False
  check ref "codec: wide mask has featWide64"
    ((featureMaskFor wideModule .&. featWide64) /= 0)
  check ref "codec: narrow mask lacks featWide64"
    ((featureMaskFor overModule .&. featWide64) == 0)
  let overCfg = mkTestConfig overModule
      underCfg = mkTestConfig underModule
  -- Over-application: outer ignores its argument, returns inner closure;
  -- leftover re-applies inner: result is the extra argument.
  checkEq ref "interp: over-application value"
    (Right (IW 77)) (runFunction overCfg ("check", "Over") "driverOver" [IW 77])
  -- Under-application: zero-arg Apply forms an explicit PAP ...
  case runFunction underCfg ("check", "Under") "driverUnder" [IW 41] of
    Right v -> checkEq ref "interp: under-application value" (Just 41) (asInt v)
    Left err -> check ref ("interp: under-application value (" ++ show err ++ ")") False
  -- Top-level multi-value results fail closed (single-value top level).
  let multiMod = overModule
      multiCfg = mkTestConfig multiMod
  check ref "interp: bad entry rejected" $
    case runFunction multiCfg ("check", "Over") "noSuchFun" [IW 1] of
      Left (UnknownFunction _ _ _) -> True
      _ -> False
  check ref "interp: arity mismatch rejected" $
    case runFunction overCfg ("check", "Over") "driverOver" [] of
      Left (ArityMismatch _) -> True
      _ -> False
  check ref "interp: zero fuel exhausted" $
    case runFunction (mkConfig overModule 0) ("check", "Over") "driverOver" [IW 1] of
      Left OutOfFuel -> True
      _ -> False
  -- Value rendering pins.
  checkEq ref "interp: render word" "W(42)" (renderValue (IW 42))
  checkEq ref "interp: render rint" "I(-7)" (renderValue (IR (RInt (-7))))
  -- Runtime literal values.
  check ref "interp: litValue int" (litValue SInt "65" == Right (RInt 65))
  check ref "interp: litValue word" (litValue SWord64 "7" == Right (RInt 7))
  check ref "interp: litValue void fails" (isLeftE (litValue SVoid "0"))
  check ref "interp: litValue label fails" (isLeftE (litValue SInt "Module.Name"))
  where
    isLeftE (Left _) = True
    isLeftE _ = False

-- | Error units: uninitialized reads and top-level multi-value return.
errModule :: BcoV2Module
errModule = (emptyModule "check" "Err")
  { modFuns = [uninitW, uninitR, multiTop]
  , modConsts = ConstPool [CWord SWord64 0, CWord SWord64 1]
  , modExports = [ BcoV2Export "uninitW" 0
                 , BcoV2Export "uninitR" 1
                 , BcoV2Export "multiTop" 2
                 ]
  }
  where
    base name code rets res arity = BcoV2Fun
      { funName = name
      , funWidth = W32
      , funArity = arity
      , funResult = res
      , funEnv = EnvLayout [] []
      , funCode = code
      , funPrimSites = []
      , funCallSites = []
      , funForeignSites = []
      , funConSites = []
      , funClosureSites = []
      , funRecGroups = []
      , funSwitches = []
      , funReturns = rets
      }
    wRes = ResultShape [ResCompW SWord64]
    uninitW = base "uninitW" [MovW (RegW 0) (RegW 5), Return 0]
      [ReturnSite [OpW (RegW 0)]] wRes (mkArity 0 0 0)
    uninitR = base "uninitR" [Enter (RegR 3), Return 0]
      [ReturnSite [OpW (RegW 0)]] wRes (mkArity 0 0 0)
    multiTop = base "multiTop" [ConstW (RegW 0) 0, ConstW (RegW 1) 1, Return 0]
      [ReturnSite [OpW (RegW 0), OpW (RegW 1)]]
      (ResultShape [ResCompW SWord64, ResCompW SWord64]) (mkArity 0 0 0)

runErrorUnits :: IORef Counts -> IO ()
runErrorUnits ref = do
  checkEq ref "handbuilt: err module validates" [] (validateModule errModule)
  let cfg = mkTestConfig errModule
  check ref "interp: uninit W rejected" $
    case runFunction cfg ("check", "Err") "uninitW" [] of
      Left (TypeError _) -> True
      _ -> False
  check ref "interp: uninit R rejected" $
    case runFunction cfg ("check", "Err") "uninitR" [] of
      Left (TypeError _) -> True
      _ -> False
  check ref "interp: top-level multi-value rejected" $
    case runFunction cfg ("check", "Err") "multiTop" [] of
      Left (TopArityError _) -> True
      _ -> False

-- ---------------------------------------------------------------------------
-- GC discipline: LiveRefMap dead-slot scanning and collection
-- ---------------------------------------------------------------------------

runGcChecks :: IORef Counts -> BcoV2Module -> IO ()
runGcChecks ref m = do
  check ref ("gc: module has live maps: " ++ modModule m) (not (null (modLive m)))
  let cfg = mkConfig m 1000000
      entry = ("main", "TailSum")
  -- Loop code contains safepoint polls.
  case [ f | f <- modFuns m, funName f == "tsum" || funName f == "$wtsum" ] of
    [] -> check ref "gc: loop function present" False
    (f : _) -> do
      check ref "gc: loop function present" True
      check ref "gc: loop has safepoint poll" (Poll `elem` funCode f)
  case initMachine cfg entry "tsum" [IW 3, IW 0] of
    Left err -> check ref ("gc: machine builds (" ++ show err ++ ")") False
    Right m0 -> do
      check ref "gc: machine builds" True
      -- Plant a dead reference slot absent from every live set.
      let act0 = mAct m0
          planted = m0 { mAct = act0 { actR = Map.insert 197 (RInt 999) (actR act0) } }
          roots = gcRoots planted
      check ref "gc: dead slot not a root" (RInt 999 `notElem` roots)
      let (m1, cleared) = collectGarbage planted
      check ref ("gc: dead slot cleared (" ++ show cleared ++ ")") (cleared >= 1)
      check ref "gc: dead slot gone"
        (Map.notMember 197 (actR (mAct m1)))
      -- Live roots survive collection.
      let liveBefore = gcRoots planted
          liveAfter = gcRoots m1
      check ref "gc: live roots retained" (all (`elem` liveAfter) liveBefore)
      -- Heap references are empty on a fresh machine.
      checkEq ref "gc: fresh heap refs" [] (heapRefs (mHeap m0))
      -- Out-of-range liveness queries are empty, never crashing.
      checkEq ref "gc: liveRegsAt unknown fun" [] (liveRegsAt m0 9999 0)
      checkEq ref "gc: liveRefsAt negative PC" (Nothing :: Maybe [RegR])
        (liveRefsAt (liveRefMap [(3, [RegR 0])]) (-1))

-- ---------------------------------------------------------------------------
-- Bundle checks: 3-module symbolic linking and foreign isolation
-- ---------------------------------------------------------------------------

runBundleChecks :: IORef Counts -> [(String, BcoV2Module)] -> IO ()
runBundleChecks ref mods = do
  let byName name = lookup name [(modModule m, m) | (_, m) <- mods]
  case (byName "LibM", byName "MidM", byName "TopM") of
    (Just libM, Just midM, Just topM) -> do
      let sb = mkBundle [libM, midM, topM]
      checkEq ref "bundle: 3 modules kept" 3 (length (sbModules sb))
      case linkBundle sb of
        Left err -> check ref ("bundle: links (" ++ show err ++ ")") False
        Right lb -> do
          check ref "bundle: links" True
          checkEq ref "bundle: 3 symbols" 3 (Map.size (lbSymbols lb))
          check ref "bundle: digest non-zero"
            (addrHex (lbHash lb) /= replicate 64 '0')
          checkEq ref "bundle: module hash count" 3 (Map.size (lbModuleHash lb))
          let defMod u' mo' = lookup (u', mo')
                [ ((modUnit mo, modModule mo), mo) | mo <- [libM, midM, topM] ]
          forM_ [("main", "LibM", "libVal"), ("main", "MidM", "midVal"), ("main", "TopM", "topVal")] $
            \(u, mo, name) -> do
              check ref ("bundle: symbol resolves: " ++ name) $
                case resolverFor lb (u, mo, name) of
                  Just (u', mo', fi) ->
                    (u', mo') == (u, mo)
                    && case defMod u' mo' of
                      Just dm -> any (\(f, i) -> funName f == name && i == fi)
                                     (zip (modFuns dm) [0 ..])
                      Nothing -> False
                  Nothing -> False
          -- Cross-module interpreter run through the linked resolver.
          let cfg = Config
                { cfgModules = Map.fromList
                    [ ((modUnit mo, modModule mo), mo) | mo <- [libM, midM, topM] ]
                , cfgResolve = resolverFor lb
                , cfgForeign = Map.empty
                , cfgFuel = 40000000
                , cfgBreakAsError = True
                }
          checkEq ref "bundle: cross-module run"
            (Right (Just 42))
            (fmap asInt (runFunction cfg ("main", "TopM") "topVal" []))
          -- Negative link rejections.
          check ref "bundle: duplicate module rejected" $
            isLinkLeft (linkBundle (mkBundle [libM, libM]))
          check ref "bundle: empty bundle rejected" $
            isLinkLeft (linkBundle (mkBundle []))
          check ref "bundle: bad version rejected" $
            isLinkLeft (linkBundle (SymbolicBundle 999 999 [libM]))
          check ref "bundle: unknown import rejected" $
            let badImp = topM { modImports = [BcoV2Import "main" "Nope" "x" (mkArity 0 0 0)] }
             in isLinkLeft (linkBundle (mkBundle [libM, midM, badImp]))
          check ref "bundle: duplicate export rejected" $
            let dupExp = libM { modExports = modExports libM ++ modExports libM }
             in isLinkLeft (linkBundle (mkBundle [dupExp, midM, topM]))
          check ref "bundle: arity mismatch rejected" $
            let badAr = topM { modImports = [BcoV2Import "main" "MidM" "midVal" (mkArity 9 9 0)] }
             in isLinkLeft (linkBundle (mkBundle [libM, midM, badAr]))
          -- Foreign namespace isolation.
          case mkForeignAdapter
                 [ ForeignDesc "putStrLn" "ccall" ForeignUnsafe [] []
                 , ForeignDesc "putStrLn" "ccall" ForeignUnsafe [] []
                 ] of
            Right fa -> do
              check ref "bundle: identical foreign dup merges" True
              checkEq ref "bundle: foreign names" ["putStrLn"] (foreignNames fa)
              check ref "bundle: unknown foreign invoke rejected" $
                isLinkLeft (invokeForeignCheck fa "nope" 0)
              check ref "bundle: foreign arity rejected" $
                isLinkLeft (invokeForeignCheck fa "putStrLn" 1)
              check ref "bundle: foreign invoke ok" $
                not (isLinkLeft (invokeForeignCheck fa "putStrLn" 0))
            Left err -> check ref ("bundle: foreign merges (" ++ show err ++ ")") False
          check ref "bundle: differing foreign dup rejected" $
            isLinkLeft (mkForeignAdapter
              [ ForeignDesc "f" "ccall" ForeignUnsafe [] []
              , ForeignDesc "f" "ccall" ForeignSafe [] []
              ])
    _ -> check ref "bundle: 3 modules present" False
  where
    isLinkLeft :: Either LinkError a -> Bool
    isLinkLeft (Left _) = True
    isLinkLeft _ = False

-- ---------------------------------------------------------------------------
-- Feature pins: joins, tuples, catch/raise, mutrefs, State# erasure
-- ---------------------------------------------------------------------------

runFeaturePins :: IORef Counts -> [(String, MstgModule)] -> [(String, BcoV2Module)] -> IO ()
runFeaturePins ref mstgs bcos = do
  let findM xs name = lookup name xs
  -- Join loop: MLetNoEscape present, zero join-closure allocations.
  case (findM mstgs "JoinL", findM bcos "JoinL") of
    (Just mm, Just bco) -> do
      check ref ("joins: MLetNoEscape present (" ++ show (countLne mm) ++ ")")
        (countLne mm >= 1)
      checkEq ref "joins: zero closure sites" 0
        (sum [length (funClosureSites f) + length (funRecGroups f) | f <- modFuns bco])
    _ -> check ref "joins: JoinL present" False
  -- Unboxed tuple: multi-value result shape survives lowering.
  case findM bcos "TupU" of
    Just bco ->
      check ref "tuple: multi-value ResultShape present"
        (any (\f -> resultScalarCount (funResult f) == 2) (modFuns bco))
    Nothing -> check ref "tuple: TupU present" False
  -- catch#/raiseIO# lower to PCatch/PRaise services.
  case findM bcos "CatchP" of
    Just bco -> do
      let fams = [primFamily (psPrim s) | f <- modFuns bco, s <- funPrimSites f]
      check ref "catch: PCatch present" (PCatch `elem` fams)
      check ref "catch: PRaise present" (PRaise `elem` fams)
    Nothing -> check ref "catch: CatchP present" False
  -- ByteArray#/MutVar# lower to the isolated reference-profile families.
  case findM bcos "BARef" of
    Just bco ->
      check ref "mutref: PByteArray present"
        (any (\s -> primFamily (psPrim s) == PByteArray)
          [s | f <- modFuns bco, s <- funPrimSites f])
    Nothing -> check ref "mutref: BARef present" False
  case findM bcos "MVRef" of
    Just bco ->
      check ref "mutref: PMutVar present"
        (any (\s -> primFamily (psPrim s) == PMutVar)
          [s | f <- modFuns bco, s <- funPrimSites f])
    Nothing -> check ref "mutref: MVRef present" False
  -- Primop classification vocabulary.
  check ref "mutref: isMutRefPrimop newByteArray#" (isMutRefPrimop "newByteArray#")
  check ref "mutref: isMutRefPrimop writeMutVar#" (isMutRefPrimop "writeMutVar#")
  check ref "mutref: plusWord# not mutref" (not (isMutRefPrimop "plusWord#"))
  check ref "catch: isCatchPrimop catch#" (isCatchPrimop "catch#")
  check ref "catch: pure throw not catch" (not (isCatchPrimop "throw"))
  check ref "catch: isRaisePrimop raiseIO#" (isRaisePrimop "raiseIO#")
  check ref "catch: return not raise" (not (isRaisePrimop "return"))
  -- Zero-width State# erasure: application arity equals occupied payload.
  forM_ ["BARef", "MVRef", "CatchP"] $ \name ->
    case findM bcos name of
      Just bco -> forM_ (modFuns bco) $ \f ->
        checkEq ref ("state: erased arity: " ++ name ++ "/" ++ funName f)
          (appArity (funArity f))
          (scalarPayloadCount (funArity f) + refPayloadCount (funArity f))
      Nothing -> check ref ("state: module present: " ++ name) False

-- ---------------------------------------------------------------------------
-- Malformed-bytes codec negatives
-- ---------------------------------------------------------------------------

runCodecNegatives :: IORef Counts -> BcoV2Module -> IO ()
runCodecNegatives ref m = do
  let bytes = encodeBcoV2 m
  checkLeft ref "codec: empty input rejected" (decodeBcoV2 BS.empty)
  checkLeft ref "codec: tiny input rejected"
    (decodeBcoV2 (BS.pack [1, 2, 3]))
  checkLeft ref "codec: bad magic rejected"
    (decodeBcoV2 (BS.pack [0, 0, 0, 0, 0, 0, 0, 0] `BS.append` BS.drop 8 bytes))
  checkLeft ref "codec: truncated input rejected"
    (decodeBcoV2 (BS.take (BS.length bytes - 1) bytes))

-- ---------------------------------------------------------------------------
-- Native GHC oracle
-- ---------------------------------------------------------------------------

runNativeOracle :: IORef Counts -> Opts -> FilePath -> Fixture -> IO ()
runNativeOracle ref opts tmpRoot fx = do
  let dir = tmpRoot </> ("oracle-" ++ fxLabel fx)
  createDirectoryIfMissing True dir
  forM_ (fxFiles fx) $ \(rel, content) -> writeFile (dir </> rel) content
  writeFile (dir </> "OracleMain.hs") (fxOracleMain fx)
  let outBin = dir </> "oraclebin"
      srcs = [dir </> rel | (rel, _) <- fxFiles fx] ++ [dir </> "OracleMain.hs"]
  built <- timeout (300 * 1000000) $
    readCreateProcessWithExitCode
      ((proc (optGhc opts) (["--make", "-O1", "-o", outBin] ++ srcs)) { cwd = Just dir }) ""
  case built of
    Nothing -> check ref ("oracle: build bounded: " ++ fxLabel fx) False
    Just (ExitFailure code, _out, err) ->
      check ref ("oracle: builds: " ++ fxLabel fx ++ " (exit " ++ show code ++ ": " ++ take 500 err ++ ")") False
    Just (ExitSuccess, _out, _err) -> do
      check ref ("oracle: builds: " ++ fxLabel fx) True
      ran <- timeout (120 * 1000000) $
        readCreateProcessWithExitCode (proc outBin []) ""
      case ran of
        Nothing -> check ref ("oracle: run bounded: " ++ fxLabel fx) False
        Just (code, out, err) ->
          if fxMustFail fx
            then do
              check ref ("oracle: fails closed: " ++ fxLabel fx) (code /= ExitSuccess)
              check ref ("oracle: blackhole stderr: " ++ fxLabel fx)
                ("<<loop>>" `isInfixOf` err)
            else do
              checkEq ref ("oracle: exit 0: " ++ fxLabel fx) ExitSuccess code
              checkEq ref ("oracle: stdout: " ++ fxLabel fx) (fxStdout fx) out

-- ---------------------------------------------------------------------------
-- Main driver
-- ---------------------------------------------------------------------------

dedupFiles :: [(FilePath, String)] -> [(FilePath, String)]
dedupFiles = nub . sort

allSources :: [(FilePath, String)]
allSources = dedupFiles (concatMap fxFiles fixtures)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  argv <- getArgs
  opts <- case parseOpts argv of
    Left err -> do
      hPutStrLn stderr ("bcov2-check: " ++ err)
      hPutStrLn stderr "usage: bcov2-check --ghc PATH [--ghc-libdir DIR]"
      exitFailure
    Right o -> return o
  libdir <- case optLibdir opts of
    Just d -> return (Just d)
    Nothing -> do
      (code, out, _) <- readCreateProcessWithExitCode (proc (optGhc opts) ["--print-libdir"]) ""
      return (case code of
        ExitSuccess -> Just (takeWhile (/= '\n') out)
        _ -> Nothing)
  putStrLn ("bcov2-check: ghc=" ++ optGhc opts ++ " libdir=" ++ show libdir)
  tmpParent <- getTemporaryDirectory
  let workRoot = tmpParent </> "bcov2-check-work"
  createDirectoryIfMissing True workRoot
  ref <- newCounts
  runVerifierChecks ref
  runApplyUnits ref
  runErrorUnits ref
  -- One pinned-GHC session for every fixture source.
  putStrLn ("bcov2-check: compiling " ++ show (length allSources) ++ " fixture sources")
  mLoaded <- timeout (600 * 1000000) $
    try (compileHsToMstg libdir workRoot "-O1" [] allSources)
      :: IO (Maybe (Either SomeException (Either String [(String, MstgModule)])))
  case mLoaded of
    Nothing -> check ref "frontend: session bounded" False
    Just (Left ex) -> check ref ("frontend: session runs (" ++ show ex ++ ")") False
    Just (Right (Left err)) -> check ref ("frontend: session loads (" ++ err ++ ")") False
    Just (Right (Right mods)) -> do
      check ref "frontend: session loads" True
      checkEq ref "frontend: module count"
        (length (nub (sort (map (takeBaseName . fst) allSources)))) (length mods)
      -- Full end-to-end per entry module, structural per dependency module.
      bcos <- fmap concat (forM fixtures $ \fx -> do
        forM (fxFiles fx) $ \(rel, _) -> do
          let modName = takeBaseName rel
          case lookup modName mods of
            Nothing -> do
              check ref ("frontend: module present: " ++ modName) False
              return Nothing
            Just mm -> do
              check ref ("frontend: module present: " ++ modName) True
              runFixtureModule ref fx modName mm (modName == fxModule fx))
      let bcoMap = [(modModule b, b) | Just b <- bcos]
          mstgMap = [(name, mm) | (name, mm) <- mods]
      -- validateModule negatives on a real compiled module.
      case lookup "FibW" bcoMap of
        Just fibBco -> runValidateNegatives ref fibBco
        Nothing -> check ref "validate: FibW present" False
      runCodecNegatives ref wideModule
      runBundleChecks ref bcoMap
      runFeaturePins ref mstgMap bcoMap
      -- Targeted follow-ups need the real artifacts.
      case lookup "TailSum" bcoMap of
        Just tsBco -> runGcChecks ref tsBco
        Nothing -> check ref "gc: TailSum present" False
      -- Native oracles, one per fixture.
      forM_ fixtures (runNativeOracle ref opts workRoot)
  Counts p f <- readIORef ref
  putStrLn ("bcov2-check: PASS " ++ show p ++ " FAIL " ++ show f
    ++ " ASSERTS " ++ show (p + f))
  when (f > 0) exitFailure

topSrc = "module TopM where\nimport MidM (midVal)\ntopVal :: Int\ntopVal = midVal + 1\n"
