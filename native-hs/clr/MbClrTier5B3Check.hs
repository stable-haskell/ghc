-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Self-contained verification for the @mb-clr-tier5-b3@ slice:
-- @casMutVar#@ compare-exchange lowering, the 'GhcMutVar.CompareExchange'
-- RTS lane, and the single-capability optimizer telemetry.
--
-- The leg (@mb-clr-tier5-b3@) lowers one joint kernel document,
-- emits it with 'writeDll', verifies it with 'verifyDll', simulates
-- every positive golden with 'evalMethod', fails every sim/lowering
-- negative closed, optimizes the same assembly under the frozen
-- single-capability gate and re-proves verify-plus-simulate on the
-- optimized bytes (differential equivalence through the optimizer),
-- and rejects a truncated DLL. The binary exits nonzero on any
-- @FAIL@ (or @SKIP@, which never occurs: every import is real).
--
-- Run (pinned GHC 9.14, warning-clean):
--
-- > ghc --make -O0 -Wall -Werror -threaded -rtsopts \
-- >   -hide-all-packages -package base -package bytestring \
-- >   -package containers -package directory -package filepath \
-- >   -package process -inative-hs/clr -inative-hs/jstg \
-- >   -main-is Main native-hs/clr/MbClrTier5B3Check.hs \
-- >   -outputdir <work>/obj -o <work>/mb-clr-tier5-b3-check
module Main (main) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Control.Exception (SomeException, try)
import Data.List (isInfixOf)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

import CilAst (CilAssembly)
import CilDllWriter (writeDll)
import PeCliVerifier (verifyDll)
import CilSimOracle
  ( OracleValue (..)
  , evalMethod
  )
import Jstg.Ast
  ( AstAlt (..)
  , AstAltCon (..)
  , AstAltType (..)
  , AstArg (..)
  , AstBinder (..)
  , AstBind (..)
  , AstDoc (..)
  , AstExpr (..)
  , AstIdent (..)
  , AstItem (..)
  , AstLiteral (..)
  , AstOperation (..)
  , AstRep (..)
  , AstRhs (..)
  , Entity (..)
  )
import JstgToCil
  ( lowerDocWithName
  , refusalClass
  )
import GhcClrRtsGen (rtsTypeDefs)
import ClrAotSingleCapOpt
  ( countVolatileBarriers
  , hasSingleCapGuard
  , optimizeCilForAotSingleCap
  , singleCapSavings
  )

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

-- | Leg outcome.
data Status = Pass | Fail deriving (Eq, Show)

-- | Run one leg, printing its verdict line plus evidence; exceptions
-- become @FAIL@ with the message.
runLeg :: String -> IO Status -> IO Status
runLeg name act = do
  outcome <- try act
  case outcome of
    Left err -> do
      report Fail name ("exception: " ++ show (err :: SomeException))
      return Fail
    Right st -> return st

-- | Print one verdict line.
report :: Status -> String -> String -> IO ()
report st name evidence =
  putStrLn (show st ++ ": " ++ name ++ " -- " ++ evidence)

pass :: String -> String -> IO Status
pass name evidence = do
  report Pass name evidence
  return Pass

failLeg :: String -> String -> IO Status
failLeg name evidence = do
  report Fail name evidence
  return Fail

-- ---------------------------------------------------------------------------
-- Synthetic JSTG builders (minimal set mirroring the kernel suite)
-- ---------------------------------------------------------------------------

-- | Global (top-level) binding identity in the synthetic module.
gIdent :: String -> AstIdent
gIdent n = AstIdent BindingEntity (Just "clr-kernels") (Just "Kernels") "v" n Nothing Nothing

-- | Local identity with an ordinal scope key.
lIdent :: String -> Integer -> AstIdent
lIdent n o = AstIdent BindingEntity Nothing Nothing "v" n Nothing (Just o)

-- | Exported top-level binder for a kernel.
topBinder :: String -> AstBinder
topBinder n = AstBinder (gIdent n) [AstRep "lifted"] (Just True)

-- | Local @Int#@ binder.
intBinder :: String -> Integer -> AstBinder
intBinder n o = AstBinder (lIdent n o) [AstRep "int"] Nothing

-- | Local object binder.
objBinder :: String -> Integer -> AstBinder
objBinder n o = AstBinder (lIdent n o) [AstRep "lifted"] Nothing

-- | Local state-token binder (@unlifted@ rep; the token erases to null).
stateBinder :: String -> Integer -> AstBinder
stateBinder n o = AstBinder (lIdent n o) [AstRep "unlifted"] Nothing

-- | Integer literal argument.
intArg :: Integer -> AstArg
intArg k = AstLitArg (NumberLiteral "int" (show k))

-- | Erased-state void argument (dropped by 'stripVoidArgs').
voidArg :: AstArg
voidArg = AstVar (gIdent "void#")

-- | Variable reference: a nullary application, the producer encoding
-- of a variable use in expression position.
varE :: AstIdent -> AstExpr
varE v = AstApp v []

-- | Unboxed-tuple (@MultiAlt@) case over a pair-valued scrutinee.
multiCase :: AstExpr -> String -> Integer -> [AstBinder] -> AstExpr -> AstExpr
multiCase scrut binderName ord lanes body =
  AstCase scrut (stateBinder binderName ord)
    (MultiAlt (fromIntegral (length lanes)))
    [AstAlt DefaultAlt lanes body]

-- | Primop application with an explicit result representation.
primOpR :: String -> [AstArg] -> [String] -> AstExpr
primOpR name args reps = AstOp (PrimOp name) args (map AstRep reps) Nothing

-- | Declared result representation for integer kernels: @Int#@ rides
-- 'TInt64' with no boxing.
intTypeReps :: Maybe [AstRep]
intTypeReps = Just [AstRep "int"]

-- ---------------------------------------------------------------------------
-- mb-clr-tier5-b3 kernels: MutVar compare-exchange
-- ---------------------------------------------------------------------------

-- | Winning CAS through the resident closure (read-then-CAS, so the
-- expected value is definitionally the resident object on both
-- backends): @newMutVar 10@, read @cur@, @casMutVar m cur 20@, return
-- the previous contents. Golden @10@.
cmCasWin :: AstBind
cmCasWin = AstBind (topBinder "cm_casWin") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (primOpR "newMutVar#" [intArg 10, voidArg] ["lifted"])
      "cmst" 700 [stateBinder "cms" 701, objBinder "cmm" 702]
      (multiCase
        (primOpR "readMutVar#" [AstVar (lIdent "cmm" 702), voidArg] ["lifted"])
        "cmst2" 703 [stateBinder "cms2" 704, objBinder "cmcur" 705]
        (multiCase
          (primOpR "casMutVar#"
            [ AstVar (lIdent "cmm" 702), AstVar (lIdent "cmcur" 705)
            , intArg 20, voidArg] ["lifted"])
          "cmst3" 706 [stateBinder "cms3" 707, intBinder "cmprev" 708]
          (varE (lIdent "cmprev" 708))))

-- | The winning CAS store is visible: same chain, then @readMutVar#@.
-- Golden @20@.
cmCasWinRead :: AstBind
cmCasWinRead = AstBind (topBinder "cm_casWinRead") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (primOpR "newMutVar#" [intArg 10, voidArg] ["lifted"])
      "cmst" 710 [stateBinder "cms" 711, objBinder "cmm" 712]
      (multiCase
        (primOpR "readMutVar#" [AstVar (lIdent "cmm" 712), voidArg] ["lifted"])
        "cmst2" 713 [stateBinder "cms2" 714, objBinder "cmcur" 715]
        (multiCase
          (primOpR "casMutVar#"
            [ AstVar (lIdent "cmm" 712), AstVar (lIdent "cmcur" 715)
            , intArg 20, voidArg] ["lifted"])
          "cmst3" 716 [stateBinder "cms3" 717, objBinder "cmu" 718]
          (multiCase
            (primOpR "readMutVar#"
              [AstVar (lIdent "cmm" 712), voidArg] ["lifted"])
            "cmst4" 719 [stateBinder "cms4" 720, intBinder "cmx" 721]
            (varE (lIdent "cmx" 721)))))

-- | Losing CAS against a distinct object (value-distinct, so both the
-- pointer and the value reading fail on both backends): @newMutVar 10@,
-- @casMutVar m 99 20@ returns the current contents. Golden @10@.
cmCasLose :: AstBind
cmCasLose = AstBind (topBinder "cm_casLose") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (primOpR "newMutVar#" [intArg 10, voidArg] ["lifted"])
      "cmst" 730 [stateBinder "cms" 731, objBinder "cmm" 732]
      (multiCase
        (primOpR "casMutVar#"
          [ AstVar (lIdent "cmm" 732), intArg 99, intArg 20
          , voidArg] ["lifted"])
        "cmst2" 733 [stateBinder "cms2" 734, intBinder "cmprev" 735]
        (varE (lIdent "cmprev" 735)))

-- | The losing CAS stores nothing: same chain, then @readMutVar#@.
-- Golden @10@.
cmCasLoseRead :: AstBind
cmCasLoseRead = AstBind (topBinder "cm_casLoseRead") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (primOpR "newMutVar#" [intArg 10, voidArg] ["lifted"])
      "cmst" 740 [stateBinder "cms" 741, objBinder "cmm" 742]
      (multiCase
        (primOpR "casMutVar#"
          [ AstVar (lIdent "cmm" 742), intArg 99, intArg 20
          , voidArg] ["lifted"])
        "cmst2" 743 [stateBinder "cms2" 744, objBinder "cmu" 745]
        (multiCase
          (primOpR "readMutVar#"
            [AstVar (lIdent "cmm" 742), voidArg] ["lifted"])
          "cmst3" 746 [stateBinder "cms3" 747, intBinder "cmx" 748]
          (varE (lIdent "cmx" 748))))

-- | Neighbor-path regression pin: @atomicSwapMutVar#@ keeps its
-- previous-value contract next to the new CAS lane. Golden @7@.
cmSwap :: AstBind
cmSwap = AstBind (topBinder "cm_swap") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (primOpR "newMutVar#" [intArg 7, voidArg] ["lifted"])
      "cmst" 750 [stateBinder "cms" 751, objBinder "cmm" 752]
      (multiCase
        (primOpR "atomicSwapMutVar#"
          [AstVar (lIdent "cmm" 752), intArg 42, voidArg] ["lifted"])
        "cmst2" 753 [stateBinder "cms2" 754, intBinder "cmprev" 755]
        (varE (lIdent "cmprev" 755)))

-- | CAS against the null cell: the cast keeps null, and the RTS
-- read faults. Must fail closed in the simulator (and with
-- @NullReferenceException@ on real CoreCLR, never a value).
cmNullCas :: AstBind
cmNullCas = AstBind (topBinder "cm_nullCas") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (primOpR "int2Addr#" [intArg 0] ["addr"])
      "cmst" 760 [objBinder "cmz" 761]
      (multiCase
        (primOpR "casMutVar#"
          [AstVar (lIdent "cmz" 761), intArg 1, intArg 2, voidArg] ["lifted"])
        "cmst2" 762 [stateBinder "cms2" 763, intBinder "cmx" 764]
        (varE (lIdent "cmx" 764)))

-- | The joint kernel document: no constructor or tycon tables (no
-- algebraic casing) and no externals.
cmDoc :: AstDoc
cmDoc = AstDoc
  "2.2-draft" "clr-kernels" "Kernels" []
  [AstBindGroup False
    [ cmCasWin, cmCasWinRead, cmCasLose, cmCasLoseRead, cmSwap
    , cmNullCas
    ]]
  [] [] []

-- | Positive kernel expectations: oracle value per kernel.
cmSimPositives :: [(String, Integer)]
cmSimPositives =
  [ ("cm_casWin", 10)
  , ("cm_casWinRead", 20)
  , ("cm_casLose", 10)
  , ("cm_casLoseRead", 10)
  , ("cm_swap", 7)
  ]

-- | Kernels that must fail closed in the simulator (the null-cell CAS
-- faults instead of producing a value).
cmSimNegatives :: [String]
cmSimNegatives = ["cm_nullCas"]

-- | Lowering refusals: a misshapen @casMutVar#@ stays @primop-arity@,
-- and an unknown primop stays @unknown-primop@ (fail-closed taxonomy).
cmLowerNegatives :: [(String, String, AstDoc)]
cmLowerNegatives =
  [ ("casMutVar-arity", "primop-arity", arityDoc)
  , ("unknown-primop", "unknown-primop", unknownDoc)
  ]
  where
    arityDoc = AstDoc
      "2.2-draft" "clr-kernels" "Kernels" [] [AstBindGroup False [arityBind]] [] [] []
    arityBind = AstBind (topBinder "cmneg_casArity") rhs
      where
        rhs = AstClosure "reentrant" "current" [] []
          (primOpR "casMutVar#" [intArg 1, intArg 2] ["lifted"])
          Nothing Nothing
    unknownDoc = AstDoc
      "2.2-draft" "clr-kernels" "Kernels" [] [AstBindGroup False [unknownBind]] [] [] []
    unknownBind = AstBind (topBinder "cmneg_unknown") rhs
      where
        rhs = AstClosure "reentrant" "current" [] []
          (primOpR "noSuchPrimop#" [intArg 1] ["lifted"])
          Nothing Nothing

-- | The tier5-b3 leg: lower, emit, verify, simulate positives and
-- fail-closed negatives, refuse misshapen\/unknown primops, prove
-- the frozen-single-cap optimizer preserves verification and
-- simulation on the same bytes, and reject a truncated DLL.
legMbClrTier5B3 :: IO Status
legMbClrTier5B3 = do
  case lowerDocWithName "t5b3" cmDoc of
    Left why -> failLeg "mb-clr-tier5-b3" ("lower: " ++ why)
    Right asm -> case writeDll asm of
      Left why -> failLeg "mb-clr-tier5-b3" ("write: " ++ why)
      Right dll -> case verifyDll dll of
        Left why -> failLeg "mb-clr-tier5-b3" ("verify: " ++ why)
        Right _ -> case checkSim dll cmSimPositives of
          Left why -> failLeg "mb-clr-tier5-b3" ("sim: " ++ why)
          Right _ -> case checkSimFail dll cmSimNegatives of
            Left why -> failLeg "mb-clr-tier5-b3"
              ("sim-negative: " ++ why)
            Right _ -> case checkLowerNegatives cmLowerNegatives of
              Left why -> failLeg "mb-clr-tier5-b3"
                ("negative: " ++ why)
              Right _ -> case checkSingleCap asm of
                Left why -> failLeg "mb-clr-tier5-b3"
                  ("single-cap: " ++ why)
                Right _ -> case verifyDll (BS.take 64 dll) of
                  Right _ -> failLeg "mb-clr-tier5-b3"
                    "corrupt dll accepted"
                  Left _ -> pass "mb-clr-tier5-b3"
                    ("simPositives=" ++ show (length cmSimPositives)
                      ++ " simNegatives=" ++ show (length cmSimNegatives)
                      ++ " lowerNegatives=" ++ show (length cmLowerNegatives))
  where
    checkSim :: ByteString -> [(String, Integer)] -> Either String ()
    checkSim _ [] = Right ()
    checkSim dll ((name, want) : rest) =
      case evalMethod dll name [] of
        Left why -> Left (name ++ " eval: " ++ why)
        Right (VInt got)
          | got == want -> checkSim dll rest
          | otherwise -> Left (name ++ " got " ++ show got
              ++ " want " ++ show want)
        Right got -> Left (name ++ " non-integer oracle value: "
          ++ show got)
    checkSimFail :: ByteString -> [String] -> Either String ()
    checkSimFail _ [] = Right ()
    checkSimFail dll (name : rest) =
      case evalMethod dll name [] of
        Left _ -> checkSimFail dll rest
        Right got -> Left (name ++ " unexpectedly succeeded: "
          ++ show got)
    checkLowerNegatives :: [(String, String, AstDoc)]
      -> Either String ()
    checkLowerNegatives [] = Right ()
    checkLowerNegatives ((label, wantClass, doc) : rest) =
      case lowerDocWithName "t5b3Neg" doc of
        Right _ -> Left ("negative accepted (" ++ label ++ ")")
        Left why
          | refusalClass why == wantClass -> checkLowerNegatives rest
          | otherwise -> Left ("negative misrefused (" ++ label
              ++ "): " ++ why)
    -- | Frozen-single-cap differential: the kernels exercise volatile
    -- MutVar barriers, so the pre-pass count is positive; the
    -- reported savings equal it, the optimized assembly carries no
    -- barriers plus the frozen guard, out-of-gate inputs are the
    -- identity with zero savings, and the optimized bytes verify and
    -- simulate identically.
    checkSingleCap :: CilAssembly -> Either String ()
    checkSingleCap asm = do
      let pre = countVolatileBarriers asm
      if pre <= 0
        then Left "no volatile barriers in kernel assembly"
        else Right ()
      let opt = optimizeCilForAotSingleCap True ["-N1"] asm
      if singleCapSavings True ["-N1"] asm /= pre
        then Left "savings mismatch under gate"
        else Right ()
      if singleCapSavings False ["-N1"] asm /= 0
        then Left "savings nonzero out of gate (jit)"
        else Right ()
      if singleCapSavings True [] asm /= 0
        then Left "savings nonzero out of gate (no RTS opts)"
        else Right ()
      if countVolatileBarriers opt /= 0
        then Left "barriers survive the frozen pass"
        else Right ()
      if not (hasSingleCapGuard opt)
        then Left "frozen guard missing after optimize"
        else Right ()
      if optimizeCilForAotSingleCap False ["-N1"] asm /= asm
        then Left "out-of-gate pass is not the identity (jit)"
        else Right ()
      if optimizeCilForAotSingleCap True [] asm /= asm
        then Left "out-of-gate pass is not the identity (no opts)"
        else Right ()
      optDll <- case writeDll opt of
        Left why -> Left ("optimized write: " ++ why)
        Right out -> Right out
      case verifyDll optDll of
        Left why -> Left ("optimized verify: " ++ why)
        Right _ -> Right ()
      case checkSim optDll cmSimPositives of
        Left why -> Left ("optimized sim: " ++ why)
        Right _ -> Right ()
      case checkSimFail optDll cmSimNegatives of
        Left why -> Left ("optimized sim-negative: " ++ why)
        Right _ -> Right ()
      if "CompareExchange" `isInfixOf` show rtsTypeDefs
        then Right ()
        else Left "CompareExchange missing from RTS surface"

-- | Entry point: exactly one leg; any @FAIL@ exits nonzero.
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  st <- runLeg "mb-clr-tier5-b3" legMbClrTier5B3
  case st of
    Pass -> exitSuccess
    _ -> exitFailure
