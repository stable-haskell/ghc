-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for checked-C pointer-sized void calls
-- (T11983: @intptr_example :: IntPtr -> IO ()@ and
-- @uintptr_example :: WordPtr -> IO ()@, both default @ccall safe@,
-- one .c, one image, two distinct symbols), through the public
-- emitter only ('lowerProductionArchiveWithCheckedCs' and the
-- singular 'lowerProductionArchiveWithCheckedC' \/
-- 'parseCheckedCBinding').
--
-- * Regression: @intptr->void@ \/ @uintptr->void@ bindings were
--   refused at parse ("parameters must be int8/int16/int32/int64")
--   and a two-symbol companion could not be supplied at all. They
--   now parse as void-grammar pointer lanes (@intptr@ is the
--   @int@ rep, @uintptr@ is the @word@ rep, 1..8 parameters) and
--   lower as safe terminal transfers emitting
--   @MallocOps.invokeCheckedCVoidSafe@ with exact signature
--   strings; the @unsafe@ shape keeps the synchronous door.
-- * Positive: both T11983 shapes in one module under one plural
--   binding list, case and tail positions, mixed
--   @intptr,uintptr,int32@ arity, extreme literals, 8 operands,
--   and the singular door for one binding.
-- * Negative: @uint64->void@, pointer tokens in the value
--   grammar or as a result, nine parameters, wrong reps
--   (@word@ into @intptr@, @int@ into @uintptr@, @int64@\/
--   @word64@ into either), wrong shapes, arity\/token\/result
--   violations, builtin collisions, forged members, duplicate
--   symbols, mixed image digests, more than eight bindings,
--   partial consumption (one of two supplied bindings unused),
--   and the singular door on a two-call module.
--
-- Run standalone:
-- ghc --make -Wall -Werror -inative-hs/mstg -inative-hs/driver -inative-hs/jstg -inative-hs/codegen JvmProductionCheckedPtrVoidCheck.hs
module Main (main) where
import Control.Monad (unless)
import Data.Char (ord)
import Data.List (intercalate, isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  ( CheckedCBinding (..), ProductionProgram (..),
    lowerProductionArchive, lowerProductionArchiveWithCheckedC,
    lowerProductionArchiveWithCheckedCs, lowerProductionArchiveWithTimedCheckedCs,
    ArchiveTimer (..), parseCheckedCBinding )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "main"; moduleName = "CheckedPtrVoidCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon, unitTy, rwId :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
unitTy = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Unit#" Nothing Nothing
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
rwArg :: MstgArg
rwArg = MVarArg rwId
lit :: String -> String -> MstgArg
lit t r = MLitArg (NumberLit t r)
fs :: String -> String -> String -> MstgOp
fs conv safety label = MForeignStatic conv safety label True
-- | One case-scrutinee bind: entry token + formals -> case foreign.
mkBind :: String -> MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> MstgBind
mkBind name op args resReps formals = MstgBind
  (MstgBinder (top name) [MstgRep "lifted"] (Just False))
  (MClosure "reentrant" "dont-care" [] (b "token" ["void"] 42 : formals) body
    (Just [MstgRep "int"]) Nothing)
  where
    con = case resReps of
      [] -> voidCon
      _ -> voidCon { miName = "MkSolo#" }
    scrut = MOp op args (map MstgRep resReps) Nothing
    body = MCase scrut (b "ds" resReps 9) (MMultiAlt (fromIntegral (length resReps)))
      [MstgAlt (MDataAlt con) [b "value" [rep] 10 | rep <- resReps]
        (MLit (NumberLit "int" "41"))]
mkModule :: [MstgBind] -> MstgModule
mkModule binds = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon voidCon unitTy 1 0 (UnboxedLayout "tuple")]
  , mstgTyCons = [], mstgExternals = [], mstgItems = [MBindGroup False binds] }
-- | Tail-position bind: entry token -> foreign op, zero result reps.
mkTailBind :: String -> MstgOp -> [MstgArg] -> MstgBind
mkTailBind name op args = MstgBind
  (MstgBinder (top name) [MstgRep "lifted"] (Just False))
  (MClosure "reentrant" "dont-care" [] [b "token" ["void"] 42]
    (MOp op args [] Nothing) (Just []) Nothing)
runMany :: [CheckedCBinding] -> MstgModule -> Either String ProductionProgram
runMany bindings m = case lowerProductionArchiveWithCheckedCs bindings [] [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
runOne :: CheckedCBinding -> MstgModule -> Either String ProductionProgram
runOne binding m = case lowerProductionArchiveWithCheckedC (Just binding) [] [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
runPlain :: MstgModule -> Either String ProductionProgram
runPlain m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> Either String ProductionProgram
           -> [String] -> [String] -> IO ()
expectCall label moduled required forbidden = case moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) required
                          && not (any (`hasUtf8` prog) forbidden))
    (failCheck (label ++ " emitted no exact call shape"))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label moduled needle = case moduled of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
expectParseOk :: String -> String -> CheckedCBinding -> IO ()
expectParseOk label wire want = case parseCheckedCBinding wire of
  Right got -> unless (got == want) (failCheck (label ++ " parsed differently"))
  Left why -> failCheck (label ++ " refused: " ++ why)
expectParseLeft :: String -> String -> String -> IO ()
expectParseLeft label wire needle = case parseCheckedCBinding wire of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
sha0, sha1 :: String
sha0 = replicate 64 '0'
sha1 = replicate 64 '1'
sigOf :: [String] -> String -> String
sigOf params result = intercalate "," params ++ "->" ++ result
intptrB, uintptrB, mixedPtrB, eightPtrB :: CheckedCBinding
intptrB = CheckedCBinding sha0 "intptr_example" "intptr->void" ["intptr"]
uintptrB = CheckedCBinding sha0 "uintptr_example" "uintptr->void" ["uintptr"]
mixedPtrB = CheckedCBinding sha0 "mixptr" "intptr,uintptr,int32->void"
  ["intptr", "uintptr", "int32"]
eightPtrB = CheckedCBinding sha0 "eightptr"
  (sigOf (replicate 4 "intptr" ++ replicate 4 "uintptr") "void")
  (replicate 4 "intptr" ++ replicate 4 "uintptr")
safeDesc, syncDesc :: String
safeDesc = "(Lghcjvm/rts/Fiber;Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;[J)I"
syncDesc = "(Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;[J)V"
safeVoidNeedles :: CheckedCBinding -> [String]
safeVoidNeedles binding =
  [ "ghcjvm/rts/MallocOps", "invokeCheckedCVoidSafe", safeDesc
  , "ghcjvm/rts/ContinueResume", "clearResultBank"
  , ccbSymbol binding, ccbSignature binding ]
safeVoidForbidden :: [String]
safeVoidForbidden =
  ["invokeCheckedCNullaryVoidSafe", "invokeCheckedCValueSafe", syncDesc]
pArg, qArg :: MstgArg
pArg = MVarArg (loc "p0" 0)
qArg = MVarArg (loc "q0" 1)
pFormal, qFormal :: String -> [MstgBinder]
pFormal rep = [b "p0" [rep] 0]
qFormal rep = [b "q0" [rep] 1]
bothModule :: MstgModule
bothModule = mkModule
  [ mkBind "useIntptr" (fs "ccall" "safe" "intptr_example")
      [pArg, rwArg] [] (pFormal "int")
  , mkBind "useUintptr" (fs "ccall" "safe" "uintptr_example")
      [qArg, rwArg] [] (qFormal "word") ]
intptrCase :: [MstgBinder] -> MstgModule
intptrCase formals = mkModule
  [mkBind "entry" (fs "ccall" "safe" "intptr_example") [pArg, rwArg] [] formals]
uintptrCase :: [MstgBinder] -> MstgModule
uintptrCase formals = mkModule
  [mkBind "entry" (fs "ccall" "safe" "uintptr_example") [qArg, rwArg] [] formals]
-- | A module with no foreign call at all (literal body).
plainModule :: MstgModule
plainModule = mkModule
  [ MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] [b "token" ["void"] 42]
        (MLit (NumberLit "int" "41")) (Just [MstgRep "int"]) Nothing) ]
runTimed :: [CheckedCBinding] -> IO (Either String ProductionProgram)
runTimed bindings = do
  result <- lowerProductionArchiveWithTimedCheckedCs bindings
    (ArchiveTimer (pure 0) (const (pure ()))) [] [bothModule]
  pure (fmap (ProductionProgram moduleName . fst) result)

main :: IO ()
main = do
  duplicate <- runTimed [intptrB, uintptrB, intptrB]
  expectLeft "timed-duplicate" duplicate "duplicate symbol"
  twoImages <- runTimed [intptrB, uintptrB { ccbSha256 = sha1 }]
  expectLeft "timed-cross-image" twoImages "one image"
  timed <- runTimed [intptrB, uintptrB]
  expectCall "timed-both" timed
    (safeVoidNeedles intptrB ++ safeVoidNeedles uintptrB)
    safeVoidForbidden
  -- (+) grammar: pointer lanes parse only toward void.
  expectParseOk "parse-intptr"
    (sha0 ++ ":intptr_example:intptr->void") intptrB
  expectParseOk "parse-uintptr"
    (sha0 ++ ":uintptr_example:uintptr->void") uintptrB
  expectParseOk "parse-mixedptr"
    (sha0 ++ ":mixptr:intptr,uintptr,int32->void") mixedPtrB
  expectParseLeft "parse-uint64-void"
    (sha0 ++ ":u64:uint64->void") "parameters must be"
  expectParseLeft "parse-intptr-value"
    (sha0 ++ ":pv:intptr->int64") "parameters must be"
  expectParseLeft "parse-intptr-result"
    (sha0 ++ ":pr:int32->intptr") "result must be"
  expectParseLeft "parse-uintptr-mixed-value"
    (sha0 ++ ":pm:uintptr->uint32") "parameters must be"
  expectParseLeft "parse-nine-ptr"
    (sha0 ++ ":n9:" ++ sigOf (replicate 9 "intptr") "void") "1..8"
  -- (+) regression: both T11983 shapes, one module, one plural
  -- list over one image (same digest), case positions.
  expectCall "t11983-both-case"
    (runMany [intptrB, uintptrB] bothModule)
    (safeVoidNeedles intptrB ++ safeVoidNeedles uintptrB)
    safeVoidForbidden
  -- (+) tail positions with extreme literals on the full lanes.
  expectCall "t11983-tail-extremes"
    (runMany [intptrB, uintptrB] (mkModule
      [ mkTailBind "lo" (fs "ccall" "safe" "intptr_example")
          [lit "int" "-9223372036854775808", rwArg]
      , mkTailBind "hi" (fs "ccall" "safe" "uintptr_example")
          [lit "word" "18446744073709551615", rwArg] ]))
    (safeVoidNeedles intptrB ++ safeVoidNeedles uintptrB)
    safeVoidForbidden
  -- (+) mixed pointer arity and the 8-operand bound.
  expectCall "mixed-ptr"
    (runOne mixedPtrB (mkModule
      [ mkBind "entry" (fs "ccall" "safe" "mixptr")
          [lit "int" "-1", lit "word" "2", lit "int32" "3", rwArg] [] [] ]))
    (safeVoidNeedles mixedPtrB) safeVoidForbidden
  expectCall "eight-ptr"
    (runOne eightPtrB (mkModule
      [ mkTailBind "entry" (fs "ccall" "safe" "eightptr")
          (replicate 4 (lit "int" "0") ++ replicate 4 (lit "word" "0") ++ [rwArg]) ]))
    (safeVoidNeedles eightPtrB) safeVoidForbidden
  -- (+) singular door still lowers one pointer binding; unsafe
  -- keeps the synchronous door (never rewritten safe).
  expectCall "singular-intptr"
    (runOne intptrB (intptrCase (pFormal "int")))
    (safeVoidNeedles intptrB) safeVoidForbidden
  expectCall "unsafe-sync-ptr"
    (runOne intptrB (mkModule
      [ mkBind "entry" (fs "ccall" "unsafe" "intptr_example")
          [pArg, rwArg] [] (pFormal "int") ]))
    ["ghcjvm/rts/MallocOps", "invokeCheckedC", syncDesc,
     "intptr_example", "intptr->void"]
    ["invokeCheckedCVoidSafe", "invokeCheckedCNullaryVoidSafe",
     "invokeCheckedCValueSafe"]
  -- (-) wrong reps fail closed on both lanes.
  expectLeft "intptr-word-var"
    (runOne intptrB (intptrCase (pFormal "word"))) "want intptr"
  expectLeft "uintptr-int-var"
    (runOne uintptrB (uintptrCase (qFormal "int"))) "want uintptr"
  expectLeft "intptr-int64-var"
    (runOne intptrB (intptrCase (pFormal "int64"))) "want intptr"
  expectLeft "uintptr-word64-var"
    (runOne uintptrB (uintptrCase (qFormal "word64")))
    "want uintptr"
  expectLeft "intptr-int32-lit"
    (runOne intptrB (mkModule
      [ mkBind "entry" (fs "ccall" "safe" "intptr_example")
          [lit "int32" "1", rwArg] [] [] ])) "want intptr"
  expectLeft "uintptr-word32-lit"
    (runOne uintptrB (mkModule
      [ mkBind "entry" (fs "ccall" "safe" "uintptr_example")
          [lit "word32" "1", rwArg] [] [] ])) "want uintptr"
  expectLeft "intptr-unrecorded-var"
    (runOne intptrB (intptrCase [])) "no positively recorded rep"
  -- (-) wrong shape\/arity\/token\/result for a pointer binding.
  expectLeft "ptr-capi"
    (runOne intptrB (mkModule
      [ mkBind "entry" (fs "capi" "safe" "intptr_example")
          [pArg, rwArg] [] (pFormal "int") ])) "ccall safe"
  expectLeft "ptr-nonfunction"
    (runOne intptrB (mkModule
      [ mkBind "entry" (MForeignStatic "ccall" "safe" "intptr_example" False)
          [pArg, rwArg] [] (pFormal "int") ])) "ccall safe"
  expectLeft "ptr-arity"
    (runOne intptrB (mkModule
      [ mkBind "entry" (fs "ccall" "safe" "intptr_example") [rwArg] [] [] ]))
    "arity"
  expectLeft "ptr-missing-token"
    (runOne intptrB (mkModule
      [ mkBind "entry" (fs "ccall" "safe" "intptr_example")
          [lit "int" "1"] [] [] ])) "missing state token"
  expectLeft "ptr-wrong-result-rep"
    (runOne intptrB (mkModule
      [ mkBind "entry" (fs "ccall" "safe" "intptr_example")
          [pArg, rwArg] ["int"] (pFormal "int") ])) "result reps"
  expectLeft "ptr-builtin-collision"
    (runOne (intptrB { ccbSymbol = "isatty" }) (mkModule
      [ mkBind "entry" (fs "ccall" "safe" "isatty")
          [pArg, rwArg] [] (pFormal "int") ])) "existing RTS builtin"
  -- (-) plural discipline: every member validated, distinct
  -- symbols, one image digest, 1..8 bindings, all consumed.
  expectLeft "plural-duplicate-symbol"
    (runMany [intptrB, intptrB { ccbSignature = "int32->void"
                               , ccbParams = ["int32"] }] bothModule)
    "duplicate"
  expectLeft "plural-mixed-image"
    (runMany [intptrB, uintptrB { ccbSha256 = sha1 }] bothModule) "one image"
  expectLeft "plural-forged-member"
    (runMany [intptrB, uintptrB { ccbParams = ["int"] }] bothModule)
    "canonical"
  expectLeft "plural-too-many"
    (runMany [ CheckedCBinding sha0 ("s" ++ show i) "int32->void" ["int32"]
             | i <- [0 .. 8 :: Int] ] bothModule) "1..8"
  expectLeft "plural-partial-consumption"
    (runMany [intptrB, uintptrB] (intptrCase (pFormal "int")))
    "uintptr_example"
  expectLeft "plural-unused-singular"
    (runOne uintptrB plainModule) "not used"
  -- (-) singular door never supplies a two-symbol companion: the
  -- second call keeps the generic unsupported refusal.
  expectLeft "singular-two-calls"
    (runOne intptrB bothModule) "uintptr_example"
  expectLeft "no-binding-ptr"
    (runPlain (intptrCase [])) ""
  putStrLn "JvmProductionCheckedPtrVoidCheck: ok"
