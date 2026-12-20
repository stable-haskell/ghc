-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for checked-C non-nullary signed void calls
-- under @ccall safe@ (T19237 @expect_999 :: Int# -> IO ()@,
-- T1288 @test :: CInt -> IO ()@), through the public emitter only
-- ('lowerProductionArchiveWithCheckedC' \/ 'parseCheckedCBinding').
--
-- * Regression: a @int32->void@ binding under the Haskell default
--   @ccall safe@ was refused as "not a ccall unsafe static
--   function". It now lowers as a safe terminal transfer emitting
--   @MallocOps.invokeCheckedCVoidSafe(Fiber,String,String,String,[J)I@
--   with the operands on the long lane, frame installed before
--   the call.
-- * Positive: the T19237 (@int@ operand into @int32@) and T1288
--   (@int32@ operand) shapes in case and tail positions; exact
--   signed lanes at the bounds and at 8 operands; the unchanged
--   @unsafe@ synchronous door; the unchanged distinct nullary
--   safe and value safe doors.
-- * Negative: @capi@\/non-function\/@interruptible@ spellings,
--   arity and state-token violations, wrong result reps, wrong
--   or unrecorded operand reps, non-numeric operands, builtin
--   collisions (@isatty@, @putchar@, @sin@), symbol mismatch, no
--   binding, and forged bindings (unsigned lane, signature\/
--   parameter mismatch, nine parameters, empty parameters).
--   Safety is never rewritten across the doors.
--
-- Run standalone:
-- ghc --make -Wall -Werror -inative-hs/mstg -inative-hs/driver -inative-hs/jstg -inative-hs/codegen JvmProductionCheckedSafeVoidCheck.hs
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
    parseCheckedCBinding )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "main"; moduleName = "CheckedSafeVoidCheck"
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
-- | Captured multi-case scrutinee module (the production shape):
-- entry -> case foreign of (# ds #) -> 41, result reps as given.
mkCase :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkCase op args resReps entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon con ty 1 arity (UnboxedLayout "tuple")]
  , mstgTyCons = [], mstgExternals = [], mstgItems = [MBindGroup False [bind]] }
  where
    (con, ty, arity) = case resReps of
      [] -> (voidCon, unitTy, 0)
      _ -> (voidCon { miName = "MkSolo#" }, unitTy { miName = "Solo#" }, 1)
    scrut = MOp op args (map MstgRep resReps) Nothing
    body = MCase scrut (b "ds" resReps 9) (MMultiAlt (fromIntegral (length resReps)))
      [MstgAlt (MDataAlt con) [b "value" [rep] 10 | rep <- resReps]
        (MLit (NumberLit "int" "41"))]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] (b "token" ["void"] 42 : entryArgs) body
        (Just [MstgRep "int"]) Nothing)
-- | Tail-position module: entry token -> foreign op, zero result reps.
mkTailVoid :: MstgOp -> [MstgArg] -> [MstgBinder] -> MstgModule
mkTailVoid op args formals = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] (b "token" ["void"] 42 : formals)
        (MOp op args [] Nothing) (Just []) Nothing)
runChecked :: CheckedCBinding -> MstgModule -> Either String ProductionProgram
runChecked binding m = case lowerProductionArchiveWithCheckedC (Just binding) [] [m] of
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
sha0 :: String
sha0 = replicate 64 '0'
sigOf :: [String] -> String -> String
sigOf params result = intercalate "," params ++ "->" ++ result
t19237Binding, t1288Binding, mixedBinding, eightBinding, nullaryBinding
  , valueBinding :: CheckedCBinding
t19237Binding = CheckedCBinding sha0 "expect_999" "int32->void" ["int32"]
t1288Binding = CheckedCBinding sha0 "test" "int32->void" ["int32"]
mixedBinding = CheckedCBinding sha0 "mix4"
  "int8,int16,int32,int64->void" ["int8", "int16", "int32", "int64"]
eightBinding = CheckedCBinding sha0 "eight32"
  (sigOf (replicate 8 "int32") "void") (replicate 8 "int32")
nullaryBinding = CheckedCBinding sha0 "printx" "void->void" []
valueBinding = CheckedCBinding sha0 "add_one" "int8->int8" ["int8"]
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
varId :: Int -> MstgIdent
varId i = loc ("a" ++ show i) (fromIntegral i)
varArg :: Int -> MstgArg
varArg = MVarArg . varId
formalsFor :: String -> Int -> [MstgBinder]
formalsFor rep n = [b ("a" ++ show i) [rep] (fromIntegral i) | i <- [0 .. n - 1]]
mixedFormals :: [MstgBinder]
mixedFormals =
  [ b "a0" ["int8"] 0, b "a1" ["int16"] 1
  , b "a2" ["int32"] 2, b "a3" ["int64"] 3 ]
main :: IO ()
main = do
  -- (+) grammar: canonical signed void texts parse.
  expectParseOk "parse-int32void"
    (sha0 ++ ":expect_999:int32->void") t19237Binding
  expectParseOk "parse-mixedvoid"
    (sha0 ++ ":mix4:int8,int16,int32,int64->void") mixedBinding
  expectParseLeft "parse-unsigned-void"
    (sha0 ++ ":u32:uint32->void") "parameters must be int8/int16/int32/int64"
  expectParseLeft "parse-nine-void"
    (sha0 ++ ":n9:" ++ sigOf (replicate 9 "int32") "void") "1..8"
  -- (+) regression: T19237 shape (Int# operand, rep int, into
  -- int32) under default safe, case and tail positions.
  expectCall "t19237-case"
    (runChecked t19237Binding (mkCase (fs "ccall" "safe" "expect_999")
      [varArg 0, rwArg] [] (formalsFor "int" 1)))
    (safeVoidNeedles t19237Binding) safeVoidForbidden
  expectCall "t19237-tail"
    (runChecked t19237Binding (mkTailVoid (fs "ccall" "safe" "expect_999")
      [lit "int" "999", rwArg] []))
    (safeVoidNeedles t19237Binding) safeVoidForbidden
  -- (+) T1288 shape: exact int32 operand under default safe.
  expectCall "t1288-case"
    (runChecked t1288Binding (mkCase (fs "ccall" "safe" "test")
      [varArg 0, rwArg] [] (formalsFor "int32" 1)))
    (safeVoidNeedles t1288Binding) safeVoidForbidden
  expectCall "t1288-tail"
    (runChecked t1288Binding (mkTailVoid (fs "ccall" "safe" "test")
      [lit "int32" "-2147483648", rwArg] []))
    (safeVoidNeedles t1288Binding) safeVoidForbidden
  -- (+) every signed lane, mixed arity, and the 8-operand bound.
  expectCall "mixed-lanes"
    (runChecked mixedBinding (mkCase (fs "ccall" "safe" "mix4")
      [varArg 0, lit "int16" "2", varArg 2, lit "int64" "-4", rwArg]
      [] mixedFormals))
    (safeVoidNeedles mixedBinding) safeVoidForbidden
  expectCall "eight-operands"
    (runChecked eightBinding (mkTailVoid (fs "ccall" "safe" "eight32")
      (replicate 8 (lit "int32" "0") ++ [rwArg]) []))
    (safeVoidNeedles eightBinding) safeVoidForbidden
  -- (+) unchanged unsafe synchronous door (never rewritten safe).
  expectCall "unsafe-sync"
    (runChecked t19237Binding (mkCase (fs "ccall" "unsafe" "expect_999")
      [varArg 0, rwArg] [] (formalsFor "int" 1)))
    ["ghcjvm/rts/MallocOps", "invokeCheckedC", syncDesc, "expect_999"]
    ["invokeCheckedCVoidSafe", "invokeCheckedCNullaryVoidSafe",
     "invokeCheckedCValueSafe"]
  -- (+) unchanged distinct nullary safe and value safe doors.
  expectCall "nullary-distinct"
    (runChecked nullaryBinding (mkCase (fs "ccall" "safe" "printx")
      [rwArg] [] []))
    ["invokeCheckedCNullaryVoidSafe", safeDesc, "void->void"]
    ["invokeCheckedCVoidSafe", "invokeCheckedCValueSafe", syncDesc]
  expectCall "value-distinct"
    (runChecked valueBinding (mkCase (fs "ccall" "safe" "add_one")
      [lit "int8" "1", rwArg] ["int8"] []))
    ["invokeCheckedCValueSafe", safeDesc, "int8->int8"]
    ["invokeCheckedCVoidSafe", "invokeCheckedCNullaryVoidSafe", syncDesc]
  -- (-) wrong convention\/safety\/function shape for the binding.
  expectLeft "safevoid-capi"
    (runChecked t19237Binding (mkCase (fs "capi" "safe" "expect_999")
      [varArg 0, rwArg] [] (formalsFor "int32" 1))) "ccall safe"
  expectLeft "safevoid-nonfunction"
    (runChecked t19237Binding (mkCase
      (MForeignStatic "ccall" "safe" "expect_999" False)
      [varArg 0, rwArg] [] (formalsFor "int32" 1))) "ccall safe"
  expectLeft "safevoid-interruptible"
    (runChecked t19237Binding (mkCase
      (fs "ccall" "interruptible" "expect_999")
      [varArg 0, rwArg] [] (formalsFor "int32" 1))) "ccall safe"
  -- (-) exact-ABI violations fail closed.
  expectLeft "safevoid-arity-few"
    (runChecked t19237Binding (mkCase (fs "ccall" "safe" "expect_999")
      [rwArg] [] [])) "arity"
  expectLeft "safevoid-arity-many"
    (runChecked t19237Binding (mkCase (fs "ccall" "safe" "expect_999")
      [lit "int32" "1", lit "int32" "2", rwArg] [] [])) "arity"
  expectLeft "safevoid-missing-token"
    (runChecked t19237Binding (mkCase (fs "ccall" "safe" "expect_999")
      [lit "int32" "1"] [] [])) "missing state token"
  expectLeft "safevoid-nontoken-state"
    (runChecked t19237Binding (mkCase (fs "ccall" "safe" "expect_999")
      [lit "int32" "1", varArg 0] [] (formalsFor "int32" 1)))
    "missing state token"
  expectLeft "safevoid-wrong-result-rep"
    (runChecked t19237Binding (mkCase (fs "ccall" "safe" "expect_999")
      [varArg 0, rwArg] ["int32"] (formalsFor "int32" 1))) "result reps"
  expectLeft "safevoid-word-var"
    (runChecked t19237Binding (mkCase (fs "ccall" "safe" "expect_999")
      [varArg 0, rwArg] [] (formalsFor "word" 1)))
    "variable rep word: want int32"
  expectLeft "safevoid-int64-var"
    (runChecked t19237Binding (mkCase (fs "ccall" "safe" "expect_999")
      [varArg 0, rwArg] [] (formalsFor "int64" 1)))
    "variable rep int64: want int32"
  expectLeft "safevoid-unrecorded-var"
    (runChecked t19237Binding (mkCase (fs "ccall" "safe" "expect_999")
      [varArg 0, rwArg] [] [])) "no positively recorded rep"
  expectLeft "safevoid-word32-lit"
    (runChecked t19237Binding (mkCase (fs "ccall" "safe" "expect_999")
      [lit "word32" "1", rwArg] [] [])) "literal type word32: want int32"
  expectLeft "safevoid-int-to-int16"
    (runChecked (CheckedCBinding sha0 "w16" "int16->void" ["int16"])
      (mkCase (fs "ccall" "safe" "w16") [varArg 0, rwArg] []
        (formalsFor "int" 1))) "variable rep int: want int16"
  expectLeft "safevoid-nonnumeric"
    (runChecked t19237Binding (mkCase (fs "ccall" "safe" "expect_999")
      [MLitArg NullAddrLit, rwArg] [] [])) "signed numeric operand"
  -- (-) builtin collisions and binding discipline.
  expectLeft "safevoid-builtin-collision"
    (runChecked (t19237Binding { ccbSymbol = "isatty" })
      (mkCase (fs "ccall" "safe" "isatty") [varArg 0, rwArg] []
        (formalsFor "int32" 1))) "existing RTS builtin"
  expectLeft "safevoid-putchar-collision"
    (runChecked (t19237Binding { ccbSymbol = "putchar" })
      (mkCase (fs "ccall" "safe" "putchar") [varArg 0, rwArg] []
        (formalsFor "int32" 1))) "existing RTS builtin"
  expectLeft "safevoid-sin-collision"
    (runChecked (t19237Binding { ccbSymbol = "sin" })
      (mkCase (fs "ccall" "safe" "sin") [varArg 0, rwArg] []
        (formalsFor "int32" 1))) "ccmath"
  expectLeft "safevoid-symbol-mismatch"
    (runChecked t19237Binding (mkCase (fs "ccall" "safe" "other")
      [varArg 0, rwArg] [] (formalsFor "int32" 1))) ""
  expectLeft "safevoid-no-binding"
    (runPlain (mkCase (fs "ccall" "safe" "expect_999")
      [lit "int32" "1", rwArg] [] [])) ""
  -- (-) forged bindings never enter the safe void family, and keep
  -- the generic refusal (never rewritten to either door).
  expectLeft "forged-empty-params"
    (runChecked (CheckedCBinding sha0 "expect_999" "int32->void" [])
      (mkCase (fs "ccall" "safe" "expect_999") [varArg 0, rwArg] []
        (formalsFor "int32" 1))) "ccall unsafe"
  expectLeft "forged-unsigned-param"
    (runChecked (CheckedCBinding sha0 "expect_999" "uint32->void" ["uint32"])
      (mkCase (fs "ccall" "safe" "expect_999")
        [lit "word32" "1", rwArg] [] [])) "ccall unsafe"
  expectLeft "forged-sig-mismatch"
    (runChecked (CheckedCBinding sha0 "expect_999" "int32->void"
        ["int32", "int32"])
      (mkCase (fs "ccall" "safe" "expect_999")
        [lit "int32" "1", lit "int32" "2", rwArg] [] [])) "ccall unsafe"
  expectLeft "forged-nine-params"
    (runChecked (CheckedCBinding sha0 "expect_999"
        (sigOf (replicate 9 "int32") "void") (replicate 9 "int32"))
      (mkCase (fs "ccall" "safe" "expect_999")
        (replicate 9 (lit "int32" "0") ++ [rwArg]) [] [])) "ccall unsafe"
  putStrLn "JvmProductionCheckedSafeVoidCheck: ok"
