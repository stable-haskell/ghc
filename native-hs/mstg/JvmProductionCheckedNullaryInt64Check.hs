-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the sole nullary int64 checked-C result
-- (@void->int64@, ffi018 @HsInt64 f(void)@), through the public
-- emitter only ('lowerProductionArchiveWithCheckedC' \/
-- 'lowerProductionArchiveWithCheckedCs' \/ 'parseCheckedCBinding').
--
-- * Regression: a @void->int64@ binding under the Haskell default
--   @ccall safe@ was refused by the 1..10-parameter value grammar.
--   It now rides the existing saturated checked value transfer
--   (@MallocOps.invokeCheckedCValueSafe(Fiber,String,String,String,[J)I@)
--   with an empty @long[]@ behind the erased state token.
-- * Positive: captured case-scrutinee and tail shapes under
--   @safe@; the unchanged 1..10 value door and nullary void door.
-- * Negative: every other nullary result, mixed @void@ parameters,
--   @unsafe@/@capi@\/non-function spellings, an extra operand, a
--   non-token state argument, wrong result reps, a forged binding
--   pairing @void->int64@ with parameters, builtin collisions,
--   symbol mismatch, a supplied-but-unused binding, no binding.
--
-- Run standalone:
-- ghc --make -Wall -Werror -inative-hs/mstg -inative-hs/driver -inative-hs/jstg -inative-hs/codegen JvmProductionCheckedNullaryInt64Check.hs
module Main (main) where
import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  ( CheckedCBinding (..), ProductionProgram (..),
    lowerProductionArchive, lowerProductionArchiveWithCheckedC,
    lowerProductionArchiveWithCheckedCs, parseCheckedCBinding )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "main"; moduleName = "CheckedNullaryInt64Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon, unitTy :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
unitTy = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Unit#" Nothing Nothing
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
rwArg :: MstgArg
rwArg = MVarArg rwId
lit :: String -> String -> MstgArg
lit t r = MLitArg (NumberLit t r)
fs :: String -> String -> String -> MstgOp
fs conv safety label = MForeignStatic conv safety label True
mkTail :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkTail op args resReps formals = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    entryRes = case resReps of { [] -> "lifted"; (r : _) -> r }
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" []
        (case formals of [] -> [b "token" ["void"] 42]; xs -> xs)
        (MOp op args (map MstgRep resReps) Nothing)
        (Just [MstgRep entryRes]) Nothing)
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
      (MClosure "reentrant" "dont-care" []
        (case entryArgs of [] -> [b "token" ["void"] 42]; xs -> xs) body
        (Just [MstgRep "int"]) Nothing)
runChecked :: CheckedCBinding -> MstgModule -> Either String ProductionProgram
runChecked binding m = case lowerProductionArchiveWithCheckedC (Just binding) [] [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
runCheckedPlural :: [CheckedCBinding] -> MstgModule -> Either String ProductionProgram
runCheckedPlural bindings m = case lowerProductionArchiveWithCheckedCs bindings [] [m] of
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
nullaryBinding, valueBinding, nullaryVoidBinding :: CheckedCBinding
nullaryBinding = CheckedCBinding sha0 "f" "void->int64" []
valueBinding = CheckedCBinding sha0 "g" "int64->int64" ["int64"]
nullaryVoidBinding = CheckedCBinding sha0 "printx" "void->void" []
valueDesc, syncDesc :: String
valueDesc = "(Lghcjvm/rts/Fiber;Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;[J)I"
syncDesc = "(Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;[J)V"
nullaryNeedles :: [String]
nullaryNeedles = [ "ghcjvm/rts/MallocOps", "invokeCheckedCValueSafe", valueDesc
                 , "ghcjvm/rts/ContinueResume", "clearResultBank"
                 , "f", "void->int64" ]
nullaryForbidden :: [String]
nullaryForbidden =
  ["invokeCheckedCNullaryVoidSafe", "invokeCheckedCVoidSafe", syncDesc]
main :: IO ()
main = do
  -- (+) / (-) grammar: only the exact nullary int64 text parses.
  expectParseOk "parse-nullary-int64" (sha0 ++ ":f:void->int64") nullaryBinding
  expectParseLeft "parse-void-int32" (sha0 ++ ":f:void->int32") "parameters must be"
  expectParseLeft "parse-void-uint8" (sha0 ++ ":f:void->uint8") "parameters must be"
  expectParseLeft "parse-void-int8" (sha0 ++ ":f:void->int8") "parameters must be"
  expectParseLeft "parse-void-uint64" (sha0 ++ ":f:void->uint64") "result must be"
  expectParseLeft "parse-empty-params" (sha0 ++ ":f:->int64") "parameters must be"
  expectParseLeft "parse-void-mixed" (sha0 ++ ":f:void,int64->int64") "parameters must be"
  expectParseLeft "parse-space" (sha0 ++ ":f:void ->int64") "whitespace"
  expectParseOk "parse-old-value" (sha0 ++ ":g:int64->int64") valueBinding
  expectParseOk "parse-old-nullary-void" (sha0 ++ ":printx:void->void") nullaryVoidBinding
  -- (+) regression/positive: default-safe nullary int64, case + tail,
  -- on the saturated value transfer with an empty operand array.
  expectCall "case-safe-nullary-int64"
    (runChecked nullaryBinding (mkCase (fs "ccall" "safe" "f") [rwArg] ["int64"] []))
    nullaryNeedles nullaryForbidden
  expectCall "tail-safe-nullary-int64"
    (runChecked nullaryBinding (mkTail (fs "ccall" "safe" "f") [rwArg] ["int64"] []))
    nullaryNeedles nullaryForbidden
  -- (+) unchanged doors stay distinct.
  expectCall "tail-safe-value"
    (runChecked valueBinding (mkTail (fs "ccall" "safe" "g")
      [lit "int64" "1", rwArg] ["int64"] []))
    ["invokeCheckedCValueSafe", valueDesc, "g", "int64->int64"] nullaryForbidden
  expectCall "case-safe-nullary-void"
    (runChecked nullaryVoidBinding (mkCase (fs "ccall" "safe" "printx") [rwArg] [] []))
    ["invokeCheckedCNullaryVoidSafe", valueDesc, "printx", "void->void"]
    ["invokeCheckedCValueSafe", syncDesc]
  -- (-) wrong convention\/safety\/function shape: never rewritten.
  expectLeft "nullary-unsafe"
    (runChecked nullaryBinding (mkTail (fs "ccall" "unsafe" "f") [rwArg] ["int64"] []))
    "ccall safe"
  expectLeft "nullary-capi"
    (runChecked nullaryBinding (mkTail (fs "capi" "safe" "f") [rwArg] ["int64"] []))
    "ccall safe"
  expectLeft "nullary-nonfunction"
    (runChecked nullaryBinding (mkTail
      (MForeignStatic "ccall" "safe" "f" False) [rwArg] ["int64"] []))
    "ccall safe"
  expectLeft "nullary-interruptible"
    (runChecked nullaryBinding (mkTail (fs "ccall" "interruptible" "f") [rwArg] ["int64"] []))
    "ccall safe"
  -- (-) exact-ABI violations fail closed.
  expectLeft "nullary-extra-operand"
    (runChecked nullaryBinding (mkCase (fs "ccall" "safe" "f")
      [lit "int64" "1", rwArg] ["int64"] [])) "arity"
  expectLeft "nullary-nontoken-state"
    (runChecked nullaryBinding (mkTail (fs "ccall" "safe" "f")
      [MVarArg (loc "a0" 0)] ["int64"] [b "a0" ["int64"] 0])) "missing state token"
  expectLeft "nullary-wrong-result-rep"
    (runChecked nullaryBinding (mkTail (fs "ccall" "safe" "f") [rwArg] ["int32"] []))
    "result reps"
  expectLeft "nullary-empty-result-rep"
    (runChecked nullaryBinding (mkTail (fs "ccall" "safe" "f") [rwArg] [] []))
    "result reps"
  expectLeft "nullary-forged-params"
    (runCheckedPlural [nullaryBinding { ccbParams = ["int64"] }]
      (mkTail (fs "ccall" "safe" "f") [rwArg] ["int64"] []))
    "not a canonical checked binding"
  -- (-) builtin collisions and binding discipline.
  expectLeft "nullary-builtin-collision"
    (runChecked (nullaryBinding { ccbSymbol = "isatty" })
      (mkTail (fs "ccall" "safe" "isatty") [rwArg] ["int64"] []))
    "existing RTS builtin"
  expectLeft "nullary-putchar-collision"
    (runChecked (nullaryBinding { ccbSymbol = "putchar" })
      (mkTail (fs "ccall" "safe" "putchar") [rwArg] ["int64"] []))
    "existing RTS builtin"
  expectLeft "nullary-sin-collision"
    (runChecked (nullaryBinding { ccbSymbol = "sin" })
      (mkTail (fs "ccall" "safe" "sin") [rwArg] ["int64"] []))
    "refusing checked path"
  expectLeft "nullary-symbol-mismatch"
    (runChecked nullaryBinding (mkTail (fs "ccall" "safe" "h") [rwArg] ["int64"] [])) ""
  expectLeft "nullary-unused-binding"
    (runChecked valueBinding (mkTail (fs "ccall" "safe" "f") [rwArg] ["int64"] [])) ""
  expectLeft "nullary-no-binding"
    (runPlain (mkTail (fs "ccall" "safe" "f") [rwArg] ["int64"] [])) ""
  putStrLn "JvmProductionCheckedNullaryInt64Check: ok"
