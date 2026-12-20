-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for default-safe nullary checked-C void calls
-- (T7040 @printx@, t25150 @hello@), through the public emitter only
-- ('lowerProductionArchiveWithCheckedC' \/ 'parseCheckedCBinding').
--
-- * Regression: a @void->void@ binding under the Haskell default
--   @ccall safe@ was refused as "not a ccall unsafe static
--   function". It now lowers as a safe terminal transfer emitting
--   @MallocOps.invokeCheckedCNullaryVoidSafe(Fiber,String,String,String,[J)I@
--   with an empty operand array, frame installed before the call.
-- * Positive: captured case-scrutinee and tail shapes under
--   @safe@; the non-nullary signed void door under @safe@
--   (@int8->void@, its own @invokeCheckedCVoidSafe@ safe terminal
--   transfer, distinct from both the nullary door and the
--   synchronous door); the unchanged @unsafe@ synchronous door
--   (T22012 shape, and the @unsafe@ spelling of the non-nullary
--   signed void binding, never rewritten to @safe@); the unchanged
--   value door under @safe@.
-- * Negative: @capi@\/non-function\/@interruptible@ spellings of the
--   nullary binding and of the non-nullary signed void binding, an
--   extra operand, a non-token state argument, wrong result reps, builtin
--   collisions (@isatty@, @putchar@, @sin@), symbol mismatch, a
--   supplied-but-unused binding, and no binding at all.
--
-- Run standalone:
-- ghc --make -Wall -Werror -inative-hs/mstg -inative-hs/driver -inative-hs/jstg -inative-hs/codegen JvmProductionCheckedNullaryVoidCheck.hs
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
    parseCheckedCBinding )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "main"; moduleName = "CheckedNullaryVoidCheck"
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
mkTailVoid :: MstgOp -> [MstgArg] -> MstgModule
mkTailVoid op args = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] [b "token" ["void"] 42]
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
nullaryBinding, int8VoidBinding, valueBinding :: CheckedCBinding
nullaryBinding = CheckedCBinding sha0 "printx" "void->void" []
int8VoidBinding = CheckedCBinding sha0 "printx" "int8->void" ["int8"]
valueBinding = CheckedCBinding sha0 "add_one" "int8->int8" ["int8"]
safeDesc, syncDesc, valueDesc :: String
safeDesc = "(Lghcjvm/rts/Fiber;Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;[J)I"
syncDesc = "(Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;[J)V"
valueDesc = "(Lghcjvm/rts/Fiber;Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;[J)I"
nullaryNeedles :: [String]
nullaryNeedles = [ "ghcjvm/rts/MallocOps", "invokeCheckedCNullaryVoidSafe", safeDesc
                 , "ghcjvm/rts/ContinueResume", "clearResultBank"
                 , "printx", "void->void" ]
safeVoidNeedles :: [String]
safeVoidNeedles = [ "ghcjvm/rts/MallocOps", "invokeCheckedCVoidSafe", safeDesc
                  , "ghcjvm/rts/ContinueResume", "clearResultBank"
                  , "printx", "int8->void" ]
safeVoidForbidden :: [String]
safeVoidForbidden =
  ["invokeCheckedCNullaryVoidSafe", "invokeCheckedCValueSafe", syncDesc]
main :: IO ()
main = do
  -- (+) / (-) grammar: only the canonical nullary text parses.
  expectParseOk "parse-nullary" (sha0 ++ ":printx:void->void") nullaryBinding
  expectParseLeft "parse-empty-params" (sha0 ++ ":printx:->void") "checked C binding: parameters must be int8/int16/int32/int64"
  expectParseLeft "parse-void-mixed" (sha0 ++ ":printx:void,int8->void") "parameters must be"
  -- (+) regression/positive: default-safe nullary void, case + tail.
  expectCall "case-safe-nullary"
    (runChecked nullaryBinding (mkCase (fs "ccall" "safe" "printx") [rwArg] [] []))
    nullaryNeedles [syncDesc, "invokeCheckedCValueSafe", "invokeCheckedCVoidSafe"]
  expectCall "tail-safe-nullary"
    (runChecked nullaryBinding (mkTailVoid (fs "ccall" "safe" "printx") [rwArg]))
    nullaryNeedles [syncDesc, "invokeCheckedCValueSafe", "invokeCheckedCVoidSafe"]
  -- (+) existing unsafe door unchanged (the T22012 shape).
  expectCall "case-unsafe-nullary"
    (runChecked nullaryBinding (mkCase (fs "ccall" "unsafe" "printx") [rwArg] [] []))
    ["invokeCheckedC", syncDesc] ["invokeCheckedCNullaryVoidSafe", "invokeCheckedCValueSafe"]
  -- (+) existing value door unchanged and distinct.
  expectCall "case-safe-value"
    (runChecked valueBinding (mkCase (fs "ccall" "safe" "add_one")
      [lit "int8" "1", rwArg] ["int8"] []))
    ["invokeCheckedCValueSafe", valueDesc]
    ["invokeCheckedCNullaryVoidSafe", "invokeCheckedCVoidSafe", syncDesc]
  -- (-) wrong convention\/safety\/function shape for the nullary binding.
  expectLeft "nullary-capi"
    (runChecked nullaryBinding (mkCase (fs "capi" "safe" "printx") [rwArg] [] [])) "ccall safe"
  expectLeft "nullary-nonfunction"
    (runChecked nullaryBinding (mkCase
      (MForeignStatic "ccall" "safe" "printx" False) [rwArg] [] [])) "ccall safe"
  expectLeft "nullary-interruptible"
    (runChecked nullaryBinding (mkCase (fs "ccall" "interruptible" "printx") [rwArg] [] []))
    "ccall safe"
  -- (+) non-nullary signed void under safe: its own safe terminal
  -- transfer, never the nullary door, never the synchronous door.
  expectCall "int8void-safe"
    (runChecked int8VoidBinding (mkCase (fs "ccall" "safe" "printx")
      [lit "int8" "1", rwArg] [] []))
    safeVoidNeedles safeVoidForbidden
  -- (+) unchanged unsafe spelling: synchronous door, never safe.
  expectCall "int8void-unsafe-sync"
    (runChecked int8VoidBinding (mkCase (fs "ccall" "unsafe" "printx")
      [lit "int8" "1", rwArg] [] []))
    ["ghcjvm/rts/MallocOps", "invokeCheckedC", syncDesc, "printx", "int8->void"]
    ["invokeCheckedCVoidSafe", "invokeCheckedCNullaryVoidSafe",
     "invokeCheckedCValueSafe"]
  -- (-) adversarial spellings of the non-nullary signed void binding.
  expectLeft "int8void-capi"
    (runChecked int8VoidBinding (mkCase (fs "capi" "safe" "printx")
      [lit "int8" "1", rwArg] [] [])) "ccall safe"
  expectLeft "int8void-nonfunction"
    (runChecked int8VoidBinding (mkCase
      (MForeignStatic "ccall" "safe" "printx" False)
      [lit "int8" "1", rwArg] [] [])) "ccall safe"
  expectLeft "int8void-interruptible"
    (runChecked int8VoidBinding (mkCase
      (fs "ccall" "interruptible" "printx")
      [lit "int8" "1", rwArg] [] [])) "ccall safe"
  -- (-) exact-ABI violations fail closed.
  expectLeft "nullary-extra-operand"
    (runChecked nullaryBinding (mkCase (fs "ccall" "safe" "printx")
      [lit "int8" "1", rwArg] [] [])) "arity"
  expectLeft "nullary-nontoken-state"
    (runChecked nullaryBinding (mkCase (fs "ccall" "safe" "printx")
      [MVarArg (loc "a0" 0)] [] [b "a0" ["int8"] 0])) "missing state token"
  expectLeft "nullary-wrong-result-rep"
    (runChecked nullaryBinding (mkCase (fs "ccall" "safe" "printx")
      [rwArg] ["int8"] [])) "result reps"
  -- (-) builtin collisions and binding discipline.
  expectLeft "nullary-builtin-collision"
    (runChecked (nullaryBinding { ccbSymbol = "isatty" })
      (mkCase (fs "ccall" "safe" "isatty") [rwArg] [] [])) "existing RTS builtin"
  expectLeft "nullary-putchar-collision"
    (runChecked (nullaryBinding { ccbSymbol = "putchar" })
      (mkCase (fs "ccall" "safe" "putchar") [rwArg] [] [])) "existing RTS builtin"
  expectLeft "nullary-sin-collision"
    (runChecked (nullaryBinding { ccbSymbol = "sin" })
      (mkCase (fs "ccall" "safe" "sin") [rwArg] [] [])) "refusing checked path"
  expectLeft "nullary-symbol-mismatch"
    (runChecked nullaryBinding (mkCase (fs "ccall" "safe" "hello") [rwArg] [] [])) ""
  expectLeft "nullary-no-binding"
    (runPlain (mkCase (fs "ccall" "safe" "printx") [rwArg] [] [])) ""
  putStrLn "JvmProductionCheckedNullaryVoidCheck: ok"
