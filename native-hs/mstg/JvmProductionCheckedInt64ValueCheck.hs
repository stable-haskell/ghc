-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the signed @int64@ lane of the checked-C
-- value grammar in the production mstg lowering
-- ('parseCheckedCBinding' \/ 'checkedCValueResultToken' in
-- @JvmProductionLower@), through the public emitter only
-- ('lowerProductionArchiveWithCheckedC').
--
-- * Regression: the mixed-width shape
--   @int64,uint32,int64,int64->int64@ (T18527) and every general
--   @int64@-lane value shape were refused here while the driver
--   validator, the Python descriptor and the Java RTS value door
--   already admitted them. They now lower as @ccall safe@ terminal
--   transfers emitting @MallocOps.invokeCheckedCValueSafe@.
-- * Positive: @int64@ as sole parameter, as result only, into an
--   unsigned result, ten @int64@ parameters, tail and multi-case
--   scrutinee forms, literal and recorded-formal operands at the
--   exact signed bounds (@-9223372036854775808@ and
--   @9223372036854775807@), and the unchanged old void grammar.
-- * Negative: every @uint64@ lane (parsed or forged), 11 parameters,
--   an unsigned lane under the void grammar, spaced signatures,
--   @int64@ literals one past either bound or non-canonical,
--   wrong result reps, wrong-lane literal\/variable operands,
--   @unsafe@ spelling of a value binding (the safe-call restriction
--   is unchanged), and a value binding naming the reserved
--   @putchar@ builtin, all refuse fail-closed.
--
-- Run standalone:
-- ghc --make -inative-hs/mstg -inative-hs/driver -inative-hs/jstg -inative-hs/codegen JvmProductionCheckedInt64ValueCheck.hs
module Main (main) where
import Control.Monad (unless)
import Data.Char (ord)
import Data.List (intercalate, isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  ( CheckedCBinding (..), ProductionProgram (..),
    lowerProductionArchiveWithCheckedC, parseCheckedCBinding )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "main"; moduleName = "CheckedInt64ValueCheck"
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
entryFormals :: [MstgBinder] -> [MstgBinder]
entryFormals [] = [b "token" ["void"] 42]
entryFormals xs = xs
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
    entryRes = case resReps of
      [] -> "lifted"
      (r : _) -> r
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] (entryFormals formals)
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
      (MClosure "reentrant" "dont-care" [] (entryFormals entryArgs) body
        (Just [MstgRep "int"]) Nothing)
runChecked :: CheckedCBinding -> MstgModule -> Either String ProductionProgram
runChecked binding m = case lowerProductionArchiveWithCheckedC (Just binding) [] [m] of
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
t18527Binding, int64SelfBinding, int64ToWord32Binding, word8ToInt64Binding
  , tenInt64Binding, oldVoidBinding, forgedUint64Binding :: CheckedCBinding
t18527Binding = CheckedCBinding sha0 "func"
  "int64,uint32,int64,int64->int64" ["int64", "uint32", "int64", "int64"]
int64SelfBinding = CheckedCBinding sha0 "add64"
  (sigOf ["int64"] "int64") ["int64"]
int64ToWord32Binding = CheckedCBinding sha0 "mix64"
  (sigOf ["int64"] "uint32") ["int64"]
word8ToInt64Binding = CheckedCBinding sha0 "widen8"
  (sigOf ["uint8"] "int64") ["uint8"]
tenInt64Binding = CheckedCBinding sha0 "add64x10"
  (sigOf (replicate 10 "int64") "int64") (replicate 10 "int64")
oldVoidBinding = CheckedCBinding sha0 "old_add"
  (sigOf ["int64", "int32"] "void") ["int64", "int32"]
forgedUint64Binding = CheckedCBinding sha0 "forged64"
  "uint64->int64" ["uint64"]
valueDesc, voidDesc :: String
valueDesc =
  "(Lghcjvm/rts/Fiber;Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;[J)I"
voidDesc = "(Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;[J)V"
valueNeedles :: CheckedCBinding -> [String]
valueNeedles binding =
  [ "ghcjvm/rts/MallocOps", "invokeCheckedCValueSafe", valueDesc
  , "ghcjvm/rts/ContinueResume", "clearResultBank"
  , ccbSymbol binding, ccbSignature binding ]
varId :: Int -> MstgIdent
varId i = loc ("a" ++ show i) (fromIntegral i)
varArg :: Int -> MstgArg
varArg = MVarArg . varId
formalsFor :: String -> Int -> [MstgBinder]
formalsFor rep n = [b ("a" ++ show i) [rep] (fromIntegral i) | i <- [0 .. n - 1]]
mixedFormals :: [MstgBinder]
mixedFormals = [b "a0" ["int64"] 0, b "a1" ["word32"] 1
               , b "a2" ["int64"] 2, b "a3" ["int64"] 3]
t18527Lits :: [MstgArg]
t18527Lits = [lit "int64" "-9223372036854775808", lit "word32" "4294967295"
             , lit "int64" "9223372036854775807", lit "int64" "0"]
main :: IO ()
main = do
  -- (+) grammar: int64 value lanes parse; old void grammar unchanged.
  expectParseOk "parse-t18527"
    (sha0 ++ ":func:int64,uint32,int64,int64->int64") t18527Binding
  expectParseOk "parse-int64-self"
    (sha0 ++ ":add64:int64->int64") int64SelfBinding
  expectParseOk "parse-int64-to-uint32"
    (sha0 ++ ":mix64:int64->uint32") int64ToWord32Binding
  expectParseOk "parse-uint8-to-int64"
    (sha0 ++ ":widen8:uint8->int64") word8ToInt64Binding
  expectParseOk "parse-ten-int64"
    (sha0 ++ ":add64x10:" ++ sigOf (replicate 10 "int64") "int64") tenInt64Binding
  expectParseOk "parse-old-void-int64"
    (sha0 ++ ":old_add:" ++ sigOf ["int64", "int32"] "void") oldVoidBinding
  -- (-) grammar: uint64 anywhere, 11 params, cross-grammar, spaces.
  expectParseLeft "parse-uint64-param"
    (sha0 ++ ":add64:uint64->int64") "parameters must be"
  expectParseLeft "parse-uint64-result"
    (sha0 ++ ":add64:int64->uint64") "result must be"
  expectParseLeft "parse-eleven-int64"
    (sha0 ++ ":add64:" ++ sigOf (replicate 11 "int64") "int64") "1..10"
  expectParseLeft "parse-unsigned-void"
    (sha0 ++ ":add64:int64,uint32->void") "parameters must be"
  expectParseLeft "parse-spaced-int64"
    (sha0 ++ ":func:int64 ->int64") "whitespace"
  -- Regression/positive: T18527 shape lowers at the exact bounds,
  -- as literals and as recorded-formal variables, tail and case.
  expectCall "t18527-tail-lits"
    (runChecked t18527Binding (mkTail (fs "ccall" "safe" "func")
      (t18527Lits ++ [rwArg]) ["int64"] []))
    (valueNeedles t18527Binding) [voidDesc]
  expectCall "t18527-tail-vars"
    (runChecked t18527Binding (mkTail (fs "ccall" "safe" "func")
      (map varArg [0 .. 3] ++ [rwArg]) ["int64"] mixedFormals))
    (valueNeedles t18527Binding) [voidDesc]
  expectCall "t18527-case-lits"
    (runChecked t18527Binding (mkCase (fs "ccall" "safe" "func")
      (t18527Lits ++ [rwArg]) ["int64"] []))
    (valueNeedles t18527Binding) [voidDesc]
  expectCall "int64-self-lit-min"
    (runChecked int64SelfBinding (mkTail (fs "ccall" "safe" "add64")
      [lit "int64" "-9223372036854775808", rwArg] ["int64"] []))
    (valueNeedles int64SelfBinding) [voidDesc]
  expectCall "int64-self-var"
    (runChecked int64SelfBinding (mkTail (fs "ccall" "safe" "add64")
      [varArg 0, rwArg] ["int64"] (formalsFor "int64" 1)))
    (valueNeedles int64SelfBinding) [voidDesc]
  expectCall "int64-to-word32"
    (runChecked int64ToWord32Binding (mkTail (fs "ccall" "safe" "mix64")
      [lit "int64" "9223372036854775807", rwArg] ["word32"] []))
    (valueNeedles int64ToWord32Binding) [voidDesc]
  expectCall "word8-to-int64"
    (runChecked word8ToInt64Binding (mkTail (fs "ccall" "safe" "widen8")
      [varArg 0, rwArg] ["int64"] (formalsFor "word8" 1)))
    (valueNeedles word8ToInt64Binding) [voidDesc]
  expectCall "ten-int64-vars"
    (runChecked tenInt64Binding (mkTail (fs "ccall" "safe" "add64x10")
      (map varArg [0 .. 9] ++ [rwArg]) ["int64"] (formalsFor "int64" 10)))
    (valueNeedles tenInt64Binding) [voidDesc]
  -- (-) overflow: one past either signed bound, and a non-canonical
  -- spelling, refuse through the exact literal bounds (no wrap).
  expectLeft "int64-lit-above-max"
    (runChecked int64SelfBinding (mkTail (fs "ccall" "safe" "add64")
      [lit "int64" "9223372036854775808", rwArg] ["int64"] []))
    "bad numeric literal int64 9223372036854775808"
  expectLeft "int64-lit-below-min"
    (runChecked int64SelfBinding (mkTail (fs "ccall" "safe" "add64")
      [lit "int64" "-9223372036854775809", rwArg] ["int64"] []))
    "bad numeric literal int64 -9223372036854775809"
  expectLeft "int64-lit-noncanonical"
    (runChecked int64SelfBinding (mkTail (fs "ccall" "safe" "add64")
      [lit "int64" "007", rwArg] ["int64"] []))
    "bad numeric literal int64 007"
  -- (-) reps, lanes, safety, forged and reserved bindings.
  expectLeft "int64-wrong-result-rep"
    (runChecked int64SelfBinding (mkTail (fs "ccall" "safe" "add64")
      [lit "int64" "1", rwArg] ["word64"] [])) "result reps"
  expectLeft "int64-wrong-var-lane"
    (runChecked int64SelfBinding (mkTail (fs "ccall" "safe" "add64")
      [varArg 0, rwArg] ["int64"] [b "a0" ["word64"] 0]))
    "variable rep word64: want int64"
  expectLeft "int64-wrong-lit-lane"
    (runChecked int64SelfBinding (mkTail (fs "ccall" "safe" "add64")
      [lit "word64" "1", rwArg] ["int64"] []))
    "literal type word64: want int64"
  expectLeft "int64-value-unsafe"
    (runChecked int64SelfBinding (mkTail (fs "ccall" "unsafe" "add64")
      [lit "int64" "1", rwArg] ["int64"] [])) "ccall safe"
  expectLeft "forged-uint64-binding"
    (runChecked forgedUint64Binding (mkTail (fs "ccall" "safe" "forged64")
      [lit "word64" "1", rwArg] ["int64"] [])) ""
  expectLeft "int64-putchar-collision"
    (runChecked (CheckedCBinding sha0 "putchar" "int64->int64" ["int64"])
      (mkTail (fs "ccall" "safe" "putchar")
        [lit "int64" "65", rwArg] ["int64"] [])) "existing RTS builtin"
  expectLeft "t18527-short-arity"
    (runChecked t18527Binding (mkTail (fs "ccall" "safe" "func")
      (take 3 t18527Lits ++ [rwArg]) ["int64"] [])) "arity"
  putStrLn "JvmProductionCheckedInt64ValueCheck: ok"
