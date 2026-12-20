-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the checked-C operand width rule in the
-- production mstg lowering ('lowerCheckedCCall' and the checked-C
-- value transfer in @JvmProductionLower@), through the public
-- emitter only ('lowerProductionArchiveWithCheckedC').
--
-- * Regression (T12614): @foreign import ccall unsafe "foo"@ with
--   Haskell @Int@ operands (recorded rep @int@, the word-sized
--   signed lane) against the pinned CInt signature
--   @int32,...->void@ was refused with @operand 1 variable rep int:
--   want int32@. The pinned CInt ABI is @int32@; a word-sized
--   @int@ operand now lowers with an explicit signed 32-bit
--   truncation at emission (the RTS lane range check then sees an
--   in-range value), exactly the conversion the C @int@ parameter
--   performs. No other rep, lane width, or safety is admitted.
-- * Positive: @int@ variables and @int@ literals into @int32@
--   parameters on the void (@ccall unsafe@ synchronous), signed
--   void (@ccall safe@ safe terminal transfer) and value
--   (@ccall safe@) doors, at exact bounds; exact @int32@ operands
--   unchanged.
-- * Negative: @word@, @int64@, unrecorded and wrong-lane operands,
--   @int@ into @int16@\\/@uint32@, wrong result reps, and safety
--   rewrites (the @unsafe@ spelling of a value binding, and the
--   @capi@\/non-function\/@interruptible@ spellings of a
--   non-nullary signed void binding) all refuse fail-closed. The
--   @ccall safe@ spelling of a non-nullary signed void binding
--   (the T19237 shape) rides its own safe signed-void door under
--   this same width rule, distinct from the synchronous, nullary
--   and value doors.
--
-- Run standalone:
-- ghc --make -inative-hs/mstg -inative-hs/driver -inative-hs/jstg -inative-hs/codegen JvmProductionCheckedCIntWordCheck.hs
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
unitName = "main"; moduleName = "CheckedCIntWordCheck"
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
-- | Captured case-scrutinee module: entry -> case foreign of
-- (# ds #) -> 41, result reps as given.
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
-- | Tail-position module: entry -> foreign op, zero result reps.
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
-- | Tail-position value module: entry -> foreign op, result reps given.
mkTail :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkTail op args resReps formals = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] (b "token" ["void"] 42 : formals)
        (MOp op args (map MstgRep resReps) Nothing)
        (Just (map MstgRep resReps)) Nothing)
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
sha0 :: String
sha0 = replicate 64 '0'
sigOf :: [String] -> String -> String
sigOf params result = intercalate "," params ++ "->" ++ result
fooBinding, oneVoidBinding, sixteenVoidBinding, valueBinding, uintBinding
  :: CheckedCBinding
fooBinding = CheckedCBinding sha0 "foo"
  (sigOf (replicate 8 "int32") "void") (replicate 8 "int32")
oneVoidBinding = CheckedCBinding sha0 "one32" "int32->void" ["int32"]
sixteenVoidBinding = CheckedCBinding sha0 "w16" "int16->void" ["int16"]
valueBinding = CheckedCBinding sha0 "id32" "int32->int32" ["int32"]
uintBinding = CheckedCBinding sha0 "u32" "uint32->uint32" ["uint32"]
voidDesc, valueDesc :: String
voidDesc = "(Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;[J)V"
valueDesc =
  "(Lghcjvm/rts/Fiber;Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;[J)I"
voidNeedles :: CheckedCBinding -> [String]
voidNeedles binding =
  [ "ghcjvm/rts/MallocOps", "invokeCheckedC", voidDesc
  , ccbSymbol binding, ccbSignature binding ]
valueNeedles :: CheckedCBinding -> [String]
valueNeedles binding =
  [ "ghcjvm/rts/MallocOps", "invokeCheckedCValueSafe", valueDesc
  , ccbSymbol binding, ccbSignature binding ]
safeVoidNeedles :: CheckedCBinding -> [String]
safeVoidNeedles binding =
  [ "ghcjvm/rts/MallocOps", "invokeCheckedCVoidSafe", valueDesc
  , "ghcjvm/rts/ContinueResume", "clearResultBank"
  , ccbSymbol binding, ccbSignature binding ]
safeVoidForbidden :: [String]
safeVoidForbidden =
  ["invokeCheckedCNullaryVoidSafe", "invokeCheckedCValueSafe", voidDesc]
varId :: Int -> MstgIdent
varId i = loc ("a" ++ show i) (fromIntegral i)
varArg :: Int -> MstgArg
varArg = MVarArg . varId
formalsFor :: String -> Int -> [MstgBinder]
formalsFor rep n = [b ("a" ++ show i) [rep] (fromIntegral i) | i <- [0 .. n - 1]]
-- T12614 operand shape: Haskell Int literals and variables.
t12614Args :: [MstgArg]
t12614Args = [lit "int" "0", lit "int" "0", varArg 2, varArg 3]
  ++ replicate 4 (lit "int" "0") ++ [rwArg]
runMain :: IO ()
runMain = do
  expectParseOk "parse-foo8"
    (sha0 ++ ":foo:" ++ sigOf (replicate 8 "int32") "void") fooBinding
  -- Regression: T12614 shape (8 Haskell Int operands into a pinned
  -- int32 void signature), case and tail positions.
  expectCall "t12614-case"
    (runChecked fooBinding (mkCase (fs "ccall" "unsafe" "foo")
      t12614Args [] (formalsFor "int" 8)))
    (voidNeedles fooBinding) ["invokeCheckedCValueSafe"]
  expectCall "t12614-tail"
    (runChecked fooBinding (mkTailVoid (fs "ccall" "unsafe" "foo")
      t12614Args (formalsFor "int" 8)))
    (voidNeedles fooBinding) ["invokeCheckedCValueSafe"]
  -- (+) word-sized int operands at the void door; at the bounds.
  expectCall "void-int-var"
    (runChecked oneVoidBinding (mkCase (fs "ccall" "unsafe" "one32")
      [varArg 0, rwArg] [] (formalsFor "int" 1)))
    (voidNeedles oneVoidBinding) []
  expectCall "void-int-lit-max"
    (runChecked oneVoidBinding (mkCase (fs "ccall" "unsafe" "one32")
      [lit "int" "9223372036854775807", rwArg] [] []))
    (voidNeedles oneVoidBinding) []
  expectCall "void-int-lit-min"
    (runChecked oneVoidBinding (mkCase (fs "ccall" "unsafe" "one32")
      [lit "int" "-9223372036854775808", rwArg] [] []))
    (voidNeedles oneVoidBinding) []
  -- (+) exact int32 operands unchanged, both doors.
  expectCall "void-int32-var"
    (runChecked oneVoidBinding (mkCase (fs "ccall" "unsafe" "one32")
      [varArg 0, rwArg] [] (formalsFor "int32" 1)))
    (voidNeedles oneVoidBinding) []
  expectCall "void-int32-lit"
    (runChecked oneVoidBinding (mkCase (fs "ccall" "unsafe" "one32")
      [lit "int32" "-2147483648", rwArg] [] []))
    (voidNeedles oneVoidBinding) []
  -- (+) word-sized int operands at the value door.
  expectCall "value-int-var"
    (runChecked valueBinding (mkTail (fs "ccall" "safe" "id32")
      [varArg 0, rwArg] ["int32"] (formalsFor "int" 1)))
    (valueNeedles valueBinding) []
  expectCall "value-int-lit"
    (runChecked valueBinding (mkTail (fs "ccall" "safe" "id32")
      [lit "int" "4294967297", rwArg] ["int32"] []))
    (valueNeedles valueBinding) []
  expectCall "value-int32-var"
    (runChecked valueBinding (mkTail (fs "ccall" "safe" "id32")
      [varArg 0, rwArg] ["int32"] (formalsFor "int32" 1)))
    (valueNeedles valueBinding) []
  -- (-) other reps and widths refuse; no guessed narrowing.
  expectLeft "void-word-var"
    (runChecked oneVoidBinding (mkCase (fs "ccall" "unsafe" "one32")
      [varArg 0, rwArg] [] (formalsFor "word" 1)))
    "variable rep word: want int32"
  expectLeft "void-int64-var"
    (runChecked oneVoidBinding (mkCase (fs "ccall" "unsafe" "one32")
      [varArg 0, rwArg] [] (formalsFor "int64" 1)))
    "variable rep int64: want int32"
  expectLeft "void-unrecorded-var"
    (runChecked oneVoidBinding (mkCase (fs "ccall" "unsafe" "one32")
      [varArg 0, rwArg] [] []))
    "no positively recorded rep"
  expectLeft "void-int64-lit"
    (runChecked oneVoidBinding (mkCase (fs "ccall" "unsafe" "one32")
      [lit "int64" "1", rwArg] [] []))
    "literal type int64: want int32"
  expectLeft "void-word-lit"
    (runChecked oneVoidBinding (mkCase (fs "ccall" "unsafe" "one32")
      [lit "word" "1", rwArg] [] []))
    "literal type word: want int32"
  expectLeft "void-int-to-int16"
    (runChecked sixteenVoidBinding (mkCase (fs "ccall" "unsafe" "w16")
      [varArg 0, rwArg] [] (formalsFor "int" 1)))
    "variable rep int: want int16"
  expectLeft "void-int-to-int16-lit"
    (runChecked sixteenVoidBinding (mkCase (fs "ccall" "unsafe" "w16")
      [lit "int" "1", rwArg] [] []))
    "literal type int: want int16"
  expectLeft "value-int-to-uint32"
    (runChecked uintBinding (mkTail (fs "ccall" "safe" "u32")
      [varArg 0, rwArg] ["word32"] (formalsFor "int" 1)))
    "variable rep int: want word32"
  expectLeft "value-int-wrong-result"
    (runChecked valueBinding (mkTail (fs "ccall" "safe" "id32")
      [varArg 0, rwArg] ["int"] (formalsFor "int" 1)))
    "result reps"
  -- (+) T19237 shape admitted on the safe signed-void door: the
  -- word-sized @int@ operand truncates into @int32@ exactly as at
  -- the synchronous door, and the exact @int32@ operand is
  -- unchanged. Neither is the synchronous, nullary or value door.
  expectCall "void-safe-spelling"
    (runChecked oneVoidBinding (mkCase (fs "ccall" "safe" "one32")
      [varArg 0, rwArg] [] (formalsFor "int" 1)))
    (safeVoidNeedles oneVoidBinding) safeVoidForbidden
  expectCall "void-safe-int32-var"
    (runChecked oneVoidBinding (mkCase (fs "ccall" "safe" "one32")
      [varArg 0, rwArg] [] (formalsFor "int32" 1)))
    (safeVoidNeedles oneVoidBinding) safeVoidForbidden
  -- (-) adversarial spellings of the non-nullary signed void
  -- binding never rewrite to the safe signed-void door.
  expectLeft "void-safe-capi"
    (runChecked oneVoidBinding (mkCase (fs "capi" "safe" "one32")
      [varArg 0, rwArg] [] (formalsFor "int32" 1)))
    "ccall safe"
  expectLeft "void-safe-nonfunction"
    (runChecked oneVoidBinding (mkCase
      (MForeignStatic "ccall" "safe" "one32" False)
      [varArg 0, rwArg] [] (formalsFor "int32" 1)))
    "ccall safe"
  expectLeft "void-safe-interruptible"
    (runChecked oneVoidBinding (mkCase
      (fs "ccall" "interruptible" "one32")
      [varArg 0, rwArg] [] (formalsFor "int32" 1)))
    "ccall safe"
  -- (-) safety is never rewritten the other way.
  expectLeft "value-unsafe-spelling"
    (runChecked valueBinding (mkTail (fs "ccall" "unsafe" "id32")
      [varArg 0, rwArg] ["int32"] (formalsFor "int32" 1)))
    "ccall safe"
  putStrLn "JvmProductionCheckedCIntWordCheck: ok"
main :: IO ()
main = runMain
