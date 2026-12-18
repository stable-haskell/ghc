-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for integer-returning checked-C companion calls
-- (slot checked-result76), through the public emitter only
-- ('lowerProductionArchiveWithCheckedC' \/ 'parseCheckedCBinding').
--
-- * Regression: the six upstream @PrimFFI{Int,Word}{8,16,32}@
--   shapes (@ccall@ default-safe, ten narrow operands, one narrow
--   result) were refused by the old void-only grammar. They now
--   lower as safe terminal transfers emitting
--   @MallocOps.invokeCheckedCValueSafe(Fiber,String,String,String,[J)I@,
--   the @int@ being only the RTS suspension status, with the answer
--   staged by the RTS in the safe worker word return lane.
-- * Positive: the exact captured shapes (ten literal operands in a
--   multi-case scrutinee, @int8@ and @word8@ lanes), tail-position
--   calls with literal and recorded-formal operands, a let-bound
--   operand, a mixed-width call, grammar parsing of the new shapes,
--   and the unchanged old void\/@unsafe@ path.
-- * Negative: 11 parameters, out-of-grammar lanes\/results, spaces,
--   @unsafe@\/@capi@\/non-function spellings of a value binding,
--   wrong result reps, short arity, wrong-lane or unrecorded
--   operands, a non-token state argument, a mismatched symbol, a
--   value call with no binding, a supplied-but-unused binding, and
--   a binding naming an existing table row, transfer family or
--   special RTS family (@fork@, @sigsuspend@, @sin@, @sqrt@,
--   @forkProcess@, @createAdjustor@), and a @putchar@ binding on
--   either the value or the void grammar (the registered
--   @LibcStdioOps.putchar@ builtin is reserved in both), all
--   refuse fail-closed, while the same shapes under an ordinary
--   non-builtin symbol still pass.
--
-- Run standalone:
-- ghc --make -inative-hs/mstg -inative-hs/driver -inative-hs/jstg -inative-hs/codegen JvmProductionCheckedResult76Check.hs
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
unitName = "main"; moduleName = "CheckedResult76Check"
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
-- A production top-level reentrant function has positive arity.
entryFormals :: [MstgBinder] -> [MstgBinder]
entryFormals [] = [b "token" ["void"] 42]
entryFormals xs = xs

rwArg :: MstgArg
rwArg = MVarArg rwId
lit :: String -> String -> MstgArg
lit t r = MLitArg (NumberLit t r)
fs :: String -> String -> String -> MstgOp
fs conv safety label = MForeignStatic conv safety label True
-- | Tail-position module: entry body is the foreign op itself.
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
-- | Captured multi-case scrutinee module (the production shape):
-- entry -> case foreign of (# ds #) -> 41.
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
-- | Let-bound operand module: entry x -> let a = 5 (int8) in
-- call(a, x, realWorld#) in tail position.
mkLet :: MstgModule
mkLet = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    aId = loc "a" 20
    xId = loc "x" 0
    letBind = MstgBind (b "a" ["int8"] 20)
      (MThunk (MLit (NumberLit "int8" "5")))
    call = MOp (fs "ccall" "safe" "add2_int8")
      [MVarArg aId, MVarArg xId, rwArg] [MstgRep "int8"] Nothing
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] [b "x" ["int8"] 0]
        (MLet False [letBind] call)
        (Just [MstgRep "int8"]) Nothing)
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
int8Binding, word8Binding, add2Binding, mixedBinding, oldVoidBinding
  :: CheckedCBinding
int8Binding = CheckedCBinding sha0 "add_all_int8"
  (sigOf (replicate 10 "int8") "int8") (replicate 10 "int8")
word8Binding = CheckedCBinding sha0 "add_all_word8"
  (sigOf (replicate 10 "uint8") "uint8") (replicate 10 "uint8")
add2Binding = CheckedCBinding sha0 "add2_int8"
  (sigOf ["int8", "int8"] "int8") ["int8", "int8"]
mixedBinding = CheckedCBinding sha0 "add_mixed"
  (sigOf ["int8", "uint16", "int32"] "uint32") ["int8", "uint16", "int32"]
oldVoidBinding = CheckedCBinding sha0 "old_add"
  (sigOf ["int8", "int32"] "void") ["int8", "int32"]
putcharValueBinding, putcharVoidBinding, emitCharValueBinding
  , emitCharVoidBinding :: CheckedCBinding
putcharValueBinding = CheckedCBinding sha0 "putchar"
  (sigOf ["int8"] "int8") ["int8"]
putcharVoidBinding = CheckedCBinding sha0 "putchar"
  (sigOf ["int8"] "void") ["int8"]
emitCharValueBinding = CheckedCBinding sha0 "emit_char"
  (sigOf ["int8"] "int8") ["int8"]
emitCharVoidBinding = CheckedCBinding sha0 "emit_char"
  (sigOf ["int8"] "void") ["int8"]
valueDesc :: String
valueDesc =
  "(Lghcjvm/rts/Fiber;Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;[J)I"
voidDesc :: String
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
litArgs :: String -> Int -> [MstgArg]
litArgs rep n = [lit rep (show i) | i <- [0 .. n - 1]]
main :: IO ()
main = do
  -- (+) grammar: new value shapes and the old void shapes parse.
  expectParseOk "parse-int8x10"
    (sha0 ++ ":add_all_int8:" ++ sigOf (replicate 10 "int8") "int8") int8Binding
  expectParseOk "parse-word8x10"
    (sha0 ++ ":add_all_word8:" ++ sigOf (replicate 10 "uint8") "uint8") word8Binding
  expectParseOk "parse-old-void"
    (sha0 ++ ":old_add:" ++ sigOf ["int8", "int32"] "void") oldVoidBinding
  expectParseOk "parse-old-void-zero"
    (sha0 ++ ":old_zero:void->void")
    (CheckedCBinding sha0 "old_zero" "void->void" [])
  -- (-) grammar: arity, lanes, result, and spacing fail closed.
  expectParseLeft "parse-11-params"
    (sha0 ++ ":add_all_int8:" ++ sigOf (replicate 11 "int8") "int8") "1..10"
  expectParseOk "parse-int64-value-param"
    (sha0 ++ ":add64:int64->int8")
    (CheckedCBinding sha0 "add64" "int64->int8" ["int64"])
  expectParseLeft "parse-uint64-result"
    (sha0 ++ ":add8:int8->uint64") "result must be"
  expectParseLeft "parse-space"
    (sha0 ++ ":add8:int8, int8->int8") "whitespace"
  -- (+) regression/positive: captured multi-case scrutinee shapes,
  -- ten literal operands, signed and unsigned lanes.
  expectCall "case-int8x10"
    (runChecked int8Binding (mkCase (fs "ccall" "safe" "add_all_int8")
      (litArgs "int8" 10 ++ [rwArg]) ["int8"] []))
    (valueNeedles int8Binding) [voidDesc]
  expectCall "case-word8x10"
    (runChecked word8Binding (mkCase (fs "ccall" "safe" "add_all_word8")
      (litArgs "word8" 10 ++ [rwArg]) ["word8"] []))
    (valueNeedles word8Binding) [voidDesc]
  -- (+) tail position: literals, recorded-formal variables, and a
  -- let-bound operand.
  expectCall "tail-int8x10-lits"
    (runChecked int8Binding (mkTail (fs "ccall" "safe" "add_all_int8")
      (litArgs "int8" 10 ++ [rwArg]) ["int8"] []))
    (valueNeedles int8Binding) [voidDesc]
  expectCall "tail-int8x10-vars"
    (runChecked int8Binding (mkTail (fs "ccall" "safe" "add_all_int8")
      (map varArg [0 .. 9] ++ [rwArg]) ["int8"] (formalsFor "int8" 10)))
    (valueNeedles int8Binding) [voidDesc]
  expectCall "tail-word8x10-vars"
    (runChecked word8Binding (mkTail (fs "ccall" "safe" "add_all_word8")
      (map varArg [0 .. 9] ++ [rwArg]) ["word8"] (formalsFor "word8" 10)))
    (valueNeedles word8Binding) [voidDesc]
  expectCall "tail-let-bound"
    (runChecked add2Binding mkLet)
    (valueNeedles add2Binding) [voidDesc]
  -- (+) mixed widths ride their own lanes; uintN result is wordN.
  expectCall "tail-mixed"
    (runChecked mixedBinding (mkTail (fs "ccall" "safe" "add_mixed")
      [lit "int8" "1", varArg 0, lit "int32" "3", rwArg]
      ["word32"] [b "a0" ["word16"] 0]))
    (valueNeedles mixedBinding) [voidDesc]
  -- (+) old void grammar and unsafe semantics are unchanged.
  expectCall "old-void-unsafe"
    (runChecked oldVoidBinding (mkCase (fs "ccall" "unsafe" "old_add")
      [lit "int8" "1", lit "int32" "2", rwArg] [] []))
    ["invokeCheckedC", voidDesc] ["invokeCheckedCValueSafe"]
  -- (-) wrong safety\/convention\/shape for a value binding.
  expectLeft "value-unsafe"
    (runChecked int8Binding (mkTail (fs "ccall" "unsafe" "add_all_int8")
      (litArgs "int8" 10 ++ [rwArg]) ["int8"] [])) "ccall safe"
  expectLeft "value-capi"
    (runChecked int8Binding (mkTail (fs "capi" "safe" "add_all_int8")
      (litArgs "int8" 10 ++ [rwArg]) ["int8"] [])) "ccall safe"
  expectLeft "value-nonfunction"
    (runChecked int8Binding (mkTail
      (MForeignStatic "ccall" "safe" "add_all_int8" False)
      (litArgs "int8" 10 ++ [rwArg]) ["int8"] [])) "ccall safe"
  expectLeft "value-no-binding"
    (runPlain (mkTail (fs "ccall" "safe" "add_all_int8")
      (litArgs "int8" 10 ++ [rwArg]) ["int8"] [])) ""
  expectLeft "value-builtin-collision"
    (runChecked (int8Binding { ccbSymbol = "isatty" })
      (mkTail (fs "ccall" "safe" "isatty")
        (litArgs "int8" 10 ++ [rwArg]) ["int8"] [])) "existing RTS builtin"
  -- (-) regression: a value binding must never preempt an existing
  -- transfer or special RTS family. @fork@\/@sigsuspend@ are claimed
  -- (and refused in their own shapes) by their primTransfer
  -- recognizers; @sin@\/@sqrt@\/@forkProcess@\/@createAdjustor@ are
  -- refused by the checked guard's shared recognition. Before the
  -- fix every one of these was accepted as a checked-C value call.
  expectLeft "value-fork-family"
    (runChecked (int8Binding { ccbSymbol = "fork" })
      (mkTail (fs "ccall" "safe" "fork")
        (litArgs "int8" 10 ++ [rwArg]) ["int8"] [])) "foreign-fork"
  expectLeft "value-sigsuspend-family"
    (runChecked (int8Binding { ccbSymbol = "sigsuspend" })
      (mkTail (fs "ccall" "safe" "sigsuspend")
        (litArgs "int8" 10 ++ [rwArg]) ["int8"] [])) "foreign-suspend"
  expectLeft "value-sin-family"
    (runChecked (int8Binding { ccbSymbol = "sin" })
      (mkTail (fs "ccall" "safe" "sin")
        (litArgs "int8" 10 ++ [rwArg]) ["int8"] [])) "refusing checked path"
  expectLeft "value-sqrt-family"
    (runChecked (int8Binding { ccbSymbol = "sqrt" })
      (mkTail (fs "ccall" "safe" "sqrt")
        (litArgs "int8" 10 ++ [rwArg]) ["int8"] [])) "refusing checked path"
  expectLeft "value-forkProcess-family"
    (runChecked (int8Binding { ccbSymbol = "forkProcess" })
      (mkTail (fs "ccall" "safe" "forkProcess")
        (litArgs "int8" 10 ++ [rwArg]) ["int8"] []))
    "unsupported foreign call forkProcess"
  expectLeft "value-createAdjustor-family"
    (runChecked (int8Binding { ccbSymbol = "createAdjustor" })
      (mkTail (fs "ccall" "safe" "createAdjustor")
        (litArgs "int8" 10 ++ [rwArg]) ["int8"] [])) "refusing checked path"
  -- (-) regression: the registered @putchar@ builtin (see Note
  -- [putchar via LibcStdioOps]) is reserved from both checked
  -- grammars. Before the fix a companion naming @putchar@ was
  -- accepted on the value path (safe terminal transfer) and on
  -- the void path (synchronous checked call), preempting the
  -- dedicated @LibcStdioOps.putchar@ family. The identical
  -- shapes under an ordinary non-builtin symbol still pass.
  expectLeft "value-putchar-collision"
    (runChecked putcharValueBinding (mkTail (fs "ccall" "safe" "putchar")
      [lit "int8" "65", rwArg] ["int8"] [])) "existing RTS builtin"
  expectLeft "void-putchar-collision"
    (runChecked putcharVoidBinding (mkCase (fs "ccall" "unsafe" "putchar")
      [lit "int8" "65", rwArg] [] [])) "existing RTS builtin"
  expectCall "value-nonbuiltin-sameshape"
    (runChecked emitCharValueBinding (mkTail (fs "ccall" "safe" "emit_char")
      [lit "int8" "65", rwArg] ["int8"] []))
    (valueNeedles emitCharValueBinding) [voidDesc]
  expectCall "void-nonbuiltin-sameshape"
    (runChecked emitCharVoidBinding (mkCase (fs "ccall" "unsafe" "emit_char")
      [lit "int8" "65", rwArg] [] []))
    ["invokeCheckedC", voidDesc] ["invokeCheckedCValueSafe"]
  expectLeft "value-symbol-mismatch"
    (runChecked int8Binding (mkTail (fs "ccall" "safe" "add_all_word8")
      (litArgs "word8" 10 ++ [rwArg]) ["word8"] [])) ""
  expectLeft "value-unused-binding"
    (runChecked word8Binding (mkTail (fs "ccall" "safe" "add_all_int8")
      (litArgs "int8" 10 ++ [rwArg]) ["int8"] [])) ""
  -- (-) result reps, arity, lanes, and state token fail closed.
  expectLeft "value-wrong-result-rep"
    (runChecked word8Binding (mkTail (fs "ccall" "safe" "add_all_word8")
      (litArgs "word8" 10 ++ [rwArg]) ["int8"] [])) "result reps"
  expectLeft "value-empty-result-rep"
    (runChecked int8Binding (mkTail (fs "ccall" "safe" "add_all_int8")
      (litArgs "int8" 10 ++ [rwArg]) [] [])) ""
  expectLeft "value-short-arity"
    (runChecked int8Binding (mkTail (fs "ccall" "safe" "add_all_int8")
      (litArgs "int8" 9 ++ [rwArg]) ["int8"] [])) "arity"
  expectLeft "value-wrong-var-lane"
    (runChecked int8Binding (mkTail (fs "ccall" "safe" "add_all_int8")
      (varArg 0 : litArgs "int8" 9 ++ [rwArg]) ["int8"]
      [b "a0" ["int16"] 0])) "variable rep int16: want int8"
  expectLeft "value-wrong-lit-lane"
    (runChecked int8Binding (mkTail (fs "ccall" "safe" "add_all_int8")
      (lit "word8" "0" : litArgs "int8" 9 ++ [rwArg]) ["int8"] []))
    "literal type word8: want int8"
  expectLeft "value-unrecorded-var"
    (runChecked int8Binding (mkTail (fs "ccall" "safe" "add_all_int8")
      (varArg 0 : litArgs "int8" 9 ++ [rwArg]) ["int8"] []))
    "no positively recorded rep"
  expectLeft "value-nontoken-state"
    (runChecked int8Binding (mkTail (fs "ccall" "safe" "add_all_int8")
      (litArgs "int8" 10 ++ [varArg 0]) ["int8"] [b "a0" ["int8"] 0]))
    "missing state token"
  putStrLn "JvmProductionCheckedResult76Check: ok"
