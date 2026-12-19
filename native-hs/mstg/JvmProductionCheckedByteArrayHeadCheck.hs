-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the pinned checked-C byte-array-head lane
-- (@uint8*->uint8@, @ccall unsafe@) through the public emitter only
-- ('lowerProductionArchiveWithCheckedC' \/ 'parseCheckedCBinding').
--
-- * Regression: the exact @uint8*->uint8@ binding previously
--   refused ("signature is not canonical" for the pointer lemma /
--   "is not a ccall unsafe static function" routing). It now lowers
--   synchronously emitting
--   @MallocOps.invokeCheckedCUint8ByteArray(String,String,String,Object,long)long@
--   with the carrier uncast onto the @Object@ parameter (no
--   @ByteArray@ checkcast: a same-rep non-ByteArray runtime carrier
--   must reach the RTS @instanceof@ refusal, not a raw
--   @ClassCastException@) and an explicit zero byte offset,
--   returning a zero-extended @word8@. Regression for that fault:
--   the emitted class previously carried a @ByteArray@ checkcast
--   constant before the call, which @headForbidden@ now refuses.
-- * Positive: exact parse; case-scrutinee and tail shapes with a
--   positively recorded @unlifted@ formal; the unchanged value and
--   void grammars still parse.
-- * Negative: every other pointer spelling\/width\/result refused
--   at parse; @safe@\\/@capi@\\/non-function shapes, @addr@\\/@lifted@
--   formal carriers, unrecorded-rep variables, literal carriers
--   (address, number, rubbish), wrong result reps, wrong arity,
--   missing state token, forged parameter lists, symbol mismatch,
--   and no binding at all refuse fail-closed.
--
-- Run standalone:
-- ghc --make -Wall -Werror -inative-hs/mstg -inative-hs/driver -inative-hs/jstg -inative-hs/codegen JvmProductionCheckedByteArrayHeadCheck.hs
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
unitName = "main"; moduleName = "CheckedByteArrayHeadCheck"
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
entryFormals :: [MstgBinder] -> [MstgBinder]
entryFormals [] = [b "token" ["void"] 42]
entryFormals xs = xs
rwArg :: MstgArg
rwArg = MVarArg rwId
baId :: MstgIdent
baId = loc "ba" 0
baArg :: MstgArg
baArg = MVarArg baId
lit :: String -> String -> MstgArg
lit t r = MLitArg (NumberLit t r)
fs :: String -> String -> String -> Bool -> MstgOp
fs conv safety label isFun = MForeignStatic conv safety label isFun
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
headBinding :: CheckedCBinding
headBinding = CheckedCBinding sha0 "head_bytearray" "uint8*->uint8" ["uint8*"]
headDesc, voidDesc :: String
headDesc = "(Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;Ljava/lang/Object;J)J"
voidDesc = "(Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;[J)V"
headNeedles :: [String]
headNeedles =
  [ "ghcjvm/rts/MallocOps", "invokeCheckedCUint8ByteArray", headDesc
  , "head_bytearray", "uint8*->uint8" ]
headForbidden :: [String]
headForbidden = ["invokeCheckedCValueSafe", "invokeCheckedCNullaryVoidSafe", voidDesc
  , "ghcjvm/rts/ByteArray"]
unsafeHead :: MstgOp
unsafeHead = fs "ccall" "unsafe" "head_bytearray" True
baFormal :: [MstgBinder]
baFormal = [b "ba" ["unlifted"] 0]
main :: IO ()
main = do
  -- (+) grammar: only the exact pinned spelling parses.
  expectParseOk "parse-head"
    (sha0 ++ ":head_bytearray:uint8*->uint8") headBinding
  expectParseOk "parse-value-unchanged"
    (sha0 ++ ":add64:uint8->uint8")
    (CheckedCBinding sha0 "add64" "uint8->uint8" ["uint8"])
  expectParseOk "parse-void-unchanged"
    (sha0 ++ ":old_zero:void->void")
    (CheckedCBinding sha0 "old_zero" "void->void" [])
  -- (-) grammar: pointer spellings, widths, results fail closed.
  mapM_ (\(label2, sig, needle) -> expectParseLeft label2
    (sha0 ++ ":head_bytearray:" ++ sig) needle)
    [ ("parse-ptr-too-many-stars", "uint8**->uint8", "parameters must be")
    , ("parse-ptr-wide", "uint16*->uint8", "parameters must be")
    , ("parse-ptr-result-wide", "uint8*->uint16", "parameters must be")
    , ("parse-ptr-result-signed", "uint8*->int8", "parameters must be")
    , ("parse-ptr-to-void", "uint8*->void", "parameters must be")
    , ("parse-ptr-second-param", "uint8,uint8*->uint8", "parameters must be")
    , ("parse-voidptr", "void**->uint8", "parameters must be")
    , ("parse-ptr-spaced", "uint8* ->uint8", "whitespace") ]
  -- (+) regression/positive: scrutinee and tail unsafe shapes.
  expectCall "case-head"
    (runChecked headBinding (mkCase unsafeHead [baArg, rwArg] ["word8"] baFormal))
    headNeedles headForbidden
  expectCall "tail-head"
    (runChecked headBinding (mkTail unsafeHead [baArg, rwArg] ["word8"] baFormal))
    headNeedles headForbidden
  -- (-) safety\\/convention\\/function shape never rewrites to safe.
  expectLeft "safe-head"
    (runChecked headBinding (mkCase (fs "ccall" "safe" "head_bytearray" True)
      [baArg, rwArg] ["word8"] baFormal)) "is not a ccall unsafe static function"
  expectLeft "safe-head-tail"
    (runChecked headBinding (mkTail (fs "ccall" "safe" "head_bytearray" True)
      [baArg, rwArg] ["word8"] baFormal)) "is not a ccall unsafe static function"
  expectLeft "capi-head"
    (runChecked headBinding (mkCase (fs "capi" "unsafe" "head_bytearray" True)
      [baArg, rwArg] ["word8"] baFormal)) "is not a ccall unsafe static function"
  expectLeft "nonfunction-head"
    (runChecked headBinding (mkCase (fs "ccall" "unsafe" "head_bytearray" False)
      [baArg, rwArg] ["word8"] baFormal)) "is not a ccall unsafe static function"
  -- (-) carrier proof: wrong reps, unknown rep, literals refuse.
  expectLeft "addr-carrier"
    (runChecked headBinding (mkCase unsafeHead [baArg, rwArg] ["word8"]
      [b "ba" ["addr"] 0])) "want unlifted (ByteArray#)"
  expectLeft "lifted-carrier"
    (runChecked headBinding (mkCase unsafeHead [baArg, rwArg] ["word8"]
      [b "ba" ["lifted"] 0])) "want unlifted (ByteArray#)"
  expectLeft "unknown-rep-carrier"
    (runChecked headBinding (mkCase unsafeHead
      [MVarArg (loc "ghost" 99), rwArg] ["word8"] baFormal))
    "no positively recorded rep"
  expectLeft "nulladdr-carrier"
    (runChecked headBinding (mkCase unsafeHead
      [MLitArg NullAddrLit, rwArg] ["word8"] baFormal))
    "must be a ByteArray# variable"
  expectLeft "number-carrier"
    (runChecked headBinding (mkCase unsafeHead
      [lit "word8" "7", rwArg] ["word8"] baFormal))
    "must be a ByteArray# variable"
  expectLeft "rubbish-carrier"
    (runChecked headBinding (mkCase unsafeHead
      [MLitArg (RubbishLit [MstgRep "unlifted"]), rwArg] ["word8"] baFormal))
    "must be a ByteArray# variable"
  -- (-) result identity, arity, token, forged bindings, symbol.
  expectLeft "signed-result"
    (runChecked headBinding (mkCase unsafeHead [baArg, rwArg] ["int8"] baFormal))
    "want [word8]"
  expectLeft "wide-result"
    (runChecked headBinding (mkCase unsafeHead [baArg, rwArg] ["word16"] baFormal))
    "want [word8]"
  expectLeft "extra-operand"
    (runChecked headBinding (mkCase unsafeHead [baArg, baArg, rwArg] ["word8"] baFormal))
    "want 1"
  expectLeft "zero-operand"
    (runChecked headBinding (mkCase unsafeHead [rwArg] ["word8"] baFormal))
    "want 1"
  expectLeft "missing-token"
    (runChecked headBinding (mkCase unsafeHead [baArg] ["word8"] baFormal))
    "missing state token"
  expectLeft "forged-empty-params"
    (runChecked (CheckedCBinding sha0 "head_bytearray" "uint8*->uint8" [])
      (mkCase unsafeHead [baArg, rwArg] [] baFormal)) "arity"
  expectLeft "forged-value-params"
    (runChecked (CheckedCBinding sha0 "head_bytearray" "uint8*->uint8" ["uint8"])
      (mkCase unsafeHead [baArg, rwArg] [] baFormal)) "want uint8"
  expectLeft "symbol-mismatch"
    (runChecked (CheckedCBinding sha0 "other_head" "uint8*->uint8" ["uint8*"])
      (mkCase unsafeHead [baArg, rwArg] ["word8"] baFormal))
    "unsupported foreign call"
  expectLeft "no-binding"
    (runPlain (mkCase unsafeHead [baArg, rwArg] ["word8"] baFormal))
    "unsupported foreign call"
  putStrLn "JvmProductionCheckedByteArrayHeadCheck: ok"
