-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the pinned checked-C pointer-identity lane
-- (@void**->uint8@, @ccall unsafe@) through the public emitter only
-- ('lowerProductionArchiveWithCheckedC' \/ 'parseCheckedCBinding').
--
-- * Regression: the exact @void**->uint8@ binding previously
--   refused at parse ("parameters must be int8/...") and at routing
--   ("is not a ccall unsafe static function" / operand rep
--   mismatch), even though the Python/Nix producer admitted the
--   pinned @arr[0] == arr[1]@ companions. It now lowers
--   synchronously emitting the carrier entry with the HsArray
--   carrier uncast onto the @Object@ parameter (no @HsArray@
--   checkcast: a same-rep non-HsArray runtime carrier must reach
--   the RTS @instanceof@ refusal, not a raw
--   @ClassCastException@) and an explicit zero offset, returning a
--   zero-extended @word8@. The emitted class must carry no
--   @HsArray@\/@ByteArray@ checkcast constant and no safe-lane
--   entry, which @identityForbidden@ refuses.
-- * Positive: exact parse; case-scrutinee and tail shapes with a
--   positively recorded @unlifted@ or @lifted@ formal; the
--   unchanged value, byte-array-head and void grammars still parse.
-- * Negative: every other double-pointer spelling\/width\/result
--   refused at parse; @safe@\\/@capi@\\/non-function shapes,
--   @addr@\\/@boxed@ formal carriers, unrecorded-rep variables,
--   literal carriers (address, number, rubbish), wrong result
--   reps, wrong arity, missing state token, forged parameter
--   lists, symbol mismatch, and no binding at all refuse
--   fail-closed.
--
-- Run standalone:
-- ghc --make -Wall -Werror -inative-hs/mstg -inative-hs/driver -inative-hs/jstg -inative-hs/codegen JvmProductionCheckedPointerIdentityCheck.hs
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
unitName = "main"; moduleName = "CheckedPointerIdentityCheck"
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
identityBinding :: CheckedCBinding
identityBinding = CheckedCBinding sha0 "is_doubleton_homogenous" "void**->uint8" ["void**"]
carrierDesc, voidDesc :: String
carrierDesc = "(Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;Ljava/lang/Object;J)J"
voidDesc = "(Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;[J)V"
identityNeedles :: [String]
identityNeedles =
  [ "ghcjvm/rts/MallocOps", "invokeCheckedCUint8ByteArray", carrierDesc
  , "is_doubleton_homogenous", "void**->uint8" ]
identityForbidden :: [String]
identityForbidden = ["invokeCheckedCValueSafe", "invokeCheckedCNullaryVoidSafe", voidDesc
  , "ghcjvm/rts/ByteArray", "ghcjvm/rts/HsArray", "invokeCheckedC\""]
unsafeIdentity :: MstgOp
unsafeIdentity = fs "ccall" "unsafe" "is_doubleton_homogenous" True
arrFormal :: [MstgBinder]
arrFormal = [b "ba" ["unlifted"] 0]
arrLiftedFormal :: [MstgBinder]
arrLiftedFormal = [b "ba" ["lifted"] 0]
main :: IO ()
main = do
  -- (+) grammar: only the exact pinned spelling parses.
  expectParseOk "parse-identity"
    (sha0 ++ ":is_doubleton_homogenous:void**->uint8") identityBinding
  expectParseOk "parse-value-unchanged"
    (sha0 ++ ":add64:uint8->uint8")
    (CheckedCBinding sha0 "add64" "uint8->uint8" ["uint8"])
  expectParseOk "parse-head-unchanged"
    (sha0 ++ ":head_bytearray:uint8*->uint8")
    (CheckedCBinding sha0 "head_bytearray" "uint8*->uint8" ["uint8*"])
  expectParseOk "parse-void-unchanged"
    (sha0 ++ ":old_zero:void->void")
    (CheckedCBinding sha0 "old_zero" "void->void" [])
  -- (-) grammar: double-pointer spellings, widths, results fail closed.
  mapM_ (\(label2, sig, needle) -> expectParseLeft label2
    (sha0 ++ ":is_doubleton_homogenous:" ++ sig) needle)
    [ ("parse-too-many-stars", "void***->uint8", "parameters must be")
    , ("parse-single-star", "void*->uint8", "parameters must be")
    , ("parse-uint8pp", "uint8**->uint8", "parameters must be")
    , ("parse-result-wide", "void**->uint16", "parameters must be")
    , ("parse-result-signed", "void**->int8", "parameters must be")
    , ("parse-to-void", "void**->void", "parameters must be")
    , ("parse-second-param", "void**,uint8->uint8", "parameters must be")
    , ("parse-first-param", "uint8,void**->uint8", "parameters must be")
    , ("parse-spaced", "void** ->uint8", "whitespace") ]
  -- (+) regression/positive: scrutinee and tail unsafe shapes,
  -- unlifted and lifted HsArray carrier lanes.
  expectCall "case-identity"
    (runChecked identityBinding (mkCase unsafeIdentity [baArg, rwArg] ["word8"] arrFormal))
    identityNeedles identityForbidden
  expectCall "tail-identity"
    (runChecked identityBinding (mkTail unsafeIdentity [baArg, rwArg] ["word8"] arrFormal))
    identityNeedles identityForbidden
  expectCall "case-identity-lifted"
    (runChecked identityBinding (mkCase unsafeIdentity [baArg, rwArg] ["word8"] arrLiftedFormal))
    identityNeedles identityForbidden
  -- (-) safety\/convention\/function shape never rewrites to safe.
  expectLeft "safe-identity"
    (runChecked identityBinding (mkCase (fs "ccall" "safe" "is_doubleton_homogenous" True)
      [baArg, rwArg] ["word8"] arrFormal)) "is not a ccall unsafe static function"
  expectLeft "safe-identity-tail"
    (runChecked identityBinding (mkTail (fs "ccall" "safe" "is_doubleton_homogenous" True)
      [baArg, rwArg] ["word8"] arrFormal)) "is not a ccall unsafe static function"
  expectLeft "capi-identity"
    (runChecked identityBinding (mkCase (fs "capi" "unsafe" "is_doubleton_homogenous" True)
      [baArg, rwArg] ["word8"] arrFormal)) "is not a ccall unsafe static function"
  expectLeft "nonfunction-identity"
    (runChecked identityBinding (mkCase (fs "ccall" "unsafe" "is_doubleton_homogenous" False)
      [baArg, rwArg] ["word8"] arrFormal)) "is not a ccall unsafe static function"
  -- (-) carrier proof: wrong reps, unknown rep, literals refuse.
  expectLeft "addr-carrier"
    (runChecked identityBinding (mkCase unsafeIdentity [baArg, rwArg] ["word8"]
      [b "ba" ["addr"] 0])) "want unlifted/lifted (HsArray#)"
  expectLeft "boxed-carrier"
    (runChecked identityBinding (mkCase unsafeIdentity [baArg, rwArg] ["word8"]
      [b "ba" ["boxed"] 0])) "want unlifted/lifted (HsArray#)"
  expectLeft "unknown-rep-carrier"
    (runChecked identityBinding (mkCase unsafeIdentity
      [MVarArg (loc "ghost" 99), rwArg] ["word8"] arrFormal))
    "no positively recorded rep"
  expectLeft "nulladdr-carrier"
    (runChecked identityBinding (mkCase unsafeIdentity
      [MLitArg NullAddrLit, rwArg] ["word8"] arrFormal))
    "must be an HsArray# variable"
  expectLeft "number-carrier"
    (runChecked identityBinding (mkCase unsafeIdentity
      [lit "word8" "7", rwArg] ["word8"] arrFormal))
    "must be an HsArray# variable"
  expectLeft "rubbish-carrier"
    (runChecked identityBinding (mkCase unsafeIdentity
      [MLitArg (RubbishLit [MstgRep "unlifted"]), rwArg] ["word8"] arrFormal))
    "must be an HsArray# variable"
  -- (-) result identity, arity, token, forged bindings, symbol.
  expectLeft "signed-result"
    (runChecked identityBinding (mkCase unsafeIdentity [baArg, rwArg] ["int8"] arrFormal))
    "want [word8]"
  expectLeft "wide-result"
    (runChecked identityBinding (mkCase unsafeIdentity [baArg, rwArg] ["word16"] arrFormal))
    "want [word8]"
  expectLeft "extra-operand"
    (runChecked identityBinding (mkCase unsafeIdentity [baArg, baArg, rwArg] ["word8"] arrFormal))
    "want 1"
  expectLeft "zero-operand"
    (runChecked identityBinding (mkCase unsafeIdentity [rwArg] ["word8"] arrFormal))
    "want 1"
  expectLeft "missing-token"
    (runChecked identityBinding (mkCase unsafeIdentity [baArg] ["word8"] arrFormal))
    "missing state token"
  expectLeft "forged-empty-params"
    (runChecked (CheckedCBinding sha0 "is_doubleton_homogenous" "void**->uint8" [])
      (mkCase unsafeIdentity [baArg, rwArg] [] arrFormal)) "arity"
  expectLeft "forged-value-params"
    (runChecked (CheckedCBinding sha0 "is_doubleton_homogenous" "void**->uint8" ["uint8"])
      (mkCase unsafeIdentity [baArg, rwArg] [] arrFormal)) "want uint8"
  expectLeft "symbol-mismatch"
    (runChecked (CheckedCBinding sha0 "other_identity" "void**->uint8" ["void**"])
      (mkCase unsafeIdentity [baArg, rwArg] ["word8"] arrFormal))
    "unsupported foreign call"
  expectLeft "no-binding"
    (runPlain (mkCase unsafeIdentity [baArg, rwArg] ["word8"] arrFormal))
    "unsupported foreign call"
  putStrLn "JvmProductionCheckedPointerIdentityCheck: ok"
