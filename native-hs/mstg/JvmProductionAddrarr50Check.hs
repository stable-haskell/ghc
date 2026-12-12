-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for literal pointer carriers stored through
-- @writeAddrArray#@ and @writeStablePtrArray#@ (slot addrarr50,
-- Goal 0037), through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: @Data.Array.Base@ array initialisation stores
--   @nullAddr#@ through both primops; the literal value refused
--   with "operand must be a variable".
-- * Positive: @nullAddr#@ and the pinned @&free@ label emit the
--   exact @Addr.nullAddr@ \/ @MallocOps.finalizerFreeAddress@ legs
--   into both stores, multi and tail; variables unchanged.
-- * Negative: numeric values, unpinned labels, an unplanned
--   $lit slot, literal carriers and wrong reps refuse.
module Main (main) where
import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  ( ProductionProgram (..), lowerProductionArchive )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "main"; moduleName = "Addrarr50Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
glob :: String -> String -> String -> String -> MstgIdent
glob u m ns n = MstgIdent (Just u) (Just m) ns n Nothing Nothing
voidGlobal :: MstgIdent
voidGlobal = glob "ghc-internal" "GHC.Internal.Prim" "v" "void#"
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
baId, iId, aId :: MstgIdent
baId = loc "ba" 1; iId = loc "i" 3; aId = loc "a" 5
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
intL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
nullAddrL, freeL, mallocL, capsL :: MstgArg
nullAddrL = MLitArg NullAddrLit; freeL = MLitArg (LabelLit "free" "function")
mallocL = MLitArg (LabelLit "malloc" "function"); capsL = MLitArg (LabelLit "enabled_capabilities" "data")
mkMod :: MstgExpr -> [String] -> [MstgBinder] -> MstgModule
mkMod body res entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just (map MstgRep res)) Nothing)
-- | @entry ba i a -> case prim args [] of MkSolo# f -> 7@ (multi).
caseMod :: String -> [String] -> [MstgArg] -> MstgModule
caseMod prim reps args = mkMod body ["int"] stdArgs where
  scrut = MOp (MPrimOp prim) args (map MstgRep reps) Nothing
  body = MCase scrut (b "ds" ["void"] 9) (MMultiAlt 1)
    [MstgAlt (MDataAlt soloCon) [b "f" ["void"] 6]
      (MLit (NumberLit "int" "7"))]
-- | @entry ba i a -> prim ba i val void@ (tail).
tailMod :: String -> [MstgArg] -> MstgModule
tailMod prim args = mkMod (MOp (MPrimOp prim) args [] Nothing) [] stdArgs
baArg, iArg, aArg :: MstgBinder
baArg = b "ba" ["unlifted"] 1; iArg = b "i" ["int"] 3; aArg = b "a" ["addr"] 5
stdArgs :: [MstgBinder]
stdArgs = [baArg, iArg, aArg]
withVal :: MstgArg -> [MstgArg]
withVal v = [MVarArg baId, MVarArg iId, v, MVarArg voidGlobal]
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> [String] -> Either String ProductionProgram -> IO ()
expectCall label needles res = case res of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
addrStore, stableStore, nullCall, freeCall :: [String]
addrStore = ["ghcjvm/rts/ByteArrayPointerOps", "writeAddrArray", "(Ljava/lang/Object;JLghcjvm/rts/Addr;)V"]
stableStore = ["ghcjvm/rts/StablePtrCells", "writeStablePtrArray", "(Ljava/lang/Object;JLjava/lang/Object;)V"]
nullCall = ["ghcjvm/rts/Addr", "nullAddr", "()Lghcjvm/rts/Addr;"]
freeCall = ["MallocOps", "finalizerFreeAddress", "()Lghcjvm/rts/Addr;"]
main :: IO ()
main = do
  -- Regression (+): the Data.Array.Base nullAddr# shapes, multi+tail.
  expectCall "addr-null-multi" (nullCall ++ addrStore)
    (runMod (caseMod "writeAddrArray#" [] (withVal nullAddrL)))
  expectCall "addr-null-tail" (nullCall ++ addrStore)
    (runMod (tailMod "writeAddrArray#" (withVal nullAddrL)))
  expectCall "addr8-null-multi" (nullCall ++ ["writeWord8ArrayAsAddr"])
    (runMod (caseMod "writeWord8ArrayAsAddr#" [] (withVal nullAddrL)))
  expectCall "stable-null-multi" (nullCall ++ stableStore)
    (runMod (caseMod "writeStablePtrArray#" [] (withVal nullAddrL)))
  expectCall "stable-null-tail" (nullCall ++ stableStore)
    (runMod (tailMod "writeStablePtrArray#" (withVal nullAddrL)))
  -- Positive: pinned function label and variable values.
  expectCall "addr-free" (freeCall ++ addrStore)
    (runMod (caseMod "writeAddrArray#" [] (withVal freeL)))
  expectCall "stable-free" (freeCall ++ stableStore)
    (runMod (caseMod "writeStablePtrArray#" [] (withVal freeL)))
  expectCall "addr-var" addrStore
    (runMod (caseMod "writeAddrArray#" [] (withVal (MVarArg aId))))
  expectCall "stable-var" stableStore
    (runMod (tailMod "writeStablePtrArray#" (withVal (MVarArg aId))))
  -- Negative: no numeric word, unpinned/wrong-kind label, no
  -- unplanned $lit slot, no literal carrier, exact reps.
  expectLeft "addr-numeric-value"
    (runMod (caseMod "writeAddrArray#" [] (withVal (intL "0"))))
    "operand must be a variable or a valid literal address"
  expectLeft "addr-unpinned-label"
    (runMod (caseMod "writeAddrArray#" [] (withVal mallocL)))
    "operand must be a variable or a valid literal address"
  expectLeft "addr-caps-label"
    (runMod (caseMod "writeAddrArray#" [] (withVal capsL)))
    "operand must be a variable or a valid literal address"
  -- Expression literals are automatically interned as address slots.
  expectCall "addr-planned-stringlit" addrStore
    (runMod (caseMod "writeAddrArray#" [] (withVal (MLitArg (StringLit "00")))))
  expectLeft "addr-malformed-stringlit"
    (runMod (caseMod "writeAddrArray#" [] (withVal (MLitArg (StringLit "0X")))))
    "hex"
  expectLeft "stable-numeric-value"
    (runMod (caseMod "writeStablePtrArray#" [] (withVal (intL "0"))))
    "operand must be a variable"
  expectLeft "stable-unpinned-label"
    (runMod (caseMod "writeStablePtrArray#" [] (withVal mallocL)))
    "operand must be a variable"
  expectLeft "addr-literal-carrier"
    (runMod (caseMod "writeAddrArray#" []
      [nullAddrL, MVarArg iId, MVarArg aId, MVarArg voidGlobal]))
    "carrier must be a variable"
  expectLeft "stable-literal-carrier"
    (runMod (caseMod "writeStablePtrArray#" []
      [nullAddrL, MVarArg iId, nullAddrL, MVarArg voidGlobal]))
    "operand must be a variable"
  expectLeft "addr-null-wrong-reps"
    (runMod (caseMod "writeAddrArray#" ["addr"] (withVal nullAddrL)))
    "result reps"
  putStrLn "JvmProductionAddrarr50Check: ok"
