-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for @touch#@ (and the refused @noDuplicate#@) as
-- @MMultiAlt@ scrutinees through the public emitter only
-- ('lowerProductionArchive'), Goal 0037 slot touchops:
--
-- * Regression: @case touch#(obj, realWorld#) of _ -> REST@ was
--   refused as an unsupported multi primop shape, so the pinned
--   keep-alive sites (235 in the demo bootlib corpus) could not
--   lower through the production kernel at all.
-- * Positive: @touch#@ emits @ghcjvm.rts.Thunk.touch@ (the
--   @Reference.reachabilityFence@ helper) in the produced class
--   bytes, for lifted and unlifted objects, with @realWorld#@ and
--   with a void formal state token.
-- * Negative: wrong arity, non-empty result reps, a non-token
--   state argument, a word-lane or void-lane object, a literal
--   object, and well-formed or malformed @noDuplicate#@ all refuse
--   fail-closed -- in particular @noDuplicate#@ never falls through
--   to a sequencing no-op.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionTouchopsCheck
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
unitName = "main"; moduleName = "TouchopsCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
rwId, objId, sId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
objId = loc "obj" 1; sId = loc "s" 2
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
-- | @entry args -> case prim args of MkSolo# x -> body@ (the exact
-- state-only shape of the pinned corpus: result reps @[]@, a void
-- alternative binder, and the continuation in the alternative).
mkMod :: String -> [String] -> [MstgArg] -> [MstgBinder] -> MstgBinder
      -> MstgExpr -> String -> MstgModule
mkMod prim resReps args entryArgs altB body entryRes = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp prim) args (map MstgRep resReps) Nothing
    dsRep = if null resReps then ["void"] else resReps
    caseBody = MCase scrut (b "ds" dsRep 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [altB] body]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs caseBody
        (Just [MstgRep entryRes]) Nothing)
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectTouch :: String -> MstgModule -> IO ()
expectTouch label m = case runMod m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasUtf8 "ghcjvm/rts/Thunk" prog && hasUtf8 "touch" prog)
    (failCheck (label ++ " emitted no Thunk.touch call"))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
rwArg :: MstgArg
rwArg = MVarArg rwId
touchMod :: [MstgArg] -> [MstgBinder] -> MstgModule
touchMod args entry = mkMod "touch#" [] args entry
  (b "st" ["void"] 4) (MVar objId) "lifted"
liftedObj, unliftedObj, stForm :: MstgBinder
liftedObj = b "obj" ["lifted"] 1
unliftedObj = b "obj" ["unlifted"] 1
stForm = b "s" ["void"] 2
main :: IO ()
main = do
  -- (+) regression/positive: the pinned keep-alive shape, and the
  -- unlifted-object / void-formal-token variants.
  expectTouch "touch-realWorld"
    (touchMod [MVarArg objId, rwArg] [liftedObj])
  expectTouch "touch-unlifted-voidtoken"
    (touchMod [MVarArg objId, MVarArg sId] [unliftedObj, stForm])
  -- (-) malformed in-family touch# shapes refuse fail-closed.
  expectLeft "touch-arity-1" (runMod (mkMod "touch#" []
    [MVarArg objId] [liftedObj] (b "st" ["void"] 4) (MVar objId) "lifted"))
    "touch#"
  expectLeft "touch-arity-3" (runMod (mkMod "touch#" []
    [MVarArg objId, rwArg, rwArg] [liftedObj] (b "st" ["void"] 4)
    (MVar objId) "lifted")) "touch#"
  expectLeft "touch-result-rep" (runMod (mkMod "touch#" ["int"]
    [MVarArg objId, rwArg] [liftedObj] (b "x" ["int"] 4)
    (MVar (loc "x" 4)) "int")) "touch#"
  expectLeft "touch-state-not-token" (runMod (touchMod
    [MVarArg objId, MVarArg objId] [liftedObj])) "touch#"
  expectLeft "touch-word-object" (runMod (mkMod "touch#" []
    [MVarArg objId, rwArg] [b "obj" ["word"] 1] (b "st" ["void"] 4)
    (MLit (NumberLit "int" "41")) "int"))
    "reference argument is a word"
  expectLeft "touch-void-object" (runMod (mkMod "touch#" []
    [MVarArg objId, rwArg] [b "obj" ["void"] 1] (b "st" ["void"] 4)
    (MLit (NumberLit "int" "41")) "int")) "erased state token"
  expectLeft "touch-literal-object" (runMod (touchMod
    [MLitArg (NumberLit "int" "1"), rwArg] [liftedObj])) "touch#"
  -- (-) noDuplicate#: well-formed and malformed shapes refuse; the
  -- refusal must name the op (never a silent sequencing no-op).
  expectLeft "nodup-wellformed" (runMod (mkMod "noDuplicate#" []
    [rwArg] [stForm] (b "st" ["void"] 4) (MLit (NumberLit "int" "41")) "int"))
    "noDuplicate#"
  expectLeft "nodup-malformed" (runMod (mkMod "noDuplicate#" ["int"]
    [rwArg, rwArg] [stForm] (b "x" ["int"] 4) (MVar (loc "x" 4)) "int"))
    "noDuplicate#"
  putStrLn "JvmProductionTouchopsCheck: ok"
