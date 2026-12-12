-- SPDX-License-Identifier: Apache-2.0
-- | Triad for higher-order lane inference of unshadowed declared
-- function objects in 'JvmProductionLower' (slot hoarg48; pinned
-- corpus failures in @Control.Applicative@, @Data.Bifoldable@,
-- @Data.Bifunctor@, @Data.Bitraversable@ and @Data.Semigroup@:
-- "higher-order argument lane unknown for unbound variable
-- breakpoint", "... $fApplicativeP_$cpure"). Both names are arity-1
-- @ghc-internal@ functions arriving only as import rows (no linked
-- sibling top in the referencing module), and 'lowerRArg' already
-- materializes them as PAPs via 'resolveCallee'; 'hoLaneOfArg'
-- recognised only lexical locations, statics slots and linked
-- tops.
--
-- * Regression (+): @f chr@ (pinned boot import, arity 1) and
--   @f breakpoint@ (sibling-module top) emit @apply1R@ over
--   @Pap.ofFunction@; @f x <fn>@ emits @apply2WR@.
-- * Positive (+): an own-module top function object likewise;
--   a word parameter shadowing the import identity stays word
--   (@apply1W@), never widened to the import PAP.
-- * Negative (-): an undeclared same-module name and a declared
--   nullary top (no @Pap.ofFunction@ arity) refuse fail-closed.
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  (ProductionLink (..), ProductionProgram (..), lowerProductionProgram)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName :: String
unitName = "ghc-internal"; modName = "Hoarg48Check"
top :: String -> String -> MstgIdent
top ns n = MstgIdent (Just unitName) (Just modName) ns n Nothing Nothing
glob :: String -> String -> String -> String -> MstgIdent
glob u md ns n = MstgIdent (Just u) (Just md) ns n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
binder :: MstgIdent -> [String] -> MstgBinder
binder i reps = MstgBinder i (map MstgRep reps) Nothing
fun :: String -> [MstgBinder] -> [String] -> MstgExpr -> MstgBind
fun n args res body = MstgBind (binder (top "v" n) [])
  (MClosure "reentrant" "dont-care" [] args body (Just (map MstgRep res)) Nothing)
xId, fId, scrId :: MstgIdent
xId = loc "x" 1; fId = loc "f" 2; scrId = loc "scr" 4
chrId, bpId :: MstgIdent
chrId = glob unitName "GHC.Internal.Char" "v" "chr"
bpId = glob unitName "GHC.Internal.Base" "v" "breakpoint"
mkF :: MstgIdent
mkF = top "d" "MkF"
fnBind :: MstgBind
fnBind = fun "fn" [binder (loc "fx" 6) ["int"], binder (loc "fr" 7) ["lifted"]]
  ["int"] (MVar (loc "fx" 6))
ownBind, nullBind :: MstgBind
ownBind = fun "targetFn" [binder (loc "ta" 21) ["lifted"]] ["lifted"]
  (MVar (loc "ta" 21))
nullBind = fun "nullaryTop" [] ["int"] (MLit (NumberLit "int" "7"))
-- | @case MkF fn of MkF f -> body@ (f: LRJava, entry param: LWParam).
withF :: MstgExpr -> MstgExpr
withF body = MCase (MCon mkF [MVarArg (top "v" "fn")]) (binder scrId ["lifted"])
  MPolyAlt [MstgAlt (MDataAlt mkF) [binder fId ["lifted"]] body]
mkMod :: MstgIdent -> MstgExpr -> MstgModule
mkMod paramId entryBody = MstgModule
  { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons =
      [ MstgDataCon mkF (top "t" "F") 1 1 (FieldReps [MstgRep "lifted"]) ]
  , mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False
      [ fnBind, ownBind, nullBind
      , fun "entry" [binder paramId ["int"]] ["int"] entryBody ]] }
bpBind :: MstgBind
bpBind = MstgBind (binder bpId [])
  (MClosure "reentrant" "dont-care" []
    [binder (loc "ba" 31) ["lifted"]] (MVar (loc "ba" 31))
    (Just [MstgRep "lifted"]) Nothing)
otherMod :: MstgModule
otherMod = MstgModule
  { mstgUnit = unitName, mstgName = "GHC.Internal.Base", mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bpBind]] }
entryName :: String
entryName = modName ++ ".entry"
run :: [MstgModule] -> MstgExpr -> Either String ProductionProgram
run mods _body = case lowerProductionProgram mods entryName of
  Left why -> Left why
  Right link -> Right (plProgram link)
run1, run2 :: MstgExpr -> Either String ProductionProgram
run1 body = run [mkMod xId body] body
run2 body = run [mkMod xId body, otherMod] body
runShadow :: Either String ProductionProgram
runShadow = run [mkMod chrId (withF (app [MVarArg chrId]))] (withF (app [MVarArg chrId]))
bytesOf :: ProductionProgram -> String
bytesOf prog = map (toEnum . fromIntegral)
  (concatMap (BS.unpack . snd) (prodClasses prog))
app :: [MstgArg] -> MstgExpr
app = MApp fId
xA, chrA, bpA, ownA, nullA, ghostA :: MstgArg
xA = MVarArg xId
chrA = MVarArg chrId; bpA = MVarArg bpId
ownA = MVarArg (top "v" "targetFn")
nullA = MVarArg (top "v" "nullaryTop")
ghostA = MVarArg (top "v" "ghostFn")
laneNeedle :: String
laneNeedle = "higher-order argument lane unknown"
has :: String -> Either String ProductionProgram -> Bool
has needle (Right prog) = needle `isInfixOf` bytesOf prog
has _ (Left _) = False
refusedLane :: Either String ProductionProgram -> Bool
refusedLane (Left why) = laneNeedle `isInfixOf` why
refusedLane (Right _) = False
checks :: [(String, Bool)]
checks =
  [ -- (R) import function object: pinned-boot chr as HO argument
    ("R-import-apply1R", has "apply1R" (run1 (withF (app [chrA]))))
  , ("R-import-pap", has "ofFunction" (run1 (withF (app [chrA]))))
  , ("R-import-apply2WR", has "apply2WR" (run1 (withF (app [xA, chrA]))))
    -- (R) sibling-module top function object (breakpoint shape)
  , ("R-sibling-apply1R", has "apply1R" (run2 (withF (app [bpA]))))
    -- (+) own-module top function object
  , ("+own-apply1R", has "apply1R" (run1 (withF (app [ownA]))))
  , ("+own-apply2WR", has "apply2WR" (run1 (withF (app [xA, ownA]))))
    -- (+) word shadow of the import identity stays on the word lane
  , ("+shadow-word", has "apply1W" runShadow)
    -- (-) unknowns and nullary widening refuse fail-closed
  , ("-undeclared", refusedLane (run1 (withF (app [ghostA]))))
  , ("-nullary-top", refusedLane (run1 (withF (app [nullA]))))
  ]
main :: IO ()
main = do
  let fails = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionHoarg48Check ok=" ++ show (length checks))
