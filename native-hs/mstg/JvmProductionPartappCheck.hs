-- SPDX-License-Identifier: Apache-2.0
-- | Triad for underapplication of KNOWN functions in
-- 'JvmProductionLower' (slot partapp): a known callee supplied fewer
-- arguments than its logical arity is a partial application built
-- through the real RTS protocol (@Pap.ofFunction@ over the callee
-- @Info@, then the supplied strict prefix through @Apply@), never an
-- exact call with invented missing inputs.
-- (R) @fn2 x@ (1 supplied, logical arity 2) in lifted position
-- refused with "arity mismatch calling 1 against logical arity 2".
-- (+) word\/ref\/void prefixes and a two-argument prefix emit
-- @ofFunction@ plus the exact @apply1W@\/@apply1R@\/@applyVoid@\/
-- @apply2WR@ entries; the exact saturated call stays direct.
-- (-) non-lifted result positions, prefix lane mismatches,
-- non-token void actuals, zero-argument underapplication and
-- over-application refuse fail-closed.
-- Standalone (not run this wave): ghc --make -inative-hs/mstg
-- -inative-hs/driver -inative-hs/jstg JvmProductionPartappCheck.hs
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  (ProductionProgram (..), lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName :: String
unitName = "ghc-internal"; modName = "PartappCheck"
top :: String -> String -> MstgIdent
top ns n = MstgIdent (Just unitName) (Just modName) ns n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
binder :: MstgIdent -> [String] -> MstgBinder
binder i reps = MstgBinder i (map MstgRep reps) Nothing
fun :: String -> [MstgBinder] -> [String] -> MstgExpr -> MstgBind
fun n args res body = MstgBind (binder (top "v" n) [])
  (MClosure "reentrant" "dont-care" [] args body (Just (map MstgRep res)) Nothing)
xId, yId :: MstgIdent
xId = loc "x" 1; yId = loc "y" 10
voidGlobal :: MstgIdent
voidGlobal = MstgIdent (Just unitName) (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing
fn2Id, fnRId, fnVId, fn3Id :: MstgIdent
fn2Id = top "v" "fn2"; fnRId = top "v" "fnR"
fnVId = top "v" "fnV"; fn3Id = top "v" "fn3"
-- fn2 :: int -> lifted -> int (the exact defect shape: arity 2)
fn2Bind :: MstgBind
fn2Bind = fun "fn2" [binder (loc "fx" 6) ["int"], binder (loc "fr" 7) ["lifted"]]
  ["int"] (MVar (loc "fx" 6))
fnRBind :: MstgBind
fnRBind = fun "fnR" [binder (loc "rr" 11) ["lifted"], binder (loc "ri" 12) ["int"]]
  ["int"] (MVar (loc "ri" 12))
fnVBind :: MstgBind
fnVBind = fun "fnV" [binder (loc "fv" 8) ["void"], binder (loc "fi" 9) ["int"]]
  ["int"] (MVar (loc "fi" 9))
fn3Bind :: MstgBind
fn3Bind = fun "fn3" [binder (loc "ax" 13) ["int"], binder (loc "ay" 14) ["lifted"]
    , binder (loc "az" 15) ["int"]] ["int"] (MVar (loc "ax" 13))
mkMod :: MstgBind -> MstgModule
mkMod entryBind = MstgModule
  { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [fn2Bind, fnRBind, fnVBind, fn3Bind, entryBind]] }
run :: [MstgBinder] -> [String] -> MstgExpr -> Either String ProductionProgram
run params res body = case lowerProductionArchive
    [mkMod (fun "entry" params res body)] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram modName classes)
runR, runW :: MstgExpr -> Either String ProductionProgram
runR body = run [binder xId ["int"], binder yId ["lifted"]] ["lifted"] body
runW body = run [binder xId ["int"]] ["int"] body
bytesOf :: ProductionProgram -> String
bytesOf prog = map (toEnum . fromIntegral)
  (concatMap (BS.unpack . snd) (prodClasses prog))
has :: String -> Either String ProductionProgram -> Bool
has needle (Right prog) = needle `isInfixOf` bytesOf prog
has _ (Left _) = False
lacks :: String -> Either String ProductionProgram -> Bool
lacks needle r = case r of
  Right prog -> not (needle `isInfixOf` bytesOf prog)
  Left _ -> False
isL :: Either String ProductionProgram -> Bool
isL (Left _) = True; isL (Right _) = False
errHas :: String -> Either String ProductionProgram -> Bool
errHas needle (Left why) = needle `isInfixOf` why
errHas _ (Right _) = False
xA, yA, voidA, lit1 :: MstgArg
xA = MVarArg xId; yA = MVarArg yId; voidA = MVarArg voidGlobal
lit1 = MLitArg (NumberLit "int" "1")
checks :: [(String, Bool)]
checks =
  [ -- (R) exact defect: 1 supplied against logical arity 2, lifted result
    ("R-under-1-of-2", has "ofFunction" rUnder && has "apply1W" rUnder)
    -- (+) strict-prefix PAP construction per formal lane(s)
  , ("+under-word-prefix", has "ofFunction" (runR (MApp fn2Id [xA])))
  , ("+under-ref-prefix", has "apply1R" (runR (MApp fnRId [yA])))
  , ("+under-void-prefix", has "applyVoid" (runR (MApp fnVId [voidA]))
      && has "ofFunction" (runR (MApp fnVId [voidA])))
  , ("+under-two-prefix", has "apply2WR" (runR (MApp fn3Id [xA, yA])))
  , ("+exact-stays-direct", lacks "ofFunction" (runW (MApp fn2Id [xA, lit1])))
    -- (-) fail closed: no arity weakening outside a valid PAP result
  , ("-under-word-position", errHas "lifted PAP" (runW (MApp fn2Id [xA])))
  , ("-under-lane-mismatch", isL (runR (MApp fn2Id [yA])))
  , ("-under-void-nontoken", isL (runR (MApp fnVId [xA])))
  , ("-under-zero-args", errHas "zero-argument" (runR (MApp fn2Id [])))
  , ("-over-arity", isL (runW (MApp fn2Id [xA, xA, xA])))
  ]
  where
    rUnder = runR (MApp fn2Id [xA])
main :: IO ()
main = do
  let fails = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionPartappCheck ok=" ++ show (length checks))
