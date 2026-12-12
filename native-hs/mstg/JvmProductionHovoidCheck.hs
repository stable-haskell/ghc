-- SPDX-License-Identifier: Apache-2.0
-- | Triad for higher-order lane inference of @realWorld#@ actuals in
-- 'JvmProductionLower' (slot hovoid; five pinned-boot failures in
-- @GHC.Internal.Exception@, @IO.Exception@, @IO.Unsafe@, @Magic@ and
-- @Stack@: "higher-order argument lane unknown for unbound variable
-- realWorld#"). In each, the exact @ghc-internal\/GHC.Internal.Prim\/v@
-- @realWorld#@ is passed to a higher-order function and declared in
-- the module externals at arity 0 with reps @[]@ (pinned corpus).
-- 'hoLaneOfArg' recognised only local erased tokens
-- ('argIsStateToken'), so the unbound external refused.
--
-- * Regression (+): @f realWorld#@, @f x realWorld#@ and
--   @f r realWorld#@ through a lifted parameter emit @applyVoid@,
--   @applyWordVoid@ and @applyRefVoid@; a void-mixed surplus pushes a
--   @voidFrame@. The @[void]@-rep external form and the local
--   @void#@ token stay accepted.
-- * Negative (-): the same-named token undeclared, declared with a
--   nonempty rep or nonzero arity, or in a wrong unit\/module\/
--   namespace (even when that impostor identity is itself declared
--   zero-width) refuses fail-closed. This is the ordinary-call
--   evidence ('voidFormalArg'), not the primop-only
--   'primStateToken' shortcut, which would accept @realWorld#@
--   with no external declaration at all.
-- Standalone (not run this wave): ghc --make -inative-hs/mstg
-- -inative-hs/driver -inative-hs/jstg JvmProductionHovoidCheck.hs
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
unitName = "ghc-internal"; modName = "HovoidCheck"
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
realWorld, voidGlobal :: MstgIdent
realWorld = glob unitName "GHC.Internal.Prim" "v" "realWorld#"
voidGlobal = glob unitName "GHC.Internal.Prim" "v" "void#"
mkF :: MstgIdent
mkF = top "d" "MkF"
fnBind :: MstgBind
fnBind = fun "fn" [binder (loc "fx" 6) ["int"], binder (loc "fr" 7) ["lifted"]]
  ["int"] (MVar (loc "fx" 6))
-- | @case MkF fn of MkF f -> body@ (f: LRJava, x: entry word param).
withF :: MstgExpr -> MstgExpr
withF body = MCase (MCon mkF [MVarArg (top "v" "fn")]) (binder scrId ["lifted"])
  MPolyAlt [MstgAlt (MDataAlt mkF) [binder fId ["lifted"]] body]
ext :: MstgIdent -> Int -> [String] -> MstgExternal
ext v arity reps = MstgExternal v (fromIntegral arity) "absent" "other"
  (Just (map MstgRep reps)) Nothing
mkMod :: [MstgExternal] -> MstgExpr -> MstgModule
mkMod exts entryBody = MstgModule
  { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons =
      [ MstgDataCon mkF (top "t" "F") 1 1 (FieldReps [MstgRep "lifted"]) ]
  , mstgTyCons = [], mstgExternals = exts
  , mstgItems = [MBindGroup False
      [ fnBind
      , fun "entry" [binder xId ["int"]] ["int"] entryBody ]] }
entryName :: String
entryName = modName ++ ".entry"
run :: [MstgExternal] -> MstgExpr -> Either String ProductionProgram
run exts body = case lowerProductionProgram [mkMod exts body] entryName of
  Left why -> Left why
  Right link -> Right (plProgram link)
bytesOf :: ProductionProgram -> String
bytesOf prog = map (toEnum . fromIntegral)
  (concatMap (BS.unpack . snd) (prodClasses prog))
app :: [MstgArg] -> MstgExpr
app = MApp fId
xA, fA, lit1, rwA, voidA :: MstgArg
xA = MVarArg xId; fA = MVarArg fId
lit1 = MLitArg (NumberLit "int" "1")
rwA = MVarArg realWorld; voidA = MVarArg voidGlobal
goodExts :: [MstgExternal]
goodExts = [ext realWorld 0 []]
laneNeedle :: String
laneNeedle = "higher-order argument lane unknown"
impostors :: [(String, MstgIdent)]
impostors =
  [ ("-wrong-unit", glob "evil" "GHC.Internal.Prim" "v" "realWorld#")
  , ("-wrong-module", glob unitName "GHC.Internal.Prim.Ext" "v" "realWorld#")
  , ("-wrong-namespace", glob unitName "GHC.Internal.Prim" "d" "realWorld#") ]
has :: String -> Either String ProductionProgram -> Bool
has needle (Right prog) = needle `isInfixOf` bytesOf prog
has _ (Left _) = False
refusedLane :: Either String ProductionProgram -> Bool
refusedLane (Left why) = laneNeedle `isInfixOf` why
refusedLane (Right _) = False
checks :: [(String, Bool)]
checks =
  [ -- (R) exact boot shape: declared zero-width realWorld# at HO lanes
    ("R-applyVoid", has "applyVoid" (run goodExts (withF (app [rwA]))))
  , ("R-applyWordVoid", has "applyWordVoid"
      (run goodExts (withF (app [xA, rwA]))))
  , ("R-applyRefVoid", has "applyRefVoid"
      (run goodExts (withF (app [fA, rwA]))))
  , ("R-void-mixed-frames", has "voidFrame"
      (run goodExts (withF (app [xA, rwA, lit1]))))
    -- (+) [void]-rep declaration form; local void# token unchanged
  , ("+void-rep-external", has "applyVoid"
      (run [ext realWorld 0 ["void"]] (withF (app [rwA]))))
  , ("+local-void-token", has "applyVoid" (run [] (withF (app [voidA]))))
    -- (-) no primStateToken shortcut at ordinary HO calls
  , ("-undeclared", refusedLane (run [] (withF (app [rwA]))))
  , ("-nonempty-rep", refusedLane
      (run [ext realWorld 0 ["word"]] (withF (app [rwA]))))
  , ("-nonzero-arity", refusedLane
      (run [ext realWorld 1 []] (withF (app [rwA]))))
  ] ++
  [ (name, refusedLane (run [ext tok 0 []] (withF (app [MVarArg tok]))))
  | (name, tok) <- impostors ]
main :: IO ()
main = do
  let fails = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionHovoidCheck ok=" ++ show (length checks))
