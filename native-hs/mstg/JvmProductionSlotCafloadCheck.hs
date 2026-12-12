-- SPDX-License-Identifier: Apache-2.0
-- | Triad for static slot planning + CAF slot loads in
-- 'JvmProductionLower' (slot cafload):
-- (R) own/cross-module lifted CAF references refused (no slot, no
-- load, bogus import row); now Linker-filled @caf@ slots with lazy
-- loads and @forceEnter@ WHNF demand via @MApp caf []@.
-- (+) slot order (own addr/static/caf, then foreign first-reference),
-- refs edges, no import rows for slotted identities.
-- (-) CAF applied to args, CAF [] in word position, applying a
-- static value, and unlinked foreign CAF demand all refuse.
-- Standalone (not run this wave): ghc --make -inative-hs/mstg
-- -inative-hs/driver -inative-hs/jstg JvmProductionSlotCafloadCheck.hs
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified LinkMetadata as L
import MstgAst
import JvmProductionLower (lowerProductionProgram, plManifests)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

u :: String
u = "tu"
top :: String -> String -> String -> MstgIdent
top m ns n = MstgIdent (Just u) (Just m) ns n Nothing Nothing
binder :: String -> String -> String -> [String] -> MstgBinder
binder m ns n reps = MstgBinder (top m ns n) (map MstgRep reps) Nothing
identOf :: MstgIdent -> L.Identity
identOf i = L.Identity
  { L.identEntity = if miNamespace i == "d" then "constructor" else "binding"
  , L.identUnit = maybe "" id (miUnit i), L.identModule = maybe "" id (miModule i)
  , L.identName = miName i, L.identNs = miNamespace i
  , L.identOrd = fmap fromInteger (miOrdinal i), L.identParent = miParent i }
mkMod :: String -> [MstgItem] -> MstgModule
mkMod m items = MstgModule
  { mstgUnit = u, mstgName = m, mstgTarget = "jvm25", mstgJstgVersion = "3.0"
  , mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon (top m "d" "MkT") (top m "t" "T") 1 1 (FieldReps [MstgRep "word"])]
  , mstgTyCons = [], mstgExternals = [], mstgItems = items }
fun :: String -> String -> [MstgBinder] -> MstgExpr -> [String] -> MstgBind
fun m n args body res = MstgBind (binder m "v" n [])
  (MClosure "reentrant" "" [] args body (Just (map MstgRep res)) Nothing)
intArg :: String -> String -> MstgBinder
intArg m n = binder m "v" n ["int"]
cafA, tblA, str1A :: MstgIdent
cafA = top "CafA" "v" "caf1"; tblA = top "CafA" "v" "tbl1"; str1A = top "CafA" "v" "str1"
cafBind :: MstgBind
cafBind = MstgBind (binder "CafA" "v" "caf1" ["lifted"])
  (MClosure "updatable" "caf" [] []
    (MCon (top "CafA" "d" "MkT") [MLitArg (NumberLit "word" "7")])
    (Just [MstgRep "lifted"]) Nothing)
-- case on scrut, return MkT word field (entry shape Int# -> Int#)
caseWord :: String -> MstgExpr -> MstgExpr
caseWord m scrut = MCase scrut (binder m "v" "scr" ["lifted"]) MPolyAlt
  [MstgAlt (MDataAlt (top m "d" "MkT")) [binder m "v" "f" ["word"]] (MVar (top m "v" "f"))]
modA :: MstgExpr -> MstgModule
modA entry = mkMod "CafA"
  [ MStringItem (binder "CafA" "v" "str1" ["addr"]) "6869"
  , MBindGroup False [ MstgBind (binder "CafA" "v" "tbl1" ["lifted"])
      (MConRhs "singleton" (top "CafA" "d" "MkT") [MLitArg (NumberLit "word" "7")] Nothing)
    , cafBind ]
  , MBindGroup False
      [ fun "CafA" "useAddr" [binder "CafA" "v" "a" ["lifted"]] (MVar str1A) ["lifted"]
      , fun "CafA" "useStatic" [binder "CafA" "v" "a" ["lifted"]] (MVar tblA) ["lifted"]
      , fun "CafA" "entry" [intArg "CafA" "x"] entry ["int"]
      , fun "CafA" "useLazy" [binder "CafA" "v" "a" ["lifted"]] (MVar cafA) ["lifted"] ] ]
modB :: MstgModule
modB = mkMod "CafB" [ MBindGroup False
  [ fun "CafB" "useStatic" [binder "CafB" "v" "a" ["lifted"]] (MVar tblA) ["lifted"]
  , fun "CafB" "entry" [intArg "CafB" "x"] (caseWord "CafB" (MApp cafA [])) ["int"] ] ]
result :: [MstgModule] -> String -> Either String [(String, L.Manifest)]
result mods entry = case lowerProductionProgram mods entry of
  Left why -> Left why
  Right link -> mapM over (plManifests link)
  where over (o, t) = case L.decodeManifest t of
          Left why -> Left why; Right m -> Right (o, m)
rowsOf :: Either a [b] -> [b]
rowsOf = either (const []) id
staticsOf :: String -> Either a [(b, L.Manifest)] -> Maybe [L.StaticEntry]
staticsOf m r = case [L.manifestStatics x | (_, x) <- rowsOf r, L.manifestModule x == m] of
  (s : _) -> Just s; [] -> Nothing
importsOf :: String -> Either a [(b, L.Manifest)] -> Maybe [String]
importsOf m r = case [map (L.identName . L.importId) (L.manifestImports x) | (_, x) <- rowsOf r, L.manifestModule x == m] of
  (s : _) -> Just s; [] -> Nothing
refsOf :: String -> String -> Either a [(b, L.Manifest)] -> Maybe [String]
refsOf m b r = case [map L.identName (L.bindingRefs x) | (_, mm) <- rowsOf r
    , L.manifestModule mm == m, x <- L.manifestBindings mm, L.identName (L.bindingId x) == b] of
  (s : _) -> Just s; [] -> Nothing
isL :: Either a b -> Bool
isL (Left _) = True; isL (Right _) = False
hasL :: Eq a => Either [a] b -> [a] -> Bool
hasL (Left why) n = n `isInfixOf` why; hasL (Right _) _ = False
ownEntry :: Either String [(String, L.Manifest)]
ownEntry = result [modA (caseWord "CafA" (MVar cafA))] "CafA.entry"
progAB :: Either String [(String, L.Manifest)]
progAB = result [modA (caseWord "CafA" (MVar cafA)), modB] "CafB.entry"
checks :: [(String, Bool)]
checks =
  [ -- (R) own CAF scrutinee (lowerRArg + forceEnter) and cross CAF MApp [] demand
    ("R-own-caf-scrutinee", not (isL ownEntry))
  , ("R-cross-caf-whnf-app", not (isL progAB))
    -- (+): slot order, refs edges, slotted identities never import rows
  , ("+own-slot-order", staticsOf "CafA" ownEntry == Just
      [ L.StaticEntry (identOf str1A) "addr", L.StaticEntry (identOf tblA) "static"
      , L.StaticEntry (identOf cafA) "caf" ])
  , ("+cross-slot-order", staticsOf "CafB" progAB == Just
      [ L.StaticEntry (identOf tblA) "static", L.StaticEntry (identOf cafA) "caf" ])
  , ("+caf-refs-edge", maybe False ("caf1" `elem`) (refsOf "CafA" "useLazy" ownEntry))
  , ("+cross-caf-refs-edge", maybe False ("caf1" `elem`) (refsOf "CafB" "entry" progAB))
  , ("+no-caf-import-row", maybe False (null . filter (`elem` ["caf1", "tbl1"])) (importsOf "CafB" progAB))
    -- (-): fail closed
  , ("-caf-applied-to-args", hasL (result [modA (MApp cafA [MVarArg (top "CafA" "v" "x")])] "CafA.entry") "CAF applied to arguments")
  , ("-caf-empty-app-word", hasL (result [modA (MApp cafA [])] "CafA.entry") "zero-argument CAF in word position")
  , ("-static-applied", isL (result [modA (MApp tblA [])] "CafA.entry"))
  , ("-foreign-caf-unlinked", isL (result [modB] "CafB.entry"))
  ]
main :: IO ()
main = do
  let fails = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionSlotCafloadCheck ok=" ++ show (length checks))
