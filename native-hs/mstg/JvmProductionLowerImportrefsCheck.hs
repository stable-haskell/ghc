-- SPDX-License-Identifier: Apache-2.0
-- | Triad for exact identity keys + exact import lookup (importrefs):
-- (R) under the old triple key, own-top direct calls were dropped
-- from binding refs and two same-triple callees (diff parents)
-- merged by ref dedup; production now keys siblings by the full
-- 'MstgIdent' (unit, module, namespace, name, parent, ord).
-- (+) exact-parent\/ord\/ns imports resolve to the exact binder
-- identity, own-top calls appear in refs, both collision callees
-- (same triple, diff parents) stay in imports and refs.
-- (-) a same-triple reference with a wrong parent, wrong ord or
-- wrong ns, an ambiguous triple (no exact candidate) and an
-- unknown foreign name all refuse as @unknown import@.
-- Standalone (not run this wave): ghc --make -inative-hs/mstg
-- -inative-hs/driver -inative-hs/jstg JvmProductionLowerImportrefsCheck.hs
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
topP :: String -> String -> String -> Maybe String -> Maybe Integer -> MstgIdent
topP m ns n par ord = MstgIdent (Just u) (Just m) ns n par ord
top :: String -> String -> String -> MstgIdent
top m ns n = topP m ns n Nothing Nothing
binderP :: String -> String -> String -> Maybe String -> [String] -> MstgBinder
binderP m ns n par reps = MstgBinder (topP m ns n par Nothing) (map MstgRep reps) Nothing
binder :: String -> String -> String -> [String] -> MstgBinder
binder m ns n reps = binderP m ns n Nothing reps
identOf :: MstgIdent -> L.Identity
identOf i = L.Identity
  { L.identEntity = if miNamespace i == "d" then "constructor" else "binding"
  , L.identUnit = maybe "" id (miUnit i), L.identModule = maybe "" id (miModule i)
  , L.identName = miName i, L.identNs = miNamespace i
  , L.identOrd = fmap fromInteger (miOrdinal i), L.identParent = miParent i }
mkMod :: String -> [MstgItem] -> MstgModule
mkMod m items = MstgModule
  { mstgUnit = u, mstgName = m, mstgTarget = "jvm25", mstgJstgVersion = "3.0"
  , mstgHeader = [], mstgAdvisory = [], mstgDataCons = [], mstgTyCons = []
  , mstgExternals = [], mstgItems = items }
funB :: MstgBinder -> [MstgBinder] -> MstgExpr -> MstgBind
funB b args body = MstgBind b
  (MClosure "reentrant" "" [] args body (Just [MstgRep "int"]) Nothing)
plusA :: String -> MstgIdent -> MstgExpr
plusA n y = MOp (MPrimOp "+#")
  [MVarArg y, MLitArg (NumberLit "int" n)] [MstgRep "int"] Nothing

depB :: MstgBinder
depB = binderP "ImpA" "v" "dep" Nothing []
actAB :: MstgBinder
actAB = binderP "ImpA" "v" "act" (Just "ClsA") []
actBB :: MstgBinder
actBB = binderP "ImpA" "v" "act" (Just "ClsB") []
depId :: MstgIdent
depId = top "ImpA" "v" "dep"
actAId :: MstgIdent
actAId = topP "ImpA" "v" "act" (Just "ClsA") Nothing
actBId :: MstgIdent
actBId = topP "ImpA" "v" "act" (Just "ClsB") Nothing
depSpurious :: MstgIdent
depSpurious = topP "ImpA" "v" "dep" (Just "Bogus") (Just 7)
depWrongOrd :: MstgIdent
depWrongOrd = topP "ImpA" "v" "dep" Nothing (Just 7)
depWrongNs :: MstgIdent
depWrongNs = topP "ImpA" "d" "dep" Nothing Nothing
actSpuriousC :: MstgIdent
actSpuriousC = topP "ImpC" "v" "act" Nothing (Just 9)

modA :: MstgModule
modA = mkMod "ImpA" [MBindGroup False
  [ funB depB [binder "ImpA" "v" "x" ["int"]] (plusA "1" (top "ImpA" "v" "x"))
  , funB actAB [binder "ImpA" "v" "x" ["int"]] (plusA "100" (top "ImpA" "v" "x"))
  , funB actBB [binder "ImpA" "v" "x" ["int"]] (plusA "200" (top "ImpA" "v" "x")) ]]
incB :: MstgBinder
incB = binder "ImpB" "v" "inc" []
wscrB :: MstgBinder
wscrB = binder "ImpB" "v" "wscr" ["int"]
wscrId :: MstgIdent
wscrId = top "ImpB" "v" "wscr"
xB :: MstgBinder
xB = binder "ImpB" "v" "x" ["int"]
useBothBody :: MstgExpr
useBothBody = MCase (MApp actBId [MVarArg (top "ImpB" "v" "x")])
  wscrB (MPrimAlt (MstgRep "int"))
  [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MApp actAId [MVarArg wscrId])
  , MstgAlt MDefaultAlt [] (MApp actBId [MVarArg wscrId]) ]
modB :: MstgModule
modB = mkMod "ImpB" [MBindGroup False
  [ funB incB [xB] (plusA "10" (top "ImpB" "v" "x"))
  , funB (binder "ImpB" "v" "main" []) [xB] (MApp (top "ImpB" "v" "inc") [MVarArg (top "ImpB" "v" "x")])
  , funB (binder "ImpB" "v" "useDep" []) [xB] (MApp depId [MVarArg (top "ImpB" "v" "x")])
  , funB (binder "ImpB" "v" "useActA" []) [xB] (MApp actAId [MVarArg (top "ImpB" "v" "x")])
  , funB (binder "ImpB" "v" "useActB" []) [xB] (MApp actBId [MVarArg (top "ImpB" "v" "x")])
  , funB (binder "ImpB" "v" "useBoth" []) [xB] useBothBody ]]
actC1B :: MstgBinder
actC1B = binderP "ImpC" "v" "act" (Just "ClsC1") []
actC2B :: MstgBinder
actC2B = binderP "ImpC" "v" "act" (Just "ClsC2") []
modC :: MstgModule
modC = mkMod "ImpC" [MBindGroup False
  [ funB actC1B [binder "ImpC" "v" "x" ["int"]] (plusA "1" (top "ImpC" "v" "x"))
  , funB actC2B [binder "ImpC" "v" "x" ["int"]] (plusA "2" (top "ImpC" "v" "x")) ]]
modD :: MstgIdent -> MstgModule
modD ref = mkMod "ImpD" [MBindGroup False
  [ funB (binder "ImpD" "v" "main" []) [binder "ImpD" "v" "x" ["int"]]
      (MApp ref [MVarArg (top "ImpD" "v" "x")]) ]]

result :: [MstgModule] -> String -> Either String [(String, L.Manifest)]
result mods entry = case lowerProductionProgram mods entry of
  Left why -> Left why
  Right link -> mapM over (plManifests link)
  where
    over :: (String, String) -> Either String (String, L.Manifest)
    over (o, t) = case L.decodeManifest t of
      Left why -> Left why; Right m -> Right (o, m)
rowsOf :: Either String [(String, L.Manifest)] -> [(String, L.Manifest)]
rowsOf = either (const []) id
refsOf :: String -> String -> Either String [(String, L.Manifest)] -> Maybe [L.Identity]
refsOf m b r = case [L.bindingRefs x | (_, mm) <- rowsOf r
    , L.manifestModule mm == m, x <- L.manifestBindings mm
    , L.identName (L.bindingId x) == b] of
  (s : _) -> Just s; [] -> Nothing
importsOf :: String -> Either String [(String, L.Manifest)] -> Maybe [L.Identity]
importsOf m r = case [map L.importId (L.manifestImports mm)
    | (_, mm) <- rowsOf r, L.manifestModule mm == m] of
  (s : _) -> Just s; [] -> Nothing
bindingOf :: String -> String -> Maybe String -> Either String [(String, L.Manifest)] -> Maybe L.Identity
bindingOf m nm par r = case [L.bindingId x | (_, mm) <- rowsOf r
    , L.manifestModule mm == m, x <- L.manifestBindings mm
    , L.identName (L.bindingId x) == nm, L.identParent (L.bindingId x) == par] of
  (s : _) -> Just s; [] -> Nothing
isL :: Either String a -> Bool
isL (Left _) = True; isL (Right _) = False
hasL :: Either String a -> String -> Bool
hasL (Left why) n = n `isInfixOf` why; hasL (Right _) _ = False

prog :: Either String [(String, L.Manifest)]
prog = result [modA, modB] "ImpB.main"
checks :: [(String, Bool)]
checks =
  [ ("R-program-links", not (isL prog))
  , ("+dep-import-exact"
    , Just (identOf depId) == bindingOf "ImpA" "dep" Nothing prog
      && maybe False (elem (identOf depId)) (importsOf "ImpB" prog))
  , ("+dep-ref-exact"
    , refsOf "ImpB" "useDep" prog == Just [identOf depId])
  , ("+own-top-ref"
    , refsOf "ImpB" "main" prog == Just [identOf (top "ImpB" "v" "inc")])
  , ("+collision-imports"
    , maybe False (\is -> identOf actAId `elem` is && identOf actBId `elem` is)
        (importsOf "ImpB" prog))
  , ("+collision-refs-preserved"
    , maybe False (\rs -> identOf actAId `elem` rs && identOf actBId `elem` rs
        && length rs == 2) (refsOf "ImpB" "useBoth" prog))
  , ("-ambiguous-triple"
    , hasL (result [modC, modD actSpuriousC] "ImpD.main") "unknown import")
  , ("-wrong-parent", hasL (result [modA, modD depSpurious] "ImpD.main") "unknown import")
  , ("-wrong-ord", hasL (result [modA, modD depWrongOrd] "ImpD.main") "unknown import")
  , ("-wrong-ns", hasL (result [modA, modD depWrongNs] "ImpD.main") "unknown import")
  , ("-unknown-import"
    , hasL (result [modA, modD (top "ImpA" "v" "ghost")] "ImpD.main") "unknown import")
  ]
main :: IO ()
main = do
  let fails = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionLowerImportrefsCheck ok=" ++ show (length checks))
