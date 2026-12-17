-- SPDX-License-Identifier: Apache-2.0
-- | Triad for synthetic-row membership in 'planManifest'
-- through the public emitters.
-- (R) a module with thousands of declared string\/function binders
--     and hundreds of distinct synthetic @$lit@ payloads lowers
--     through 'lowerProductionArchive' -- the many-declared /
--     many-table-rows shape that exercises the synthetic-row
--     membership scan at scale (see the installed Barton triad for
--     the timed upstream regression);
-- (+) synthetic @$lit@ rows and declared code rows coexist in one
--     manifest, in table-then-code order, with the exact @$lit@
--     metadata (addr kind + payload bytes) and statics slots;
-- (+) binding references carry exact contents and order (own tops,
--     imported tops, constructors and @$lit@ slots), deduped by
--     first occurrence, and stay module-isolated (a same-named own
--     binder never merges with the imported identity);
-- (-) a duplicate declared binder, a declared binder colliding
--     with a synthetic @$lit@ identity, a wrong-module reference
--     and a missing imported identity all refuse fail-closed.
-- Standalone: ghc --make -O0 -Wall -Werror
-- -inative-hs/mstg -inative-hs/codegen -inative-hs/driver
-- -inative-hs/jstg JvmProductionManifestIndexCheck.hs
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified LinkMetadata as L
import MstgAst
import JvmProductionLower
  ( lowerProductionArchive, lowerProductionProgram, plManifests )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName, showHex :: String
unitName = "tu"
modName = "ManifestIndex"
showHex = "547970654c697453796d626f6c20"

top :: String -> String -> MstgIdent
top ns n = MstgIdent (Just unitName) (Just modName) ns n Nothing Nothing
binder :: String -> String -> [String] -> MstgBinder
binder ns n reps = MstgBinder (top ns n) (map MstgRep reps) Nothing
voidGlobal :: MstgIdent
voidGlobal = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing

identOf :: MstgIdent -> L.Identity
identOf i = L.Identity
  { L.identEntity = if miNamespace i == "d" then "constructor" else "binding"
  , L.identUnit = maybe "" id (miUnit i), L.identModule = maybe "" id (miModule i)
  , L.identName = miName i, L.identNs = miNamespace i
  , L.identOrd = fmap fromInteger (miOrdinal i), L.identParent = miParent i }

litIdent :: String -> MstgIdent
litIdent bytes = top "v" ("$lit" ++ bytes)

fun :: String -> [MstgBinder] -> MstgExpr -> [String] -> MstgBind
fun name args body resReps = MstgBind (binder "v" name [])
  (MClosure "reentrant" "" [] args body (Just (map MstgRep resReps)) Nothing)
intArg :: MstgBinder
intArg = binder "v" "x" ["int"]
xVar :: MstgExpr
xVar = MVar (binderIdent intArg)

topIn :: String -> String -> String -> MstgIdent
topIn m ns n = MstgIdent (Just unitName) (Just m) ns n Nothing Nothing
binderIn :: String -> String -> String -> [String] -> MstgBinder
binderIn m ns n reps = MstgBinder (topIn m ns n) (map MstgRep reps) Nothing
funIn :: String -> String -> [MstgBinder] -> MstgExpr -> [String] -> MstgBind
funIn m name args body resReps = MstgBind (binderIn m "v" name [])
  (MClosure "reentrant" "" [] args body (Just (map MstgRep resReps)) Nothing)
intArgIn :: String -> MstgBinder
intArgIn m = binderIn m "v" "x" ["int"]
mkModNamed :: String -> [MstgDataCon] -> [MstgItem] -> MstgModule
mkModNamed m cons items = MstgModule
  { mstgUnit = unitName, mstgName = m, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = cons, mstgTyCons = [], mstgExternals = []
  , mstgItems = items }

mkModItems :: [MstgItem] -> MstgModule
mkModItems items = MstgModule
  { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = items }

readBody :: String -> MstgExpr
readBody carrier = MOp (MPrimOp "readWord32OffAddr#")
  [MLitArg (StringLit carrier), MLitArg (NumberLit "int" "0"), MVarArg voidGlobal]
  [MstgRep "word32"] Nothing

progMod :: MstgModule
progMod = mkModItems [MBindGroup False
  [ fun "main" [intArg] xVar ["int"]
  , fun "addrTail" [intArg] (MLit (StringLit showHex)) ["addr"]
  , fun "addrTail2" [intArg] (MLit (StringLit showHex)) ["addr"]
  , fun "reader" [binder "v" "a" ["addr"], intArg] (readBody "6869") ["word32"] ]]

hexDigit :: Int -> Char
hexDigit n = maybe '0' id (lookup n (zip [0 .. 15] "0123456789abcdef"))
hex4 :: Int -> String
hex4 i = [ hexDigit (i `div` 4096 `mod` 16), hexDigit (i `div` 256 `mod` 16)
         , hexDigit (i `div` 16 `mod` 16), hexDigit (i `mod` 16) ]

bigStrings, bigFuns, bigLits :: [MstgItem]
bigStrings =
  [ MStringItem (binder "v" ("s" ++ show i) ["addr"]) (hex4 i) | i <- [0 .. 2499] ]
bigFuns =
  [ MBindGroup False [fun ("f" ++ show i) [intArg] xVar ["int"]] | i <- [0 :: Int .. 1199] ]
bigLits =
  [ MBindGroup False
      [fun ("g" ++ show i) [intArg] (MLit (StringLit (hex4 (3000 + i)))) ["addr"]]
  | i <- [0 .. 249] ]

bigMod :: MstgModule
bigMod = mkModItems (bigStrings ++ bigFuns ++ bigLits)

dupMod :: MstgModule
dupMod = mkModItems [MBindGroup False
  [ fun "dup" [intArg] xVar ["int"], fun "dup" [intArg] xVar ["int"] ]]

collideMod :: MstgModule
collideMod = mkModItems [MBindGroup False
  [ fun "$lit00" [intArg] xVar ["int"]
  , fun "useLit" [intArg] (MLit (StringLit "00")) ["addr"] ]]

depModName, usesModName :: String
depModName = "ManifestDep"
usesModName = "ManifestUses"
depId, helperId, ownDepId, ctorId, wscrIdU :: MstgIdent
depId = topIn depModName "v" "dep"
helperId = topIn usesModName "v" "helper"
ownDepId = topIn usesModName "v" "dep"
ctorId = topIn usesModName "d" "MkT"
wscrIdU = topIn usesModName "v" "wscr"
xUses :: MstgBinder
xUses = intArgIn usesModName
xUsesId :: MstgIdent
xUsesId = binderIdent xUses
wscrB :: MstgBinder
wscrB = binderIn usesModName "v" "wscr" ["int"]
useBothBodyU :: MstgExpr
useBothBodyU = MCase (MApp helperId [MVarArg xUsesId])
  wscrB (MPrimAlt (MstgRep "int"))
  [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MApp depId [MVarArg wscrIdU])
  , MstgAlt MDefaultAlt [] (MApp helperId [MVarArg wscrIdU]) ]
makeTArg :: MstgBinder
makeTArg = MstgBinder (MstgIdent Nothing Nothing "v" "i" Nothing (Just 1))
  [MstgRep "int"] Nothing
makeTBind :: MstgBind
makeTBind = MstgBind
  (MstgBinder (topIn usesModName "v" "makeT") [MstgRep "lifted"] (Just False))
  (MClosure "reentrant" "dont-care" [] [makeTArg]
    (MCon ctorId [MVarArg (binderIdent makeTArg)])
    (Just [MstgRep "lifted"]) Nothing)
aConU :: MstgDataCon
aConU = MstgDataCon ctorId (topIn usesModName "t" "TT") 1 1
  (FieldReps [MstgRep "int"])
depMod :: MstgModule
depMod = mkModNamed depModName [] [MBindGroup False
  [funIn depModName "dep" [intArgIn depModName]
    (MVar (binderIdent (intArgIn depModName))) ["int"]]]
usesMod :: MstgModule
usesMod = mkModNamed usesModName [aConU] [MBindGroup False
  [ funIn usesModName "helper" [xUses] (MVar xUsesId) ["int"]
  , funIn usesModName "dep" [xUses] (MVar xUsesId) ["int"]
  , funIn usesModName "main" [xUses] useBothBodyU ["int"]
  , funIn usesModName "callDep" [xUses] (MApp depId [MVarArg xUsesId]) ["int"]
  , funIn usesModName "callOwnDep" [xUses] (MApp ownDepId [MVarArg xUsesId]) ["int"]
  , makeTBind ]]
wrongRefMod :: MstgIdent -> MstgModule
wrongRefMod ref = mkModNamed "ManifestWrong" [] [MBindGroup False
  [funIn "ManifestWrong" "main" [intArgIn "ManifestWrong"]
    (MApp ref [MVarArg (binderIdent (intArgIn "ManifestWrong"))]) ["int"]]]

type Mans = Either String [L.Manifest]
result :: Mans
result = case lowerProductionProgram [progMod] (modName ++ ".main") of
  Left why -> Left why
  Right link -> mapM (L.decodeManifest . snd) (plManifests link)

manifestOf :: Mans -> Maybe L.Manifest
manifestOf (Right mans) = case filter ((== modName) . L.manifestModule) mans of
  (m : _) -> Just m; [] -> Nothing
manifestOf (Left _) = Nothing
bindingNamesOf :: Mans -> Maybe [String]
bindingNamesOf mans = fmap (map (L.identName . L.bindingId) . L.manifestBindings)
  (manifestOf mans)
staticsOf :: Mans -> Maybe [L.StaticEntry]
staticsOf mans = fmap L.manifestStatics (manifestOf mans)
litBinding :: String -> Mans -> Maybe (L.BindingKind, Maybe String)
litBinding bytes (Right mans) = case
    [ (L.bindingKind b, L.bindingBytes b) | m <- mans, b <- L.manifestBindings m
    , L.identName (L.bindingId b) == "$lit" ++ bytes ] of
  (x : _) -> Just x; [] -> Nothing
litBinding _ (Left _) = Nothing

archiveOk :: MstgModule -> Bool
archiveOk m = case lowerProductionArchive [m] of
  Right _ -> True; Left _ -> False
archiveLeft :: MstgModule -> Bool
archiveLeft m = not (archiveOk m)

runProg :: [MstgModule] -> String -> Mans
runProg mods entry = case lowerProductionProgram mods entry of
  Left why -> Left why
  Right link -> mapM (L.decodeManifest . snd) (plManifests link)
usesResult :: Mans
usesResult = runProg [depMod, usesMod] (usesModName ++ ".main")
refsIn :: String -> String -> Mans -> Maybe [L.Identity]
refsIn wantedMod bindName (Right ms) = case
    [ L.bindingRefs b | m <- ms, L.manifestModule m == wantedMod
    , b <- L.manifestBindings m, L.identName (L.bindingId b) == bindName ] of
  (r : _) -> Just r; [] -> Nothing
refsIn _ _ (Left _) = Nothing
unknownImport :: [MstgModule] -> String -> Bool
unknownImport mods entry = case runProg mods entry of
  Left why -> "unknown import" `isInfixOf` why
  Right _ -> False

checks :: [(String, Bool)]
checks =
  [ ("R-many-declared-and-synthetic", archiveOk bigMod)
  , ("+synthetic-and-declared-order",
      bindingNamesOf result == Just
        [ "$lit" ++ showHex, "$lit6869", "main", "addrTail", "addrTail2", "reader" ])
  , ("+lit-binding", litBinding showHex result == Just (L.KindAddr, Just showHex))
  , ("+carrier-binding", litBinding "6869" result == Just (L.KindAddr, Just "6869"))
  , ("+statics-slots", staticsOf result == Just
      [ L.StaticEntry (identOf (litIdent showHex)) "addr"
      , L.StaticEntry (identOf (litIdent "6869")) "addr" ])
  , ("-duplicate-declared-binder", archiveLeft dupMod)
  , ("-declared-collides-with-synthetic-lit", archiveLeft collideMod)
  , ("+main-refs-empty", refsIn modName "main" result == Just [])
  , ("+lit-refs-exact"
    , refsIn modName "addrTail" result == Just [identOf (litIdent showHex)])
  , ("+lit-refs-exact-tail2"
    , refsIn modName "addrTail2" result == Just [identOf (litIdent showHex)])
  , ("+own-and-import-order-dedup"
    , refsIn usesModName "main" usesResult
        == Just [identOf helperId, identOf depId])
  , ("+import-call-ref-exact"
    , refsIn usesModName "callDep" usesResult == Just [identOf depId])
  , ("+own-same-name-ref-isolated"
    , refsIn usesModName "callOwnDep" usesResult == Just [identOf ownDepId])
  , ("+ctor-ref-exact"
    , refsIn usesModName "makeT" usesResult == Just [identOf ctorId])
  , ("+dep-own-refs-empty"
    , refsIn depModName "dep" usesResult == Just [])
  , ("-wrong-module-ref"
    , unknownImport [depMod, wrongRefMod (topIn "ManifestOther" "v" "dep")]
        "ManifestWrong.main")
  , ("-missing-identity-ref"
    , unknownImport [depMod, wrongRefMod (topIn depModName "v" "ghost")]
        "ManifestWrong.main")
  ]

main :: IO ()
main = do
  let failures = [name | (name, ok) <- checks, not ok]
  mapM_ (\name -> hPutStrLn stderr ("FAIL " ++ name)) failures
  case result of
    Left why -> hPutStrLn stderr ("program refused: " ++ why)
    Right _ -> pure ()
  unless (null failures) exitFailure
  putStrLn ("JvmProductionManifestIndexCheck ok=" ++ show (length checks))
