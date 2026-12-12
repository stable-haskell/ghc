-- SPDX-License-Identifier: Apache-2.0
-- | Triad for pinned @Num@ boot imports + @$fNumInt@ static slot:
-- (R) @answer x = x + 1@ refused @unknown import GHC.Internal.Num.+@
-- before the six canonical selectors were pinned; (+) all six
-- arity-1 @[lifted]->[lifted]@ selectors link as imports and the
-- @$fNumInt@ dictionary lands once as a @static@ slot, and a linked
-- in-program @$fNumInt@ wins over the pinned row; (-) unpinned
-- @fromInteger@, noncanonical selector identities (parent\/ord\/unit)
-- and a noncanonical dictionary all refuse fail-closed.
-- Standalone (not run this wave): ghc --make -inative-hs/mstg
-- -inative-hs/driver -inative-hs/jstg JvmProductionSlotNumlinkCheck.hs
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified LinkMetadata as L
import MstgAst
import JvmProductionLower (lowerProductionProgram, plManifests)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

lib :: String -> String -> String -> MstgIdent
lib m ns n = MstgIdent (Just "main") (Just m) ns n Nothing Nothing
bootV :: String -> MstgIdent
bootV n = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Num") "v" n Nothing Nothing
dictId, plusId :: MstgIdent
dictId = bootV "$fNumInt"; plusId = bootV "+"
binder :: String -> [String] -> MstgBinder
binder n reps = MstgBinder (lib "Lib" "v" n) (map MstgRep reps) Nothing
identOf :: MstgIdent -> L.Identity
identOf i = L.Identity
  { L.identEntity = if miNamespace i == "d" then "constructor" else "binding"
  , L.identUnit = maybe "" id (miUnit i), L.identModule = maybe "" id (miModule i)
  , L.identName = miName i, L.identNs = miNamespace i
  , L.identOrd = fmap fromInteger (miOrdinal i), L.identParent = miParent i }
fun :: String -> [MstgBinder] -> MstgExpr -> MstgBind
fun n args body = MstgBind (binder n [])
  (MClosure "reentrant" "" [] args body (Just [MstgRep "lifted"]) Nothing)
xB, yB :: MstgBinder
xB = binder "x" ["lifted"]; yB = binder "y" ["lifted"]
applied :: String -> [MstgArg] -> MstgExpr
applied sel args = MApp (bootV sel) (MVarArg dictId : args)
lit1 :: MstgArg
lit1 = MLitArg (NumberLit "int" "1")
mkMod :: String -> [MstgItem] -> MstgModule
mkMod m items = MstgModule
  { mstgUnit = "main", mstgName = m, mstgTarget = "jvm25", mstgJstgVersion = "3.0"
  , mstgHeader = [], mstgAdvisory = [], mstgDataCons = [], mstgTyCons = []
  , mstgExternals = [], mstgItems = items }
selBinds :: [MstgBind]
selBinds =
  [ fun "answer" [xB] (MApp plusId [MVarArg dictId, MVarArg (miBinder xB), lit1])
  , fun "sub" [xB, yB] (applied "-" [MVarArg (miBinder xB), MVarArg (miBinder yB)])
  , fun "mul" [xB, yB] (applied "*" [MVarArg (miBinder xB), MVarArg (miBinder yB)])
  , fun "neg" [xB] (applied "negate" [MVarArg (miBinder xB)])
  , fun "abs" [xB] (applied "abs" [MVarArg (miBinder xB)])
  , fun "sgn" [xB] (applied "signum" [MVarArg (miBinder xB)]) ]
  where miBinder = binderIdent
intBox :: MstgIdent
intBox = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "I#" Nothing Nothing
locB :: String -> Integer -> [String] -> MstgBinder
locB n o reps = MstgBinder (MstgIdent Nothing Nothing "v" n Nothing (Just o)) (map MstgRep reps) Nothing
-- | @Int# -> Int#@ launcher entry casing on the lifted callee's result.
entryBind :: String -> String -> MstgBind
entryBind m callee = MstgBind (MstgBinder (lib m "v" "entry") [MstgRep "int"] Nothing)
  (MClosure "reentrant" "dont-care" [] [locB "x" 0 ["int"]]
    (MCase (MApp (lib m "v" callee) [MLitArg (NumberLit "int" "41")])
      (locB "scr" 1 ["lifted"]) MPolyAlt
      [MstgAlt (MDataAlt intBox) [locB "w" 2 ["word"]]
        (MVar (binderIdent (locB "w" 2 ["word"])))])
    (Just [MstgRep "int"]) Nothing)
libMod :: MstgModule
libMod = mkMod "Lib" [MBindGroup False (selBinds ++ [entryBind "Lib" "answer"])]
dId :: MstgIdent
dId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Num") "v" "d" Nothing Nothing
ownNumMod :: MstgModule
ownNumMod = (mkMod "GHC.Internal.Num"
  [ MStringItem (MstgBinder dictId [MstgRep "addr"] Nothing) "6869"
  , MBindGroup False [MstgBind (MstgBinder plusId [] Nothing)
      (MClosure "reentrant" "" []
        [MstgBinder dId [MstgRep "lifted"] Nothing]
        (MVar dId) (Just [MstgRep "lifted"]) Nothing)] ])
  { mstgUnit = "ghc-internal" }
-- One-bind module whose entry applies @callee@ to @dict@ then @x@.
negMod :: String -> MstgIdent -> MstgIdent -> MstgModule
negMod m callee dict = mkMod m [MBindGroup False
  [ MstgBind (MstgBinder (lib m "v" "main") [] Nothing)
      (MClosure "reentrant" "" [] [xB] (MApp callee [MVarArg dict, MVarArg (binderIdent xB), lit1])
        (Just [MstgRep "lifted"]) Nothing)
  , entryBind m "main" ]]
result :: [MstgModule] -> String -> Either String [(String, L.Manifest)]
result mods entry = case lowerProductionProgram mods entry of
  Left why -> Left why
  Right link -> mapM over (plManifests link)
  where over (o, t) = case L.decodeManifest t of
          Left why -> Left why; Right mm -> Right (o, mm)
rowsOf :: Either String [(String, L.Manifest)] -> [(String, L.Manifest)]
rowsOf = either (const []) id
importsOf :: String -> Either String [(String, L.Manifest)] -> Maybe [L.Import]
importsOf m r = case [L.manifestImports mm | (_, mm) <- rowsOf r, L.manifestModule mm == m] of
  (s : _) -> Just s; [] -> Nothing
staticsOf :: String -> Either String [(String, L.Manifest)] -> Maybe [L.StaticEntry]
staticsOf m r = case [L.manifestStatics mm | (_, mm) <- rowsOf r, L.manifestModule mm == m] of
  (s : _) -> Just s; [] -> Nothing
isL :: Either String a -> Bool
isL (Left _) = True; isL (Right _) = False
hasL :: Either String a -> String -> Bool
hasL (Left why) n = n `isInfixOf` why; hasL (Right _) _ = False
prog :: Either String [(String, L.Manifest)]
prog = result [libMod] "Lib.entry"
selNames :: [String]
selNames = ["+", "-", "*", "negate", "abs", "signum"]
selOk :: L.Import -> Bool
selOk imp = L.importArity imp == 1 && L.importArgReps imp == ["lifted"]
  && L.importResultReps imp == Just ["lifted"]
linked :: Either String [(String, L.Manifest)]
linked = result [ownNumMod, libMod] "Lib.entry"
checks :: [(String, Bool)]
checks =
  [ ("R-answer-links", not (isL prog))
  , ("+six-selector-imports", maybe False (\is -> length is == 6 && all selOk is
      && map (L.identName . L.importId) is == selNames) (importsOf "Lib" prog))
  , ("+fNumInt-static-slot-once"
    , staticsOf "Lib" prog == Just [L.StaticEntry (identOf dictId) "static"])
  , ("+linked-dict-wins-slot"
    , staticsOf "Lib" linked == Just [L.StaticEntry (identOf dictId) "addr"])
  , ("-fromInteger-unpinned", hasL
      (result [negMod "NegA" (bootV "fromInteger") dictId] "NegA.entry") "unknown import")
  , ("-plus-with-parent", hasL
      (result [negMod "NegB" (plusId { miParent = Just "Num" }) dictId] "NegB.entry") "unknown import")
  , ("-plus-with-ord", hasL
      (result [negMod "NegC" (plusId { miOrdinal = Just 0 }) dictId] "NegC.entry") "unknown import")
  , ("-plus-wrong-unit", hasL
      (result [negMod "NegD" (plusId { miUnit = Just "other" }) dictId] "NegD.entry") "unknown import")
  , ("-dict-with-ord", isL
      (result [negMod "NegE" plusId (dictId { miOrdinal = Just 0 })] "NegE.entry"))
  , ("-dict-wrong-unit", isL
      (result [negMod "NegF" plusId (dictId { miUnit = Just "other" })] "NegF.entry"))
  ]
main :: IO ()
main = do
  let fails = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionSlotNumlinkCheck ok=" ++ show (length checks))
