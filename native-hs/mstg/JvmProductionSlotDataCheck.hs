-- SPDX-License-Identifier: Apache-2.0
-- | Triad for Linker-filled statics slots in 'JvmProductionLower':
-- (R) an own-module @MConRhs@ scrutinee lowers (was: unbound
-- variable, empty manifest statics), (+) own @addr@\/@static@ slots
-- and cross-module slots land in manifest order with refs edges,
-- (-) word-position use, applying a static value, and a foreign
-- static with no linked owner all refuse fail-closed.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionSlotDataCheck.hs (not run this wave).
module Main (main) where

import Control.Monad (unless)
import qualified LinkMetadata as L
import MstgAst
import JvmProductionLower (lowerProductionProgram, plManifests)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName :: String
unitName = "tu"

top :: String -> String -> String -> MstgIdent
top m ns n = MstgIdent (Just unitName) (Just m) ns n Nothing Nothing
binder :: String -> String -> String -> [String] -> MstgBinder
binder m ns n reps = MstgBinder (top m ns n) (map MstgRep reps) Nothing

identOf :: MstgIdent -> L.Identity
identOf i = L.Identity
  { L.identEntity = if miNamespace i == "d" then "constructor" else "binding"
  , L.identUnit = maybe "" id (miUnit i)
  , L.identModule = maybe "" id (miModule i)
  , L.identName = miName i
  , L.identNs = miNamespace i
  , L.identOrd = fmap fromInteger (miOrdinal i), L.identParent = miParent i
  }

mkMod :: String -> [MstgItem] -> MstgModule
mkMod modName items = MstgModule
  { mstgUnit = unitName
  , mstgName = modName
  , mstgTarget = "jvm25", mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon (top modName "d" "MkT") (top modName "t" "T")
                      1 1 (FieldReps [MstgRep "word"])]
  , mstgTyCons = [], mstgExternals = []
  , mstgItems = items
  }

str1A, tbl1A :: MstgIdent
str1A = top "SlotA" "v" "str1"; tbl1A = top "SlotA" "v" "tbl1"

-- Int# -> Int#: case on a static constructor value, return its word.
caseStatic :: String -> MstgIdent -> MstgExpr
caseStatic modName target = MCase (MVar target)
  (binder modName "v" "scr" ["lifted"]) MPolyAlt
  [MstgAlt (MDataAlt (top modName "d" "MkT"))
     [binder modName "v" "f" ["word"]] (MVar (top modName "v" "f"))]

fun :: String -> String -> [MstgBinder] -> MstgExpr -> [String] -> MstgBind
fun modName name args body resReps = MstgBind (binder modName "v" name [])
  (MClosure "reentrant" "" [] args body (Just (map MstgRep resReps)) Nothing)

intArg :: String -> String -> MstgBinder
intArg modName name = binder modName "v" name ["int"]

modA :: MstgModule
modA = mkMod "SlotA"
  [ MStringItem (binder "SlotA" "v" "str1" ["addr"]) "6869"
  , MBindGroup False
      [ MstgBind (binder "SlotA" "v" "tbl1" ["lifted"])
          (MConRhs "singleton" (top "SlotA" "d" "MkT")
             [MLitArg (NumberLit "word" "7")] Nothing) ]
  , MBindGroup False
      [ fun "SlotA" "useAddr" [binder "SlotA" "v" "a" ["lifted"]] (MVar str1A) ["lifted"]
      , fun "SlotA" "mainA" [intArg "SlotA" "x"]
          (caseStatic "SlotA" tbl1A) ["int"] ]
  ]

modB :: MstgModule
modB = mkMod "SlotB"
  [ MBindGroup False
      [ fun "SlotB" "mainB" [intArg "SlotB" "x"]
          (caseStatic "SlotB" tbl1A) ["int"]
      , fun "SlotB" "useAddr" [binder "SlotB" "v" "a" ["lifted"]]
          (MVar str1A) ["lifted"]
      ]
  ]

-- Negative fixture: own static used in an unsupported shape.
negMod :: String -> String -> MstgExpr -> MstgModule
negMod modName mainName body = mkMod modName
  [ MBindGroup False
      [ MstgBind (binder modName "v" "tbl1" ["lifted"])
          (MConRhs "singleton" (top modName "d" "MkT")
             [MLitArg (NumberLit "word" "7")] Nothing) ]
  , MBindGroup False [fun modName mainName [intArg modName "x"] body ["int"]]
  ]

result :: [MstgModule] -> String -> Either String [(String, L.Manifest)]
result mods entry = case lowerProductionProgram mods entry of
  Left why -> Left why
  Right link -> mapM over (plManifests link)
  where
    over (owner, text) = case L.decodeManifest text of
      Left why -> Left why
      Right m -> Right (owner, m)

staticsOf :: String -> Either String [(String, L.Manifest)] -> Maybe [L.StaticEntry]
staticsOf modName (Right rows) =
  case [L.manifestStatics m | (_, m) <- rows, L.manifestModule m == modName] of
    (s : _) -> Just s; [] -> Nothing
staticsOf _ (Left _) = Nothing
refsOf :: String -> String -> Either String [(String, L.Manifest)] -> Maybe [String]
refsOf modName bindName (Right rows) =
  case [ map L.identName (L.bindingRefs b) | (_, m) <- rows
       , L.manifestModule m == modName, b <- L.manifestBindings m
       , L.identName (L.bindingId b) == bindName ] of
    (r : _) -> Just r; [] -> Nothing
refsOf _ _ (Left _) = Nothing

isLeft :: Either String a -> Bool
isLeft (Left _) = True; isLeft (Right _) = False

ownA, progAB :: Either String [(String, L.Manifest)]
ownA = result [modA] "SlotA.mainA"
progAB = result [modA, modB] "SlotB.mainB"

negApply, negWord, negForeign :: Either String [(String, L.Manifest)]
negApply = result [negMod "SlotC" "mainC" (MApp (top "SlotC" "v" "tbl1") [])] "SlotC.mainC"
negWord = result [negMod "SlotD" "mainD" (MVar (top "SlotD" "v" "tbl1"))] "SlotD.mainD"
negForeign = result [modB] "SlotB.mainB"

diagLeft :: String -> Either String [(String, L.Manifest)] -> IO ()
diagLeft name (Left why) = hPutStrLn stderr (name ++ " refused: " ++ why)
diagLeft _ (Right _) = pure ()

diagAccepted :: String -> Either String [(String, L.Manifest)] -> IO ()
diagAccepted name (Right _) = hPutStrLn stderr (name ++ " unexpectedly accepted")
diagAccepted _ (Left _) = pure ()

checks :: [(String, Bool)]
checks =
  [ ("R-own-static-scrutinee", not (isLeft ownA))
  , ("R-own-statics-nonempty", staticsOf "SlotA" ownA /= Just [])
    -- +: own slots in manifest order; cross-module slots named by
    -- the foreign identity in the referencing module's table.
  , ("+own-slot-order", staticsOf "SlotA" ownA == Just
      [ L.StaticEntry (identOf str1A) "addr"
      , L.StaticEntry (identOf tbl1A) "static" ])
  , ("+own-refs-edge", maybe False ("tbl1" `elem`) (refsOf "SlotA" "mainA" ownA))
  , ("+cross-slots", staticsOf "SlotB" progAB == Just
      [ L.StaticEntry (identOf tbl1A) "static"
      , L.StaticEntry (identOf str1A) "addr" ])
  , ("+cross-refs-edge", maybe False ("tbl1" `elem`) (refsOf "SlotB" "mainB" progAB))
  , ("+cross-addr-ref", maybe False ("str1" `elem`) (refsOf "SlotB" "useAddr" progAB))
    -- -: fail closed.
  , ("-apply-static-value", isLeft negApply)
  , ("-static-in-word-position", isLeft negWord)
  , ("-foreign-static-unlinked", isLeft negForeign)
  ]

main :: IO ()
main = do
  let failures = [name | (name, ok) <- checks, not ok]
  mapM_ (\name -> hPutStrLn stderr ("FAIL " ++ name)) failures
  mapM_ (uncurry diagLeft) [("ownA", ownA), ("progAB", progAB)]
  mapM_ (uncurry diagAccepted)
    [ ("-apply-static-value", negApply)
    , ("-static-in-word-position", negWord)
    , ("-foreign-static-unlinked", negForeign) ]
  unless (null failures) exitFailure
  putStrLn ("JvmProductionSlotDataCheck ok=" ++ show (length checks))
