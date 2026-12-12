-- SPDX-License-Identifier: Apache-2.0
-- | Triad for expression string-literal @$lit@ addr slots (slot
-- stringpool, Goal 0037), through the public emitters only:
-- (R) the result25 @GHC.Internal.Show@ shape -- a @StringLit@ tail
-- whose payload (@TypeLitSymbol @) has no top-level string item --
-- refused with "string literal has no planned $lit addr slot";
-- (+) the tail and the addr-load carrier read load the planned
-- @$lit@ slot, one shared slot per distinct payload, with the
-- exact manifest @addr@ binding (identity + bytes) the Linker
-- fills; (-) malformed payloads (non-hex, odd-length, uppercase)
-- and a word-lane string tail refuse fail-closed.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionSlotStringpoolCheck.hs (not run this wave).
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified LinkMetadata as L
import MstgAst
import JvmProductionLower (lowerProductionArchive, lowerProductionProgram, plManifests)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName, showHex :: String
unitName = "tu"; modName = "Slotpool"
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
tailMod :: String -> MstgExpr -> [String] -> MstgModule
tailMod bindName body resReps = MstgModule
  { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [fun bindName [intArg] body resReps]] }
readBody :: String -> MstgExpr
readBody carrier = MOp (MPrimOp "readWord32OffAddr#")
  [MLitArg (StringLit carrier), MLitArg (NumberLit "int" "0"), MVarArg voidGlobal]
  [MstgRep "word32"] Nothing
readMod :: String -> MstgModule
readMod bytes = tailMod "reader" (readBody bytes) ["word32"]

progMod :: MstgModule
progMod = MstgModule
  { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False
      [ fun "main" [intArg] (MVar (binderIdent intArg)) ["int"]
      , fun "addrTail" [intArg] (MLit (StringLit showHex)) ["addr"]
      , fun "addrTail2" [intArg] (MLit (StringLit showHex)) ["addr"]
      , fun "reader" [binder "v" "a" ["addr"], intArg] (readBody "6869") ["word32"] ]] }

type Mans = Either String [L.Manifest]
result :: Mans
result = case lowerProductionProgram [progMod] (modName ++ ".main") of
  Left why -> Left why
  Right link -> mapM (L.decodeManifest . snd) (plManifests link)
staticsOf :: Mans -> Maybe [L.StaticEntry]
staticsOf (Right mans) = case filter ((== modName) . L.manifestModule) mans of
  (m : _) -> Just (L.manifestStatics m); [] -> Nothing
staticsOf (Left _) = Nothing
litBinding :: String -> Mans -> Maybe (L.BindingKind, Maybe String)
litBinding bytes (Right mans) = case
    [ (L.bindingKind b, L.bindingBytes b) | m <- mans, b <- L.manifestBindings m
    , L.identName (L.bindingId b) == "$lit" ++ bytes ] of
  (x : _) -> Just x; [] -> Nothing
litBinding _ (Left _) = Nothing
refsOf :: String -> Mans -> Maybe [String]
refsOf bindName (Right mans) = case
    [ map L.identName (L.bindingRefs b) | m <- mans, b <- L.manifestBindings m
    , L.identName (L.bindingId b) == bindName ] of
  (r : _) -> Just r; [] -> Nothing
refsOf _ (Left _) = Nothing
isLeft :: Either String a -> Bool
isLeft (Left _) = True; isLeft (Right _) = False
needleLeft :: String -> Either String a -> Bool
needleLeft needle (Left why) = needle `isInfixOf` why
needleLeft _ (Right _) = False

noSlot :: String
noSlot = "string literal has no planned $lit addr slot"
archive :: MstgModule -> Either String ()
archive m = case lowerProductionArchive [m] of
  Left why -> Left why; Right _ -> Right ()

checks :: [(String, Bool)]
checks =
  [ ("R-string-tail-planned", not (isLeft result))
  , ("+tail-slot", staticsOf result == Just
      [ L.StaticEntry (identOf (litIdent showHex)) "addr"
      , L.StaticEntry (identOf (litIdent "6869")) "addr" ])
  , ("+lit-binding", litBinding showHex result == Just (L.KindAddr, Just showHex))
  , ("+carrier-binding", litBinding "6869" result == Just (L.KindAddr, Just "6869"))
  , ("+tail-ref-edge", maybe False ("$lit" ++ showHex `elem`) (refsOf "addrTail" result))
  , ("-tail-nonhex", needleLeft noSlot (archive (tailMod "bad" (MLit (StringLit "caps")) ["addr"])))
  , ("-tail-oddhex", needleLeft noSlot (archive (tailMod "bad" (MLit (StringLit "0")) ["addr"])))
  , ("-tail-upperhex", needleLeft noSlot (archive (tailMod "bad" (MLit (StringLit "AB")) ["addr"])))
  , ("-carrier-nonhex", needleLeft noSlot (archive (readMod "caps")))
  , ("-string-word-tail", isLeft (archive (tailMod "bad" (MLit (StringLit "00")) ["int"])))
  ]

main :: IO ()
main = do
  let failures = [name | (name, ok) <- checks, not ok]
  mapM_ (\name -> hPutStrLn stderr ("FAIL " ++ name)) failures
  case result of
    Left why -> hPutStrLn stderr ("program refused: " ++ why)
    Right _ -> pure ()
  unless (null failures) exitFailure
  putStrLn ("JvmProductionSlotStringpoolCheck ok=" ++ show (length checks))
