-- SPDX-License-Identifier: Apache-2.0
-- | Hex-table data label in expression position (slot hex45, Goal 0037) via
-- public emitters only: (R) corpus @readWord16OffAddr#@ scrutinee carrier;
-- (+) direct/tail/argument share one @$lit@ slot, exact payload; (-)
-- readwordabi carrier, wrong reps, unpinned/function/word uses refuse.
module Main (main) where
import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isInfixOf)
import Text.Printf (printf)
import qualified LinkMetadata as L
import MstgAst
import JvmProductionLower (lowerProductionArchive, lowerProductionProgram, plManifests)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, modName :: String
unitName = "tu"; modName = "Datalabel45"
top :: String -> String -> MstgIdent
top ns n = MstgIdent (Just unitName) (Just modName) ns n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
binder :: String -> String -> [String] -> MstgBinder
binder ns n reps = MstgBinder (top ns n) (map MstgRep reps) Nothing
lb :: String -> [String] -> Integer -> MstgBinder
lb n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
voidGlobal, soloCon, mkA :: MstgIdent
voidGlobal = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
mkA = top "d" "MkA"
hexLabel :: MstgLit
hexLabel = LabelLit "hs_bytestring_lower_hex_table" "data"
hexArg :: MstgArg
hexArg = MLitArg hexLabel
intArg :: MstgBinder
intArg = binder "v" "x" ["int"]
tableText :: String
tableText = concatMap (printf "%02x") [0 .. 255 :: Int]
payload :: String
payload = concatMap (\c -> printf "%02x" (ord c)) tableText
identOf :: MstgIdent -> L.Identity
identOf i = L.Identity
  { L.identEntity = if miNamespace i == "d" then "constructor" else "binding"
  , L.identUnit = maybe "" id (miUnit i), L.identModule = maybe "" id (miModule i)
  , L.identName = miName i, L.identNs = miNamespace i
  , L.identOrd = fmap fromInteger (miOrdinal i), L.identParent = miParent i }
litIdent :: MstgIdent
litIdent = top "v" ("$lit" ++ payload)
fun :: String -> [MstgBinder] -> MstgExpr -> [String] -> MstgBind
fun name args body resReps = MstgBind (binder "v" name [])
  (MClosure "reentrant" "" [] args body (Just (map MstgRep resReps)) Nothing)
mkModule :: [MstgBind] -> [MstgDataCon] -> MstgModule
mkModule binds cons = MstgModule
  { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = cons, mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False binds] }
aCon :: MstgDataCon
aCon = MstgDataCon mkA (top "t" "TA") 4 1 (FieldReps [MstgRep "addr"])
-- R: case scrutinee @readWord16OffAddr# hex i void -> MkSolo# f -> f@.
readBody :: String -> [String] -> MstgArg -> MstgExpr
readBody prim rep carrier = MCase scrut (lb "ds" rep 9) (MMultiAlt 1)
    [MstgAlt (MDataAlt soloCon) [lb "f" rep 5] (MVar (loc "f" 5))]
  where
    scrut = MOp (MPrimOp prim) [carrier, MVarArg (loc "i" 3), MVarArg voidGlobal]
      (map MstgRep rep) Nothing
readerBind :: String -> [String] -> MstgBind
readerBind prim rep = fun "reader" [lb "a" ["addr"] 1, lb "i" ["int"] 3]
  (readBody prim rep hexArg) rep
readerBindWith :: MstgArg -> MstgBind
readerBindWith carrier = fun "reader" [lb "a" ["addr"] 1, lb "i" ["int"] 3] (readBody "readWord16OffAddr#" ["word16"] carrier) ["word16"]
ctorBind :: MstgArg -> MstgBind
ctorBind arg = MstgBind (MstgBinder (top "v" "ctorEntry") [MstgRep "lifted"] (Just False))
  (MClosure "reentrant" "dont-care" [] [lb "i" ["int"] 1] (MCon mkA [arg])
    (Just [MstgRep "lifted"]) Nothing)
progMod :: MstgModule
progMod = mkModule
  [ fun "main" [intArg] (MVar (binderIdent intArg)) ["int"]
  , readerBind "readWord16OffAddr#" ["word16"]
  , fun "addrTail" [intArg] (MLit hexLabel) ["addr"]
  , ctorBind hexArg ] [aCon]
oneMod :: MstgBind -> [MstgDataCon] -> MstgModule
oneMod bind cons = mkModule [bind] cons
archive :: MstgModule -> Either String ()
archive m = case lowerProductionArchive [m] of
  Left why -> Left why; Right _ -> Right ()
type Mans = Either String [L.Manifest]
result :: Mans
result = case lowerProductionProgram [progMod] (modName ++ ".main") of
  Left why -> Left why
  Right link -> mapM (L.decodeManifest . snd) (plManifests link)
staticsOf :: Mans -> Maybe [L.StaticEntry]
staticsOf (Right mans) = case filter ((== modName) . L.manifestModule) mans of
  (m : _) -> Just (L.manifestStatics m); [] -> Nothing
staticsOf (Left _) = Nothing
litBinding :: Mans -> Maybe (L.BindingKind, Maybe String)
litBinding (Right mans) = case
    [ (L.bindingKind b, L.bindingBytes b) | m <- mans, b <- L.manifestBindings m
    , L.identName (L.bindingId b) == "$lit" ++ payload ] of
  (x : _) -> Just x; [] -> Nothing
litBinding (Left _) = Nothing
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
checks :: [(String, Bool)]
checks =
  [ -- R/+: the corpus scrutinee shape lowers and shares one slot.
    ("R-readWord16-scrutinee", not (isLeft result))
  , ("+one-shared-slot", staticsOf result == Just
      [L.StaticEntry (identOf litIdent) "addr"])
  , ("+payload-bytes", litBinding result == Just (L.KindAddr, Just payload))
  , ("+payload-length", length payload == 1024 && length tableText == 512)
  , ("+direct-ref-edge", maybe False (("$lit" ++ payload) `elem`) (refsOf "reader" result))
  , ("+tail-ref-edge", maybe False (("$lit" ++ payload) `elem`) (refsOf "addrTail" result))
  , ("+argument-ref-edge", maybe False (("$lit" ++ payload) `elem`) (refsOf "ctorEntry" result))
    -- -: readwordabi ABI refusal preserved off-contract.
  , ("-readWord32-carrier", needleLeft "addr load carrier"
      (archive (oneMod (readerBind "readWord32OffAddr#" ["word32"]) [])))
  , ("-readWord16-wrong-reps", needleLeft "addr load result reps"
      (archive (oneMod (readerBind "readWord16OffAddr#" ["word"]) [])))
    -- -: only the exact pinned data label, only as data.
  , ("-other-data-label", isLeft (archive (oneMod (readerBindWith (MLitArg (LabelLit "hs_bytestring_digit_pairs_table" "data"))) [])))
  , ("-label-as-function-tail", isLeft (archive
      (oneMod (fun "bad" [intArg] (MLit (LabelLit "hs_bytestring_lower_hex_table" "function")) ["addr"]) [])))
  , ("-hex-word-tail", isLeft (archive
      (oneMod (fun "bad" [intArg] (MLit hexLabel) ["int"]) [])))
  , ("-hex-function-field", isLeft (archive
      (oneMod (ctorBind (MLitArg (LabelLit "hs_bytestring_lower_hex_table" "function"))) [aCon])))
  , ("-hex-word-field", isLeft (archive (mkModule
      [MstgBind (MstgBinder (top "v" "bad") [MstgRep "lifted"] (Just False))
        (MClosure "reentrant" "dont-care" [] [lb "i" ["int"] 1]
          (MCon (top "d" "MkW") [hexArg]) (Just [MstgRep "lifted"]) Nothing)]
      [MstgDataCon (top "d" "MkW") (top "t" "TW") 3 1 (FieldReps [MstgRep "int"])])))
  ]
main :: IO ()
main = do
  let failures = [name | (name, ok) <- checks, not ok]
  mapM_ (\name -> hPutStrLn stderr ("FAIL " ++ name)) failures
  case result of
    Left why -> hPutStrLn stderr ("program refused: " ++ why)
    Right _ -> pure ()
  unless (null failures) exitFailure
  putStrLn ("JvmProductionDataLabel45Check ok=" ++ show (length checks))
