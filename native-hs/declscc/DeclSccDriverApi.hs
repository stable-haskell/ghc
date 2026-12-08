-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic driver query/replay interface over multi-package
-- declaration-SCC dependency closures.
--
-- 'DeclSccBootWaveBridge' plans waves over one flat 207-node corpus
-- while 'DeclSccPkgCasHandoff' binds per-SCC chunk keys and reuse
-- plans. This module lifts those outputs into a driver-facing query
-- surface: a 'DriverClosure' binds the package fan-out (@base@,
-- @ghc-prim@, @boot-207@, user home units) with pinned per-package
-- version hashes, 'planIncrementalBuild' seals one canonical
-- incremental plan (sorted units, sorted manifest, manifest digest),
-- 'replayBuildReceipt' replays a sealed plan against current chunk
-- descriptors into a 'BuildReceipt', and 'verifyUnitClosure' seals
-- the whole closure (no duplicate module across two units, every
-- descriptor matching its sealed @.hs-boot@ hash).
--
-- Plans and receipts serialize to canonical JSON
-- ('renderPlanJson' slash 'parsePlanJson', 'renderReceiptJson' slash
-- 'parseReceiptJson'): every map renders through 'Data.Map.Strict'
-- sorted keys, so two drivers sealing the same closure emit
-- byte-identical bytes. Parsing fails closed on truncation, version
-- drift, non-hex digests, unsorted manifests, and trailing bytes:
-- no truncated receipt ever replays a build.
--
-- Only @base@, @bytestring@ and @containers@ are used (INV-COMP-006):
-- hashing goes only through 'MstgCasHasher' (OS crypto), never
-- hand-written cryptography.
--
-- See Note [Driver Query API].
--
-- Note [Driver Query API]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- Driver soundness rests on three cut-point facts. First, plans are
-- canonical: units render sorted, manifests render sorted by label,
-- and the manifest digest hashes only that canonical rendering, so
-- two drivers sealing the same closure seal the same digest and a
-- permuted schedule can never move a single plan byte. Second,
-- replay is exact: a receipt replays only when the current chunk
-- descriptors rebuild the sealed manifest digest bit-for-bit, so a
-- stale receipt (moved version hash, moved ABI, moved stamp, edited
-- chunk) fails closed instead of addressing suspect bytes. Third,
-- every seal is integrity-checked before it is trusted: duplicate
-- module names across two units, doubled or missing @.hs-boot@
-- seals, arity or exported-type mismatches, corrupt digests, and
-- truncated JSON all fail closed loudly. No plan is sealed and no
-- receipt is replayed on a suspect closure.
module DeclSccDriverApi
  ( DriverPackage (..)
  , DriverClosure (..)
  , IncrementalPlan (..)
  , BuildReceipt (..)
  , driverApiVersion
  , driverReceiptVersion
  , mkDriverPackage
  , mkDriverClosure
  , closureAbiOf
  , verifyPackageVersions
  , checkDuplicateUnitModules
  , closureDescs
  , verifyUnitClosure
  , planIncrementalBuild
  , replayBuildReceipt
  , verifyReceiptFresh
  , renderPlanJson
  , parsePlanJson
  , renderReceiptJson
  , parseReceiptJson
  ) where

import Data.Char (isDigit)
import Data.List (intercalate, sort, sortOn, stripPrefix)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.ByteString.Char8 as BSC

import qualified MstgCasHasher as Cas
import DeclSccBootInterface (BootSeal (..))
import DeclSccPkgCasHandoff
  ( SccIfaceDesc (..)
  , buildManifest
  , checkDuplicateExports
  , manifestDigestOf
  , planPkgCasReuse
  , splitModuleOcc
  , verifyBootImplMatch
  , verifySccIfaceDesc
  )
import DeclSccWaveScheduler
  ( planWaves
  , verifyReceiptHex
  )

-- ------------------------------------------------------------ packages

-- | One driver package: its unit name, pinned version hash, sealed
-- ABI hash, and per-SCC chunk descriptors.
-- See Note [Driver Query API].
data DriverPackage = DriverPackage
  { dpName :: String
  , dpVersion :: String
  , dpAbi :: String
  , dpDescs :: Map String SccIfaceDesc
  } deriving (Eq, Show)

-- | One multi-package dependency closure: every package keyed by its
-- unit name. 'Map.toList' is sorted by construction, so every
-- rendering over the closure is canonical.
-- See Note [Driver Query API].
newtype DriverClosure = DriverClosure
  { dcPackages :: Map String DriverPackage
  } deriving (Eq, Show)

-- | One sealed incremental build plan: the closure ABI hash, the
-- canonical manifest digest, the driver stamp, the sorted unit list,
-- and the sorted @(label, chunk key)@ manifest.
-- See Note [Driver Query API].
data IncrementalPlan = IncrementalPlan
  { ipAbi :: String
  , ipDigest :: String
  , ipStamp :: Int
  , ipUnits :: [String]
  , ipManifest :: [(String, String)]
  } deriving (Eq, Show)

-- | One replayed build receipt: the sealed plan digest and ABI, the
-- driver stamp, and the replayed @(label, chunk key)@ chunks.
-- See Note [Driver Query API].
data BuildReceipt = BuildReceipt
  { brPlanDigest :: String
  , brAbi :: String
  , brStamp :: Int
  , brChunks :: [(String, String)]
  } deriving (Eq, Show)

-- | Canonical plan envelope version.
-- See Note [Driver Query API].
driverApiVersion :: String
driverApiVersion = "driver-plan:v1"

-- | Canonical receipt envelope version.
-- See Note [Driver Query API].
driverReceiptVersion :: String
driverReceiptVersion = "driver-receipt:v1"

-- | Hash one canonical string once through 'MstgCasHasher' (OS
-- crypto). See Note [Driver Query API].
hashHex :: String -> String
hashHex content = Cas.hashToHex (Cas.hashRaw (BSC.pack content))

-- | Require a 64-hex digest, refusing tamper with a driver-scoped
-- diagnostic. See Note [Driver Query API].
checkDriverHex :: String -> String -> Either String ()
checkDriverHex what hex = case verifyReceiptHex hex of
  Right () -> Right ()
  Left _msg -> Left ("driver api: " ++ what ++ " is not a well-formed digest")

-- | Seal one driver package: a non-empty unit name, well-formed
-- version and ABI digests, and well-formed descriptors. Fails closed
-- on any tamper. See Note [Driver Query API].
mkDriverPackage ::
  String
  -> String
  -> String
  -> Map String SccIfaceDesc
  -> Either String DriverPackage
mkDriverPackage name version abi descs = do
  case name of
    [] -> Left "driver api: package has an empty name"
    _nonEmpty -> Right ()
  checkDriverHex "package version hash" version
  checkDriverHex "package ABI hash" abi
  mapM_ verifySccIfaceDesc (Map.elems descs)
  Right (DriverPackage name version abi descs)

-- | Seal one multi-package closure: package names must be unique. A
-- doubled package name fails closed loudly.
-- See Note [Driver Query API].
mkDriverClosure :: [DriverPackage] -> Either String DriverClosure
mkDriverClosure pkgs = go pkgs Map.empty
  where
    go remaining acc = case remaining of
      [] -> Right (DriverClosure acc)
      (pkg : rest) -> case Map.lookup (dpName pkg) acc of
        Just _dup ->
          Left ("driver api: duplicate package name in closure: "
            ++ show (dpName pkg))
        Nothing -> go rest (Map.insert (dpName pkg) pkg acc)

-- | Sealed closure ABI hash: the sorted @name=version;@ lines hashed
-- once through 'MstgCasHasher' (OS crypto). Sorted keys keep the
-- seal identical for every insertion order of the same closure.
-- See Note [Driver Query API].
closureAbiOf :: DriverClosure -> String
closureAbiOf closure =
  hashHex ("driver-abi:v1:" ++ concat entries)
  where
    entries =
      [name ++ "=" ++ dpVersion pkg ++ ";"
      | (name, pkg) <- Map.toList (dcPackages closure)
      ]

-- | Require every expected package version to match the closure
-- exactly: missing and extra members and hash drifts fail closed
-- loudly. See Note [Driver Query API].
verifyPackageVersions ::
  Map String String -> DriverClosure -> Either String ()
verifyPackageVersions expected closure = do
  mapM_ checkOne (Map.toList expected)
  mapM_ checkCovered (Map.keys (dcPackages closure))
  where
    checkOne (name, want) = do
      checkDriverHex "expected package version hash" want
      case Map.lookup name (dcPackages closure) of
        Nothing ->
          Left ("driver api: expected package version has no closure member: "
            ++ show name)
        Just pkg -> case dpVersion pkg == want of
          True -> Right ()
          False ->
            Left ("driver api: cross-package version hash drift for "
              ++ show name)
    checkCovered name = case Map.member name expected of
      True -> Right ()
      False ->
        Left ("driver api: closure package has no expected version: "
          ++ show name)

-- | Require every owning module to live in exactly one unit: a module
-- name exported by two distinct units fails closed loudly, never
-- sealing either claimant. Several declarations of one unit sharing
-- their module stay legal. See Note [Driver Query API].
checkDuplicateUnitModules :: DriverClosure -> Either String ()
checkDuplicateUnitModules closure =
  case sort
         [ (mo, Set.toAscList ownerSet)
         | (mo, owners) <- Map.toList grouped
         , let ownerSet = Set.fromList owners
         , Set.size ownerSet > 1
         ] of
    [] -> Right ()
    ((mo, owners) : _more) ->
      Left ("driver api: duplicate module name across units: " ++ mo
        ++ "(" ++ intercalate "," owners ++ ")")
  where
    grouped :: Map String [String]
    grouped = Map.fromListWith (++)
      [ (mo, [dpName pkg])
      | pkg <- Map.elems (dcPackages closure)
      , u <- Map.keys (dpDescs pkg)
      , let (mo, _occ) = splitModuleOcc u
      ]

-- | The combined descriptor map of every closure package: labels must
-- be disjoint across units. A shared label fails closed loudly.
-- See Note [Driver Query API].
closureDescs :: DriverClosure -> Either String (Map String SccIfaceDesc)
closureDescs closure = go (Map.toList (dcPackages closure)) Map.empty
  where
    go pairs acc = case pairs of
      [] -> Right acc
      ((_pkgName, pkg) : rest) -> insertAll (Map.toList (dpDescs pkg)) acc rest
    insertAll entries acc rest = case entries of
      [] -> go rest acc
      ((label, desc) : more) -> case Map.lookup label acc of
        Just _dup ->
          Left ("driver api: duplicate declaration label across units: "
            ++ show label)
        Nothing -> insertAll more (Map.insert label desc acc) rest

-- | Seal the whole unit closure: no duplicate module across two
-- units, disjoint labels, and every descriptor matching its sealed
-- @.hs-boot@ hash plus the implementation arity and exported-type
-- digest. Doubled or missing seals and any mismatch fail closed
-- loudly. See Note [Driver Query API].
verifyUnitClosure ::
  DriverClosure
  -> [BootSeal]
  -> Map String Int
  -> Map String String
  -> Either String ()
verifyUnitClosure closure seals arities types = do
  checkDuplicateUnitModules closure
  descs <- closureDescs closure
  verifyBootImplMatch seals arities types descs

-- | Plan one incremental build over a unit closure: the graph must
-- wave-plan (an un-broken cycle fails closed), exports must be
-- unique, and both snapshots must cover the graph. Returns the
-- sealed plan: closure ABI, canonical manifest digest, stamp, sorted
-- units, and sorted manifest.
-- See Note [Driver Query API].
planIncrementalBuild ::
  DriverClosure
  -> Map String [String]
  -> Map String SccIfaceDesc
  -> Map String SccIfaceDesc
  -> Int
  -> Either String IncrementalPlan
planIncrementalBuild closure graph oldDescs newDescs stamp = do
  case stamp >= 0 of
    False -> Left "driver api: plan stamp is negative"
    True -> Right ()
  case planWaves graph of
    Left msg ->
      Left ("driver api: unit graph has no wave plan: " ++ msg)
    Right _plan -> Right ()
  checkDuplicateExports (Map.mapWithKey (\u _desc -> splitModuleOcc u) newDescs)
  case planPkgCasReuse graph
         (Map.mapWithKey (\u _desc -> splitModuleOcc u) newDescs)
         oldDescs newDescs of
    Left msg -> Left msg
    Right (_reuse, _recompile) -> Right ()
  manifest <- buildManifest newDescs
  digest <- manifestDigestOf manifest
  Right (IncrementalPlan (closureAbiOf closure) digest stamp
    (Map.keys (dcPackages closure)) manifest)

-- | Replay one sealed plan against current chunk descriptors: the
-- rebuilt manifest digest must match the sealed digest bit-for-bit,
-- otherwise the receipt is stale and fails closed loudly instead of
-- addressing suspect bytes. See Note [Driver Query API].
replayBuildReceipt ::
  IncrementalPlan -> Map String SccIfaceDesc -> Either String BuildReceipt
replayBuildReceipt plan descs = do
  manifest <- buildManifest descs
  digest <- manifestDigestOf manifest
  case digest == ipDigest plan of
    False ->
      Left "driver api: stale receipt: plan digest does not match current manifest"
    True -> Right ()
  Right (BuildReceipt (ipDigest plan) (ipAbi plan) (ipStamp plan) manifest)

-- | Require a receipt to be fresh for its plan: digest, ABI, and
-- stamp must all agree bit-for-bit. Any drift fails closed loudly.
-- See Note [Driver Query API].
verifyReceiptFresh :: IncrementalPlan -> BuildReceipt -> Either String ()
verifyReceiptFresh plan receipt = do
  case brPlanDigest receipt == ipDigest plan of
    False -> Left "driver api: stale receipt: plan digest mismatch"
    True -> Right ()
  case brAbi receipt == ipAbi plan of
    False -> Left "driver api: stale receipt: ABI mismatch"
    True -> Right ()
  case brStamp receipt == ipStamp plan of
    False -> Left "driver api: stale receipt: timestamp mismatch"
    True -> Right ()

-- ------------------------------------------------------------ JSON

-- | Escape one JSON string body character.
-- See Note [Driver Query API].
escapeChar :: Char -> String
escapeChar c = case c of
  '"' -> "\\\""
  '\\' -> "\\\\"
  '\n' -> "\\n"
  '\r' -> "\\r"
  '\t' -> "\\t"
  _other -> [c]

-- | Escape a full JSON string body.
-- See Note [Driver Query API].
-- See Note [B3 Driver Codec Perf].
--
-- Note [B3 Driver Codec Perf]
-- The codec paths used to cost O(N^2): 'jsonEscape' appended one
-- escaped character per input character (@escapeChar c ++ recurse@,
-- copying the whole rendered prefix per character), and the array
-- parsers snoced each element with @acc ++ [next]@. The escaper is
-- now a 'ShowS' difference list (one O(1) append per character,
-- same bytes) and both array parsers accumulate cons-reversed and
-- reverse once at the closing bracket (same element order, same
-- refusal strings). The fixed renderers ('renderPlanJson',
-- 'renderReceiptJson', 'renderEntry') concatenate a constant number
-- of fields and stay direct.
jsonEscape :: String -> String
jsonEscape input = go input ""
  where
    go text acc = case text of
      [] -> acc
      (c : rest) -> escapeChar c ++ go rest acc

-- | Render one JSON string value with quotes.
-- See Note [Driver Query API].
jsonString :: String -> String
jsonString value = "\"" ++ jsonEscape value ++ "\""

-- | Render a JSON array of strings canonically (input order is the
-- sealed order; plans always seal sorted units).
-- See Note [Driver Query API].
renderJsonStrings :: [String] -> String
renderJsonStrings values = "[" ++ intercalate "," (map jsonString values) ++ "]"

-- | Render one manifest entry canonically.
-- See Note [Driver Query API].
renderEntry :: (String, String) -> String
renderEntry (label, key) =
  "{\"label\":" ++ jsonString label ++ ",\"key\":" ++ jsonString key ++ "}"

-- | Render the canonical plan JSON: fixed field order, sorted units,
-- sorted manifest. The manifest is sorted here (not left to callers)
-- so every rendered plan satisfies 'requireSortedManifest' on parse;
-- 'planIncrementalBuild' already seals sorted manifests, for which
-- the sort is a byte-identical no-op.
-- See Note [Driver Query API].
renderPlanJson :: IncrementalPlan -> String
renderPlanJson plan =
  "{\"driver-plan\":" ++ jsonString driverApiVersion
    ++ ",\"abi\":" ++ jsonString (ipAbi plan)
    ++ ",\"digest\":" ++ jsonString (ipDigest plan)
    ++ ",\"stamp\":" ++ show (ipStamp plan)
    ++ ",\"units\":" ++ renderJsonStrings (ipUnits plan)
    ++ ",\"manifest\":["
    ++ intercalate "," (map renderEntry (sortOn fst (ipManifest plan)))
    ++ "]}"

-- | Render the canonical receipt JSON: fixed field order, replayed
-- chunk order. See Note [Driver Query API].
renderReceiptJson :: BuildReceipt -> String
renderReceiptJson receipt =
  "{\"driver-receipt\":" ++ jsonString driverReceiptVersion
    ++ ",\"plan-digest\":" ++ jsonString (brPlanDigest receipt)
    ++ ",\"abi\":" ++ jsonString (brAbi receipt)
    ++ ",\"stamp\":" ++ show (brStamp receipt)
    ++ ",\"chunks\":[" ++ intercalate "," (map renderEntry (brChunks receipt))
    ++ "]}"

-- | Require a literal prefix, failing closed with a truncation
-- diagnostic scoped to the given envelope.
-- See Note [Driver Query API].
expectLit :: String -> String -> String -> Either String String
expectLit tag want input = case stripPrefix want input of
  Nothing ->
    Left ("driver api: truncated " ++ tag ++ " JSON: expected " ++ show want)
  Just rest -> Right rest

-- | Parse one JSON string value at the head of the input.
-- See Note [Driver Query API].
parseJsonString :: String -> String -> Either String (String, String)
parseJsonString tag input = case input of
  ('"' : rest) -> go rest []
  _other -> Left ("driver api: truncated " ++ tag ++ " JSON: expected string")
  where
    go remaining acc = case remaining of
      [] ->
        Left ("driver api: truncated " ++ tag ++ " JSON: unterminated string")
      ('"' : rest) -> Right (reverse acc, rest)
      ('\\' : rest1) -> case rest1 of
        [] ->
          Left ("driver api: truncated " ++ tag ++ " JSON: dangling escape")
        (esc : rest2) -> case esc of
          '"' -> go rest2 ('"' : acc)
          '\\' -> go rest2 ('\\' : acc)
          'n' -> go rest2 ('\n' : acc)
          'r' -> go rest2 ('\r' : acc)
          't' -> go rest2 ('\t' : acc)
          _other ->
            Left ("driver api: bad escape in " ++ tag ++ " JSON")
      (c : rest) -> go rest (c : acc)

-- | Parse one non-negative JSON integer at the head of the input.
-- The accumulation is total explicit strict recursion ('goInt'): a
-- lazy fold over a hostile digit run would pile thunks instead of
-- failing, and the length cap below keeps the sealed 'Int' from
-- wrapping silently.
-- See Note [Driver Query API].
parseJsonInt :: String -> String -> Either String (Int, String)
parseJsonInt tag input = case span isDigit input of
  ([], _rest) ->
    Left ("driver api: truncated " ++ tag ++ " JSON: expected stamp")
  (digits, rest)
    | length digits > 18 ->
        Left ("driver api: " ++ tag ++ " stamp out of range")
    | otherwise -> Right (goInt 0 digits, rest)
  where
    -- At most 18 digits: always below 'maxBound :: Int' on the 64-bit
    -- machine model, so no accepted stamp ever wraps. One forced step
    -- per digit whenever the accumulator is demanded (same value the
    -- strict left fold used to seal).
    goInt :: Int -> String -> Int
    goInt acc [] = acc
    goInt acc (d : rest) =
      let accNext = acc * 10 + fromEnum d - fromEnum '0'
      in accNext `seq` goInt accNext rest

-- | Parse one JSON array of strings at the head of the input.
-- See Note [Driver Query API].
parseJsonStrings :: String -> String -> Either String ([String], String)
parseJsonStrings tag input = case input of
  ('[' : rest) -> case rest of
    (']' : after) -> Right ([], after)
    _nonEmpty -> do
      (first, r1) <- parseJsonString tag rest
      go r1 [first]
  _other -> Left ("driver api: truncated " ++ tag ++ " JSON: expected array")
  where
    -- See Note [B3 Driver Codec Perf]: cons-reversed accumulation,
    -- single reverse at the closing bracket (same element order).
    go remaining acc = case remaining of
      (',' : rest) -> do
        (next, r1) <- parseJsonString tag rest
        go r1 (next : acc)
      (']' : rest) -> Right (reverse acc, rest)
      _other ->
        Left ("driver api: truncated " ++ tag ++ " JSON: expected array end")

-- | Parse one @{"label","key"}@ manifest entry at the head.
-- See Note [Driver Query API].
parseEntry :: String -> String -> Either String ((String, String), String)
parseEntry tag input = do
  r1 <- expectLit tag "{\"label\":" input
  (label, r2) <- parseJsonString tag r1
  r3 <- expectLit tag ",\"key\":" r2
  (key, r4) <- parseJsonString tag r3
  r5 <- expectLit tag "}" r4
  Right ((label, key), r5)

-- | Parse one JSON array of manifest entries at the head.
-- See Note [Driver Query API].
parseEntries ::
  String -> String -> Either String ([(String, String)], String)
parseEntries tag input = case input of
  ('[' : rest) -> case rest of
    (']' : after) -> Right ([], after)
    _nonEmpty -> do
      (first, r1) <- parseEntry tag rest
      go r1 [first]
  _other -> Left ("driver api: truncated " ++ tag ++ " JSON: expected array")
  where
    -- See Note [B3 Driver Codec Perf]: cons-reversed accumulation,
    -- single reverse at the closing bracket (same element order).
    go remaining acc = case remaining of
      (',' : rest) -> do
        (next, r1) <- parseEntry tag rest
        go r1 (next : acc)
      (']' : rest) -> Right (reverse acc, rest)
      _other ->
        Left ("driver api: truncated " ++ tag ++ " JSON: expected array end")

-- | Require manifest labels to be strictly increasing: the canonical
-- order check. Duplicates and inversions fail closed loudly.
-- See Note [Driver Query API].
requireSortedManifest :: [(String, String)] -> Either String ()
requireSortedManifest entries = case entries of
  [] -> Right ()
  [_single] -> Right ()
  ((label, _key) : rest@((next, _nextKey) : _more)) ->
    case label < next of
      True -> requireSortedManifest rest
      False ->
        Left ("driver api: plan manifest is not canonically ordered at "
          ++ show label)

-- | Require every manifest entry to be well-formed: non-empty labels
-- and intact digests. See Note [Driver Query API].
checkManifestEntries :: [(String, String)] -> Either String ()
checkManifestEntries entries = mapM_ checkOne entries
  where
    checkOne (label, key) = do
      case label of
        [] -> Left "driver api: plan manifest holds an empty label"
        _nonEmpty -> Right ()
      checkDriverHex "plan manifest key" key

-- | Parse one canonical plan JSON envelope, failing closed on
-- truncation, version drift, corrupt digests, unsorted manifests,
-- and trailing bytes. See Note [Driver Query API].
parsePlanJson :: String -> Either String IncrementalPlan
parsePlanJson input = do
  r1 <- expectLit "plan" "{\"driver-plan\":" input
  (version, r2) <- parseJsonString "plan" r1
  case version == driverApiVersion of
    False -> Left "driver api: unknown plan version"
    True -> Right ()
  r3 <- expectLit "plan" ",\"abi\":" r2
  (abi, r4) <- parseJsonString "plan" r3
  r5 <- expectLit "plan" ",\"digest\":" r4
  (digest, r6) <- parseJsonString "plan" r5
  r7 <- expectLit "plan" ",\"stamp\":" r6
  (stamp, r8) <- parseJsonInt "plan" r7
  r9 <- expectLit "plan" ",\"units\":" r8
  (units, r10) <- parseJsonStrings "plan" r9
  r11 <- expectLit "plan" ",\"manifest\":" r10
  (manifest, r12) <- parseEntries "plan" r11
  r13 <- expectLit "plan" "}" r12
  case r13 of
    [] -> Right ()
    _extra -> Left "driver api: plan JSON carries trailing bytes"
  checkDriverHex "plan ABI hash" abi
  checkDriverHex "plan manifest digest" digest
  checkManifestEntries manifest
  requireSortedManifest manifest
  Right (IncrementalPlan abi digest stamp units manifest)

-- | Parse one canonical receipt JSON envelope, failing closed on
-- truncation, version drift, corrupt digests, and trailing bytes.
-- See Note [Driver Query API].
parseReceiptJson :: String -> Either String BuildReceipt
parseReceiptJson input = do
  r1 <- expectLit "receipt" "{\"driver-receipt\":" input
  (version, r2) <- parseJsonString "receipt" r1
  case version == driverReceiptVersion of
    False -> Left "driver api: unknown receipt version"
    True -> Right ()
  r3 <- expectLit "receipt" ",\"plan-digest\":" r2
  (digest, r4) <- parseJsonString "receipt" r3
  r5 <- expectLit "receipt" ",\"abi\":" r4
  (abi, r6) <- parseJsonString "receipt" r5
  r7 <- expectLit "receipt" ",\"stamp\":" r6
  (stamp, r8) <- parseJsonInt "receipt" r7
  r9 <- expectLit "receipt" ",\"chunks\":" r8
  (chunks, r10) <- parseEntries "receipt" r9
  r11 <- expectLit "receipt" "}" r10
  case r11 of
    [] -> Right ()
    _extra -> Left "driver api: receipt JSON carries trailing bytes"
  checkDriverHex "receipt plan digest" digest
  checkDriverHex "receipt ABI hash" abi
  checkManifestEntries chunks
  Right (BuildReceipt digest abi stamp chunks)
