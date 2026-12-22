-- SPDX-License-Identifier: Apache-2.0
-- | Strict production boot index: read a production @JarWriter@
-- archive (STORED @<owner>.class@ plus @<owner>.link.json@ pairs,
-- owners @hs\/<unit>\/<Module\/Path>@) into its validated link
-- manifests. Pure and total: no I/O, nothing is executed, and every
-- malformed, corrupt, unsupported or non-production shape refuses
-- with 'Left' instead of being silently dropped or repaired.
--
-- The gate, in order: the ZIP must parse through
-- 'JarWriter.readZipEntriesRaw' (which already refuses encrypted
-- entries, unsupported methods, multi-disk/ZIP64-sentinel archives
-- and STORED CRC mismatches); every entry must be STORED with
-- agreeing sizes (the production writer never compresses, so a
-- DEFLATED archive -- the pinned Java boot-archive shape -- is
-- refused, never spliced); entry paths must be unique and
-- normalized exactly as the writer requires; every entry must be
-- one half of a class\/manifest pair (no @META-INF@ manifest, no
-- entry record, no @bridge\/@ artifact is accepted, silently or
-- otherwise); every class sibling must be present and the whole
-- class set must clear the pure production validator
-- 'JvmEmitVerify.verifyProductionAbiClasses' under its entry
-- owners (structurally complete ClassFile v69, declared
-- @this_class@ exactly the entry owner, @Code@\/@Con@ superclass,
-- Loader-allowlisted references -- so arbitrary bytes, an 8-byte
-- @CAFEBABE@ header, a truncated pool and a real class filed
-- under the wrong owner all refuse, and a @bridge\/rt\/@ reference
-- refuses structurally, never by substring scan); every manifest
-- payload must validate and re-encode canonically through
-- 'LinkMetadata' (all-ASCII payloads via its strict-cursor
-- 'ByteString' client, others via strict UTF-8 decoding),
-- (which preserves the full schema, statics and static_defs
-- included); the manifest @class@ must equal the entry owner and
-- the owner derived from its unit\/module by the
-- @ghcjvm.rts.UnitPaths.modulePrefix@ rule; every declared
-- binding's unit (and module, modulo the root-main exception)
-- must equal its manifest header -- constructor rows are shared
-- boot rows and are deliberately not unit-checked or cross-
-- manifest deduplicated; no binding identity may repeat
-- across manifests; and a marked manifest's SHA-256 must match its paired
-- class's @GhcForwarders@ attribute payload (both absent on
-- legacy archives passes unchanged).
--
-- Note [Workers-bearing Java manifests]: the pinned Java
-- boot-archive manifests carry a top-level @workers@ section that
-- the version-2 'LinkMetadata' schema does not model, so
-- 'LinkMetadata.decodeManifest' refuses them (unknown key) and the
-- values are never stripped to force acceptance. This index reads
-- production-'JarWriter' output, whose manifests are exactly the
-- 'LinkMetadata' canonical encoding.
module JvmProductionBootIndex
  ( readProductionBootIndex
  , validateProductionBootEntries
  ) where

import JvmEmitVerify (checkClassForwardingEvidence, verifyProductionAbiClasses)
import JvmProductionStatics (moduleOwner)
import Data.List (isPrefixOf, isSuffixOf, sort, sortOn)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import JarWriter (ZipEntryRaw (..), decodeNameBytes, readZipEntriesRaw)
import qualified LinkMetadata as LM
import PkgCasHash (sha256Checked)

-- | Read a production boot jar's manifests, sorted by entry path.
-- Refuses (with no partial result) on any malformed, corrupt,
-- compressed, unpaired, non-canonical, owner-mismatched or
-- identity-duplicating input.
readProductionBootIndex :: BS.ByteString -> Either String [LM.Manifest]
readProductionBootIndex bytes = do
  entries <- case readZipEntriesRaw bytes of
    Left why -> Left ("production-boot-index: " ++ why)
    Right rows -> Right rows
  validateProductionBootEntries entries

-- | Pure production index validator over already-decoded raw
-- entries: the single strict gate a snapshot must clear on the
-- exact entries it will package, before any manifest stripping
-- or other assembly-side filtering. 'readProductionBootIndex'
-- is the raw decoder followed by this validator.
validateProductionBootEntries :: [ZipEntryRaw] -> Either String [LM.Manifest]
validateProductionBootEntries entries = do
  mapM_ checkStoredShape entries
  case firstDuplicate (map zerPath entries) of
    Just dup -> refuse ("duplicate entry path \"" ++ dup ++ "\" (paths are unique, normalized production jar paths)")
    Nothing -> Right ()
  mapM_ checkNormalized (map zerPath entries)
  case [zerPath e | e <- entries, not (isLinkPath (zerPath e) || isClassPath (zerPath e))] of
    (bad : _) -> refuse ("unsupported boot entry \"" ++ bad
      ++ "\" (a boot index carries only paired <owner>.class and <owner>.link.json entries under hs/; bridge, META-INF and entry artifacts are refused, never skipped)")
    [] -> Right ()
  let links = sortOn zerPath [e | e <- entries, isLinkPath (zerPath e)]
      paths = map zerPath entries
  if null links
    then refuse "no .link.json manifests in boot jar"
    else Right ()
  mapM_ (checkSibling paths) links
  mapM_ (checkOrphanSibling paths) [e | e <- entries, isClassPath (zerPath e)]
  checkClassSet [ (dropSuffixOf classSuffix (zerPath e), zerPayload e)
                | e <- entries, isClassPath (zerPath e) ]
  manifests <- mapM decodeManifestEntry links
  let bindings = concatMap LM.manifestBindings manifests
  if LM.hasDuplicateBindings bindings
    then case firstDuplicate (map (LM.identityKey . LM.bindingId) bindings) of
      Just dup -> refuse ("duplicate binding identity across boot manifests: " ++ dup)
      Nothing -> refuse "duplicate binding identity across boot manifests"
    else Right ()
  -- Class-bound forwarding evidence: one owner map built once,
  -- so pairing each manifest with its class sibling is a
  -- logarithmic lookup per manifest, never a quadratic join.
  let classByOwner = Map.fromList
        [ (dropSuffixOf classSuffix (zerPath e), zerPayload e)
        | e <- entries, isClassPath (zerPath e) ]
  mapM_ (checkPairForwarding classByOwner) (zip links manifests)
  Right manifests

refuse :: String -> Either String a
refuse why = Left ("production-boot-index: " ++ why)

-- ------------------------------------------------------------ entry shape

-- | Production jars are STORED: a compressed entry (method 8)
-- refuses by name, as does a STORED entry whose uncompressed size
-- disagrees with its payload (corruption the splicing reader does
-- not check).
checkStoredShape :: ZipEntryRaw -> Either String ()
checkStoredShape e
  | zerMethod e /= 0 =
      refuse ("unsupported compression method " ++ show (zerMethod e)
        ++ " for \"" ++ zerPath e ++ "\" (production boot jars are STORED)")
  | toInteger (zerUncompSize e) /= toInteger (BS.length (zerPayload e)) =
      refuse ("entry \"" ++ zerPath e ++ "\" stored sizes disagree (corrupt STORED entry)")
  | otherwise = Right ()

-- | The writer's normalized-path rules ('JarWriter' entry names):
-- non-empty, no NUL, backslash or control characters, no leading
-- or trailing slash, and no empty, @.@ or @..@ segments.
checkNormalized :: String -> Either String ()
checkNormalized p
  | null p = refuse "empty entry path"
  | '\0' `elem` p = refuse ("entry path carries NUL: \"" ++ p ++ "\"")
  | '\\' `elem` p = refuse ("entry path carries a backslash: \"" ++ p ++ "\"")
  | any (\c -> c < ' ' || c == '\x7f') p =
      refuse ("entry path carries a control character: \"" ++ p ++ "\"")
  | "/" `isPrefixOf` p = refuse ("entry path has a leading slash: \"" ++ p ++ "\"")
  | "/" `isSuffixOf` p = refuse ("entry path has a trailing slash: \"" ++ p ++ "\"")
  | any null segments = refuse ("entry path has an empty segment: \"" ++ p ++ "\"")
  | any (\s -> s == "." || s == "..") segments =
      refuse ("entry path carries . or .. segments: \"" ++ p ++ "\"")
  | otherwise = Right ()
  where
    segments = splitSlash p

splitSlash :: String -> [String]
splitSlash [] = [""]
splitSlash ('/' : rest) = "" : splitSlash rest
splitSlash (c : rest) = case splitSlash rest of
  piece : pieces -> (c : piece) : pieces
  [] -> [[c]]

-- | Sorted-adjacent duplicate scan: deterministic first duplicate
-- in sorted order, total on every list.
firstDuplicate :: [String] -> Maybe String
firstDuplicate vals = go (sort vals)
  where
    go [] = Nothing
    go [_] = Nothing
    go (a : rest@(b : _))
      | a == b = Just a
      | otherwise = go rest

-- ------------------------------------------------------------ pairing

linkSuffix, classSuffix :: String
linkSuffix = ".link.json"
classSuffix = ".class"

isLinkPath :: String -> Bool
isLinkPath = isSuffixOf linkSuffix

isClassPath :: String -> Bool
isClassPath p = isSuffixOf classSuffix p && not (isLinkPath p)

dropSuffixOf :: String -> String -> String
dropSuffixOf suffix p = take (length p - length suffix) p

-- | Every manifest needs its class sibling at @<owner>.class@.
checkSibling :: [String] -> ZipEntryRaw -> Either String ()
checkSibling paths e =
  let owner = dropSuffixOf linkSuffix (zerPath e)
      sibling = owner ++ classSuffix
  in if sibling `elem` paths
       then Right ()
       else refuse ("manifest \"" ++ zerPath e ++ "\" has no matching class sibling \"" ++ sibling ++ "\"")

-- | Every class needs its manifest sibling, 1-to-1.
checkOrphanSibling :: [String] -> ZipEntryRaw -> Either String ()
checkOrphanSibling paths e =
  let owner = dropSuffixOf classSuffix (zerPath e)
      sibling = owner ++ linkSuffix
  in if sibling `elem` paths
       then Right ()
       else refuse ("class \"" ++ zerPath e ++ "\" has no matching manifest sibling \"" ++ sibling ++ "\"")

-- | Class payloads: the whole set must clear the pure production
-- validator under its entry owners -- structurally complete
-- ClassFile v69, declared @this_class@ exactly the entry owner,
-- @Code@\/@Con@ superclass, Loader-allowlisted references. This is
-- the production gate 'JvmProductionLower' output is built to
-- pass (see Note [Production ABI Preflight] in 'JvmEmitVerify');
-- no home-grown header or substring scan stands in for it, so
-- arbitrary bytes, a bare @CAFEBABE@ header, a truncated pool and
-- a sibling class filed under the wrong owner all refuse, while a
-- valid class merely containing the text @bridge\/rt\/@ in a
-- non-reference pool entry is not refused for that text alone.
checkClassSet :: [(String, BS.ByteString)] -> Either String ()
checkClassSet classes = case verifyProductionAbiClasses [] classes of
  Left why -> refuse why
  Right _ -> Right ()

-- ------------------------------------------------------------ manifests

-- | Decode one manifest entry: canonical 'LinkMetadata' validation
-- with byte-exact re-encoding (ASCII payloads via the ByteString
-- client, others via strict UTF-8), entry
-- owner equality, and unit\/module derivation equality.
decodeManifestEntry :: ZipEntryRaw -> Either String LM.Manifest
decodeManifestEntry e = do
  -- All-ASCII payloads (every canonical boot manifest) parse through
  -- the strict-cursor ByteString client, so no document-sized Char
  -- list is built; a payload with any byte at or above 128 keeps the
  -- original strict-UTF-8 decode and String client unchanged.
  (m, canonical) <-
    if BS.all (< 128) (zerPayload e)
      then case LM.decodeManifestCheckedBytes (zerPayload e) of
        Left why -> refuse ("manifest \"" ++ zerPath e ++ "\": " ++ why)
        Right m -> Right m
      else do
        text <- case decodeNameBytes (zerPayload e) of
          Left why -> refuse ("manifest \"" ++ zerPath e ++ "\" is not strict UTF-8: " ++ why)
          Right t -> Right t
        case LM.decodeManifestChecked text of
          Left why -> refuse ("manifest \"" ++ zerPath e ++ "\": " ++ why)
          Right m -> Right m
  if canonical
    then Right ()
    else refuse ("manifest \"" ++ zerPath e ++ "\" is not canonical (re-encoding differs)")
  let owner = dropSuffixOf linkSuffix (zerPath e)
  if LM.manifestClass m == owner
    then Right ()
    else refuse ("manifest \"" ++ zerPath e ++ "\" owner mismatch: manifest class \""
      ++ LM.manifestClass m ++ "\", entry owner \"" ++ owner ++ "\"")
  derived <- case moduleOwner (LM.manifestUnit m) (LM.manifestModule m) of
    Left err -> refuse ("manifest " ++ zerPath e ++ " owner mismatch: " ++ err)
    Right path -> Right path
  if derived == owner then Right ()
    else refuse ("manifest " ++ zerPath e ++ " owner mismatch: unit/module derive "
                 ++ derived ++ ", entry owner " ++ owner)
  mapM_ (checkBindingHeader (zerPath e) m) (LM.manifestBindings m)
  Right m

-- | Every declared binding must name this manifest's header unit
-- and module. 'LinkMetadata.decodeBinding' enforces the module
-- (with the root-main exception) but not the unit, so a binding
-- from another unit in the same-named module would otherwise be
-- indexed under this manifest's identity. Constructor rows are
-- shared boot rows (the same @I#@ row legitimately repeats in
-- many manifests) and are not checked here.
checkBindingHeader :: String -> LM.Manifest -> LM.Binding -> Either String ()
checkBindingHeader path m b
  | LM.identUnit ident /= LM.manifestUnit m =
      refuse ("manifest \"" ++ path ++ "\" binding " ++ LM.prettyIdentity ident
        ++ " names unit \"" ++ LM.identUnit ident ++ "\", header unit is \""
        ++ LM.manifestUnit m ++ "\"")
  | LM.identModule ident /= LM.manifestModule m && not (isRootMainBinding m ident) =
      refuse ("manifest \"" ++ path ++ "\" binding " ++ LM.prettyIdentity ident
        ++ " names module \"" ++ LM.identModule ident ++ "\", header module is \""
        ++ LM.manifestModule m ++ "\"")
  | otherwise = Right ()
  where
    ident = LM.bindingId b

-- | The H0 root-main exception, mirroring the unexported
-- @LinkMetadata.isRootMain@: a home-unit manifest carries its own
-- unit's @:Main.main@ (@v@, unnumbered) binder, so the identity
-- unit must equal the manifest unit (a non-@main@ home unit such
-- as @p1-0@ keeps its distinct qualified main identity). Exact
-- like the original: @binding@ entity, namespace @v@, no @ord@,
-- no @parent@ -- the exception never widens any other field.
isRootMainBinding :: LM.Manifest -> LM.Identity -> Bool
isRootMainBinding m ident =
  not (null (LM.manifestUnit m))
    && LM.manifestUnit m == LM.identUnit ident
    && LM.identEntity ident == "binding"
    && LM.identModule ident == ":Main"
    && LM.identName ident == "main"
    && LM.identNs ident == "v"
    && LM.identOrd ident == Nothing
    && LM.identParent ident == Nothing

-- | The canonicality and owner checks above have already paired the
-- decoded manifest with this entry. Hash the original bytes exactly.
-- See Note [Class-Bound Forwarding Evidence] in JvmEmitVerify.
checkPairForwarding :: Map.Map String BS.ByteString -> (ZipEntryRaw, LM.Manifest) -> Either String ()
checkPairForwarding classByOwner (entry, m) = do
  let owner = LM.manifestClass m
  expected <- if any ((== LM.KindForwardFunction) . LM.bindingKind) (LM.manifestBindings m)
    then case sha256Checked (zerPayload entry) of
      Just digest -> Right (Just digest)
      Nothing -> refuse ("cannot hash forwarding manifest for " ++ owner)
    else Right Nothing
  classBytes <- case Map.lookup owner classByOwner of
    Just bytes -> Right bytes
    Nothing -> refuse ("no matching class sibling for " ++ owner)
  case checkClassForwardingEvidence owner classBytes expected of
    Left why -> refuse why
    Right () -> Right ()
