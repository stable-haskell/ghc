-- SPDX-License-Identifier: Apache-2.0
-- | Pure-Haskell @.NET NativeAOT@ (@ilc@) pipeline for
-- @clr-unknown-net10-aot-ghc@: root descriptors, response files, and
-- multi-RID native packaging with zero Python (INV-COMP-006).
--
-- @ilc@ runs whole-program IL trimming (@--trimmode:full@): any type or
-- method not named by a root descriptor is deleted from the image. Our
-- typed @Closure@\/@Pap@ hierarchy needs no runtime reflection, but the
-- entrypoints, @[UnmanagedCallersOnly]@ C FFI exports, and
-- @GhcClr.Rts@ closure types must still be rooted explicitly, or the
-- trimmer severs the RTS. 'rootDescriptorXml' generates that
-- deterministic @.rd.xml@; 'ilcResponseFile' and 'nativeLinkerRsp'
-- generate the exact @ilc@ and native-linker response files for every
-- supported target RID.
--
-- Six target RIDs are supported: @osx-arm64@, @osx-x64@, @linux-x64@,
-- @linux-arm64@, @win-x64@, and @win-arm64@. Native bootstrapper stubs
-- (@<10 ms@ cold start) are emitted directly by the pure-Haskell
-- writers 'peCoffStubBytes', 'machoStubBytes', and 'elfStubBytes' (no
-- host linker call), and recognized back by 'verifyPeCoffStub',
-- 'verifyMachOStub', and 'verifyElfStub'.
--
-- Host confinement: no absolute tool paths are embedded anywhere (the
-- toolchain is resolved as the bare names @ilc@\/@clang@\/@link@ on
-- @PATH@); 'confineOutputPath' rejects absolute paths and @..@
-- escapes so a build can never write outside its output directory.
-- Every byte emitted here is deterministic: inputs are sorted and
-- deduplicated, timestamps are fixed constants, and repeated builds
-- are byte-identical.
-- Note [Tier11 B3 ILC Linearization]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The Tier-11 slice linearizes the remaining descriptor hot paths
-- behind the exact legacy shapes (INV-QUAL-006: no benchmark-name
-- special-casing anywhere in this section):
--
-- * 'parseRidB11': first-hit search over 'allTargetRids' (the legacy
--   @filter ...@ built the full match list to select its single
--   element); 'parseRid' delegates with the identical verdict;
-- * 'minusSortedB11'\/'intersectSortedB11': linear merges over the
--   sorted-nubbed closure sets (the legacy cold-split and overlap
--   checks ran one 'elem' scan per element); 'rootDescriptorXmlB3'
--   and 'rootDescriptorXmlB3Checked' delegate with byte-identical
--   output and messages;
-- * 'rootDescriptorXmlB11': single-pass 'ShowS' rendering of the B3
--   descriptor (no @(++)@ chains, no intermediate line lists);
--   'rootDescriptorXmlB3' is exactly the builder applied to the
--   empty output.
module ClrIlcPipeline
  ( TargetRid (..)
  , allTargetRids
  , parseRid
  , parseRidB11
  , ridName
  , ridOsName
  , ridArchName
  , ridExeExt
  , isWindowsRid
  , rootDescriptorXml
  , rootDescriptorXmlB3
  , rootDescriptorXmlB11
  , rootDescriptorXmlB3Checked
  , minusSortedB11
  , intersectSortedB11
  , rootDescriptorXmlB8
  , xmlEscapeB8
  , sortedNubB8
  , ilcResponseFile
  , ilcResponseFileB8
  , ilcResponseFileChecked
  , nativeLinkerRsp
  , nativeLinkerRspB8
  , nativeLinkerRspChecked
  , verifyIlcResponseFile
  , verifyNativeLinkerRsp
  , verifyRootDescriptorXmlB3
  , confineIlcInputs
  , aotBundleFiles
  , aotBundleFilesChecked
  , linkerToolFor
  , peCoffStubBytes
  , machoStubBytes
  , elfStubBytes
  , verifyPeCoffStub
  , verifyMachOStub
  , verifyElfStub
  , confineOutputPath
  , isConfinedPath
  , ilcToolName
  , sortedNubB3
  , parseRidB3
  , minusSortedB3
  , intersectSortedB3
  , rootDescriptorXmlB3Text
  , maxStructTotalBytes
  , maxStructFieldCount
  , maxValueTupleArity
  , StructFieldLayout (..)
  , validateIlcCapFlags
  , validateAssemblyName
  , validateTargetAssembly
  , validateStructLayout
  , validateValueTupleLayout
  ) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Char (isAlpha, isControl, isSpace, toLower)
import Data.List (isPrefixOf, isSuffixOf, sort, sortBy)
import Data.Ord (comparing)
import CodeAtom (ArchABI (..), CodeAtom, mkAtom)
import ElfVerifier (verifyElf)
import ElfWriter (ElfKind (..), ElfMachine (..), emitElf)
import MachOVerifier (verifyMachO)
import MachOWriter (emitMachO)
import PeCoffVerifier (verifyPe)
import PeCoffWriter (PeArch (..), PeKind (..), emitPe)

-- | The six NativeAOT target RIDs.
data TargetRid
  = RidOsxArm64
  | RidOsxX64
  | RidLinuxX64
  | RidLinuxArm64
  | RidWinX64
  | RidWinArm64
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | All six RIDs in deterministic emission order.
allTargetRids :: [TargetRid]
allTargetRids = [minBound .. maxBound]

-- | Canonical RID string (@osx-arm64@, ...).
ridName :: TargetRid -> String
ridName RidOsxArm64 = "osx-arm64"
ridName RidOsxX64 = "osx-x64"
ridName RidLinuxX64 = "linux-x64"
ridName RidLinuxArm64 = "linux-arm64"
ridName RidWinX64 = "win-x64"
ridName RidWinArm64 = "win-arm64"

-- | Parse a canonical RID string with a first-hit search: the
-- RIDs are visited in deterministic emission order and the first
-- name match wins, exactly as selecting the single element of the
-- legacy filtered list did, but without building it
-- (see Note [Tier11 B3 ILC Linearization]).
parseRidB11 :: String -> Maybe TargetRid
parseRidB11 s = go allTargetRids
  where
    go :: [TargetRid] -> Maybe TargetRid
    go [] = Nothing
    go (r : rs)
      | ridName r == s = Just r
      | otherwise = go rs

-- | Parse a canonical RID string.
parseRid :: String -> Maybe TargetRid
parseRid = parseRidB11

-- | OS component of the RID (@macos@\/@linux@\/@windows@).
ridOsName :: TargetRid -> String
ridOsName RidOsxArm64 = "macos"
ridOsName RidOsxX64 = "macos"
ridOsName RidLinuxX64 = "linux"
ridOsName RidLinuxArm64 = "linux"
ridOsName RidWinX64 = "windows"
ridOsName RidWinArm64 = "windows"

-- | Architecture component (@arm64@\/@x64@).
ridArchName :: TargetRid -> String
ridArchName RidOsxArm64 = "arm64"
ridArchName RidOsxX64 = "x64"
ridArchName RidLinuxX64 = "x64"
ridArchName RidLinuxArm64 = "arm64"
ridArchName RidWinX64 = "x64"
ridArchName RidWinArm64 = "arm64"

-- | Native executable extension (@.exe@ on Windows, empty elsewhere).
ridExeExt :: TargetRid -> String
ridExeExt r
  | isWindowsRid r = ".exe"
  | otherwise = ""

-- | True for the Windows RIDs (PE32+ @.exe@ emission). Every
-- constructor is named explicitly: a future 'TargetRid' variant
-- fails compilation here (via @-Wincomplete-uni-patterns@) instead
-- of silently classifying as non-Windows.
isWindowsRid :: TargetRid -> Bool
isWindowsRid RidWinX64 = True
isWindowsRid RidWinArm64 = True
isWindowsRid RidOsxArm64 = False
isWindowsRid RidOsxX64 = False
isWindowsRid RidLinuxX64 = False
isWindowsRid RidLinuxArm64 = False

-- | Bare @ilc@ tool name: resolved via @PATH@, never an absolute path.
ilcToolName :: String
ilcToolName = "ilc"

-- Note [Tier8 B3 ILC Builders]
-- Tier8 tightens the root-descriptor and response-file hot paths
-- behind the exact legacy shapes (byte-identical by construction,
-- see Note [B3 Cold-Trimmed Roots]): 'xmlEscapeB8' escapes with a
-- single-pass 'ShowS' builder (no intermediate per-character list);
-- 'sortedNubB8' replaces every @sort (nub ...)@ site (descriptors,
-- response files, confinement) with sort plus adjacent
-- deduplication (identical output, no quadratic 'nub');
-- 'rootDescriptorXmlB8' renders the descriptor over those cores;
-- 'ilcResponseFileB8'\/'nativeLinkerRspB8' render the response files
-- with single-pass 'ShowS' builders (no @(++)@ chains, no
-- intermediate line list). The legacy entry points delegate to the
-- B8 cores. Every helper is general-purpose and benchmark-agnostic
-- (INV-QUAL-006: no benchmark-name special-casing anywhere in this
-- section).

-- | Escape the five XML predefined entities.
xmlEscape :: String -> String
xmlEscape s = xmlEscapeB8 s ""

-- | Single-pass XML escape builder (see Note [Tier8 B3 ILC
-- Builders]). Applying it to the empty output is exactly
-- 'xmlEscape'.
xmlEscapeB8 :: String -> ShowS
xmlEscapeB8 [] = id
xmlEscapeB8 ('&' : rest) = showString "&amp;" . xmlEscapeB8 rest
xmlEscapeB8 ('<' : rest) = showString "&lt;" . xmlEscapeB8 rest
xmlEscapeB8 ('>' : rest) = showString "&gt;" . xmlEscapeB8 rest
xmlEscapeB8 ('"' : rest) = showString "&quot;" . xmlEscapeB8 rest
xmlEscapeB8 ('\'' : rest) = showString "&apos;" . xmlEscapeB8 rest
xmlEscapeB8 (c : rest) = showChar c . xmlEscapeB8 rest

-- | Sorted unique elements of an ordered list: sort once, then drop
-- adjacent duplicates in a single pass (see Note [Tier8 B3 ILC
-- Builders]). The output is exactly @sort (nub xs)@ with no
-- quadratic 'nub'.
sortedNubB8 :: Ord a => [a] -> [a]
sortedNubB8 = dedupSortedB8 . sort
  where
    dedupSortedB8 :: Eq a => [a] -> [a]
    dedupSortedB8 [] = []
    dedupSortedB8 [x] = [x]
    dedupSortedB8 (x : rest@(y : _))
      | x == y = dedupSortedB8 rest
      | otherwise = x : dedupSortedB8 rest

-- | Deterministic root descriptor (@<app>.rd.xml@) against
-- @--trimmode:full@. Roots the entrypoints, the
-- @[UnmanagedCallersOnly]@ C FFI exports, and every @GhcClr.Rts@
-- closure type the typed hierarchy can instantiate. Inputs are
-- sorted and deduplicated, so repeated builds are byte-identical.
rootDescriptorXml
  :: String -> [String] -> [String] -> [String] -> String
rootDescriptorXml app entryPoints ffiExports closureTypes =
  rootDescriptorXmlB8 app entryPoints ffiExports closureTypes

-- | Deterministic root descriptor core over the Tier8 builders
-- (see Note [Tier8 B3 ILC Builders]): identical output to the legacy
-- 'rootDescriptorXml'.
rootDescriptorXmlB8
  :: String -> [String] -> [String] -> [String] -> String
rootDescriptorXmlB8 app entryPoints ffiExports closureTypes =
  unlines
    [ "<?xml version=\"1.0\" encoding=\"utf-8\"?>"
    , "<!-- clr-unknown-net10-aot-ghc root descriptor for " ++ xmlEscape app
        ++ ": trimmode=full, zero runtime reflection required. -->"
    , "<Directives>"
    , "  <Application>"
    , "    <Assembly Name=\"" ++ xmlEscape app ++ "\" Dynamic=\"Required All\">"
    , "      <!-- Haskell entrypoints: trimming must not sever main. -->"
    , entryXml
    , "      <!-- [UnmanagedCallersOnly] C FFI exports (native call targets). -->"
    , ffiXml
    , "      <!-- GhcClr.Rts closure hierarchy (typed, reflection-free). -->"
    , closureXml
    , "    </Assembly>"
    , "  </Application>"
    , "</Directives>"
    ]
  where
    entryXml = unlines
      [ "      <Type Name=\"" ++ xmlEscape e ++ "\" Preserve=\"all\" />"
      | e <- sortedNubB8 entryPoints
      ]
    ffiXml = unlines
      [ "      <Method Name=\"" ++ xmlEscape f
          ++ "\" Preserve=\"all\" UnmanagedCallersOnly=\"true\" />"
      | f <- sortedNubB8 ffiExports
      ]
    closureXml = unlines
      [ "      <Type Name=\"GhcClr.Rts." ++ xmlEscape c ++ "\" Preserve=\"all\" />"
      | c <- sortedNubB8 closureTypes
      ]

-- Note [B3 Cold-Trimmed Roots]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'rootDescriptorXml' roots every closure type with @Preserve="all"@,
-- which additionally retains that type's standalone reflection and
-- stack-trace metadata through @--trimmode:full@. Most closure types
-- are only ever reached statically from the hot roots (entrypoints,
-- FFI exports, hot closures), so the B3 descriptor
-- ('rootDescriptorXmlB3') splits the closure set: hot types keep
-- @Preserve="all"@, cold types are emitted as bare @<Type>@ roots
-- (code kept via static reachability, no forced standalone
-- reflection\/stack-trace retention). Entrypoints and FFI exports are
-- never cold. On hot\/cold overlap the hot set wins in the total
-- core; the checked gate ('rootDescriptorXmlB3Checked') refuses
-- overlap outright so callers classify cleanly.
--
-- | Sorted difference of two sorted lists: the elements of the
-- first list absent from the second, in order, in one linear merge
-- (see Note [Tier11 B3 ILC Linearization]). On sorted-nubbed
-- inputs this is exactly the legacy @[c | c <- cold, not (c `elem`
-- hot)]@ cold-split with no per-element scan.
minusSortedB11 :: Ord a => [a] -> [a] -> [a]
minusSortedB11 [] _ = []
minusSortedB11 xs [] = xs
minusSortedB11 (x : xs) (y : ys) = case compare x y of
  LT -> x : minusSortedB11 xs (y : ys)
  EQ -> minusSortedB11 xs ys
  GT -> minusSortedB11 (x : xs) ys

-- | Sorted intersection of two sorted lists: the shared elements in
-- order, in one linear merge (see Note [Tier11 B3 ILC
-- Linearization]). On sorted-nubbed inputs this is exactly the
-- legacy @[c | c <- cold, c `elem` hot]@ overlap check with no
-- per-element scan.
intersectSortedB11 :: Ord a => [a] -> [a] -> [a]
intersectSortedB11 [] _ = []
intersectSortedB11 _ [] = []
intersectSortedB11 (x : xs) (y : ys) = case compare x y of
  LT -> intersectSortedB11 xs (y : ys)
  EQ -> x : intersectSortedB11 xs ys
  GT -> intersectSortedB11 (x : xs) ys

-- | Deterministic B3 root descriptor rendered with a single-pass
-- 'ShowS' builder (see Note [Tier11 B3 ILC Linearization]):
-- applying it to the empty output is exactly 'rootDescriptorXmlB3'.
rootDescriptorXmlB11
  :: String -> [String] -> [String] -> [String] -> [String] -> ShowS
rootDescriptorXmlB11 app entryPoints ffiExports hotClosures coldClosures =
  showString "<?xml version=\"1.0\" encoding=\"utf-8\"?>\n"
  . showString "<!-- clr-unknown-net10-aot-ghc B3 root descriptor for "
  . showString (xmlEscape app)
  . showString ": trimmode=full, cold-trimmed. -->\n"
  . showString "<Directives>\n  <Application>\n"
  . showString "    <Assembly Name=\"" . showString (xmlEscape app)
  . showString "\" Dynamic=\"Required All\">\n"
  . showString "      <!-- Haskell entrypoints: trimming must not sever main. -->\n"
  . renderEntry (sortedNubB8 entryPoints)
  . showString "      <!-- [UnmanagedCallersOnly] C FFI exports (native call targets). -->\n"
  . renderFfi (sortedNubB8 ffiExports)
  . showString "      <!-- GhcClr.Rts closure hierarchy: hot (reflection-retained). -->\n"
  . renderHot hotSet
  . showString "      <!-- GhcClr.Rts closure hierarchy: cold (code-only roots). -->\n"
  . renderCold coldOnly
  . showString "    </Assembly>\n  </Application>\n</Directives>\n"
  where
    hotSet = sortedNubB8 hotClosures
    coldOnly = minusSortedB11 (sortedNubB8 coldClosures) hotSet
    renderEntry :: [String] -> ShowS
    renderEntry [] = id
    renderEntry (e : es) =
      showString "      <Type Name=\"" . showString (xmlEscape e)
      . showString "\" Preserve=\"all\" />\n" . renderEntry es
    renderFfi :: [String] -> ShowS
    renderFfi [] = id
    renderFfi (f : fs) =
      showString "      <Method Name=\"" . showString (xmlEscape f)
      . showString "\" Preserve=\"all\" UnmanagedCallersOnly=\"true\" />\n"
      . renderFfi fs
    renderHot :: [String] -> ShowS
    renderHot [] = id
    renderHot (c : cs) =
      showString "      <Type Name=\"GhcClr.Rts." . showString (xmlEscape c)
      . showString "\" Preserve=\"all\" />\n" . renderHot cs
    renderCold :: [String] -> ShowS
    renderCold [] = id
    renderCold (c : cs) =
      showString "      <Type Name=\"GhcClr.Rts." . showString (xmlEscape c)
      . showString "\" />\n" . renderCold cs

-- See Note [B3 Cold-Trimmed Roots].
rootDescriptorXmlB3
  :: String -> [String] -> [String] -> [String] -> [String] -> String
rootDescriptorXmlB3 app entryPoints ffiExports hotClosures coldClosures =
  rootDescriptorXmlB11 app entryPoints ffiExports hotClosures coldClosures ""

-- | Checked B3 root descriptor: refuses an empty app name and any
-- hot\/cold overlap fail-closed (See Note [B3 Cold-Trimmed Roots]).
rootDescriptorXmlB3Checked
  :: String -> [String] -> [String] -> [String] -> [String] -> Either String String
rootDescriptorXmlB3Checked app entryPoints ffiExports hotClosures coldClosures
  | null app = Left "refusing empty app name for B3 root descriptor"
  | any isBlankOrControl (entryPoints ++ ffiExports ++ hotClosures ++ coldClosures) =
      Left "refusing blank or control-character root descriptor token"
  | not (null overlap) =
      Left ("refusing hot/cold closure overlap: " ++ unwords overlap)
  | otherwise =
      Right (rootDescriptorXmlB3 app entryPoints ffiExports hotClosures coldClosures)
  where
    hotSet = sortedNubB8 hotClosures
    overlap = intersectSortedB11 (sortedNubB8 coldClosures) hotSet

-- | True for a descriptor\/flag token that cannot name a root: blank
-- (empty or all-whitespace) or carrying a control character, which
-- would inject extra lines into the line-oriented @.rd.xml@ and
-- response-file formats when emitted verbatim.
isBlankOrControl :: String -> Bool
isBlankOrControl s = all isSpace s || any isControl s

-- | Exact @ilc@ response file (@<app>.ilc.rsp@) for one RID.
-- Deterministic: fixed flag order, sorted extra references.
ilcResponseFile :: String -> TargetRid -> [String] -> String
ilcResponseFile app rid extraRefs = ilcResponseFileB8 app rid extraRefs ""

-- | Single-pass @ilc@ response-file builder (see Note [Tier8 B3 ILC
-- Builders]): fixed flag order with sorted references and no
-- intermediate line list. Applying it to the empty output is exactly
-- 'ilcResponseFile'.
ilcResponseFileB8 :: String -> TargetRid -> [String] -> ShowS
ilcResponseFileB8 app rid extraRefs =
  showString "# clr-unknown-net10-aot-ghc ilc response file (deterministic)\n"
    . showString "-o:" . showString app . showChar '.'
    . showString (ridName rid) . showString ".out\n"
    . showString "--runtimeidentifier:" . showString (ridName rid)
    . showChar '\n'
    . showString "--trimmode:full\n"
    . showString "--zeroinitall\n"
    . showString "--initonlyfields:strict\n"
    . showString "--rootdescriptor:" . showString app . showString ".rd.xml\n"
    . showString "--native\n"
    . renderRefs (sortedNubB8 extraRefs)
    . showString "--deterministic\n"
    . showString "--os:" . showString (ridOsName rid) . showChar '\n'
    . showString "--arch:" . showString (ridArchName rid) . showChar '\n'
  where
    renderRefs :: [String] -> ShowS
    renderRefs [] = id
    renderRefs (r : rs) =
      showString "-r:" . showString r . showChar '\n' . renderRefs rs

-- | Checked @ilc@ response file: refuses an empty app name and any
-- unconfined extra reference (absolute path, @..@ escape, remote
-- URL) fail-closed, then emits the canonical deterministic file.
ilcResponseFileChecked :: String -> TargetRid -> [String] -> Either String String
ilcResponseFileChecked app rid extraRefs
  | null app = Left "refusing empty app name for ilc response file"
  | isBlankOrControl app =
      Left "refusing blank or control-character app name for ilc response file"
  | otherwise = do
      confined <- confineIlcInputs extraRefs
      Right (ilcResponseFile app rid confined)

-- | Re-parse a candidate @ilc@ response file against the canonical
-- emission for @(app, rid, extraRefs)@: exact line-for-line equality,
-- with the first differing line reported. Truncation, RID swaps,
-- reordered reference lines, and duplicate reference lines all fail
-- closed here (the canonical file is already sorted and deduplicated).
verifyIlcResponseFile :: String -> String -> TargetRid -> [String] -> Either String ()
verifyIlcResponseFile content app rid extraRefs = do
  canonical <- ilcResponseFileChecked app rid extraRefs
  verifyCanonicalText "ilc response file" content canonical

-- | Re-parse a candidate native-linker response file against the
-- canonical emission for @(app, rid, objects)@: exact equality with
-- the first differing line reported, as for 'verifyIlcResponseFile'.
-- A swapped RID, reordered or duplicated object line, an injected
-- extra line, or a confinement violation in the inputs fails closed.
verifyNativeLinkerRsp
  :: String -> String -> TargetRid -> [FilePath] -> Either String ()
verifyNativeLinkerRsp content app rid objects = do
  canonical <- nativeLinkerRspChecked app rid objects
  verifyCanonicalText "native linker response file" content canonical

-- | Re-parse a candidate B3 root descriptor against the canonical
-- emission for its inputs: exact equality with the first differing
-- line reported. A tampered root (added, dropped, or reclassified
-- hot\/cold), a swapped app name, or a blank\/overlapping input set
-- fails closed.
verifyRootDescriptorXmlB3
  :: String -> String -> [String] -> [String] -> [String] -> [String]
  -> Either String ()
verifyRootDescriptorXmlB3 content app entryPoints ffiExports hotClosures coldClosures = do
  canonical <- rootDescriptorXmlB3Checked
    app entryPoints ffiExports hotClosures coldClosures
  verifyCanonicalText "B3 root descriptor" content canonical

-- | Exact-equality verification of a generated text artifact against
-- its canonical emission, reporting the first differing line.
verifyCanonicalText :: String -> String -> String -> Either String ()
verifyCanonicalText label content canonical
  | content == canonical = Right ()
  | otherwise = Left (firstDiff content canonical)
  where
    firstDiff :: String -> String -> String
    firstDiff got want = case mismatch (lines got) (lines want) 1 of
      Nothing ->
        label ++ " differs (line count or trailing newline)"
      Just (n, g, w) ->
        label ++ " line " ++ show n
          ++ ": got " ++ show g ++ ", want " ++ show w
    mismatch :: [String] -> [String] -> Int -> Maybe (Int, String, String)
    mismatch (g : gs) (w : ws) n
      | g == w = mismatch gs ws (n + 1)
      | otherwise = Just (n, g, w)
    mismatch _got _want _n = Nothing

-- | Native linker tool for one RID: @link@ on Windows, @clang@
-- elsewhere (bare @PATH@ names, zero Python).
linkerToolFor :: TargetRid -> String
linkerToolFor r
  | isWindowsRid r = "link"
  | otherwise = "clang"

-- | Native linker response file for one RID. Windows RIDs route to
-- @link@, macOS to the Xcode linker via @clang@, Linux to @clang@
-- with the ELF target triple: all bare @PATH@ names, zero Python.
nativeLinkerRsp :: String -> TargetRid -> [FilePath] -> String
nativeLinkerRsp app rid objects = nativeLinkerRspB8 app rid objects ""

-- | Single-pass native linker response-file builder (see Note
-- [Tier8 B3 ILC Builders]): fixed header with sorted objects and no
-- intermediate line list. Applying it to the empty output is exactly
-- 'nativeLinkerRsp'.
nativeLinkerRspB8 :: String -> TargetRid -> [FilePath] -> ShowS
nativeLinkerRspB8 app rid objects =
  showString "# clr-unknown-net10-aot-ghc native linker response file\n"
    . showString "# rid=" . showString (ridName rid) . showChar '\n'
    . showString "# tool=" . showString (linkerToolFor rid) . showChar '\n'
    . showString "-out:" . showString app . showString (ridExeExt rid)
    . showChar '\n'
    . renderObjs (sortedNubB8 objects)
  where
    renderObjs :: [FilePath] -> ShowS
    renderObjs [] = id
    renderObjs (o : os) =
      showString o . showChar '\n' . renderObjs os

-- | Confine every response-file input to the build directory:
-- sorted, deduplicated, and fail-closed on the first absolute path,
-- @..@ escape, or remote URL.
confineIlcInputs :: [FilePath] -> Either String [FilePath]
confineIlcInputs refs = do
  confined <- mapM confineOutputPath refs
  Right (sortedNubB8 confined)

-- | Checked native linker response file: refuses an empty app name
-- and any unconfined object path fail-closed, then emits the
-- canonical deterministic file.
nativeLinkerRspChecked :: String -> TargetRid -> [FilePath] -> Either String String
nativeLinkerRspChecked app rid objects
  | null app = Left "refusing empty app name for native linker response file"
  | isBlankOrControl app =
      Left "refusing blank or control-character app name for native linker response file"
  | otherwise = do
      confined <- confineIlcInputs objects
      Right (nativeLinkerRsp app rid confined)

-- | Bundle member names for one AOT application and RID.
aotBundleFiles :: String -> TargetRid -> [FilePath]
aotBundleFiles app rid =
  [ app ++ ridExeExt rid
  , app ++ ".rd.xml"
  , app ++ ".ilc.rsp"
  , app ++ "." ++ ridName rid ++ ".link.rsp"
  ]

-- | Checked AOT bundle member names: the app name must pass
-- 'validateAssemblyName' and every emitted member name must stay
-- confined to the build directory, fail-closed. The unchecked
-- 'aotBundleFiles' remains for callers that already validated.
aotBundleFilesChecked :: String -> TargetRid -> Either String [FilePath]
aotBundleFilesChecked app rid = do
  validApp <- validateAssemblyName app
  mapM confineOutputPath (aotBundleFiles validApp rid)

-- ------------------------------------------------------------ stubs

-- | Read-only application identity payload embedded into native stubs.
appRodata :: String -> ByteString
appRodata app = BS.pack (map (fromIntegral . fromEnum) (app ++ "\0"))

-- | Minimal 8-byte @mov w0, #0; ret@ ARM64 bootstrapper instruction sequence.
arm64Ret0 :: ByteString
arm64Ret0 = BS.pack [0x00, 0x00, 0x80, 0x52, 0xC0, 0x03, 0x5F, 0xD6]

-- | Minimal 4-byte @xor eax, eax; ret; nop@ x86-64 bootstrapper instruction sequence.
x64Ret0 :: ByteString
x64Ret0 = BS.pack [0x31, 0xC0, 0xC3, 0x90]

bootAtom :: ArchABI -> String -> ByteString -> String -> CodeAtom
bootAtom arch app code entrySym =
  mkAtom arch (app ++ ".boot") code (appRodata app) 4 [] [entrySym] []

-- | Pure-Haskell complete PE32+ executable bootstrapper image emitted via
-- 'PeCoffWriter.emitPe' and structurally verifiable via 'PeCoffVerifier.verifyPe'.
peCoffStubBytes :: String -> ByteString
peCoffStubBytes app =
  case emitPe PeAmd64 PeExe
         [bootAtom LinuxX86_64 app x64Ret0 "mainCRTStartup"]
         "mainCRTStartup"
         [("KERNEL32.dll", ["ExitProcess"])] of
    Right bs -> bs
    Left why -> error ("peCoffStubBytes: " ++ why)

-- | Pure-Haskell complete 64-bit ARM64 Mach-O PIE bootstrapper image
-- (including per-4 KB page SHA-256 @LC_CODE_SIGNATURE@) emitted via
-- 'MachOWriter.emitMachO' and structurally verifiable via 'MachOVerifier.verifyMachO'.
machoStubBytes :: String -> ByteString
machoStubBytes app =
  case emitMachO
         [bootAtom DarwinArm64 app arm64Ret0 "_main"]
         "_main"
         (if null app then "aot" else app) of
    Right bs -> bs
    Left why -> error ("machoStubBytes: " ++ why)

-- | Pure-Haskell complete 64-bit ELF PIE bootstrapper image emitted via
-- 'ElfWriter.emitElf' and structurally verifiable via 'ElfVerifier.verifyElf'.
elfStubBytes :: String -> ByteString
elfStubBytes app =
  case emitElf ElfPie ElfX86_64
         [bootAtom LinuxX86_64 app x64Ret0 "_start"]
         "_start" of
    Right bs -> bs
    Left why -> error ("elfStubBytes: " ++ why)

-- | Full structural verification of a PE32+ bootstrapper via 'PeCoffVerifier.verifyPe'.
verifyPeCoffStub :: ByteString -> Either String ()
verifyPeCoffStub bs = verifyPe PeAmd64 PeExe bs >> Right ()

-- | Full structural & per-page SHA-256 signature verification of a Mach-O
-- bootstrapper via 'MachOVerifier.verifyMachO'.
verifyMachOStub :: ByteString -> Either String ()
verifyMachOStub bs = verifyMachO bs >> Right ()

-- | Full structural verification of an ELF64 bootstrapper via 'ElfVerifier.verifyElf'.
verifyElfStub :: ByteString -> Either String ()
verifyElfStub bs = verifyElf ElfPie ElfX86_64 bs >> Right ()

-- ------------------------------------------------------------ confinement

-- | True when an output path is confined: relative, with no @..@
-- segment (across both @\/@ and @\\@), no POSIX or Windows drive/UNC
-- prefix, and no control character (a newline or tab in a path would
-- inject extra lines into the line-oriented response files this
-- module emits). A segment made only of dots and spaces with at
-- least two dots (@.. @, @...@, @.. .@) also escapes confinement:
-- Win32 path normalization strips trailing spaces and dots from
-- each segment, collapsing such a segment onto @..@ (or the empty
-- segment) on Windows RIDs even though it is not textually @..@.
-- A lone @.@ segment (current directory) stays confined.
isConfinedPath :: FilePath -> Bool
isConfinedPath p =
  not (null p)
    && not (any isControl p)
    && not (isAbs p)
    && not (any isEscapeSegment (splitPath p))
  where
    isAbs :: FilePath -> Bool
    isAbs ('/' : _) = True
    isAbs ('\\' : _) = True
    isAbs (d : ':' : _) | isAlpha d = True
    isAbs _ = False
    isEscapeSegment :: String -> Bool
    isEscapeSegment seg =
      length (filter (== '.') seg) >= 2 && all isDotOrSpace seg
      where
        isDotOrSpace :: Char -> Bool
        isDotOrSpace c = c == '.' || c == ' '
    splitPath :: FilePath -> [String]
    splitPath = splitSeps
    splitSeps :: String -> [String]
    splitSeps "" = [""]
    splitSeps s = case break (\c -> c == '/' || c == '\\') s of
      (w, "") -> [w]
      (w, _ : rest) -> w : splitSeps rest

-- | Confine an output path to the build directory ('Left' on escape).
confineOutputPath :: FilePath -> Either String FilePath
confineOutputPath p
  | any isControl p =
      Left ("refusing path with control character: " ++ p)
  | "://" `isInfixOf'` p = Left ("refusing remote path: " ++ p)
  | not (isConfinedPath p) = Left ("refusing unconfined path: " ++ p)
  | otherwise = Right p
  where
    isInfixOf' :: String -> String -> Bool
    isInfixOf' needle hay = any (isPrefixOf needle) (tails hay)
    tails :: [a] -> [[a]]
    tails [] = [[]]
    tails xs@(_ : rest) = xs : tails rest

-- ------------------------------------------------------------ B3 live driver
--
-- B3 entries over the Tier-8\/Tier-11 linear cores behind the exact
-- legacy shapes (see Note [B3 CLR Live Driver Perf] in 'JstgToCil';
-- INV-QUAL-006: no benchmark-name special-casing anywhere in this
-- section).

-- | Sorted unique elements in @O(N log N)@ (see Note [B3 CLR Live
-- Driver Perf] in 'JstgToCil'): exactly 'sortedNubB8' with no
-- quadratic 'nub'.
sortedNubB3 :: Ord a => [a] -> [a]
sortedNubB3 = sortedNubB8

-- | Parse a canonical RID string with a first-hit search (see Note
-- [B3 CLR Live Driver Perf] in 'JstgToCil'): exactly 'parseRidB11'
-- with no intermediate match list.
parseRidB3 :: String -> Maybe TargetRid
parseRidB3 = parseRidB11

-- | Sorted difference of two sorted lists in one linear merge (see
-- Note [B3 CLR Live Driver Perf] in 'JstgToCil'): exactly
-- 'minusSortedB11' with no per-element 'elem' scan.
minusSortedB3 :: Ord a => [a] -> [a] -> [a]
minusSortedB3 = minusSortedB11

-- | Sorted intersection of two sorted lists in one linear merge
-- (see Note [B3 CLR Live Driver Perf] in 'JstgToCil'): exactly
-- 'intersectSortedB11' with no per-element 'elem' scan.
intersectSortedB3 :: Ord a => [a] -> [a] -> [a]
intersectSortedB3 = intersectSortedB11

-- | Deterministic B3 root descriptor as a plain string (see Note [B3
-- CLR Live Driver Perf] in 'JstgToCil'): applying the Tier-11
-- single-pass 'ShowS' builder to the empty output, exactly
-- @rootDescriptorXmlB11 app entryPoints ffiExports hotClosures
-- coldClosures ""@.
rootDescriptorXmlB3Text
  :: String -> [String] -> [String] -> [String] -> [String] -> String
rootDescriptorXmlB3Text app entryPoints ffiExports hotClosures coldClosures =
  rootDescriptorXmlB11 app entryPoints ffiExports hotClosures coldClosures ""

-- ------------------------------------------------------------ fail-closed validation
--
-- The w192-06 slice validates ILC\/AOT capability flags,
-- assembly\/target paths, and explicit-layout struct\/@ValueTuple@
-- bounds fail-closed. Every entry point below is total: missing
-- inputs (empty lists, empty names), corrupt inputs (blank tokens,
-- duplicates, conflicting flags, unknown RIDs, ill-formed names,
-- negative or past-the-end layout fields), and out-of-bound layouts
-- (oversize totals, excess fields, unrepresentable arities) are
-- 'Left' with a diagnostic. No valid input changes behavior:
-- accepted inputs round-trip unchanged.

-- | Maximum total byte size accepted by 'validateStructLayout' and
-- 'validateValueTupleLayout' (1 MiB: ECMA-335 object-size sanity
-- bound for AOT value-type layouts, far above any real closure).
maxStructTotalBytes :: Int
maxStructTotalBytes = 1048576

-- | Maximum field count accepted by 'validateStructLayout'.
maxStructFieldCount :: Int
maxStructFieldCount = 1024

-- | Maximum flat arity of a @System.ValueTuple@ chain link
-- (@ValueTuple`1@ through @ValueTuple`8@): longer tuples nest the
-- remainder via @TRest@, so a flat layout of more than eight
-- elements is unrepresentable and refused.
maxValueTupleArity :: Int
maxValueTupleArity = 8

-- | One explicit-layout struct field: byte offset and byte size.
data StructFieldLayout = StructFieldLayout
  { sflOffset :: Int
  , sflSize :: Int
  } deriving (Eq, Show)

-- | Validate an ILC\/AOT capability flag list fail-closed. The list
-- must be non-empty (missing), carry no blank token (corrupt) and
-- no duplicate (conflicting), name exactly @--trimmode:full@
-- (missing, corrupt, or conflicting trim modes are refused:
-- NativeAOT trimming deletes unrooted code, so anything but @full@
-- is out of contract), and carry at most one
-- @--runtimeidentifier:@ naming a known 'TargetRid' (unknown or
-- duplicated RIDs are refused). Accepted flags round-trip unchanged.
validateIlcCapFlags :: [String] -> Either String [String]
validateIlcCapFlags [] = Left "refusing empty ilc capability flag list"
validateIlcCapFlags flags
  | any null flags =
      Left "refusing blank ilc capability flag"
  | hasDup (sort flags) =
      Left "refusing duplicated ilc capability flags"
  | otherwise = do
      checkFlagTokens flags
      checkRefFlags flags
      checkTrimModes (trimModes flags)
      checkRidFlags (ridFlags flags)
      Right flags
  where
    hasDup :: [String] -> Bool
    hasDup (a : rest@(b : _))
      | a == b = True
      | otherwise = hasDup rest
    hasDup _ = False
    trimPrefix :: String
    trimPrefix = "--trimmode:"
    trimModes :: [String] -> [String]
    trimModes fs =
      [drop (length trimPrefix) f | f <- fs, trimPrefix `isPrefixOf` f]
    ridPrefix :: String
    ridPrefix = "--runtimeidentifier:"
    ridFlags :: [String] -> [String]
    ridFlags fs =
      [drop (length ridPrefix) f | f <- fs, ridPrefix `isPrefixOf` f]
    checkTrimModes :: [String] -> Either String ()
    checkTrimModes [] =
      Left "refusing ilc flags without --trimmode:full"
    checkTrimModes modes
      | any (/= "full") modes =
          Left ("refusing non-full ilc trimmode: " ++ unwords modes)
      | otherwise = Right ()
    checkRidFlags :: [String] -> Either String ()
    checkRidFlags [] = Right ()
    checkRidFlags [rid] = case parseRidB11 rid of
      Just _ -> Right ()
      Nothing -> Left ("refusing unknown ilc runtimeidentifier: " ++ rid)
    checkRidFlags rids =
      Left ("refusing conflicting ilc runtimeidentifiers: " ++ unwords rids)
    -- A flag token is one response-file token: embedded whitespace
    -- would split it into extra injected tokens when emitted, and
    -- an embedded control character (e.g. @\\x01@, which is neither
    -- whitespace nor printable) would smuggle invisible bytes into
    -- the response file, so both refuse fail-closed. The control
    -- case matters because the whitespace predicate alone admits
    -- every non-space control character.
    checkFlagTokens :: [String] -> Either String ()
    checkFlagTokens fs = case filter badToken fs of
      (bad : _) ->
        Left ("refusing ilc capability flag with whitespace/control: " ++ bad)
      [] -> Right ()
      where
        badToken :: String -> Bool
        badToken tok = any isSpace tok || any isControl tok
    -- Reference flags (@-r:<path>@, the shape 'ilcResponseFile'
    -- emits) must name confined build-directory inputs: an absolute,
    -- traversal, or remote reference would read outside the build.
    checkRefFlags :: [String] -> Either String ()
    checkRefFlags fs = mapM_ confineOutputPath (refPaths fs)
    refPaths :: [String] -> [FilePath]
    refPaths fs =
      [drop (length refPrefix) f | f <- fs, refPrefix `isPrefixOf` f]
    refPrefix :: String
    refPrefix = "-r:"

-- | Validate an AOT assembly simple name fail-closed: non-empty and
-- non-blank (missing), neither @"."@ nor confined-path escapes
-- (absolute paths, @..@ escapes, control characters, and remote URLs
-- via 'confineOutputPath' are refused), free of path separators (an
-- assembly name is not a path), free of @.dll@\/@.exe@ suffixes
-- in any letter case (the pipeline appends extensions itself via
-- 'aotBundleFiles'), with no leading or trailing whitespace and no
-- trailing dot (loaders and filesystems strip both, so an
-- edge-padded name would silently resolve to a different assembly),
-- and free of the Windows-invalid filename characters
-- @< > " | ? *@ (bundle members are emitted as filenames, so such
-- a name is unrepresentable on a supported RID). Interior spaces
-- remain accepted.
validateAssemblyName :: String -> Either String String
validateAssemblyName "" = Left "refusing empty assembly name"
validateAssemblyName app
  | all isSpace app = Left "refusing blank assembly name"
  | app == "." =
      Left "refusing assembly name '.': not a simple name"
  | otherwise = do
      confined <- confineOutputPath app
      checkEdges confined
      checkSeparators confined
      checkInvalidChars confined
      checkSuffix confined
      Right confined
  where
    checkEdges :: String -> Either String ()
    checkEdges s
      | leadingSpace s || trailingSpaceOrDot s =
          Left ("refusing assembly name with edge whitespace/dot: " ++ s)
      | otherwise = Right ()
    leadingSpace :: String -> Bool
    leadingSpace (c : _) = isSpace c
    leadingSpace [] = False
    trailingSpaceOrDot :: String -> Bool
    trailingSpaceOrDot s = case reverse s of
      (c : _) -> isSpace c || c == '.'
      [] -> False
    checkSeparators :: String -> Either String ()
    checkSeparators s
      | any isSep s =
          Left ("refusing assembly name with path separator: " ++ s)
      | otherwise = Right ()
    isSep :: Char -> Bool
    isSep c = c == '/' || c == '\\' || c == ':'
    checkInvalidChars :: String -> Either String ()
    checkInvalidChars s
      | any isInvalid s =
          Left ("refusing assembly name with invalid filename character: " ++ s)
      | otherwise = Right ()
    isInvalid :: Char -> Bool
    isInvalid c =
      c == '<' || c == '>' || c == '"' || c == '|' || c == '?' || c == '*'
    checkSuffix :: String -> Either String ()
    checkSuffix s
      | any (`isSuffixOf` map toLower s) [".dll", ".exe"] =
          Left ("refusing assembly name with binary suffix: " ++ s)
      | otherwise = Right ()

-- | Validate an (assembly, target-RID) pair fail-closed: the
-- assembly name via 'validateAssemblyName', the RID string via
-- 'parseRidB11' (unknown spellings, empty strings, and
-- case variants fail closed: RID matching is exact).
validateTargetAssembly :: String -> String -> Either String (String, TargetRid)
validateTargetAssembly app ridText = do
  validApp <- validateAssemblyName app
  case parseRidB11 ridText of
    Just rid -> Right (validApp, rid)
    Nothing -> Left ("refusing unknown target RID: " ++ ridText)

-- | Validate an explicit-layout struct fail-closed and return its
-- total size: the type name is non-empty (missing), the total lies
-- within @1..maxStructTotalBytes@ (corrupt or out of bound), at
-- least one and at most 'maxStructFieldCount' fields are present
-- (missing or out of bound), every field has a non-negative offset
-- and a positive size (corrupt), every field lies within its total
-- in 'Integer' arithmetic (past-the-end fields are refused without
-- wraparound: @maxBound@ offsets cannot overflow the check), and no
-- two fields overlap (fields are sorted by offset and adjacent
-- extents are compared). Adjacent fields (one ends where the next
-- begins) are accepted.
validateStructLayout :: String -> Int -> [StructFieldLayout] -> Either String Int
validateStructLayout name total fields
  | null name =
      Left "refusing struct layout with empty type name"
  | all isSpace name =
      Left "refusing struct layout with blank type name"
  | total <= 0 =
      Left ("refusing struct layout with non-positive size: " ++ show total)
  | total > maxStructTotalBytes =
      Left ("refusing struct layout exceeding size bound: " ++ show total)
  | null fields =
      Left "refusing struct layout with no fields"
  | length fields > maxStructFieldCount =
      Left "refusing struct layout exceeding field-count bound"
  | otherwise = do
      mapM_ checkField fields
      checkOverlap (sortBy (comparing sflOffset) fields)
      Right total
  where
    totalI :: Integer
    totalI = toInteger total
    checkField :: StructFieldLayout -> Either String ()
    checkField f
      | sflOffset f < 0 =
          Left ("refusing struct field with negative offset: "
            ++ show (sflOffset f))
      | sflSize f <= 0 =
          Left ("refusing struct field with non-positive size: "
            ++ show (sflSize f))
      | toInteger (sflOffset f) + toInteger (sflSize f) > totalI =
          Left ("refusing struct field past the end: offset "
            ++ show (sflOffset f) ++ " size " ++ show (sflSize f))
      | otherwise = Right ()
    checkOverlap :: [StructFieldLayout] -> Either String ()
    checkOverlap (a : rest@(b : _))
      | toInteger (sflOffset b)
          < toInteger (sflOffset a) + toInteger (sflSize a) =
          Left ("refusing overlapping struct fields at offsets "
            ++ show (sflOffset a) ++ " and " ++ show (sflOffset b))
      | otherwise = checkOverlap rest
    checkOverlap _ = Right ()

-- | Validate a flat @System.ValueTuple@ element layout fail-closed
-- and return its total byte size: the element list is non-empty
-- (missing), holds at most 'maxValueTupleArity' entries (a longer
-- flat tuple nests via @TRest@ and is unrepresentable here), every
-- element is positive (corrupt), and the 'Integer' total stays
-- within 'maxStructTotalBytes' (out of bound).
validateValueTupleLayout :: [Int] -> Either String Int
validateValueTupleLayout [] = Left "refusing empty valuetuple layout"
validateValueTupleLayout elems
  | length elems > maxValueTupleArity =
      Left ("refusing valuetuple arity exceeding bound: "
        ++ show (length elems))
  | any (<= 0) elems =
      Left "refusing valuetuple layout with non-positive element"
  | totalI > toInteger maxStructTotalBytes =
      Left "refusing valuetuple layout exceeding size bound"
  | otherwise = Right (fromInteger totalI)
  where
    totalI :: Integer
    totalI = sum (map toInteger elems)
