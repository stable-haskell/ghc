-- SPDX-License-Identifier: Apache-2.0
-- | Production executable packaging: turn the STORED user-only
-- class\/manifest archive emitted by
-- 'JvmProductionLower.lowerProductionArchiveWith' into the user rows
-- of a standalone executable JAR.
--
-- The archive is validated in full by
-- 'JvmProductionBootIndex.readProductionBootIndex' (STORED paired
-- @<owner>.class@ \/ @<owner>.link.json@ entries only, structurally
-- complete production classes under their entry owners, canonical
-- 'LinkMetadata' manifests, no duplicate binding identities), so
-- legacy @bridge\/@ artifacts, missing or unpaired siblings,
-- duplicate paths and misshapen classes refuse before any entry
-- record is considered. The root is then required to be the exact
-- synthetic @:Main.main@ the @ghcjvm.rts.JarMain@ launcher enforces
-- (@<selected-unit>\/:Main.main@, entity @binding@, namespace @v@,
-- unnumbered; @main@ unless a home unit is explicitly selected, see
-- Note [Selected home unit root]): one CAF (the usual unoptimized
-- wrapper) or a function of arity 1 whose physical
-- @arg_reps@ are empty (the void @State#@ token) and whose
-- @result_reps@ are @[\"lifted\"]@, declared in the requested module
-- of the selected unit. Nothing is invented: a missing, duplicate or
-- misshapen root, a raw user action in place of the synthetic
-- wrapper, or a declaration by any other module refuses.
--
-- On success 'productionEntryRows' returns the original user rows
-- plus the canonical @META-INF\/ghcjvm\/entry.json@ record built
-- through the 'LinkMetadata' canonical emitter (the same
-- construction 'EnvelopePackager' uses for its entry record).
-- 'packageProductionExecutable' feeds those rows to
-- 'ExecutableJarAssembler.assembleUserRowsJarBytes' with
-- @requireEntry = True@, so the assembled JAR carries
-- @Main-Class: ghcjvm.rts.JarMain@. No shell, subprocess or
-- launcher wrapper is involved at any point.
module JvmProductionExecutable
  ( packageProductionExecutable
  , packageProductionExecutableSnapshot
  , packageProductionExecutableSnapshotWithPrimBounds
  , packageProductionExecutableSnapshotWithRtsOptions
  , packageProductionExecutableSnapshotForUnit
  , productionEntryRows
  ) where

import qualified Data.ByteString as BS
import Data.List (sortOn)
import EnvelopePackager (entryText)
import ExecutableJarAssembler (ExecutableJarSpec (..), assembleUserRowsJarBytes,
                               assembleUserRowsJarCachedBytes)
import JarWriter (ZipEntryRaw (..), encodeUtf8, readZipEntriesRaw)
import qualified LinkMetadata as LM
import MstgAst (MstgBind (..), MstgBinder (..), MstgIdent (..), MstgItem (..),
                 MstgModule (..), MstgRhs (..))
import JvmProductionBootIndex (readProductionBootIndex)
import JvmProductionJarInputs (ProductionJarSnapshot (..))

refuse :: String -> Either String a
refuse why = Left ("production-executable: " ++ why)

-- | The whole-program entry record path, as the assembler and
-- @JarMain@ pin it.
entryRecordPath :: FilePath
entryRecordPath = "META-INF/ghcjvm/entry.json"

-- Note [In-JAR prim-bounds marker row]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The existing @JarMain@ marker contract: a compile whose
-- last-wins @-fcheck-prim-bounds@ verdict (see GhcdMain Note
-- [Prim-bounds marker verdict]) is on bakes exactly one marker
-- row, path and bytes pinned by @JarMain.PRIM_BOUNDS_MARKER@
-- \/ @PRIM_BOUNDS_MARKER_BYTES@ and by the testsuite wrapper, so
-- @java -jar@ arms @ghcjvm.checkPrimBounds@ and the RTS maps a
-- bounds fault to exit 134 instead of the unchecked fault exit.
-- No new entry kind is introduced: the row rides the ordinary
-- user-rows assembly beside @entry.json@, and duplicates refuse
-- here before assembly (the assembler and @JarMain@ refuse
-- duplicates downstream as well). Off verdicts bake nothing, so
-- library and unchecked JARs are byte-unchanged.
primBoundsMarkerPath :: FilePath
primBoundsMarkerPath = "META-INF/ghc-jvm-check-prim-bounds"

primBoundsMarkerText :: String
primBoundsMarkerText = "check-prim-bounds\n"

-- | The exact synthetic root identity for one home unit: entity
-- @binding@, module @:Main@, name @main@, namespace @v@, unnumbered,
-- parent absent (mirrors the Java @JarMain.checkEntryRecord@ \/
-- @Linker.rootMain@ rule; the historical default is unit @main@).
rootIdentityForUnit :: String -> LM.Identity
rootIdentityForUnit selectedUnit =
  LM.Identity "binding" selectedUnit ":Main" "main" "v" Nothing Nothing

-- | Package a production user archive (the output of
-- 'JvmProductionLower.lowerProductionArchiveWith') as a standalone
-- executable JAR. The entry module and symbol are read from the
-- spec (@ejsEntryModuleName@ \/ @ejsEntrySymbol@): the symbol must
-- be the recorded @main@, never a raw user action, and the module
-- must be the @main@-unit module declaring the synthetic root.
packageProductionExecutable
  :: ExecutableJarSpec -> [MstgModule] -> BS.ByteString -> IO (Either String BS.ByteString)
packageProductionExecutable spec modules archive
  | ejsEntrySymbol spec /= "main" =
      return (refuse ("entry symbol \"" ++ ejsEntrySymbol spec
        ++ "\" is not the recorded synthetic main (a raw user action is never substituted)"))
  | otherwise = case productionEntryRows modules (ejsEntryModuleName spec) archive of
      Left why -> return (Left why)
      Right rows -> assembleUserRowsJarBytes spec True rows

-- | Package from one validated snapshot: the entry rows are
-- assembled purely in memory from the cache built from the same
-- single read that passed strict boot\/asset validation, so no
-- input path is re-read between validation and packaging
-- (See Note [Standalone JAR Input Snapshot] in
-- 'JvmProductionJarInputs'). Pure and total.
packageProductionExecutableSnapshot
  :: ProductionJarSnapshot -> [MstgModule] -> BS.ByteString -> Either String BS.ByteString
packageProductionExecutableSnapshot snap modules archive =
  packageProductionExecutableSnapshotWithPrimBounds False snap modules archive

-- | Snapshot packaging with the prim-bounds verdict threaded in:
-- 'True' bakes the @JarMain@ marker row (See Note [In-JAR
-- prim-bounds marker row]); 'False' is exactly the historical
-- 'packageProductionExecutableSnapshot'. Pure and total.
packageProductionExecutableSnapshotWithPrimBounds
  :: Bool -> ProductionJarSnapshot -> [MstgModule] -> BS.ByteString -> Either String BS.ByteString
packageProductionExecutableSnapshotWithPrimBounds primBounds =
  packageProductionExecutableSnapshotWithRtsOptions primBounds Nothing

-- Note [Baked RTS options in executable JARs]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Keep these rows out of the shared boot snapshot. Two links of the
-- same modules can have different runtime defaults. JarMain reads this
-- row from the program JAR before GHCRTS and the program's argument list.
-- A missing row preserves the legacy launcher behavior. An empty third
-- line means an explicit policy with no default options.
--
-- GHCRTS1 has three LF-terminated ASCII lines. The byte bound applies
-- to the payload alone. Spaces and horizontal tabs are significant here:
-- splitting and interpreting options belongs to the RTS. For example a
-- malformed size must produce the native startup error before main runs.
rtsOptionsRow :: (String, String) -> Either String (FilePath, BS.ByteString)
rtsOptionsRow (policy, payload)
  | policy `notElem` ["all", "some", "none", "ignore", "ignoreAll"] =
      refuse "invalid RTS option policy"
  | length payload > 16384 || not (all validByte payload) =
      refuse "invalid RTS option payload"
  | not (null payload) && null (words payload) =
      refuse "blank RTS option payload"
  | otherwise = do
      bytes <- encodeUtf8 (unlines ["GHCRTS1", policy, payload])
      Right ("META-INF/ghc-jvm-rts-options", bytes)
  where
    validByte c = c == '\t' || (c >= ' ' && c <= '~')

-- | See Note [Baked RTS options in executable JARs].
packageProductionExecutableSnapshotWithRtsOptions
  :: Bool -> Maybe (String, String) -> ProductionJarSnapshot
  -> [MstgModule] -> BS.ByteString -> Either String BS.ByteString
packageProductionExecutableSnapshotWithRtsOptions primBounds options snap modules archive =
  packageProductionExecutableSnapshotForUnit "main" primBounds options snap modules archive

-- Note [Selected home unit root]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A single-unit production link may name its home unit explicitly
-- (@-this-unit-id@): the synthetic @:Main.main@ root is then
-- accepted only when the selected unit, the captured binder's unit,
-- its own declaring manifest (unit and module), and the emitted
-- @entry.json@ unit all agree exactly. The entry record keeps its
-- historical shape and the root identity keeps its exact entity,
-- module, name, namespace, ordinal and parent checks; only the unit
-- value is the selected one. The historical APIs above pass @main@,
-- so their diagnostics and bytes are unchanged. A foreign-unit root,
-- a missing captured or manifest root, a duplicate root, or an
-- ambiguous captured root (more than one candidate binder) refuses:
-- no other unit's root is ever substituted.
--
-- | 'packageProductionExecutableSnapshotWithRtsOptions' for one
-- explicitly selected home unit (See Note [Selected home unit
-- root]). Pure and total.
packageProductionExecutableSnapshotForUnit
  :: String -> Bool -> Maybe (String, String) -> ProductionJarSnapshot
  -> [MstgModule] -> BS.ByteString -> Either String BS.ByteString
packageProductionExecutableSnapshotForUnit selectedUnit primBounds options snap modules archive
  | ejsEntrySymbol (pjsSpec snap) /= "main" =
      refuse ("entry symbol \"" ++ ejsEntrySymbol (pjsSpec snap)
        ++ "\" is not the recorded synthetic main (a raw user action is never substituted)")
  | otherwise = do
      rows <- productionEntryRowsForUnit selectedUnit primBounds modules
                (ejsEntryModuleName (pjsSpec snap)) archive
      optionRows <- traverse rtsOptionsRow (maybe [] pure options)
      assembleUserRowsJarCachedBytes (pjsCache snap) True (rows ++ optionRows)

-- | Validate a production user archive for the requested declaring
-- module and return its rows plus the canonical entry record.
-- Pure and total: every malformed, legacy, unpaired, duplicate or
-- root-less input refuses with 'Left'.
productionEntryRows :: [MstgModule] -> String -> BS.ByteString -> Either String [(FilePath, BS.ByteString)]
productionEntryRows modules requestedModule archive =
  productionEntryRowsWithPrimBounds False modules requestedModule archive

-- | 'productionEntryRows' with the prim-bounds verdict threaded
-- in (See Note [In-JAR prim-bounds marker row]): 'True' appends
-- exactly one marker row after the entry record and refuses if
-- the rows already carry that path; 'False' adds nothing. Pure
-- and total.
productionEntryRowsWithPrimBounds :: Bool -> [MstgModule] -> String -> BS.ByteString -> Either String [(FilePath, BS.ByteString)]
productionEntryRowsWithPrimBounds primBounds modules requestedModule archive =
  productionEntryRowsForUnit "main" primBounds modules requestedModule archive

-- | 'productionEntryRowsWithPrimBounds' for one explicitly selected
-- home unit (See Note [Selected home unit root]).
productionEntryRowsForUnit :: String -> Bool -> [MstgModule] -> String -> BS.ByteString -> Either String [(FilePath, BS.ByteString)]
productionEntryRowsForUnit selectedUnit primBounds modules requestedModule archive
  | null requestedModule = refuse "empty requested main module"
  | null selectedUnit = refuse "empty selected home unit"
  | otherwise = do
      manifests <- readProductionBootIndex archive
      expected <- capturedKindForUnit selectedUnit requestedModule modules
      root <- findRootForUnit selectedUnit expected requestedModule manifests
      entryBytes <- entryText root >>= encodeUtf8
      rows <- archiveRows archive
      case [path | (path, _) <- rows, path == entryRecordPath] of
        [] -> do
          extra <- markerRows rows
          Right (sortOn fst rows ++ [(entryRecordPath, entryBytes)] ++ extra)
        (bad : _) -> refuse ("archive already carries an entry record at \"" ++ bad ++ "\"")
  where
    markerRows rows =
      case [path | (path, _) <- rows, path == primBoundsMarkerPath] of
          [] | not primBounds -> Right []
          [] -> do
            bytes <- encodeUtf8 primBoundsMarkerText
            Right [(primBoundsMarkerPath, bytes)]
          (bad : _) -> refuse ("archive already carries a prim-bounds marker at \"" ++ bad ++ "\"")

-- | The archive's own rows, in path order. The boot index has
-- already refused every non-STORED, unpaired or unsupported entry,
-- so this re-read only lifts the payloads out.
archiveRows :: BS.ByteString -> Either String [(FilePath, BS.ByteString)]
archiveRows archive = case readZipEntriesRaw archive of
  Left why -> refuse ("archive unreadable: " ++ why)
  Right entries -> Right [(zerPath e, zerPayload e) | e <- entries]

-- Note [Captured IO root kind]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The pinned frontend can return a CAF (linkCafRoot forces it, then
-- applies the state token) or a function. Compare the manifest with
-- the exact captured binder before permitting either calling convention.
-- A CAF the lowering proved bottoming carries the marked-bottom kind
-- on the wire as an ordinary @caf@ row (@dead_end:true@), which the
-- RTS Linker reads as a CAF exactly like 'LM.KindCaf'; the marking is
-- a lowering proof, not a captured-binder shape, so the two CAF kinds
-- agree here and nowhere else: a function root never agrees with
-- either CAF kind, and the label-only CAF calling convention below
-- is enforced unchanged for both.
capturedKindForUnit :: String -> String -> [MstgModule] -> Either String LM.BindingKind
capturedKindForUnit selectedUnit owner modules =
  case [rhs | m <- modules, mstgName m == owner, mstgUnit m == selectedUnit
            , MBindGroup _ bs <- mstgItems m, MstgBind b rhs <- bs
            , binderIdent b == root] of
    [MClosure upd _ [] [] _ _ _]
      | upd == "updatable" || upd == "single-entry" -> Right LM.KindCaf
    [MThunk _] -> Right LM.KindCaf
    [MSingleEntry _] -> Right LM.KindCaf
    [MClosure "reentrant" _ [] [_] _ _ _] -> Right LM.KindFunction
    _ -> refuse ("expected a unique captured IO root in " ++ owner)
  where
    root = MstgIdent (Just selectedUnit) (Just ":Main") "v" "main" Nothing Nothing

-- | The captured root kind and the manifest root kind agree when
-- they are identical, or when both are CAF kinds: a marked-bottom
-- CAF row is an ordinary CAF entry on the wire (see Note [Captured
-- IO root kind]). No other cross-kind agreement exists.
rootKindAgrees :: LM.BindingKind -> LM.BindingKind -> Bool
rootKindAgrees expected actual =
  expected == actual || (isCafKind expected && isCafKind actual)
  where
    isCafKind LM.KindCaf = True
    isCafKind LM.KindBottomCaf = True
    isCafKind _ = False

findRootForUnit :: String -> LM.BindingKind -> String -> [LM.Manifest] -> Either String (String, LM.Identity, Int)
findRootForUnit selectedUnit expected requestedModule manifests =
  case [(m, b) | m <- manifests, b <- LM.manifestBindings m
              , LM.bindingId b == rootIdentityForUnit selectedUnit] of
    [] -> refuse ("no synthetic main/:Main.main root binding declared by module \""
      ++ requestedModule ++ "\" of selected home unit \"" ++ selectedUnit ++ "\"")
    [(m, b)] -> do
      if LM.manifestUnit m == selectedUnit && LM.manifestModule m == requestedModule
        then Right ()
        else refuse ("synthetic main/:Main.main is declared by "
          ++ LM.manifestUnit m ++ "/" ++ LM.manifestModule m
          ++ ", not by requested module \"" ++ requestedModule
          ++ "\" of selected home unit \"" ++ selectedUnit ++ "\"")
      -- See Note [Captured IO root kind].
      if not (rootKindAgrees expected (LM.bindingKind b))
        then refuse "captured root kind disagrees with manifest"
        else case (expected, LM.bindingArity b, LM.bindingArgReps b, LM.bindingResultReps b) of
          (LM.KindCaf, Nothing, Nothing, Nothing) -> Right ()
          (LM.KindFunction, Just 1, Just [], Just ["lifted"]) -> Right ()
          _ -> refuse "invalid IO root calling convention"
      case LM.bindingLabel b of
        Just label | label >= 0 -> Right (requestedModule, LM.bindingId b, label)
        _ -> refuse "synthetic main/:Main.main lacks a valid code label"
    _ -> refuse "duplicate synthetic main/:Main.main root binding"
