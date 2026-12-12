-- SPDX-License-Identifier: Apache-2.0
-- | In-memory LSP 3.17 JSON-RPC handler over the 'SidecarShard' epoch
-- index (PRD Part I Slice 3). Every handler is served strictly
-- in-memory: @0 B@ of @.hie@ disk churn ('hieBytesWritten' is always 0;
-- there is no SQLite process, no file write on any path).
--
-- Requests are decoded by a total 'JVal' recursive-descent parser.
-- See Note [JSON-RPC parsing]; malformed input is answered with @-32700@
-- and never crashes the handler. Responses use LSP 3.17 shapes,
-- including delta-encoded semantic tokens.
-- See Note [Semantic tokens delta encoding].
--
-- Supported surface (normative, PRD @3.3): @publishDiagnostics@ (push) +
-- @diagnostic@ (pull), @hover@ (Stage-A facts immediately, Stage-B
-- upgrade on arrival), @completion@ (scope names with signature detail
-- plus qualifier-driven auto-import edits only), @definition@\/
-- @typeDefinition@\/@implementation@, @references@, @rename@
-- (workspace-wide with preview), @inlayHint@, @codeAction@ (hole fill,
-- missing signature, and data-driven strictness rewrites only),
-- @codeLens@, @semanticTokens\/full@(\/@delta@).
module LspServer
  ( ServerState (..)
  , Workspace (..)
  , FileSpec (..)
  , newServer
  , newServerAt
  , seedStageB
  , refreshWorld
  , handleJson
  , maxLspMessageChars
  , maxDocChars
  , maxJsonDepth
  , hieBytesWritten
  , serverDiagnostics
  , jsonEscape
  , isExitRequest
  , mkSym
  , declStartOf
  , declRangeOf
  , emptyWorkspace
  , workspaceAddFile
  , workspaceEditFile
  , workspaceDefinition
  , workspaceDefinitionAt
  , workspaceReferencesAt
  , workspaceCompletionAt
  , workspaceHover
  , cstCompletionItems
  , cstHoverAt
  , workspaceDiagnostics
  , workspaceDiagnosticsFor
  , workspaceDirtyFiles
  , workspaceAbi
  , workspacePlanEdit
  , workspaceApplyDeclEdit
  , workspaceRefreshDiagnostics
    -- * Slice 10 cross-module rename and semantic tokens
  , RenameRefusal (..)
  , renameRefusalCode
  , workspacePrepareRename
  , workspacePrepareRenameIn
  , workspaceRename
  , workspaceRenameIn
  , RenameOutcome (..)
  , workspaceRenameApply
  , workspaceRenameApplyIn
  , workspaceTokensFull
  , workspaceTokensDelta
  , validPos
  , importsOf
    -- * Slice 11 workspace symbol search, document symbols, call hierarchy
  , workspaceSymbol
  , workspaceDocumentSymbols
  , workspaceCallPrepare
  , workspaceCallIncoming
  , workspaceCallOutgoing
    -- * Slice 12 cross-module hover and signature help
  , workspaceHoverAt
  , workspaceSignatureHelpAt
    -- * Slice 13 quick-fix code actions and watched delta reload
  , CodeAction (..)
  , WatchedDelta (..)
  , workspaceCodeActions
  , workspaceCodeActionsIn
  , workspaceApplyCodeAction
  , workspaceApplyCodeActionIn
  , workspacePlanWatchedDelta
  , workspaceApplyWatchedDelta
    -- * Slice 14 inlay hints and signature code actions
  , InlayHint (..)
  , workspaceInlayHints
  , workspaceSignatureActions
  , workspaceApplySignatureAction
  , deadImports
  , hasSigLine
    -- * Slice 15 folding, selection, linked editing and workspace diagnostics
  , FoldingRange (..)
  , SelectionRange (..)
  , LinkedEdit (..)
  , workspaceFoldingRanges
  , workspaceSelectionRanges
  , workspaceLinkedEditingRanges
  , workspaceApplyIncrementalEdit
  , workspaceInvalidate
  , sortDiagItems
  , workspaceDiagDelta
  , coalesceDiagBatches
  , workspaceDiagResultId
  , workspaceDiagnosticReport
  , parseFileUri
    -- * Slice 17 cross-module navigation with exact ranges
  , slice17SymbolCap
  , slice17MaxRefs
  , workspaceDefinitionRangesAt
  , workspaceReferencesToggled
  , workspaceSymbolSearch
  , workspaceResolveQualified
  , workspaceEpoch
  , workspaceDefinitionRangesGen
  , workspaceReferencesGen
  , workspaceSymbolSearchGen
  , singleDefinitionRanges
  , singleReferencesToggled
  , singleSymbolSearch
    -- * Slice 18 cross-module rename WorkspaceEdit, highlights and lenses
  , isValidModuleId
  , workspacePrepareRenameGen
  , workspaceRenameGen
  , workspaceRenameEditJson
  , workspaceHighlightsAt
  , workspaceHighlightsGen
  , workspaceCodeLens18
  , workspaceCodeLensGen
  , singleHighlightsAt
  , singleCodeLens18
  , singlePrepareGen
  , singleRenameGen
    -- * Slice 19 deterministic formatting
  , workspaceFormatting
  , workspaceFormattingGen
  , singleFormatting
  , singleFormattingGen
    -- * Slice 20 multi-root folders and watched-file invalidation
  , FolderDelta (..)
  , parseFolderUri
  , parseWatchedUri
  , watchedChangeKind
  , workspaceApplyFolders
  , workspaceFoldersOf
  , workspaceApplyWatchedOverlay
    -- * Slice 21 pull diagnostics with delta, range inlay and edit actions
  , workspacePullDiagnostic
  , workspacePullDiagnosticReport
  , pullDiagnosticJson
  , pullResultIdWithToolchain
  , diagCacheKeyOf
  , classifyDiagCacheFor
  , isDiagCacheStaleFor
  , docVersionOf
  , inlayRangeOf
  , workspaceCodeActionEdits
  , importLineOf
    -- * Slice 22 (w281) bracket-repair quick fix
  , bracketFixOf
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import Data.Char (chr, isAlpha, isAlphaNum, isDigit, isSpace, isUpper, ord, toLower)
import Data.List (intercalate, isInfixOf, isPrefixOf, sort, sortBy)
import Data.Maybe (fromMaybe, isJust)
import Data.Ord (comparing)
import Data.Word (Word64)

import GreenCst
import IncrementalChecker
import GhcdSlice9 (detectCycle)
import SidecarShard

-- ------------------------------------------------------------ state

-- Note [Hover lookup indexes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Hover-time name and line resolution never rescans declaration or chunk
-- lists: 'newServer' and 'refreshWorld' precompute a 'SymId'-keyed binder
-- map ('srvSymNames') and a binder-keyed line-range map
-- ('srvLineRanges', first start line to last end line across a binder's
-- chunks) once per epoch, so 'symBinder' and the inlay/lens/strictness
-- line lookups are single 'Map' probes (@O(log n)@). Rebuilding the maps
-- is @O(n log n)@ once per edit, not once per cursor query, which keeps
-- steady-state hover under the Slice-2 @< 2 ms@ budget as binder counts
-- grow. The range map stores @(minimum start, maximum end)@ over each
-- binder's chunks, exactly the window the old per-query list scans
-- computed. Foreign-use rows linked by 'linkState' never disturb the own
-- maps: linking replaces per-symbol shards and unions disjoint entries.
--
-- See Note [Hover lookup indexes] at 'ServerState', 'newServer',
-- 'newServerAt', 'refreshWorld', 'symBinder', 'declStartOf' and
-- 'declRangeOf'.

data ServerState = ServerState
  { srvDoc :: !ModuleDoc
  , srvWorld :: !World
  , srvIndex :: !EpochIndex
  , srvStageB :: !(Map.Map HSem LoweredPerfFacts)
  , srvHieBytes :: !Word64
  , srvDiags :: ![(Int, String)]
  , srvFile :: !FileId
  , srvSymNames :: !(Map.Map SymId String)
  , srvLineRanges :: !(Map.Map String (Int, Int))
  , srvLinked :: !(Set.Set SymId)
  , srvXCalls :: !(Map.Map String [String])
  , srvFolders :: !(Set.Set String)
  , srvInitialized :: !Bool
  , srvShutdown :: !Bool
  } deriving (Eq, Show)

-- | 'SymId'-keyed binder directory for one module: hover resolves the
-- cursor symbol in @O(log n)@ with no per-query scan over the
-- declaration map (the old 'symBinder' folded the whole map per hover).
-- See Note [Hover lookup indexes].
symNamesOf :: String -> World -> Map.Map SymId String
symNamesOf modName world =
  Map.fromList [(mkSym modName (declName d), declName d)
               | d <- Map.elems (wDecls world)]

-- | Binder-keyed @(first start, last end)@ line ranges over the
-- document's chunks: the exact @(minimum, maximum)@ window the old
-- per-query scans computed, keyed once per epoch.
-- See Note [Hover lookup indexes].
lineRangesOf :: ModuleDoc -> Map.Map String (Int, Int)
lineRangesOf doc =
  Map.fromListWith combine
    [(baseKeyOf c, (chunkStartLine c, chunkEndLine c))
    | c <- docChunks doc, not (take 1 (chunkKey c) == "#")]
  where
    combine :: (Int, Int) -> (Int, Int) -> (Int, Int)
    combine (sNew, eNew) (sOld, eOld) = (min sNew sOld, max eNew eOld)

-- | First start line of a binder's chunks (@0@ when absent: the old
-- per-query scan's fallback). See Note [Hover lookup indexes].
declStartOf :: ServerState -> String -> Int
declStartOf srv n = case Map.lookup n (srvLineRanges srv) of
  Just (s, _e) -> s
  Nothing -> 0

-- | Full @(start, end)@ line window of a binder's chunks ('Nothing' for
-- unknown binders: the old per-query scan's empty-list case).
-- See Note [Hover lookup indexes].
declRangeOf :: ServerState -> String -> Maybe (Int, Int)
declRangeOf srv n = Map.lookup n (srvLineRanges srv)

-- | Stable symbol identity for a binder: 'UnitIdHash' 1 (current unit),
-- module hash, value namespace, occurrence hash. Survives body, signature
-- and unfolding edits (never keyed on @H_sem@).
mkSym :: String -> String -> SymId
mkSym modName binder = SymId
  (UnitIdHash 1)
  (ModSymIdx (hashStr' modName))
  (NameSpaceTag 0)
  (OccStrIdx (hashStr' binder))

hashStr' :: String -> Word64
hashStr' = foldr (\c h -> h * 1099511628211 + fromIntegral (fromEnum c))
  14695981039346656037

baseKeyOf :: Chunk -> String
baseKeyOf = takeWhile (/= '#') . chunkKey

-- | Build a server from source plus checker metadata. One shard per
-- stable 'SymId' (possibly covering several chunks: signature and body).
-- See Note [Hover lookup indexes].
newServer :: String -> [(String, Bool)] -> [Decl] -> [(String, String)]
          -> [(String, (Int, Assoc))] -> ServerState
newServer = newServerAt 1

-- | Build a server pinned to an explicit 'FileId': definition and
-- occurrence spans carry the file, so workspace cursors resolve in the
-- owning file's index. Single-file behaviour is 'newServerAt 1'.
-- See Note [Hover lookup indexes] and See Note [Multi-file workspace].
newServerAt :: FileId -> String -> [(String, Bool)] -> [Decl]
            -> [(String, String)] -> [(String, (Int, Assoc))] -> ServerState
newServerAt f src cfg decls calls fixities =
  let doc = chunkModule cfg src
      world = buildWorld decls calls fixities
      idx = buildIndex f doc world
  in ServerState doc world idx Map.empty 0 (diagsOf doc) f
                 (symNamesOf (docName doc) world) (lineRangesOf doc)
                 Set.empty Map.empty Set.empty False False

-- | Seed one Stage-B record, keyed by the declaration's current @H_sem@.
seedStageB :: ServerState -> String -> LoweredPerfFacts -> ServerState
seedStageB srv name p =
  case hsSemOf (srvWorld srv) name of
    Just h -> srv { srvStageB = Map.insert h p (srvStageB srv) }
    Nothing -> srv

-- | Whole-chunk definition span in the owning file.
chunkSpan :: FileId -> Chunk -> SourceSpan
chunkSpan f c = SourceSpan f (chunkStartLine c) 0 (chunkEndLine c) 1000

-- | Single-token occurrence span in the owning file.
tokSpan :: FileId -> Tok -> SourceSpan
tokSpan f t = SourceSpan f (tokLine t) (tokCol t) (tokLine t)
              (tokCol t + max 1 (length (tokText t)))

declOf :: World -> String -> Decl
declOf world b = Map.findWithDefault
  (Decl b Nothing SigComplete True "" Nothing [] False False False)
  b (wDecls world)

nodeFor :: String -> Int -> Decl -> AstNode
nodeFor modName k d = AstNode k (mkSym modName (declName d))
  (fromMaybe "inferred" (declSig d)) (stageA d)

-- Note [Occurrence grouping]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'buildIndex' and 'refreshWorld' group token occurrences once with
-- 'Map.fromListWith' (by chunk binder for use-site rows, by callee for
-- incoming reference sites; per-key insertion order is restored with
-- 'reverse') instead of rescanning the occurrence list per binder
-- (@O(B*O)@). Membership tests over changed\/vanished\/referenced sets
-- use 'Set' rather than 'elem'. Chunk bodies slice a 'Data.Sequence'
-- line lookup built once per 'refreshWorld' call (see 'chunkBody'), not
-- a per-chunk rescan of 'docLines'.
--
-- See Note [Occurrence grouping] at 'buildIndex' and 'refreshWorld'.

-- | Token-level reference occurrences: @(occurrenceBinder, callee, tok)@.
-- Every identifier token naming a known binder is a navigable reference,
-- so cursor queries on a use site resolve the referenced symbol.
occsOf :: ModuleDoc -> World -> [(String, String, Tok)]
occsOf doc world =
  occsOfVocab (Set.fromList (Map.keys (wDecls world)))
              (Set.singleton (docName doc)) doc

-- | Occurrences over an explicit binder vocabulary: the workspace linker
-- resolves use sites of imported binders that the owning world does not
-- declare. A qualified token (@ALib.foo@, one 'TkIdent') matches when
-- its qualifier names one of the caller-supplied modules and its base
-- binder is in the vocabulary; the occurrence then carries the base
-- name, so index rows key on the bare binder while the token keeps
-- its full qualified span. Operator tokens ('isBinderOp') are
-- occurrences too: a bare use (@x +++ y@) keys on the operator
-- spelling, and a qualified use (@ALib.+++@ lexes @ALib@ then
-- @.+++@) keys on the base operator only when the immediately
-- preceding token spells an admitted qualifier, so a bad qualifier
-- (@Other.+++@) never leaks a row. See Note [Multi-file workspace]
-- and Note [Cursor-on-token spans].
occsOfVocab :: Set.Set String -> Set.Set String -> ModuleDoc
            -> [(String, String, Tok)]
occsOfVocab vocab qualMods doc =
  [(baseKeyOf c, b, t)
  | c <- docChunks doc, take 1 (chunkKey c) /= "#"
  , (prevT, t) <- sigTokenPairs c
  , Just b <- [occTokName prevT t]]
  where
    sigTokenPairs :: Chunk -> [(Maybe Tok, Tok)]
    sigTokenPairs c =
      let ts = [t | t <- chunkToks c, not (isTriviaTok t)]
      in zip (Nothing : map Just ts) ts
    occTokName :: Maybe Tok -> Tok -> Maybe String
    occTokName prevT t = case tokKind t of
      TkIdent w -> occName w
      TkOp w
        | isBinderOp w -> opOccName prevT t w
      _uOccTok -> Nothing
    opOccName :: Maybe Tok -> Tok -> String -> Maybe String
    opOccName prevT t w = case qualifiedBase w of
      (Nothing, b)
        | b `Set.member` vocab -> Just b
      (Just "", b) -> case prevT of
        Just pt
          | tokLine pt == tokLine t
          , tokCol pt + length (tokText pt) == tokCol t
          , TkIdent q <- tokKind pt
          , q `Set.member` qualMods
          , b `Set.member` vocab -> Just b
        _uPrev -> Nothing
      (Just q, b)
        | q `Set.member` qualMods && b `Set.member` vocab -> Just b
      _uOpOcc -> Nothing
    occName :: String -> Maybe String
    occName w
      | w `Set.member` vocab = Just w
      | otherwise = case qualifiedBase w of
          (Just q, b)
            | q `Set.member` qualMods && b `Set.member` vocab -> Just b
          _uOcc -> Nothing

-- | Definition rows for one binder: one row per chunk carrying the
-- binder's incoming reference sites on the first row. Incoming sites are
-- passed in pre-grouped by callee (See Note [Occurrence grouping]).
defRowsOf :: FileId -> ModuleDoc -> World -> Map.Map String [(String, Tok)]
          -> String -> [(SourceSpan, [RefSite], AstNode)]
defRowsOf f doc world byCallee b =
  let d = declOf world b
      modName = docName doc
      chunks = [c | c <- docChunks doc, baseKeyOf c == b]
      incoming = [RefSite f (tokLine t) (tokCol t) RCall
                 | (_, t) <- Map.findWithDefault [] b byCallee]
  in [ (chunkSpan f c, if k == 1 then incoming else []
       , nodeFor modName (1000000 + k) d)
     | (c, k) <- zip chunks [(1 :: Int) ..] ]

-- | Occurrence cursor rows for one binder's chunks: token spans carrying
-- the referenced callee's node, so use sites resolve across 'DeclSCC's.
-- Chunk occurrences are passed in pre-grouped.
-- See Note [Occurrence grouping]; row numbers restart per binder and are
-- internal only.
occRowsOf :: FileId -> ModuleDoc -> World -> [(String, Tok)]
          -> [(SourceSpan, AstNode)]
occRowsOf f doc world chunkOccs =
  let modName = docName doc
  in [ (tokSpan f t, nodeFor modName (2000000 + k) (declOf world w))
     | ((w, t), k) <- zip chunkOccs [(1 :: Int) ..] ]

-- | Build the epoch index: one shard per stable 'SymId'. A body-only
-- edit keeps 'SymId', so refs stay valid with zero re-indexing.
-- See Note [Occurrence grouping].
buildIndex :: FileId -> ModuleDoc -> World -> EpochIndex
buildIndex f doc world =
  let modName = docName doc
      occs = occsOf doc world
      byChunk = Map.map reverse
        (Map.fromListWith (++) [(b, [(w, t)]) | (b, w, t) <- occs])
      byCallee = Map.map reverse
        (Map.fromListWith (++) [(w, [(b, t)]) | (b, w, t) <- occs])
      insert b idx = insertShard idx (mkSym modName b)
                       (defRowsOf f doc world byCallee b)
                       (occRowsOf f doc world
                         (Map.findWithDefault [] b byChunk))
  in foldr insert emptyIndex (Map.keys (wDecls world))

-- | Re-derive declaration bodies from the current document after an edit,
-- keeping signatures, footprints and call edges, then rebuild only the
-- shards whose chunk identity changed. The pre-edit document arrives
-- explicitly: diffing the new document against itself always reports no
-- change, so a stale index survives every edit and line insertions
-- silently shift the spans below the damage. Identity compares the
-- content hash plus the chunk's start and end lines (hashes cover token
-- text only, so a pure line shift is position-visible but hash-equal):
-- the old entries come from the pre-edit document, the new ones from
-- the current ('srvDoc') document, so exactly the changed shards
-- rebuild.
-- See Note [Occurrence grouping] and See Note [Hover lookup indexes].
refreshWorld :: ModuleDoc -> ServerState -> ServerState
refreshWorld oldDoc srv =
  let doc = srvDoc srv
      old = srvWorld srv
      lineSeq = Seq.fromList (docLines doc)
      -- Difference-list bodies: @O(1)@ append per chunk, one
      -- application per binder (See Note [B3 GHCD LSP MCP Perf]).
      -- Combination order matches the old @a ++ "\n" ++ b@ exactly.
      bodyDl = Map.fromListWith (\bNew bOld -> bNew . ('\n' :) . bOld)
        [(baseKeyOf c, (chunkBody lineSeq c ++))
        | c <- docChunks doc, not (take 1 (chunkKey c) == "#")]
      bodies = Map.map ($ "") bodyDl
      decls' = [d { declBody = Map.findWithDefault (declBody d)
                                 (declName d) bodies }
               | d <- Map.elems (wDecls old)]
      oldCalls = [(a, b) | (a, bs) <- Map.toList (wCalls old), b <- bs]
      calls = orderedNub (oldCalls
                   ++ docEdges doc [declName d | d <- decls'])
      fixs = Map.toList (wFixities old)
      world' = (buildWorld decls' calls fixs) { wEpoch = wEpoch old + 1 }
      posOf d = Map.fromList
        [(chunkKey c, (chunkHash c, chunkStartLine c, chunkEndLine c))
        | c <- docChunks d, not (take 1 (chunkKey c) == "#")]
      oldPos = posOf oldDoc
      newPos = posOf doc
      changedBase = [takeWhile (/= '#') k | (k, v) <- Map.toList newPos
                                         , Map.lookup k oldPos /= Just v]
      oldBase = [takeWhile (/= '#') k | k <- Map.keys oldPos]
      newBaseSet = Set.fromList [takeWhile (/= '#') k | k <- Map.keys newPos]
      changedSet = Set.fromList changedBase
      vanished = [b | b <- oldBase, not (b `Set.member` newBaseSet)]
      occs = occsOf doc world'
      byChunk = Map.map reverse
        (Map.fromListWith (++) [(b, [(w, t)]) | (b, w, t) <- occs])
      byCallee = Map.map reverse
        (Map.fromListWith (++) [(w, [(b, t)]) | (b, w, t) <- occs])
      binders = Set.fromList (Map.keys (wDecls world'))
      referenced = orderedNub
        [w | (b, w, _) <- occs
           , b `Set.member` changedSet
           , w `Set.member` binders]
      affected = changedBase
        ++ [w | w <- referenced, not (w `Set.member` changedSet)]
      modName = docName doc
      f = srvFile srv
      rebuild b idx = insertShard idx (mkSym modName b)
                        (defRowsOf f doc world' byCallee b)
                        (occRowsOf f doc world'
                          (Map.findWithDefault [] b byChunk))
      idxRebuilt = foldr rebuild (srvIndex srv) affected
      idx' = foldr (\b i -> deleteShard i (mkSym modName b)) idxRebuilt vanished
  in srv { srvWorld = world', srvIndex = idx', srvDiags = diagsOf doc
         , srvSymNames = symNamesOf modName world'
         , srvLineRanges = lineRangesOf doc }

-- | Order-preserving duplicate removal via a 'Set' worklist.
orderedNub :: Ord a => [a] -> [a]
orderedNub = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | x `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- Note [B3 GHCD LSP MCP Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- This module's batch-131 replacements are output-identical and
-- remove the remaining quadratic scans:
--
-- * 'refreshWorld' reassembles per-binder bodies as 'ShowS'
--   difference lists (@O(1)@ append per chunk, one application per
--   binder) instead of @a ++ "\n" ++ b@ per chunk, which copied the
--   accumulated body every time (@O(chunks * size)@ per binder).
-- * @nub@ (pairwise @O(n^2)@) becomes 'orderedNub' (one 'Set'-backed
--   pass, @O(n log n)@, first-occurrence order kept) or 'dedupSorted'
--   (one linear pass over an already-sorted list).
-- * @Map.map (nub . sort)@ becomes @Map.map (dedupSorted . sort)@:
--   sorting dominates at @O(n log n)@ with identical output.
-- * 'docEdges' builds its binder vocabulary 'Set' once per call
--   (@O(n log n)@) instead of an @elem@ scan per chunk token
--   (@O(chunks * tokens * binders)@).
--
-- Request-bounded lists (single-notification edits, fixed handler
-- tables) intentionally stay plain lists. See Note [B3 GHCD LSP MCP
-- Perf] in 'GhcdDapEngine'.
--
-- | Adjacent-duplicate removal over a sorted list: @O(n)@, total.
-- See Note [B3 GHCD LSP MCP Perf].
dedupSorted :: Eq a => [a] -> [a]
dedupSorted [] = []
dedupSorted [x] = [x]
dedupSorted (x : y : rest)
  | x == y = dedupSorted (y : rest)
  | otherwise = x : dedupSorted (y : rest)

-- | Slice one chunk's body out of the per-refresh line lookup.
-- See Note [Occurrence grouping].
chunkBody :: Seq.Seq String -> Chunk -> String
chunkBody sq c = unlines (takeLines sq (chunkStartLine c) (chunkEndLine c))

-- | Fetch lines @[s..e]@ (1-based, inclusive) from the line lookup;
-- out-of-range lines decode as empty, so slicing is total.
takeLines :: Seq.Seq String -> Int -> Int -> [String]
takeLines sq s e = [lineAt sq i | i <- [s .. e]]

lineAt :: Seq.Seq String -> Int -> String
lineAt sq i = case Seq.lookup (i - 1) sq of
  Just l -> l
  Nothing -> ""

-- | Diagnostics from the green tree: stubs and holes at their exact
-- token spans (start line reported here); dimmed branches are
-- navigable but never checked, so they emit nothing. Projection of
-- 'GreenCst.moduleDiagnostics', sorted and deduplicated there.
-- See Note [Deterministic CST diagnostics] in 'GreenCst'.
diagsOf :: ModuleDoc -> [(Int, String)]
diagsOf doc = [(spStartLine s, m) | (s, m) <- moduleDiagnostics doc]

serverDiagnostics :: ServerState -> [(Int, String)]
serverDiagnostics = srvDiags

-- | Bytes written to @.hie@\/disk indexes on the hot path. There is no
-- write path in this module: every handler is pure in-memory.
-- See Note [Zero HIE churn] in 'SidecarShard'.
hieBytesWritten :: ServerState -> Word64
hieBytesWritten = srvHieBytes

-- ------------------------------------------------------------ workspace

-- Note [Multi-file workspace]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A 'Workspace' is a finite map of 'FileId'-keyed single-file
-- 'ServerState's plus their build specs and two directories: the module
-- directory (module name to file) and the binder directory (binder name
-- to defining file, first in 'FileId' order). Cursor queries resolve in
-- the owning file's shard index; when the cursor's symbol is declared in
-- another file the binder directory routes the lookup there, so
-- goto-definition and hover follow imports. Diagnostics are the
-- concatenation of per-file diagnostics in 'FileId' order. Only modules
-- named by the importing file's @import@ lines are linked (see
-- 'importsOf'): a use site naming a binder from a module the file never
-- imports keeps the owning chunk's definition row, so navigation never
-- leaks into unimported files. Linking is idempotent: 'linkState' first
-- drops the file's previously linked shards (tracked in 'srvLinked')
-- and recomputes the foreign directory entries, then replaces
-- per-symbol shards and unions disjoint entries, so re-linking after an
-- edit cannot duplicate rows. 'workspaceEditFile' reuses the bounded
-- 'applyEdit' plus 'refreshWorld' repair for the edited file (one file's
-- shards rebuild) and re-links exactly the files importing the edited
-- module; every other file's shards are shared by pointer.
--
-- See Note [Multi-file workspace] at 'Workspace', 'FileSpec',
-- 'emptyWorkspace', 'workspaceAddFile', 'workspaceEditFile',
-- 'workspaceDefinition', 'workspaceHover', 'workspaceDiagnostics',
-- 'importsOf', 'linkState', 'relinkImporters', 'rebuildDefDir',
-- 'rebuildModDir' and 'occsOfVocab'.

-- | One file's build inputs: the sources plus the checker metadata the
-- single-file 'newServerAt' needs to rebuild it after an edit.
-- See Note [Multi-file workspace].
data FileSpec = FileSpec
  { specSrc :: !String
  , specCfg :: ![(String, Bool)]
  , specDecls :: ![Decl]
  , specCalls :: ![(String, String)]
  , specFix :: ![(String, (Int, Assoc))]
  } deriving (Eq, Show)

-- | Multi-file LSP workspace over single-file states.
-- See Note [Multi-file workspace].
data Workspace = Workspace
  { wsFiles :: !(Map.Map FileId ServerState)
  , wsSpecs :: !(Map.Map FileId FileSpec)
  , wsDefFile :: !(Map.Map String FileId)
  , wsModFile :: !(Map.Map String FileId)
  , wsFolders :: !(Set.Set String)
  } deriving (Eq, Show)

-- | Empty workspace: no files, no diagnostics, no definitions, no
-- folders. See Note [Multi-file workspace].
emptyWorkspace :: Workspace
emptyWorkspace = Workspace Map.empty Map.empty Map.empty Map.empty Set.empty

-- | Module names imported by a source file: @import [@qualified@]
-- @Mod.Name@ heads, one per line. Leading whitespace is skipped;
-- @qualified@ and import lists are accepted and ignored; any other line
-- contributes nothing, so the projection is total.
-- See Note [Multi-file workspace].
importsOf :: String -> [String]
importsOf src = [m | l <- lines src, Just m <- [importHead l]]
  where
    importHead :: String -> Maybe String
    importHead l = case words (dropWhile isSpace l) of
      ("import" : "qualified" : m : _) -> Just (takeMod m)
      ("import" : m : _) -> Just (takeMod m)
      _uW1 -> Nothing
    takeMod :: String -> String
    takeMod m = takeWhile isModChar m
    isModChar :: Char -> Bool
    isModChar c = isAlphaNum c || c == '.' || c == '_' || c == '\''

-- | Binder-to-defining-file directory, first in 'FileId' order.
-- See Note [Multi-file workspace].
rebuildDefDir :: Map.Map FileId ServerState -> Map.Map String FileId
rebuildDefDir files =
  Map.unions [Map.fromList [(declName d, f)
                           | d <- Map.elems (wDecls (srvWorld srv))]
             | (f, srv) <- Map.toAscList files]

-- | Module-name-to-file directory from the files' declared module names.
-- See Note [Multi-file workspace].
rebuildModDir :: Map.Map FileId ServerState -> Map.Map String FileId
rebuildModDir files =
  Map.fromList [(docName (srvDoc srv), f) | (f, srv) <- Map.toList files]

-- | Rebuild every directory from the current files.
refreshDirs :: Workspace -> Workspace
refreshDirs ws = ws { wsDefFile = rebuildDefDir (wsFiles ws)
                    , wsModFile = rebuildModDir (wsFiles ws) }

-- | Link one file's state against the workspace: drop its previously
-- linked foreign shards, then add occurrence rows (plus directory
-- entries) for use sites of imported binders. Own definitions are
-- untouched. Idempotent: re-linking replaces the same per-symbol shards.
-- Cross-module call edges ('srvXCalls') record every own-chunk binder
-- using an imported binder, so the Slice 11 call hierarchy follows
-- real cross-module references; re-linking recomputes the map, so
-- edits never leave stale edges.
-- See Note [Multi-file workspace].
linkState :: Map.Map FileId ServerState -> Map.Map String FileId
          -> FileId -> ServerState -> ServerState
linkState files modDir f srv =
  let unlinked = foldr (flip deleteShard) (srvIndex srv)
                       (Set.toList (srvLinked srv))
      ownMod = docName (srvDoc srv)
      foreignDecls =
        [(mkSym dm (declName d), declName d, dm, d)
        | m <- importsOf (unlines (docLines (srvDoc srv)))
        , m /= ownMod
        , df <- case Map.lookup m modDir of
            Just x -> [x]
            Nothing -> []
        , df /= f
        , fsrv <- case Map.lookup df files of
            Just s -> [s]
            Nothing -> []
        , let dm = docName (srvDoc fsrv)
        , d <- Map.elems (wDecls (srvWorld fsrv))]
      vocab = Set.fromList [b | (_, b, _, _) <- foreignDecls]
      qualMods = Set.fromList (importsOf (unlines (docLines (srvDoc srv))))
      occs = occsOfVocab vocab qualMods (srvDoc srv)
      usesByBinder = Map.fromListWith (++)
        [(w, [t]) | (_, w, t) <- occs]
      xcalls = Map.map (dedupSorted . sort)
        (Map.fromListWith (++)
          [(b, [w]) | (b, w, _t) <- occs
                    , b /= w])
      addForeign (sb, b, dm, d) (ix, nm, ss) =
        let toks = Map.findWithDefault [] b usesByBinder
            rows = [(tokSpan f t, nodeFor dm (3000000 + k) d)
                   | (t, k) <- zip toks [(1 :: Int) ..]]
        in (insertShard ix sb [] rows, Map.insert sb b nm, Set.insert sb ss)
      (idx2, fNames, fSyms) = foldr addForeign (unlinked, Map.empty, Set.empty)
                                    foreignDecls
  in srv { srvIndex = idx2
         , srvSymNames = Map.union fNames (symNamesOf ownMod (srvWorld srv))
         , srvLinked = fSyms
         , srvXCalls = xcalls }

-- | Re-link every file importing the edited module's name.
-- See Note [Multi-file workspace].
relinkImporters :: Workspace -> FileId -> Workspace
relinkImporters ws f = case Map.lookup f (wsFiles ws) of
  Nothing -> ws
  Just fsrv ->
    let m = docName (srvDoc fsrv)
        files = wsFiles ws
        modDir = rebuildModDir files
        importer g srv = g /= f
          && m `elem` importsOf (unlines (docLines (srvDoc srv)))
        files1 = Map.mapWithKey
          (\g srv -> if importer g srv then linkState files modDir g srv else srv)
          files
    in refreshDirs (ws { wsFiles = files1 })

-- | Add (or replace) a file and link the workspace: every file's foreign
-- rows recompute against the new module set, so a newly added module's
-- binders become navigable from its importers.
-- See Note [Multi-file workspace].
workspaceAddFile :: Workspace -> FileId -> String -> [(String, Bool)] -> [Decl]
                 -> [(String, String)] -> [(String, (Int, Assoc))] -> Workspace
workspaceAddFile ws f src cfg decls calls fixities =
  let sp = FileSpec src cfg decls calls fixities
      specs = Map.insert f sp (wsSpecs ws)
      seedOf g = case Map.lookup g (wsFiles ws) of
        Just o -> srvStageB o
        Nothing -> Map.empty
      fresh = Map.mapWithKey
        (\g s -> (newServerAt g (specSrc s) (specCfg s) (specDecls s)
                               (specCalls s) (specFix s))
                 { srvStageB = seedOf g })
        specs
      modDir = rebuildModDir fresh
      linked = Map.mapWithKey (linkState fresh modDir) fresh
  in refreshDirs (Workspace linked specs Map.empty Map.empty (wsFolders ws))

-- | Apply a bounded line-span edit to one file (leaving a missing file
-- unchanged), refresh its shards with the pre-edit document, and
-- re-link its importers. Other files' shards are shared by pointer.
-- See Note [Multi-file workspace].
workspaceEditFile :: Workspace -> FileId -> Line -> Line -> [String]
                  -> Workspace
workspaceEditFile ws f sl el newLs = case Map.lookup f (wsFiles ws) of
  Nothing -> ws
  Just srv -> case Map.lookup f (wsSpecs ws) of
    Nothing -> ws
    Just sp ->
      let (doc2, _stats) = applyEdit (srvDoc srv) sl el newLs
          rebuilt = refreshWorld (srvDoc srv) (srv { srvDoc = doc2 })
          files1 = Map.insert f rebuilt (wsFiles ws)
          modDir1 = rebuildModDir files1
          linkedF = linkState files1 modDir1 f rebuilt
          files2 = Map.insert f linkedF files1
          specs1 = Map.insert f sp { specSrc = unlines (docLines doc2) }
                                (wsSpecs ws)
      in relinkImporters (refreshDirs (ws { wsFiles = files2, wsSpecs = specs1 })) f

-- Note [Cursor-on-token spans]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Index stabbing alone is too loose for navigation spans: a
-- whole-chunk span covers every column of its lines, so a cursor on
-- a literal or operator inside a declaration used to resolve to the
-- chunk binder (and a qualified @ALib.foo@ use, one token, resolved
-- to its containing chunk binder). 'cursorNode' therefore gates
-- every rename\/definition\/hover\/references resolution on the
-- identifier token actually covering the cursor: the token's base
-- binder ('qualifiedBase') must equal the stabbed symbol, with the
-- end-of-token column accepted (clients commonly land there).
-- Non-identifier tokens, qualified mismatches and known-binder
-- mismatches refuse fail-closed; a bare spelling unknown to the
-- owning file keeps the chunk resolution (the slice-3 no-leak
-- semantics for unimported modules).
-- Definition ranges tighten from whole-chunk spans (the
-- @chunkSpan@ sentinel, columns @0..1000@) to the binder heading
-- token spans of 'binderHeadingSpans' when the defining document
-- yields them, and reference\/highlight use ranges render the exact
-- occurrence token spans instead of a one-character guess.
-- Rename sites derived from token spans start at the base binder
-- within a qualified token ('binderSiteCol'), so a @WorkspaceEdit@
-- range replaces exactly the binder text and preserves qualifiers.
--
-- See Note [Cursor-on-token spans] at 'cursorNode',
-- 'binderHeadingSpans', 'binderSiteCol', 'workspaceDefinitionRangesAt'
-- and 'workspaceRenameIn'.

-- | 'True' for whole-chunk definition spans (the 'chunkSpan'
-- sentinel: start column @0@, end column @1000@), as opposed to
-- exact token spans. See Note [Cursor-on-token spans].
isChunkSpan :: SourceSpan -> Bool
isChunkSpan s = spanStartCol s == 0 && spanEndCol s == 1000

-- | Cursor resolution gated on the covering identifier token: the
-- stabbed node's binder must be the base of the token under the
-- cursor (end-of-token inclusive). See Note [Cursor-on-token spans].
cursorNode :: ServerState -> FileId -> Int -> Int -> Maybe AstNode
cursorNode srv f l c = case stabCursor (srvIndex srv) f l c of
  Nothing -> Nothing
  Just n -> if cursorOnBinder srv l c (symBinder srv n)
            then Just n else Nothing

-- | May a cursor at @(l, c)@ resolve to binder @b@? The covering
-- token must be an identifier (end column inclusive) whose base is
-- @b@, or a bare spelling unknown to this file's world: an
-- unimported spelling (the slice-3 no-leak case) keeps the owning
-- chunk resolution instead of leaking to its home module, while a
-- qualified spelling or a known different binder at the cursor
-- refuses fail-closed. See Note [Cursor-on-token spans].
cursorOnBinder :: ServerState -> Int -> Int -> String -> Bool
cursorOnBinder srv l c b = case chunkTokenSpanAt (srvDoc srv) l c of
  Just (txt, _sc, _ec) -> tokenOk txt
  Nothing -> c > 0 && case chunkTokenSpanAt (srvDoc srv) l (c - 1) of
    Just (txt, _sc, ec) -> ec == c && tokenOk txt
    Nothing -> False
  where
    tokenOk :: String -> Bool
    tokenOk txt = case qualifiedBase txt of
      (_mq, base) | base == b -> True
      (Nothing, base) -> isIdentSpelling base
                       && base `Set.notMember` knownHere
      _uTok -> False
    isIdentSpelling :: String -> Bool
    isIdentSpelling (ch : _rest) = isAlpha ch || ch == '_'
    isIdentSpelling [] = False
    knownHere :: Set.Set String
    knownHere = Set.fromList
      (Map.keys (wDecls (srvWorld srv)) ++ chunkBinders (srvDoc srv))

-- | Exact heading-token spans @(startLine, startCol, endLine,
-- endCol)@ of binder @b@ in one document: the first significant
-- token of each of its chunks, when that token spells @b@. Sorted
-- and duplicate-free. See Note [Cursor-on-token spans].
binderHeadingSpans :: ServerState -> String -> [(Int, Int, Int, Int)]
binderHeadingSpans srv b =
  sort (orderedNub
    [(tokLine t, tokCol t, tokLine t, tokCol t + length (tokText t))
    | ch <- docChunks (srvDoc srv), baseKeyOf ch == b
    , Just t <- [headingTokOf ch], spellsBinder t])
  where
    headingTokOf :: Chunk -> Maybe Tok
    headingTokOf ch = case [t | t <- chunkToks ch, not (isTriviaTok t)] of
      (lpTok : opTok : rpTok : _rest)
        | isParenTok lpTok, isOpTok opTok, isRParenTok rpTok -> Just opTok
      (t : _rest) -> Just t
      [] -> Nothing
    isParenTok :: Tok -> Bool
    isParenTok t = case tokKind t of
      TkLParen -> True
      _uLParen -> False
    isRParenTok :: Tok -> Bool
    isRParenTok t = case tokKind t of
      TkRParen -> True
      _uRParen -> False
    isOpTok :: Tok -> Bool
    isOpTok t = case tokKind t of
      TkOp _w -> True
      _uOpTok -> False
    spellsBinder :: Tok -> Bool
    spellsBinder t = case tokKind t of
      TkIdent w -> snd (qualifiedBase w) == b
      TkOp w -> snd (qualifiedBase w) == b && isBinderOp w
      _uHead -> False

-- | Rename edit start column for one indexed span of binder @b@:
-- chunk-sentinel rows keep their start; token rows start at the
-- base binder, skipping any qualifier prefix. See Note
-- [Cursor-on-token spans].
binderSiteCol :: String -> SourceSpan -> Int
binderSiteCol b s
  | isChunkSpan s = spanStartCol s
  | otherwise = spanEndCol s - length b

-- | Goto-definition across the workspace: the cursor resolves in the
-- owning file's index, then the binder directory routes to the defining
-- file. Unknown files, dead positions and unimported binders yield no
-- locations (fail closed, never a partial result).
-- See Note [Multi-file workspace].
workspaceDefinition :: Workspace -> FileId -> Int -> Int -> [(FileId, Int, Int)]
workspaceDefinition ws f l c = case Map.lookup f (wsFiles ws) of
  Nothing -> []
  Just srv -> case cursorNode srv f l c of
    Nothing -> []
    Just n -> case Map.lookup (symBinder srv n) (wsDefFile ws) of
      Nothing -> []
      Just df -> case Map.lookup df (wsFiles ws) of
        Nothing -> []
        Just dsrv ->
          sort (orderedNub
            [(df, spanStartLine s, spanStartCol s)
            | s <- lookupDef (srvIndex dsrv) (nodeSym n)])

-- | Hover across the workspace: like 'workspaceDefinition', the cursor
-- resolves locally and the type facts render from the defining file
-- (Stage-A immediately, Stage-B upgrade when seeded there).
-- See Note [Multi-file workspace].
-- Note [CST completion and hover lookups]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'cstCompletionItems' and 'cstHoverAt' answer completion and
-- type-signature hover from the 'GreenCst' document plus the
-- 'IncrementalChecker' world alone (zero subprocess spawns, no GHC
-- invocation): the name vocabulary is the sorted union of world
-- declaration names and 'chunkBinders' of the owning document, so a
-- source-only server (no caller-supplied 'Decl' metadata) still
-- completes and hovers. Detail precedence is deterministic: a
-- declared 'declSig' from the checker wins, then the CST signature
-- chunk ('chunkSignature'), then @"inferred"@ (the Stage-A default).
-- Hover resolves the cursor through 'chunkTokenAt', refuses
-- non-binder tokens and invalid positions fail-closed, and renders
-- through 'hoverStageA' (Stage-A facts only; Stage-B upgrades stay
-- on the indexed paths). 'completionJson', 'hoverJson',
-- 'workspaceHover' and the bare branch of 'workspaceCompletionAt'
-- all union these CST items in, preserving their existing shapes.
-- See Note [CST completion and hover lookups] in 'GreenCst'.

-- | Deterministic @(name, signature detail)@ completions for a
-- prefix: sorted union of checker decls and CST binders.
-- See Note [CST completion and hover lookups].
cstCompletionItems :: ServerState -> String -> [(String, String)]
cstCompletionItems srv prefix =
  [(n, detailOf n)
  | n <- sort (orderedNub
      (Map.keys (wDecls (srvWorld srv)) ++ chunkBinders (srvDoc srv)))
  , prefix `isPrefixOf` n]
  where
    detailOf :: String -> String
    detailOf n = case lookupDecl (srvWorld srv) n of
      Just d -> case declSig d of
        Just s -> s
        Nothing -> cstSig n
      Nothing -> cstSig n
    cstSig :: String -> String
    cstSig n = fromMaybe "inferred" (chunkSignature (srvDoc srv) n)

-- | Type-signature hover at a 1-based-line, 0-based-column cursor,
-- resolved from the CST token and rendered with Stage-A facts.
-- Non-binder tokens and invalid positions yield 'Nothing'.
-- See Note [CST completion and hover lookups].
cstHoverAt :: ServerState -> Int -> Int -> Maybe String
cstHoverAt srv l c
  | not (validPos l c) = Nothing
  | otherwise = case baseAt of
      Just name
        | name `Set.member` knownNames -> Just (hoverStageA (effDecl name))
      _uNoTok -> Nothing
  where
    baseAt :: Maybe String
    baseAt = fmap (\(txt, _sc, _ec) -> snd (qualifiedBase txt))
             (chunkTokenSpanAt (srvDoc srv) l c)
    knownNames :: Set.Set String
    knownNames = Set.fromList
      (Map.keys (wDecls (srvWorld srv)) ++ chunkBinders (srvDoc srv))
    effDecl :: String -> Decl
    effDecl name = case lookupDecl (srvWorld srv) name of
      Just d -> case declSig d of
        Just _s -> d
        Nothing -> d { declSig = chunkSignature (srvDoc srv) name }
      Nothing -> Decl name (chunkSignature (srvDoc srv) name)
                     SigComplete True "" Nothing [] False False False

-- | Workspace hover with a CST fallback for source-only files whose
-- index holds no shard for the cursor binder.
-- See Note [CST completion and hover lookups].
workspaceHover :: Workspace -> FileId -> Int -> Int -> Maybe String
workspaceHover ws f l c = case workspaceHoverIdx ws f l c of
  Just txt -> Just txt
  Nothing -> case Map.lookup f (wsFiles ws) of
    Just srv -> cstHoverAt srv l c
    Nothing -> Nothing

workspaceHoverIdx :: Workspace -> FileId -> Int -> Int -> Maybe String
workspaceHoverIdx ws f l c
  | not (validPos l c) = Nothing
  | otherwise = case Map.lookup f (wsFiles ws) of
  Nothing -> Nothing
  Just srv -> case cursorNode srv f l c of
    Nothing -> Nothing
    Just n -> case Map.lookup (symBinder srv n) (wsDefFile ws) of
      Nothing -> Nothing
      Just df -> case Map.lookup df (wsFiles ws) of
        Nothing -> Nothing
        Just dsrv -> case lookupDecl (srvWorld dsrv) (symBinder srv n) of
          Nothing -> Nothing
          Just d -> case hsSemOf (srvWorld dsrv) (declName d) of
            Nothing -> Just (hoverStageA d)
            Just h -> case Map.lookup h (srvStageB dsrv) of
              Nothing -> Just (hoverStageA d)
              Just p -> Just (upgradeHover d p)

-- | Diagnostics across the workspace: per-file diagnostics in 'FileId'
-- order (an empty workspace reports none).
-- See Note [Multi-file workspace].
workspaceDiagnostics :: Workspace -> [(FileId, Int, String)]
workspaceDiagnostics ws =
  [(f, l, m) | (f, srv) <- Map.toAscList (wsFiles ws), (l, m) <- srvDiags srv]

-- Note [Slice 7 workspace dirty files]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'workspaceDirtyFiles' is the 'Workspace' projection of the module
-- import DAG (See Note [Slice 7 multi-module dirty propagation] in
-- IncrementalChecker): the edited file plus, on a signature or export
-- change, every transitively importing file. The module directory
-- ('wsModFile') and per-file 'importsOf' edges supply the graph; an
-- unknown file plans nothing (fail closed). Only the dirty files'
-- shards rebuild ('workspaceEditFile' re-links exactly the edited
-- module's importers), so unrelated files stay shared by pointer and
-- repair keeps the Slice-2 @< 2 ms@ budget.
--
-- See Note [Multi-file workspace] for the shard-sharing mechanics.

-- | Re-check plan for one edited file: the file itself plus, on a
-- signature or export change (@True@), every transitively importing
-- file in 'FileId' order. A signature-frozen edit (@False@) re-checks
-- only the edited file; an unknown file re-checks nothing. See Note
-- [Slice 7 workspace dirty files].
workspaceDirtyFiles :: Workspace -> FileId -> Bool -> [FileId]
workspaceDirtyFiles ws f sigChanged = case Map.lookup f (wsFiles ws) of
  Nothing -> []
  Just srv ->
    let pairs = [(docName (srvDoc s), importsOf (unlines (docLines (srvDoc s))))
                | s <- Map.elems (wsFiles ws)]
        graph = buildModGraph pairs
        dirtyMods = multiDirtyModules graph (docName (srvDoc srv)) sigChanged
        modDir = rebuildModDir (wsFiles ws)
    in sort [g | m <- dirtyMods, g <- filesOf modDir m]
  where
    filesOf modDir m = case Map.lookup m modDir of
      Just g -> [g]
      _noFile -> []

-- Note [Slice 8 cross-module completion and find-references]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'workspaceDefinitionAt', 'workspaceReferencesAt' and
-- 'workspaceCompletionAt' are the 'Workspace' projections of the
-- @textDocument/definition@, @textDocument/references@ and
-- @textDocument/completion@ methods over the symbol index across
-- imported home modules. The cursor resolves in the owning file's
-- shard index; the binder directory ('wsDefFile') routes the lookup
-- to the defining file, exactly like 'workspaceDefinition'. Positions
-- are validated fail-closed ('validPos'): an unknown file, a
-- non-positive line, or a negative column answers empty, never a
-- partial cross-file guess. References union the defining spans and
-- every reference site from every file's index (own plus linked
-- foreign occurrence rows), sorted, so a rename preview sees the whole
-- workspace. Completion is scope-filtered: only binders visible from
-- the requesting file (its own declarations plus the declarations of
-- directly imported home modules present in the workspace) are
-- proposed, with signature detail from the defining world and the
-- qualifier-driven auto-import edits of 'completionJson'. The
-- declarations feeding the index are real extracted decls
-- ('GhcParserExtractor.extractGhcModule' lowered to 'Decl', checked by
-- 'IncrementalChecker.buildWorld'): no hand-written corpus stands in
-- for the parser on the Slice-8 path (see 'GhcdSlice8Check').
-- 'workspaceDiagnosticsFor' is the matching workspace diagnostics
-- pull: every file's diagnostics in 'FileId' order, or one file's,
-- with an unknown file answering empty.
--
-- See Note [Slice 8 cross-module completion and find-references] at
-- 'validPos', 'workspaceDefinitionAt', 'workspaceReferencesAt',
-- 'workspaceCompletionAt' and 'workspaceDiagnosticsFor'.

-- | Cursor position validity: lines are 1-based, columns 0-based. An
-- invalid position is refused fail-closed by every Slice-8 query.
-- See Note [Slice 8 cross-module completion and find-references].
validPos :: Int -> Int -> Bool
validPos l c = l >= 1 && c >= 0

-- | Goto-definition across the workspace with position validation: an
-- unknown file or an invalid position yields no locations (fail
-- closed, never a partial result), otherwise 'workspaceDefinition'.
-- See Note [Slice 8 cross-module completion and find-references].
workspaceDefinitionAt :: Workspace -> FileId -> Int -> Int
                      -> [(FileId, Int, Int)]
workspaceDefinitionAt ws f l c
  | not (validPos l c) = []
  | otherwise = workspaceDefinition ws f l c

-- | Find-references across the workspace: the cursor resolves in the
-- owning file's index, then the defining spans, the attached incoming
-- sites, and every indexed occurrence span for the symbol union
-- sorted (occurrence spans carry the linked foreign use sites, which
-- have no definition rows of their own). Unknown files, dead
-- positions and invalid positions yield no locations (fail closed).
-- See Note [Slice 8 cross-module completion and find-references].
workspaceReferencesAt :: Workspace -> FileId -> Int -> Int
                      -> [(FileId, Int, Int)]
workspaceReferencesAt ws f l c
  | not (validPos l c) = []
  | otherwise = case Map.lookup f (wsFiles ws) of
      Nothing -> []
      Just srv -> case cursorNode srv f l c of
        Nothing -> []
        Just n ->
          let sym = nodeSym n
              hits g s =
                [(g, spanStartLine sp, spanStartCol sp)
                | sp <- lookupDef (srvIndex s) sym]
                ++ [(g, refLine r, refCol r)
                   | r <- lookupRefs (srvIndex s) sym]
                ++ [(g2, spanStartLine sp, spanStartCol sp)
                   | (g2, sp) <- lookupSpans (srvIndex s) sym, g2 == g]
          in sort (orderedNub
                    (concat [hits g s | (g, s) <- Map.toList (wsFiles ws)]))

-- | Scope-filtered completion for one file: only binders visible from
-- the requesting file (its own declarations plus the declarations of
-- directly imported home modules present in the workspace) whose name
-- matches the prefix. A qualified prefix completes the qualifier's
-- module with qualified labels; an unknown qualifier proposes exactly
-- one import edit, as in 'completionJson'. An unknown file proposes
-- nothing. See Note [Slice 8 cross-module completion and
-- find-references].
workspaceCompletionAt :: Workspace -> FileId -> String
                      -> [(String, String, Maybe String)]
workspaceCompletionAt ws f prefix = case Map.lookup f (wsFiles ws) of
  Nothing -> []
  Just srv -> case qualifierOf prefix of
    Nothing ->
      let worlds = scopeWorlds ws srv
          worldNames = concatMap (Map.keys . wDecls . snd) worlds
          extras = [(n, d, Nothing)
                   | (n, d) <- cstCompletionItems srv prefix
                   , n `notElem` worldNames]
      in sort (extras ++ bareItems worlds prefix)
    Just q -> case scopeModule ws srv q of
      Nothing -> [(prefix, "import " ++ q, Just ("import " ++ q ++ "\n"))]
      Just (dm, world) ->
        [(dm ++ "." ++ n, detailOf world n, Nothing)
        | n <- sort (Map.keys (wDecls world))
        , suffixOf prefix `isPrefixOf` n]
  where
    detailOf world n = case lookupDecl world n of
      Just d -> fromMaybe "inferred" (declSig d)
      Nothing -> "inferred"
    bareItems worlds pre =
      [(n, detailOf (snd (headFor n worlds)) n, Nothing)
      | n <- sort (orderedNub (concatMap (Map.keys . wDecls . snd) worlds))
      , pre `isPrefixOf` n]
    headFor n worlds = case [w | w@(_m, world) <- worlds
                               , n `Map.member` wDecls world] of
      (w : _rest) -> w
      [] -> case worlds of
        (w : _rest) -> w
        [] -> ("", buildWorld [] [] [])

-- | Suffix of a dotted completion prefix: the text after the last
-- @.@, or the whole prefix when bare.
-- See Note [Slice 8 cross-module completion and find-references].
suffixOf :: String -> String
suffixOf prefix = reverse (takeWhile (/= '.') (reverse prefix))

-- | Worlds visible from one file: its own world first, then the
-- worlds of directly imported home modules present in the workspace.
-- See Note [Slice 8 cross-module completion and find-references].
scopeWorlds :: Workspace -> ServerState -> [(String, World)]
scopeWorlds ws srv =
  let own = (docName (srvDoc srv), srvWorld srv)
      modDir = wsModFile ws
      foreigns =
        [(docName (srvDoc s), srvWorld s)
        | m <- importsOf (unlines (docLines (srvDoc srv)))
        , df <- case Map.lookup m modDir of
            Just g -> [g]
            Nothing -> []
        , df /= srvFile srv
        , s <- case Map.lookup df (wsFiles ws) of
            Just st -> [st]
            Nothing -> []]
  in own : foreigns

-- | Resolve a completion qualifier to its in-scope module: the
-- requesting file's own module, or a directly imported home module
-- present in the workspace. Anything else is out of scope (the caller
-- proposes the import instead).
-- See Note [Slice 8 cross-module completion and find-references].
scopeModule :: Workspace -> ServerState -> String -> Maybe (String, World)
scopeModule ws srv q =
  case [w | w@(m, _world) <- scopeWorlds ws srv, m == q] of
    (w : _rest) -> Just w
    [] -> Nothing

-- | Diagnostics across the workspace restricted to one file, or every
-- file's diagnostics in 'FileId' order for 'Nothing'. An unknown file
-- reports none (fail closed).
-- See Note [Slice 8 cross-module completion and find-references].
workspaceDiagnosticsFor :: Workspace -> Maybe FileId -> [(FileId, Int, String)]
workspaceDiagnosticsFor ws mFile = case mFile of
  Nothing -> workspaceDiagnostics ws
  Just f -> case Map.lookup f (wsFiles ws) of
    Nothing -> []
    Just srv -> [(f, l, m) | (l, m) <- srvDiags srv]

-- Note [Slice 9 transitive ABI invalidation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'workspaceAbi' fingerprints one file's declarations through
-- 'IncrementalChecker.abiFingerprintDecls' (full HSig payload per
-- declaration, so body-only and comment-only edits are
-- fingerprint-equal while kind/fixity/header changes cascade).
-- 'workspacePlanEdit' compares the edited file's pre- and post-edit
-- fingerprints: equal fingerprints stay cutoff-pruned (only the edited
-- file), differing fingerprints cascade through every transitive
-- importer ('workspaceDirtyFiles'). 'workspaceApplyDeclEdit' runs the
-- plan and rebuilds exactly the edited file's shards in one step (the
-- 'workspaceEditFile' incremental path: one 'newServerAt' rebuild plus
-- importer re-link, every other file's shards shared by pointer);
-- 'workspaceRefreshDiagnostics' then
-- re-pulls diagnostics over exactly the dirty files, which is the live
-- refresh the @publishDiagnostics@ push carries. Unknown files plan
-- nothing and refresh to nothing (fail closed).
--
-- See Note [Slice 9 transitive ABI invalidation] at 'workspaceAbi',
-- 'workspacePlanEdit', 'workspaceApplyDeclEdit' and
-- 'workspaceRefreshDiagnostics'.

-- | One file's interface-ABI fingerprint, or 'Nothing' for an unknown
-- file (fail closed).
-- See Note [Slice 9 transitive ABI invalidation].
workspaceAbi :: Workspace -> FileId -> Maybe HSig
workspaceAbi ws f = case Map.lookup f (wsFiles ws) of
  Nothing -> Nothing
  Just srv -> Just (abiFingerprintDecls (Map.elems (wDecls (srvWorld srv))))

-- | ABI-gated invalidation plan for replacing one file's declarations:
-- @(dirtyFiles, abiChanged)@. A fingerprint-equal replacement
-- (body-only or comment-only edit) prunes to the edited file; a
-- fingerprint change cascades through every transitive importer. An
-- unknown file plans @([], False)@ (fail closed).
-- See Note [Slice 9 transitive ABI invalidation].
workspacePlanEdit :: Workspace -> FileId -> [Decl] -> ([FileId], Bool)
workspacePlanEdit ws f newDecls = case Map.lookup f (wsFiles ws) of
  Nothing -> ([], False)
  Just srv ->
    let oldAbi = abiFingerprintDecls (Map.elems (wDecls (srvWorld srv)))
        newAbi = abiFingerprintDecls newDecls
        changed = oldAbi /= newAbi
    in (workspaceDirtyFiles ws f changed, changed)

-- | Apply a declaration replacement to one file and rebuild its shards:
-- @(dirtyFiles, workspace)@. The dirty set is the ABI-gated plan
-- ('workspacePlanEdit'); the rebuild follows the 'workspaceEditFile'
-- incremental path, so the edited module's importers re-link and
-- unrelated shards stay shared by pointer. An unknown file (or a file
-- without a build spec) leaves the workspace unchanged and plans
-- nothing (fail closed).
-- See Note [Slice 9 transitive ABI invalidation].
workspaceApplyDeclEdit :: Workspace -> FileId -> String -> [Decl]
                       -> [(String, String)] -> ([FileId], Workspace)
workspaceApplyDeclEdit ws f newSrc newDecls newCalls =
  case (Map.lookup f (wsFiles ws), Map.lookup f (wsSpecs ws)) of
    (Just srv, Just sp) ->
      let (dirty, _changed) = workspacePlanEdit ws f newDecls
          rebuilt0 = newServerAt f newSrc (specCfg sp) newDecls
                       newCalls (specFix sp)
          rebuilt = rebuilt0 { srvStageB = srvStageB srv }
          files1 = Map.insert f rebuilt (wsFiles ws)
          modDir1 = rebuildModDir files1
          linkedF = linkState files1 modDir1 f rebuilt
          files2 = Map.insert f linkedF files1
          specs1 = Map.insert f (sp { specSrc = newSrc
                                    , specDecls = newDecls
                                    , specCalls = newCalls })
                     (wsSpecs ws)
          ws2 = relinkImporters
                  (refreshDirs (ws { wsFiles = files2, wsSpecs = specs1 })) f
      in (dirty, ws2)
    (_noFile, _noSpec) -> ([], ws)

-- | Live diagnostics refresh over exactly the dirty files, in 'FileId'
-- order: the pull behind the Slice-9 @publishDiagnostics@ push after
-- an incremental invalidation. Unknown (stale) files contribute
-- nothing (fail closed).
-- See Note [Slice 9 transitive ABI invalidation].
workspaceRefreshDiagnostics :: Workspace -> [FileId] -> [(FileId, Int, String)]
workspaceRefreshDiagnostics ws fs =
  concatMap (\f -> workspaceDiagnosticsFor ws (Just f))
            (sort (orderedNub fs))

-- Note [Slice 10 cross-module rename and semantic tokens]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'workspacePrepareRename' ('workspacePrepareRenameIn' with an empty
-- boot set) validates a rename cursor across home modules: an unknown
-- file, an invalid position and a dead position refuse fail-closed;
-- otherwise the cursor resolves in the owning file's index and the
-- binder directory routes to the defining file. A binder with no home
-- definition is foreign; a defining module in the caller-supplied boot
-- set (the Slice-9 boot interfaces in real use) is boot; both refuse
-- with a structured 'RenameRefusal' (rendered as @-32602@ on the
-- wire). 'workspaceRename' ('workspaceRenameIn') additionally
-- validates the new name: qualified @Q.name@ spellings (a move across
-- the module boundary) are foreign, empty, reserved-word and
-- operator-spelling names are reserved (use sites cannot be rewritten
-- without parens), and a new name already bound by another home
-- binder is a shadowed collision. The edit list unions
-- 'SidecarShard.renameEditSites' over every file's index (defining
-- spans plus every occurrence span, own and linked foreign), sorted,
-- as @(file, line, col)@ start positions. Both are pure queries
-- returning no 'Workspace': a refused rename leaves zero partial
-- mutation by construction. 'workspaceTokensFull' and
-- 'workspaceTokensDelta' serve one home file's @semanticTokens/full@
-- encoding ('tokensJson') across the workspace; an unknown file
-- answers 'Nothing'. The single-file JSON-RPC loop keeps its
-- Slice-1..9 surface: @textDocument/prepareRename@ answers the
-- placeholder range or @-32602@, and @textDocument/rename@ answers
-- the edit list or @-32602@, reusing the same refusal codes.
--
-- See Note [Slice 10 cross-module rename and semantic tokens] at
-- 'RenameRefusal', 'workspacePrepareRename', 'workspaceRename',
-- 'workspaceTokensFull', 'prepareRenameResp' and 'renameResp'.

-- | Structured rename refusal; every code renders in @-32602@
-- diagnostics on the wire. See Note [Slice 10 cross-module rename
-- and semantic tokens].
data RenameRefusal
  = RefUnknownFile
  | RefBadPosition
  | RefNoSymbol
  | RefForeign
  | RefBoot
  | RefReserved
  | RefCollision
  | RefBadModule
  deriving (Eq, Show)

-- | Stable machine code for a refusal, shared by the LSP @-32602@
-- diagnostics and the check pins. See Note [Slice 10 cross-module
-- rename and semantic tokens].
renameRefusalCode :: RenameRefusal -> String
renameRefusalCode r = case r of
  RefUnknownFile -> "rename-unknown-file"
  RefBadPosition -> "rename-bad-position"
  RefNoSymbol -> "rename-no-symbol"
  RefForeign -> "rename-foreign-symbol"
  RefBoot -> "rename-boot-symbol"
  RefReserved -> "rename-reserved-name"
  RefCollision -> "rename-collision"
  RefBadModule -> "rename-bad-module"

-- | Haskell 2010 reserved words (including @_@): names the renamer
-- must never introduce. See Note [Slice 10 cross-module rename and
-- semantic tokens].
renameReserved :: [String]
renameReserved =
  ["case", "class", "data", "default", "deriving", "do", "else"
  , "foreign", "hiding", "if", "import", "in", "infix", "infixl"
  , "infixr", "instance", "let", "module", "newtype", "of"
  , "qualified", "then", "type", "where", "_"]

-- | 'True' for new names the renamer must never introduce: empty
-- text, reserved words, and operator spellings (use sites cannot be
-- rewritten without parens). Qualified @Q.name@ spellings are
-- reported separately as 'RefForeign'. See Note [Slice 10
-- cross-module rename and semantic tokens].
isReservedRename :: String -> Bool
isReservedRename s = case s of
  "" -> True
  _uR1 | s `elem` renameReserved -> True
       | otherwise -> not (isPlainIdent s)
  where
    isPlainIdent :: String -> Bool
    isPlainIdent (c : cs) =
      (isAlpha c || c == '_') && all isIdentChar cs
    isPlainIdent [] = False
    isIdentChar :: Char -> Bool
    isIdentChar c = isAlphaNum c || c == '_' || c == '\''

-- | Cursor resolution shared by prepare and rename: the defining
-- file, the binder, and its resolved node. See Note [Slice 10
-- cross-module rename and semantic tokens].
resolveRenameCursor :: Set.Set String -> Workspace -> FileId -> Int -> Int
                    -> Either RenameRefusal (FileId, String, AstNode)
resolveRenameCursor boots ws f l c = case Map.lookup f (wsFiles ws) of
  Nothing -> Left RefUnknownFile
  Just srv
    | not (validPos l c) -> Left RefBadPosition
    | otherwise -> case cursorNode srv f l c of
        Nothing -> Left RefNoSymbol
        Just n ->
          let b = symBinder srv n
          in case Map.lookup b (wsDefFile ws) of
               Nothing -> Left RefForeign
               Just df -> case Map.lookup df (wsFiles ws) of
                 Nothing -> Left RefForeign
                 Just dsrv
                   | docName (srvDoc dsrv) `Set.member` boots -> Left RefBoot
                   | otherwise -> Right (df, b, n)

-- | Validate a rename cursor across home modules: @(defining file,
-- binder, definition start)@. The boot set pins ambient boot modules
-- (the Slice-9 boot interfaces in real use). See Note [Slice 10
-- cross-module rename and semantic tokens].
workspacePrepareRenameIn :: Set.Set String -> Workspace -> FileId -> Int
                         -> Int
                         -> Either RenameRefusal (FileId, String, (Int, Int))
workspacePrepareRenameIn boots ws f l c =
  case resolveRenameCursor boots ws f l c of
    Left r -> Left r
    Right (df, b, n) -> case Map.lookup df (wsFiles ws) of
      Nothing -> Left RefForeign
      Just dsrv -> Right (df, b, defStart dsrv b n)
  where
    defStart :: ServerState -> String -> AstNode -> (Int, Int)
    defStart dsrv b n = case binderHeadingSpans dsrv b of
      ((sl, sc, _el, _ec) : _rest) -> (sl, sc)
      [] -> case sort [(spanStartLine s, spanStartCol s)
                       | s <- lookupDef (srvIndex dsrv) (nodeSym n)] of
        ((sl, sc) : _rest2) -> (sl, sc)
        [] -> (0, 0)

-- | 'workspacePrepareRenameIn' with an empty boot set. See Note
-- [Slice 10 cross-module rename and semantic tokens].
workspacePrepareRename :: Workspace -> FileId -> Int -> Int
                       -> Either RenameRefusal (FileId, String, (Int, Int))
workspacePrepareRename = workspacePrepareRenameIn Set.empty

-- | Cross-module rename plan across home modules: @(file, line,
-- col)@ edit starts over every file's index, or the structured
-- refusal. Pure query: the workspace is never mutated. See Note
-- [Slice 10 cross-module rename and semantic tokens].
workspaceRenameIn :: Set.Set String -> Workspace -> FileId -> Int -> Int
                  -> String -> Either RenameRefusal [(FileId, Int, Int)]
workspaceRenameIn boots ws f l c newName =
  case resolveRenameCursor boots ws f l c of
    Left r -> Left r
    Right (_df, b, n)
      | '.' `elem` newName -> case newNameModule newName of
          Just m | not (isValidModuleId m) -> Left RefBadModule
          _otherwise -> Left RefForeign
      | isReservedRename newName -> Left RefReserved
      | newName /= b && newName `Set.member` homeBinders -> Left RefCollision
      | otherwise -> Right sites
      where
        homeBinders :: Set.Set String
        homeBinders = Set.delete b (Set.fromList (Map.keys (wsDefFile ws)))
        sites :: [(FileId, Int, Int)]
        sites = sort (orderedNub
          [(g, spanStartLine s, binderSiteCol b s)
          | (g, srv) <- Map.toList (wsFiles ws)
          , (_gf, s) <- renameEditSites (srvIndex srv) (nodeSym n)])

-- | 'workspaceRenameIn' with an empty boot set. See Note [Slice 10
-- cross-module rename and semantic tokens].
workspaceRename :: Workspace -> FileId -> Int -> Int -> String
                -> Either RenameRefusal [(FileId, Int, Int)]
workspaceRename = workspaceRenameIn Set.empty

-- Note [Safe incremental rename apply]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'workspaceRenameApply' closes the loop the pure Slice-10 plan
-- leaves open: it validates the rename via 'workspacePrepareRenameIn'
-- + 'workspaceRenameIn' (every refusal is fail-closed and mutates
-- nothing), then pre-validates every site against the current source
-- text of its file ('RefBadPosition' on any stale site, still no
-- mutation), computes the diagnostics dirty set with
-- 'IncrementalChecker.planRenameInvalidation' over the workspace
-- import graph (defining module's transitive importer cone unioned
-- with every site-bearing module), rewrites each affected buffer and
-- its declaration/call metadata ('renameDecls', 'renameCallPairs')
-- through 'workspaceApplyDeclEdit', and finally re-pulls diagnostics
-- over exactly the dirty files ('workspaceRefreshDiagnostics').
-- Unrelated files are never rebuilt. A rename spanning two or more
-- interdependent buffers therefore lands atomically or not at all.
--
-- See Note [Safe incremental rename apply] at 'RenameOutcome',
-- 'workspaceRenameApply' and 'workspaceRenameApplyIn'.

-- | Result of a successful safe rename apply: the applied sites,
-- the invalidated (dirty) files, the refreshed diagnostics over
-- exactly those files, and the rewritten workspace.
-- See Note [Safe incremental rename apply].
data RenameOutcome = RenameOutcome
  { roSites :: ![(FileId, Int, Int)]
  , roDirtyFiles :: ![FileId]
  , roDiagnostics :: ![(FileId, Int, String)]
  , roWorkspace :: !Workspace
  } deriving (Eq, Show)

-- | Atomically apply a cross-buffer rename: validate, pre-check
-- every site text, rewrite affected buffers + metadata, invalidate
-- the defining module's importer cone plus site files, and refresh
-- diagnostics over the dirty set. Any refusal leaves the workspace
-- untouched. See Note [Safe incremental rename apply].
workspaceRenameApplyIn :: Set.Set String -> Workspace -> FileId -> Int
                       -> Int -> String -> Either RenameRefusal RenameOutcome
workspaceRenameApplyIn boots ws f l c newName =
  let sitesE = workspaceRenameIn boots ws f l c newName
      prepE = workspacePrepareRenameIn boots ws f l c
      affectedOf sites = orderedNub [g | (g, _ln, _col) <- sites]
      srcLinesOf g = case Map.lookup g (wsSpecs ws) of
        Just sp -> lines (specSrc sp)
        Nothing -> []
      siteOk old (g, ln, col) =
        col >= 0 && case drop (ln - 1) (srcLinesOf g) of
          (line : _rest) -> ln >= 1
            && take (length old) (drop col line) == old
          [] -> False
      applyAt old ls (ln, col) =
        [if i == ln - 1
         then take col line ++ newName ++ drop (col + length old) line
         else line
        | (i, line) <- zip [0 ..] ls]
      newSrcOf old sites g = unlines (foldl (applyAt old)
        (srcLinesOf g)
        (reverse (sort [(ln, col) | (gg, ln, col) <- sites, gg == g])))
      graph = buildModGraph
        [(docName (srvDoc s), importsOf (unlines (docLines (srvDoc s))))
        | s <- Map.elems (wsFiles ws)]
      modOf g = case Map.lookup g (wsFiles ws) of
        Just s -> docName (srvDoc s)
        Nothing -> ""
      modDir = rebuildModDir (wsFiles ws)
      finish df old sites =
        let affected = affectedOf sites
            dirtyMods = planRenameInvalidation graph (modOf df)
                          [modOf g | g <- affected]
            dirtyFiles = sort [g | m <- dirtyMods
                                 , Just g <- [Map.lookup m modDir]]
            applyFile acc g = case Map.lookup g (wsSpecs ws) of
              Nothing -> acc
              Just sp -> snd (workspaceApplyDeclEdit acc g
                              (newSrcOf old sites g)
                              (renameDecls old newName (specDecls sp))
                              (renameCallPairs old newName (specCalls sp)))
            finalWs = foldl applyFile ws affected
        in Right (RenameOutcome sites dirtyFiles
                    (workspaceRefreshDiagnostics finalWs dirtyFiles)
                    finalWs)
  in case (prepE, sitesE) of
       (Left r, _any) -> Left r
       (_any, Left r) -> Left r
       (Right (df, old, _defPos), Right sites)
         | not (all (`Map.member` wsSpecs ws) (affectedOf sites)) ->
             Left RefUnknownFile
         | not (all (siteOk old) sites) -> Left RefBadPosition
         | otherwise -> finish df old sites

-- | 'workspaceRenameApplyIn' with an empty boot set. See Note
-- [Safe incremental rename apply].
workspaceRenameApply :: Workspace -> FileId -> Int -> Int -> String
                     -> Either RenameRefusal RenameOutcome
workspaceRenameApply = workspaceRenameApplyIn Set.empty

-- | One home file's @semanticTokens/full@ encoding across the
-- workspace, or 'Nothing' for an unknown file. See Note [Slice 10
-- cross-module rename and semantic tokens] and Note [Semantic tokens
-- delta encoding].
workspaceTokensFull :: Workspace -> FileId -> Maybe String
workspaceTokensFull ws f = workspaceTokensDelta ws f Nothing

-- | One home file's @semanticTokens/full/delta@ encoding: a matching
-- @previousResultId@ answers @{"edits":[]}@, otherwise the full data.
-- 'Nothing' for an unknown file. See Note [Slice 10 cross-module
-- rename and semantic tokens] and Note [Semantic tokens delta
-- encoding].
workspaceTokensDelta :: Workspace -> FileId -> Maybe String -> Maybe String
workspaceTokensDelta ws f prev = case Map.lookup f (wsFiles ws) of
  Nothing -> Nothing
  Just srv -> Just (tokensJson srv prev)

-- Note [Slice 11 workspace symbol search, document symbols and call hierarchy]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'workspaceSymbol' answers @workspace/symbol@ across home modules:
-- every home binder whose name contains the query substring, routed
-- through the binder directory ('wsDefFile') to its defining file and
-- resolved to its first deterministic definition start
-- ('SidecarShard.sortedDefSpans'). The result is sorted by @(binder,
-- file, line, col)@, so repeated queries agree byte-for-byte with no
-- shard-order dependence. An empty query answers @[]@ (fail closed:
-- a match-everything listing is never a search result).
-- 'workspaceDocumentSymbols' answers @textDocument/documentSymbol@
-- for one home file: every binder the file's own world declares,
-- with the bounding box over its deterministic definition spans and
-- a data-driven kind (function when the Stage-A manifest arity is
-- positive, variable otherwise), sorted by @(startLine, startCol,
-- binder)@; an unknown file answers 'Nothing'.
-- 'workspaceCallPrepare', 'workspaceCallIncoming' and
-- 'workspaceCallOutgoing' answer @callHierarchy/prepare@,
-- @callHierarchy/incomingCalls@ and @callHierarchy/outgoingCalls@:
-- prepare resolves the cursor exactly like 'workspaceDefinitionAt'
-- (unknown files, invalid positions and dead positions yield
-- 'Nothing') and routes through 'wsDefFile' to the defining file, so
-- a use site prepares the binder's home item; incoming lists every
-- home caller (binders whose intra-module call edges name the target
-- plus binders whose linked cross-module use sites name it) and
-- outgoing lists every home callee (the target's intra-module call
-- edges plus its linked cross-module use sites), each routed to its
-- defining file's definition start and sorted by @(file, binder)@.
-- Cross-module edges come from workspace linking ('linkState'
-- records every own-chunk use of an imported binder in 'srvXCalls',
-- gated by the importing file's @import@ lines exactly like
-- navigation), intra-module edges from the real checker worlds
-- ('IncrementalChecker.buildWorld' over real extracted decls); no
-- hand-written corpus stands in for the parser on this path (see
-- 'GhcdSlice11Check'). Binders with no home definition (foreign use
-- sites) contribute no item. All five are pure queries: the workspace
-- is never mutated.
--
-- See Note [Slice 11 workspace symbol search, document symbols and
-- call hierarchy] at 'workspaceSymbol', 'workspaceDocumentSymbols',
-- 'workspaceCallPrepare', 'workspaceCallIncoming' and
-- 'workspaceCallOutgoing'.

-- | Home-workspace symbol search: @(defining file, binder, line,
-- col)@ for every home binder containing the query substring,
-- sorted by @(binder, file, line, col)@. An empty query answers @[]@
-- (fail closed). See Note [Slice 11 workspace symbol search,
-- document symbols and call hierarchy].
workspaceSymbol :: Workspace -> String -> [(FileId, String, Int, Int)]
workspaceSymbol ws q
  | null q = []
  | otherwise =
      [(f, b, sl, sc)
      | b <- sort [b2 | b2 <- Map.keys (wsDefFile ws), q `isInfixOf` b2]
      , (f, sl, sc) <- firstStart ws b]
  where
    firstStart :: Workspace -> String -> [(FileId, Int, Int)]
    firstStart ws2 b2 = case Map.lookup b2 (wsDefFile ws2) of
      Nothing -> []
      Just df -> case Map.lookup df (wsFiles ws2) of
        Nothing -> []
        Just dsrv -> case sortedDefSpans (srvIndex dsrv)
                                        (mkSym (docName (srvDoc dsrv)) b2) of
          ((f, s) : _rest) -> [(f, spanStartLine s, spanStartCol s)]
          [] -> []

-- | One home file's document symbols: @(binder, kind, startLine,
-- startCol, endLine, endCol)@ over the file's own declared binders,
-- sorted by @(startLine, startCol, binder)@. 'Nothing' for an unknown
-- file. See Note [Slice 11 workspace symbol search, document symbols
-- and call hierarchy].
workspaceDocumentSymbols :: Workspace
                         -> FileId
                         -> Maybe [(String, Int, Int, Int, Int, Int)]
workspaceDocumentSymbols ws f = case Map.lookup f (wsFiles ws) of
  Nothing -> Nothing
  Just srv ->
    let modName = docName (srvDoc srv)
        one b = case sortedDefSpans (srvIndex srv) (mkSym modName b) of
          [] -> Nothing
          spans@((_, s0) : _) ->
            let ends = [(spanEndLine s, spanEndCol s)
                       | (_, s) <- spans]
                (el, ec) = foldr max (spanEndLine s0, spanEndCol s0) ends
            in Just (b, symKindOf srv b
                    , spanStartLine s0, spanStartCol s0, el, ec)
        rows = [r | b <- Map.keys (wDecls (srvWorld srv))
                  , Just r <- [one b]]
    in Just (sortBy (\(b1, _k1, s1, c1, _, _) (b2, _k2, s2, c2, _, _) ->
                      compare (s1, c1, b1) (s2, c2, b2)) rows)

-- | Data-driven symbol kind: @12@ (function) when the binder's
-- Stage-A manifest arity is positive, @13@ (variable) otherwise.
-- See Note [Slice 11 workspace symbol search, document symbols and
-- call hierarchy].
symKindOf :: ServerState -> String -> Int
symKindOf srv b = case lookupDecl (srvWorld srv) b of
  Just d | factArity (stageA d) > 0 -> 12
  _otherwise -> 13

-- | Call-hierarchy prepare across home modules: @(defining file,
-- binder, line, col)@ for the cursor's symbol, or 'Nothing' for
-- unknown files, invalid positions, dead positions and foreign
-- symbols. See Note [Slice 11 workspace symbol search, document
-- symbols and call hierarchy].
workspaceCallPrepare :: Workspace -> FileId -> Int -> Int
                     -> Maybe (FileId, String, Int, Int)
workspaceCallPrepare ws f l c
  | not (validPos l c) = Nothing
  | otherwise = case Map.lookup f (wsFiles ws) of
      Nothing -> Nothing
      Just srv -> case stabCursor (srvIndex srv) f l c of
        Nothing -> Nothing
        Just n -> case Map.lookup (symBinder srv n) (wsDefFile ws) of
          Nothing -> Nothing
          Just df -> case Map.lookup df (wsFiles ws) of
            Nothing -> Nothing
            Just dsrv -> case sortedDefStarts (srvIndex dsrv) (nodeSym n) of
              ((gf, sl, sc) : _rest) -> Just (gf, symBinder srv n, sl, sc)
              [] -> Nothing

-- | Definition start of a home binder in its defining file, or
-- 'Nothing' for binders with no home definition. See Note [Slice 11
-- workspace symbol search, document symbols and call hierarchy].
homeDefStart :: Workspace -> String -> Maybe (FileId, Int, Int)
homeDefStart ws b = case Map.lookup b (wsDefFile ws) of
  Nothing -> Nothing
  Just df -> case Map.lookup df (wsFiles ws) of
    Nothing -> Nothing
    Just dsrv -> case sortedDefStarts (srvIndex dsrv)
                                    (mkSym (docName (srvDoc dsrv)) b) of
      ((gf, sl, sc) : _rest) -> Just (gf, sl, sc)
      [] -> Nothing

-- | Every binder in one server calling the target: intra-module
-- call edges plus linked cross-module use sites. See Note [Slice 11
-- workspace symbol search, document symbols and call hierarchy].
callersIn :: ServerState -> String -> [String]
callersIn srv b =
  [c | (c, callees) <- Map.toList (wCalls (srvWorld srv)), b `elem` callees]
  ++ [c | (c, callees) <- Map.toList (srvXCalls srv), b `elem` callees]

-- | Every binder one target calls: intra-module call edges plus
-- linked cross-module use sites. See Note [Slice 11 workspace symbol
-- search, document symbols and call hierarchy].
calleesOf :: ServerState -> String -> [String]
calleesOf srv b =
  Map.findWithDefault [] b (wCalls (srvWorld srv))
  ++ Map.findWithDefault [] b (srvXCalls srv)

-- | Incoming calls across home modules: @(defining file, caller,
-- line, col)@ for every home binder calling the target, sorted by
-- @(file, binder)@. See Note [Slice 11 workspace symbol search,
-- document symbols and call hierarchy].
workspaceCallIncoming :: Workspace -> String -> [(FileId, String, Int, Int)]
workspaceCallIncoming ws b =
  dedupSorted (sort [(gf, c, sl, sc)
            | (_g, srv) <- Map.toList (wsFiles ws)
            , c <- callersIn srv b
            , Just (gf, sl, sc) <- [homeDefStart ws c]])

-- | Outgoing calls across home modules: @(defining file, callee,
-- line, col)@ for every home binder the target calls, sorted by
-- @(file, binder)@. See Note [Slice 11 workspace symbol search,
-- document symbols and call hierarchy].
workspaceCallOutgoing :: Workspace -> String -> [(FileId, String, Int, Int)]
workspaceCallOutgoing ws b = case Map.lookup b (wsDefFile ws) of
  Nothing -> []
  Just df -> case Map.lookup df (wsFiles ws) of
    Nothing -> []
    Just dsrv ->
      dedupSorted (sort [(gf, c, sl, sc)
                | c <- calleesOf dsrv b
                , Just (gf, sl, sc) <- [homeDefStart ws c]])

-- Note [Slice 12 cross-module hover, signature help and shadow evaluation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'workspaceHoverAt' answers @textDocument/hover@ across home modules:
-- the cursor resolves in the owning file's shard index and the binder
-- directory ('wsDefFile') routes to the defining file, exactly like
-- 'workspaceDefinition', so a qualified @Mod.name@ use site hovers
-- the defining module's declaration; the rendered facts reuse the
-- single-file Stage-A-then-Stage-B upgrade, cut to
-- 'SidecarShard.slice12MaxDetail' characters by
-- 'SidecarShard.truncateDetail' for byte-identical rendering. An
-- unknown file, an invalid position, a dead position and a binder
-- with no home definition refuse fail-closed with a @hover-@
-- -prefixed message (wired as @-32602@); a refused hover mutates
-- nothing. 'workspaceSignatureHelpAt' answers
-- @textDocument/signatureHelp@ over the same routing: the defining
-- signature (truncated the same way), the data-driven parameter count
-- from the Stage-A manifest arity ('factArity', never invented names)
-- and the active parameter @0@. The single-file JSON-RPC loop keeps
-- its Slice-1..11 surface and additionally serves
-- @textDocument/signatureHelp@ ('signatureHelpResp') with the same
-- refusal taxonomy; 'textDocument/hover' keeps its historical shape.
-- The @ghcd.type_at@ and @ghcd.eval_shadow@ MCP twins live in
-- 'GhcdMcpTools' ('mcpTypeAt', 'mcpEvalShadow') over really parsed
-- epochs (see 'GhcdSlice12Check').
--
-- See Note [Slice 12 cross-module hover, signature help and shadow
-- evaluation] at 'workspaceHoverAt', 'workspaceSignatureHelpAt',
-- 'signatureHelpResp' and 'singleSignatureHelp'.

-- | Cross-module hover across home modules: the truncated defining
-- facts for the cursor's symbol, routed through the binder directory
-- to the defining file. Unknown files, invalid positions, dead
-- positions and foreign binders refuse fail-closed. Pure query: the
-- workspace is never mutated. See Note [Slice 12 cross-module hover,
-- signature help and shadow evaluation].
workspaceHoverAt :: Workspace -> FileId -> Int -> Int
                 -> Either String String
workspaceHoverAt ws f l c = case Map.lookup f (wsFiles ws) of
  Nothing -> Left "hover-unknown-file: unknown file"
  Just srv
    | not (validPos l c) -> Left "hover-bad-position: invalid position"
    | otherwise -> case cursorNode srv f l c of
        Nothing -> Left "hover-no-symbol: no symbol at cursor"
        Just n -> case Map.lookup (symBinder srv n) (wsDefFile ws) of
          Nothing -> Left ("hover-foreign-symbol: symbol outside home modules: "
                           ++ symBinder srv n)
          Just df -> case Map.lookup df (wsFiles ws) of
            Nothing -> Left ("hover-foreign-symbol: symbol outside home modules: "
                             ++ symBinder srv n)
            Just dsrv -> case lookupDecl (srvWorld dsrv) (symBinder srv n) of
              Nothing -> Left "hover-no-symbol: no symbol at cursor"
              Just d -> Right (truncateDetail slice12MaxDetail (hoverFull dsrv d))
  where
    hoverFull :: ServerState -> Decl -> String
    hoverFull dsrv d = case hsSemOf (srvWorld dsrv) (declName d) of
      Nothing -> hoverStageA d
      Just h -> case Map.lookup h (srvStageB dsrv) of
        Nothing -> hoverStageA d
        Just p -> upgradeHover d p

-- | Cross-module signature help across home modules: @(binder,
-- truncated signature, parameter count)@ for the cursor's symbol,
-- routed exactly like 'workspaceHoverAt'. The parameter count is the
-- Stage-A measured manifest arity; the active parameter is always
-- @0@ (the call-site argument list is not parsed on this path).
-- Same fail-closed taxonomy with a @sighelp-@ prefix. Pure query.
-- See Note [Slice 12 cross-module hover, signature help and shadow
-- evaluation].
workspaceSignatureHelpAt :: Workspace -> FileId -> Int -> Int
                         -> Either String (String, String, Int)
workspaceSignatureHelpAt ws f l c = case Map.lookup f (wsFiles ws) of
  Nothing -> Left "sighelp-unknown-file: unknown file"
  Just srv
    | not (validPos l c) -> Left "sighelp-bad-position: invalid position"
    | otherwise -> case stabCursor (srvIndex srv) f l c of
        Nothing -> Left "sighelp-no-symbol: no symbol at cursor"
        Just n -> case Map.lookup (symBinder srv n) (wsDefFile ws) of
          Nothing -> Left ("sighelp-foreign-symbol: symbol outside home modules: "
                           ++ symBinder srv n)
          Just df -> case Map.lookup df (wsFiles ws) of
            Nothing -> Left ("sighelp-foreign-symbol: symbol outside home modules: "
                             ++ symBinder srv n)
            Just dsrv -> case lookupDecl (srvWorld dsrv) (symBinder srv n) of
              Nothing -> Left "sighelp-no-symbol: no symbol at cursor"
              Just d -> Right (declName d
                              , truncateDetail slice12MaxDetail
                                  (fromMaybe "inferred" (declSig d))
                              , factArity (stageA d))

-- | First definition starts of one binder in one server's index.
-- See Note [Slice 11 workspace symbol search, document symbols and
-- call hierarchy].
startsIn :: ServerState -> String -> [(Int, Int)]
startsIn srv b =
  [(sl, sc) | (_, sl, sc) <- sortedDefStarts (srvIndex srv)
                                            (mkSym (docName (srvDoc srv)) b)]

-- | Single-file document symbols: @(binder, kind, startLine,
-- startCol, endLine, endCol)@ sorted by @(startLine, startCol,
-- binder)@. See Note [Slice 11 workspace symbol search, document
-- symbols and call hierarchy].
singleDocumentSymbols :: ServerState -> [(String, Int, Int, Int, Int, Int)]
singleDocumentSymbols srv =
  let modName = docName (srvDoc srv)
      one b = case sortedDefSpans (srvIndex srv) (mkSym modName b) of
        [] -> Nothing
        spans@((_, s0) : _) ->
          let ends = [(spanEndLine s, spanEndCol s) | (_, s) <- spans]
              (el, ec) = foldr max (spanEndLine s0, spanEndCol s0) ends
          in Just (b, symKindOf srv b
                  , spanStartLine s0, spanStartCol s0, el, ec)
      rows = [r | b <- Map.keys (wDecls (srvWorld srv))
                , Just r <- [one b]]
  in sortBy (\(b1, _k1, s1, c1, _, _) (b2, _k2, s2, c2, _, _) ->
               compare (s1, c1, b1) (s2, c2, b2)) rows

-- | Single-file call-hierarchy prepare: @(binder, line, col)@ for the
-- cursor's symbol, or 'Nothing' for foreign files, invalid positions
-- and dead positions. See Note [Slice 11 workspace symbol search,
-- document symbols and call hierarchy].
singleCallPrepare :: ServerState -> FileId -> Int -> Int
                  -> Maybe (String, Int, Int)
singleCallPrepare srv file l c
  | file /= srvFile srv = Nothing
  | not (validPos l c) = Nothing
  | otherwise = case stabCursor (srvIndex srv) file l c of
      Nothing -> Nothing
      Just n -> case take 1 (startsIn srv (symBinder srv n)) of
        ((sl, sc) : _) -> Just (symBinder srv n, sl, sc)
        [] -> Nothing

-- | Single-file incoming calls: @(caller, line, col)@ for every
-- binder calling the target, sorted by binder. See Note [Slice 11
-- workspace symbol search, document symbols and call hierarchy].
singleCallIncoming :: ServerState -> String -> [(String, Int, Int)]
singleCallIncoming srv b =
  dedupSorted (sort [(c, sl, sc)
            | c <- callersIn srv b
            , (sl, sc) <- take 1 (startsIn srv c)])

-- | Single-file outgoing calls: @(callee, line, col)@ for every
-- binder the target calls, sorted by binder. See Note [Slice 11
-- workspace symbol search, document symbols and call hierarchy].
singleCallOutgoing :: ServerState -> String -> [(String, Int, Int)]
singleCallOutgoing srv b =
  dedupSorted (sort [(c, sl, sc)
            | c <- calleesOf srv b
            , (sl, sc) <- take 1 (startsIn srv c)])

-- ------------------------------------------------------------ JSON

-- Note [JSON-RPC parsing]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- 'JVal' is a total recursive-descent JSON value parser over 'String':
-- objects, arrays, strings (including @\"@, @\\@, @\/@, @\b@, @\f@,
-- @\n@, @\r@, @\t@ and @\uXXXX@ escapes with surrogate-pair combination;
-- lone surrogates and raw control characters are refused), numbers (the
-- lexeme is preserved as text for 'jInt'), and @true@\/@false@\/@null@.
-- Every entry point returns 'Maybe': corrupt, truncated, or
-- trailing-garbage input yields 'Nothing' -- never a partial-function
-- crash. 'handleJson' parses the whole message and answers 'Nothing'
-- with @-32700@ (parse error), a missing or non-string @method@ with
-- @-32600@, and an unknown @method@ with @-32601@. Field lookup reads
-- @params@ first and falls back to the top level (see 'scopeOf'), so
-- handlers stay total on absent fields via 'fromMaybe' defaults.
-- 'renderJson' is the matching total renderer; 'jsonEscape' keeps its
-- historical escaping for the hand-built response strings below.
--
-- See Note [JSON-RPC parsing] at 'handleJson', 'dispatch', 'parseJson'
-- and 'renderJson'.

-- | Total JSON values: numbers keep their source lexeme for 'jInt'.
data JVal
  = JNull
  | JBool !Bool
  | JNum !String
  | JStr !String
  | JArr ![JVal]
  | JObj ![(String, JVal)]
  deriving (Eq, Show)

-- Note [Bounded JSON-RPC parsing and session lifecycle]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Wire input is untrusted: 'handleJson' refuses a message longer
-- than 'maxLspMessageChars' before parsing, the parser refuses
-- container nesting deeper than 'maxJsonDepth' (a flat
-- @[[[[...]]]]@ probe otherwise grows the Haskell stack without
-- bound), and duplicate object keys refuse instead of letting
-- 'lookup' pick a winner a second reader may disagree on.
-- 'jInt' accepts only the strict integer lexeme (see
-- 'strictIntLexeme'): @1.5@, @01@ and out-of-'Int' magnitudes
-- refuse rather than truncating. Session lifecycle is likewise
-- fail-closed state, owned by the server: a second @initialize@
-- refuses @already initialized@, and after @shutdown@ every
-- method except @exit@ refuses @server shut down@ with the state
-- untouched (requests) or is dropped silently (notifications),
-- isolating one session's lifecycle from the next. Document
-- texts above 'maxDocChars' refuse in @didOpen@\/@didChange@
-- with the prior document intact.
--
-- See Note [Bounded JSON-RPC parsing and session lifecycle] at
-- 'handleJson', 'dispatch', 'parseJson', 'jInt' and 'openDoc'.

-- | Largest accepted JSON-RPC message, in chars (16 Mi chars).
maxLspMessageChars :: Int
maxLspMessageChars = 16777216

-- | Largest accepted document text in @didOpen@\/@didChange@,
-- in chars (8 Mi chars); larger texts refuse with the prior
-- document intact. See Note [Bounded JSON-RPC parsing and
-- session lifecycle].
maxDocChars :: Int
maxDocChars = 8388608

-- | Largest accepted container nesting depth in one message.
maxJsonDepth :: Int
maxJsonDepth = 128

-- | Parse a whole message; trailing garbage is a parse failure.
-- See Note [JSON-RPC parsing] and
-- Note [Bounded JSON-RPC parsing and session lifecycle].
parseJson :: String -> Maybe JVal
parseJson s = case parseValueD maxJsonDepth (dropWhile isSpace s) of
  Just (v, rest) | all isSpace rest -> Just v
  _uC5 -> Nothing

parseValueD :: Int -> String -> Maybe (JVal, String)
parseValueD depth s = case s of
  ('{' : cs) | depth > 0 -> case parseMembers depth cs of
    Just (fs, rest) -> Just (JObj fs, rest)
    Nothing -> Nothing
  ('[' : cs) | depth > 0 -> case parseElems depth cs of
    Just (vs, rest) -> Just (JArr vs, rest)
    Nothing -> Nothing
  ('"' : _) -> parseStrVal s
  ('t' : _) -> parseLit "true" (JBool True) s
  ('f' : _) -> parseLit "false" (JBool False) s
  ('n' : _) -> parseLit "null" JNull s
  ('-' : _) -> parseNum s
  (c : _) | isDigit c -> parseNum s
  _uC6 -> Nothing

-- | Fixed literals demand a value delimiter (end of input, whitespace,
-- @,@, @]@, @}@ or @:@) after the keyword, so @trueX@ is refused.
parseLit :: String -> JVal -> String -> Maybe (JVal, String)
parseLit lit v s = case splitAt (length lit) s of
  (pre, rest)
    | pre == lit && delimOk rest -> Just (v, rest)
    | otherwise -> Nothing
  where
    delimOk :: String -> Bool
    delimOk [] = True
    delimOk (d : _) =
      d == ',' || d == ']' || d == '}' || d == ':' || isSpace d

parseNum :: String -> Maybe (JVal, String)
parseNum ('-' : cs) = parseUnsigned "-" cs
parseNum s@(c : _) | isDigit c = parseUnsigned "" s
parseNum _ = Nothing

parseUnsigned :: String -> String -> Maybe (JVal, String)
parseUnsigned sign s1 =
  let (ip, r1) = span isDigit s1
  in if null ip
     then Nothing
     else case parseFrac r1 of
       Nothing -> Nothing
       Just (fp, r2) -> case parseExpo r2 of
         Nothing -> Nothing
         Just (ep, r3) -> Just (JNum (sign ++ ip ++ fp ++ ep), r3)
  where
    parseFrac :: String -> Maybe (String, String)
    parseFrac ('.' : cs) =
      let (ds, r) = span isDigit cs
      in if null ds then Nothing else Just ('.' : ds, r)
    parseFrac r = Just ("", r)
    parseExpo :: String -> Maybe (String, String)
    parseExpo (e : cs) | e == 'e' || e == 'E' =
      let (sg, ds0) = case cs of
            ('+' : t) -> ("+", t)
            ('-' : t) -> ("-", t)
            _uC7 -> ("", cs)
          (ds, r) = span isDigit ds0
      in if null ds then Nothing else Just (e : sg ++ ds, r)
    parseExpo r = Just ("", r)

parseStrVal :: String -> Maybe (JVal, String)
parseStrVal ('"' : cs) = case parseChars cs of
  Just (ch, rest) -> Just (JStr ch, rest)
  Nothing -> Nothing
parseStrVal _ = Nothing

-- | String body accumulator: characters are consed reversed and fixed up
-- once at the closing quote. Raw control characters are refused.
parseChars :: String -> Maybe (String, String)
parseChars = go []
  where
    go :: String -> String -> Maybe (String, String)
    go _ [] = Nothing
    go acc ('"' : cs) = Just (reverse acc, cs)
    go acc ('\\' : cs) = case parseEscape cs of
      Just (c, rest) -> go (c : acc) rest
      Nothing -> Nothing
    go acc (c : cs)
      | ord c < 0x20 = Nothing
      | otherwise = go (c : acc) cs

parseEscape :: String -> Maybe (Char, String)
parseEscape [] = Nothing
parseEscape ('"' : cs) = Just ('"', cs)
parseEscape ('\\' : cs) = Just ('\\', cs)
parseEscape ('/' : cs) = Just ('/', cs)
parseEscape ('b' : cs) = Just ('\b', cs)
parseEscape ('f' : cs) = Just ('\f', cs)
parseEscape ('n' : cs) = Just ('\n', cs)
parseEscape ('r' : cs) = Just ('\r', cs)
parseEscape ('t' : cs) = Just ('\t', cs)
parseEscape ('u' : cs) = parseUnicode cs
parseEscape _ = Nothing

-- | @\uXXXX@ escapes with surrogate-pair combination. Lone surrogates
-- are refused; every accepted code point is a valid 'Char'.
parseUnicode :: String -> Maybe (Char, String)
parseUnicode s = case splitHex 4 s of
  Just (w, rest)
    | w >= 0xD800 && w <= 0xDBFF -> case rest of
        ('\\' : 'u' : cs) -> case splitHex 4 cs of
          Just (w2, rest2) | w2 >= 0xDC00 && w2 <= 0xDFFF ->
            Just (chr (0x10000 + (w - 0xD800) * 0x400 + (w2 - 0xDC00)), rest2)
          _uC8 -> Nothing
        _uC9 -> Nothing
    | w >= 0xDC00 && w <= 0xDFFF -> Nothing
    | otherwise -> Just (chr w, rest)
  _uC10 -> Nothing

-- | Exactly @n@ hex digits; anything else is a parse failure.
splitHex :: Int -> String -> Maybe (Int, String)
splitHex 0 s = Just (0, s)
splitHex n (c : cs) = case hexVal c of
  Just d -> case splitHex (n - 1) cs of
    Just (v, rest) -> Just (d * 16 ^ (n - 1) + v, rest)
    Nothing -> Nothing
  Nothing -> Nothing
splitHex _ [] = Nothing

hexVal :: Char -> Maybe Int
hexVal c
  | isDigit c = Just (ord c - ord '0')
  | c >= 'a' && c <= 'f' = Just (ord c - ord 'a' + 10)
  | c >= 'A' && c <= 'F' = Just (ord c - ord 'A' + 10)
  | otherwise = Nothing

-- | Object members at one nesting level: child values parse with
-- @depth - 1@, and a key repeated later in the same object refuses
-- the whole message (duplicate keys are malformed, never a
-- first-wins or last-wins coin flip). See
-- Note [Bounded JSON-RPC parsing and session lifecycle].
parseMembers :: Int -> String -> Maybe ([(String, JVal)], String)
parseMembers depth s0 = case dropWhile isSpace s0 of
  ('}' : cs) -> Just ([], cs)
  s1 -> case parseStrVal s1 of
    Just (JStr k, r1) -> case dropWhile isSpace r1 of
      (':' : r2) -> case parseValueD (depth - 1) (dropWhile isSpace r2) of
        Just (v, r3) -> case dropWhile isSpace r3 of
          (',' : r4) -> case parseMembers depth r4 of
            Just (fs, r5)
              | k `elem` map fst fs -> Nothing
              | otherwise -> Just ((k, v) : fs, r5)
            Nothing -> Nothing
          ('}' : r4) -> Just ([(k, v)], r4)
          _uC11 -> Nothing
        Nothing -> Nothing
      _uC12 -> Nothing
    _uC13 -> Nothing

parseElems :: Int -> String -> Maybe ([JVal], String)
parseElems depth s0 = case dropWhile isSpace s0 of
  (']' : cs) -> Just ([], cs)
  s1 -> case parseValueD (depth - 1) s1 of
    Just (v, r1) -> case dropWhile isSpace r1 of
      (',' : r2) -> case parseElems depth r2 of
        Just (vs, r3) -> Just (v : vs, r3)
        Nothing -> Nothing
      (']' : r2) -> Just ([v], r2)
      _uC14 -> Nothing
    Nothing -> Nothing

-- | Total renderer matching the parser above.
-- See Note [JSON-RPC parsing]; control characters escape as @\u00XX@.
renderJson :: JVal -> String
renderJson JNull = "null"
renderJson (JBool True) = "true"
renderJson (JBool False) = "false"
renderJson (JNum s) = s
renderJson (JStr s) = renderStr s
renderJson (JArr vs) = "[" ++ intercalate "," (map renderJson vs) ++ "]"
renderJson (JObj fs) =
  "{" ++ intercalate "," [renderStr k ++ ":" ++ renderJson v | (k, v) <- fs]
  ++ "}"

renderStr :: String -> String
renderStr s = '"' : go s
  where
    go [] = "\""
    go (c : cs) = renderChar c ++ go cs

renderChar :: Char -> String
renderChar '"' = "\\\""
renderChar '\\' = "\\\\"
renderChar '\n' = "\\n"
renderChar '\r' = "\\r"
renderChar '\t' = "\\t"
renderChar '\b' = "\\b"
renderChar '\f' = "\\f"
renderChar c
  | ord c < 0x20 = "\\u" ++ hex4 (ord c)
  | otherwise = [c]

hex4 :: Int -> String
hex4 w =
  [ hexDig ((w `div` 4096) `mod` 16)
  , hexDig ((w `div` 256) `mod` 16)
  , hexDig ((w `div` 16) `mod` 16)
  , hexDig (w `mod` 16)
  ]

hexDig :: Int -> Char
hexDig d
  | d >= 0 && d <= 9 = chr (ord '0' + d)
  | d >= 10 && d <= 15 = chr (ord 'a' + d - 10)
  | otherwise = '0'

jField :: JVal -> String -> Maybe JVal
jField (JObj fs) k = lookup k fs
jField _ _ = Nothing

jStr :: JVal -> Maybe String
jStr (JStr s) = Just s
jStr _ = Nothing

jInt :: JVal -> Maybe Int
jInt (JNum s) = strictIntLexeme s
jInt _ = Nothing

-- | Strict integer lexeme for 'jInt': an optional @-@ followed by
-- @0@ or a non-zero digit and further digits, within the 'Int'
-- range. Fractions (@1.5@), exponents (@1e3@), leading zeros
-- (@01@) and out-of-range magnitudes refuse instead of
-- truncating through 'reads'. Total. See
-- Note [Bounded JSON-RPC parsing and session lifecycle].
strictIntLexeme :: String -> Maybe Int
strictIntLexeme s0 =
  let neg = case s0 of
        ('-' : _r) -> True
        _uNeg -> False
      ds = case s0 of
        ('-' : r) -> r
        _uDs -> s0
      lim = if neg
            then negate (toInteger (minBound :: Int))
            else toInteger (maxBound :: Int)
      mag = foldl (\a c -> a * 10 + toInteger (ord c - ord '0')) 0 ds
            :: Integer
  in if validNatLexeme ds && mag <= lim
     then Just (fromInteger (if neg then negate mag else mag))
     else Nothing

-- | @0@ or a non-zero-leading digit run; nothing else.
validNatLexeme :: String -> Bool
validNatLexeme [] = False
validNatLexeme ('0' : ds) = null ds
validNatLexeme (c : ds) = isDigit c && all isDigit ds

-- | Handler scope: @params@ when present, else the top level, so field
-- reads stay total on either framing.
scopeOf :: JVal -> JVal
scopeOf v = case jField v "params" of
  Just p@(JObj _) -> p
  _uC16 -> v

optInt :: JVal -> String -> Maybe Int
optInt v k = case jField (scopeOf v) k of
  Just x -> jInt x
  Nothing -> Nothing

optStr :: JVal -> String -> Maybe String
optStr v k = case jField (scopeOf v) k of
  Just x -> jStr x
  Nothing -> Nothing

reqId :: JVal -> Int
reqId v = case jField v "id" of
  Just x -> fromMaybe 0 (jInt x)
  Nothing -> 0

jsonEscape :: String -> String
jsonEscape = concatMap esc
  where
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc '\t' = "\\t"
    esc c = [c]

respOk :: Int -> String -> String
respOk i body =
  "{\"jsonrpc\":\"2.0\",\"id\":" ++ show i ++ ",\"result\":" ++ body ++ "}"

respErr :: Int -> Int -> String -> String
respErr i code msg =
  "{\"jsonrpc\":\"2.0\",\"id\":" ++ show i
  ++ ",\"error\":{\"code\":" ++ show code
  ++ ",\"message\":\"" ++ jsonEscape msg ++ "\"}}"

notif :: String -> String -> String
notif method body =
  "{\"jsonrpc\":\"2.0\",\"method\":\"" ++ method
  ++ "\",\"params\":" ++ body ++ "}"

-- ------------------------------------------------------------ handler

-- | Handle one JSON-RPC message. Returns the new state plus outgoing
-- messages (a result, or a @publishDiagnostics@ notification for edits).
-- See Note [JSON-RPC parsing].
handleJson :: ServerState -> String -> (ServerState, [String])
handleJson srv msg
  | length msg > maxLspMessageChars =
      (srv, [respErr 0 (-32700) "parse error"])
  | otherwise = case parseJson msg of
      Nothing -> (srv, [respErr 0 (-32700) "parse error"])
      Just v -> case jField v "method" of
        Just m -> case jStr m of
          Just name -> dispatch srv name v
          Nothing -> (srv, [respErr (reqId v) (-32600) "missing method"])
        Nothing -> (srv, [respErr (reqId v) (-32600) "missing method"])

-- | Session predicate for the stdio framing loop: @True@ exactly for
-- the @exit@ notification, after which the server terminates the
-- process. 'parseJson' is total, so probing arbitrary bytes is safe.
-- See Note [JSON-RPC parsing].
isExitRequest :: String -> Bool
isExitRequest s = case parseJson s of
  Just v -> jField v "method" == Just (JStr "exit")
  Nothing -> False

-- Note [Stdio session methods]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The resident stdio loop speaks Content-Length-framed LSP 3.17, so the
-- handler also serves the session lifecycle: @initialized@ (a
-- notification, answered with nothing), @textDocument/didOpen@ (full
-- text install, in real @textDocument.text@ shape or the flat legacy
-- @text@ shape, followed by a @publishDiagnostics@ push),
-- @textDocument/didChange@ (legacy flat @startLine@\/@endLine@\/@text@
-- span edits, or a full-document @contentChanges@ @[{text}]@ replace),
-- @shutdown@ (acked with a @null@ result) and @exit@ (a notification
-- answered with nothing; the framing loop observes 'isExitRequest' and
-- terminates the process).
--
-- See Note [Stdio session methods] at 'dispatch', 'openDoc',
-- 'didChange' and 'isExitRequest'.

-- | Lifecycle gate (See Note [Bounded JSON-RPC parsing and
-- session lifecycle]): a second @initialize@ refuses, and after
-- @shutdown@ only @exit@ proceeds -- requests refuse @-32600@
-- and notifications drop silently, both with the state untouched.
-- Everything else reaches 'dispatchLive'.
dispatch :: ServerState -> String -> JVal -> (ServerState, [String])
dispatch srv m msg
  | srvShutdown srv && m /= "exit" =
      if isJust (jField msg "id")
      then (srv, [respErr (reqId msg) (-32600) "server shut down"])
      else (srv, [])
  | m == "initialize" && srvInitialized srv =
      (srv, [respErr (reqId msg) (-32600) "already initialized"])
  | otherwise = dispatchLive srv m msg

-- See Note [JSON-RPC parsing]. See Note [Stdio session methods].
dispatchLive :: ServerState -> String -> JVal -> (ServerState, [String])
dispatchLive srv m msg = case m of
  "initialize" -> (srv { srvInitialized = True }, [respOk rid caps])
    where
      rid = reqId msg
      caps = "{\"capabilities\":{\"hover\":true,\"signatureHelp\":true,\"completion\":true,"
             ++ "\"definition\":true,\"typeDefinition\":true,"
             ++ "\"implementation\":true,\"references\":true,"
             ++ "\"rename\":true,\"inlayHint\":true,\"codeAction\":true,"
             ++ "\"codeLens\":true,\"diagnostic\":true,\"workspaceFolders\":true,"
             ++ "\"foldingRange\":true,\"selectionRange\":true,"
             ++ "\"linkedEditingRange\":true,\"workspaceDiagnostic\":true,"
             ++ "\"workspaceSymbol\":true,\"documentSymbol\":true,"
             ++ "\"callHierarchy\":true,\"documentFormatting\":true,"
             ++ "\"semanticTokens\":{\"legend\":{\"tokenTypes\":"
             ++ "[\"keyword\",\"variable\",\"operator\",\"string\","
             ++ "\"macro\",\"comment\"],\"tokenModifiers\":"
             ++ "[\"declaration\"]},\"full\":true,\"delta\":true}}}"
  "initialized" -> (srv, [])
  "textDocument/didOpen" -> openDoc srv msg
  "textDocument/didChange" -> didChange srv msg
  "shutdown" -> (srv { srvShutdown = True }, [respOk (reqId msg) "null"])
  "exit" -> (srv, [])
  "textDocument/diagnostic" -> (srv, [pullDiagResp srv msg])
  "textDocument/hover" -> (srv, [hoverJson srv msg])
  "textDocument/signatureHelp" -> (srv, [signatureHelpResp srv msg])
  "textDocument/completion" -> (srv, [respOk rid (completionJson srv msg)])
    where rid = reqId msg
  "textDocument/definition" -> (srv, [defResp srv msg])
  "textDocument/typeDefinition" -> (srv, [defResp srv msg])
  "textDocument/implementation" -> (srv, [defResp srv msg])
  "textDocument/references" -> (srv, [respOk rid (locJson (refsAt srv msg))])
    where rid = reqId msg
  "textDocument/documentHighlight" -> (srv, [highlightResp srv msg])
  "textDocument/prepareRename" -> (srv, [prepareRenameResp srv msg])
  "textDocument/rename" -> (srv, [renameResp srv msg])
  "textDocument/inlayHint" -> (srv, [inlayResp srv msg])
  "textDocument/codeAction" -> (srv, [respOk rid (actionsJson srv msg)])
    where rid = reqId msg
  "textDocument/foldingRange" -> (srv, [foldingResp srv msg])
  "textDocument/selectionRange" -> (srv, [selectionResp srv msg])
  "textDocument/linkedEditingRange" -> (srv, [linkedResp srv msg])
  "workspace/diagnostic" -> (srv, [workspaceDiagnosticResp srv msg])
  "workspace/didChangeWatchedFiles" -> watchedResp srv msg
  "workspace/workspaceFolders" ->
    (srv, [respOk (reqId msg) (foldersJson srv)])
  "workspace/didChangeWorkspaceFolders" -> foldersChangeResp srv msg
  "textDocument/incrementalEdit" -> incrementalEditResp srv msg
  "textDocument/codeLens" -> (srv, [respOk (reqId msg) (lensJson srv)])
  "textDocument/formatting" -> (srv, [formattingResp srv msg])
  "textDocument/semanticTokens/full" ->
    (srv, [respOk (reqId msg) (tokensJson srv Nothing)])
  "textDocument/semanticTokens/full/delta" ->
    (srv, [respOk (reqId msg) (tokensJson srv prev)])
    where prev = optStr msg "previousResultId"
  "workspace/symbol" -> (srv, [symbolResp srv msg])
  "textDocument/documentSymbol" ->
    (srv, [respOk (reqId msg) (documentSymbolResp srv)])
  "callHierarchy/prepare" -> (srv, [callPrepareResp srv msg])
  "callHierarchy/incomingCalls" -> (srv, [callIncomingResp srv msg])
  "callHierarchy/outgoingCalls" -> (srv, [callOutgoingResp srv msg])
  _uC17 -> (srv, [respErr (reqId msg) (-32601) ("unknown method " ++ m)])

diagJson :: (Int, String) -> String
diagJson (l, d) =
  "{\"line\":" ++ show l ++ ",\"message\":\"" ++ jsonEscape d ++ "\"}"

-- | Document text of an open/change notification: the real LSP
-- @textDocument.text@ shape first, then the flat legacy @text@ shape
-- (both via 'scopeOf', so @params@-wrapped and top-level forms work).
-- See Note [Stdio session methods].
docTextOf :: JVal -> Maybe String
docTextOf v = case jField (scopeOf v) "textDocument" of
  Just (JObj fs) -> case lookup "text" fs of
    Just t -> case jStr t of
      Just s -> Just s
      Nothing -> optStr v "text"
    Nothing -> optStr v "text"
  _noDoc -> optStr v "text"

-- | Full-document replacement text: @contentChanges@ holding one
-- @[{text}]@ item replaces the whole document (LSP full sync). 'Nothing'
-- when the notification carries a legacy span edit instead.
-- See Note [Stdio session methods].
-- | A @contentChanges@ array is present (even when its first item
-- carries no usable @text@): the span-edit fallback must not then
-- reinterpret the notification as an empty-text edit. See
-- Note [Bounded JSON-RPC parsing and session lifecycle].
hasContentChanges :: JVal -> Bool
hasContentChanges v = case jField (scopeOf v) "contentChanges" of
  Just (JArr _items) -> True
  _uNoChanges -> False

fullChangeText :: JVal -> Maybe String
fullChangeText v = case jField (scopeOf v) "contentChanges" of
  Just (JArr (JObj fs : _rest)) -> case lookup "text" fs of
    Just t -> jStr t
    Nothing -> Nothing
  _otherwise -> Nothing

-- | Minimal decl metadata synthesized from one opened document's
-- chunks: one decl per binder (signature unknown, body sliced from the
-- chunk lines, no fixities), so an opened file is navigable without a
-- build driver. Hover reports @inferred@ types; definition,
-- references and diagnostics resolve file-wide from the token index.
-- Directive chunks never become decls.
-- See Note [Stdio session methods].
declsOfDoc :: ModuleDoc -> [Decl]
declsOfDoc doc =
  [ Decl base Nothing SigComplete False body Nothing [] False False False
  | (base, body) <- Map.toList bodies ]
  where
    ls0 = docLines doc
    bodies = Map.fromListWith (\a b -> a ++ "\n" ++ b)
      [ (baseKeyOf c, unlines (slice (chunkStartLine c) (chunkEndLine c)))
      | c <- docChunks doc, not (take 1 (chunkKey c) == "#") ]
    slice s e = take (max 0 (hi - lo + 1)) (drop (lo - 1) ls0)
      where
        lo = max 1 s
        hi = min (length ls0) e

-- | Call edges inferred from one document's identifier tokens: every
-- own-chunk binder naming another declared binder. Feeds the
-- single-file server's world so @callHierarchy/incomingCalls@ and
-- @callHierarchy/outgoingCalls@ answer over opened files without a
-- build driver; cross-module edges come from workspace linking
-- ('linkState') instead. See Note [Slice 11 workspace symbol search,
-- document symbols and call hierarchy].
docEdges :: ModuleDoc -> [String] -> [(String, String)]
docEdges doc binders =
  orderedNub [(b, w)
      | c <- docChunks doc, take 1 (chunkKey c) /= "#"
      , let b = baseKeyOf c, b `Set.member` vocab
      , t <- chunkToks c
      , Just w <- [identOf t], w `Set.member` vocab, w /= b]
  where
    -- Vocabulary set built once per call, not scanned per token
    -- (See Note [B3 GHCD LSP MCP Perf]).
    vocab = Set.fromList binders
    identOf :: Tok -> Maybe String
    identOf t = case tokKind t of
      TkIdent w -> Just w
      _other -> Nothing

-- | @didOpen@: install the full document text and push
-- @publishDiagnostics@, acking when the notification carries an id.
-- See Note [Stdio session methods].
-- | Oversized document text refuses fail-closed with the prior
-- state untouched. See Note [Bounded JSON-RPC parsing and
-- session lifecycle].
docTooLargeRefusal :: ServerState -> JVal -> String
                     -> Maybe (ServerState, [String])
docTooLargeRefusal srv msg txt
  | length txt > maxDocChars =
      Just (srv, [respErr (reqId msg) (-32602)
                    ("invalid params: document too large (max "
                     ++ show maxDocChars ++ " chars)")])
  | otherwise = Nothing

openDoc :: ServerState -> JVal -> (ServerState, [String])
openDoc srv msg = case docVersionOf msg of
  Left why ->
    (srv, [respErr (reqId msg) (-32602) ("version-bad-header: " ++ why)])
  Right _version -> case docTextOf msg of
    Nothing ->
      (srv, [respErr (reqId msg) (-32602)
                    "invalid params: missing document text"])
    Just txt -> case docTooLargeRefusal srv msg txt of
      Just refusal -> refusal
      Nothing -> openDocWith srv msg txt

-- | @didOpen@ body once the text is present and within budget.
-- See Note [Bounded JSON-RPC parsing and session lifecycle].
openDocWith :: ServerState -> JVal -> String -> (ServerState, [String])
openDocWith srv msg txt =
    let f = srvFile srv
        doc0 = chunkModule [] txt
        decls0 = declsOfDoc doc0
        world0 = buildWorld decls0
                   (docEdges doc0 [declName d | d <- decls0]) []
        srv' = ServerState doc0 world0 (buildIndex f doc0 world0) Map.empty 0
                           (diagsOf doc0) f (symNamesOf (docName doc0) world0)
                           (lineRangesOf doc0) Set.empty Map.empty (srvFolders srv)
                           (srvInitialized srv) (srvShutdown srv)
        body = "{\"uri\":\"file://1\",\"diagnostics\":["
               ++ intercalate "," (map diagJson (srvDiags srv')) ++ "]}"
        ack = case jField msg "id" of
                Just v -> case jInt v of
                  Just i -> [respOk i "{\"opened\":true}"]
                  Nothing -> []
                Nothing -> []
    in (srv', notif "textDocument/publishDiagnostics" body : ack)

-- | @didChange@: bounded CST repair + Wave-2 cone recheck + push
-- @publishDiagnostics@. Nothing touches the disk.
-- See Note [Stdio session methods].
didChange :: ServerState -> JVal -> (ServerState, [String])
didChange srv msg = case docVersionOf msg of
  Left why ->
    (srv, [respErr (reqId msg) (-32602) ("version-bad-header: " ++ why)])
  Right _version ->
    case fullChangeText msg of
      Just txt -> case docTooLargeRefusal srv msg txt of
        Just refusal -> refusal
        Nothing ->
          let old = srvDoc srv
              n = length (docLines old)
              (doc', _stats) = applyEdit old 1 (n + 1) (lines txt)
              srv' = refreshWorld old (srv { srvDoc = doc' })
          in (srv', pushAndAck srv' msg)
      Nothing
        | hasContentChanges msg ->
            (srv, [respErr (reqId msg) (-32602)
                          "invalid params: malformed contentChanges"])
      Nothing ->
        let mSl = optInt msg "startLine"
            mEl = optInt msg "endLine"
            mSc = optInt msg "startCol"
            mEc = optInt msg "endCol"
            sl = fromMaybe 1 mSl
            el = fromMaybe 1 mEl
            sc = fromMaybe 0 mSc
            ec = fromMaybe 0 mEc
            txt = fromMaybe "" (optStr msg "text")
            malformed = spanFieldBad msg "startLine"
                     || spanFieldBad msg "endLine"
                     || spanFieldBad msg "startCol"
                     || spanFieldBad msg "endCol"
            explicit = mSl /= Nothing || mEl /= Nothing
                       || mSc /= Nothing || mEc /= Nothing
                       || malformed
        in if length txt > maxDocChars
           then (srv, [respErr (reqId msg) (-32602)
                                ("invalid params: document too large (max "
                                 ++ show maxDocChars ++ " chars)")])
           else if malformed || (explicit && not (validRange sl sc el ec))
           then (srv, [respErr (reqId msg) (-32602)
                                "edit-bad-range: invalid range"])
           else
             let (doc', _stats) = applyEdit (srvDoc srv) sl el (lines txt)
                 srv' = refreshWorld (srvDoc srv) (srv { srvDoc = doc' })
             in (srv', pushAndAck srv' msg)
  where
    pushAndAck srv' m =
      let body = "{\"uri\":\"file://1\",\"diagnostics\":["
                 ++ intercalate "," (map diagJson (srvDiags srv')) ++ "]}"
          ack = case jField m "id" of
                  Just v -> case jInt v of
                    Just i -> [respOk i "{\"applied\":true}"]
                    Nothing -> []
                  Nothing -> []
      in notif "textDocument/publishDiagnostics" body : ack

hoverJson :: ServerState -> JVal -> String
hoverJson srv msg = case requestPos msg of
  Left why -> respErr (reqId msg) (-32602) ("invalid params: " ++ why)
  Right (file, l, c) ->
    let rid = reqId msg
    in case stabCursor (srvIndex srv) file l c of
       Nothing -> case cstHoverAt srv l c of
         Just txt -> respOk rid ("{\"contents\":\"" ++ jsonEscape txt ++ "\"}")
         Nothing -> respOk rid "null"
       Just n ->
         let base = nodeType n ++ "  [" ++ hoverFacts n ++ "]"
             full = case lookupDecl (srvWorld srv) (symBinder srv n) of
                      Nothing -> base
                      Just d -> case hsSemOf (srvWorld srv) (declName d) of
                        Nothing -> base
                        Just h -> case Map.lookup h (srvStageB srv) of
                          Nothing -> base
                          Just p -> upgradeHover d p
         in respOk rid ("{\"contents\":\"" ++ jsonEscape full ++ "\"}")
  where
    hoverFacts n = show (nodeFacts n)

-- | Binder name for a cursor node via the precomputed directory: one
-- 'Map' probe instead of a per-hover fold over the declaration map
-- (@""@ for unknown symbols, as before).
-- See Note [Hover lookup indexes].
symBinder :: ServerState -> AstNode -> String
symBinder srv n = Map.findWithDefault "" (nodeSym n) (srvSymNames srv)

-- See Note [Stdio request positions].
defResp :: ServerState -> JVal -> String
defResp srv msg = case requestPos msg of
  Left why -> respErr (reqId msg) (-32602) ("invalid params: " ++ why)
  Right (file, l, c) ->
    respOk (reqId msg) (locJson (singleDefinitionRanges srv file l c))

-- Note [Stdio request positions]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @hover@ and @definition@ (and @typeDefinition@, @implementation@)
-- read the cursor through 'requestPos'. Two shapes are accepted:
--
-- * LSP 3.17: @textDocument.uri@ (@file://N@) plus @position@
--   @{line, character}@ with a 0-based line; the internal index is
--   1-based, so the line is shifted by one.
-- * Legacy flat: @file@, 1-based @line@, @col@, each defaulting to the
--   historical value (1, 0, 0) when absent.
--
-- A field that is present but not a non-negative integer, a non-object
-- @position@, or an unparseable @uri@ is refused with @-32602@. It
-- used to default silently to line 0, which answered an empty
-- success for the standard LSP shape and for corrupt positions alike.
-- A well-formed position outside the document still fails closed with
-- an empty result.
--
-- See Note [Stdio request positions] at 'requestPos', 'defResp' and
-- 'hoverJson'.

-- | Cursor of a request as @(file, 1-based line, column)@, or the
-- reason it is malformed. See Note [Stdio request positions].
requestPos :: JVal -> Either String (FileId, Int, Int)
requestPos msg = do
  file <- reqFile
  case jField scope "position" of
    Just (JObj ps) -> do
      l <- natField "position.line" (lookup "line" ps)
      c <- natField "position.character" (lookup "character" ps)
      Right (file, l + 1, c)
    Just _ -> Left "position must be an object"
    Nothing -> do
      l <- fieldOr "line" 0
      c <- fieldOr "col" 0
      Right (file, l, c)
  where
    scope = scopeOf msg
    reqFile = case jField scope "textDocument" of
      Just (JObj ts) -> case lookup "uri" ts of
        Just (JStr u) -> maybe (Left "bad uri") Right (parseFileUri u)
        Just _ -> Left "uri must be a string"
        Nothing -> flatFile
      _noDoc -> flatFile
    flatFile = case jField scope "file" of
      Nothing -> Right 1
      Just x -> fmap fromIntegral (natField "file" (Just x))
    fieldOr k d = case jField scope k of
      Nothing -> Right d
      Just x -> natField k (Just x)

-- | A field must be a non-negative integer; absent or any other value
-- is refused. See Note [Stdio request positions].
natField :: String -> Maybe JVal -> Either String Int
natField k mv = case mv >>= jInt of
  Just n | n >= 0 -> Right n
  _otherwise -> Left (k ++ " must be a non-negative integer")

-- Note [INV-COMP-008 epoch fingerprints and strict version headers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008 binds every incremental diagnostic cache to the active
-- toolchain: 'pullResultIdWithToolchain' seals @(epoch, RTS
-- fingerprint, .pkg-cas fingerprint)@ through
-- 'IncrementalChecker.epochFingerprint' (OS SHA-256, see Note
-- [INV-COMP-008 epoch fingerprints] in IncrementalChecker) plus the
-- sorted snapshot, so an RTS or CAS rebuild deterministically misses
-- instead of re-serving a stale @unchanged@ answer;
-- 'isDiagCacheStaleFor' is the fail-closed predicate. LSP framing
-- headers are strict: 'docVersionOf' refuses a present-but-malformed
-- @textDocument.version@ (non-integer, fractional, or negative) with a
-- @-32602@ @version-bad-header@ instead of silently pinning a default,
-- and 'spanFieldBad' marks present-but-malformed @didChange@ span
-- fields so they refuse as @edit-bad-range@ rather than applying with
-- defaults. Position bodies stay strict through 'requestPos' (see Note
-- [Stdio request positions]).
--
-- See Note [INV-COMP-008 epoch fingerprints and strict version headers]
-- at 'strictNat', 'docVersionOf', 'spanFieldBad',
-- 'pullResultIdWithToolchain', 'diagCacheKeyOf' and
-- 'isDiagCacheStaleFor'.

-- | Strict non-negative integer lexeme: the whole input must parse as
-- one integer with no trailing fraction, exponent, or garbage.
-- Total. See Note [INV-COMP-008 epoch fingerprints and strict version
-- headers].
strictNat :: String -> Maybe Int
strictNat s = case reads s of
  [(n, "")] | n >= 0 -> Just n
  _otherwise -> Nothing

-- | Strict @textDocument.version@: absent carries 'Nothing' (the
-- historical flat shape); a present version must be a non-negative
-- integer lexeme. Anything else is malformed fail-closed.
-- See Note [INV-COMP-008 epoch fingerprints and strict version headers].
docVersionOf :: JVal -> Either String (Maybe Int)
docVersionOf v = case jField (scopeOf v) "textDocument" of
  Just (JObj fs) -> case lookup "version" fs of
    Nothing -> Right Nothing
    Just (JNum s) -> case strictNat s of
      Just n -> Right (Just n)
      Nothing -> Left "version must be a non-negative integer"
    Just _otherwise -> Left "version must be a non-negative integer"
  _otherwise -> Right Nothing

-- | 'True' exactly when a @didChange@ span field is present but not a
-- strict non-negative integer (string, fractional, negative, or
-- non-numeric): malformed headers must refuse, never apply defaults.
-- See Note [INV-COMP-008 epoch fingerprints and strict version headers].
spanFieldBad :: JVal -> String -> Bool
spanFieldBad v k = case jField (scopeOf v) k of
  Nothing -> False
  Just (JNum s) -> case strictNat s of
    Just _ -> False
    Nothing -> True
  Just _otherwise -> True

refsAt :: ServerState -> JVal -> [(Int, Int, Int, Int)]
refsAt srv msg =
  let file = fromIntegral (fromMaybe 1 (optInt msg "file"))
      l = fromMaybe 0 (optInt msg "line")
      c = fromMaybe 0 (optInt msg "col")
  in singleReferencesToggled srv file l c (refsIncludeDecl msg)

-- | @textDocument/references@ declaration toggle: top-level or
-- @context.includeDeclaration@, defaulting to included. See Note
-- [Slice 17 cross-module navigation with exact ranges].
refsIncludeDecl :: JVal -> Bool
refsIncludeDecl v = case optBool v "includeDeclaration" of
  Just b -> b
  Nothing -> case jField (scopeOf v) "context" of
    Just (JObj fs) -> case lookup "includeDeclaration" fs of
      Just (JBool b) -> b
      _otherwise -> True
    _otherwise -> True

optBool :: JVal -> String -> Maybe Bool
optBool v k = case jField (scopeOf v) k of
  Just (JBool b) -> Just b
  _otherwise -> Nothing

-- | @workspace/symbol@ result cap: @limit@ (or @cap@), defaulting to
-- 'slice17SymbolCap'. Non-positive values fail closed downstream.
-- See Note [Slice 17 cross-module navigation with exact ranges].
symbolLimitOf :: JVal -> Int
symbolLimitOf v = case optInt v "limit" of
  Just n -> n
  Nothing -> case optInt v "cap" of
    Just n -> n
    Nothing -> slice17SymbolCap

locJson :: [(Int, Int, Int, Int)] -> String
locJson locs =
  "{\"locations\":["
  ++ intercalate "," ["{\"line\":" ++ show l ++ ",\"col\":" ++ show c
                      ++ ",\"endLine\":" ++ show el ++ ",\"endCol\":" ++ show ec
                      ++ "}"
                     | (l, c, el, ec) <- locs] ++ "]}"

-- Note [Qualifier-driven auto-import]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'completionJson' never invents imports from binder-name spellings.
-- @additionalTextEdits@ appears only when the completion prefix contains
-- a @.@ (see 'qualifierOf'): the qualifier @Q@ (the prefix up to the
-- last @.@) yields exactly one edit @{"newText":"import Q\n"}@. A bare
-- prefix such as @"fo"@ completes in-scope names with signature detail
-- and no edits.
--
-- See Note [Qualifier-driven auto-import] at 'completionJson' and
-- 'qualifierOf'.

-- See Note [Qualifier-driven auto-import].
completionJson :: ServerState -> JVal -> String
completionJson srv msg =
  let prefix = fromMaybe "" (optStr msg "prefix")
      cstItems = cstCompletionItems srv ""
      names = map fst cstItems
      hits = [n | n <- names, prefix `isPrefixOf` n]
      item n =
        let detail = fromMaybe "inferred" (lookup n cstItems)
            edit = case qualifierOf prefix of
                     Just q -> ",\"additionalTextEdits\":[{\"newText\":\"import "
                               ++ jsonEscape q ++ "\\n\"}]"
                     Nothing -> ""
        in "{\"label\":\"" ++ jsonEscape n ++ "\",\"detail\":\""
           ++ jsonEscape detail ++ "\"" ++ edit ++ "}"
      -- A qualified prefix with no in-scope hit still offers the
      -- qualifier import exactly once: completing @Q.foo@ with no known
      -- @Q.foo@ proposes importing @Q@.
      items = case (qualifierOf prefix, hits) of
        (Just q, []) ->
          ["{\"label\":\"" ++ jsonEscape prefix ++ "\",\"detail\":\"import "
           ++ jsonEscape q ++ "\",\"additionalTextEdits\":[{\"newText\":\"import "
           ++ jsonEscape q ++ "\\n\"}]}"]
        _uC18 -> map item hits
  in "{\"items\":[" ++ intercalate "," items ++ "]}"

-- | Qualifier of a dotted completion prefix: the text up to the last
-- @.@, or 'Nothing' for a bare (import-free) prefix.
-- See Note [Qualifier-driven auto-import].
qualifierOf :: String -> Maybe String
qualifierOf prefix =
  case dropWhile (/= '.') (reverse prefix) of
    ('.' : rest) -> case reverse rest of
      "" -> Nothing
      q -> Just q
    _uC19 -> Nothing

-- | Single-file cursor validation for prepare/rename: the binder
-- and its definition start. A single file is home by construction,
-- so 'RefForeign' and 'RefBoot' never arise here (they are routed
-- through the 'Workspace' projections). See Note [Slice 10
-- cross-module rename and semantic tokens].
prepareSingle :: ServerState -> FileId -> Int -> Int
              -> Either RenameRefusal (String, (Int, Int))
prepareSingle srv file l c
  | file /= srvFile srv = Left RefUnknownFile
  | not (validPos l c) = Left RefBadPosition
  | otherwise = case cursorNode srv file l c of
      Nothing -> Left RefNoSymbol
      Just n ->
        let b = symBinder srv n
        in Right (b, defStart b n)
  where
    defStart :: String -> AstNode -> (Int, Int)
    defStart b n = case binderHeadingSpans srv b of
      ((sl, sc, _el, _ec) : _rest) -> (sl, sc)
      [] -> case sort [(spanStartLine s, spanStartCol s)
                       | s <- lookupDef (srvIndex srv) (nodeSym n)] of
        ((sl, sc) : _rest2) -> (sl, sc)
        [] -> (0, 0)

-- | Single-file rename plan: edit starts over the file's index, or
-- the structured refusal. Pure query. See Note [Slice 10
-- cross-module rename and semantic tokens].
renameSingle :: ServerState -> FileId -> Int -> Int -> String
             -> Either RenameRefusal [(Int, Int)]
renameSingle srv file l c newName = case prepareSingle srv file l c of
  Left r -> Left r
  Right (b, _pos)
    | '.' `elem` newName -> case newNameModule newName of
        Just m | not (isValidModuleId m) -> Left RefBadModule
        _otherwise -> Left RefForeign
    | isReservedRename newName -> Left RefReserved
    | newName /= b && newName `elem` homeBinders b -> Left RefCollision
    | otherwise -> Right
        [(spanStartLine s, binderSiteCol b s)
        | (_f, s) <- renameEditSites (srvIndex srv) (nodeSymOf b)]
  where
    homeBinders :: String -> [String]
    homeBinders b2 =
      [declName d | d <- Map.elems (wDecls (srvWorld srv))
                  , declName d /= b2]
    nodeSymOf :: String -> SymId
    nodeSymOf b2 = case stabCursor (srvIndex srv) file l c of
      Just n | symBinder srv n == b2 -> nodeSym n
      _uR2 -> mkSym (docName (srvDoc srv)) b2

-- | Structured refusal message: the stable code plus the offending
-- name where one applies. See Note [Slice 10 cross-module rename and
-- semantic tokens].
refusalMsg :: RenameRefusal -> Maybe String -> String
refusalMsg r mName = renameRefusalCode r ++ ": " ++ detail r
  where
    detail :: RenameRefusal -> String
    detail RefUnknownFile = "unknown file"
    detail RefBadPosition = "invalid position"
    detail RefNoSymbol = "no symbol at cursor"
    detail RefForeign = "target outside home modules" ++ withName
    detail RefBoot = "symbol owned by a boot module" ++ withName
    detail RefReserved = "reserved rename target" ++ withName
    detail RefCollision = "rename target already bound" ++ withName
    detail RefBadModule = "invalid module identifier" ++ withName
    withName :: String
    withName = case mName of
      Nothing -> ""
      Just s -> ": " ++ s

-- | @textDocument/prepareRename@: the placeholder range, or a
-- structured @-32602@ refusal. An explicit @generation@ pins the
-- edit epoch: a stale value refuses fail-closed (See Note [Slice 18
-- cross-module rename WorkspaceEdit, highlights and lenses]).
-- See Note [Slice 10 cross-module rename and semantic tokens].
prepareRenameResp :: ServerState -> JVal -> String
prepareRenameResp srv msg =
  let rid = reqId msg
      file = fromIntegral
        (fromMaybe (fromIntegral (srvFile srv)) (optInt msg "file"))
      l = fromMaybe 0 (optInt msg "line")
      c = fromMaybe 0 (optInt msg "col")
      known = optInt msg "generation"
  in case known of
       Just g -> case singlePrepareGen srv g file l c of
         Left err -> respErr rid (-32602) err
         Right (b, (dl, dc)) -> respOk rid (prepareBody b dl dc)
       Nothing -> case prepareSingle srv file l c of
         Left r -> respErr rid (-32602) (refusalMsg r Nothing)
         Right (b, (dl, dc)) -> respOk rid (prepareBody b dl dc)
  where
    prepareBody :: String -> Int -> Int -> String
    prepareBody b dl dc =
      "{\"range\":{\"startLine\":" ++ show dl
      ++ ",\"startCol\":" ++ show dc
      ++ ",\"endLine\":" ++ show dl
      ++ ",\"endCol\":" ++ show (dc + length b)
      ++ "},\"placeholder\":\"" ++ jsonEscape b ++ "\"}"

-- | @textDocument/rename@: the edit list, or a structured @-32602@
-- refusal with zero partial mutation. The success body keeps the
-- historical @{"edits":[...]}@ shape; the opt-in @workspaceEdit@
-- flag additionally serves the deterministic multi-module
-- @documentChanges@ 'WorkspaceEdit' (See Note [Slice 18 cross-module
-- rename WorkspaceEdit, highlights and lenses]), and an explicit
-- @generation@ pins the edit epoch (stale refuses fail-closed).
-- See Note [Slice 10 cross-module rename and semantic tokens].
renameResp :: ServerState -> JVal -> String
renameResp srv msg =
  let rid = reqId msg
      file = fromIntegral
        (fromMaybe (fromIntegral (srvFile srv)) (optInt msg "file"))
      l = fromMaybe 0 (optInt msg "line")
      c = fromMaybe 0 (optInt msg "col")
      newName = fromMaybe "renamed" (optStr msg "newName")
      known = optInt msg "generation"
  in case known of
       Just g -> case singleRenameGen srv g file l c newName of
         Left err -> respErr rid (-32602) err
         Right targets -> respOk rid (renameBody file l c newName targets)
       Nothing -> case renameSingle srv file l c newName of
         Left r -> respErr rid (-32602) (refusalMsg r (Just newName))
         Right targets -> respOk rid (renameBody file l c newName targets)
  where
    renameBody :: FileId -> Int -> Int -> String -> [(Int, Int)] -> String
    renameBody file l c newName targets =
      let edit (el, ec) = "{\"line\":" ++ show el ++ ",\"col\":" ++ show ec
                          ++ ",\"newText\":\"" ++ jsonEscape newName ++ "\"}"
          editsInner = intercalate "," (map edit targets)
          binder = case prepareSingle srv file l c of
            Right (b, _pos) -> b
            Left _refusal -> ""
          sitesF = [(file, el, ec) | (el, ec) <- targets]
      in if optBool msg "workspaceEdit" == Just True
         then "{\"edits\":[" ++ editsInner ++ "],\"documentChanges\":"
              ++ renameChangesArray sitesF binder newName ++ "}"
         else "{\"edits\":[" ++ editsInner ++ "]}"

-- | @textDocument/documentHighlight@: the cursor's defining spans
-- ('Write', @3@) plus every reference site ('Read', @2@), sorted, or
-- a structured @-32602@ refusal for a stale @generation@. Unknown
-- files, dead positions and invalid positions answer an empty
-- highlight list (fail closed, mirroring @references@). See Note
-- [Slice 18 cross-module rename WorkspaceEdit, highlights and
-- lenses].
highlightResp :: ServerState -> JVal -> String
highlightResp srv msg =
  let rid = reqId msg
      file = fromIntegral
        (fromMaybe (fromIntegral (srvFile srv)) (optInt msg "file"))
      l = fromMaybe 0 (optInt msg "line")
      c = fromMaybe 0 (optInt msg "col")
      known = optInt msg "generation"
  in case known of
       Just g | g /= wEpoch (srvWorld srv) ->
         respErr rid (-32602)
           ("stale generation " ++ show g
            ++ " (current " ++ show (wEpoch (srvWorld srv)) ++ ")")
       _otherwise ->
         let one (sl, sc, el, ec, k) =
               "{\"startLine\":" ++ show sl ++ ",\"startCol\":" ++ show sc
               ++ ",\"endLine\":" ++ show el ++ ",\"endCol\":" ++ show ec
               ++ ",\"kind\":" ++ show k ++ "}"
         in respOk rid ("{\"highlights\":["
                        ++ intercalate ","
                             (map one (singleHighlightsAt srv file l c))
                        ++ "]}")

-- | @workspace/symbol@: every binder containing the query substring,
-- or a structured @-32602@ refusal for a missing or empty query. See
-- Note [Slice 11 workspace symbol search, document symbols and call
-- hierarchy].
symbolResp :: ServerState -> JVal -> String
symbolResp srv msg =
  let rid = reqId msg
      lim = symbolLimitOf msg
  in case optStr msg "query" of
       Nothing -> respErr rid (-32602) "symbol-bad-query: workspace/symbol needs a query"
       Just q | null q -> respErr rid (-32602) "symbol-bad-query: workspace/symbol needs a non-empty query"
       Just _q | lim <= 0 -> respErr rid (-32602) "symbol-bad-query: workspace/symbol needs a positive limit"
       Just q ->
         let item (n, k, l, c, m) = "{\"name\":\"" ++ jsonEscape n
                              ++ "\",\"kind\":" ++ show k
                              ++ ",\"containerName\":\"" ++ jsonEscape m
                              ++ "\",\"line\":" ++ show l
                              ++ ",\"col\":" ++ show c ++ "}"
         in respOk rid ("{\"symbols\":["
                       ++ intercalate "," (map item (singleSymbolSearch srv q lim))
                       ++ "]}")

-- | @textDocument/documentSymbol@: every binder of the open file with
-- its kind and range. See Note [Slice 11 workspace symbol search,
-- document symbols and call hierarchy].
documentSymbolResp :: ServerState -> String
documentSymbolResp srv =
  let item (n, k, sl, sc, el, ec) =
        "{\"name\":\"" ++ jsonEscape n ++ "\",\"kind\":" ++ show k
        ++ ",\"line\":" ++ show sl ++ ",\"col\":" ++ show sc
        ++ ",\"endLine\":" ++ show el ++ ",\"endCol\":" ++ show ec ++ "}"
  in "{\"symbols\":["
     ++ intercalate "," (map item (singleDocumentSymbols srv)) ++ "]}"

-- | Resolve a call-hierarchy cursor to its binder, or the structured
-- refusal. See Note [Slice 11 workspace symbol search, document
-- symbols and call hierarchy].
resolveCallCursor :: ServerState -> FileId -> Int -> Int
                  -> Either String String
resolveCallCursor srv file l c
  | file /= srvFile srv = Left "symbol-unknown-file: unknown file"
  | not (validPos l c) = Left "symbol-bad-position: invalid position"
  | otherwise = case stabCursor (srvIndex srv) file l c of
      Nothing -> Left "symbol-no-symbol: no symbol at cursor"
      Just n -> Right (symBinder srv n)

-- | @callHierarchy/prepare@: the cursor's home item, or a structured
-- @-32602@ refusal. See Note [Slice 11 workspace symbol search,
-- document symbols and call hierarchy].
callPrepareResp :: ServerState -> JVal -> String
callPrepareResp srv msg =
  let rid = reqId msg
      file = fromIntegral
        (fromMaybe (fromIntegral (srvFile srv)) (optInt msg "file"))
      l = fromMaybe 0 (optInt msg "line")
      c = fromMaybe 0 (optInt msg "col")
  in case resolveCallCursor srv file l c of
       Left err -> respErr rid (-32602) err
       Right b -> case singleCallPrepare srv file l c of
         Nothing -> respErr rid (-32602) "symbol-no-symbol: no symbol at cursor"
         Just (_b2, sl, sc) ->
           respOk rid ("{\"items\":[{\"name\":\"" ++ jsonEscape b
                       ++ "\",\"line\":" ++ show sl
                       ++ ",\"col\":" ++ show sc ++ "}]}")

-- | Single-file signature help: @(binder, truncated signature,
-- parameter count)@ for the cursor's symbol, or the structured
-- refusal. The active parameter is always @0@. See Note [Slice 12
-- cross-module hover, signature help and shadow evaluation].
singleSignatureHelp :: ServerState -> FileId -> Int -> Int
                    -> Either String (String, String, Int)
singleSignatureHelp srv file l c
  | file /= srvFile srv = Left "sighelp-unknown-file: unknown file"
  | not (validPos l c) = Left "sighelp-bad-position: invalid position"
  | otherwise = case stabCursor (srvIndex srv) file l c of
      Nothing -> Left "sighelp-no-symbol: no symbol at cursor"
      Just n -> case lookupDecl (srvWorld srv) (symBinder srv n) of
        Nothing -> Left "sighelp-no-symbol: no symbol at cursor"
        Just d -> Right (symBinder srv n
                        , truncateDetail slice12MaxDetail
                            (fromMaybe "inferred" (declSig d))
                        , factArity (stageA d))

-- | @textDocument/signatureHelp@: the cursor's signature with its
-- parameter count and active parameter @0@, or a structured @-32602@
-- refusal. See Note [Slice 12 cross-module hover, signature help and
-- shadow evaluation].
signatureHelpResp :: ServerState -> JVal -> String
signatureHelpResp srv msg =
  let rid = reqId msg
      file = fromIntegral
        (fromMaybe (fromIntegral (srvFile srv)) (optInt msg "file"))
      l = fromMaybe 0 (optInt msg "line")
      c = fromMaybe 0 (optInt msg "col")
  in case singleSignatureHelp srv file l c of
       Left err -> respErr rid (-32602) err
       Right (b, sig, n) ->
         respOk rid ("{\"signatures\":[{\"label\":\"" ++ jsonEscape b
                     ++ "\",\"documentation\":\"" ++ jsonEscape sig
                     ++ "\",\"parameters\":" ++ show n
                     ++ "}],\"activeParameter\":0}")

-- | @callHierarchy/incomingCalls@: every home caller of the cursor's
-- symbol (possibly none), or a structured @-32602@ refusal. See Note
-- [Slice 11 workspace symbol search, document symbols and call
-- hierarchy].
callIncomingResp :: ServerState -> JVal -> String
callIncomingResp srv msg =
  let rid = reqId msg
      file = fromIntegral
        (fromMaybe (fromIntegral (srvFile srv)) (optInt msg "file"))
      l = fromMaybe 0 (optInt msg "line")
      c = fromMaybe 0 (optInt msg "col")
      item (n, sl, sc) = "{\"name\":\"" ++ jsonEscape n
                         ++ "\",\"line\":" ++ show sl
                         ++ ",\"col\":" ++ show sc ++ "}"
  in case resolveCallCursor srv file l c of
       Left err -> respErr rid (-32602) err
       Right b -> respOk rid ("{\"calls\":["
                              ++ intercalate ","
                                   (map item (singleCallIncoming srv b))
                              ++ "]}")

-- | @callHierarchy/outgoingCalls@: every home callee of the cursor's
-- symbol (possibly none), or a structured @-32602@ refusal. See Note
-- [Slice 11 workspace symbol search, document symbols and call
-- hierarchy].
callOutgoingResp :: ServerState -> JVal -> String
callOutgoingResp srv msg =
  let rid = reqId msg
      file = fromIntegral
        (fromMaybe (fromIntegral (srvFile srv)) (optInt msg "file"))
      l = fromMaybe 0 (optInt msg "line")
      c = fromMaybe 0 (optInt msg "col")
      item (n, sl, sc) = "{\"name\":\"" ++ jsonEscape n
                         ++ "\",\"line\":" ++ show sl
                         ++ ",\"col\":" ++ show sc ++ "}"
  in case resolveCallCursor srv file l c of
       Left err -> respErr rid (-32602) err
       Right b -> respOk rid ("{\"calls\":["
                              ++ intercalate ","
                                   (map item (singleCallOutgoing srv b))
                              ++ "]}")

-- | Type hints report the checked signature text when the declaration
-- carries one (@factType@ of 'stageA', which is the declared signature)
-- and @: inferred@ otherwise; every binder gains an @arity N@ hint
-- reporting its Stage-A manifest arity (including @0@: the arity is
-- measured data, not a threshold). No per-application hints are
-- fabricated. See Note [Slice 14 inlay hints and signature code actions].
inlayJson :: ServerState -> String
inlayJson srv =
  "{\"hints\":[" ++ intercalate "," (sigHints ++ arityHints) ++ "]}"
  where
    decls = Map.elems (wDecls (srvWorld srv))
    sigHints =
      ["{\"line\":" ++ show (declStartOf srv n)
       ++ ",\"label\":\": " ++ jsonEscape (factType (stageA d)) ++ "\"}"
      | d <- decls, let n = declName d]
    arityHints =
      ["{\"line\":" ++ show (declStartOf srv (declName d))
       ++ ",\"label\":\"arity "
       ++ show (factArity (stageA d)) ++ "\"}"
      | d <- decls]

-- | @textDocument/inlayHint@: the type and arity hints for the opened
-- document, optionally scoped to an explicit @startLine@\/@endLine@
-- window, or a structured @-32602@ refusal. An unknown @file@, or an
-- explicit window that is not a valid 1-based range, refuses
-- fail-closed; an absent window answers every hint (the historical
-- shape). See Note [Slice 14 inlay hints and signature code actions].
inlayResp :: ServerState -> JVal -> String
inlayResp srv msg =
  let rid = reqId msg
      file = fromIntegral
        (fromMaybe (fromIntegral (srvFile srv)) (optInt msg "file"))
  in if file /= srvFile srv
     then respErr rid (-32602) "inlay-unknown-file: unknown file"
     else case (optInt msg "startLine", optInt msg "endLine") of
       (Just sl, Just el)
         | validRange sl 0 el 0 -> respOk rid (inlayJsonIn srv sl el)
         | otherwise -> respErr rid (-32602) "inlay-bad-range: invalid range"
       -- No flat window: honor the LSP 3.17 @range@ object form, or
       -- answer every hint when no window is carried at all (the
       -- historical shape). See Note [Slice 21 pull diagnostics,
       -- range inlay and reversible code actions].
       (Nothing, Nothing) -> case inlayRangeOf msg of
         Nothing -> respOk rid (inlayJson srv)
         Just (Left err) -> respErr rid (-32602) err
         Just (Right (sl, el))
           | validRange sl 0 el 0 -> respOk rid (inlayJsonIn srv sl el)
           | otherwise -> respErr rid (-32602) "inlay-bad-range: invalid range"
       (_sl, _el) -> respErr rid (-32602) "inlay-bad-range: invalid range"

-- | Hints restricted to binders overlapping @[sl..el]@: the same labels
-- as 'inlayJson'. See Note [Slice 14 inlay hints and signature code
-- actions].
inlayJsonIn :: ServerState -> Int -> Int -> String
inlayJsonIn srv sl el =
  "{\"hints\":[" ++ intercalate "," (sigHints ++ arityHints) ++ "]}"
  where
    inWin n = case declRangeOf srv n of
      Just (s, e) -> s <= el && sl <= e
      Nothing -> False
    decls = [d | d <- Map.elems (wDecls (srvWorld srv)), inWin (declName d)]
    sigHints =
      ["{\"line\":" ++ show (declStartOf srv n)
       ++ ",\"label\":\": " ++ jsonEscape (factType (stageA d)) ++ "\"}"
      | d <- decls, let n = declName d]
    arityHints =
      ["{\"line\":" ++ show (declStartOf srv (declName d))
       ++ ",\"label\":\"arity "
       ++ show (factArity (stageA d)) ++ "\"}"
      | d <- decls]

-- Note [Data-driven strictness actions]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The strictness 'codeAction' is emitted only for a declaration covering
-- the requested line whose Stage-B 'LoweredPerfFacts' has 'perfRefusal'
-- @\/= Nothing@, looked up by the declaration's current 'HSem' in
-- 'srvStageB'. No syntactic heuristic (such as scanning a body for a
-- strictness keyword) is used: without Stage-B evidence no action is
-- offered. Hole-fill and missing-signature actions are unchanged.
--
-- See Note [Data-driven strictness actions] at 'actionsJson'.

-- See Note [Data-driven strictness actions].
--
-- Slice 14 additionally offers @remove unused import M@ for imports
-- provable dead from the parsed source alone: self-imports and exact
-- duplicate import lines (see 'deadImports'). Anything needing
-- cross-module knowledge stays with the workspace actions.
-- See Note [Slice 14 inlay hints and signature code actions].
actionsJson :: ServerState -> JVal -> String
actionsJson srv msg =
  "{\"actions\":[" ++ intercalate ","
  (editActs ++ holeActs ++ leakActs ++ bracketActs) ++ "]}"
  where
    l = fromMaybe 0 (optInt msg "line")
    declsAtLine = [d | d <- Map.elems (wDecls (srvWorld srv))
                     , inDeclRange (declName d) l]
    inDeclRange n line = case declRangeOf srv n of
      Just (s, e) -> s <= line && line <= e
      Nothing -> False
    -- Slice 21: the signature/import fixes carry their reversible
    -- WorkspaceEdit (see 'workspaceCodeActionEdits'). Titles are
    -- unchanged, so older clients keep matching. See Note [Slice 21
    -- pull diagnostics, range inlay and reversible code actions].
    editActs =
      ["{\"title\":\"" ++ jsonEscape t ++ "\",\"kind\":\"" ++ jsonEscape k
       ++ "\",\"edit\":" ++ e ++ "}"
      | (t, k, e) <- workspaceCodeActionEdits srv l]
    holeActs =
      ["{\"title\":\"fill typed hole\",\"kind\":\"quickfix\"}"
      | (hl, m) <- srvDiags srv, hl == l, take 4 m == "hole"]
    -- w281: unclosed-bracket repair (see Note [Bracket repair quick
    -- fix]); mismatched/unmatched closers offer nothing here.
    bracketActs =
      ["{\"title\":\"insert missing closing brackets "
       ++ jsonEscape closers ++ "\",\"kind\":\"quickfix\"}"
      | Just (_ln, closers) <- [bracketFixOf srv l l]]
    leakActs =
      ["{\"title\":\"fix strictness leak (Stage-B perf refusal)\",\"kind\":\"quickfix\"}"
      | d <- declsAtLine
      , Just h <- [hsSemOf (srvWorld srv) (declName d)]
      , Just p <- [Map.lookup h (srvStageB srv)]
      , perfRefusal p /= Nothing]

lensJson :: ServerState -> String
lensJson srv =
  "{\"lenses\":["
  ++ intercalate "," (evalLenses ++ receipts ++ badges ++ refLenses)
  ++ "]}"
  where
    -- | Slice 18 reference-count and type-signature lenses, rendered
    -- from the rebuilt index (See Note [Slice 18 cross-module rename
    -- WorkspaceEdit, highlights and lenses]).
    refLenses =
      ["{\"line\":" ++ show l ++ ",\"title\":\"" ++ jsonEscape t ++ "\"}"
      | (l, t) <- singleCodeLens18 srv]
    ls = docLines (srvDoc srv)
    evalLenses =
      ["{\"line\":" ++ show n ++ ",\"title\":\"eval: "
       ++ jsonEscape (trim (drop 3 (dropWhile (/= '>') (dropWhile isSpace l)))) ++ "\"}"
      | (n, l) <- zip [(1 :: Int) ..] ls, isPrefixOf "-- >>>" (dropWhile isSpace l)]
    receipts =
      ["{\"line\":" ++ show (declStartOf srv (declName d))
       ++ ",\"title\":\"receipt: "
       ++ showHex (hsSemOf (srvWorld srv) (declName d)) ++ "\"}"
      | d <- Map.elems (wDecls (srvWorld srv)), let n = declName d
      , take 5 n == "prop_"]
    badges =
      ["{\"line\":" ++ show (declStartOf srv (declName d))
       ++ ",\"title\":\"alloc " ++ show (perfAllocBytes p) ++ " B/call\"}"
      | d <- Map.elems (wDecls (srvWorld srv))
      , Just h <- [hsSemOf (srvWorld srv) (declName d)]
      , Just p <- [Map.lookup h (srvStageB srv)]]
    trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace
    showHex Nothing = "none"
    showHex (Just h) = hsemHex h

-- Note [Semantic tokens delta encoding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Semantic tokens follow LSP 3.17: @result.data@ is a flat @uinteger[]@
-- of 5-tuples @(deltaLine, deltaStart, length, tokenType,
-- tokenModifiers)@ with @deltaLine@ relative to the previous token's
-- line (absolute for the first token) and @deltaStart@ relative to the
-- previous token's start when on the same line, else absolute;
-- @resultId@ is @"epoch-N"@ from 'wEpoch'. Only non-trivia tokens are
-- encoded (see 'isTriviaTok': every 'TkTrivia' token is skipped --
-- 'TkTrivia' carries the trivia text, so its payload is matched
-- explicitly) and rows are sorted by @(line, col)@ before encoding (see
-- 'tokRows'). The initialize capabilities advertise the
-- @semanticTokensProvider@ legend @tokenTypes [keyword, variable,
-- operator, string, macro, comment]@ with @tokenModifiers
-- [declaration]@; the token mapping (see 'tokTypeNum') is: keywords and
-- any unlisted structural token @0@, 'TkIdent' @1@, operator-ish
-- ('TkOp', 'TkArrow', 'TkLArrow', 'TkEq', 'TkPipe', 'TkLambda') @2@,
-- strings ('TkString', 'TkQQ', 'TkCharLit') @3@, 'TkPragma' @4@.
-- 'tokenModifiers' bit 0 is @1@ iff the token is the first non-trivia
-- token of a non-directive chunk (chunk keys starting with @#@ are
-- directives). A @full\/delta@ request whose @previousResultId@ equals
-- the current @resultId@ answers @{"edits":[]}@; otherwise it answers
-- the full data.
--
-- See Note [Semantic tokens delta encoding] at 'tokensJson',
-- 'tokRows', 'tokTypeNum' and 'isTriviaTok'.

-- See Note [Semantic tokens delta encoding].
tokensJson :: ServerState -> Maybe String -> String
tokensJson srv prev =
  let cur = "epoch-" ++ show (wEpoch (srvWorld srv))
  in case prev of
       Just p | p == cur -> renderJson (JObj [("edits", JArr [])])
       _uC20 -> renderJson (JObj [("data", JArr (map (JNum . show) (tokenData srv)))
                             , ("resultId", JStr cur)])
-- | Delta-encoded token integers for the whole document.
tokenData :: ServerState -> [Int]
tokenData srv = encodeDeltas Nothing (tokRows srv)
  where
    encodeDeltas :: Maybe (Int, Int) -> [(Int, Int, Int, Int, Int)] -> [Int]
    encodeDeltas _ [] = []
    encodeDeltas prior ((l, c, len, ty, mo) : rs) =
      let (dl, ds) = case prior of
            Nothing -> (l, c)
            Just (pl, pc) -> (l - pl, if l == pl then c - pc else c)
      in dl : ds : len : ty : mo : encodeDeltas (Just (l, c)) rs

-- | One row per non-trivia token: @(line, col, length, type, modifiers)@,
-- sorted by @(line, col)@. The modifier bit marks the first non-trivia
-- token of each non-directive chunk. See Note [Semantic tokens delta
-- encoding].
tokRows :: ServerState -> [(Int, Int, Int, Int, Int)]
tokRows srv =
  sortBy (comparing (\(l, c, _, _, _) -> (l, c)))
  [ (tokLine t, tokCol t, max 1 (length (tokText t)), tokTypeNum (tokKind t), m)
  | c <- docChunks (srvDoc srv)
  , (t, m) <- markChunk c ]
  where
    markChunk ch = case dropWhile isTriviaTok (chunkToks ch) of
      [] -> []
      (t0 : _) ->
        let bit = if take 1 (chunkKey ch) == "#" then 0 else 1
        in [(t, if tokLine t == tokLine t0 && tokCol t == tokCol t0
                then bit else 0)
           | t <- chunkToks ch, not (isTriviaTok t)]

-- See Note [Semantic tokens delta encoding].
tokTypeNum :: TokKind -> Int
tokTypeNum k = case k of
  TkIdent _uC21 -> 1
  TkOp _uC22 -> 2
  TkArrow -> 2
  TkLArrow -> 2
  TkEq -> 2
  TkPipe -> 2
  TkLambda -> 2
  TkString _uC23 -> 3
  TkQQ _uC24 -> 3
  TkCharLit -> 3
  TkPragma _uC25 -> 4
  _uC26 -> 0

-- | Trivia tokens (whitespace, comments) carry no semantic token.
-- 'TkTrivia' carries the trivia text, hence the explicit payload match.
-- See Note [Semantic tokens delta encoding].
isTriviaTok :: Tok -> Bool
isTriviaTok t = case tokKind t of
  TkTrivia _uC27 -> True
  _uC28 -> False

-- Note [Slice 14 inlay hints and signature code actions]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'workspaceInlayHints' answers @textDocument/inlayHint@ over home
-- modules: one @type@ hint per binder whose line window overlaps the
-- requested range, labelled with the checked signature text
-- (@factType@ of 'stageA', which renders the declared signature and
-- @inferred@ otherwise). The label never invents a type: a binder
-- without a checked signature reports @inferred@, and let-bound
-- names get no hint at all ('Decl' carries no let-level entries, so
-- emitting one would be a guess, forbidden by INV-QUAL-001). Unknown
-- files and malformed ranges refuse fail-closed; pure query, the
-- workspace is never mutated, hints sort by @(line, label)@.
-- 'workspaceSignatureActions' answers @textDocument/codeAction@
-- for the two shapes provable from real parsed\/checked module
-- artifacts: @add-signature:<binder>@ fires when the checked 'Decl'
-- carries a signature text the source never writes (no explicit
-- @binder ::@ line), and @remove-unused-import:<M>@ fires for
-- self-imports and exact-duplicate import lines (see 'deadImports':
-- provably dead without any cross-module knowledge; everything the
-- source alone cannot prove stays with Slice 13's home-evidence
-- actions). 'workspaceApplySignatureAction' executes one action id
-- atomically through the 'workspaceApplyDeclEdit' incremental path,
-- re-validating its precondition first so unknown, stale and
-- edited-away actions fail closed with the workspace unchanged.
-- The single-file JSON-RPC loop serves the same surface over the
-- opened document ('inlayResp' with optional @startLine@\/@endLine@
-- scoping and @inlay-unknown-file@\/@inlay-bad-range@ refusals;
-- 'actionsJson' additionally offers the source-provable removals).
--
-- See Note [Slice 14 inlay hints and signature code actions] at
-- 'InlayHint', 'workspaceInlayHints', 'workspaceSignatureActions',
-- 'workspaceApplySignatureAction', 'deadImports', 'hasSigLine',
-- 'inlayResp', 'inlayJsonIn' and 'actionsJson'.

-- | One inlay hint: a 1-based line, a 0-based column, the rendered
-- label and the LSP kind (@type@ here). See Note [Slice 14 inlay
-- hints and signature code actions].
data InlayHint = InlayHint
  { ihLine :: !Int
  , ihCol :: !Int
  , ihLabel :: !String
  , ihKind :: !String
  } deriving (Eq, Show)

-- | Type hints for every binder overlapping @[sl..el]@: the label is
-- @binder :: checked-type@ from the checked declaration (or
-- @binder :: inferred@ when the artifact carries no signature).
-- Unknown files and malformed ranges refuse fail-closed. Pure query.
-- See Note [Slice 14 inlay hints and signature code actions].
workspaceInlayHints :: Workspace -> FileId -> Int -> Int -> Int -> Int
                    -> Either String [InlayHint]
workspaceInlayHints ws f sl sc el ec =
  case Map.lookup f (wsFiles ws) of
    Nothing -> Left "inlayhint-unknown-file: unknown file"
    Just srv
      | not (validRange sl sc el ec) ->
          Left "inlayhint-bad-range: invalid range"
      | otherwise -> Right (sortBy (comparing ihKey) hints)
      where
        hints =
          [ InlayHint s 0 (n ++ " :: " ++ factType (stageA d)) "type"
          | d <- Map.elems (wDecls (srvWorld srv)), let n = declName d
          , Just (s, e) <- [declRangeOf srv n]
          , s <= el && sl <= e
          ]
        ihKey h = (ihLine h, ihLabel h)

-- | Signature and dead-import quick fixes for one file's range: the
-- checked signature text for binders the source never annotates, and
-- removals for self-imports and duplicate import lines. Unknown
-- files and malformed ranges refuse fail-closed; a range naming
-- nothing actionable answers @Right []@. Pure query: the workspace
-- is never mutated. See Note [Slice 14 inlay hints and signature
-- code actions].
workspaceSignatureActions :: Workspace -> FileId -> Int -> Int -> Int -> Int
                          -> Either String [CodeAction]
workspaceSignatureActions ws f sl sc el ec =
  case Map.lookup f (wsFiles ws) of
    Nothing -> Left "sigaction-unknown-file: unknown file"
    Just srv
      | not (validRange sl sc el ec) ->
          Left "sigaction-bad-range: invalid range"
      | otherwise -> Right (sortBy (comparing caId) acts)
      where
        ls = docLines (srvDoc srv)
        inRange n = case declRangeOf srv n of
          Just (s, e) -> s <= el && sl <= e
          Nothing -> False
        sigActs =
          [ CodeAction ("add-signature:" ++ n)
                       ("add missing explicit type signature "
                        ++ n ++ " :: " ++ s) "quickfix"
          | d <- Map.elems (wDecls (srvWorld srv)), let n = declName d
          , inRange n
          , Just s <- [declSig d]
          , not (hasSigLine ls n)
          ]
        importActs =
          [ CodeAction ("remove-unused-import:" ++ m)
                       ("remove unused import " ++ m) "quickfix"
          | m <- deadImports srv
          ]
        acts = sigActs ++ importActs

-- | Whether one source carries an explicit @binder ::@ signature line:
-- the first token names the binder and the second opens with @::@
-- (covering both @f :: T@ and @f:: T@ spellings). Total over every
-- line. See Note [Slice 14 inlay hints and signature code actions].
hasSigLine :: [String] -> String -> Bool
hasSigLine ls n = any (isSig n) ls
  where
    isSig b l = case words (dropWhile isSpace l) of
      (w1 : w2 : _) -> (w1 == b && take 2 w2 == "::") || w1 == b ++ "::"
      _noSig -> False

-- | Imports provable dead from the parsed source alone: self-imports
-- (the module importing itself) and modules imported more than once
-- (every copy past the first). Both are dead under any resolution,
-- so no cross-module evidence is needed; anything else stays with
-- the Slice 13 home-evidence actions. Sorted, duplicate-free.
-- See Note [Slice 14 inlay hints and signature code actions].
deadImports :: ServerState -> [String]
deadImports srv =
  let ownMod = docName (srvDoc srv)
      imported = importsOf (unlines (docLines (srvDoc srv)))
      counts = Map.fromListWith (+) [(m, 1 :: Int) | m <- imported]
      dups = [m | (m, k) <- Map.toList counts, k > 1]
      selfs = [m | m <- orderedNub imported, m == ownMod]
  in dedupSorted (sort (dups ++ selfs))

-- | Execute one signature action id atomically: @add-signature:@
-- inserts the checked @binder :: sig@ line before the binder's first
-- chunk, @remove-unused-import:@ drops the dead import lines (all
-- self-import lines, every duplicate past the first). Declarations
-- and call edges are unchanged, so the edit reuses the
-- 'workspaceApplyDeclEdit' incremental path. Unknown files, unknown
-- action ids and stale actions (whose precondition no longer holds)
-- fail closed with the workspace unchanged. See Note [Slice 14 inlay
-- hints and signature code actions].
workspaceApplySignatureAction :: Workspace -> FileId -> String
                              -> Either String ([FileId], Workspace)
workspaceApplySignatureAction ws f actId =
  case Map.lookup f (wsFiles ws) of
    Nothing -> Left "sigaction-unknown-file: unknown file"
    Just srv -> case splitAction actId of
      ["add-signature", b] -> applyAddSignature ws f srv b
      ["remove-unused-import", m] -> applyRemoveUnusedImport ws f srv m
      _noAction -> Left ("sigaction-unknown-action: unknown action: " ++ actId)

-- | Insert the checked @binder :: sig@ line before the binder's first
-- source line. Stale when the binder is gone, the checked signature
-- changed, or the source already carries the line. See Note [Slice
-- 14 inlay hints and signature code actions].
applyAddSignature :: Workspace -> FileId -> ServerState -> String
                  -> Either String ([FileId], Workspace)
applyAddSignature ws f srv b =
  case lookupDecl (srvWorld srv) b of
    Just d -> case declSig d of
      Just s
        | not (hasSigLine (docLines (srvDoc srv)) b) ->
            let ls = docLines (srvDoc srv)
                at = case declRangeOf srv b of
                  Just (st, _e) -> max 1 st
                  Nothing -> 1
                newSrc = unlines
                  (take (at - 1) ls ++ [b ++ " :: " ++ s] ++ drop (at - 1) ls)
                (newDecls, newCalls) = currentDecls ws f srv
            in Right (workspaceApplyDeclEdit ws f newSrc newDecls newCalls)
      _stale -> Left ("sigaction-stale-action: action no longer applies: "
                      ++ "add-signature:" ++ b)
    Nothing -> Left ("sigaction-stale-action: action no longer applies: "
                     ++ "add-signature:" ++ b)

-- | Drop the dead import lines for one module: every self-import line
-- and every duplicate past the first. Stale when the module is no
-- longer dead. See Note [Slice 14 inlay hints and signature code
-- actions].
applyRemoveUnusedImport :: Workspace -> FileId -> ServerState -> String
                        -> Either String ([FileId], Workspace)
applyRemoveUnusedImport ws f srv m
  | m `elem` deadImports srv =
      let ls = docLines (srvDoc srv)
          keep = keepFirstDup ls
          newSrc = unlines [l | (l, k) <- zip ls keep, k]
          (newDecls, newCalls) = currentDecls ws f srv
      in Right (workspaceApplyDeclEdit ws f newSrc newDecls newCalls)
  | otherwise = Left ("sigaction-stale-action: action no longer applies: "
                      ++ "remove-unused-import:" ++ m)
  where
    -- | Keep every line except dead ones: all self-import lines go,
    -- and of duplicate import lines only the first stays. Total.
    keepFirstDup :: [String] -> [Bool]
    keepFirstDup lns = go lns (Set.empty :: Set.Set String)
      where
        go [] _ = []
        go (l : rest) seen
          | isImportLineOf l m
          , m == docName (srvDoc srv) = False : go rest seen
          | isImportLineOf l m
          , m `Set.member` seen = False : go rest seen
          | isImportLineOf l m = True : go rest (Set.insert m seen)
          | otherwise = True : go rest seen

-- | The current declarations and call edges of one file: the build
-- spec when present, else the live world. See Note [Slice 14 inlay
-- hints and signature code actions].
currentDecls :: Workspace -> FileId -> ServerState -> ([Decl], [(String, String)])
currentDecls ws f srv = case Map.lookup f (wsSpecs ws) of
  Just sp -> (specDecls sp, specCalls sp)
  Nothing -> (Map.elems (wDecls (srvWorld srv))
             , [(a, c2) | (a, cs) <- Map.toList (wCalls (srvWorld srv))
                        , c2 <- cs])

-- Note [Slice 13 quick-fix code actions and watched delta reload]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'workspaceCodeActionsIn' answers @textDocument/codeAction@ across
-- home modules plus a pinned 207-boot binder index: identifier tokens
-- in the requested range that name a binder declared in exactly one
-- home module (via 'wsDefFile') or boot index entry the file never
-- imports propose @add-import:<Mod>:<binder>@; directly imported home
-- modules none of whose binders the file uses propose
-- @remove-import:<Mod>@; own binders referenced nowhere in the
-- workspace propose @remove-binding:<binder>@. Every proposal is a
-- pure query: the workspace is never mutated, proposals are sorted by
-- stable action id, and repeated queries agree byte-for-byte.
-- 'workspaceApplyCodeActionIn' executes one action id atomically: the
-- import add\/remove reuses the 'workspaceApplyDeclEdit' incremental
-- path with unchanged declarations, the binding removal drops the
-- binder's declarations, call edges and source lines in one rebuild,
-- and every step re-validates its precondition first, so an unknown
-- action id or a stale (already-applied or edited-away) action fails
-- closed with the workspace unchanged. 'workspacePlanWatchedDelta'
-- validates a batch of watched-file\/package-graph deltas without
-- mutating: unknown deleted files, unparseable module heads and
-- import cycles (via 'GhcdSlice9.detectCycle') fail closed; otherwise
-- it reports the minimal dirty set (changed files plus transitive
-- reverse dependents via 'IncrementalChecker.modDependents'), never a
-- full-workspace rebuild. 'workspaceApplyWatchedDelta' runs the same
-- plan and then rebuilds exactly the dirty files (edits via
-- 'workspaceApplyDeclEdit', fresh files via 'workspaceAddFile',
-- deletes by removal plus importer re-link), so unrelated shards stay
-- shared by pointer.
--
-- See Note [Slice 13 quick-fix code actions and watched delta reload]
-- at 'CodeAction', 'WatchedDelta', 'workspaceCodeActionsIn',
-- 'workspaceApplyCodeActionIn', 'workspacePlanWatchedDelta' and
-- 'workspaceApplyWatchedDelta'.

-- | One executable quick fix: a stable machine id, a human title, and
-- the @quickfix@ kind. See Note [Slice 13 quick-fix code actions and
-- watched delta reload].
data CodeAction = CodeAction
  { caId :: !String
  , caTitle :: !String
  , caKind :: !String
  } deriving (Eq, Show)

-- | One watched-filesystem or package-graph delta: a created or
-- changed file with its fresh declarations and call edges, or a
-- deleted file. See Note [Slice 13 quick-fix code actions and
-- watched delta reload].
data WatchedDelta
  = WatchedUpsert !FileId !String ![Decl] ![(String, String)]
  | WatchedDelete !FileId
  deriving (Eq, Show)

-- | Cursor range validity: 1-based lines, 0-based columns, and a
-- non-decreasing @((startLine, startCol), (endLine, endCol))@ pair.
-- See Note [Slice 13 quick-fix code actions and watched delta reload].
validRange :: Int -> Int -> Int -> Int -> Bool
validRange sl sc el ec =
  sl >= 1 && sc >= 0 && el >= 1 && ec >= 0 && (sl, sc) <= (el, ec)

-- | Identifier spellings on lines @[sl..el@] of one server (directive
-- chunks excluded, exactly like 'occsOf'). See Note [Slice 13
-- quick-fix code actions and watched delta reload].
rangeIdents :: ServerState -> Int -> Int -> [String]
rangeIdents srv sl el =
  [w | c <- docChunks (srvDoc srv), take 1 (chunkKey c) /= "#"
     , t <- chunkToks c, tokLine t >= sl, tokLine t <= el
     , TkIdent w <- [tokKind t]]

-- | Identifier spellings outside @import@ lines: the import line naming
-- a module is not a use of it, so unused-import proofs must not count
-- it. See Note [Provably-unused imports].
bodyIdentsOf :: ServerState -> [String]
bodyIdentsOf srv =
  [ w
  | c <- docChunks (srvDoc srv), take 1 (chunkKey c) /= "#"
  , t <- chunkToks c
  , tokLine t `Set.notMember` importLines
  , TkIdent w <- [tokKind t] ]
  where
    importLines = Set.fromList
      [ n | (n, l) <- zip [(1 :: Int) ..] (docLines (srvDoc srv))
          , isImportLine l ]
    isImportLine l = case words (dropWhile isSpace l) of
      ("import" : _rest) -> True
      _noImport -> False

-- | The module head of a source: @module M ...@ on one line, with the
-- same qualifier-tolerant spelling as 'importsOf'. 'Nothing' when no
-- line carries a head. See Note [Slice 13 quick-fix code actions and
-- watched delta reload].
moduleHeadOf :: String -> Maybe String
moduleHeadOf src = case [m | l <- lines src, Just m <- [headOf l]] of
  (m : _rest) -> Just m
  [] -> Nothing
  where
    headOf :: String -> Maybe String
    headOf l = case words (dropWhile isSpace l) of
      ("module" : m : _rest) -> Just (takeWhile isModChar m)
      _noHead -> Nothing
    isModChar :: Char -> Bool
    isModChar c = isAlphaNum c || c == '.' || c == '_' || c == '\''

-- | Whether one source line is an @import@ of the named module.
-- See Note [Slice 13 quick-fix code actions and watched delta reload].
isImportLineOf :: String -> String -> Bool
isImportLineOf l m = case words (dropWhile isSpace l) of
  ("import" : "qualified" : m2 : _rest) -> takeMod m2 == m
  ("import" : m2 : _rest) -> takeMod m2 == m
  _noImport -> False
  where
    takeMod :: String -> String
    takeMod s = takeWhile isModChar s
    isModChar :: Char -> Bool
    isModChar c = isAlphaNum c || c == '.' || c == '_' || c == '\''

-- | 'workspaceCodeActionsIn' with an empty boot index. See Note
-- [Slice 13 quick-fix code actions and watched delta reload].
workspaceCodeActions :: Workspace -> FileId -> Int -> Int -> Int -> Int
                     -> Either String [CodeAction]
workspaceCodeActions = workspaceCodeActionsIn Map.empty

-- | Quick-fix proposals for one file's range: missing-import adds for
-- binders the range names but the file never imports (home binder
-- directory first, then the pinned boot binder index), redundant
-- home-import removals, and workspace-unreferenced binding removals.
-- Unknown files and malformed ranges fail closed; a range naming
-- nothing actionable answers @Right []@. Pure query: the workspace is
-- never mutated. See Note [Slice 13 quick-fix code actions and
-- watched delta reload].
workspaceCodeActionsIn :: Map.Map String String -> Workspace -> FileId
                       -> Int -> Int -> Int -> Int
                       -> Either String [CodeAction]
workspaceCodeActionsIn boots ws f sl sc el ec =
  case Map.lookup f (wsFiles ws) of
    Nothing -> Left "codeaction-unknown-file: unknown file"
    Just srv
      | not (validRange sl sc el ec) ->
          Left "codeaction-bad-range: invalid range"
      | otherwise -> Right (sortBy (comparing caId) acts)
      where
        ownMod = docName (srvDoc srv)
        ownBinders = Set.fromList (Map.keys (wDecls (srvWorld srv)))
        imported = importsOf (unlines (docLines (srvDoc srv)))
        names = orderedNub (rangeIdents srv sl el)
        missing =
          [ CodeAction ("add-import:" ++ dm ++ ":" ++ w)
                       ("add import " ++ dm ++ " for " ++ w) "quickfix"
          | w <- names
          , not (w `Set.member` ownBinders)
          , dm <- case Map.lookup w (wsDefFile ws) of
              Just df
                | df /= f -> case Map.lookup df (wsFiles ws) of
                    Just dsrv
                      | docName (srvDoc dsrv) /= ownMod
                      , not (docName (srvDoc dsrv) `elem` imported) ->
                        [docName (srvDoc dsrv)]
                    _alreadyImported -> []
                | otherwise -> []
              Nothing -> case Map.lookup w boots of
                Just bm | bm /= ownMod, not (bm `elem` imported) -> [bm]
                _noBoot -> []
          ]
        -- Provably-unused imports (w281): only modules with a complete
        -- export list in hand (home decls, or the pinned boot index
        -- inverted) are judged, via 'unusedImportsOf', which also
        -- honours qualified uses (@Lib.helper@) that a bare-name scan
        -- used to miss. See Note [Provably-unused imports] in
        -- IncrementalChecker and Note [Bracket mismatch recovery] in
        -- GreenCst.
        bootExportsOf bm = [b | (b, m2) <- Map.toList boots, m2 == bm]
        knownExports =
          [ (m, Map.keys (wDecls (srvWorld dsrv)))
          | m <- orderedNub imported
          , m /= ownMod
          , Just df <- [Map.lookup m (wsModFile ws)]
          , df /= f
          , Just dsrv <- [Map.lookup df (wsFiles ws)] ]
          ++ [ (m, bootExportsOf m)
             | m <- orderedNub imported
             , m /= ownMod
             , not (null (bootExportsOf m))
             , not (m `Map.member` wsModFile ws) ]
        redundant =
          [ CodeAction ("remove-import:" ++ m)
                       ("remove redundant import " ++ m) "quickfix"
          | m <- unusedImportsOf knownExports (bodyIdentsOf srv)
          ]
        dead =
          [ CodeAction ("remove-binding:" ++ b)
                       ("remove redundant binding " ++ b) "quickfix"
          | b <- Map.keys (wDecls (srvWorld srv))
          , isDeadBinder ws f srv b
          ]
        bracketActs = case bracketFixOf srv sl el of
          Just (_ln, closers) ->
            [ CodeAction "close-brackets"
                         ("insert missing closing brackets " ++ closers)
                         "quickfix" ]
          Nothing -> []
        acts = dedupById (missing ++ redundant ++ dead ++ bracketActs)
        dedupById = goActs Set.empty
          where
            goActs _seen [] = []
            goActs seen (a : rest)
              | caId a `Set.member` seen = goActs seen rest
              | otherwise = a : goActs (Set.insert (caId a) seen) rest

-- | Whether a binder is referenced nowhere in the workspace: no
-- incoming reference sites in any file, no use of its name in any
-- other own chunk, and no occurrence rows in any other file's index
-- (linked foreign use sites carry the defining symbol, so a
-- homonymous binder elsewhere conservatively counts as a use and
-- suppresses the proposal rather than risking a corrupt removal).
-- See Note [Slice 13 quick-fix code actions and watched delta reload].
isDeadBinder :: Workspace -> FileId -> ServerState -> String -> Bool
isDeadBinder ws f srv b =
  let sym = mkSym (docName (srvDoc srv)) b
      spots = Set.fromList (bindSpots srv b)
      ownRefs = [r | r <- lookupRefs (srvIndex srv) sym
                   , (refLine r, refCol r) `Set.notMember` spots]
  in not (null (lookupDef (srvIndex srv) sym))
     && null ownRefs
     && all (otherClean sym)
            [s | (g, s) <- Map.toList (wsFiles ws), g /= f]
  where
    -- | Binding-occurrence positions of one binder: the first token of
    -- each of its chunks when that token names the binder. Body uses
    -- (including self-recursion) live at other positions and still
    -- count. See Note [Slice 13 quick-fix code actions and watched
    -- delta reload].
    bindSpots :: ServerState -> String -> [(Int, Int)]
    bindSpots s b2 =
      [(tokLine t, tokCol t)
      | c <- docChunks (srvDoc s), baseKeyOf c == b2
      , t <- take 1 (chunkToks c)
      , TkIdent w <- [tokKind t], w == b2]
    otherClean :: SymId -> ServerState -> Bool
    otherClean sym s = null (lookupSpans (srvIndex s) sym)

-- | Split an action id on @:@; never returns @[]@. See Note [Slice 13
-- quick-fix code actions and watched delta reload].
splitAction :: String -> [String]
splitAction [] = [""]
splitAction (c : cs)
  | c == ':' = "" : splitAction cs
  | otherwise = case splitAction cs of
      (h : t) -> (c : h) : t
      [] -> [[c]]

-- | 'workspaceApplyCodeActionIn' with an empty boot index. See Note
-- [Slice 13 quick-fix code actions and watched delta reload].
workspaceApplyCodeAction :: Workspace -> FileId -> String
                         -> Either String ([FileId], Workspace)
workspaceApplyCodeAction = workspaceApplyCodeActionIn Map.empty

-- | Execute one quick-fix action id atomically: import additions and
-- removals rewrite the source through the 'workspaceApplyDeclEdit'
-- incremental path with unchanged declarations; binding removals drop
-- the binder's declarations, call edges and source lines in one
-- rebuild. Unknown files, unknown action ids and stale actions
-- (whose precondition no longer holds) fail closed with the workspace
-- unchanged. See Note [Slice 13 quick-fix code actions and watched
-- delta reload].
workspaceApplyCodeActionIn :: Map.Map String String -> Workspace -> FileId
                           -> String -> Either String ([FileId], Workspace)
workspaceApplyCodeActionIn boots ws f actId =
  case Map.lookup f (wsFiles ws) of
    Nothing -> Left "codeaction-unknown-file: unknown file"
    Just srv -> case splitAction actId of
      ["add-import", m, b] -> applyAddImport boots ws f srv m b
      ["remove-import", m] -> applyRemoveImport boots ws f srv m
      ["remove-binding", b] -> applyRemoveBinding ws f srv b
      ["close-brackets"] -> applyCloseBrackets ws f srv
      _noAction -> Left ("codeaction-unknown-action: unknown action: " ++ actId)

-- | Insert @import M@ after the module head (or at line 1) for a
-- binder the file names but never imports. Stale when the binder is
-- now own, already imported, or resolves elsewhere. See Note [Slice
-- 13 quick-fix code actions and watched delta reload].
applyAddImport :: Map.Map String String -> Workspace -> FileId -> ServerState
               -> String -> String -> Either String ([FileId], Workspace)
applyAddImport boots ws f srv m b =
  let ownMod = docName (srvDoc srv)
      ownBinders = Set.fromList (Map.keys (wDecls (srvWorld srv)))
      imported = importsOf (unlines (docLines (srvDoc srv)))
      resolved = case Map.lookup b (wsDefFile ws) of
        Just df | df /= f -> case Map.lookup df (wsFiles ws) of
          Just dsrv -> Just (docName (srvDoc dsrv))
          Nothing -> Nothing
        _noHome -> Map.lookup b boots
  in if b `Set.member` ownBinders || m == ownMod
          || m `elem` imported || resolved /= Just m
     then Left ("codeaction-stale-action: action no longer applies: "
                ++ "add-import:" ++ m ++ ":" ++ b)
     else
       let ls = docLines (srvDoc srv)
           at = case [n | (l, n) <- zip ls [(1 :: Int) ..]
                        , moduleHeadLine l] of
             (n : _rest) -> n
             [] -> 0
           newSrc = unlines (take at ls ++ ["import " ++ m] ++ drop at ls)
           cur = case Map.lookup f (wsSpecs ws) of
             Just sp -> (specDecls sp, specCalls sp)
             Nothing -> (Map.elems (wDecls (srvWorld srv))
                        , [(a, c2) | (a, cs) <- Map.toList (wCalls (srvWorld srv))
                                   , c2 <- cs])
           (newDecls, newCalls) = cur
       in Right (workspaceApplyDeclEdit ws f newSrc newDecls newCalls)

-- | Whether one source line carries the module head. See Note [Slice
-- 13 quick-fix code actions and watched delta reload].
moduleHeadLine :: String -> Bool
moduleHeadLine l = case words (dropWhile isSpace l) of
  ("module" : _rest) -> True
  _noHead -> False

-- | Delete every @import M@ line for a provably unused import.
-- Stale when the import is gone, its exports are unknown, or it is
-- used again (unqualified or qualified: see 'unusedImportsOf').
-- See Note [Slice 13 quick-fix code actions and watched delta reload]
-- and Note [Provably-unused imports].
applyRemoveImport :: Map.Map String String -> Workspace -> FileId
                  -> ServerState -> String
                  -> Either String ([FileId], Workspace)
applyRemoveImport boots ws f srv m =
  let ownMod = docName (srvDoc srv)
      ls = docLines (srvDoc srv)
      imported = importsOf (unlines ls)
      bootExports = [b | (b, m2) <- Map.toList boots, m2 == m]
      knownExports = case Map.lookup m (wsModFile ws) of
        Just df | df /= f, m /= ownMod ->
          case Map.lookup df (wsFiles ws) of
            Just dsrv -> Just (Map.keys (wDecls (srvWorld dsrv)))
            Nothing -> Nothing
        _noHome
          | m /= ownMod, not (null bootExports) -> Just bootExports
          | otherwise -> Nothing
      homeUnused = case knownExports of
        Just es -> m `elem` unusedImportsOf [(m, es)] (bodyIdentsOf srv)
        Nothing -> False
  in if not (m `elem` imported) || not homeUnused
     then Left ("codeaction-stale-action: action no longer applies: "
                ++ "remove-import:" ++ m)
     else
       let newSrc = unlines [l | l <- ls, not (isImportLineOf l m)]
           cur = case Map.lookup f (wsSpecs ws) of
             Just sp -> (specDecls sp, specCalls sp)
             Nothing -> (Map.elems (wDecls (srvWorld srv))
                        , [(a, c2) | (a, cs) <- Map.toList (wCalls (srvWorld srv))
                                   , c2 <- cs])
           (newDecls, newCalls) = cur
       in Right (workspaceApplyDeclEdit ws f newSrc newDecls newCalls)

-- Note [Bracket repair quick fix]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'bracketFixOf' finds the first non-directive, non-dimmed chunk
-- overlapping a line range whose typed bracket scan still has unclosed
-- openers (see Note [Bracket mismatch recovery] in GreenCst) and
-- returns @(line, closers)@: the line of the chunk's last significant
-- token and the missing closers, innermost first. Inserting those
-- closers at that line's end is the whole repair, so the proposal is
-- safe by construction. Mismatched and unmatched closers yield no
-- closers and therefore no action: guessing the intended grouping
-- could silently change meaning, so those faults stay diagnostics
-- only. 'applyCloseBrackets' re-derives the fix at apply time and
-- refuses stale when nothing is unclosed any more.
-- See Note [Bracket repair quick fix] at 'bracketFixOf' and
-- 'applyCloseBrackets'.

-- | Missing-closer insertion for the first bracket-broken chunk
-- overlapping @[sl..el]@: @(lastSignificantLine, closers)@.
-- See Note [Bracket repair quick fix].
bracketFixOf :: ServerState -> Int -> Int -> Maybe (Int, String)
bracketFixOf srv sl el = case fixes of
  ((ln, closers) : _rest) -> Just (ln, closers)
  [] -> Nothing
  where
    fixes =
      [ (ln, closers)
      | c <- docChunks (srvDoc srv)
      , take 1 (chunkKey c) /= "#"
      , not (chunkDimmed c)
      , chunkStartLine c <= el
      , sl <= chunkEndLine c
      , let sig = [t | t <- chunkToks c, not (isTriviaTok t)]
      , not (null sig)
      , let closers = bracketMissingClosers sig
      , not (null closers)
      , let ln = tokLine (lastSigTok sig) ]
    lastSigTok :: [Tok] -> Tok
    lastSigTok [] = Tok TkHoleTok sl 0 ""
    lastSigTok [t] = t
    lastSigTok (_t : ts) = lastSigTok ts

-- | Append the missing closers at the broken chunk's last significant
-- line through the incremental edit path. Stale (refused, workspace
-- unchanged) when no chunk still has unclosed openers. See Note
-- [Bracket repair quick fix].
applyCloseBrackets :: Workspace -> FileId -> ServerState
                   -> Either String ([FileId], Workspace)
applyCloseBrackets ws f srv =
  case bracketFixOf srv 1 (length (docLines (srvDoc srv)) + 1) of
    Nothing -> Left ("codeaction-stale-action: action no longer applies: "
                     ++ "close-brackets")
    Just (ln, closers) ->
      let ls = docLines (srvDoc srv)
          newSrc = unlines
            [if n == ln then l ++ closers else l
            | (n, l) <- zip [(1 :: Int) ..] ls]
          (newDecls, newCalls) = currentDecls ws f srv
      in Right (workspaceApplyDeclEdit ws f newSrc newDecls newCalls)

-- | Delete a workspace-unreferenced binder: its declarations, its
-- call edges and its source lines go in one rebuild. Stale when the
-- binder is gone or referenced again. See Note [Slice 13 quick-fix
-- code actions and watched delta reload].
applyRemoveBinding :: Workspace -> FileId -> ServerState -> String
                   -> Either String ([FileId], Workspace)
applyRemoveBinding ws f srv b =
  case Map.lookup b (wDecls (srvWorld srv)) of
    Nothing -> Left ("codeaction-stale-action: action no longer applies: "
                     ++ "remove-binding:" ++ b)
    Just _d
      | not (isDeadBinder ws f srv b) ->
          Left ("codeaction-stale-action: action no longer applies: "
                ++ "remove-binding:" ++ b)
      | otherwise ->
          let newDecls = [d | d <- Map.elems (wDecls (srvWorld srv))
                            , declName d /= b]
              newCalls = [(a, c2)
                         | (a, cs) <- Map.toList (wCalls (srvWorld srv))
                         , a /= b, c2 <- cs, c2 /= b]
              cut = case declRangeOf srv b of
                Just (s, e) -> (s, e)
                Nothing -> (1, 0)
              ls = docLines (srvDoc srv)
              newSrc = unlines
                [l | (l, n) <- zip ls [(1 :: Int) ..]
                   , n < fst cut || n > snd cut]
          in Right (workspaceApplyDeclEdit ws f newSrc newDecls newCalls)

-- | Module names and import edges after a delta batch: existing files
-- keep their current module unless the delta carries new source with a
-- head, deleted files vanish, fresh files must carry a head.
-- 'Nothing' names no consistent graph (a fresh file without a module
-- head fails closed). See Note [Slice 13 quick-fix code actions and
-- watched delta reload].
postDeltaPairs :: Workspace -> [WatchedDelta] -> Maybe [(String, [String])]
postDeltaPairs ws deltas = do
  here <- mapM modSrcBase base
  there <- mapM modSrcFresh fresh
  return [(m, importsOf s) | (m, s) <- here ++ there]
  where
    delSrc :: Map.Map FileId String
    delSrc = Map.fromList [(f, s) | WatchedUpsert f s _ds _cs <- deltas]
    delSet :: Set.Set FileId
    delSet = Set.fromList [f | WatchedDelete f <- deltas]
    base :: [(FileId, ServerState)]
    base = [(f, srv) | (f, srv) <- Map.toList (wsFiles ws)
                     , not (f `Set.member` delSet)]
    fresh :: [FileId]
    fresh = [f | WatchedUpsert f _s _ds _cs <- deltas
               , not (Map.member f (wsFiles ws))]
    modSrcBase :: (FileId, ServerState) -> Maybe (String, String)
    modSrcBase (f, srv) = case Map.lookup f delSrc of
      Just s -> case moduleHeadOf s of
        Just m -> Just (m, s)
        Nothing -> Just (docName (srvDoc srv), s)
      Nothing -> Just (docName (srvDoc srv), unlines (docLines (srvDoc srv)))
    modSrcFresh :: FileId -> Maybe (String, String)
    modSrcFresh f = case Map.lookup f delSrc of
      Just s -> case moduleHeadOf s of
        Just m -> Just (m, s)
        Nothing -> Nothing
      Nothing -> Nothing

-- | FileIds of the changed files in a delta batch: upserted files and
-- deleted files that exist. Unknown deleted files fail closed.
-- See Note [Slice 13 quick-fix code actions and watched delta reload].
deltaChangedFiles :: Workspace -> [WatchedDelta] -> Either String [FileId]
deltaChangedFiles ws deltas = go deltas []
  where
    go [] acc = Right (sort (orderedNub acc))
    go (WatchedDelete f : rest) acc
      | Map.member f (wsFiles ws) = go rest (f : acc)
      | otherwise = Left "watcheddelta-unknown-file: unknown file"
    go (WatchedUpsert f _s _ds _cs : rest) acc = go rest (f : acc)

-- | One module's dirty set after a delta: the owning file plus, on
-- an interface change, every transitive importer. Unknown modules
-- plan nothing. See Note [Slice 7 workspace dirty files] and Note
-- [Slice 13 quick-fix code actions and watched delta reload].
watchedDirtyFiles :: Map.Map String [String] -> Map.Map String FileId
                  -> String -> Bool -> [FileId]
watchedDirtyFiles pairs modDir m abiChanged =
  let graph = buildModGraph (Map.toList pairs)
      dirtyMods = m : [d | abiChanged, d <- modDependents graph m]
  in sort [g | d <- dirtyMods, Just g <- [Map.lookup d modDir]]

-- | Validate a watched-file\/package-graph delta batch without
-- mutating: the minimal dirty set (changed files plus transitive
-- reverse dependents on interface changes; deleted files are gone, so
-- only their importers report). Unknown deleted files, fresh files
-- without a module head and import cycles fail closed. See Note
-- [Slice 13 quick-fix code actions and watched delta reload].
workspacePlanWatchedDelta :: Workspace -> [WatchedDelta]
                          -> Either String [FileId]
workspacePlanWatchedDelta ws deltas = do
  changed <- deltaChangedFiles ws deltas
  pairs <- case postDeltaPairs ws deltas of
    Just ps -> Right (Map.fromListWith (++) ps)
    Nothing -> Left "watcheddelta-bad-module: fresh file without a module head"
  case detectCycle (Map.toList pairs) of
    Just cyc -> Left ("watcheddelta-cycle: cyclic import: " ++ unwords cyc)
    Nothing ->
      let modDir = modDirOf ws deltas
      in Right (sort (orderedNub (concatMap (dirtyFor pairs modDir) changed)))
  where
    dirtyFor :: Map.Map String [String] -> Map.Map String FileId
             -> FileId -> [FileId]
    dirtyFor pairs modDir f =
      let oldM = oldModuleOf ws f
          newM = moduleOf ws deltas f
          renamed = not (null oldM) && not (null newM) && oldM /= newM
          abiChanged = abiOf ws deltas f || renamed
      in concat [watchedDirtyFiles pairs modDir m abiChanged
                | m <- orderedNub [newM, oldM], not (null m)]

-- | Pre-delta module of one file ("" when the file is fresh).
-- See Note [Slice 13 quick-fix code actions and watched delta reload].
oldModuleOf :: Workspace -> FileId -> String
oldModuleOf ws f = case Map.lookup f (wsFiles ws) of
  Just srv -> docName (srvDoc srv)
  Nothing -> ""

-- | Post-delta module of one file: the delta source head when the
-- delta carries one, else the pre-delta module. See Note [Slice 13
-- quick-fix code actions and watched delta reload].
moduleOf :: Workspace -> [WatchedDelta] -> FileId -> String
moduleOf ws deltas f =
  case [s | WatchedUpsert f2 s _ds _cs <- deltas, f2 == f] of
    (s : _rest) -> case moduleHeadOf s of
      Just m -> m
      Nothing -> oldModuleOf ws f
    [] -> oldModuleOf ws f

-- | Whether one changed file's delta carries an interface change: a
-- delete always does, as does a fresh file; an upsert does unless its
-- declarations keep the old interface fingerprint and module head.
-- See Note [Slice 13 quick-fix code actions and watched delta reload].
abiOf :: Workspace -> [WatchedDelta] -> FileId -> Bool
abiOf ws deltas f = case Map.lookup f (wsFiles ws) of
  Nothing -> True
  Just srv ->
    case [(s, ds) | WatchedUpsert f2 s ds _cs <- deltas, f2 == f] of
      [] -> True
      ((s, ds) : _rest) ->
        let oldAbi = abiFingerprintDecls (Map.elems (wDecls (srvWorld srv)))
            newAbi = abiFingerprintDecls ds
        in oldAbi /= newAbi || moduleHeadOf s /= Just (docName (srvDoc srv))

-- | Post-delta module directory: every surviving file's post-delta
-- module. Deleted files are gone, so only their importers resolve.
-- See Note [Slice 13 quick-fix code actions and watched delta reload].
modDirOf :: Workspace -> [WatchedDelta] -> Map.Map String FileId
modDirOf ws deltas =
  let delSet = Set.fromList [g | WatchedDelete g <- deltas]
  in Map.fromList
       [(m, f) | (f, _srv) <- Map.toList (wsFiles ws)
               , not (f `Set.member` delSet)
               , let m = moduleOf ws deltas f
               , not (null m)]
     `Map.union`
     Map.fromList
       [(m, f) | WatchedUpsert f s _ds _cs <- deltas
               , not (Map.member f (wsFiles ws))
               , Just m <- [moduleHeadOf s]]

-- | Apply a watched-file\/package-graph delta batch: the plan runs
-- first, so a refusal leaves the workspace unchanged; then exactly
-- the dirty files rebuild (edits via 'workspaceApplyDeclEdit', fresh
-- files via 'workspaceAddFile', deletes by removal plus importer
-- re-link) and unrelated shards stay shared by pointer. See Note
-- [Slice 13 quick-fix code actions and watched delta reload].
workspaceApplyWatchedDelta :: Workspace -> [WatchedDelta]
                           -> Either String ([FileId], Workspace)
workspaceApplyWatchedDelta ws deltas =
  case workspacePlanWatchedDelta ws deltas of
    Left err -> Left err
    Right dirty -> Right (dirty, applyAll ws deltas)
  where
    applyAll :: Workspace -> [WatchedDelta] -> Workspace
    applyAll acc [] = acc
    applyAll acc (d : rest) =
      let acc' = applyOne acc d
      in acc' `seq` applyAll acc' rest
    applyOne :: Workspace -> WatchedDelta -> Workspace
    applyOne acc (WatchedDelete f) = deleteWatchedFile acc f
    applyOne acc (WatchedUpsert f s ds cs)
      | Map.member f (wsFiles acc) =
          snd (workspaceApplyDeclEdit acc f s ds cs)
      | otherwise = workspaceAddFile acc f s [] ds cs []

-- | Drop one watched file and re-link its importers, so no stale
-- foreign rows survive the delete. Total: a missing file leaves the
-- workspace unchanged. See Note [Slice 13 quick-fix code actions and
-- watched delta reload].
deleteWatchedFile :: Workspace -> FileId -> Workspace
deleteWatchedFile ws f = case Map.lookup f (wsFiles ws) of
  Nothing -> ws
  Just srv ->
    let m = docName (srvDoc srv)
        ws1 = refreshDirs (ws { wsFiles = Map.delete f (wsFiles ws)
                              , wsSpecs = Map.delete f (wsSpecs ws) })
    in relinkImportersOf ws1 m

-- | Re-link every file importing the named module. See Note [Slice 13
-- quick-fix code actions and watched delta reload].
relinkImportersOf :: Workspace -> String -> Workspace
relinkImportersOf ws m =
  let files = wsFiles ws
      modDir = rebuildModDir files
      importer srv = m `elem` importsOf (unlines (docLines (srvDoc srv)))
      files1 = Map.mapWithKey
        (\g srv -> if importer srv then linkState files modDir g srv else srv)
        files
  in refreshDirs (ws { wsFiles = files1 })

-- Note [Slice 15 folding, selection, linked editing and workspace diagnostics]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'workspaceFoldingRanges' answers @textDocument/foldingRange@ over one
-- home file: one @region@ fold per binder whose declaration window
-- ('declRangeOf') spans more than one line. Single-line binders
-- contribute nothing (there is nothing to fold), and directive chunks
-- never contribute (they are not declarations). The result sorts by
-- @(startLine, endLine)@, so repeated queries agree byte-for-byte.
-- 'workspaceSelectionRanges' answers @textDocument/selectionRange@ for
-- a cursor: the innermost token span first, then the owning binder's
-- whole declaration window outermost (mirroring 'chunkSpan' columns
-- @0..1000@). The token must be non-trivia ('isTriviaTok'); a cursor
-- on whitespace, an unknown file, an invalid position and a dead
-- cursor position refuse fail-closed with a @select-@-prefixed
-- message. 'workspaceLinkedEditingRanges' answers
-- @textDocument/linkedEditingRange@ for a cursor on an identifier
-- token: the word plus every same-word occurrence start in the owning
-- file, sorted and duplicate-free, rendered LSP-shaped with
-- @wordPattern@. A cursor on a non-identifier refuses with
-- @linked-no-word@. 'workspaceDiagnosticReport' answers
-- @workspace/diagnostic@ over the workspace (or one scoped file):
-- deterministically ordered items ('sortDiagItems') plus a content
-- @resultId@; a matching @previousResultId@ coalesces to an empty
-- item list (bounded: nothing is resent, no per-batch history is
-- retained). 'workspaceDiagDelta' diffs two snapshots into sorted
-- @(removed, added)@ sets and 'coalesceDiagBatches' merges a rapid
-- @didChange@ batch sequence by letting the last snapshot win per
-- file (bounded single pass, deterministic order). 'workspaceInvalidate'
-- is the incremental cross-module invalidation entry: the ABI-gated
-- dirty set ('workspaceDirtyFiles') plus the refreshed diagnostics
-- over exactly those files. 'workspaceApplyIncrementalEdit' validates
-- one line-span text edit ('validRange': 1-based lines, 0-based
-- columns, non-decreasing) and runs the 'workspaceEditFile'
-- incremental path with a conservative cascade (a text edit is
-- interface-opaque, so importers recheck). The span is half-open
-- @[startLine, endLine)@, matching 'applyEdit'. Unknown files and
-- malformed ranges refuse fail-closed with the workspace unchanged. The
-- single-file JSON-RPC loop additionally hardens @textDocument/didChange@:
-- an explicitly carried but invalid span refuses with @-32602@
-- @edit-bad-range@ instead of being silently applied with defaults
-- (absent fields keep the historical defaults), and the new
-- @textDocument/incrementalEdit@ method applies the same validated
-- edit over the opened document with a @publishDiagnostics@ push.
-- Request files resolve through 'resolveReqFile': an explicit @uri@
-- (@file://N@) wins over the legacy numeric @file@ field; an
-- unparseable URI refuses as an unknown file.
--
-- See Note [Slice 15 folding, selection, linked editing and workspace
-- diagnostics] at 'FoldingRange', 'SelectionRange', 'LinkedEdit',
-- 'workspaceFoldingRanges', 'workspaceSelectionRanges',
-- 'workspaceLinkedEditingRanges', 'workspaceApplyIncrementalEdit',
-- 'workspaceInvalidate', 'sortDiagItems', 'workspaceDiagDelta',
-- 'coalesceDiagBatches', 'workspaceDiagResultId',
-- 'workspaceDiagnosticReport', 'foldingResp', 'selectionResp',
-- 'linkedResp', 'workspaceDiagnosticResp' and 'incrementalEditResp'.

-- | One foldable region: 1-based inclusive line window plus the LSP
-- kind (@region@). See Note [Slice 15 folding, selection, linked
-- editing and workspace diagnostics].
data FoldingRange = FoldingRange
  { frStartLine :: !Int
  , frEndLine :: !Int
  , frKind :: !String
  } deriving (Eq, Show)

-- | One selection step: 1-based lines, 0-based columns. Chains run
-- innermost-first. See Note [Slice 15 folding, selection, linked
-- editing and workspace diagnostics].
data SelectionRange = SelectionRange
  { srLine :: !Int
  , srCol :: !Int
  , srEndLine :: !Int
  , srEndCol :: !Int
  } deriving (Eq, Show)

-- | One linked-editing response: the word under the cursor plus every
-- same-word occurrence start @(line, col)@ in the owning file,
-- sorted. See Note [Slice 15 folding, selection, linked editing and
-- workspace diagnostics].
data LinkedEdit = LinkedEdit
  { leWord :: !String
  , leRanges :: ![(Int, Int)]
  } deriving (Eq, Show)

-- | Foldable regions of one home file: one @region@ fold per
-- multi-line binder window, sorted by @(startLine, endLine)@. An
-- unknown file refuses fail-closed. Pure query. See Note [Slice 15
-- folding, selection, linked editing and workspace diagnostics].
workspaceFoldingRanges :: Workspace -> FileId -> Either String [FoldingRange]
workspaceFoldingRanges ws f = case Map.lookup f (wsFiles ws) of
  Nothing -> Left "folding-unknown-file: unknown file"
  Just srv -> Right (singleFoldingRanges srv)

-- | Foldable regions of one server: multi-line binder windows only.
-- See Note [Slice 15 folding, selection, linked editing and workspace
-- diagnostics].
singleFoldingRanges :: ServerState -> [FoldingRange]
singleFoldingRanges srv =
  sortBy (comparing frKey)
  [FoldingRange s e "region"
  | n <- Map.keys (wDecls (srvWorld srv))
  , Just (s, e) <- [declRangeOf srv n]
  , s < e]
  where
    frKey :: FoldingRange -> (Int, Int)
    frKey r = (frStartLine r, frEndLine r)

-- | First non-trivia token covering a cursor, or 'Nothing' on
-- whitespace, past the end of the line, or dead lines. Tokens carry
-- their own coordinates, so the probe is total. See Note [Slice 15
-- folding, selection, linked editing and workspace diagnostics].
tokAt :: ServerState -> Int -> Int -> Maybe Tok
tokAt srv l c = case covering of
  (t : _rest) -> Just t
  [] -> Nothing
  where
    covering =
      [t | ch <- docChunks (srvDoc srv)
         , t <- chunkToks ch
         , not (isTriviaTok t)
         , tokLine t == l
         , tokCol t <= c
         , c < tokCol t + max 1 (length (tokText t))]

-- | Identifier under a cursor, or 'Nothing' on non-identifiers and
-- dead positions. See Note [Slice 15 folding, selection, linked
-- editing and workspace diagnostics].
wordAt :: ServerState -> Int -> Int -> Maybe String
wordAt srv l c = case tokAt srv l c of
  Just t -> case tokKind t of
    TkIdent w -> Just w
    _other -> Nothing
  Nothing -> Nothing

-- | Every same-word occurrence start in one server, sorted and
-- duplicate-free. See Note [Slice 15 folding, selection, linked
-- editing and workspace diagnostics].
wordRanges :: ServerState -> String -> [(Int, Int)]
wordRanges srv w =
  sort (orderedNub [(tokLine t, tokCol t)
                   | ch <- docChunks (srvDoc srv)
                   , t <- chunkToks ch
                   , hits t])
  where
    hits :: Tok -> Bool
    hits t = case tokKind t of
      TkIdent w2 -> w2 == w
      _other -> False

-- | Selection chain over the opened document: the innermost token
-- span first, then the owning binder's declaration window (mirroring
-- 'chunkSpan' columns). Unknown files, invalid positions and cursors
-- on no token refuse fail-closed. Pure query. See Note [Slice 15
-- folding, selection, linked editing and workspace diagnostics].
singleSelectionRanges :: ServerState -> FileId -> Int -> Int
                     -> Either String [SelectionRange]
singleSelectionRanges srv file l c
  | file /= srvFile srv = Left "select-unknown-file: unknown file"
  | not (validPos l c) = Left "select-bad-position: invalid position"
  | otherwise = case tokAt srv l c of
      Nothing -> Left "select-no-symbol: no symbol at cursor"
      Just t -> Right (tokenRange t : outer)
  where
    tokenRange :: Tok -> SelectionRange
    tokenRange t = SelectionRange (tokLine t) (tokCol t)
                                 (tokLine t)
                                 (tokCol t + max 1 (length (tokText t)))
    outer :: [SelectionRange]
    outer = case stabCursor (srvIndex srv) file l c of
      Just n -> case declRangeOf srv (symBinder srv n) of
        Just (s, e) -> [SelectionRange s 0 e 1000]
        Nothing -> []
      Nothing -> []

-- | Selection chain across home modules: the cursor resolves in the
-- owning file's index, like 'workspaceDefinition'. Same fail-closed
-- taxonomy with a @select-@ prefix. Pure query. See Note [Slice 15
-- folding, selection, linked editing and workspace diagnostics].
workspaceSelectionRanges :: Workspace -> FileId -> Int -> Int
                        -> Either String [SelectionRange]
workspaceSelectionRanges ws f l c = case Map.lookup f (wsFiles ws) of
  Nothing -> Left "select-unknown-file: unknown file"
  Just srv -> singleSelectionRanges srv f l c

-- | Linked-editing ranges over the opened document: the identifier
-- under the cursor plus every same-word occurrence start in the
-- owning file. Unknown files, invalid positions and cursors on
-- non-identifiers refuse fail-closed. Pure query. See Note [Slice 15
-- folding, selection, linked editing and workspace diagnostics].
singleLinkedEdit :: ServerState -> FileId -> Int -> Int
                 -> Either String LinkedEdit
singleLinkedEdit srv file l c
  | file /= srvFile srv = Left "linked-unknown-file: unknown file"
  | not (validPos l c) = Left "linked-bad-position: invalid position"
  | otherwise = case wordAt srv l c of
      Nothing -> Left "linked-no-word: no identifier at cursor"
      Just w -> Right (LinkedEdit w (wordRanges srv w))

-- | Linked-editing ranges across home modules, resolved in the owning
-- file like 'workspaceDefinition'. Same fail-closed taxonomy with a
-- @linked-@ prefix. Pure query. See Note [Slice 15 folding, selection,
-- linked editing and workspace diagnostics].
workspaceLinkedEditingRanges :: Workspace -> FileId -> Int -> Int
                            -> Either String LinkedEdit
workspaceLinkedEditingRanges ws f l c = case Map.lookup f (wsFiles ws) of
  Nothing -> Left "linked-unknown-file: unknown file"
  Just srv -> singleLinkedEdit srv f l c

-- | Deterministic diagnostic order: @(file, line, message)@. Every
-- push and every delta carries this order, so rapid sequences replay
-- identically. See Note [Slice 15 folding, selection, linked editing
-- and workspace diagnostics].
sortDiagItems :: [(FileId, Int, String)] -> [(FileId, Int, String)]
sortDiagItems = sort

-- | Diff two diagnostic snapshots into sorted @(removed, added)@
-- sets. Inputs need not be ordered. See Note [Slice 15 folding,
-- selection, linked editing and workspace diagnostics].
workspaceDiagDelta :: [(FileId, Int, String)] -> [(FileId, Int, String)]
                  -> ([(FileId, Int, String)], [(FileId, Int, String)])
workspaceDiagDelta old new =
  let setOld = Set.fromList old
      setNew = Set.fromList new
  in (sort (Set.toList (setOld Set.\\ setNew))
     ,sort (Set.toList (setNew Set.\\ setOld)))

-- | Coalesce a rapid @didChange@ snapshot sequence into one net
-- snapshot: the last snapshot wins per file, files union in 'FileId'
-- order, items sort deterministically. Bounded single pass: only the
-- net snapshot is retained, never the per-batch history. See Note
-- [Slice 15 folding, selection, linked editing and workspace
-- diagnostics].
coalesceDiagBatches :: [[(FileId, Int, String)]]
                    -> [(FileId, Int, String)]
coalesceDiagBatches batches =
  sortDiagItems (concatMap (latestFor batches) files)
  where
    files :: [FileId]
    files = sort (orderedNub [f | b <- batches, (f, _l, _m) <- b])
    latestFor :: [[(FileId, Int, String)]] -> FileId
              -> [(FileId, Int, String)]
    latestFor bs f = case reverse [b | b <- bs, mentions b] of
      (b : _rest) -> [(g, l, m) | (g, l, m) <- b, g == f]
      [] -> []
      where
        mentions :: [(FileId, Int, String)] -> Bool
        mentions b = any (\(g, _l, _m) -> g == f) b

-- | Content hash of a diagnostic snapshot for @resultId@: lowercase
-- hex over the sorted items. See Note [Slice 15 folding, selection,
-- linked editing and workspace diagnostics] and
-- Note [SHA-256 diagnostic tags].
workspaceDiagResultId :: [(FileId, Int, String)] -> String
workspaceDiagResultId items =
  "diag-" ++ epochFingerprint 0 "" (show (sort items))

-- | Workspace diagnostic report for @workspace/diagnostic@: the
-- deterministically ordered items over the workspace (or one scoped
-- file) plus the content @resultId@. A matching @previousResultId@
-- coalesces to an empty item list with the same id (bounded: nothing
-- is resent). An unknown scope refuses fail-closed. Pure query. See
-- Note [Slice 15 folding, selection, linked editing and workspace
-- diagnostics].
workspaceDiagnosticReport :: Workspace -> Maybe FileId -> Maybe String
                         -> Either String ([(FileId, Int, String)], String)
workspaceDiagnosticReport ws mScope mPrev = case mScope of
  Just f -> case Map.lookup f (wsFiles ws) of
    Nothing -> Left "diag-unknown-file: unknown file"
    Just _srv -> Right (answer (workspaceDiagnosticsFor ws (Just f)))
  Nothing -> Right (answer (workspaceDiagnostics ws))
  where
    answer :: [(FileId, Int, String)] -> ([(FileId, Int, String)], String)
    answer items =
      let ordered = sortDiagItems items
          cur = workspaceDiagResultId ordered
      in case mPrev of
           Just prev | prev == cur -> ([], cur)
           _otherwise -> (ordered, cur)

-- | Incremental cross-module invalidation for one edited file: the
-- ABI-gated dirty set ('workspaceDirtyFiles') plus the refreshed
-- diagnostics over exactly those files, in deterministic order. A
-- signature-frozen edit rechecks only the edited file; a signature
-- change cascades through every transitive importer. An unknown file
-- plans nothing. Pure query. See Note [Slice 15 folding, selection,
-- linked editing and workspace diagnostics].
workspaceInvalidate :: Workspace -> FileId -> Bool
                   -> ([FileId], [(FileId, Int, String)])
workspaceInvalidate ws f sigChanged = case Map.lookup f (wsFiles ws) of
  Nothing -> ([], [])
  Just _srv ->
    let dirty = workspaceDirtyFiles ws f sigChanged
    in (dirty, sortDiagItems (workspaceRefreshDiagnostics ws dirty))

-- | Validate and apply one line-span text edit to a home file: the
-- 'workspaceEditFile' incremental path with a conservative cascade
-- (a text edit is interface-opaque, so every transitive importer
-- rechecks). The span is half-open @[startLine, endLine)@, matching
-- 'applyEdit' (so @endLine == startLine@ inserts and
-- @endLine == startLine + 1@ replaces one line). Unknown files and
-- malformed ranges (non-positive lines, negative columns, an end
-- before the start) refuse fail-closed with the workspace unchanged.
-- See Note [Slice 15 folding, selection, linked editing and workspace
-- diagnostics].
workspaceApplyIncrementalEdit :: Workspace -> FileId -> Int -> Int -> Int
                             -> Int -> [String]
                             -> Either String ([FileId], Workspace)
workspaceApplyIncrementalEdit ws f sl sc el ec newLs =
  case Map.lookup f (wsFiles ws) of
    Nothing -> Left "edit-unknown-file: unknown file"
    Just _srv
      | not (validRange sl sc el ec) ->
          Left "edit-bad-range: invalid range"
      | otherwise ->
          let ws2 = workspaceEditFile ws f sl el newLs
          in Right (workspaceDirtyFiles ws2 f True, ws2)

-- | Canonical decimal 'FileId': digits only, no sign, no leading
-- whitespace, no leading zero (except the single @0@), and within
-- the 'FileId' range. The previous 'reads'-based parse wrapped
-- out-of-range input (@file://99999999999999999999999@ aliased file
-- @4135583743@) and accepted alias spellings (@file://01@, @file:// 1@)
-- for a different real file -- a workspace-isolation hole: a forged
-- or overflowing URI reached another file's handlers. Total: every
-- malformed spelling is 'Nothing', never a wrapped alias.
strictFileId :: String -> Maybe FileId
strictFileId s
  | null s = Nothing
  | not (all isDigit s) = Nothing
  | length s > 1 && take 1 s == "0" = Nothing
  | n > 4294967295 = Nothing
  | otherwise = Just (fromIntegral n)
  where
    n = goDigits 0 s
    goDigits :: Integer -> String -> Integer
    goDigits acc [] = acc
    goDigits acc (c : cs) =
      let acc' = acc * 10 + toInteger (ord c - ord '0')
      in acc' `seq` goDigits acc' cs

-- | Parse a @file://N@ request URI to a 'FileId'. Anything else
-- (missing prefix, non-canonical or out-of-range suffix, see
-- 'strictFileId') is 'Nothing': the caller refuses it as an unknown
-- file. See Note [Slice 15 folding, selection, linked editing and
-- workspace diagnostics].
parseFileUri :: String -> Maybe FileId
parseFileUri s = case splitAt 7 s of
  ("file://", rest) -> strictFileId rest
  _noScheme -> Nothing

-- | Request file resolution: an explicit @uri@ wins over the legacy
-- numeric @file@ field (defaulting to the opened file). An
-- unparseable URI resolves to 'Nothing' (unknown file). See Note
-- [Slice 15 folding, selection, linked editing and workspace
-- diagnostics].
resolveReqFile :: ServerState -> JVal -> Maybe FileId
resolveReqFile srv v = case optStr v "uri" of
  Just u -> parseFileUri u
  Nothing -> Just (fromIntegral
                    (fromMaybe (fromIntegral (srvFile srv)) (optInt v "file")))

-- | @textDocument/foldingRange@: the opened document's folds, or a
-- structured @-32602@ refusal for an unknown file. See Note [Slice 15
-- folding, selection, linked editing and workspace diagnostics].
foldingResp :: ServerState -> JVal -> String
foldingResp srv msg =
  let rid = reqId msg
  in case resolveReqFile srv msg of
       Just f | f == srvFile srv ->
         respOk rid (foldingJson (singleFoldingRanges srv))
       _otherwise ->
         respErr rid (-32602) "folding-unknown-file: unknown file"

-- | Render one fold list LSP-shaped. See Note [Slice 15 folding,
-- selection, linked editing and workspace diagnostics].
foldingJson :: [FoldingRange] -> String
foldingJson rs =
  "{\"ranges\":[" ++ intercalate "," (map item rs) ++ "]}"
  where
    item :: FoldingRange -> String
    item r = "{\"startLine\":" ++ show (frStartLine r)
             ++ ",\"endLine\":" ++ show (frEndLine r)
             ++ ",\"kind\":\"" ++ jsonEscape (frKind r) ++ "\"}"

-- | @textDocument/selectionRange@: the innermost-first chain with an
-- LSP @parent@ spine, or a structured @-32602@ refusal. See Note
-- [Slice 15 folding, selection, linked editing and workspace
-- diagnostics].
selectionResp :: ServerState -> JVal -> String
selectionResp srv msg =
  let rid = reqId msg
      l = fromMaybe 0 (optInt msg "line")
      c = fromMaybe 0 (optInt msg "col")
  in case resolveReqFile srv msg of
       Just f | f == srvFile srv -> case singleSelectionRanges srv f l c of
         Right chain -> respOk rid (selectionJson chain)
         Left err -> respErr rid (-32602) err
       _otherwise ->
         respErr rid (-32602) "select-unknown-file: unknown file"

-- | Render one selection chain innermost-first with an LSP @parent@
-- spine. See Note [Slice 15 folding, selection, linked editing and
-- workspace diagnostics].
selectionJson :: [SelectionRange] -> String
selectionJson [] = "{\"selections\":[]}"
selectionJson (r : rs) = "{\"selections\":[" ++ nest (r : rs) ++ "]}"
  where
    nest :: [SelectionRange] -> String
    nest [] = "null"
    nest (x : xs) =
      "{\"startLine\":" ++ show (srLine x)
      ++ ",\"startCol\":" ++ show (srCol x)
      ++ ",\"endLine\":" ++ show (srEndLine x)
      ++ ",\"endCol\":" ++ show (srEndCol x)
      ++ parent xs ++ "}"
    parent :: [SelectionRange] -> String
    parent [] = ""
    parent (y : ys) = ",\"parent\":" ++ nest (y : ys)

-- | @textDocument/linkedEditingRange@: the word plus its ranges, or
-- a structured @-32602@ refusal. See Note [Slice 15 folding, selection,
-- linked editing and workspace diagnostics].
linkedResp :: ServerState -> JVal -> String
linkedResp srv msg =
  let rid = reqId msg
      l = fromMaybe 0 (optInt msg "line")
      c = fromMaybe 0 (optInt msg "col")
  in case resolveReqFile srv msg of
       Just f | f == srvFile srv -> case singleLinkedEdit srv f l c of
         Right le -> respOk rid (linkedJson le)
         Left err -> respErr rid (-32602) err
       _otherwise ->
         respErr rid (-32602) "linked-unknown-file: unknown file"

-- | Render one linked-editing response LSP-shaped. See Note [Slice 15
-- folding, selection, linked editing and workspace diagnostics].
linkedJson :: LinkedEdit -> String
linkedJson le =
  "{\"ranges\":[" ++ intercalate "," (map item (leRanges le)) ++ "]"
  ++ ",\"wordPattern\":\"" ++ jsonEscape (leWord le) ++ "\"}"
  where
    item :: (Int, Int) -> String
    item (l, c) =
      "{\"startLine\":" ++ show l ++ ",\"startCol\":" ++ show c
      ++ ",\"endLine\":" ++ show l
      ++ ",\"endCol\":" ++ show (c + length (leWord le)) ++ "}"

-- | @workspace/diagnostic@: the deterministically ordered items plus
-- the content @resultId@ over the opened document (or its file
-- scope), coalescing to empty items on a matching
-- @previousResultId@. Unknown scopes refuse fail-closed. See Note
-- [Slice 15 folding, selection, linked editing and workspace
-- diagnostics].
workspaceDiagnosticResp :: ServerState -> JVal -> String
workspaceDiagnosticResp srv msg =
  let rid = reqId msg
      single = Workspace (Map.singleton (srvFile srv) srv)
                         Map.empty Map.empty Map.empty Set.empty
      scope = case optStr msg "uri" of
        Just u -> case parseFileUri u of
          Just f -> Right (Just f)
          Nothing -> Left "diag-unknown-file: unknown file"
        Nothing -> case optInt msg "file" of
          Just n -> Right (Just (fromIntegral n))
          Nothing -> Right Nothing
  in case scope of
       Left err -> respErr rid (-32602) err
       Right mScope -> case mScope of
         Just f | f /= srvFile srv ->
           respErr rid (-32602) "diag-unknown-file: unknown file"
         _otherwise -> case workspaceDiagnosticReport single mScope
                                                    (optStr msg "previousResultId") of
           Right (items, cur) -> respOk rid (diagReportJson items cur)
           Left err -> respErr rid (-32602) err

-- | Render one diagnostic report: items plus @resultId@. See Note
-- [Slice 15 folding, selection, linked editing and workspace
-- diagnostics].
diagReportJson :: [(FileId, Int, String)] -> String -> String
diagReportJson items cur =
  "{\"items\":[" ++ intercalate "," (map ditem items) ++ "]"
  ++ ",\"resultId\":\"" ++ jsonEscape cur ++ "\"}"
  where
    ditem :: (FileId, Int, String) -> String
    ditem (f, l, m) =
      "{\"file\":" ++ show f ++ ",\"line\":" ++ show l
      ++ ",\"message\":\"" ++ jsonEscape m ++ "\"}"

-- Note [Slice 17 cross-module navigation with exact ranges]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'workspaceDefinitionRangesAt' answers @textDocument/definition@
-- across home modules with exact source 'Range's (start and end),
-- routed through the binder directory ('wsDefFile') exactly like
-- 'workspaceDefinition', so a qualified @Mod.name@ use site resolves
-- through the real import map ('importsOf' over the requesting
-- file's lines, 'wsModFile' for the module directory) and the
-- transitive dependency shards: only modules reachable through the
-- import graph are consulted, and files with no home definition are
-- never touched ('Map.lookup' probes only, no unbuilt-module
-- side effects). Unknown files, invalid positions and dead positions
-- answer @[]@ (fail closed, never a partial cross-file guess).
-- 'workspaceReferencesToggled' answers @textDocument/references@
-- with the @context.includeDeclaration@ toggle: the declaration spans
-- join the answer exactly when the flag is set (defaulting to
-- included), reference sites union across every file's index (own
-- plus linked foreign occurrence rows), sorted deterministically by
-- @(file, startLine, startCol)@ and bounded by 'slice17MaxRefs';
-- unknown files, invalid positions and dead positions answer @[]@,
-- and a references query never mutates the workspace (incremental
-- edits invalidate minimally through 'workspaceEditFile', which
-- re-links exactly the edited module's importers).
-- 'workspaceSymbolSearch' answers @workspace/symbol@ over indexed
-- exported and top-level home declarations: a binder matches when
-- the query is a substring or an ordered subsequence (fuzzy) of its
-- name, each hit carries its data-driven kind ('symKindOf'),
-- defining location and container module name, the answer sorts
-- deterministically by @(binder, file, line, col)@ and is bounded by
-- the caller cap clamped to 'slice17SymbolCap'. An empty or
-- whitespace-only query, a non-positive cap and a stale generation
-- answer @[]@ (fail closed, never a match-everything listing).
-- 'workspaceResolveQualified' resolves a possibly qualified
-- spelling from a requesting file: a bare name resolves through the
-- binder directory, a @Mod.name@ spelling additionally requires the
-- qualifier to name the defining module and the requesting file to
-- import it (or share it), otherwise 'Nothing'. All five pure
-- queries share the single-file engines ('singleDefinitionRanges',
-- 'singleReferencesToggled', 'singleSymbolSearch') with the stdio
-- JSON loop, so the wire and the workspace agree byte-for-byte.
--
-- See Note [Slice 17 cross-module navigation with exact ranges] at
-- 'slice17SymbolCap', 'workspaceDefinitionRangesAt',
-- 'workspaceReferencesToggled', 'workspaceSymbolSearch',
-- 'workspaceResolveQualified', 'workspaceEpoch',
-- 'workspaceDefinitionRangesGen', 'workspaceReferencesGen' and
-- 'workspaceSymbolSearchGen'.

-- | Bounded @workspace/symbol@ answer cap: larger requests clamp to
-- this many items. See Note [Slice 17 cross-module navigation with
-- exact ranges].
slice17SymbolCap :: Int
slice17SymbolCap = 100

-- | Bounded @textDocument/references@ answer size: larger answers
-- truncate deterministically after sorting. See Note [Slice 17
-- cross-module navigation with exact ranges].
slice17MaxRefs :: Int
slice17MaxRefs = 1000

-- | Goto-definition across the workspace with exact ranges:
-- @(defining file, startLine, startCol, endLine, endCol)@ for the
-- cursor's symbol, routed through the binder directory to the
-- defining file's deterministic definition spans. Unknown files,
-- invalid positions and dead positions answer @[]@ (fail closed).
-- See Note [Slice 17 cross-module navigation with exact ranges].
workspaceDefinitionRangesAt :: Workspace -> FileId -> Int -> Int
                           -> [(FileId, Int, Int, Int, Int)]
workspaceDefinitionRangesAt ws f l c
  | not (validPos l c) = []
  | otherwise = case Map.lookup f (wsFiles ws) of
      Nothing -> []
      Just srv -> case cursorNode srv f l c of
        Nothing -> []
        Just n -> case Map.lookup (symBinder srv n) (wsDefFile ws) of
          Nothing -> []
          Just df -> case Map.lookup df (wsFiles ws) of
            Nothing -> []
            Just dsrv -> case binderHeadingSpans dsrv (symBinder srv n) of
              [] -> [(gf, spanStartLine s, spanStartCol s
                      , spanEndLine s, spanEndCol s)
                    | (gf, s) <- sortedDefSpans (srvIndex dsrv) (nodeSym n)]
              hs -> [(df, sl, sc, el, ec) | (sl, sc, el, ec) <- hs]

-- | Find-references across the workspace with the declaration
-- toggle: @(file, startLine, startCol, endLine, endCol)@ over every
-- reference site, plus the defining spans exactly when the flag is
-- set, sorted by @(file, startLine, startCol)@ and bounded by
-- 'slice17MaxRefs'. Declaration spans render as their full range;
-- use sites render as single-token ranges. Unknown files, invalid
-- positions and dead positions answer @[]@ (fail closed). Pure
-- query: the workspace is never mutated. See Note [Slice 17
-- cross-module navigation with exact ranges].
workspaceReferencesToggled :: Workspace -> FileId -> Int -> Int -> Bool
                          -> [(FileId, Int, Int, Int, Int)]
workspaceReferencesToggled ws f l c includeDecl
  | not (validPos l c) = []
  | otherwise = case Map.lookup f (wsFiles ws) of
      Nothing -> []
      Just srv -> case cursorNode srv f l c of
        Nothing -> []
        Just n ->
          let sym = nodeSym n
              decls
                | includeDecl =
                    [(gf, spanStartLine s, spanStartCol s
                        , spanEndLine s, spanEndCol s)
                    | (gf, s) <- concatMap
                        (\(_g, s2) -> sortedDefSpans (srvIndex s2) sym)
                        (Map.toList (wsFiles ws))]
                | otherwise = []
              uses = [(g2, spanStartLine s, spanStartCol s
                       , spanEndLine s, spanEndCol s)
                     | (g2, s) <- concatMap
                         (\(_g, s2) -> lookupSpans (srvIndex s2) sym)
                         (Map.toList (wsFiles ws))
                     , not (isChunkSpan s)]
          in take slice17MaxRefs (sort (orderedNub (decls ++ uses)))

-- | Ordered-subsequence (fuzzy) match: every query character appears
-- in the candidate in order. Empty queries never match (the caller
-- refuses them first). See Note [Slice 17 cross-module navigation
-- with exact ranges].
fuzzyMatch :: String -> String -> Bool
fuzzyMatch [] _cand = True
fuzzyMatch _q [] = False
fuzzyMatch (q : qs) (c : cs)
  | q == c = fuzzyMatch qs cs
  | otherwise = fuzzyMatch (q : qs) cs

-- | Home-workspace symbol search: @(defining file, binder, kind,
-- line, col, container module)@ for every home binder matching the
-- query by substring or fuzzy order, sorted by @(binder, file, line,
-- col)@ and bounded by the caller cap clamped to
-- 'slice17SymbolCap'. An empty query or a non-positive cap answers
-- @[]@ (fail closed). See Note [Slice 17 cross-module navigation
-- with exact ranges].
workspaceSymbolSearch :: Workspace -> String -> Int
                     -> [(FileId, String, Int, Int, Int, String)]
workspaceSymbolSearch ws q cap
  | null q = []
  | cap <= 0 = []
  | otherwise =
      let lim = min cap slice17SymbolCap
          binders = sort (orderedNub (Map.keys (wsDefFile ws)))
          hits = [(f, b, k, sl, sc, m)
                 | b <- binders
                 , q `isInfixOf` b || fuzzyMatch q b
                 , Just (f, sl, sc, k, m) <- [symbolHit ws b]]
      in take lim hits
  where
    symbolHit :: Workspace -> String
              -> Maybe (FileId, Int, Int, Int, String)
    symbolHit ws2 b2 = case Map.lookup b2 (wsDefFile ws2) of
      Nothing -> Nothing
      Just df -> case Map.lookup df (wsFiles ws2) of
        Nothing -> Nothing
        Just dsrv -> case sortedDefSpans (srvIndex dsrv)
                                          (mkSym (docName (srvDoc dsrv)) b2) of
          ((gf, s) : _rest) -> Just (gf, spanStartLine s, spanStartCol s
                                    , symKindOf dsrv b2, docName (srvDoc dsrv))
          [] -> Nothing

-- | Resolve a possibly module-qualified spelling from a requesting
-- file: @(defining file, line, col)@ for the target binder. A bare
-- name resolves through the binder directory; a @Mod.name@
-- spelling additionally requires the qualifier to name the defining
-- module and the requesting file to import it (or share it).
-- 'Nothing' for unknown files, unimported qualifiers and binders
-- with no home definition. See Note [Slice 17 cross-module
-- navigation with exact ranges].
workspaceResolveQualified :: Workspace -> FileId -> String
                         -> Maybe (FileId, Int, Int)
workspaceResolveQualified ws f spelling = case Map.lookup f (wsFiles ws) of
  Nothing -> Nothing
  Just srv -> case splitQualified spelling of
    (Nothing, b) -> homeStart b
    (Just q, b) -> case Map.lookup b (wsDefFile ws) of
      Nothing -> Nothing
      Just df -> case Map.lookup df (wsFiles ws) of
        Nothing -> Nothing
        Just dsrv
          | docName (srvDoc dsrv) /= q -> Nothing
          | docName (srvDoc srv) /= q
            && q `notElem` importsOf (unlines (docLines (srvDoc srv))) ->
              Nothing
          | otherwise -> homeStart b
  where
    homeStart :: String -> Maybe (FileId, Int, Int)
    homeStart b = case Map.lookup b (wsDefFile ws) of
      Nothing -> Nothing
      Just df -> case Map.lookup df (wsFiles ws) of
        Nothing -> Nothing
        Just dsrv -> case sortedDefStarts (srvIndex dsrv)
                                              (mkSym (docName (srvDoc dsrv)) b) of
          ((gf, sl, sc) : _rest) -> Just (gf, sl, sc)
          [] -> Nothing

-- | Workspace epoch: the maximum checker epoch across files (@0@
-- when empty). Generation-guarded queries refuse clients behind it.
-- See Note [Slice 17 cross-module navigation with exact ranges].
workspaceEpoch :: Workspace -> Int
workspaceEpoch ws = case [wEpoch (srvWorld s) | s <- Map.elems (wsFiles ws)] of
  [] -> 0
  eps -> foldr max 0 eps

-- | Generation-guarded exact definition: a stale client generation
-- refuses with @stale generation K (current G)@ and mutates nothing.
-- See Note [Slice 17 cross-module navigation with exact ranges].
workspaceDefinitionRangesGen :: Workspace -> Int -> FileId -> Int -> Int
                            -> Either String [(FileId, Int, Int, Int, Int)]
workspaceDefinitionRangesGen ws known f l c
  | known /= workspaceEpoch ws =
      Left ("stale generation " ++ show known
            ++ " (current " ++ show (workspaceEpoch ws) ++ ")")
  | otherwise = Right (workspaceDefinitionRangesAt ws f l c)

-- | Generation-guarded references with the declaration toggle.
-- See Note [Slice 17 cross-module navigation with exact ranges].
workspaceReferencesGen :: Workspace -> Int -> FileId -> Int -> Int -> Bool
                      -> Either String [(FileId, Int, Int, Int, Int)]
workspaceReferencesGen ws known f l c includeDecl
  | known /= workspaceEpoch ws =
      Left ("stale generation " ++ show known
            ++ " (current " ++ show (workspaceEpoch ws) ++ ")")
  | otherwise = Right (workspaceReferencesToggled ws f l c includeDecl)

-- | Generation-guarded symbol search with a caller cap.
-- See Note [Slice 17 cross-module navigation with exact ranges].
workspaceSymbolSearchGen :: Workspace -> Int -> String -> Int
                        -> Either String [(FileId, String, Int, Int, Int, String)]
workspaceSymbolSearchGen ws known q cap
  | known /= workspaceEpoch ws =
      Left ("stale generation " ++ show known
            ++ " (current " ++ show (workspaceEpoch ws) ++ ")")
  | null q = Left "symbol-bad-query: workspace/symbol needs a non-empty query"
  | cap <= 0 = Left "symbol-bad-query: workspace/symbol needs a positive limit"
  | otherwise = Right (workspaceSymbolSearch ws q cap)

-- | Single-file exact definition ranges for the stdio loop:
-- @(startLine, startCol, endLine, endCol)@ over the defining spans
-- of the cursor's symbol. Fail closed with @[]@. See Note [Slice 17
-- cross-module navigation with exact ranges].
singleDefinitionRanges :: ServerState -> FileId -> Int -> Int
                      -> [(Int, Int, Int, Int)]
singleDefinitionRanges srv file l c
  | file /= srvFile srv = []
  | not (validPos l c) = []
  | otherwise = case cursorNode srv file l c of
      Nothing -> []
      Just n -> case binderHeadingSpans srv (symBinder srv n) of
        [] -> sort (orderedNub
                  [(spanStartLine s, spanStartCol s
                   , spanEndLine s, spanEndCol s)
                  | s <- lookupDef (srvIndex srv) (nodeSym n)])
        hs -> hs

-- | Single-file references with the declaration toggle for the
-- stdio loop: reference sites always, defining spans exactly when
-- the flag is set, sorted and bounded by 'slice17MaxRefs'. Fail
-- closed with @[]@. See Note [Slice 17 cross-module navigation with
-- exact ranges].
singleReferencesToggled :: ServerState -> FileId -> Int -> Int -> Bool
                       -> [(Int, Int, Int, Int)]
singleReferencesToggled srv file l c includeDecl
  | file /= srvFile srv = []
  | not (validPos l c) = []
  | otherwise = case cursorNode srv file l c of
      Nothing -> []
      Just n ->
        let sym = nodeSym n
            decls
              | includeDecl =
                  [(spanStartLine s, spanStartCol s
                   , spanEndLine s, spanEndCol s)
                  | s <- lookupDef (srvIndex srv) sym]
              | otherwise = []
            uses = [(spanStartLine s, spanStartCol s
                     , spanEndLine s, spanEndCol s)
                    | (_g, s) <- lookupSpans (srvIndex srv) sym
                    , not (isChunkSpan s)]
        in take slice17MaxRefs (sort (orderedNub (decls ++ uses)))

-- | Single-file symbol search for the stdio loop: @(binder, kind,
-- line, col, container)@ over the file's own binders matching by
-- substring or fuzzy order, sorted by @(binder, line, col)@ and
-- bounded by the caller cap clamped to 'slice17SymbolCap'. An empty
-- query or a non-positive cap answers @[]@. See Note [Slice 17
-- cross-module navigation with exact ranges].
singleSymbolSearch :: ServerState -> String -> Int
                  -> [(String, Int, Int, Int, String)]
singleSymbolSearch srv q cap
  | null q = []
  | cap <= 0 = []
  | otherwise =
      let lim = min cap slice17SymbolCap
          modName = docName (srvDoc srv)
          binders = sort [b | b <- Map.keys (wDecls (srvWorld srv))
                            , q `isInfixOf` b || fuzzyMatch q b]
      in take lim [(b, symKindOf srv b, sl, sc, modName)
                  | b <- binders
                  , (sl, sc) <- take 1 (startsIn srv b)]

-- | @textDocument/incrementalEdit@: validate one line-span edit over
-- the opened document ('validRange'), rebuild its shards and push
-- @publishDiagnostics@, acking @{"applied":true}@. Unknown files and
-- malformed spans refuse with @-32602@ and leave the document
-- untouched (no push). See Note [Slice 15 folding, selection, linked
-- editing and workspace diagnostics].
incrementalEditResp :: ServerState -> JVal -> (ServerState, [String])
incrementalEditResp srv msg =
  let rid = reqId msg
  in case resolveReqFile srv msg of
       Just f | f == srvFile srv ->
         let mSl = optInt msg "startLine"
             sl = fromMaybe 0 mSl
             el = fromMaybe 0 (optInt msg "endLine")
             sc = fromMaybe 0 (optInt msg "startCol")
             ec = fromMaybe 0 (optInt msg "endCol")
             txt = fromMaybe "" (optStr msg "text")
         in if mSl /= Nothing && validRange sl sc el ec
            then
              let (doc', _stats) = applyEdit (srvDoc srv) sl el (lines txt)
                  srv' = refreshWorld (srvDoc srv) (srv { srvDoc = doc' })
                  body = "{\"uri\":\"file://1\",\"diagnostics\":["
                         ++ intercalate ","
                              (map diagJson (srvDiags srv')) ++ "]}"
                  ack = case jField msg "id" of
                    Just v -> case jInt v of
                      Just i -> [respOk i "{\"applied\":true}"]
                      Nothing -> []
                    Nothing -> []
              in (srv', notif "textDocument/publishDiagnostics" body : ack)
            else (srv, [respErr rid (-32602) "edit-bad-range: invalid range"])
       _otherwise -> (srv, [respErr rid (-32602)
                                     "edit-unknown-file: unknown file"])

-- Note [Slice 18 cross-module rename WorkspaceEdit, highlights and lenses]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Slice 18 closes the rename loop over the Slice 17 cross-module
-- navigation index and adds the two remaining read-only views, all
-- fail-closed and generation-gated:
--
-- * 'workspacePrepareRenameGen' and 'workspaceRenameGen' are the
--   generation-gated twins of 'workspacePrepareRename' and
--   'workspaceRename': a @known@ epoch that disagrees with
--   'workspaceEpoch' refuses @stale generation K (current G)@ before
--   any resolution, so a rename planned against an older incremental
--   rebuild can never silently rewrite shifted spans. The rename plan
--   itself unions 'SidecarShard.renameEditSites' over every file's
--   index (defining spans plus every occurrence span, own and linked
--   foreign), sorted as @(file, line, col)@ starts. 'RefBadModule'
--   is the new structured refusal for dotted targets whose module
--   part is not a valid Haskell module identifier (each dot-separated
--   segment starts uppercase, the rest is alphanumerics, underscores
--   or primes): @9bad.foo@ and @lib.foo@ refuse as
--   @rename-bad-module@, while well-formed qualified targets
--   (@Lib.foo@, a move across the module boundary) keep the Slice 10
--   'RefForeign' refusal, empty/reserved/operator spellings keep
--   'RefReserved', and a new name already bound by another home
--   binder (shadow/capture) keeps 'RefCollision'. External package
--   symbols (no home definition) and boot-owned binders refuse as
--   'RefForeign'/'RefBoot' exactly as before. 'workspaceRenameEditJson'
--   renders the sorted plan as a deterministic multi-module LSP
--   'WorkspaceEdit' (@documentChanges@ grouped per file in 'FileId'
--   order with proper replace ranges), so every client applies the
--   same byte-identical edit.
-- * 'workspaceHighlightsAt' answers @textDocument/documentHighlight@
--   over the same index: defining spans carry 'Write' (@3@),
--   reference sites carry 'Read' (@2@), sorted, so the cursor's
--   declaration and every use light up deterministically.
-- * 'workspaceCodeLens18' answers the Slice 18 code lenses over one
--   file's declarations: a @refs: N name@ reference-count lens (the
--   union of defining and reference sites across every linked file,
--   measured from the rebuilt index) plus a @: signature@ type lens,
--   sorted by @(line, title)@. The stdio 'lensJson' array is extended
--   additively with exactly these lenses: the historical @eval:@,
--   @receipt:@ and @alloc@ lenses are unchanged.
-- * 'workspaceHighlightsGen' and 'workspaceCodeLensGen' are the
--   generation-gated twins: highlights and lenses always read the
--   incrementally rebuilt index ('workspaceApplyIncrementalEdit'
--   returns the ABI-gated dirty set plus the refreshed diagnostics),
--   and a stale @known@ epoch refuses instead of reporting
--   pre-rebuild positions. Single-file twins ('singlePrepareGen',
--   'singleRenameGen', 'singleHighlightsAt', 'singleCodeLens18')
--   back the stdio loop; the @textDocument/rename@ opt-in
--   @workspaceEdit@ flag additionally serves the 'WorkspaceEdit'
--   rendering next to the historical @edits@ shape (which is kept
--   byte-identical for existing clients).
--
-- Every function here is a pure query: a refused rename, highlight or
-- lens mutates nothing by construction.
--
-- See Note [Slice 18 cross-module rename WorkspaceEdit, highlights
-- and lenses] at 'isValidModuleId', 'newNameModule',
-- 'workspacePrepareRenameGen', 'workspaceRenameGen',
-- 'workspaceRenameEditJson', 'workspaceHighlightsAt',
-- 'workspaceHighlightsGen', 'workspaceCodeLens18',
-- 'workspaceCodeLensGen', 'singlePrepareGen', 'singleRenameGen',
-- 'singleHighlightsAt', 'singleCodeLens18' and 'highlightResp'.

-- | 'True' for dot-separated Haskell module identifiers: one or more
-- segments, each starting with an uppercase letter followed by
-- alphanumerics, underscores or primes. See Note [Slice 18
-- cross-module rename WorkspaceEdit, highlights and lenses].
isValidModuleId :: String -> Bool
isValidModuleId s = case splitDots s of
  [] -> False
  (seg : rest) -> all validSeg (seg : rest)
  where
    validSeg :: String -> Bool
    validSeg (c : cs) = isUpper c && all validChar cs
    validSeg [] = False
    validChar :: Char -> Bool
    validChar c = isAlphaNum c || c == '_' || c == '\''

-- | Split a dotted spelling into its dot-separated segments (never
-- empty: the empty spelling splits to @[""]@, which no validator
-- accepts). See Note [Slice 18 cross-module rename WorkspaceEdit,
-- highlights and lenses].
splitDots :: String -> [String]
splitDots [] = [[]]
splitDots ('.' : rest) = [] : splitDots rest
splitDots (c : rest) = case splitDots rest of
  (w : ws) -> (c : w) : ws
  [] -> [[c]]

-- | Module part of a dotted rename target: all but the last segment,
-- or 'Nothing' for a bare name. See Note [Slice 18 cross-module
-- rename WorkspaceEdit, highlights and lenses].
newNameModule :: String -> Maybe String
newNameModule s = case splitDots s of
  segs@(_ : _ : _) ->
    Just (intercalate "." (take (length segs - 1) segs))
  _bare -> Nothing

-- | Generation-gated 'workspacePrepareRename': a stale @known@ epoch
-- refuses before any resolution. See Note [Slice 18 cross-module
-- rename WorkspaceEdit, highlights and lenses].
workspacePrepareRenameGen :: Workspace -> Int -> FileId -> Int -> Int
                          -> Either String (FileId, String, (Int, Int))
workspacePrepareRenameGen ws known f l c
  | known /= workspaceEpoch ws =
      Left ("stale generation " ++ show known
            ++ " (current " ++ show (workspaceEpoch ws) ++ ")")
  | otherwise = case workspacePrepareRename ws f l c of
      Left r -> Left (refusalMsg r Nothing)
      Right ok -> Right ok

-- | Generation-gated 'workspaceRename': a stale @known@ epoch refuses
-- before any resolution. See Note [Slice 18 cross-module rename
-- WorkspaceEdit, highlights and lenses].
workspaceRenameGen :: Workspace -> Int -> FileId -> Int -> Int -> String
                   -> Either String [(FileId, Int, Int)]
workspaceRenameGen ws known f l c newName
  | known /= workspaceEpoch ws =
      Left ("stale generation " ++ show known
            ++ " (current " ++ show (workspaceEpoch ws) ++ ")")
  | otherwise = case workspaceRename ws f l c newName of
      Left r -> Left (refusalMsg r (Just newName))
      Right sites -> Right sites

-- | Render a sorted rename plan as a deterministic multi-module LSP
-- 'WorkspaceEdit': @documentChanges@ grouped per file in 'FileId'
-- order, each edit carrying a proper replace range (the end column
-- advances past the renamed binder) and the new text. Lines stay in
-- the codebase 1-based convention. See Note [Slice 18 cross-module
-- rename WorkspaceEdit, highlights and lenses].
workspaceRenameEditJson :: [(FileId, Int, Int)] -> String -> String
                        -> String
workspaceRenameEditJson sites binder newName =
  "{\"documentChanges\":" ++ renameChangesArray sites binder newName ++ "}"

-- | The @documentChanges@ array of 'workspaceRenameEditJson': per-file
-- groups in 'FileId' order with proper replace ranges. Shared by the
-- workspace renderer and the stdio @workspaceEdit@ opt-in. See Note
-- [Slice 18 cross-module rename WorkspaceEdit, highlights and
-- lenses].
renameChangesArray :: [(FileId, Int, Int)] -> String -> String -> String
renameChangesArray sites binder newName =
  "[" ++ intercalate "," [fileEdit g ls | (g, ls) <- grouped] ++ "]"
  where
    files :: [FileId]
    files = orderedNub (sort [g | (g, _l, _c) <- sites])
    grouped :: [(FileId, [(Int, Int)])]
    grouped = [(g, sort [(l, c) | (g2, l, c) <- sites, g2 == g])
              | g <- files]
    fileEdit :: FileId -> [(Int, Int)] -> String
    fileEdit g ls =
      "{\"textDocument\":{\"uri\":\"" ++ fileUri g ++ "\"},\"edits\":["
      ++ intercalate "," [oneEdit l c | (l, c) <- ls] ++ "]}"
    oneEdit :: Int -> Int -> String
    oneEdit l c =
      "{\"range\":{\"start\":{\"line\":" ++ show l
      ++ ",\"character\":" ++ show c
      ++ "},\"end\":{\"line\":" ++ show l
      ++ ",\"character\":" ++ show (c + length binder)
      ++ "}},\"newText\":\"" ++ jsonEscape newName ++ "\"}"
    fileUri :: FileId -> String
    fileUri g = "file://" ++ show g

-- | Cross-module document highlights: @(file, startLine, startCol,
-- endLine, endCol, kind)@ over every file's index, defining spans as
-- 'Write' (@3@) and reference sites as 'Read' (@2@), sorted. Unknown
-- files, dead positions, invalid positions and unimported binders
-- answer @[]@ (fail closed). See Note [Slice 18 cross-module rename
-- WorkspaceEdit, highlights and lenses].
workspaceHighlightsAt :: Workspace -> FileId -> Int -> Int
                      -> [(FileId, Int, Int, Int, Int, Int)]
workspaceHighlightsAt ws f l c
  | not (validPos l c) = []
  | otherwise = case Map.lookup f (wsFiles ws) of
      Nothing -> []
      Just srv -> case cursorNode srv f l c of
        Nothing -> []
        Just n -> case Map.lookup (symBinder srv n) (wsDefFile ws) of
          Nothing -> []
          Just _df ->
            let sym = nodeSym n
                hits g s =
                  [(g, spanStartLine sp, spanStartCol sp
                   , spanEndLine sp, spanEndCol sp, 3)
                  | sp <- lookupDef (srvIndex s) sym]
                  ++ [(g, spanStartLine sp, spanStartCol sp
                       , spanEndLine sp, spanEndCol sp, 2)
                     | (_gf, sp) <- lookupSpans (srvIndex s) sym
                     , not (isChunkSpan sp)]
            in sort (orderedNub
                      (concat [hits g s
                              | (g, s) <- Map.toList (wsFiles ws)]))

-- | Generation-gated 'workspaceHighlightsAt': a stale @known@ epoch
-- refuses instead of reporting pre-rebuild positions. See Note [Slice
-- 18 cross-module rename WorkspaceEdit, highlights and lenses].
workspaceHighlightsGen :: Workspace -> Int -> FileId -> Int -> Int
                       -> Either String [(FileId, Int, Int, Int, Int, Int)]
workspaceHighlightsGen ws known f l c
  | known /= workspaceEpoch ws =
      Left ("stale generation " ++ show known
            ++ " (current " ++ show (workspaceEpoch ws) ++ ")")
  | otherwise = Right (workspaceHighlightsAt ws f l c)

-- | Slice 18 code lenses for one file: @(line, title)@ pairs with one
-- @refs: N name@ reference-count lens (defining plus reference sites
-- across every linked file, measured from the rebuilt index) and one
-- @: signature@ type lens per declaration, sorted by @(line,
-- title)@. Unknown files answer @[]@. See Note [Slice 18
-- cross-module rename WorkspaceEdit, highlights and lenses].
workspaceCodeLens18 :: Workspace -> FileId -> [(Int, String)]
workspaceCodeLens18 ws f = case Map.lookup f (wsFiles ws) of
  Nothing -> []
  Just srv ->
    sort [(declStartOf srv n, t)
         | d <- Map.elems (wDecls (srvWorld srv))
         , let n = declName d
         , t <- lensTitles srv n d]
  where
    lensTitles :: ServerState -> String -> Decl -> [String]
    lensTitles srv n d =
      let sym = mkSym (docName (srvDoc srv)) n
          nRefs = sum [length (lookupRefs (srvIndex s) sym)
                      | s <- Map.elems (wsFiles ws)]
                + length (lookupDef (srvIndex srv) sym)
          sig = fromMaybe "inferred" (declSig d)
      in ["refs: " ++ show nRefs ++ " " ++ n, ": " ++ sig]

-- | Generation-gated 'workspaceCodeLens18': a stale @known@ epoch
-- refuses instead of reporting pre-rebuild counts. See Note [Slice 18
-- cross-module rename WorkspaceEdit, highlights and lenses].
workspaceCodeLensGen :: Workspace -> Int -> FileId
                     -> Either String [(Int, String)]
workspaceCodeLensGen ws known f
  | known /= workspaceEpoch ws =
      Left ("stale generation " ++ show known
            ++ " (current " ++ show (workspaceEpoch ws) ++ ")")
  | otherwise = Right (workspaceCodeLens18 ws f)

-- | Single-file highlights for the stdio loop: @(startLine,
-- startCol, endLine, endCol, kind)@ with defining spans as 'Write'
-- (@3@) and reference sites as 'Read' (@2@), sorted. Fail closed
-- with @[]@. See Note [Slice 18 cross-module rename WorkspaceEdit,
-- highlights and lenses].
singleHighlightsAt :: ServerState -> FileId -> Int -> Int
                   -> [(Int, Int, Int, Int, Int)]
singleHighlightsAt srv file l c
  | file /= srvFile srv = []
  | not (validPos l c) = []
  | otherwise = case cursorNode srv file l c of
      Nothing -> []
      Just n ->
        let sym = nodeSym n
            defs = [(spanStartLine s, spanStartCol s
                    , spanEndLine s, spanEndCol s, 3)
                   | s <- lookupDef (srvIndex srv) sym]
            uses = [(spanStartLine s, spanStartCol s
                     , spanEndLine s, spanEndCol s, 2)
                    | (_g, s) <- lookupSpans (srvIndex srv) sym
                    , not (isChunkSpan s)]
        in sort (orderedNub (defs ++ uses))

-- | Single-file Slice 18 lenses for the stdio loop: @(line, title)@
-- pairs, one @refs: N name@ count plus one @: signature@ lens per
-- binder, sorted by @(line, title)@. See Note [Slice 18 cross-module
-- rename WorkspaceEdit, highlights and lenses].
singleCodeLens18 :: ServerState -> [(Int, String)]
singleCodeLens18 srv =
  sort [(declStartOf srv n, t)
       | d <- Map.elems (wDecls (srvWorld srv))
       , let n = declName d
       , t <- lensTitles n d]
  where
    lensTitles :: String -> Decl -> [String]
    lensTitles n d =
      let sym = mkSym (docName (srvDoc srv)) n
          nRefs = length (lookupRefs (srvIndex srv) sym)
                + length (lookupDef (srvIndex srv) sym)
          sig = fromMaybe "inferred" (declSig d)
      in ["refs: " ++ show nRefs ++ " " ++ n, ": " ++ sig]

-- | Generation-gated 'prepareSingle': a stale @known@ epoch refuses
-- before any resolution. See Note [Slice 18 cross-module rename
-- WorkspaceEdit, highlights and lenses].
singlePrepareGen :: ServerState -> Int -> FileId -> Int -> Int
                 -> Either String (String, (Int, Int))
singlePrepareGen srv known file l c
  | known /= wEpoch (srvWorld srv) =
      Left ("stale generation " ++ show known
            ++ " (current " ++ show (wEpoch (srvWorld srv)) ++ ")")
  | otherwise = case prepareSingle srv file l c of
      Left r -> Left (refusalMsg r Nothing)
      Right ok -> Right ok

-- | Generation-gated 'renameSingle': a stale @known@ epoch refuses
-- before any resolution. See Note [Slice 18 cross-module rename
-- WorkspaceEdit, highlights and lenses].
singleRenameGen :: ServerState -> Int -> FileId -> Int -> Int -> String
                -> Either String [(Int, Int)]
singleRenameGen srv known file l c newName
  | known /= wEpoch (srvWorld srv) =
      Left ("stale generation " ++ show known
            ++ " (current " ++ show (wEpoch (srvWorld srv)) ++ ")")
  | otherwise = case renameSingle srv file l c newName of
      Left r -> Left (refusalMsg r (Just newName))
      Right sites -> Right sites

-- Note [Slice 19 deterministic formatting, semantic tokens, call hierarchy and epoch history]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Slice 19 serves @textDocument/formatting@ over the single-file
-- server plus a workspace twin, without touching the Slice 10
-- rename/tokens, Slice 11 call-hierarchy or Slice 18
-- WorkspaceEdit/highlight/lens backends (their regression pins in
-- @GhcdMain --self-check@ and the Slice 19 triad hold them byte
-- still). 'singleFormatting' formats the current buffer only when
-- its parsed diagnostics are empty: a buffer with syntax errors
-- (stubs, holes, or any 'srvDiags' entry) refuses fail-closed with
-- @format-syntax-error@ and zero partial edits, so an unparsed
-- buffer is never half-rewritten. The rewrite itself is three
-- total, deterministic line rules ('formatDocument'): trailing
-- whitespace stripped, tabs expanded to two spaces, and maximal
-- runs of @import@ lines aligned on the module column (the
-- @import@/@import qualified@ keyword is padded to the run's
-- maximum keyword width with exactly one space before the module
-- name). The rules are idempotent (formatting twice is
-- byte-identical) and order-preserving otherwise. 'formattingResp'
-- serves one whole-document @TextEdit@ (@edits@ with a single
-- @(0,0)..(n,0)@ range) or a structured @-32602@ refusal for
-- unknown files (@format-unknown-file@), error buffers and stale
-- @generation@ pins; @initialize@ advertises
-- @documentFormatting@. The DAP epoch snapshot history
-- ('ReqEpochHistory' in GhcdDapEngine, served as @epochHistory@ by
-- @ghcd --dap@) and the unified @ghcd.call_hierarchy@ MCP tool
-- ('mcpCallHierarchy' in GhcdMcpTools over the exact Slice 11
-- prepare/incoming/outgoing engine) share this note: history
-- entries are immutable recorded snapshots navigated by
-- @stepBack@/@reverseContinue@, and a @stepBack@ at epoch 0
-- (empty journal) refuses cleanly through 'DapRuntimeGate' with
-- the pinned @empty journal@ message.
--
-- See Note [Slice 19 deterministic formatting, semantic tokens,
-- call hierarchy and epoch history] at 'singleFormatting',
-- 'singleFormattingGen', 'workspaceFormatting',
-- 'workspaceFormattingGen', 'formatDocument' and 'formattingResp'.

-- | Format the current buffer deterministically, or refuse
-- fail-closed when its parsed diagnostics are non-empty. A refused
-- format mutates nothing: there are no partial edits by
-- construction. See Note [Slice 19 deterministic formatting,
-- semantic tokens, call hierarchy and epoch history].
singleFormatting :: ServerState -> Either String String
singleFormatting srv
  | not (null (srvDiags srv)) =
      Left ("format-syntax-error: buffer has "
            ++ show (length (srvDiags srv)) ++ " diagnostic(s)")
  | otherwise = Right (unlines (formatDocument (docLines (srvDoc srv))))

-- | Generation-gated 'singleFormatting': a stale @known@ epoch
-- refuses before any formatting. See Note [Slice 19 deterministic
-- formatting, semantic tokens, call hierarchy and epoch history].
singleFormattingGen :: ServerState -> Int -> Either String String
singleFormattingGen srv known
  | known /= wEpoch (srvWorld srv) =
      Left ("stale generation " ++ show known
            ++ " (current " ++ show (wEpoch (srvWorld srv)) ++ ")")
  | otherwise = singleFormatting srv

-- | One home file's formatted text, or the structured refusal for
-- an unknown file or an error buffer. Pure query: the workspace is
-- never mutated. See Note [Slice 19 deterministic formatting,
-- semantic tokens, call hierarchy and epoch history].
workspaceFormatting :: Workspace -> FileId -> Either String String
workspaceFormatting ws f = case Map.lookup f (wsFiles ws) of
  Nothing -> Left "format-unknown-file: unknown file"
  Just srv -> singleFormatting srv

-- | Generation-gated 'workspaceFormatting': a stale @known@ epoch
-- refuses before any formatting. See Note [Slice 19 deterministic
-- formatting, semantic tokens, call hierarchy and epoch history].
workspaceFormattingGen :: Workspace -> Int -> FileId
                       -> Either String String
workspaceFormattingGen ws known f
  | known /= workspaceEpoch ws =
      Left ("stale generation " ++ show known
            ++ " (current " ++ show (workspaceEpoch ws) ++ ")")
  | otherwise = workspaceFormatting ws f

-- | The three deterministic formatting rules: strip trailing
-- whitespace, expand tabs to two spaces, align maximal @import@
-- runs on the module column. Total and idempotent. See Note
-- [Slice 19 deterministic formatting, semantic tokens, call
-- hierarchy and epoch history].
formatDocument :: [String] -> [String]
formatDocument = alignImports . map cleanLine
  where
    cleanLine :: String -> String
    cleanLine = expandTabs . stripTrailing
    stripTrailing :: String -> String
    stripTrailing = reverse . dropWhile isSpace . reverse
    expandTabs :: String -> String
    expandTabs = concatMap (\c -> if c == '\t' then "  " else [c])

-- | Align maximal runs of @import@ lines on the module column,
-- preserving leading indentation and every other line
-- byte-for-byte. See Note [Slice 19 deterministic formatting,
-- semantic tokens, call hierarchy and epoch history].
alignImports :: [String] -> [String]
alignImports [] = []
alignImports (l : ls)
  | isImportLine l =
      let (run, rest) = span isImportLine (l : ls)
      in map (alignImport (runWidth run)) run ++ alignImports rest
  | otherwise = l : alignImports ls
  where
    isImportLine :: String -> Bool
    isImportLine x =
      "import qualified " `isPrefixOf` s || "import " `isPrefixOf` s
      where s = dropWhile isSpace x
    runWidth :: [String] -> Int
    runWidth = foldr (max . importKeyWidth) 0
    importKeyWidth :: String -> Int
    importKeyWidth x = length (fst (splitImportKey (dropWhile isSpace x)))
    alignImport :: Int -> String -> String
    alignImport w x =
      let (ind, rest) = span isSpace x
          (key, after) = splitImportKey rest
      in ind ++ key ++ replicate (w - length key) ' ' ++ after

-- | Split an @import@ line body into its keyword (@import@ or
-- @import qualified@) and the remainder starting with exactly one
-- space. See Note [Slice 19 deterministic formatting, semantic
-- tokens, call hierarchy and epoch history].
splitImportKey :: String -> (String, String)
splitImportKey rest
  | "import qualified " `isPrefixOf` rest =
      ("import qualified", " " ++ dropWhile isSpace (drop 17 rest))
  | "import " `isPrefixOf` rest =
      ("import", " " ++ dropWhile isSpace (drop 6 rest))
  | otherwise = (rest, "")

-- | @textDocument/formatting@: one whole-document @TextEdit@, or a
-- structured @-32602@ refusal for unknown files, error buffers and
-- stale @generation@ pins. See Note [Slice 19 deterministic
-- formatting, semantic tokens, call hierarchy and epoch history].
formattingResp :: ServerState -> JVal -> String
formattingResp srv msg =
  let rid = reqId msg
      file = fromIntegral
        (fromMaybe (fromIntegral (srvFile srv)) (optInt msg "file"))
      known = optInt msg "generation"
      body :: String -> String
      body text =
        let n = length (docLines (srvDoc srv))
        in "{\"edits\":[{\"range\":{\"startLine\":0,\"startCol\":0,"
           ++ "\"endLine\":" ++ show n ++ ",\"endCol\":0},"
           ++ "\"newText\":\"" ++ jsonEscape text ++ "\"}]}"
  in if file /= srvFile srv
     then respErr rid (-32602) "format-unknown-file: unknown file"
     else case known of
       Just g -> case singleFormattingGen srv g of
         Left err -> respErr rid (-32602) err
         Right text -> respOk rid (body text)
       Nothing -> case singleFormatting srv of
         Left err -> respErr rid (-32602) err
         Right text -> respOk rid (body text)

-- Note [Slice 20 multi-root workspace folders and watched-file invalidation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Slice 20 adds the persistent-daemon workspace surface: multi-root
-- @workspace/workspaceFolders@ add/remove deltas, watched-file
-- invalidation with dirty-overlay precedence, and epoch-monotonic
-- generation bumps, all fail-closed.
--
-- * Multi-root folders ('parseFolderUri', 'workspaceApplyFolders',
--   'workspaceFoldersOf'): a folder URI is exactly @file://@ plus a
--   non-empty absolute path with no @..@ segment (a symlink escape
--   attempt). 'workspaceApplyFolders' validates every delta before
--   applying any of them: a malformed URI refuses with
--   @folders-bad-uri@ and removing a folder that was never added
--   refuses with @folders-unknown-folder@, both leaving the
--   workspace unchanged. Duplicate adds are idempotent. The
--   single-file loop mirrors the set in 'srvFolders' (preserved
--   across 'openDoc'), serving @workspace/workspaceFolders@ (sorted
--   @[{uri, name}]@) and @workspace/didChangeWorkspaceFolders@
--   (@event.added@\/@event.removed@, acked with the new sorted set).
-- * Watched-file invalidation ('parseWatchedUri',
--   'watchedChangeKind', 'workspaceApplyWatchedOverlay'): a watched
--   URI is exactly @file://N@ (@N >= 1@); any @..@ in the URI is a
--   path escape (@watchedfiles-path-escape@), anything else malformed
--   is @watchedfiles-bad-uri@. Change types follow LSP
--   @FileChangeType@ (@1@ created, @2@ changed, @3@ deleted; anything
--   else is @watchedfiles-bad-kind@). The overlay set carries the
--   dirty open buffers: a watched change covered by a dirty overlay
--   is skipped (the overlay wins until the buffer closes) and
--   reported in @skipped@, while clean modules run the Slice 13
--   plan/apply path, whose incremental rebuild bumps the
--   epoch-monotonic generation. Deleting the open buffer through the
--   watcher refuses (@watchedfiles-open-file@): deletion must go
--   through @textDocument/didClose@. A @generation@ pin that
--   disagrees with the epoch refuses stale before any validation,
--   so a watcher acting on a moved generation can never silently
--   rewrite shifted spans.
--
-- Every function here is a pure query or a validated delta: a refused
-- change mutates nothing by construction.
--
-- See Note [Slice 20 multi-root workspace folders and watched-file
-- invalidation] at 'FolderDelta', 'parseFolderUri',
-- 'workspaceFoldersOf', 'workspaceApplyFolders', 'parseWatchedUri',
-- 'watchedChangeKind', 'workspaceApplyWatchedOverlay',
-- 'watchedChangesOf', 'watchedResp', 'foldersJson' and
-- 'foldersChangeResp'.

-- | One multi-root folder delta: add a root or remove a root.
-- See Note [Slice 20 multi-root workspace folders and watched-file
-- invalidation].
data FolderDelta
  = FolderAdd String
  | FolderRemove String
  deriving (Eq, Show)

-- | Split a string on @/@ (never empty: @""@ splits to @[""]@, which
-- no validator accepts). See Note [Slice 20 multi-root workspace
-- folders and watched-file invalidation].
splitSlash :: String -> [String]
splitSlash [] = [[]]
splitSlash ('/' : rest) = [] : splitSlash rest
splitSlash (c : rest) = case splitSlash rest of
  (w : ws) -> (c : w) : ws
  [] -> [[c]]

-- | Validate a multi-root folder URI: exactly @file://@ plus a
-- non-empty absolute path with no @..@ segment, no @%2e@-encoded
-- @..@ segment (case-insensitive, so a downstream percent-decoder
-- can never reconstitute a @..@ this validator cannot see), and no
-- control characters. Returns the path. See Note [Slice 20
-- multi-root workspace folders and watched-file invalidation].
parseFolderUri :: String -> Either String String
parseFolderUri uri = case splitAt 7 uri of
  ("file://", rest)
    | not (null rest) && take 1 rest == "/"
      && not (any hasControl rest)
      && not (".." `elem` splitSlash rest)
      && not (any pctDotDot (splitSlash rest)) -> Right rest
    | otherwise -> Left ("folders-bad-uri: malformed folder URI: " ++ uri)
  _notFile -> Left ("folders-bad-uri: not a file URI: " ++ uri)
  where
    hasControl :: Char -> Bool
    hasControl c = ord c < 32 || ord c == 127
    -- One percent-decoding pass over @%2e@ only: @%252e@ decodes to
    -- the literal text @%2e@ (not a dot), matching a single-pass
    -- downstream decoder, so only a real encoded @..@ refuses.
    pctDotDot :: String -> Bool
    pctDotDot seg = pctDotDecode (map toLower seg) == ".."
    pctDotDecode :: String -> String
    pctDotDecode [] = []
    pctDotDecode ('%' : '2' : 'e' : cs) = '.' : pctDotDecode cs
    pctDotDecode (c : cs) = c : pctDotDecode cs

-- | The sorted folder paths of a workspace. See Note [Slice 20
-- multi-root workspace folders and watched-file invalidation].
workspaceFoldersOf :: Workspace -> [String]
workspaceFoldersOf ws = sort (Set.toList (wsFolders ws))

-- | Apply one folder-delta list over a folder set: adds validate and
-- insert idempotently, removes validate and must name a present
-- folder. See Note [Slice 20 multi-root workspace folders and
-- watched-file invalidation].
applyFolderDeltas :: Set.Set String -> [FolderDelta]
                  -> Either String (Set.Set String)
applyFolderDeltas folders [] = Right folders
applyFolderDeltas folders (FolderAdd u : rest) =
  case parseFolderUri u of
    Left err -> Left err
    Right path ->
      applyFolderDeltas (Set.insert path folders) rest
applyFolderDeltas folders (FolderRemove u : rest) =
  case parseFolderUri u of
    Left err -> Left err
    Right path
      | path `Set.member` folders ->
          applyFolderDeltas (Set.delete path folders) rest
      | otherwise ->
          Left ("folders-unknown-folder: not a workspace folder: " ++ u)

-- | Apply a multi-root add/remove delta batch to a workspace,
-- reporting the new sorted folder set. A refusal leaves the
-- workspace unchanged. See Note [Slice 20 multi-root workspace
-- folders and watched-file invalidation].
workspaceApplyFolders :: Workspace -> [FolderDelta]
                      -> Either String (Workspace, [String])
workspaceApplyFolders ws deltas =
  case applyFolderDeltas (wsFolders ws) deltas of
    Left err -> Left err
    Right folders ->
      Right (ws { wsFolders = folders }, sort (Set.toList folders))

-- | Validate a watched-file URI: exactly @file://N@ with @N >= 1@
-- in canonical decimal (see 'strictFileId': no wrapping overflow,
-- no leading-zero or whitespace aliases onto another file). Any
-- @..@ is a path escape (@watchedfiles-path-escape@); anything else
-- malformed is @watchedfiles-bad-uri@. See Note [Slice 20
-- multi-root workspace folders and watched-file invalidation].
parseWatchedUri :: String -> Either String FileId
parseWatchedUri uri
  | ".." `isInfixOf` uri =
      Left ("watchedfiles-path-escape: path escapes workspace: " ++ uri)
  | otherwise = case splitAt 7 uri of
      ("file://", rest) -> case strictFileId rest of
        Just n | n >= 1 -> Right n
        _noParse ->
          Left ("watchedfiles-bad-uri: malformed watched URI: " ++ uri)
      _notFile -> Left ("watchedfiles-bad-uri: not a file URI: " ++ uri)

-- | Classify an LSP @FileChangeType@: @True@ is a content signal
-- (@1@ created, @2@ changed) and 'False' is a delete signal (@3@).
-- Anything else refuses fail-closed. See Note [Slice 20 multi-root
-- workspace folders and watched-file invalidation].
watchedChangeKind :: Int -> Either String Bool
watchedChangeKind 1 = Right True
watchedChangeKind 2 = Right True
watchedChangeKind 3 = Right False
watchedChangeKind k =
  Left ("watchedfiles-bad-kind: unknown change type: " ++ show k)

-- | Apply a watched-file delta batch with dirty-overlay precedence:
-- changes covered by the dirty-overlay set are skipped (the overlay
-- wins until the buffer closes) and clean modules run the Slice 13
-- plan/apply path, whose incremental rebuild carries the
-- epoch-monotonic generation bump. The dirty set is the validated
-- plan; a refusal leaves the workspace unchanged. See Note [Slice 20
-- multi-root workspace folders and watched-file invalidation].
workspaceApplyWatchedOverlay :: Workspace -> Set.Set FileId
                             -> [WatchedDelta]
                             -> Either String ([FileId], Workspace)
workspaceApplyWatchedOverlay ws overlay deltas =
  let visible = filter (not . covered) deltas
  in case workspacePlanWatchedDelta ws visible of
       Left err -> Left err
       Right dirty -> case workspaceApplyWatchedDelta ws visible of
         Left err -> Left err
         Right (_dirty2, ws2) -> Right (dirty, ws2)
  where
    covered :: WatchedDelta -> Bool
    covered (WatchedUpsert f _s _ds _cs) = f `Set.member` overlay
    covered (WatchedDelete f) = f `Set.member` overlay

-- | The validated wire changes of a
-- @workspace/didChangeWatchedFiles@ notification: @(file,
-- contentSignal)@ pairs. Missing or mistyped fields refuse
-- fail-closed; an empty change list is a no-op. See Note [Slice 20
-- multi-root workspace folders and watched-file invalidation].
watchedChangesOf :: JVal -> Either String [(FileId, Bool)]
watchedChangesOf v = case jField (scopeOf v) "changes" of
  Just (JArr items) -> mapM one items
  _missing -> Left "watchedfiles-empty-changes: missing changes array"
  where
    one :: JVal -> Either String (FileId, Bool)
    one (JObj fs) = case lookup "uri" fs of
      Just (JStr u) -> case lookup "type" fs of
        Just t -> case jInt t of
          Just k -> case watchedChangeKind k of
            Right contentSig -> case parseWatchedUri u of
              Right f -> Right (f, contentSig)
              Left err -> Left err
            Left err -> Left err
          Nothing ->
            Left "watchedfiles-bad-kind: change type must be an integer"
        Nothing -> Left "watchedfiles-bad-kind: change entry needs a type"
      _badUri -> Left "watchedfiles-bad-uri: change entry needs a uri string"
    one _nonObj =
      Left "watchedfiles-bad-uri: change entry must be an object"

-- | The dirty-overlay file set of a
-- @workspace/didChangeWatchedFiles@ notification: @overlayDirty@
-- holds file numbers (@file://N@ addressing); malformed entries are
-- ignored per-field so one bad entry never masks a real overlay.
-- See Note [Slice 20 multi-root workspace folders and watched-file
-- invalidation].
overlayOf :: JVal -> Set.Set FileId
overlayOf v = case jField (scopeOf v) "overlayDirty" of
  Just (JArr xs) ->
    Set.fromList [fromIntegral n | x <- xs, Just n <- [jInt x], n >= 1]
  _otherwise -> Set.empty

-- | @workspace/didChangeWatchedFiles@: epoch-bump invalidation with
-- dirty-overlay precedence, or a structured @-32602@ refusal for
-- stale generations, malformed URIs, path escapes, unknown files
-- and watcher deletes of the open buffer. A refused change mutates
-- nothing. See Note [Slice 20 multi-root workspace folders and
-- watched-file invalidation].
watchedResp :: ServerState -> JVal -> (ServerState, [String])
watchedResp srv msg =
  let rid = reqId msg
      known = optInt msg "generation"
      cur = wEpoch (srvWorld srv)
  in case known of
       Just g | g /= cur ->
         (srv, [respErr rid (-32602)
           ("stale generation " ++ show g
            ++ " (current " ++ show cur ++ ")")])
       _okPin -> case watchedChangesOf msg of
         Left err -> (srv, [respErr rid (-32602) err])
         Right changes -> applyWatched srv rid (overlayOf msg) changes

-- | Run validated wire changes: overlay-covered files are skipped,
-- unknown files and watcher deletes of the open buffer refuse, and
-- clean content signals bump the epoch-monotonic generation via the
-- incremental repair path. See Note [Slice 20 multi-root workspace
-- folders and watched-file invalidation].
applyWatched :: ServerState -> Int -> Set.Set FileId -> [(FileId, Bool)]
             -> (ServerState, [String])
applyWatched srv rid overlay changes =
  let skipped = sort [f | (f, _sig) <- changes, f `Set.member` overlay]
      active = [(f, sig) | (f, sig) <- changes, not (f `Set.member` overlay)]
  in case [f | (f, _sig) <- active, f /= srvFile srv] of
       (unknown : _rest) ->
         (srv, [respErr rid (-32602)
           ("watchedfiles-unknown-file: unknown file: " ++ show unknown)])
       [] -> case [f | (f, sig) <- active, not sig] of
         (deleted : _rest) ->
           (srv, [respErr rid (-32602)
             ("watchedfiles-open-file: cannot delete the open buffer "
              ++ "via watcher: " ++ show deleted)])
         [] ->
           let dirty = sort [f | (f, _sig) <- active]
               srv2 = if null active then srv
                      else refreshWorld (srvDoc srv) srv
               gen = wEpoch (srvWorld srv2)
           in (srv2, [respOk rid
                ("{\"applied\":true,\"dirty\":[" ++ renderIds dirty
                 ++ "],\"skipped\":[" ++ renderIds skipped
                 ++ "],\"generation\":" ++ show gen ++ "}")])
  where
    renderIds :: [FileId] -> String
    renderIds fs = intercalate "," (map show fs)

-- | The sorted folder list of a server: @[{uri, name}]@ in path
-- order. See Note [Slice 20 multi-root workspace folders and
-- watched-file invalidation].
foldersJson :: ServerState -> String
foldersJson srv =
  "{\"folders\":["
  ++ intercalate "," [folderJson p | p <- sort (Set.toList (srvFolders srv))]
  ++ "]}"
  where
    folderJson :: String -> String
    folderJson p =
      "{\"uri\":\"file://" ++ jsonEscape p ++ "\",\"name\":\""
      ++ jsonEscape (baseName p) ++ "\"}"
    baseName :: String -> String
    baseName p = reverse (takeWhile (/= '/') (reverse p))

-- | One folder entry of a @workspace/didChangeWorkspaceFolders@
-- event: @{"uri"}@ with a string URI. See Note [Slice 20 multi-root
-- workspace folders and watched-file invalidation].
folderEntryOf :: JVal -> Either String String
folderEntryOf (JObj fs) = case lookup "uri" fs of
  Just (JStr u) -> Right u
  _badUri -> Left "folders-bad-uri: folder entry needs a uri string"
folderEntryOf _nonObj =
  Left "folders-bad-uri: folder entry must be an object"

-- | The folder deltas of a @workspace/didChangeWorkspaceFolders@
-- event: @event.added@ plus @event.removed@, both defaulting to
-- empty. See Note [Slice 20 multi-root workspace folders and
-- watched-file invalidation].
folderDeltasOf :: JVal -> Either String [FolderDelta]
folderDeltasOf v = case jField (scopeOf v) "event" of
  Just ev@(JObj _) -> do
    added <- each ev "added" FolderAdd
    removed <- each ev "removed" FolderRemove
    return (added ++ removed)
  _missing -> Left "folders-bad-uri: change needs an event object"
  where
    each :: JVal -> String -> (String -> FolderDelta)
         -> Either String [FolderDelta]
    each ev key wrap = case jField ev key of
      Nothing -> Right []
      Just (JArr xs) -> mapM (\x -> case folderEntryOf x of
        Right u -> Right (wrap u)
        Left err -> Left err) xs
      Just _nonArray ->
        Left ("folders-bad-uri: " ++ key ++ " must be an array")

-- | @workspace/didChangeWorkspaceFolders@: validate and apply the
-- multi-root add/remove delta, acking with the new sorted folder
-- set, or a structured @-32602@ refusal for malformed URIs and
-- unknown removed folders. A refused change mutates nothing. See
-- Note [Slice 20 multi-root workspace folders and watched-file
-- invalidation].
foldersChangeResp :: ServerState -> JVal -> (ServerState, [String])
foldersChangeResp srv msg =
  let rid = reqId msg
  in case folderDeltasOf msg of
       Left err -> (srv, [respErr rid (-32602) err])
       Right deltas -> case applyFolderDeltas (srvFolders srv) deltas of
         Left err -> (srv, [respErr rid (-32602) err])
         Right folders ->
           (srv { srvFolders = folders },
            [respOk rid ("{\"applied\":true,"
                         ++ drop 1 (foldersJson (srv { srvFolders = folders })))])
-- Note [Slice 21 pull diagnostics, range inlay and reversible code actions]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Slice 21 turns @textDocument/diagnostic@ into a real LSP 3.17 pull
-- report: @{"kind","resultId","items"}@ where @resultId@ is
-- epoch-tagged (@diag-<epoch>-<hex>@ over the sorted snapshot, see
-- 'pullResultIdOf'). A repeated query carrying the unchanged
-- @previousResultId@ answers @{"kind":"unchanged","items":[]}@
-- without resending anything; a semantic edit (which bumps the
-- checker epoch through 'refreshWorld') or an upstream SCC bump
-- relayed by the Slice 20 watched-file overlay (which rebuilds the
-- world and its generation) changes the tag and answers a
-- deterministic @{"kind":"full"}@ snapshot. The workspace twin
-- ('workspacePullDiagnosticReport') shares the tag over
-- 'workspaceEpoch' with the same @diag-unknown-file@ taxonomy as
-- 'workspaceDiagnosticReport'. Neither path retains per-batch
-- history: only the tag is compared.
--
-- @textDocument/inlayHint@ additionally honors the LSP 3.17 @range@
-- object form (@range.start.line@..@range.end.line@, 0-based, mapped
-- to the 1-based @[startLine..endLine]@ window of 'workspaceInlayHints';
-- see 'inlayRangeOf'). The flat legacy @startLine@\/@endLine@ fields
-- keep working and win when present; an absent window answers every
-- hint (the historical shape) and a malformed @range@ refuses with
-- @inlay-bad-range@ instead of guessing.
--
-- @textDocument/codeAction@ signature/import fixes now carry their
-- reversible WorkspaceEdit ('workspaceCodeActionEdits'): @add
-- missing signature@ inserts one @name :: Type@ line (the inferred
-- 'factType') above the declaration start, and @remove unused
-- import M@ deletes exactly the first dead import line naming @M@
-- (see 'importLineOf'). Both edits round-trip: deleting the inserted
-- line (respectively re-inserting the deleted line) restores the
-- document byte-for-byte. Titles and kinds are unchanged.
--
-- See Note [Slice 21 pull diagnostics, range inlay and reversible
-- code actions] at 'workspacePullDiagnostic',
-- 'workspacePullDiagnosticReport', 'pullDiagnosticJson',
-- 'pullDiagResp', 'inlayRangeOf', 'workspaceCodeActionEdits' and
-- 'importLineOf'.

-- Note [SHA-256 diagnostic tags]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Pull and report tags previously sealed the sorted snapshot with
-- the 64-bit FNV-style 'hashStr'': a birthday collision between two
-- snapshots minted the identical @resultId@, so a repeated
-- @previousResultId@ query answered @unchanged@ and served stale
-- diagnostics as current. 'pullResultIdOf' is now the toolchain-free
-- 'diagCacheKeyOf' (OS SHA-256 over @(epoch, "", "")@ plus the
-- sorted snapshot, the exact @diag-<64 hex>-<64 hex>@ shape
-- 'classifyDiagCache' accepts), and 'workspaceDiagResultId' seals
-- its sorted snapshot with 'epochFingerprint' the same way. Tags
-- stay opaque to clients (@diag-@ prefix, equality semantics,
-- order-free determinism all preserved); only the collision
-- resistance changed. 'isDiagCacheStaleFor' likewise delegates to
-- the single-source 'classifyDiagCacheFor' classifier instead of
-- re-deriving freshness by string inequality, so the workspace
-- predicate and the checker verdict can never drift apart.
--
-- See Note [SHA-256 diagnostic tags] at 'pullResultIdOf',
-- 'workspaceDiagResultId', 'classifyDiagCacheFor' and
-- 'isDiagCacheStaleFor'.

-- | Epoch-tagged content tag of one pull-diagnostic snapshot:
-- @"diag-<64 hex>-<64 hex>"@ over the deterministically sorted
-- items (see Note [SHA-256 diagnostic tags]).
-- A semantic edit bumps the checker epoch ('refreshWorld') and an
-- upstream SCC bump rebuilds the world, so both change the tag and
-- force a @full@ re-pull. See Note [Slice 21 pull diagnostics,
-- range inlay and reversible code actions].
pullResultIdOf :: Int -> [(FileId, Int, String)] -> String
pullResultIdOf epoch items = diagCacheKeyOf epoch "" "" items

-- | Toolchain-bound diagnostic cache tag: the INV-COMP-008 epoch
-- fingerprint (checker epoch plus RTS and @.pkg-cas@ fingerprints,
-- OS SHA-256) plus the sorted snapshot. An RTS or CAS rebuild
-- deterministically misses even when the edit epoch and the items are
-- unchanged; equal inputs agree byte-for-byte.
-- See Note [INV-COMP-008 epoch fingerprints and strict version headers].
pullResultIdWithToolchain :: String -> String -> Int
                          -> [(FileId, Int, String)] -> String
pullResultIdWithToolchain rts pkg epoch items =
  diagCacheKeyOf epoch rts pkg items

-- | Toolchain-bound diagnostic cache key over workspace items.
-- See Note [INV-COMP-008 epoch fingerprints and strict version headers].
diagCacheKeyOf :: Int -> String -> String -> [(FileId, Int, String)] -> String
diagCacheKeyOf epoch rts pkg items =
  diagCacheKey epoch rts pkg [(show f, l, m) | (f, l, m) <- items]

-- | Workspace-item form of 'classifyDiagCache': why a stored
-- toolchain-bound tag is (or is not) reusable for this snapshot.
-- See Note [SHA-256 diagnostic tags].
classifyDiagCacheFor :: String -> Int -> String -> String
                     -> [(FileId, Int, String)] -> DiagCacheVerdict
classifyDiagCacheFor stored epoch rts pkg items =
  classifyDiagCache stored epoch rts pkg
    [(show f, l, m) | (f, l, m) <- items]

-- | Fail-closed stale-cache predicate for workspace items: 'True'
-- exactly when the stored tag does not classify 'DiagFresh' against
-- the recomputed toolchain-bound key (malformed, stale-epoch and
-- stale-content tags all miss, never hit).
-- See Note [INV-COMP-008 epoch fingerprints and strict version headers]
-- and Note [SHA-256 diagnostic tags].
isDiagCacheStaleFor :: String -> Int -> String -> String
                    -> [(FileId, Int, String)] -> Bool
isDiagCacheStaleFor stored epoch rts pkg items =
  classifyDiagCacheFor stored epoch rts pkg items /= DiagFresh

-- | Single-file pull-diagnostic snapshot: @(kind, resultId, items)@.
-- @(unchanged, tag, [])@ on a matching @previousResultId@, @(full,
-- tag, sorted items)@ otherwise. Pure query. See Note [Slice 21 pull
-- diagnostics, range inlay and reversible code actions].
workspacePullDiagnostic :: ServerState -> Maybe String
                        -> (String, String, [(Int, String)])
workspacePullDiagnostic srv mPrev =
  let items = sort [(l, m) | (l, m) <- srvDiags srv]
      cur = pullResultIdOf (wEpoch (srvWorld srv))
                           [(srvFile srv, l, m) | (l, m) <- items]
  in case mPrev of
       Just prev | prev == cur -> ("unchanged", cur, [])
       _otherwise -> ("full", cur, items)

-- | Workspace pull-diagnostic snapshot over one scoped file (or the
-- whole workspace): @(kind, resultId, items)@ tagged by
-- 'workspaceEpoch', coalescing to @(unchanged, tag, [])@ on a
-- matching @previousResultId@. An unknown scope refuses fail-closed
-- with the @diag-unknown-file@ taxonomy. Pure query. See Note [Slice
-- 21 pull diagnostics, range inlay and reversible code actions].
workspacePullDiagnosticReport :: Workspace -> Maybe FileId -> Maybe String
                              -> Either String (String, String, [(FileId, Int, String)])
workspacePullDiagnosticReport ws mScope mPrev = case mScope of
  Just f -> case Map.lookup f (wsFiles ws) of
    Nothing -> Left "diag-unknown-file: unknown file"
    Just _srv -> Right (answer (workspaceDiagnosticsFor ws (Just f)))
  Nothing -> Right (answer (workspaceDiagnostics ws))
  where
    answer :: [(FileId, Int, String)] -> (String, String, [(FileId, Int, String)])
    answer items =
      let ordered = sortDiagItems items
          cur = pullResultIdOf (workspaceEpoch ws) ordered
      in case mPrev of
           Just prev | prev == cur -> ("unchanged", cur, [])
           _otherwise -> ("full", cur, ordered)

-- | Render one pull-diagnostic report LSP-shaped. See Note [Slice 21
-- pull diagnostics, range inlay and reversible code actions].
pullDiagnosticJson :: (String, String, [(FileId, Int, String)]) -> String
pullDiagnosticJson (kind, cur, items) =
  "{\"kind\":\"" ++ jsonEscape kind ++ "\",\"resultId\":\""
  ++ jsonEscape cur ++ "\",\"items\":["
  ++ intercalate "," (map pitem items) ++ "]}"
  where
    pitem :: (FileId, Int, String) -> String
    pitem (f, l, m) =
      "{\"file\":" ++ show f ++ ",\"line\":" ++ show l
      ++ ",\"message\":\"" ++ jsonEscape m ++ "\"}"

-- | @textDocument/diagnostic@: the epoch-tagged pull report over the
-- opened document (or its file scope), coalescing to @unchanged@
-- items on a matching @previousResultId@. Unknown scopes refuse
-- fail-closed. See Note [Slice 21 pull diagnostics, range inlay and
-- reversible code actions].
pullDiagResp :: ServerState -> JVal -> String
pullDiagResp srv msg =
  let rid = reqId msg
      single = Workspace (Map.singleton (srvFile srv) srv)
                         Map.empty Map.empty Map.empty Set.empty
      scope = case optStr msg "uri" of
        Just u -> case parseFileUri u of
          Just f -> Right (Just f)
          Nothing -> Left "diag-unknown-file: unknown file"
        Nothing -> case optInt msg "file" of
          Just n -> Right (Just (fromIntegral n))
          Nothing -> Right Nothing
  in case scope of
       Left err -> respErr rid (-32602) err
       Right mScope -> case mScope of
         Just f | f /= srvFile srv ->
           respErr rid (-32602) "diag-unknown-file: unknown file"
         _otherwise -> case workspacePullDiagnosticReport single mScope
                                                       (optStr msg "previousResultId") of
           Right rep -> respOk rid (pullDiagnosticJson rep)
           Left err -> respErr rid (-32602) err

-- | LSP 3.17 @range@ window of an inlayHint request, mapped to the
-- 1-based @[startLine..endLine]@ window of 'workspaceInlayHints':
-- 'Nothing' when no @range@ is carried, @Just (Left _)@ when the
-- carried @range@ is malformed, @Just (Right _)@ for the window.
-- See Note [Slice 21 pull diagnostics, range inlay and reversible
-- code actions].
inlayRangeOf :: JVal -> Maybe (Either String (Int, Int))
inlayRangeOf v = case jField (scopeOf v) "range" of
  Nothing -> Nothing
  Just (JObj fs) -> case (lookup "start" fs, lookup "end" fs) of
    (Just (JObj sfs), Just (JObj efs)) ->
      case (lookup "line" sfs >>= jInt, lookup "line" efs >>= jInt) of
        (Just sl, Just el) | sl >= 0 && el >= 0 -> Just (Right (sl + 1, el + 1))
        _badLines -> Just (Left "inlay-bad-range: invalid range")
    _badEnds -> Just (Left "inlay-bad-range: invalid range")
  _badRange -> Just (Left "inlay-bad-range: invalid range")

-- | Line number (1-based) of the first import line naming a module:
-- @import [qualified] M@ heads with leading whitespace skipped
-- (exactly like 'importsOf'). 'Nothing' when no line imports @M@.
-- See Note [Slice 21 pull diagnostics, range inlay and reversible
-- code actions].
importLineOf :: [String] -> String -> Maybe Int
importLineOf ls m = case [n | (n, l) <- zip [(1 :: Int) ..] ls, isImportOf l] of
  (n : _rest) -> Just n
  [] -> Nothing
  where
    isImportOf :: String -> Bool
    isImportOf l = case words (dropWhile isSpace l) of
      ("import" : "qualified" : w : _rest) -> takeMod w == m
      ("import" : w : _rest) -> takeMod w == m
      _otherwise -> False
    takeMod :: String -> String
    takeMod w = takeWhile isModChar w
    isModChar :: Char -> Bool
    isModChar c = isAlphaNum c || c == '.' || c == '_' || c == '\''

-- | Reversible WorkspaceEdit quick fixes over the opened document at
-- one line: @(title, kind, editJson)@ triples. @add missing
-- signature@ inserts one @name :: Type@ line (the inferred
-- 'factType') above the declaration start; @remove unused import M@
-- deletes exactly the first dead import line naming @M@. Both edits
-- round-trip (deleting the inserted line, respectively re-inserting
-- the deleted line, restores the document). Pure query. See Note
-- [Slice 21 pull diagnostics, range inlay and reversible code
-- actions].
workspaceCodeActionEdits :: ServerState -> Int -> [(String, String, String)]
workspaceCodeActionEdits srv l = sigEdits ++ importEdits
  where
    declsAtLine = [d | d <- Map.elems (wDecls (srvWorld srv))
                     , inDeclRange (declName d) l]
    inDeclRange n line = case declRangeOf srv n of
      Just (s, e) -> s <= line && line <= e
      Nothing -> False
    uri = "file://" ++ show (srvFile srv)
    sigEdits =
      [ ("add missing signature", "quickfix", sigEdit d)
      | d <- declsAtLine, declSig d == Nothing ]
    sigEdit d =
      let s = declStartOf srv (declName d)
          ins = declName d ++ " :: " ++ factType (stageA d) ++ "\n"
      in "{\"changes\":{\"" ++ jsonEscape uri ++ "\":[{\"range\":"
         ++ "{\"startLine\":" ++ show s ++ ",\"startCol\":0,\"endLine\":"
         ++ show s ++ ",\"endCol\":0},\"newText\":\""
         ++ jsonEscape ins ++ "\"}]}}"
    importEdits =
      [ ("remove unused import " ++ m, "quickfix", importEdit m ln)
      | m <- deadImports srv
      , Just ln <- [importLineOf (docLines (srvDoc srv)) m] ]
    importEdit _m ln =
      "{\"changes\":{\"" ++ jsonEscape uri ++ "\":[{\"range\":"
      ++ "{\"startLine\":" ++ show ln ++ ",\"startCol\":0,\"endLine\":"
      ++ show (ln + 1) ++ ",\"endCol\":0},\"newText\":\"\"}]}}"

