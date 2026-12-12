-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GHC2021 #-}
-- | The ten normative @ghcd --mcp@ tools (PRD §5.1–§5.5 plus Slice 4
-- code-intelligence and inspection tools) plus @ghcd.commit_overlay@.
--
-- Workspace file format (one declaration = two text lines):
--
-- > sig f :: Int -> Int
-- > def f x = (+ x 1)
--
-- @sig@ lines carry the interface signature, @def@ lines the parameters
-- and an s-expression body ('GhcdMcpCore.parseExpr'). A @module M@ line
-- selects the module scope for 'SymId's (default @Main@).
module GhcdMcpTools
  ( RunProps (..)
  , defaultRunProps
  , parseWorkspaceFile
  , declParamsOf
  , DeclVerdict (..)
  , speculateTool
  , DeclSlice (..)
  , collectHoles
  , getDeclSlice
  , renderSlice
  , HoleInfo (..)
  , inspectHoles
  , FillResult (..)
  , fillHole
  , PerfFacts (..)
  , auditPerfFacts
  , EquivResult (..)
  , checkEquiv
  , lookupDeclRecord
  , lookupDeclByName
  , mcpDiagnostics
  , mcpDiagnosticsOf
  , mcpDiagnosticsBound
  , mcpReferences
  , mcpSymbolReferencesAt
  , mcpMultiDirty
  , mcpAbiDirty
  , McpRenamePlan (..)
  , mcpPrepareRename
  , mcpRenamePlan
  , mcpTokensFull
  , mcpWorkspaceSymbol
  , mcpDocumentSymbols
  , mcpCallPrepare
  , mcpCallIncoming
  , mcpCallOutgoing
  , mcpCallHierarchy
  , mcpTypeAt
  , mcpEvalShadow
  , mcpResolveQualified
  , mcpShadowSpan
  , ShadowBinding (..)
  , mcpShadowFuelMax
  , mcpShadowInspect
  , mcpHotSwapStatus
  , dapInspectSnapshot
  , toolNames
  , extraCallTools
    -- * Slice 17 cross references, watchpoints and symbol search
  , mcpSlice17Cap
  , mcpCrossRefs
  , mcpWatchpoint
  , mcpSymbolSearch
    -- * Slice 18 rename-by-symbol and hot-swap epoch diff
  , mcpRenameSymbol
  , mcpHotSwapDiff
  , renamePlanForName
    -- * Slice 20 dependency-graph impact scope
  , SccImpact (..)
  , mcpSccImpact
  , renderSccImpact
    -- * Slice 21 typed-hole candidates
  , mcpHoleCandidates
  , renderHoleCandidates
    -- * W185 fail-closed protocol and epoch enforcement
  , requireEpochForTool
  , checkFrameText
  , validateSliceArgs
  , validateFillArgs
  , validateEquivArgs
  , validateSpeculateArgs
    -- * W277-s5c per-query flags/package-db isolation
  , McpQuery (..)
  , defaultMcpQuery
  , validateQueryArgs
  , querySealOf
  , checkResidentEpochQ
    -- * W279-s7c bounded warm-cache capacity seal
  , mcpDefaultWarmCacheCapacity
  , mcpMaxWarmCacheCapacity
  , validateWarmCacheCapacity
  , boundedQuerySealOf
    -- * W278 in-process module graph and CAS status
  , McpModuleStatus (..)
  , McpRebuildStatus (..)
  , validateMcpModuleGraph
  , mcpModuleGraphOf
  , mcpCasStatusOf
  , mcpRebuildStatus
  , mcpRebuildStatusBound
  , renderMcpRebuildStatus
    -- * W280-s7c JSON-RPC request schema, bounded payload, epoch errors
  , McpRpcError (..)
  , renderMcpRpcError
  , validateMcpRequestText
  , validateMcpRequest
  , checkMcpRequestEpoch
    -- * W281-s7d strict ids, cancel notifications, in-flight registry
  , validRpcId
  , maxRpcIdStringLength
  , mcpIsCancelMethod
  , mcpCancelTargetId
  , requestIdOf
  , renderMcpResult
  , McpInFlight
  , newMcpInFlight
  , registerMcpInFlight
  , cancelMcpInFlight
  , finishMcpInFlight
  , mcpInFlightCancelled
  , checkMcpInFlight
    -- * W288-g09 tool effects and read-only enforcement
  , McpToolEffect (..)
  , mcpToolEffectOf
  , allMcpToolNames
  , isReadOnlyMcpTool
  , checkReadOnlyToolParams
  , validateMcpToolCall
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, readMVar)
import Data.Char (isAlphaNum, isControl, isSpace, toLower)
import Data.List (intercalate, sort, sortOn, isPrefixOf, isSuffixOf)
-- (Total strict recursion replaces the qualified strict fold; see below.)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import Data.Word (Word64)
import GhcDiagnosticsJson
import GhcdDapEngine (HotSwapDiff (..), hotSwapDiff, renameSymbolCheck)
import GhcdMcpCore
import GhcdMcpEpoch
import qualified GreenCst as Green
import IncrementalChecker (buildModGraph, modDependents, multiDirtyModules)
import SidecarShard (slice12MaxDepth, slice12MaxDetail, splitQualified,
                     truncateDetail)
import GhcdMcpHs (HsLoadError (..), hsHoleInfoAt, hsReparseFile, hsSpliceLines, renderHsExpr, renderHsLoadError)
import GhcdMcpJson
import GhcdMcpTypes

-- | Budget / approval flags for a speculative run.
data RunProps = RunProps
  { rpAllowForeign :: !Bool
  , rpBudget :: !Int
  } deriving (Eq, Show)

defaultRunProps :: RunProps
defaultRunProps = RunProps False 1000

-- Note [B3 GHCD LSP MCP Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Output-identical batch-131 replacements in this module:
--
-- * @nub@ becomes 'ordNubMcp' (one 'Set'-backed pass, @O(n log n)@,
--   first-occurrence order kept), 'nubOnMcp' (keyed variant for
--   @(String, Span)@ pairs, whose 'Span' half has no 'Ord' instance)
--   and @sort (nub xs)@ becomes @dedupSortedMcp (sort xs)@ (linear
--   pass over sorted output).
-- * 'declsByName' builds a first-wins name index once per call
--   (@O(n log n)@); per-element 'lookupDeclByName' scans inside
--   comprehensions (which made callers/callees/span resolution
--   @O(n)@ per element) become @O(log n)@ 'Map' probes with
--   identical results, including first-record-wins on duplicates.
-- * 'refSetsBySym' parses every body once per call and indexes free
--   references as 'SymId'-keyed member sets; the old per-@(decl,
--   caller)@-pair re-parse plus @elem@ scan (@O(D^2 * parse)@ across a
--   full call-graph sweep) becomes one parse per declaration plus
--   @O(log n)@ set probes, with per-declaration sets preserved
--   exactly (duplicate binder names included).
-- * 'mcpSccImpact' builds a reverse caller index once per call
--   (each body parsed once) and closes over it with a 'Seq' worklist
--   and a 'Set' visited set: @O(V + E)@ instead of a per-node
--   full-declaration re-parse plus @(++)@-accumulated list rescans.
--
-- Request-bounded lists (single-request demand ids, fixed token
-- tables, small shadow-unsafe spellings) intentionally stay plain
-- lists. See Note [B3 GHCD LSP MCP Perf] in 'GhcdDapEngine'.
--
-- | Insertion-order duplicate removal via a 'Set' worklist:
-- @O(n log n)@, total. See Note [B3 GHCD LSP MCP Perf].
ordNubMcp :: Ord a => [a] -> [a]
ordNubMcp = go Set.empty
  where
    go _seen [] = []
    go seen (x : xs)
      | x `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- | Adjacent-duplicate removal over a sorted list: @O(n)@, total.
-- See Note [B3 GHCD LSP MCP Perf].
dedupSortedMcp :: Eq a => [a] -> [a]
dedupSortedMcp [] = []
dedupSortedMcp [x] = [x]
dedupSortedMcp (x : y : rest)
  | x == y = dedupSortedMcp (y : rest)
  | otherwise = x : dedupSortedMcp (y : rest)

-- | First-occurrence duplicate removal keyed by an 'Ord' projection:
-- @O(n log n)@, total. Output-identical to 'nub' whenever the key
-- determines '(==)' (used for @(String, Span)@ pairs, whose 'Span'
-- half has no 'Ord' instance, keyed by the full field tuple).
-- See Note [B3 GHCD LSP MCP Perf].
nubOnMcp :: Ord b => (a -> b) -> [a] -> [a]
nubOnMcp key = go Set.empty
  where
    go _seen [] = []
    go seen (x : xs)
      | k `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert k seen) xs
      where
        k = key x

-- | First-wins name index over one snapshot's declarations: the same
-- record 'lookupDeclByName' returns (first in 'Map.elems' order),
-- built once per call. See Note [B3 GHCD LSP MCP Perf].
declsByName :: [DeclRecord] -> Map String DeclRecord
declsByName = Map.fromListWith (\_new old -> old)
  . map (\d -> (declName d, d))

-- | Free-reference member sets over one snapshot's declarations, keyed
-- by stable 'SymId': each body is parsed exactly once per call, and
-- per-declaration sets stay per-declaration, so duplicate binder names
-- resolve exactly as the old per-pair re-parse did. See Note [B3 GHCD
-- LSP MCP Perf].
refSetsBySym :: [DeclRecord] -> Map SymId (Set.Set String)
refSetsBySym ds = Map.fromList
  [(declSym d, Set.fromList (freeRefsOf d)) | d <- ds]
  where
    freeRefsOf d = either (const []) freeFunRefs (parseExpr (declBody d))

-- | Impurity gate for a run: fail-closed by default; pre-approved
-- @run_props@ relax only 'CatForeignImport', never IO/network/iserv.
gateFor :: RunProps -> String -> Int -> Either GateRejection ()
gateFor props
  | rpAllowForeign props = \text baseLine ->
      case checkEditPure text baseLine of
        Left rej | rejCategory rej == CatForeignImport -> Right ()
        other -> other
  | otherwise = checkEditPure

-- ---------------------------------------------------------------------------
-- Workspace file parsing
-- ---------------------------------------------------------------------------

-- | Parse a workspace file into fresh 'DeclRecord's, computing @H_sig@
-- per decl and transitive @H_sem@ over the overlaid full map. Value
-- parameters are captured at parse time (see 'declParamsOf').
parseWorkspaceFile :: WorkspaceFile -> Map SymId DeclRecord -> [(SymId, DeclRecord)]
parseWorkspaceFile wf fullMap =
  let modName = findModule (wfLines wf)
      raws = collect (zip [1 ..] (wfLines wf))
      nameSet = Set.fromList ([n | (_, n, _, _, _, _, _) <- raws]
        ++ [declName d | d <- Map.elems fullMap])
      sems = fingerprintDecls
        [(n, canonSig sigT, canonExpr bodyE, filter (`Set.member` nameSet) (freeFunRefs bodyE))
        | (_, n, sigT, _, bodyE, _, _) <- raws]
        (Map.fromList [(declName d, declHSem d) | d <- Map.elems fullMap])
  in [ (sym, DeclRecord
          { declSym = sym
          , declName = n
          , declSig = canonSig sigT
          , declBody = canonExpr bodyE
          , declFile = wfPath wf
          , declSpan = Span (wfPath wf) sigLn 1 defLn (length defText + 1)
          , declParams = params
          , declHSig = hsigOf (canonSig sigT) (opsUsed bodyE)
          , declHSem = Map.findWithDefault 0 n sems
          })
     | (sigLn, n, sigT, defLn, bodyE, defText, params) <- raws
     , let sym = symIdOf "main" modName n NsValue
     ]
  where
    findModule ls = case [w | l <- ls, "module " `isPrefixOf` l, let w = words l] of
      ((_ : m : _) : _) -> m
      _other -> "Main"
    collect :: [(Int, String)] -> [(Int, String, Type, Int, Expr, String, [String])]
    collect [] = []
    collect ((ln, l) : rest) = case words l of
      ("sig" : name : "::" : sigWords) ->
        let sig = parseSig (unwords sigWords)
        in case rest of
          ((ln2, l2) : rest2) -> case words l2 of
            ("def" : name2 : rest3) | name2 == name ->
              let (params, bodyStr) = splitDef rest3
              in case parseExpr bodyStr of
                Right e -> (ln, name, sig, ln2, e, l2, params) : collect rest2
                Left _parseErr -> (ln, name, sig, ln2, Hole Nothing, l2, params) : collect rest2
            _nonDef -> collect rest
          [] -> collect rest
      _nonSig -> collect rest
    splitDef toks = case break (== "=") toks of
      (params, "=" : bodyToks) -> (params, unwords bodyToks)
      (params, _noBody) -> (params, "")
    opsUsed e = ordNubMcp [op | op <- map fst fixityTable, containsOp op (canonExpr e)]
    containsOp needle hay = any (isPrefixOf needle) (tailsOf hay)
    tailsOf [] = [[]]
    tailsOf s@(_c : rest) = s : tailsOf rest

-- | Real parameter names of a declaration, captured at parse time into
-- 'declParams' (never derived from types). See Note [Real-Haskell
-- workspace loading] for the @.hs@ population path.
declParamsOf :: WorkspaceEpoch -> DeclRecord -> [String]
declParamsOf _ep d = declParams d

-- | Top-level type environment of an epoch.
topEnvOf :: WorkspaceEpoch -> Map String Type
topEnvOf ep = Map.fromList [(declName d, parseSig (declSig d)) | d <- Map.elems (epDecls ep)]

-- | Evaluator bodies with real parameter lists.
bodiesOf :: WorkspaceEpoch -> Map String ([String], Expr)
bodiesOf ep = Map.fromList
  [(declName d, (declParamsOf ep d, bodyOf d)) | d <- Map.elems (epDecls ep)]
  where
    bodyOf d = either (const (Hole Nothing)) id (parseExpr (declBody d))

-- ---------------------------------------------------------------------------
-- speculate_patch
-- ---------------------------------------------------------------------------

-- | Per-decl verdict of a speculative patch.
data DeclVerdict
  = VerdictSigEqual !SymId
  | VerdictSigChanged !SymId
  | VerdictNewErrors !SymId ![String]
  | VerdictNewDecl !SymId
  deriving (Eq, Show)

-- | Branch @base@ with @edits@, re-checking the damaged cone only.
-- Returns the child epoch plus per-decl verdicts. Real @.hs@ files
-- re-parse through the real GHC parser first (See Note [Real-Haskell
-- workspace loading]); a file that no longer parses loses its records
-- and each vanished declaration reports GHC's message in its verdict.
speculateTool
  :: MVar EpochStore -> EpochId -> [TextEdit] -> RunProps
  -> IO (Either SpeculateError (EpochId, [DeclVerdict]))
speculateTool mv base edits props = do
  mparent <- lookupEpoch mv base
  case mparent of
    Nothing -> pure (Left (UnknownBaseEpoch base))
    Just parent -> do
      hsPre <- preparseHs parent edits
      r <- speculatePatch mv base edits (gateFor props) (reparseMixed hsPre)
      case r of
        Left err -> pure (Left err)
        Right eid -> do
          mep <- lookupEpoch mv eid
          case mep of
            Nothing -> pure (Left (UnknownBaseEpoch eid))
            Just ep -> pure (Right (eid, verdicts hsPre parent ep))
  where
    verdicts hsPre parent ep =
      let oldM = epDecls parent
          newM = epDecls ep
          allSyms = ordNubMcp (Map.keys oldM ++ Map.keys newM)
      in [classify hsPre s (Map.lookup s oldM) newM | s <- allSyms]
    classify _hsPre s Nothing _newM = VerdictNewDecl s
    classify hsPre s (Just o) newM = case Map.lookup s newM of
      Nothing -> case Map.lookup (declFile o) hsPre of
        Just (Left err) -> VerdictNewErrors s [renderHsLoadError err]
        _otherwise -> VerdictNewErrors s ["declaration deleted by patch"]
      Just n
        | declHSig o /= declHSig n -> VerdictSigChanged s
        | declHSem o /= declHSem n -> VerdictSigEqual s
        | otherwise -> VerdictSigEqual s

-- | Pre-parse the post-edit text of every damaged @.hs@ file with the
-- real GHC parser, so the atomic refresh below reuses parsed results
-- (parent epochs are immutable, so pre-parsing outside the lock is
-- race-free; See Note [Real-Haskell workspace loading]).
preparseHs :: WorkspaceEpoch -> [TextEdit] -> IO (Map FilePath (Either HsLoadError [(SymId, DeclRecord)]))
preparseHs parent edits =
  fmap Map.fromList (mapM parseOne damaged)
  where
    damaged = ordNubMcp [editFile e | e <- edits, ".hs" `isSuffixOf` editFile e]
    parseOne f = case Map.lookup f (epFiles parent) of
      Nothing -> pure (f, Right [])
      Just wf -> do
        r <- hsReparseFile (applyEditsToFile wf edits) (epDecls parent)
        pure (f, r)

-- | Refresh one damaged file: real GHC re-parse for @.hs@ files (with
-- pre-parsed results, or an empty record set when the file no longer
-- parses), the @.ws@ parser otherwise.
reparseMixed :: Map FilePath (Either HsLoadError [(SymId, DeclRecord)]) -> WorkspaceFile -> Map SymId DeclRecord -> [(SymId, DeclRecord)]
reparseMixed hsPre wf fullMap
  | ".hs" `isSuffixOf` wfPath wf =
      case Map.lookup (wfPath wf) hsPre of
        Just (Right ds) -> ds
        _unparseable -> []
  | otherwise = parseWorkspaceFile wf fullMap

-- | 'speculatePatch' with @.hs@ refresh support for direct callers
-- ('fillHole'): pre-parses damaged @.hs@ files, then refreshes atomically.
speculateWithHs :: MVar EpochStore -> EpochId -> [TextEdit] -> (String -> Int -> Either GateRejection ()) -> IO (Either SpeculateError EpochId)
speculateWithHs mv base edits gate = do
  mparent <- lookupEpoch mv base
  case mparent of
    Nothing -> pure (Left (UnknownBaseEpoch base))
    Just parent -> do
      hsPre <- preparseHs parent edits
      speculatePatch mv base edits gate (reparseMixed hsPre)

-- ---------------------------------------------------------------------------
-- get_decl_slice
-- ---------------------------------------------------------------------------

-- | Minimal self-contained context for one 'SymId'.
data DeclSlice = DeclSlice
  { sliceSym :: !SymId
  , sliceName :: !String
  , sliceSig :: !String
  , sliceBody :: !String
  , sliceTyCons :: ![String]
  , sliceFixities :: ![(String, String)]
  , sliceCallers :: ![String]
  , sliceCallees :: ![String]
  , sliceFootprint :: ![String]
  } deriving (Eq, Show)

getDeclSlice :: MVar EpochStore -> EpochId -> SymId -> Int -> IO (Maybe DeclSlice)
getDeclSlice mv eid sym depth = do
  mep <- lookupEpoch mv eid
  case mep of
    Nothing -> pure Nothing
    Just ep -> case Map.lookup sym (epDecls ep) of
      Nothing -> pure Nothing
      Just d -> do
        let allDecls = Map.elems (epDecls ep)
            bodyE = either (const (Hole Nothing)) id (parseExpr (declBody d))
            refSets = refSetsBySym allDecls
            callees0 = ordNubMcp (freeFunRefs bodyE)
            callers0 = [declName c | c <- allDecls
                                   , Set.member (declName d)
                                       (Map.findWithDefault Set.empty
                                          (declSym c) refSets)]
            n = max 0 depth
            (callees, callers) = (take n callees0, take n callers0)
            sigT = parseSig (declSig d)
            tycons = ordNubMcp (tyConsOf sigT)
            fixs = [(op, fx) | (op, fx) <- fixityTable, opUsed op bodyE]
            footprint = ["Eq-Int" | opUsed "==" bodyE]
        pure (Just (DeclSlice sym (declName d) (declSig d) (declBody d)
          tycons fixs callers callees footprint))
  where
    opUsed op e = case e of
      Add a b -> (op == "+") || opUsed op a || opUsed op b
      Sub a b -> (op == "-") || opUsed op a || opUsed op b
      Mul a b -> (op == "*") || opUsed op a || opUsed op b
      EqE a b -> (op == "==") || opUsed op a || opUsed op b
      Neg a -> opUsed op a
      If0 c t f -> opUsed op c || opUsed op t || opUsed op f
      Lam _v b -> opUsed op b
      App _f as -> any (opUsed op) as
      Lit _n -> False
      Var _x -> False
      Hole _h -> False
    tyConsOf TInt = ["Int"]
    tyConsOf (TVar v) = [v]
    tyConsOf (TFun a b) = tyConsOf a ++ tyConsOf b

renderSlice :: DeclSlice -> JVal
renderSlice s = jObj
  [ ("symbol", jStr (symIdToString (sliceSym s)))
  , ("name", jStr (sliceName s))
  , ("signature", jStr (sliceSig s))
  , ("body", jStr (sliceBody s))
  , ("tycons", jArr (map jStr (sliceTyCons s)))
  , ("fixities", jArr [jObj [("op", jStr op), ("fixity", jStr fx)] | (op, fx) <- sliceFixities s])
  , ("callers", jArr (map jStr (sliceCallers s)))
  , ("callees", jArr (map jStr (sliceCallees s)))
  , ("coherence_footprint", jArr (map jStr (sliceFootprint s)))
  , ("extensions", jArr [jStr "GHC2021"])
  ]

-- ---------------------------------------------------------------------------
-- inspect_holes / fill_hole
-- ---------------------------------------------------------------------------

-- | One typed hole with context for synthesis.
data HoleInfo = HoleInfo
  { holeId :: !String
  , holeExpected :: !String
  , holeSkolems :: ![(String, Span)]
  , holeLocals :: ![(String, String)]
  , holeWanted :: ![String]
  , holeCandidates :: ![String]
  } deriving (Eq, Show)

inspectHoles :: MVar EpochStore -> EpochId -> Maybe String -> IO (Either String [HoleInfo])
inspectHoles mv eid mfile = do
  mep <- lookupEpoch mv eid
  case mep of
    Nothing -> pure (Left "unknown epoch")
    Just ep -> do
      let decls = [d | d <- Map.elems (epDecls ep), maybe True (== declFile d) mfile]
          tenv = topEnvOf ep
          allDecls = Map.elems (epDecls ep)
      pure (Right (concatMap (holesOf ep tenv allDecls) decls))
  where
    holesOf ep tenv allDecls d =
      case parseExpr (declBody d) of
        Left _parseErr -> []
        Right body ->
          let sig = parseSig (declSig d)
              (argTs, resT) = splitTop sig
              params = declParamsOf ep d
              env = Map.union (Map.fromList (zip params argTs)) tenv
              sks = [(v, sigVarSpan (declSig d) (declSpan d) v) | v <- sigTypeVars sig]
              exports = sort [declName c | c <- allDecls, declName c /= declName d]
              found = collectHoles env body resT
          in [ HoleInfo ("h" ++ show i) (canonSig want)
                 sks
                 scopeAt
                 ["HasType ?" ++ show i ++ " " ++ canonSig want]
                 ([n | (n, _) <- scopeAt] ++ ["0", "1"] ++ exports)
             | (i, want, scopeAt) <- found
             ]
    splitTop (TFun a r) = let (as, res) = splitTop r in (a : as, res)
    splitTop t = ([], t)

-- | Holes with expected types and in-scope locals, by traversal index.
collectHoles :: Map String Type -> Expr -> Type -> [(Int, Type, [(String, String)])]
collectHoles env e want = snd (go 0 env e want)
  where
    scopeOf g = [(n, canonSig t) | (n, t) <- Map.toList g]
    go n g x w = case x of
      Hole _h -> (n + 1, [(n, w, scopeOf g)])
      Lit _n -> (n, [])
      Var _x -> (n, [])
      Add a b -> seqSame n g a b w TInt
      Sub a b -> seqSame n g a b w TInt
      Mul a b -> seqSame n g a b w TInt
      Neg a -> go n g a TInt
      EqE a b -> seqSame n g a b TInt TInt
      If0 c t f ->
        let (n1, h1) = go n g c TInt
            (n2, h2) = go n1 g t w
            (n3, h3) = go n2 g f w
        in (n3, h1 ++ h2 ++ h3)
      Lam v b -> case w of
        TFun dom rng -> go n (Map.insert v dom g) b rng
        TInt -> go n (Map.insert v (TVar "?") g) b w
        TVar _w -> go n (Map.insert v (TVar "?") g) b w
      App f as -> case Map.lookup f g of
        Just ft -> goApp n g f as ft w
        Nothing -> foldArgs n g as
    seqSame n g a b _w _inner =
      let (n1, h1) = go n g a TInt
          (n2, h2) = go n1 g b TInt
      in (n2, h1 ++ h2)
    foldArgs n g as = goUnknown n [] as
      where
        goUnknown m hs [] = (m, hs)
        goUnknown m hs (a : rest) =
          let (m2, h2) = go m g a (TVar "?")
              hs' = hs ++ h2
          in hs' `seq` m2 `seq` goUnknown m2 hs' rest
    goApp n g _ as ft w =
      let wantArgs = take (length as) (argTypes ft)
          (n1, hs) = goPairs n [] (zip as (wantArgs ++ repeat (TVar "?")))
          _ = w
      in (n1, hs)
      where
        goPairs m acc [] = (m, acc)
        goPairs m acc ((a, t) : rest) =
          let (m2, h2) = go m g a t
              acc' = acc ++ h2
          in acc' `seq` m2 `seq` goPairs m2 acc' rest
    argTypes (TFun a r) = a : argTypes r
    argTypes _ = []

-- | Result of a candidate fill.
data FillResult
  = FillAccepted !Word64 !Word64
  | FillRejected !String !String ![Span]
  deriving (Eq, Show)

fillHole :: MVar EpochStore -> EpochId -> String -> String -> String -> IO (Either String FillResult)
fillHole mv eid name hid candidate = do
  mep <- lookupEpoch mv eid
  case mep of
    Nothing -> pure (Left "unknown epoch")
    Just ep -> do
      let byName = declsByName (Map.elems (epDecls ep))
      case Map.lookup name byName of
        Nothing -> pure (Left "unknown declaration")
        Just d
          | ".hs" `isSuffixOf` declFile d -> fillHsHole mv eid ep d hid candidate
          | otherwise -> case parseExpr (declBody d) of
              Left e -> pure (Left e)
              Right body -> case parseExpr candidate of
                Left e -> pure (Left ("bad candidate: " ++ e))
                Right candE -> do
                  let sig = parseSig (declSig d)
                      tenv = topEnvOf ep
                      params = declParamsOf ep d
                      (argTs, _resT) = splitTopSig sig
                      filled = substHole body (holeIndexOf hid) candE
                  case checkDecl tenv (take (length argTs) (params ++ repeat "_")) filled sig of
                    Left te -> pure (Right (FillRejected (teExpected te) (teActual te) [declSpan d | _sk <- sigTypeVars sig]))
                    Right () -> do
                      let defLn = spanStartLine (declSpan d) + 1
                          newDef = "def " ++ name ++ concatMap (" " ++) params
                            ++ " = " ++ canonExpr filled
                      r <- speculateWithHs mv eid
                        [TextEdit (declFile d) defLn defLn [newDef]]
                        checkEditPure
                      case r of
                        Left err -> pure (Left (show err))
                        Right eid2 -> do
                          mep2 <- lookupEpoch mv eid2
                          case mep2 >>= Map.lookup (declSym d) . epDecls of
                            Nothing -> pure (Left "declaration lost after fill")
                            Just d2 -> pure (Right (FillAccepted (declHSig d2) (declHSem d2)))

-- | Fill a hole in a real @.hs@ declaration: validate the candidate
-- against the lowered core body, splice its Haskell rendering at the
-- hole's real source span, and re-parse the file (See Note [Real-Haskell
-- workspace loading]). Holes under @where@/@let@ are refused: the
-- stored body is opaque and positions are ambiguous.
fillHsHole :: MVar EpochStore -> EpochId -> WorkspaceEpoch -> DeclRecord -> String -> String -> IO (Either String FillResult)
fillHsHole mv eid ep d hid candidate =
  case Map.lookup (declFile d) (epFiles ep) of
    Nothing -> pure (Left "workspace file vanished")
    Just wf -> do
      let idx = holeIndexOf hid
      minfo <- hsHoleInfoAt (wfPath wf) (unlines (wfLines wf)) (declName d) idx
      case minfo of
        Nothing -> pure (Left ("unknown hole " ++ hid ++ " in " ++ declName d))
        Just (_sp, True) -> pure (Left ("hole " ++ hid ++ " in " ++ declName d ++ " sits under where/let and is not fillable"))
        Just (sp, False) -> case parseExpr candidate of
          Left e -> pure (Left ("bad candidate: " ++ e))
          Right candE -> case parseExpr (declBody d) of
            Left e -> pure (Left e)
            Right body -> do
              let sig = parseSig (declSig d)
                  tenv = topEnvOf ep
                  params = declParamsOf ep d
                  (argTs, _resT) = splitTopSig sig
                  filled = substHole body idx candE
              case checkDecl tenv (take (length argTs) (params ++ repeat "_")) filled sig of
                Left te -> pure (Right (FillRejected (teExpected te) (teActual te) [declSpan d | _sk <- sigTypeVars sig]))
                Right () -> do
                  let file = declFile d
                      newLines = hsSpliceLines (wfLines wf) (sp { spanFile = file }) (renderHsExpr candE)
                  -- 'newLines' is the whole post-fill file, so the edit
                  -- replaces the whole file: splicing one line out of a
                  -- stale range would duplicate the untouched lines.
                  r <- speculateWithHs mv eid
                    [TextEdit file 1 (length (wfLines wf)) newLines]
                    checkEditPure
                  case r of
                    Left err -> pure (Left (show err))
                    Right eid2 -> do
                      mep2 <- lookupEpoch mv eid2
                      case mep2 >>= Map.lookup (declSym d) . epDecls of
                        Nothing -> pure (Left "declaration lost after fill")
                        Just d2 -> pure (Right (FillAccepted (declHSig d2) (declHSem d2)))

-- | Hole index of an @h<n>@ identifier (total: garbage maps to 0).
holeIndexOf :: String -> Int
holeIndexOf h = case drop 1 h of
  ds | not (null ds) && all (`elem` "0123456789") ds -> case reads ds of
    ([(n, "")]) -> n
    _rest -> 0
  _nonDigits -> 0

-- | Split a signature into argument and result types.
splitTopSig :: Type -> ([Type], Type)
splitTopSig sig = case sig of
  TFun a r -> let (as, res) = splitTopSig r in (a : as, res)
  _other -> ([], sig)

-- ---------------------------------------------------------------------------
-- audit_perf_facts
-- ---------------------------------------------------------------------------

-- | Stage-B lowered performance facts for one 'SymId'.
data PerfFacts = PerfFacts
  { pfDemand :: ![String]
  , pfCpr :: !String
  , pfTag :: !String
  , pfTier :: !String
  , pfRefusals :: ![(String, Int)]
  , pfAllocBytes :: !Integer
  , pfLeak :: !(Maybe (Span, Span))
  } deriving (Eq, Show)

auditPerfFacts :: MVar EpochStore -> EpochId -> SymId -> IO (Maybe PerfFacts)
auditPerfFacts mv eid sym = do
  mep <- lookupEpoch mv eid
  case mep of
    Nothing -> pure Nothing
    Just ep -> case Map.lookup sym (epDecls ep) of
      Nothing -> pure Nothing
      Just d -> case parseExpr (declBody d) of
        Left _parseErr -> pure Nothing
        Right body -> do
          let sig = parseSig (declSig d)
              (argTs, resT) = splitTop3 sig
              bodies = bodiesOf ep
              params = declParamsOf ep d
              stricts = [p `elem` strictVars body | p <- params]
              demands = [if s then "Strict" else "Lazy" | s <- stricts]
              cpr = if resT == TInt then "CPR-Int" else "Top"
              tag = "TagSig: " ++ if resT == TInt then "Int" else canonSig resT
              size = exprSize body
              isRec = declName d `elem` freeFunRefs body
              higherOrder = any isFun argTs
              (tier, refusals) = pickTier stricts isRec higherOrder size
              alloc = meanAlloc bodies (declName d) (length argTs)
              leak = case (filter (not . (strictVars body `contains`)) params, resT) of
                ([], _resT) -> Nothing
                (_params, TInt) -> Just (declSpan d, declSpan d)
                (_params2, TVar _v) -> Nothing
                (_params3, TFun _a _r) -> Nothing
          pure (Just (PerfFacts demands cpr tag tier refusals alloc leak))
  where
    contains vs p = p `elem` vs
    splitTop3 (TFun a r) = let (as, res) = splitTop3 r in (a : as, res)
    splitTop3 t = ([], t)
    isFun (TFun _ _) = True
    isFun _ = False
    strictVars e = case e of
      Var x -> [x]
      Add a b -> strictVars a ++ strictVars b
      Sub a b -> strictVars a ++ strictVars b
      Mul a b -> strictVars a ++ strictVars b
      Neg a -> strictVars a
      EqE a b -> strictVars a ++ strictVars b
      If0 c t f -> strictVars c ++ strictVars t ++ strictVars f
      Lam x b -> filter (/= x) (strictVars b)
      App _f as -> concatMap strictVars as
      Lit _n -> []
      Hole _h -> []
    pickTier stricts isRec higherOrder size
      | higherOrder = ("boxed", [("REF-HIGHER-ORDER", 1)])
      | isRec = ("$pureRec", [("REF-RECURSIVE", 1)])
      | not (null stricts) && and stricts && size < 20 = ("$unboxed", [])
      | not (null stricts) && and stricts = ("$jvmDirect", [])
      | any not stricts = ("boxed", [("REF-LAZY-ARG", length (filter not stricts))])
      | size >= 20 = ("boxed", [("REF-BIG-BODY", size)])
      | otherwise = ("boxed", [("REF-NO-ARGS", 1)])
    meanAlloc bodies name arity =
      let samples = take 8 (genInputs 0x9E3779B9 arity arity)
          steps = [evalSteps bodies name row | row <- samples]
      in if null steps then 0 else (sum (map toInteger steps) * 8) `div` toInteger (length steps)

-- ---------------------------------------------------------------------------
-- check_equiv
-- ---------------------------------------------------------------------------

-- | Equivalence verdict: observational equivalence + allocation delta,
-- or a minimal shrunk counterexample.
data EquivResult
  = EquivEquivalent !Integer
  | EquivDiverged ![Int] !Int !Int !Span
  deriving (Eq, Show)

checkEquiv :: MVar EpochStore -> EpochId -> EpochId -> String -> Int -> Word64 -> IO (Either String EquivResult)
checkEquiv mv oldE newE name numTests seed = do
  mepOld <- lookupEpoch mv oldE
  mepNew <- lookupEpoch mv newE
  case (mepOld, mepNew) of
    (Just epo, Just epn) ->
      case (findDecl epo, findDecl epn) of
        (Just do_, Just dn) ->
          if declHSem do_ == declHSem dn
          then pure (Right (EquivEquivalent 0))
          else pure (Right (runPair epo epn dn))
        (Nothing, _missingNew) -> pure (Left "unknown declaration")
        (Just _old, Nothing) -> pure (Left "unknown declaration")
    (Nothing, _new) -> pure (Left "unknown epoch")
    (Just _old, Nothing) -> pure (Left "unknown epoch")
  where
    findDecl ep = Map.lookup name (declsByName (Map.elems (epDecls ep)))
    runPair epo epn dn =
      let bodiesOld = bodiesOf epo
          bodiesNew = bodiesOf epn
          arity = length (fst (splitTop4 (parseSig (declSig dn))))
          inputs = genInputs seed arity (max 1 numTests)
          evalOn bodies row = evalDecl bodies name row
          diverges row = case (evalOn bodiesOld row, evalOn bodiesNew row) of
            (Right (x, _xv), Right (y, _yv)) -> x /= y
            (Left _a, Left _b) -> False
            (Right _c, Left _d) -> True
            (Left _e, Right _f) -> True
      in case filter diverges inputs of
        [] ->
          let sOld = sum [evalSteps bodiesOld name r | r <- inputs]
              sNew = sum [evalSteps bodiesNew name r | r <- inputs]
              n = toInteger (length inputs)
              delta = if n == 0 then 0 else ((toInteger sNew - toInteger sOld) * 8) `div` n
          in EquivEquivalent delta
        (bad : _) ->
          let shrunk = shrinkInput diverges bad
              outOld = either (const 0) fst (evalOn bodiesOld shrunk)
              outNew = either (const 0) fst (evalOn bodiesNew shrunk)
          in EquivDiverged shrunk outOld outNew (declSpan dn)
    splitTop4 (TFun a r) = let (as, res) = splitTop4 r in (a : as, res)
    splitTop4 t = ([], t)

-- Note [Slice 7 MCP dirty propagation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'mcpMultiDirty' is the @--mcp@ projection of the module import DAG
-- (See Note [Slice 7 multi-module dirty propagation] in
-- IncrementalChecker): given the workspace's @(module, direct imports)@
-- pairs, one edited module, and whether its signature or exports
-- changed, it plans exactly the modules to re-check. The pairs come
-- from the epoch's file set; an unknown module plans nothing (fail
-- closed). @speculate_patch@ verdicts stay per-declaration (See
-- 'speculateTool'); this plan tells the caller which dependents'
-- diagnostics to re-pull without a full-workspace rebuild.

-- | Multi-module re-check plan for @--mcp@: the edited module plus, on
-- a signature or export change, every transitive importer. See Note
-- [Slice 7 MCP dirty propagation].
mcpMultiDirty :: [(String, [String])] -> String -> Bool -> [String]
mcpMultiDirty pairs root sigChanged =
  multiDirtyModules (buildModGraph pairs) root sigChanged

-- Note [Slice 9 MCP ABI invalidation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'mcpAbiDirty' is the @--mcp@ projection of the Slice-9 ABI gate (See
-- Note [Slice 9 transitive ABI invalidation] in IncrementalChecker):
-- the caller passes the workspace's @(module, direct imports)@ pairs
-- plus the edited module's pre- and post-edit interface fingerprints
-- as @(module, hex)@ association lists (hex renders
-- 'IncrementalChecker.abiFingerprint' off-wire). Equal fingerprints
-- prune to the edited module (cutoff); differing or missing
-- fingerprints cascade through 'mcpMultiDirty'; an unknown module
-- plans nothing (fail closed).
--
-- See Note [Slice 9 MCP ABI invalidation] at 'mcpAbiDirty'.

-- | ABI-gated multi-module re-check plan for @--mcp@: cutoff-pruned to
-- the edited module when its interface fingerprints agree, cascaded
-- through every transitive importer otherwise. See Note [Slice 9 MCP
-- ABI invalidation].
mcpAbiDirty :: [(String, [String])] -> [(String, String)]
            -> [(String, String)] -> String -> [String]
mcpAbiDirty pairs oldAbi newAbi root =
  case mcpMultiDirty pairs root True of
    [] -> []
    cascade -> case (lookup root oldAbi, lookup root newAbi) of
      (Just o, Just n)
        | o == n -> [root]
        | otherwise -> cascade
      _missing -> cascade

-- ---------------------------------------------------------------------------
-- Slice 10 rename plan and semantic tokens
-- ---------------------------------------------------------------------------
--
-- Note [Slice 10 MCP rename plan and semantic tokens]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'mcpPrepareRename' validates a rename cursor against one epoch: an
-- unknown file, an invalid position and a dead position fail closed
-- with a 'Left' message (wired as @-32602@). 'mcpRenamePlan'
-- additionally validates the new name with the same
-- reserved\/qualified\/collision rules as
-- 'LspServer.workspaceRenameIn' (see Note [Slice 10 cross-module
-- rename and semantic tokens] in 'LspServer'): the plan lists every
-- affected declaration (the target plus its callers and callees from
-- 'mcpReferences') with declaration spans at declaration
-- granularity -- token-precise edit starts stay on the LSP surface,
-- whose shard index carries token spans. Both are pure queries over
-- immutable snapshots: a refused plan leaves zero partial mutation.
-- 'mcpTokensFull' serves one epoch file's @semanticTokens/full@
-- stream by chunking the file's stored lines with
-- 'GreenCst.chunkModule' (no hand-written corpus) and encoding with
-- the same legend numbers as 'LspServer' (@0@ keyword\/trivia, @1@
-- identifier, @2@ operator, @3@ string, @4@ pragma) with bit 0 of the
-- modifiers set on the first token of each non-directive chunk; an
-- unknown file answers 'Nothing'. The @resultId@ is @epoch-N@ from
-- the epoch id, matching the LSP surface.
--
-- See Note [Slice 10 MCP rename plan and semantic tokens] at
-- 'McpRenamePlan', 'mcpPrepareRename', 'mcpRenamePlan' and
-- 'mcpTokensFull'.

-- | Cross-module rename plan at declaration granularity: the target
-- file and symbol, the validated new name, and every affected
-- declaration (target plus callers plus callees) with its span.
-- See Note [Slice 10 MCP rename plan and semantic tokens].
data McpRenamePlan = McpRenamePlan
  { mrpFile :: !String
  , mrpSymbol :: !String
  , mrpNewName :: !String
  , mrpSites :: ![(String, Span)]
  } deriving (Eq, Show)

-- | Validate a rename cursor against one epoch: the covering
-- declaration's name and span. Total and fail-closed. See Note
-- [Slice 10 MCP rename plan and semantic tokens].
mcpPrepareRename :: WorkspaceEpoch -> String -> Int -> Int
                 -> Either String (String, Span)
mcpPrepareRename ep f l c
  | l < 1 || c < 0 =
      Left ("rename-bad-position: "
            ++ "rename needs a positive line and non-negative col")
  | otherwise = case Map.lookup f (epFiles ep) of
      Nothing -> Left ("rename-unknown-file: unknown file: " ++ f)
      Just _wf -> case sortOn (\d -> (mcpSpanArea (declSpan d), declName d))
                                [d | d <- Map.elems (epDecls ep)
                                   , declFile d == f
                                   , mcpCoversAt l c (declSpan d)] of
        [] -> Left ("rename-no-symbol: no symbol at "
                     ++ f ++ ":" ++ show l ++ ":" ++ show c)
        (d : _rest) -> Right (declName d, declSpan d)
  where
    mcpCoversAt :: Int -> Int -> Span -> Bool
    mcpCoversAt pl pc sp =
      (spanStartLine sp, spanStartCol sp) <= (pl, pc)
      && (pl, pc) <= (spanEndLine sp, spanEndCol sp)
    mcpSpanArea :: Span -> Int
    mcpSpanArea sp = (spanEndLine sp - spanStartLine sp) * 1000
                     + (spanEndCol sp - spanStartCol sp)

-- ---------------------------------------------------------------------------
-- Slice 16 shadow inspection and hot-swap status
-- ---------------------------------------------------------------------------
--
-- Note [Slice 16 MCP shadow inspection and hot-swap status]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'mcpShadowInspect' answers @ghcd.shadow_inspect@ over one epoch: it
-- resolves the head symbol (module-qualified via
-- 'mcpResolveQualified', bare via 'lookupDeclByName') and describes
-- its binding with the same state vocabulary as DAP 'ReqShadowInspect'
-- (See Note [Slice 16 shadow-eval structured inspection and
-- hot-swap generation] in 'GhcdDapEngine'): @"value"@ for an
-- evaluated literal binding, @"thunk"@ for anything unevaluated, and
-- @"blackholed"@ for a name the caller lists in @blackholes@
-- (modeling a thunk owned by a paused fiber). The answer always
-- carries @forced: False@: the peek never forces, exactly like
-- 'mcpEvalShadow' and DAP @evaluate@ outside a @repl@ context. The
-- fuel (0..'mcpShadowFuelMax', 64) bounds how many callee references
-- the answer carries; a negative or over-cap fuel refuses fail-closed
-- before any resolution. 'mcpHotSwapStatus' answers
-- @ghcd.hotswap_status@: the epoch generation (the epoch id, minted
-- atomically per speculation or commit), the file count and the
-- declaration count, so a DAP client can install the generation via
-- @hotSwap@ after a @.mstg@/@.ast@ reload. Both are pure queries over
-- immutable snapshots. Empty symbols, malformed fuel and unknown
-- files refuse with @shadow-@-prefixed messages (wired as @-32602@);
-- unresolvable symbols keep the dispatcher code (@-32000@), matching
-- the Slice 12 contract.
--
-- See Note [Slice 16 shadow-eval structured inspection and hot-swap
-- generation] in 'GhcdDapEngine' for the shared state vocabulary.
--
-- See Note [Slice 12 cross-module type_at and eval_shadow] for the
-- resolution and refusal contract this slice follows.

-- | One structured shadow binding: the resolved name, the truncated
-- signature, the shared evaluation state (@value@, @thunk@ or
-- @blackholed@), the truncated symbolic render, the fuel-bounded
-- callee references, and @forced@ (always 'False'). See Note
-- [Slice 16 MCP shadow inspection and hot-swap status].
data ShadowBinding = ShadowBinding
  { sbName :: !String
  , sbSig :: !String
  , sbState :: !String
  , sbRendered :: !String
  , sbRefs :: ![String]
  , sbForced :: !Bool
  } deriving (Eq, Show)

-- | Maximum shadow-inspection fuel: the most callee references one
-- answer carries. See Note [Slice 16 MCP shadow inspection and hot-swap
-- status].
mcpShadowFuelMax :: Int
mcpShadowFuelMax = 64

-- | Shadow peek over one epoch: @(name, signature, state, rendered,
-- references, forced)@ for the head symbol of a spelling, where
-- @forced@ is always 'False' (nothing is ever forced). Caller-listed
-- blackholes classify before the body shape; literal bodies classify
-- as evaluated, everything else as thunks. Total and fail-closed.
-- See Note [Slice 16 MCP shadow inspection and hot-swap status].
mcpShadowInspect :: WorkspaceEpoch -> String -> [String] -> Int
                 -> Either String ShadowBinding
mcpShadowInspect ep spelling blackholes fuel
  | null spelling =
      Left ("shadow-bad-symbol: "
            ++ "shadow_inspect needs a non-empty symbol")
  | fuel < 0 || fuel > mcpShadowFuelMax =
      Left ("shadow-bad-fuel: "
            ++ "shadow_inspect fuel must be 0..64")
  | otherwise = case mcpResolveQualified ep spelling of
      Nothing -> Left ("shadow-unknown-symbol: unknown symbol: "
                       ++ spelling)
      Just d ->
        let bodyE = either (const (Hole Nothing)) id (parseExpr (declBody d))
            state
              | declName d `elem` blackholes = "blackholed"
              | otherwise = case bodyE of
                  Lit _n -> "value"
                  _otherBody -> "thunk"
            callees = ordNubMcp (freeFunRefs bodyE)
        in Right (ShadowBinding (declName d)
                   (truncateDetail slice12MaxDetail (declSig d))
                   state
                   (truncateDetail slice12MaxDetail (canonExpr bodyE))
                   (take fuel callees)
                   False)

-- | Hot-swap status of one epoch: the generation (the epoch id), the
-- file count and the declaration count. See Note [Slice 16 MCP
-- shadow inspection and hot-swap status].
mcpHotSwapStatus :: WorkspaceEpoch -> (Word64, Int, Int)
mcpHotSwapStatus ep =
  (epId ep, Map.size (epFiles ep), Map.size (epDecls ep))

-- | Cross-module rename plan over one epoch, or the structured
-- refusal. Pure query: epochs are immutable snapshots. New-name
-- validation shares 'GhcdDapEngine.renameSymbolCheck' with the DAP
-- and LSP surfaces (See Note [Slice 18 MCP rename-by-symbol and
-- hot-swap epoch diff]). See Note [Slice 10 MCP rename plan and
-- semantic tokens].
mcpRenamePlan :: WorkspaceEpoch -> String -> Int -> Int -> String
              -> Either String McpRenamePlan
mcpRenamePlan ep f l c newName = case mcpPrepareRename ep f l c of
  Left err -> Left err
  Right (name, _sp) -> case renameSymbolCheck homeBinders name newName of
    Left err -> Left err
    Right () -> renamePlanForName ep f name newName
  where
    homeBinders :: [String]
    homeBinders = [declName d | d <- Map.elems (epDecls ep)]

-- | Rename plan for an already-resolved name in a file: the target
-- declaration plus every caller and callee span, or the structured
-- refusal for an unknown symbol. Pure query over an immutable
-- snapshot. See Note [Slice 18 MCP rename-by-symbol and hot-swap
-- epoch diff].
renamePlanForName :: WorkspaceEpoch -> String -> String -> String
                  -> Either String McpRenamePlan
renamePlanForName ep file name newName = case lookupDeclByName ep name of
  Nothing -> Left ("unknown symbol: " ++ name)
  Just d ->
    case mcpReferences ep (declSym d) (Map.size (epDecls ep)) of
      Nothing -> Left ("unknown symbol: " ++ name)
      Just (callers, callees) ->
        Right (McpRenamePlan file name newName
          (nubOnMcp (\(n, s) -> (n, spanFile s, spanStartLine s
                                , spanStartCol s, spanEndLine s
                                , spanEndCol s))
            ((name, declSpan d) : callers ++ callees)))

-- | One epoch file's @semanticTokens/full@ stream, or 'Nothing' for
-- an unknown file. See Note [Slice 10 MCP rename plan and semantic
-- tokens].
mcpTokensFull :: WorkspaceEpoch -> String -> Maybe String
mcpTokensFull ep f = case Map.lookup f (epFiles ep) of
  Nothing -> Nothing
  Just wf ->
    let doc = Green.chunkModule [] (unlines (wfLines wf))
        rows = sortOn (\(l, c, _len, _ty, _mo) -> (l, c))
          [ (Green.tokLine t, Green.tokCol t
            , max 1 (length (Green.tokText t)), mcpTokType (Green.tokKind t), m)
          | ch <- Green.docChunks doc
          , (t, m) <- mcpMarkChunk ch ]
    in Just ("{\"data\":[" ++ intercalate "," (map show (mcpDeltas rows))
             ++ "],\"resultId\":\"epoch-" ++ show (epId ep) ++ "\"}")
  where
    mcpMarkChunk ch = case dropWhile mcpIsTrivia (Green.chunkToks ch) of
      [] -> []
      (t0 : _) ->
        let bit = if take 1 (Green.chunkKey ch) == "#" then 0 else 1
        in [(t, if Green.tokLine t == Green.tokLine t0
                 && Green.tokCol t == Green.tokCol t0
                then bit else 0)
           | t <- Green.chunkToks ch, not (mcpIsTrivia t)]
    mcpIsTrivia t = case Green.tokKind t of
      Green.TkTrivia _uM2 -> True
      _uM3 -> False
    mcpTokType k = case k of
      Green.TkIdent _uM4 -> 1
      Green.TkOp _uM5 -> 2
      Green.TkArrow -> 2
      Green.TkLArrow -> 2
      Green.TkEq -> 2
      Green.TkPipe -> 2
      Green.TkLambda -> 2
      Green.TkString _uM6 -> 3
      Green.TkQQ _uM7 -> 3
      Green.TkCharLit -> 3
      Green.TkPragma _uM8 -> 4
      _uM9 -> 0
    mcpDeltas :: [(Int, Int, Int, Int, Int)] -> [Int]
    mcpDeltas rows = go Nothing rows
      where
        go _ [] = []
        go prior ((l, c, len, ty, mo) : rs) =
          let (dl, ds) = case prior of
                Nothing -> (l, c)
                Just (pl, pc) -> (l - pl, if l == pl then c - pc else c)
          in dl : ds : len : ty : mo : go (Just (l, c)) rs

-- ---------------------------------------------------------------------------
-- Slice 11 workspace symbol search, document symbols, call hierarchy
-- ---------------------------------------------------------------------------
--
-- Note [Slice 11 MCP symbol search, document symbols and call hierarchy]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'mcpWorkspaceSymbol' answers @ghcd.workspace_symbol@ over one
-- epoch: every declaration whose name contains the query substring,
-- with declaration spans, sorted by @(name, file)@ and cut to the
-- caller-supplied limit. An empty query fails closed with a 'Left'
-- message (wired as @-32602@): a match-everything listing is never a
-- search result. 'mcpDocumentSymbols' answers
-- @ghcd.document_symbols@ for one epoch file: every declaration the
-- file owns with its declaration span, sorted by @(startLine,
-- startCol, name)@; an unknown file answers 'Nothing' (wired as
-- @-32602@ by the @tools/call@ file gate and the dispatcher).
-- 'mcpCallPrepare' answers @ghcd.call_prepare@: the innermost
-- declaration covering @(file, line, col)@ (smallest span area,
-- name tie-break, the same order as 'mcpPrepareRename'), or the
-- structured refusal for unknown files, invalid positions and span
-- misses. 'mcpCallIncoming' and 'mcpCallOutgoing' answer
-- @ghcd.call_incoming@ and @ghcd.call_outgoing@ over declaration
-- names: every home caller (declarations whose bodies reference the
-- target) and every home callee (declarations the target's body
-- references) with declaration spans, sorted by name; an unknown
-- name fails closed with a 'Left' message. All five are pure queries
-- over immutable snapshots: refused plans mutate nothing. Bodies are
-- re-parsed with the miniature-language parser like 'mcpReferences'
-- (See Note [Slice 4 code intelligence]); the declaration inventory
-- feeding the index is really parsed (See 'GhcdSlice11Check').
--
-- See Note [Slice 11 MCP symbol search, document symbols and call
-- hierarchy] at 'mcpWorkspaceSymbol', 'mcpDocumentSymbols',
-- 'mcpCallPrepare', 'mcpCallIncoming' and 'mcpCallOutgoing'.

-- | Workspace symbol search over one epoch: @(name, span)@ for every
-- declaration whose name contains the query substring, sorted by
-- @(name, file)@ and cut to the limit. An empty query fails closed.
-- See Note [Slice 11 MCP symbol search, document symbols and call
-- hierarchy].
mcpWorkspaceSymbol :: WorkspaceEpoch -> String -> Int
                   -> Either String [(String, Span)]
mcpWorkspaceSymbol ep q limit
  | null q = Left ("symbol-bad-query: "
                   ++ "workspace_symbol needs a non-empty query")
  | otherwise =
      Right (take (max 0 limit) (sortOn (\(n, sp) -> (n, spanFile sp))
        [(declName d, declSpan d)
        | d <- Map.elems (epDecls ep), q `isInfixOfN` declName d]))
  where
    isInfixOfN :: String -> String -> Bool
    isInfixOfN needle hay = any (isPre needle) (tailsOf hay)
      where
        isPre [] _ = True
        isPre _ [] = False
        isPre (x : xs) (y : ys) = x == y && isPre xs ys
    tailsOf :: [a] -> [[a]]
    tailsOf [] = [[]]
    tailsOf s@(_ : rest) = s : tailsOf rest

-- | One epoch file's document symbols: @(name, span)@ for every
-- declaration the file owns, sorted by @(startLine, startCol,
-- name)@, or 'Nothing' for an unknown file. See Note [Slice 11 MCP
-- symbol search, document symbols and call hierarchy].
mcpDocumentSymbols :: WorkspaceEpoch -> String -> Maybe [(String, Span)]
mcpDocumentSymbols ep f
  | Map.member f (epFiles ep) =
      Just [(declName d, declSpan d) | d <- ordered]
  | otherwise = Nothing
  where
    ordered = sortOn (\d -> (spanStartLine (declSpan d)
                            , spanStartCol (declSpan d), declName d))
                [d | d <- Map.elems (epDecls ep), declFile d == f]

-- | Call-hierarchy prepare over one epoch: the innermost declaration
-- covering @(file, line, col)@, or the structured refusal. See Note
-- [Slice 11 MCP symbol search, document symbols and call hierarchy].
mcpCallPrepare :: WorkspaceEpoch -> String -> Int -> Int
               -> Either String (String, Span)
mcpCallPrepare ep f l c
  | l < 1 || c < 0 =
      Left ("symbol-bad-position: "
            ++ "call_prepare needs a positive line and non-negative col")
  | otherwise = case Map.lookup f (epFiles ep) of
      Nothing -> Left ("symbol-unknown-file: unknown file: " ++ f)
      Just _wf -> case sortOn (\d -> (mcpSpanArea11 (declSpan d)
                                     , declName d))
                                [d | d <- Map.elems (epDecls ep)
                                   , declFile d == f
                                   , mcpCoversAt11 l c (declSpan d)] of
        [] -> Left ("symbol-no-symbol: no symbol at "
                    ++ f ++ ":" ++ show l ++ ":" ++ show c)
        (d : _rest) -> Right (declName d, declSpan d)
  where
    mcpCoversAt11 :: Int -> Int -> Span -> Bool
    mcpCoversAt11 pl pc sp =
      (spanStartLine sp, spanStartCol sp) <= (pl, pc)
      && (pl, pc) <= (spanEndLine sp, spanEndCol sp)
    mcpSpanArea11 :: Span -> Int
    mcpSpanArea11 sp = (spanEndLine sp - spanStartLine sp) * 1000
                       + (spanEndCol sp - spanStartCol sp)

-- | Incoming calls over one epoch: @(caller, span)@ for every home
-- declaration whose body references the target, sorted by name, or
-- the structured refusal for an unknown name. See Note [Slice 11
-- MCP symbol search, document symbols and call hierarchy].
mcpCallIncoming :: WorkspaceEpoch -> String -> Either String [(String, Span)]
mcpCallIncoming ep name
  | null name = Left ("symbol-bad-query: "
                      ++ "call_incoming needs a non-empty symbol")
  | otherwise = case lookupDeclByName ep name of
      Nothing -> Left ("symbol-unknown-symbol: unknown symbol: " ++ name)
      Just d ->
        let allDecls = Map.elems (epDecls ep)
            byName = declsByName allDecls
            refSets = refSetsBySym allDecls
            callers = ordNubMcp
              [declName c | c <- allDecls
                         , Set.member name
                             (Map.findWithDefault Set.empty
                                (declSym c) refSets)
                         , declName c /= name]
            spanOf f n2 = case Map.lookup n2 byName of
              Just r -> declSpan r
              Nothing -> nullSpan f
        in Right [(c, spanOf (declFile d) c) | c <- sort callers]

-- | Outgoing calls over one epoch: @(callee, span)@ for every home
-- declaration the target's body references, sorted by name, or the
-- structured refusal for an unknown name. See Note [Slice 11 MCP
-- symbol search, document symbols and call hierarchy].
mcpCallOutgoing :: WorkspaceEpoch -> String -> Either String [(String, Span)]
mcpCallOutgoing ep name
  | null name = Left ("symbol-bad-query: "
                      ++ "call_outgoing needs a non-empty symbol")
  | otherwise = case lookupDeclByName ep name of
      Nothing -> Left ("symbol-unknown-symbol: unknown symbol: " ++ name)
      Just d ->
        let byName = declsByName (Map.elems (epDecls ep))
            callees = ordNubMcp (either (const []) freeFunRefs
                             (parseExpr (declBody d)))
            known = [c | c <- callees
                       , Map.member c byName]
            spanOf f n2 = case Map.lookup n2 byName of
              Just r -> declSpan r
              Nothing -> nullSpan f
        in Right [(c, spanOf (declFile d) c) | c <- sort known]

-- Note [Slice 19 unified MCP call hierarchy]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'mcpCallHierarchy' answers @ghcd.call_hierarchy@ (and the
-- @ghcd_call_hierarchy@ spelling) over one epoch: it prepares the
-- cursor @(file, line, col)@ through the exact Slice 11
-- 'mcpCallPrepare' engine, then answers the incoming and outgoing
-- calls of the prepared symbol through the exact 'mcpCallIncoming'
-- and 'mcpCallOutgoing' engines. One request therefore reports the
-- same @(name, span, callers, callees)@ the three separate tools
-- report; a refusal (unknown file, invalid position, span miss)
-- carries the underlying engine's structured message and mutates
-- nothing. Pure query over an immutable snapshot.
--
-- See Note [Slice 19 unified MCP call hierarchy] at
-- 'mcpCallHierarchy'.

-- | Unified call hierarchy over one epoch: prepare the cursor,
-- then report the incoming and outgoing calls of the prepared
-- symbol through the exact Slice 11 engines. See Note [Slice 19
-- unified MCP call hierarchy].
mcpCallHierarchy :: WorkspaceEpoch -> String -> Int -> Int
                 -> Either String (String, Span
                                  , [(String, Span)], [(String, Span)])
mcpCallHierarchy ep f l c = case mcpCallPrepare ep f l c of
  Left err -> Left err
  Right (name, sp) -> case mcpCallIncoming ep name of
    Left err -> Left err
    Right callers -> case mcpCallOutgoing ep name of
      Left err -> Left err
      Right callees -> Right (name, sp, callers, callees)

-- ---------------------------------------------------------------------------
-- Slice 12 cross-module type_at and eval_shadow
-- ---------------------------------------------------------------------------
--
-- Note [Slice 12 cross-module type_at and eval_shadow]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'mcpTypeAt' answers @ghcd.type_at@ over one epoch: the innermost
-- declaration covering @(file, line, col)@ (smallest span area,
-- name tie-break, the same order as 'mcpCallPrepare'), with the
-- signature cut to 'slice12MaxDetail' characters by
-- 'truncateDetail'. The @depth@ selects the enclosing scope (@0@ is
-- the innermost; each step walks one span outward); a depth past the
-- last enclosing scope refuses fail-closed. 'mcpEvalShadow' answers
-- @ghcd.eval_shadow@: it resolves the head symbol of an expression
-- (module-qualified @Mod.name@ via 'mcpResolveQualified', bare names
-- via 'lookupDeclByName') and describes its declaration record
-- without forcing anything -- the answer always carries
-- @forced: False@, the same peek-without-forcing contract as DAP
-- @evaluate@ outside a @repl@ context. Non-terminating and unsafe
-- forcing is refused before any resolution: over-long expressions
-- (@> 256@ characters), paren-nesting deeper than the caller depth
-- (clamped to 'slice12MaxDepth'), and expressions mentioning unsafe
-- tokens (@unsafe@, @foreign@, @iserv@, @IO@, @performIO@) all fail
-- closed. Unknown files, invalid positions and malformed depths
-- fail closed with @type-@\/@shadow-@ -prefixed messages (wired as
-- @-32602@); span misses and unresolvable symbols keep the dispatcher
-- code (@-32000@), matching the Slice 4 contract. All three are pure
-- queries over immutable snapshots. The declaration inventory
-- feeding them is really parsed (see 'GhcdSlice12Check').
--
-- See Note [Slice 12 cross-module type_at and eval_shadow] at
-- 'mcpTypeAt', 'mcpEvalShadow' and 'mcpResolveQualified'.
--
-- See Note [Slice 12 cross-module hover, signature help and shadow
-- evaluation] in 'LspServer'.

-- | Maximum shadow-expression characters: longer inputs refuse
-- fail-closed instead of entering the resolver. See Note [Slice 12
-- cross-module type_at and eval_shadow].
slice12MaxExprLen :: Int
slice12MaxExprLen = 256

-- | Tokens that mark a shadow expression unsafe to force: the shadow
-- peek never executes code, and these refuse before resolution.
-- See Note [Slice 12 cross-module type_at and eval_shadow].
shadowUnsafeTokens :: [String]
shadowUnsafeTokens =
  ["unsafe", "Unsafe", "unsafePerformIO", "foreign", "Foreign",
   "iserv", "IO", "performIO"]

-- | Module declared by one epoch file: the head @"module M"@ line,
-- or 'Nothing' for files without one (fail closed: qualified
-- resolution never guesses). See Note [Slice 12 cross-module
-- type_at and eval_shadow].
fileModuleOf :: WorkspaceEpoch -> String -> Maybe String
fileModuleOf ep f = case Map.lookup f (epFiles ep) of
  Nothing -> Nothing
  Just wf -> case [m | l <- wfLines wf, Just m <- [moduleHead l]] of
    (m : _) -> Just m
    [] -> Nothing
  where
    moduleHead :: String -> Maybe String
    moduleHead l = case words l of
      ("module" : m : _) -> Just (takeMod m)
      _otherwise -> Nothing
    takeMod :: String -> String
    takeMod m = takeWhile isModChar m
    isModChar :: Char -> Bool
    isModChar c = isAlphaNum c || c == '.' || c == '_' || c == '\''

-- | Resolve a plain or module-qualified spelling to its declaration
-- record: @"Mod.name"@ routes to the declaration named @name@ in the
-- file declaring module @Mod@; a bare name uses 'lookupDeclByName'.
-- Anything else is 'Nothing' (fail closed). See Note [Slice 12
-- cross-module type_at and eval_shadow].
mcpResolveQualified :: WorkspaceEpoch -> String -> Maybe DeclRecord
mcpResolveQualified ep spelling = case splitQualified spelling of
  (Nothing, name) -> lookupDeclByName ep name
  (Just q, name) ->
    case [d | d <- Map.elems (epDecls ep)
            , declName d == name
            , fileModuleOf ep (declFile d) == Just q] of
      (d : _) -> Just d
      [] -> Nothing

-- | Span area for innermost selection: the smallest covering span
-- wins, ties break by name (the same order as 'mcpCallPrepare').
-- See Note [Slice 12 cross-module type_at and eval_shadow].
spanArea12 :: Span -> Int
spanArea12 sp = (spanEndLine sp - spanStartLine sp) * 1000
                + (spanEndCol sp - spanStartCol sp)

-- | Whether @(line, col)@ lies inside a span. See Note [Slice 12
-- cross-module type_at and eval_shadow].
coversAt12 :: Int -> Int -> Span -> Bool
coversAt12 pl pc sp =
  (spanStartLine sp, spanStartCol sp) <= (pl, pc)
  && (pl, pc) <= (spanEndLine sp, spanEndCol sp)

-- | Position-addressed declaration query over one epoch: @(name,
-- truncated signature, span)@ for the declaration covering
-- @(file, line, col)@ at enclosing-scope @depth@ (@0@ is innermost),
-- or the structured refusal. Total and fail-closed. See Note [Slice
-- 12 cross-module type_at and eval_shadow].
mcpTypeAt :: WorkspaceEpoch -> String -> Int -> Int -> Int
          -> Either String (String, String, Span)
mcpTypeAt ep f l c depth
  | l < 1 || c < 0 =
      Left ("type-bad-position: "
            ++ "type_at needs a positive line and non-negative col")
  | depth < 0 =
      Left ("type-bad-depth: "
            ++ "type_at needs a non-negative depth")
  | otherwise = case Map.lookup f (epFiles ep) of
      Nothing -> Left ("type-unknown-file: unknown file: " ++ f)
      Just _wf -> case sortOn (\d -> (spanArea12 (declSpan d)
                                    , declName d))
                              [d | d <- Map.elems (epDecls ep)
                                 , declFile d == f
                                 , coversAt12 l c (declSpan d)] of
        [] -> Left ("type-no-symbol: no declaration at "
                    ++ f ++ ":" ++ show l ++ ":" ++ show c)
        ordered
          | depth >= length ordered ->
              Left ("type-no-symbol: no declaration at depth "
                    ++ show depth ++ " in " ++ f ++ ":"
                    ++ show l ++ ":" ++ show c)
          | otherwise -> case drop depth ordered of
              (d : _) -> Right (declName d
                              , truncateDetail slice12MaxDetail (declSig d)
                              , declSpan d)
              [] -> Left ("type-no-symbol: no declaration at depth "
                         ++ show depth ++ " in " ++ f ++ ":"
                         ++ show l ++ ":" ++ show c)

-- | Declaration span for a shadow answer: the resolved declaration's
-- span, or the epoch file's null span when the name no longer
-- resolves (total: the dispatcher already resolved it once).
-- See Note [Slice 12 cross-module type_at and eval_shadow].
mcpShadowSpan :: WorkspaceEpoch -> String -> Span
mcpShadowSpan ep name = case mcpResolveQualified ep name of
  Just d -> declSpan d
  Nothing -> nullSpan (case Map.keys (epFiles ep) of
    (f : _) -> f
    [] -> "")

-- | Head symbol of a shadow expression: the first identifier run
-- (dots included, so qualified heads survive). See Note [Slice 12
-- cross-module type_at and eval_shadow].
shadowHeadSym :: String -> String
shadowHeadSym = takeWhile isSymChar . dropWhile (not . isSymChar)
  where
    isSymChar c = isAlphaNum c || c == '_' || c == '\'' || c == '.'

-- | Maximum paren-nesting depth of an expression string (total:
-- unmatched closers floor at zero). See Note [Slice 12
-- cross-module type_at and eval_shadow].
parenDepth :: String -> Int
parenDepth s = go s 0 0
  where
    go [] _cur mx = mx
    go (ch : rest) cur mx
      | ch == '(' = go rest (cur + 1) (max mx (cur + 1))
      | ch == ')' = go rest (max 0 (cur - 1)) mx
      | otherwise = go rest cur mx

-- | Alphanumeric tokens of an expression (dots and quotes split, so
-- @"Lib.inc"@ contributes @"Lib"@ and @"inc"@). See Note [Slice 12
-- cross-module type_at and eval_shadow].
exprTokens :: String -> [String]
exprTokens s = words [if isAlphaNum c then c else ' ' | c <- s]

-- | Shadow peek over one epoch: @(symbol, truncated signature,
-- forced)@ for the head symbol of an expression, where @forced@ is
-- always 'False' (nothing is ever forced). Over-long, too-deep and
-- unsafe expressions refuse before any resolution; unknown symbols
-- refuse after. Total and fail-closed. See Note [Slice 12
-- cross-module type_at and eval_shadow].
mcpEvalShadow :: WorkspaceEpoch -> String -> Int
              -> Either String (String, String, Bool)
mcpEvalShadow ep expr depth
  | null expr =
      Left ("shadow-bad-expr: "
            ++ "eval_shadow needs a non-empty expression")
  | length expr > slice12MaxExprLen =
      Left ("shadow-too-long: "
            ++ "eval_shadow refuses expressions over 256 characters")
  | depth < 0 =
      Left ("shadow-bad-depth: "
            ++ "eval_shadow needs a non-negative depth")
  | parenDepth expr > min depth slice12MaxDepth =
      Left ("shadow-too-deep: "
            ++ "eval_shadow refuses nesting past the depth limit")
  | any (`elem` shadowUnsafeTokens) (exprTokens expr) =
      Left ("shadow-unsafe: "
            ++ "eval_shadow never forces unsafe expressions")
  | otherwise = case mcpResolveQualified ep (shadowHeadSym expr) of
      Nothing -> Left ("shadow-unknown-symbol: unknown symbol: "
                       ++ shadowHeadSym expr)
      Just d -> Right (declName d
                      , truncateDetail slice12MaxDetail (declSig d)
                      , False)

-- | The ten normative MCP method names: the six speculation tools plus
-- the Slice 4 code-intelligence tools (@ghcd.diagnostics@,
-- @ghcd.definition@, @ghcd.references@) and the posted-snapshot paused
-- inspection (@ghcd.dap_inspect@).
toolNames :: [String]
toolNames =
  [ "ghcd.speculate_patch"
  , "ghcd.get_decl_slice"
  , "ghcd.inspect_holes"
  , "ghcd.fill_hole"
  , "ghcd.audit_perf_facts"
  , "ghcd.check_equiv"
  , "ghcd.diagnostics"
  , "ghcd.definition"
  , "ghcd.references"
  , "ghcd.dap_inspect"
  ]

-- | Dispatcher methods additionally accepted by @tools/call@ beyond
-- 'toolNames': the position query (@ghcd.type_at@), the shadow peek
-- (@ghcd.eval_shadow@), the Slice 10 rename plan and token stream
-- (@ghcd.rename_plan@, @ghcd.tokens_full@), the Slice 11 symbol
-- search, document symbols and call hierarchy, the Slice 16
-- shadow inspection and hot-swap status (@ghcd.shadow_inspect@,
-- @ghcd.hotswap_status@), the Slice 17 cross references,
-- watchpoints and symbol search (@ghcd.cross_refs@,
-- @ghcd.watchpoint@, @ghcd.symbol_search@), the Slice 19
-- unified call hierarchy (@ghcd.call_hierarchy@,
-- @ghcd_call_hierarchy@), the Slice 20 dependency-graph impact
-- scope (@ghcd.scc_impact@, @ghcd_scc_impact@), and the Slice 21
-- typed-hole candidates (@ghcd.type_hole_candidates@,
-- @ghcd_type_hole_candidates@). They stay out of
-- @tools/list@, which reports exactly the ten normative tools (see
-- Note [Position and shadow evaluation methods] and Note [Slice 10
-- MCP rename and token methods] in 'GhcdMcpJsonRpc', Note
-- [Slice 11 MCP symbol search, document symbols and call hierarchy]
-- above, Note [Slice 16 MCP shadow inspection and hot-swap
-- status] above, Note [Slice 17 MCP cross references,
-- watchpoints and symbol search] below, Note [Slice 20 MCP
-- dependency-graph impact scope] below, and Note [Slice 21 MCP
-- typed-hole candidates] below).
extraCallTools :: [String]
extraCallTools =
  ["ghcd.type_at", "ghcd.eval_shadow", "ghcd.rename_plan", "ghcd.tokens_full"
  , "ghcd.workspace_symbol", "ghcd.document_symbols", "ghcd.call_prepare"
  , "ghcd.call_incoming", "ghcd.call_outgoing"
  , "ghcd.shadow_inspect", "ghcd.hotswap_status"
  , "ghcd.cross_refs", "ghcd.watchpoint", "ghcd.symbol_search"
  , "ghcd.rename_symbol", "ghcd.hot_swap_diff"
  , "ghcd_rename_symbol", "ghcd_hot_swap_diff"
  , "ghcd.call_hierarchy", "ghcd_call_hierarchy"
  , "ghcd.scc_impact", "ghcd_scc_impact"
  , "ghcd.type_hole_candidates", "ghcd_type_hole_candidates"]

-- Note [W288-g09 MCP tool effects and bounded framing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Every dispatcher method now carries an explicit effect
-- classification ('mcpToolEffectOf'): exactly the overlay-minting
-- tools (@ghcd.speculate_patch@, which creates a child epoch over
-- edits, and @ghcd.commit_overlay@, which seals one) mutate resident
-- state; every other known tool — the ten normative tools, the
-- 'extraCallTools' queries, and @ghcd.status@ — is read-only and
-- computes its answer over an immutable snapshot. Classification
-- runs on the canonical spelling ('GhcdMcpTypes.canonicalMcpToolName'),
-- so the underscore aliases classify exactly like their dotted forms
-- and cannot smuggle a mutation past the gate by spelling. A
-- read-only call carrying a mutation parameter
-- ('GhcdMcpTypes.mcpMutationParamNames': an edit payload, or an
-- @apply@/@commit@/@write@/@overlay@ opt-in not explicitly @false@)
-- refuses @-32602@ in 'validateMcpRequest' — directly for
-- @ghcd.*@ methods and through 'validateMcpToolCall' for
-- @tools/call@ — instead of silently ignoring the caller's intent
-- while answering as if the request were a pure query. Rename plans
-- keep @new_name@: they compute a plan and mutate nothing. Unknown
-- or mis-cased names classify as 'Nothing'. Frame bounds are wire
-- budgets: 'checkFrameText' and 'validateMcpRequestText' now measure
-- UTF-8 bytes ('GhcdMcpEpoch.checkFrameTextBytes'), not 'Char'
-- count, so multibyte input cannot undercount the limit by up to 4x.
-- Socket framing lives in "GhcdMcpTransport" with the same bound.
--
-- See Note [W288-g09 MCP tool effects and bounded framing] at
-- 'mcpToolEffectOf', 'checkReadOnlyToolParams' and
-- 'validateMcpToolCall'.

-- | Whether a tool may change resident state. See Note
-- [W288-g09 MCP tool effects and bounded framing].
data McpToolEffect
  = ReadOnlyTool
  | OverlayMutatingTool
  deriving (Eq, Show)

-- | Every dispatchable tool name: the ten normative tools, the
-- @tools/call@ extras, and the two dispatcher-only methods
-- (@ghcd.commit_overlay@, @ghcd.status@). See Note
-- [W288-g09 MCP tool effects and bounded framing].
allMcpToolNames :: [String]
allMcpToolNames =
  toolNames ++ extraCallTools ++ ["ghcd.commit_overlay", "ghcd.status"]

-- | Effect classification of a tool name in either spelling, or
-- 'Nothing' for an unknown or mis-cased name. See Note
-- [W288-g09 MCP tool effects and bounded framing].
mcpToolEffectOf :: String -> Maybe McpToolEffect
mcpToolEffectOf name = case canonicalMcpToolName name of
  "ghcd.speculate_patch" -> Just OverlayMutatingTool
  "ghcd.commit_overlay" -> Just OverlayMutatingTool
  canonical | canonical `elem` allMcpToolNames -> Just ReadOnlyTool
  _unknown -> Nothing

-- | Is this (either spelling) a known read-only tool? See Note
-- [W288-g09 MCP tool effects and bounded framing].
isReadOnlyMcpTool :: String -> Bool
isReadOnlyMcpTool name = mcpToolEffectOf name == Just ReadOnlyTool

-- | Refuse a mutation parameter on a read-only tool (an explicit
-- @false@ opt-in is a no-op and passes); unknown tools refuse too.
-- See Note [W288-g09 MCP tool effects and bounded framing].
checkReadOnlyToolParams :: String -> JVal -> Either String ()
checkReadOnlyToolParams name args = case mcpToolEffectOf name of
  Nothing -> Left ("unknown tool: " ++ canonicalMcpToolName name)
  Just OverlayMutatingTool -> Right ()
  Just ReadOnlyTool -> case args of
    JObject kvs -> case [k | (k, v) <- kvs
                           , k `elem` mcpMutationParamNames
                           , v /= JBool False] of
      (bad : _rest) -> Left ("read-only tool " ++ canonicalMcpToolName name
                             ++ " refuses mutation param: " ++ bad)
      [] -> Right ()
    _nonObject -> Left "invalid params: tool arguments must be an object"

-- | Validate one @tools/call@ envelope: the @name@ must resolve to a
-- known tool (either spelling), @arguments@ must be an object when
-- present, and a read-only tool must not carry mutation params.
-- Returns the canonical tool name. See Note
-- [W288-g09 MCP tool effects and bounded framing].
validateMcpToolCall :: JVal -> Either McpRpcError String
validateMcpToolCall (JObject kvs)
  | lookup "method" kvs /= Just (JString "tools/call") =
      rpcErr rid (-32602) "invalid params: not a tools/call request"
  | otherwise = case lookup "params" kvs of
      Just (JObject parms) -> case lookup "name" parms of
        Just (JString name) -> case mcpToolEffectOf name of
          Nothing -> rpcErr rid (-32602) ("unknown tool: " ++ name)
          Just _eff -> case lookup "arguments" parms of
            Just args@(JObject _ps) -> case checkReadOnlyToolParams name args of
              Left msg -> rpcErr rid (-32602) ("invalid params: " ++ msg)
              Right _ok -> Right (canonicalMcpToolName name)
            Just _nonObject ->
              rpcErr rid (-32602) "invalid params: tools/call arguments must be an object"
            Nothing -> Right (canonicalMcpToolName name)
        Just _nonString -> rpcErr rid (-32602) "invalid params: tools/call name must be a string"
        Nothing -> rpcErr rid (-32602) "invalid params: tools/call needs name"
      _nonObject -> rpcErr rid (-32602) "invalid params: params must be an object"
  where
    rid = rpcIdOf kvs
validateMcpToolCall _nonObject = rpcErr JNull (-32602) "invalid params: not an object"

-- ---------------------------------------------------------------------------
-- Slice 4 code-intelligence tools
-- ---------------------------------------------------------------------------
--
-- Note [Slice 4 code intelligence]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @ghcd.diagnostics@ replays the batch @--diagnostics-json@ mapping
-- (See 'GhcDiagnosticsJson') over one epoch: arity mismatches, unparsable
-- bodies, type mismatches, typed holes, and impurity-gate refusals, with
-- the same codes, severities, and ranked fixes as the batch emitter, in
-- @(file, startLine)@ order. @ghcd.definition@ resolves a symbol (stable
-- 'SymId' or plain declaration name) to its declaration span.
-- @ghcd.references@ reports the callers and callees of a symbol with
-- their declaration spans, depth-bounded like 'getDeclSlice'.
-- @ghcd.dap_inspect@ canonicalizes a caller-posted paused snapshot (the
-- DAP side posts the stopped thread's frames, TSO header, demand ids,
-- closure renders, and cost-centre chain captured at the breakpoint): it
-- validates every shape fail-closed, cross-checks demand ids against the
-- posted closures, and renders the canonical inspection — the same field
-- spec as engine 'ReqInspectPaused' (See Note [Paused TSO inspection] in
-- 'GhcdDapEngine'). The MCP surface holds no live debug session, so the
-- tool never fabricates threads: every frame, binding, and closure is
-- caller-supplied and validated.

-- | Resolve a stable symbol to its declaration record, if present.
lookupDeclRecord :: WorkspaceEpoch -> SymId -> Maybe DeclRecord
lookupDeclRecord ep sym = Map.lookup sym (epDecls ep)

-- | Resolve a plain declaration name to its first record, if present.
lookupDeclByName :: WorkspaceEpoch -> String -> Maybe DeclRecord
lookupDeclByName ep name =
  case filter ((== name) . declName) (Map.elems (epDecls ep)) of
    (d : _) -> Just d
    [] -> Nothing

-- | Epoch diagnostics for one epoch (optionally one file), in @(file,
-- startLine)@ order. Total: unknown files simply contribute nothing.
--
-- Note [W276 MCP in-process diagnostics and epoch refusal]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Goal 0037 @exe:ghc --mcp@ folds diagnostics into the unified binary:
-- the typecheck replay below runs entirely in-process over the
-- resident epoch snapshot (no subprocess spawn, no filesystem read),
-- and the epoch token resolves through 'requireEpochForTool' so an
-- evicted (stale) token refuses distinctly from a never-issued
-- (unknown) one, both fail-closed with no diagnostics fabricated.
-- 'mcpDiagnosticsBound' additionally requires the presented daemon
-- fingerprint to match the store binding
-- ('GhcdMcpEpoch.validateEpochTokenBoundIO', INV-COMP-008): a drifted
-- daemon epoch, a malformed fingerprint, or an unbound store refuses
-- before any decl is inspected. See Note [W276 MCP in-process
-- diagnostics and epoch refusal] at 'mcpDiagnostics',
-- 'mcpDiagnosticsOf' and 'mcpDiagnosticsBound'.
mcpDiagnostics :: MVar EpochStore -> EpochId -> Maybe String -> IO (Either String [Diagnostic])
mcpDiagnostics mv eid mfile = do
  mep <- requireEpochForTool mv eid
  pure (fmap (\ep -> mcpDiagnosticsOf ep mfile) mep)

-- | Pure in-process typecheck replay over one resolved snapshot:
-- arity, parse, type, hole and impurity diagnostics in @(file,
-- startLine)@ order. See Note [W276 MCP in-process diagnostics and
-- epoch refusal].
mcpDiagnosticsOf :: WorkspaceEpoch -> Maybe String -> [Diagnostic]
mcpDiagnosticsOf ep mfile =
  let decls = [d | d <- Map.elems (epDecls ep), maybe True (== declFile d) mfile]
      tenv = topEnvOf ep
  in sortOn (\dg -> (diagFile dg, spanStartLine (diagSpan dg)))
       (concatMap (diagOne tenv) decls)
  where
    diagOne tenv d =
      let file = declFile d
          defSp = declSpan d
          name = declName d
          sig = parseSig (declSig d)
          (argTs, resT) = splitTopSig sig
          params = declParams d
      in if length argTs /= length params
         then [ Diagnostic GhcArityMismatch SevError file defSp
                  ("arity mismatch for " ++ name) (Just (declSig d))
                  (Just ("params: " ++ unwords params)) []
                  [FixEdit file defSp (declBody d) 0]
              ]
         else case parseExpr (declBody d) of
           Left e ->
             [ Diagnostic GhcUnboundVar SevError file defSp
                 ("cannot parse body of " ++ name ++ ": " ++ e) (Just (declSig d)) Nothing []
                 [FixEdit file defSp ("def " ++ name ++ " " ++ unwords params ++ " = 0") 0]
             ]
           Right body ->
             let env = Map.union (Map.fromList (zip params argTs)) tenv
             in case checkDecl tenv params body sig of
               Left te ->
                 [ Diagnostic GhcTypeMismatch SevError file defSp
                     ("type mismatch in " ++ name ++ ": " ++ teNote te)
                     (Just (teExpected te)) (Just (teActual te))
                     [(v, sigVarSpan (declSig d) defSp v) | v <- sigTypeVars sig]
                     [ FixAstPatch name (declSym d) (canonExpr body) 0
                     , FixEdit file defSp ("def " ++ name ++ " " ++ unwords params ++ " = 0") 1
                     ]
                 ]
               Right () ->
                 let holes = collectHoles env body resT
                 in map (holeDiagOne file defSp name (declSig d)) holes
                    ++ gateDiagsOne file defSp name (declBody d)
    holeDiagOne file defSp name sigStr (i, want, _) =
      let hid = "h" ++ show (i :: Int)
      in Diagnostic GhcHoleFound SevWarning file defSp
        ("typed hole " ++ hid ++ " in " ++ name) (Just (canonSig want)) Nothing
        [(v, sigVarSpan sigStr defSp v) | v <- sigTypeVars (parseSig sigStr)]
        [ FixEdit file defSp ("def " ++ name ++ " = 0 -- " ++ hid) 0
        , FixAstPatch name (symIdOf "main" "Main" name NsValue) ("(fill " ++ hid ++ " 0)") 1
        ]
    gateDiagsOne file defSp name bodyStr =
      case checkEditPure bodyStr (spanStartLine defSp) of
        Left rej ->
          [ Diagnostic GhcImpurityBlocked SevError file defSp
              ("impurity gate refusal in " ++ name ++ ": " ++ rejSymbol rej)
              Nothing Nothing []
              [FixEdit file defSp ("-- blocked: " ++ show (rejCategory rej)) 0]
          ]
        Right () -> []

-- | Daemon-epoch-bound diagnostics: fingerprint first (malformed,
-- unbound or drifted refuses, INV-COMP-008), then the stale/unknown
-- epoch refusal, then the in-process replay. See Note [W276 MCP
-- in-process diagnostics and epoch refusal].
mcpDiagnosticsBound :: MVar EpochStore -> String -> EpochId -> Maybe String -> IO (Either String [Diagnostic])
mcpDiagnosticsBound mv fp eid mfile = do
  mep <- validateEpochTokenBoundIO mv fp eid
  case mep of
    Left tokErr -> pure (Left (renderEpochTokenError tokErr))
    Right ep -> pure (Right (mcpDiagnosticsOf ep mfile))

-- | Callers and callees of a symbol with declaration spans, depth-bounded
-- like 'getDeclSlice'. Total: unknown symbols give 'Nothing'.
mcpReferences :: WorkspaceEpoch -> SymId -> Int -> Maybe ([(String, Span)], [(String, Span)])
mcpReferences ep sym depth = case Map.lookup sym (epDecls ep) of
  Nothing -> Nothing
  Just d ->
    let allDecls = Map.elems (epDecls ep)
        bodyE = either (const (Hole Nothing)) id (parseExpr (declBody d))
        byName = declsByName allDecls
        refSets = refSetsBySym allDecls
        callees0 = ordNubMcp (freeFunRefs bodyE)
        callers0 = ordNubMcp
          [declName c | c <- allDecls
                      , Set.member (declName d)
                          (Map.findWithDefault Set.empty
                             (declSym c) refSets)]
        n = max 0 depth
        spanOf n2 = case Map.lookup n2 byName of
          Just r -> declSpan r
          Nothing -> nullSpan (declFile d)
    in Just ( [(c, spanOf c) | c <- take n callers0]
            , [(c, spanOf c) | c <- take n callees0] )

-- Note [Slice 8 MCP symbol-references query]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'mcpSymbolReferencesAt' is the position-addressed twin of
-- 'mcpReferences': it resolves @(file, line, col)@ to the covering
-- declaration and reports its callers and callees with declaration
-- spans, depth-bounded like 'getDeclSlice'. Lines are 1-based, columns
-- 0-based; an unknown file, a non-positive line, a negative column,
-- or a position outside every declaration span yields 'Nothing'
-- (fail closed, never a neighbouring guess). It is served as the
-- position form of @ghcd.references@ (See 'GhcdMcpJsonRpc.doReferences'):
-- the @tools/call@ layer additionally refuses a @file@ argument naming
-- no loaded file with @-32602@, so stale URIs never reach this lookup.
--
-- See Note [Slice 8 MCP symbol-references query] at
-- 'mcpSymbolReferencesAt'.

-- | Callers and callees of the declaration covering @(file, line,
-- col)@, depth-bounded like 'mcpReferences'. Total and fail-closed:
-- unknown files, invalid positions, and span misses give 'Nothing'.
-- See Note [Slice 8 MCP symbol-references query].
mcpSymbolReferencesAt :: WorkspaceEpoch -> String -> Int -> Int -> Int
                      -> Maybe (String, [(String, Span)], [(String, Span)])
mcpSymbolReferencesAt ep f l c depth
  | l < 1 || c < 0 = Nothing
  | otherwise = case sortOn (\d -> (spanArea (declSpan d), declName d))
                            [d | d <- Map.elems (epDecls ep)
                               , declFile d == f
                               , coversSpanAt l c (declSpan d)] of
      [] -> Nothing
      (d : _rest) -> case mcpReferences ep (declSym d) depth of
        Nothing -> Nothing
        Just (callers, callees) -> Just (declName d, callers, callees)
  where
    coversSpanAt pl pc sp =
      (spanStartLine sp, spanStartCol sp) <= (pl, pc)
      && (pl, pc) <= (spanEndLine sp, spanEndCol sp)
    spanArea sp = (spanEndLine sp - spanStartLine sp) * 1000
                  + (spanEndCol sp - spanStartCol sp)

-- | Canonicalize a caller-posted paused snapshot (See Note [Slice 4 code
-- intelligence]). Every shape violation fails closed with a stable
-- message; demand ids must resolve against the posted closures.
dapInspectSnapshot :: JVal -> Either String JVal
dapInspectSnapshot v = case v of
  JObject kvs -> do
    tid <- reqThread kvs
    frames <- reqFrames kvs
    (label, mask, blocked) <- reqTso kvs
    demand <- reqDemand kvs
    closures <- reqClosures kvs demand
    costs <- reqCosts kvs
    let n = length frames
        tso = jObj
          [ ("thread", jNum tid)
          , ("label", jStr label)
          , ("mask", jStr mask)
          , ("blocked_on", maybe jNull jStr blocked)
          , ("depth", jNum (toInteger n))
          , ("demand_depth", jNum (toInteger (length demand)))
          ]
        frs = [ jObj [ ("id", jNum i)
                     , ("name", jStr fName)
                     , ("kind", jStr fKind)
                     , ("provenance", jStr fProv)
                     , ("line", jNum fLine)
                     , ("endLine", jNum fEnd)
                     , ("callTarget", maybe jNull jStr fCall)
                     ]
              | (i, (fName, fKind, fProv, fLine, fEnd, fCall)) <- zip [1 :: Integer ..] frames
              ]
        binds = jArr (concat
          [ [ bindRow i "name" fName
            , bindRow i "kind" fKind
            , bindRow i "provenance" fProv
            , bindRow i "line" (show fLine)
            , bindRow i "callTarget" (maybe "<none>" id fCall)
            ]
          | (i, (fName, fKind, fProv, fLine, _end, fCall)) <- zip [1 :: Integer ..] frames
          ])
    pure (jObj [ ("thread", jNum tid)
               , ("tso", tso)
               , ("frames", jArr frs)
               , ("bindings", binds)
               , ("closures", jArr closures)
               , ("cost_trace", jArr (map jStr costs))
               ])
  _nonObject -> Left "dap_inspect needs an object snapshot"
  where
    bindRow i n2 val = jObj [ ("frame", jNum i)
                            , ("name", jStr n2)
                            , ("value", jStr val)
                            , ("variablesReference", jNum 0)
                            ]
    reqThread tkvs = case lookup "thread" tkvs of
      Just (JNumber tid) | tid >= 1 -> Right tid
      Just _badThread -> Left "dap_inspect needs a positive integer thread"
      Nothing -> Left "dap_inspect needs a positive integer thread"
    reqFrames fkvs = case lookup "frames" fkvs of
      Just (JArray frs) -> mapM frameOf frs
      Just _badFrames -> Left "dap_inspect needs a frames array"
      Nothing -> Left "dap_inspect needs a frames array"
    frameOf f = case f of
      JObject fvs -> do
        fName <- reqStr "name" fvs
        fKind <- reqKind fvs
        fProv <- reqStr "provenance" fvs
        fLine <- reqLine "line" fvs
        fEnd <- reqLine "endLine" fvs
        fCall <- reqCall fvs
        if fLine >= 1 && fEnd >= fLine
          then Right (fName, fKind, fProv, fLine, fEnd, fCall)
          else Left "dap_inspect frame lines must satisfy 1 <= line <= endLine"
      _badFrame -> Left "dap_inspect frames must be objects"
    reqStr k fvs = case lookup k fvs of
      Just (JString s2) -> Right s2
      Just _badField -> Left ("dap_inspect frame needs string " ++ k)
      Nothing -> Left ("dap_inspect frame needs string " ++ k)
    reqKind fvs = case lookup "kind" fvs of
      Just (JString k2)
        | k2 == "ActiveFrame" || k2 == "ThunkUpdateFrame" || k2 == "CatchFrame" -> Right k2
      Just _badKind -> Left "dap_inspect frame kind must name a frame kind"
      Nothing -> Left "dap_inspect frame kind must name a frame kind"
    reqLine k fvs = case lookup k fvs of
      Just (JNumber n2) -> Right n2
      Just _badLine -> Left ("dap_inspect frame needs integer " ++ k)
      Nothing -> Left ("dap_inspect frame needs integer " ++ k)
    reqCall fvs = case lookup "callTarget" fvs of
      Just JNull -> Right Nothing
      Just (JString s2) -> Right (Just s2)
      Just _badCall -> Left "dap_inspect callTarget must be a string or null"
      Nothing -> Right Nothing
    reqTso tkvs = case lookup "tso" tkvs of
      Just (JObject tvs) -> do
        label <- case lookup "label" tvs of
          Just (JString s2) -> Right s2
          Just _badLabel -> Left "dap_inspect tso needs a string label"
          Nothing -> Left "dap_inspect tso needs a string label"
        mask <- case lookup "mask" tvs of
          Just (JString m2)
            | m2 == "Unmasked" || m2 == "MaskedInterruptible" || m2 == "MaskedUninterruptible" -> Right m2
          Just _badMask -> Left "dap_inspect tso mask must name a mask state"
          Nothing -> Left "dap_inspect tso mask must name a mask state"
        blocked <- case lookup "blocked_on" tvs of
          Just JNull -> Right Nothing
          Just (JString s2) -> Right (Just s2)
          Just _badBlocked -> Left "dap_inspect blocked_on must be a string or null"
          Nothing -> Right Nothing
        pure (label, mask, blocked)
      Just _badTso -> Left "dap_inspect needs a tso object"
      Nothing -> Left "dap_inspect needs a tso object"
    reqDemand dkvs = case lookup "demand" dkvs of
      Just (JArray ds) -> mapM demandOf ds
      Just _badDemand -> Left "dap_inspect needs a demand id array"
      Nothing -> Left "dap_inspect needs a demand id array"
    demandOf d = case d of
      JNumber n2 | n2 >= 0 -> Right n2
      _badDemand -> Left "dap_inspect demand ids must be non-negative integers"
    reqClosures ckvs demand = case lookup "closures" ckvs of
      Just (JArray cs) -> do
        parsed <- mapM closureOf cs
        let have = [i | (i, _r) <- parsed]
        case [i | i <- demand, not (i `elem` have)] of
          (dangling : _) -> Left ("dap_inspect dangling demand id " ++ show dangling)
          [] -> pure [ jObj [("id", jNum i), ("rendered", jStr r)] | (i, r) <- parsed]
      Just _badClosures -> Left "dap_inspect needs a closures array"
      Nothing -> Left "dap_inspect needs a closures array"
    closureOf c = case c of
      JObject cvs -> case (lookup "id" cvs, lookup "rendered" cvs) of
        (Just (JNumber i), Just (JString r)) | i >= 0 -> Right (i, r)
        _badClosure -> Left "dap_inspect closures need non-negative id and string rendered"
      _badClosure -> Left "dap_inspect closures need non-negative id and string rendered"
    reqCosts ckvs = case lookup "cost_trace" ckvs of
      Just (JArray cs) -> mapM costOf cs
      Just _badCosts -> Left "dap_inspect needs a cost_trace string array"
      Nothing -> Left "dap_inspect needs a cost_trace string array"
    costOf c = case c of
      JString s2 -> Right s2
      _badCost -> Left "dap_inspect cost_trace entries must be strings"

-- ---------------------------------------------------------------------------
-- Slice 17 cross references, watchpoints and symbol search
-- ---------------------------------------------------------------------------

-- Note [Slice 17 MCP cross references, watchpoints and symbol search]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'mcpCrossRefs' answers @ghcd.cross_refs@ over one epoch: the
-- target declaration plus every home caller and callee (declaration
-- bodies re-parsed with the miniature-language parser like
-- 'mcpReferences'), each row carrying its role (@declaration@ or
-- @reference@). The @includeDeclaration@ toggle truncates the
-- declaration row exactly like
-- 'LspServer.workspaceReferencesToggled'; rows sort deterministically
-- by @(file, startLine, startCol, name, role)@ and truncate to the
-- caller limit clamped to 'mcpSlice17Cap'. A missing or empty
-- symbol, a non-positive limit and an unknown symbol refuse
-- fail-closed.
-- 'mcpWatchpoint' answers @ghcd.watchpoint@ over caller-posted
-- known references: the candidate validates through the shared
-- 'findBadWatchRefs' vocabulary (zero duplicated logic with
-- 'GhcdDapEngine'), so unknown access types and unknown references
-- refuse with the exact DAP messages; a valid candidate echoes
-- @(reference, accessType)@ without forcing anything.
-- 'mcpSymbolSearch' answers @ghcd.symbol_search@ over one epoch:
-- every declaration whose name matches the query by substring or
-- ordered-subsequence (fuzzy) order, each hit carrying its
-- data-driven kind (@12@ for functions with parameters, @13@
-- otherwise) and its container file, sorted by @(name, file)@ and
-- bounded by the caller limit clamped to 'mcpSlice17Cap'. An empty
-- query or a non-positive limit refuses fail-closed. All three are
-- pure queries over immutable snapshots: refused calls mutate
-- nothing.
--
-- See Note [Slice 17 MCP cross references, watchpoints and symbol
-- search] at 'mcpCrossRefs', 'mcpWatchpoint' and 'mcpSymbolSearch'.

-- | Bounded Slice 17 answer cap, mirroring
-- 'LspServer.slice17SymbolCap'. See Note [Slice 17 MCP cross
-- references, watchpoints and symbol search].
mcpSlice17Cap :: Int
mcpSlice17Cap = 100

-- | Cross references over one epoch: @(name, span, role)@ for the
-- target declaration (exactly when the toggle is set) plus every
-- home caller and callee, sorted by @(file, startLine, startCol,
-- name, role)@ and bounded by the caller limit clamped to
-- 'mcpSlice17Cap'. Fail closed on missing, empty or unknown symbols
-- and non-positive limits. See Note [Slice 17 MCP cross references,
-- watchpoints and symbol search].
mcpCrossRefs :: WorkspaceEpoch -> String -> Int -> Bool
             -> Either String [(String, Span, String)]
mcpCrossRefs ep name limit includeDecl
  | null name = Left "crossrefs-bad-symbol: cross_refs needs a non-empty symbol"
  | limit <= 0 = Left "crossrefs-bad-query: cross_refs needs a positive limit"
  | otherwise = case lookupDeclByName ep name of
      Nothing -> Left ("crossrefs-unknown-symbol: unknown symbol: " ++ name)
      Just d -> case mcpReferences ep (declSym d) (Map.size (epDecls ep)) of
        Nothing -> Left ("crossrefs-unknown-symbol: unknown symbol: " ++ name)
        Just (callers, callees) ->
          let declRow
                | includeDecl = [(declName d, declSpan d, "declaration")]
                | otherwise = []
              refRows = [(c, sp, "reference") | (c, sp) <- callers]
                     ++ [(c, sp, "reference") | (c, sp) <- callees]
              ordered = sortOn (\(n, sp, r) -> (spanFile sp
                                               , spanStartLine sp
                                               , spanStartCol sp, n, r))
                               (declRow ++ refRows)
          in Right (take (min limit mcpSlice17Cap) ordered)

-- | Watchpoint validation over caller-posted known references: the
-- candidate @(reference, accessType)@ validates through the shared
-- 'findBadWatchRefs' vocabulary and echoes back. Unknown access
-- types and unknown references refuse with the exact DAP messages;
-- nothing is ever forced. See Note [Slice 17 MCP cross references,
-- watchpoints and symbol search].
mcpWatchpoint :: [Int] -> Int -> String -> Either String (Int, String)
mcpWatchpoint knownRefs ref access =
  case findBadWatchRefs knownRefs [(ref, access)] of
    Just err -> Left err
    Nothing -> Right (ref, access)

-- | Ordered-subsequence (fuzzy) match shared with the Slice 17
-- symbol search. See Note [Slice 17 MCP cross references,
-- watchpoints and symbol search].
mcpFuzzy :: String -> String -> Bool
mcpFuzzy [] _cand = True
mcpFuzzy _q [] = False
mcpFuzzy (q : qs) (c : cs)
  | q == c = mcpFuzzy qs cs
  | otherwise = mcpFuzzy (q : qs) cs

-- | Symbol search over one epoch: @(name, span, kind, container)@
-- for every declaration matching by substring or fuzzy order,
-- sorted by @(name, file)@ and bounded by the caller limit clamped
-- to 'mcpSlice17Cap'. An empty query or a non-positive limit
-- refuses fail-closed. See Note [Slice 17 MCP cross references,
-- watchpoints and symbol search].
mcpSymbolSearch :: WorkspaceEpoch -> String -> Int
                -> Either String [(String, Span, Int, String)]
mcpSymbolSearch ep q limit
  | null q = Left "symbol-bad-query: symbol_search needs a non-empty query"
  | limit <= 0 = Left "symbol-bad-query: symbol_search needs a positive limit"
  | otherwise =
      Right (take (min limit mcpSlice17Cap) (sortOn (\(n, sp, _k, _c) -> (n, spanFile sp))
        [(declName d, declSpan d, mcpKindOf d, declFile d)
        | d <- Map.elems (epDecls ep)
        , q `isInfixOfM` declName d || mcpFuzzy q (declName d)]))
  where
    mcpKindOf :: DeclRecord -> Int
    mcpKindOf d
      | null (declParams d) = 13
      | otherwise = 12
    isInfixOfM :: String -> String -> Bool
    isInfixOfM needle hay = any (isPre needle) (tailsOf hay)
      where
        isPre [] _ = True
        isPre _ [] = False
        isPre (x : xs) (y : ys) = x == y && isPre xs ys
    tailsOf :: [a] -> [[a]]
    tailsOf [] = [[]]
    tailsOf s@(_ : rest) = s : tailsOf rest

-- ---------------------------------------------------------------------------
-- Slice 18 rename-by-symbol and hot-swap epoch diff
-- ---------------------------------------------------------------------------
--
-- Note [Slice 18 MCP rename-by-symbol and hot-swap epoch diff]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'mcpRenameSymbol' answers @ghcd.rename_symbol@ over one epoch: the
-- by-name twin of the cursor-addressed @ghcd.rename_plan@ (See Note
-- [Slice 10 MCP rename plan and semantic tokens]). The old name
-- resolves through the epoch declaration map (an empty symbol
-- refuses as @rename-bad-symbol@, an unknown one keeps the
-- dispatcher code @unknown symbol@); the new name validates through
-- the shared 'GhcdDapEngine.renameSymbolCheck' (See Note [Slice 18
-- rename preview and hot-swap epoch diff] there), so MCP, DAP and
-- LSP refuse reserved/shadowed/foreign/invalid-module targets with
-- byte-identical codes. The plan lists the target declaration plus
-- every caller and callee span via 'renamePlanForName'.
-- 'mcpHotSwapDiff' answers @ghcd.hot_swap_diff@ over two epochs
-- plus a retained breakpoint table: it projects both epochs to
-- @(function, file, startLine, endLine)@ inventories from their
-- declaration spans and runs the shared
-- 'GhcdDapEngine.hotSwapDiff' core, so the exact
-- changed/invalidated functions and affected breakpoints match the
-- DAP @hotSwapDiff@ rendering verbatim. Both are pure queries over
-- immutable snapshots: refused calls mutate nothing.
--
-- See Note [Slice 18 MCP rename-by-symbol and hot-swap epoch diff]
-- at 'mcpRenameSymbol', 'mcpHotSwapDiff' and 'renamePlanForName'.

-- | Rename plan for an already-resolved symbol name in one epoch, or
-- the structured refusal. Pure query over an immutable snapshot.
-- See Note [Slice 18 MCP rename-by-symbol and hot-swap epoch diff].
mcpRenameSymbol :: WorkspaceEpoch -> String -> String
                -> Either String McpRenamePlan
mcpRenameSymbol ep name newName
  | null name =
      Left "rename-bad-symbol: rename_symbol needs a non-empty symbol"
  | otherwise = case renameSymbolCheck homeBinders name newName of
      Left err -> Left err
      Right () -> case lookupDeclByName ep name of
        Nothing -> Left ("unknown symbol: " ++ name)
        Just d -> renamePlanForName ep (declFile d) name newName
  where
    homeBinders :: [String]
    homeBinders = [declName d | d <- Map.elems (epDecls ep)]

-- | Hot-swap epoch diff over two epochs plus a retained breakpoint
-- table: the exact changed, added and removed functions plus the
-- retained breakpoints they invalidate. Pure query over immutable
-- snapshots. See Note [Slice 18 MCP rename-by-symbol and hot-swap
-- epoch diff].
mcpHotSwapDiff :: WorkspaceEpoch -> WorkspaceEpoch -> [(String, [Int])]
               -> HotSwapDiff
mcpHotSwapDiff oldEp newEp bps =
  hotSwapDiff (proj oldEp) (proj newEp) bps
  where
    proj :: WorkspaceEpoch -> [(String, String, Int, Int)]
    proj ep =
      [(declName d, declFile d
       , spanStartLine (declSpan d), spanEndLine (declSpan d))
      | d <- Map.elems (epDecls ep)]

-- Note [Slice 20 MCP dependency-graph impact scope]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'mcpSccImpact' answers @ghcd.scc_impact@ (and the
-- @ghcd_scc_impact@ spelling) over one epoch: the deterministic
-- transitive dependents and invalidation scope for one changed
-- module or symbol. The key names one declaration (exact
-- 'declName'), one epoch file (exact 'declFile' or its basename,
-- with or without extension), so both @incM@ and @app.ws@ address
-- the same change a watcher or a folder delta would report; an
-- empty key fails closed (@symbol-bad-query@) and an unresolvable
-- key fails closed (@symbol-unknown-symbol@). Callers come from the
-- exact Slice 11 engine (free references of re-parsed bodies, home
-- declarations only, self-edges excluded), closed transitively with
-- a visited set so recursive declaration groups terminate; the
-- invalidation scope is the changed set plus its dependents and the
-- file list is the sorted owning files of the scope. Outputs are
-- sorted, so the LSP/daemon invalidation state ('LspServer'
-- 'workspaceApplyWatchedOverlay' downstream sets and the DAP
-- epoch-monotonic generation) and the tool agree byte-for-byte on
-- the same change. A pure query over an immutable snapshot: a
-- refused lookup mutates nothing.
--
-- See Note [Slice 20 MCP dependency-graph impact scope] at
-- 'SccImpact', 'mcpSccImpact' and 'renderSccImpact'.

-- | Deterministic impact scope of one change: the changed
-- declarations, their transitive dependents, the invalidation
-- scope (changed plus dependents) and the owning files, all
-- sorted. See Note [Slice 20 MCP dependency-graph impact scope].
data SccImpact = SccImpact
  { sciChanged :: ![String]
  , sciDependents :: ![String]
  , sciScope :: ![String]
  , sciFiles :: ![String]
  } deriving (Eq, Show)

-- | Transitive dependents and invalidation scope for a changed
-- module or symbol over one epoch. Pure query: a refusal mutates
-- nothing. See Note [Slice 20 MCP dependency-graph impact scope].
mcpSccImpact :: WorkspaceEpoch -> String -> Either String SccImpact
mcpSccImpact ep key
  | null key =
      Left "symbol-bad-query: scc_impact needs a non-empty symbol or module"
  | null changed =
      Left ("symbol-unknown-symbol: unknown symbol or module: " ++ key)
  | otherwise =
      Right (SccImpact (sort changed) (sort deps) (sort scope) files)
  where
    allDecls :: [DeclRecord]
    allDecls = Map.elems (epDecls ep)
    changed :: [String]
    changed
      | any ((== key) . declName) allDecls = [key]
      | otherwise =
          [declName d | d <- allDecls
                      , declFile d == key
                        || baseOf (declFile d) == key
                        || stemOf (declFile d) == key]
    -- Caller map and reference sets built once per call: each body
    -- is parsed exactly once, and the reverse caller index turns the
    -- transitive closure below into @O(V + E)@ instead of a per-node
    -- full-declaration scan (See Note [B3 GHCD LSP MCP Perf]).
    refSets :: Map SymId (Set.Set String)
    refSets = refSetsBySym allDecls
    callerMap :: Map String [String]
    callerMap = Map.map reverse (Map.fromListWith (++)
      [(r, [declName c]) | c <- allDecls
                         , r <- Set.toList
                             (Map.findWithDefault Set.empty
                                (declSym c) refSets)])
    callersOf :: String -> [String]
    callersOf name =
      filter (/= name) (Map.findWithDefault [] name callerMap)
    changedSet :: Set.Set String
    changedSet = Set.fromList changed
    scopeSet :: Set.Set String
    scopeSet = closeWork (Seq.fromList (sort changed)) Set.empty
    closeWork :: Seq.Seq String -> Set.Set String -> Set.Set String
    closeWork queue seen = case Seq.viewl queue of
      Seq.EmptyL -> seen
      (n Seq.:< rest)
        | n `Set.member` seen -> closeWork rest seen
        | otherwise -> closeWork (rest Seq.>< Seq.fromList (callersOf n))
                                 (Set.insert n seen)
    reach :: [String]
    reach = Set.toList scopeSet
    deps :: [String]
    deps = [n | n <- reach, not (n `Set.member` changedSet)]
    scope :: [String]
    scope = changed ++ deps
    scopeSetForFiles :: Set.Set String
    scopeSetForFiles = Set.fromList scope
    files :: [String]
    files = dedupSortedMcp (sort [declFile d | d <- allDecls
                                  , declName d `Set.member` scopeSetForFiles])
    baseOf :: String -> String
    baseOf p = reverse (takeWhile (/= '/') (reverse p))
    stemOf :: String -> String
    stemOf p = reverse (takeWhile (/= '.') (reverse (baseOf p)))

-- | Render one impact scope for the dispatcher. See Note [Slice 20
-- MCP dependency-graph impact scope].
renderSccImpact :: SccImpact -> JVal
renderSccImpact s = jObj
  [ ("changed", jArr (map jStr (sciChanged s)))
  , ("dependents", jArr (map jStr (sciDependents s)))
  , ("scope", jArr (map jStr (sciScope s)))
  , ("files", jArr (map jStr (sciFiles s)))
  ]

-- Note [Slice 21 MCP typed-hole candidates]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'mcpHoleCandidates' answers @ghcd.type_hole_candidates@ (and the
-- @ghcd_type_hole_candidates@ spelling) over one epoch: the
-- deterministic sorted candidate list for the typed holes of one
-- declaration. The key names one declaration (exact 'declName'); an
-- empty key fails closed (@hole-bad-query@), an unresolvable key
-- fails closed (@hole-unknown-symbol@), and a declaration with no
-- typed holes fails closed (@hole-no-hole@) instead of answering an
-- empty guess. Candidates union the in-scope locals of every hole in
-- the declaration (parameters plus the top-level environment, the
-- same scope 'inspectHoles' reports per hole) with the other
-- top-level declarations and the @0@\/@1@ literals, then sort
-- duplicate-free -- the exact vocabulary 'fillHole' accepts, so the
-- tool and the filler agree byte-for-byte on what a hole may take.
-- A pure query over an immutable snapshot (INV-COMP-006: no Python,
-- no search engine, no execution): a refused lookup mutates nothing.
--
-- See Note [Slice 21 MCP typed-hole candidates] at
-- 'mcpHoleCandidates' and 'renderHoleCandidates'.

-- | Deterministic sorted candidate list for the typed holes of one
-- declaration: @(declName, candidates)@. Pure query: a refusal
-- mutates nothing. See Note [Slice 21 MCP typed-hole candidates].
mcpHoleCandidates :: WorkspaceEpoch -> String -> Either String (String, [String])
mcpHoleCandidates ep key
  | null key =
      Left "hole-bad-query: type_hole_candidates needs a non-empty symbol"
  | otherwise = case lookupDeclByName ep key of
      Nothing -> Left ("hole-unknown-symbol: unknown declaration: " ++ key)
      Just d -> case parseExpr (declBody d) of
        Left err ->
          Left ("hole-bad-body: cannot parse body of " ++ key ++ ": " ++ err)
        Right body ->
          let sig = parseSig (declSig d)
              (argTs, resT) = splitTopSig sig
              env = Map.union (Map.fromList (zip (declParamsOf ep d) argTs))
                              (topEnvOf ep)
          in case collectHoles env body resT of
               [] ->
                 Left ("hole-no-hole: no typed holes in declaration: "
                       ++ key)
               holes ->
                 let locals = [n | (_i, _want, scope) <- holes
                                 , (n, _t) <- scope]
                     exports = [declName c | c <- Map.elems (epDecls ep)
                                           , declName c /= key]
                 in Right (key, dedupSortedMcp (sort (locals ++ ["0", "1"]
                                                 ++ exports)))

-- | Render one candidate list for the dispatcher. See Note [Slice 21
-- MCP typed-hole candidates].
renderHoleCandidates :: (String, [String]) -> JVal
renderHoleCandidates (name, cands) = jObj
  [ ("symbol", jStr name)
  , ("candidates", jArr (map jStr cands))
  ]

-- ---------------------------------------------------------------------------
-- W185 fail-closed protocol and epoch enforcement
-- ---------------------------------------------------------------------------
--
-- Note [W185 MCP protocol and epoch enforcement]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Goal 0037 folds @ghcd --mcp@ into the unified @ghcd@ single binary:
-- every tool call must resolve its epoch token against the resident
-- store (INV-COMP-008) and validate its params before touching any
-- snapshot, failing closed on stale tokens, unknown/malformed params
-- and oversized frames. 'requireEpochForTool' resolves one token to
-- its snapshot ('GhcdMcpEpoch.validateEpochToken', rendered with
-- 'GhcdMcpEpoch.renderEpochTokenError'); 'checkFrameText' bounds one
-- request line at 'GhcdMcpEpoch.maxMcpFrameBytes'; the
-- @validate*Args@ family pins each tool's params to the shapes
-- 'GhcdMcpCore.checkToolText', 'GhcdMcpCore.checkSliceDepth' and
-- 'GhcdMcpCore.checkEquivCount' accept. A refusal mutates nothing.
-- The JSON-RPC dispatcher wires these 'Left' messages to @-32602@
-- (params) and @-32000@ (epoch) without touching existing tools.
--
-- See Note [W185 MCP protocol and epoch enforcement] at
-- 'requireEpochForTool', 'checkFrameText', 'validateSliceArgs',
-- 'validateFillArgs', 'validateEquivArgs' and 'validateSpeculateArgs'.

-- | Resolve one tool call's epoch token to its snapshot (INV-COMP-008).
-- Stale (evicted), unknown (never issued) and bad tokens refuse
-- fail-closed with dispatcher-style messages. See Note [W185 MCP
-- protocol and epoch enforcement].
requireEpochForTool :: MVar EpochStore -> EpochId -> IO (Either String WorkspaceEpoch)
requireEpochForTool mv eid = do
  st <- readMVar mv
  case validateEpochToken st eid of
    Right ep -> pure (Right ep)
    Left tokErr -> pure (Left (renderEpochTokenError tokErr))

-- | A request frame must fit 'GhcdMcpEpoch.maxMcpFrameBytes' in
-- UTF-8 wire bytes, not 'Char' count (multibyte input undercounts
-- up to 4x). See Note [W185 MCP protocol and epoch enforcement] and
-- Note [W288-g09 MCP tool effects and bounded framing].
checkFrameText :: String -> Either String ()
checkFrameText frame = case checkFrameTextBytes frame of
  Right () -> Right ()
  Left tokErr -> Left (renderEpochTokenError tokErr)

-- | A @get_decl_slice@ call needs a non-empty symbol and a @0..32@
-- depth. See Note [W185 MCP protocol and epoch enforcement].
validateSliceArgs :: String -> Int -> Either String (String, Int)
validateSliceArgs sym depth = do
  sym2 <- checkToolText "symbol" sym
  depth2 <- checkSliceDepth depth
  pure (sym2, depth2)

-- | A @fill_hole@ call needs non-empty decl/hole names and a bounded
-- candidate. See Note [W185 MCP protocol and epoch enforcement].
validateFillArgs :: String -> String -> String
                 -> Either String (String, String, String)
validateFillArgs decl hole candidate = do
  decl2 <- checkToolText "decl" decl
  hole2 <- checkToolText "hole" hole
  cand2 <- checkToolText "candidate" candidate
  pure (decl2, hole2, cand2)

-- | A @check_equiv@ call needs a non-empty symbol and a terminating
-- sample count. See Note [W185 MCP protocol and epoch enforcement].
validateEquivArgs :: String -> Int -> Either String (String, Int)
validateEquivArgs sym numTests = do
  sym2 <- checkToolText "symbol" sym
  n2 <- checkEquivCount numTests
  pure (sym2, n2)

-- Note [W282-s7c MCP artifact edits and epoch check]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Sealed artifacts are not sources: an edit naming a @.hi@ or
-- @.bmstg@ file (any case) refuses in 'validateSpeculateArgs', so
-- neither the standalone schema gate nor the JSON-RPC dispatcher can
-- mint a child epoch by "editing" compiled output the warm cache
-- sealed under an older daemon epoch (INV-COMP-008).
-- 'checkMcpRequestEpoch' likewise validates every epoch token a
-- request carries against the presented fingerprint, not only the
-- first. See Note [W282-s7c MCP artifact edits and epoch check] at
-- 'validateSpeculateArgs' and 'checkMcpRequestEpoch'.
--
-- | A @speculate_patch@ edit list needs well-formed edits: a non-empty
-- file, @startLine >= 1@, @endLine >= startLine - 1@ (a pure insertion
-- uses @startLine == endLine + 1@), and bounded replacement text. At
-- most 1024 edits per call. See Note [W185 MCP protocol and epoch
-- enforcement].
validateSpeculateArgs :: [TextEdit] -> Either String [TextEdit]
validateSpeculateArgs edits
  | length edits > 1024 =
      Left "edits: too many edits (limit 1024)"
  | otherwise = mapM checkOne edits
  where
    checkOne e = do
      _artifact <- checkNotArtifact (editFile e)
      _file <- checkToolText "file" (editFile e)
      _start <- checkStart (editStartLine e)
      _end <- checkEnd (editStartLine e) (editEndLine e)
      _rep <- checkRep (editReplacement e)
      pure e
    -- INV-COMP-008: compiled artifacts (.hi/.bmstg) are sealed outputs,
    -- never editable sources; an edit naming one must refuse fail-closed
    -- instead of silently minting a child epoch over unchanged files.
    -- See Note [W282-s7c MCP artifact edits and epoch check].
    checkNotArtifact f
      | any (`isSuffixOf` lowerF) [".hi", ".bmstg"] =
          Left ("file: artifact edit refused (sealed output, not source): " ++ f)
      | otherwise = Right f
      where lowerF = map toLower f
    checkStart s
      | s < 1 = Left ("start_line: bad start_line " ++ show s)
      | otherwise = Right s
    checkEnd s e2
      | e2 < s - 1 =
          Left ("end_line: bad end_line " ++ show e2
            ++ " for start_line " ++ show s)
      | otherwise = Right e2
    checkRep rep =
      let total = sum (map utf8ByteLength rep) + length rep
      in if total > maxToolTextBytes
         then Left ("replacement: oversized replacement (limit "
           ++ show maxToolTextBytes ++ " chars)")
         else Right rep

-- ---------------------------------------------------------------------------
-- W277-s5c per-query flags/package-db isolation (INV-COMP-008)
-- ---------------------------------------------------------------------------
--
-- Note [W277-s5c MCP warm-cache isolation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Resident MCP state is sealed under the daemon epoch fingerprint
-- (compiler + RTS ABI + opt tier + target triple, 64 lowercase hex)
-- and a per-query seal over that call's flags/package selection.
-- 'validateQueryArgs' refuses malformed selections fail-closed
-- (flag-like or whitespace-bearing package-db operands, invalid
-- package names by the W274 shape, unknown opt tiers);
-- 'querySealOf' renders the canonical length-prefixed seal the
-- caller hands to 'DaemonWarmCache.planWarmRecompileForEpochQ';
-- 'checkResidentEpochQ' refuses epoch or seal mismatches before any
-- snapshot is touched. Nothing here mutates resident state: a
-- per-query selection lives only in that call's 'McpQuery' and its
-- seal, and a seal change forces warm-cache invalidation instead of
-- leaking bytecode across selections. The 64-hex shape check is
-- local (mirroring 'GhcdMcpEpoch') so the standalone @ghcd-mcp@
-- package stays dependency-free; the unified binary binds the same
-- strings through 'DaemonWarmCache'.
--
-- See Note [W277-s5c MCP warm-cache isolation] at 'validateQueryArgs',
-- 'querySealOf' and 'checkResidentEpochQ'.

-- | One call's compile flags / package selection. Plain data: it is
-- validated by 'validateQueryArgs' and reduced to a seal by
-- 'querySealOf'; it is never stored in resident session state.
data McpQuery = McpQuery
  { mqPackageDbs :: [String]
  , mqPackages :: [String]
  , mqHideAll :: Bool
  , mqOptTier :: String
  } deriving (Eq, Show)

-- | The empty selection: no package-dbs, no packages, nothing hidden,
-- no opt tier. See Note [W277-s5c MCP warm-cache isolation].
defaultMcpQuery :: McpQuery
defaultMcpQuery = McpQuery [] [] False ""

-- | Validate one query's selection fail-closed. See Note
-- [W277-s5c MCP warm-cache isolation].
validateQueryArgs :: McpQuery -> Either String McpQuery
validateQueryArgs q = do
  mapM_ checkDb (mqPackageDbs q)
  mapM_ checkPkg (mqPackages q)
  checkOpt (mqOptTier q)
  pure q
  where
    checkDb db
      | null db = Left "package-db: empty operand"
      | flagLike db =
          Left ("package-db: flag-like operand refused: " ++ db)
      | any (\c -> isSpace c || isControl c) db =
          Left ("package-db: whitespace/control operand refused: " ++ db)
      | otherwise = Right ()
    checkPkg pkg
      | validMcpPkgName pkg = Right ()
      | otherwise =
          Left ("package: invalid package name refused: " ++ pkg)
    checkOpt tier
      | tier `elem` ["", "0", "1", "2"] = Right ()
      | otherwise =
          Left ("opt tier: unknown opt tier refused: " ++ tier)
    flagLike ('-' : _rest) = True
    flagLike _other = False

-- | W274 package-name shape (see Note [W274
-- -package-db/-package/-hide-all-packages] in 'GhcdMain'): nonempty,
-- not flag-like, alphanumerics plus @- . _ +@. Local copy keeps this
-- module dependency-free for the standalone @ghcd-mcp@ package.
validMcpPkgName :: String -> Bool
validMcpPkgName [] = False
validMcpPkgName ('-' : _rest) = False
validMcpPkgName s = all (\c -> isAlphaNum c || c == '-' || c == '.'
  || c == '_' || c == '+') s

-- | Canonical length-prefixed seal of a validated query, for
-- 'DaemonWarmCache.planWarmRecompileForEpochQ'. Length-prefixing
-- makes the encoding unambiguous across field boundaries. See Note
-- [W277-s5c MCP warm-cache isolation].
querySealOf :: McpQuery -> String
querySealOf q =
  "mcp-query/v1\n" ++ field (mqOptTier q)
  ++ field (show (length (mqPackageDbs q)))
  ++ concatMap field (mqPackageDbs q)
  ++ field (show (length (mqPackages q)))
  ++ concatMap field (mqPackages q)
  ++ (if mqHideAll q then "1\n" else "0\n")
  where
    field f = show (length f) ++ ":" ++ f ++ "\n"

-- | Well-formed daemon epoch fingerprint: exactly 64 lowercase hex
-- chars (local copy; see Note [W277-s5c MCP warm-cache isolation]).
validMcpEpochFp :: String -> Bool
validMcpEpochFp fp =
  length fp == 64
    && all (\c -> ('0' <= c && c <= '9') || ('a' <= c && c <= 'f')) fp

-- | Resident epoch+seal handshake for one tool call: malformed
-- presented fingerprints, epoch mismatches and seal mismatches
-- refuse fail-closed, mutating nothing. See Note [W277-s5c MCP
-- warm-cache isolation].
checkResidentEpochQ :: String -> String -> String -> String
                    -> Either String ()
checkResidentEpochQ residentFp residentSeal presentedFp presentedSeal
  | not (validMcpEpochFp presentedFp) =
      Left "daemon epoch refused: malformed fingerprint"
  | null residentFp =
      Left "daemon epoch refused: unbound resident epoch"
  | residentFp /= presentedFp =
      Left ("daemon epoch mismatch: resident " ++ residentFp
        ++ " presented " ++ presentedFp)
  | residentSeal /= presentedSeal =
      Left ("warm cache query seal mismatch: resident "
        ++ residentSeal ++ " presented " ++ presentedSeal)
  | otherwise = Right ()

-- ---------------------------------------------------------------------------
-- W279-s7c bounded warm-cache capacity seal (INV-COMP-008)
-- ---------------------------------------------------------------------------
--
-- Note [W279-s7c bounded MCP warm seal]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The unified daemon's warm cache is memory-bounded (see Note
-- [W279-s7c bounded LRU warm cache] in 'DaemonWarmCache').
-- 'boundedQuerySealOf' folds the validated capacity into the
-- per-query seal, so a rapid capacity flip invalidates exactly like
-- a flags/package flip: 'checkResidentEpochQ' /
-- 'DaemonWarmCache.planWarmRecompileForEpochQ' refuse/mismatch
-- fail-closed and nothing is reused across the flip, while flipping
-- back re-seals under the presented pair only. Capacity bounds are
-- mirrored locally (@[1,65536]@) so this module stays
-- dependency-free for the standalone @ghcd-mcp@ package.
-- See Note [W279-s7c bounded MCP warm seal].

-- | Default MCP warm-cache capacity (mirrors 'DaemonWarmCache').
mcpDefaultWarmCacheCapacity :: Int
mcpDefaultWarmCacheCapacity = 1024

-- | Hard MCP warm-cache capacity ceiling (mirrors
-- 'DaemonWarmCache.maxWarmCacheCapacity').
mcpMaxWarmCacheCapacity :: Int
mcpMaxWarmCacheCapacity = 65536

-- | Validate a warm-cache capacity fail-closed. See Note
-- [W279-s7c bounded MCP warm seal].
validateWarmCacheCapacity :: Int -> Either String Int
validateWarmCacheCapacity cap
  | 1 <= cap && cap <= mcpMaxWarmCacheCapacity = Right cap
  | otherwise =
      Left ("warm cache capacity refused: " ++ show cap)

-- | Capacity-bound per-query seal: validates capacity and query,
-- then prefixes the capacity to 'querySealOf'. See Note
-- [W279-s7c bounded MCP warm seal].
boundedQuerySealOf :: Int -> McpQuery -> Either String String
boundedQuerySealOf cap q = do
  cap' <- validateWarmCacheCapacity cap
  _ <- validateQueryArgs q
  pure (show cap' ++ "\n" ++ querySealOf q)

-- ---------------------------------------------------------------------------
-- W278-s7c in-process module graph and CAS status (INV-COMP-008)
-- ---------------------------------------------------------------------------

-- Note [W278 in-process rebuild status]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'mcpCasStatusOf' derives the rebuild plan entirely in-process from
-- one resolved 'WorkspaceEpoch': @module@/@import@ heads of the epoch
-- files (fallback @Main@, matching 'parseWorkspaceFile') canonicalised
-- through 'buildModGraph' so pair/file insertion order can never flip
-- the result, plus a per-module CAS key over the sorted
-- @(name, sig, H_sig, H_sem)@ rows ('fnv1a64', the @.pkg-cas@-style
-- content key of this surface: an @H_sig@ drift rekeys exactly its
-- module and the aggregate). Unknown imports are diagnostics, never
-- refusals; malformed caller-supplied pairs refuse in
-- 'validateMcpModuleGraph'. The IO entry points resolve the epoch
-- first ('requireEpochForTool', and 'validateEpochTokenBoundIO' for
-- the bound form), so a stale (evicted), unknown, malformed- or
-- mismatched-fingerprint handshake refuses before any status is
-- fabricated. See Note [W278 in-process rebuild status] at
-- 'mcpCasStatusOf', 'mcpRebuildStatus' and 'mcpRebuildStatusBound'.

-- | One module's rebuild/CAS row, canonically sorted. See Note
-- [W278 in-process rebuild status].
data McpModuleStatus = McpModuleStatus
  { mmsModule :: !String
  , mmsFiles :: ![String]
  , mmsDecls :: ![String]
  , mmsImports :: ![String]
  , mmsDependents :: ![String]
  , mmsCasKey :: !String
  } deriving (Eq, Show)

-- | Whole-workspace rebuild status for one epoch. See Note [W278
-- in-process rebuild status].
data McpRebuildStatus = McpRebuildStatus
  { mrsEpoch :: !EpochId
  , mrsFingerprint :: !String
  , mrsGraph :: ![(String, [String])]
  , mrsModules :: ![McpModuleStatus]
  , mrsUnknownImports :: ![String]
  , mrsCasKey :: !String
  } deriving (Eq, Show)

-- | Refuse malformed caller pairs; return the canonical sorted graph
-- (duplicates merged, imports sorted/deduped, self-imports dropped).
-- See Note [W278 in-process rebuild status].
validateMcpModuleGraph :: [(String, [String])] -> Either String [(String, [String])]
validateMcpModuleGraph pairs = do
  mapM_ checkModule pairs
  mapM_ checkImports pairs
  pure (canonGraphPairs pairs)
  where
    checkModule (m, _imps)
      | null m = Left "module graph refused: empty module name"
      | badName m = Left ("module graph refused: bad module name: " ++ m)
      | otherwise = Right ()
    checkImports (_m, imps) = mapM_ checkImport imps
    checkImport i
      | null i = Left "module graph refused: empty import name"
      | badName i = Left ("module graph refused: bad import name: " ++ i)
      | otherwise = Right ()
    badName n = any (\c -> isSpace c || isControl c) n

-- | Canonical form of raw pairs: merged, sorted, self-imports dropped.
-- Total over parser-derived pairs (see 'validateMcpModuleGraph' for
-- caller-supplied pairs).
canonGraphPairs :: [(String, [String])] -> [(String, [String])]
canonGraphPairs pairs =
  [ (m, dedupSortedMcp (sort [i | i <- imps, i /= m]))
  | (m, imps) <- Map.toList merged ]
  where
    merged = Map.fromListWith (++) pairs

-- | Home-module graph of one epoch, canonical and deterministic.
-- See Note [W278 in-process rebuild status].
mcpModuleGraphOf :: WorkspaceEpoch -> [(String, [String])]
mcpModuleGraphOf ep = canonGraphPairs raw
  where
    filePairs = Map.toList (epFiles ep)
    modOf f = maybe "Main" id (fileModuleOf ep f)
    importsOf wf = [takeWhile isModChar m
                   | l <- wfLines wf
                   , ("import" : m : _rest) <- [words l]]
    isModChar c = isAlphaNum c || c == '.' || c == '_' || c == '\''
    knownFiles = Set.fromList (map fst filePairs)
    orphanMods = [(modOf (declFile d), [])
                 | d <- Map.elems (epDecls ep)
                 , Set.notMember (declFile d) knownFiles]
    raw = [(modOf f, importsOf wf) | (f, wf) <- filePairs] ++ orphanMods

-- | Pure in-process graph + CAS status of one resolved snapshot, with
-- the given bound fingerprint ("" when unbound). See Note [W278
-- in-process rebuild status].
mcpCasStatusOf :: WorkspaceEpoch -> String -> McpRebuildStatus
mcpCasStatusOf ep fp = McpRebuildStatus (epId ep) fp graph modules unknown agg
  where
    graph = mcpModuleGraphOf ep
    g = buildModGraph graph
    modOf f = maybe "Main" id (fileModuleOf ep f)
    mods = map fst graph
    modules = [moduleRow m | m <- mods]
    moduleRow m =
      let mfiles = sort [f | (f, _wf) <- Map.toList (epFiles ep), modOf f == m]
          mdecls = sortOn (\d -> (declName d, declFile d))
                   [d | d <- Map.elems (epDecls ep), modOf (declFile d) == m]
          payload = intercalate "\0"
            (m : [intercalate "\0" [declName d, declSig d, declBody d
                                   , show (declHSig d), show (declHSem d)]
                 | d <- mdecls])
      in McpModuleStatus m mfiles (map declName mdecls)
           (maybe [] id (lookup m graph)) (modDependents g m)
           (show (fnv1a64 payload))
    unknown = dedupSortedMcp (sort [i | (_m, imps) <- graph, i <- imps
                                     , i `notElem` mods])
    agg = show (fnv1a64 (intercalate "\0"
            (show graph : map (\r -> mmsModule r ++ "=" ++ mmsCasKey r) modules)))

-- | Rebuild status by epoch token: stale/unknown refuse fail-closed
-- via 'requireEpochForTool'. See Note [W278 in-process rebuild status].
mcpRebuildStatus :: MVar EpochStore -> EpochId -> IO (Either String McpRebuildStatus)
mcpRebuildStatus mv eid = fmap (\ep -> mcpCasStatusOf ep "") <$> requireEpochForTool mv eid

-- | Daemon-epoch-bound rebuild status: malformed, unbound or drifted
-- fingerprints and stale/unknown epochs refuse before any status is
-- fabricated (INV-COMP-008). See Note [W278 in-process rebuild status].
mcpRebuildStatusBound :: MVar EpochStore -> String -> EpochId -> IO (Either String McpRebuildStatus)
mcpRebuildStatusBound mv fp eid = do
  mep <- validateEpochTokenBoundIO mv fp eid
  pure (case mep of
          Left tokErr -> Left (renderEpochTokenError tokErr)
          Right ep -> Right (mcpCasStatusOf ep fp))

-- | Deterministic rendering of 'mcpCasStatusOf': sorted rows, stable
-- across pair/file insertion order. See Note [W278 in-process
-- rebuild status].
renderMcpRebuildStatus :: McpRebuildStatus -> String
renderMcpRebuildStatus st = unlines (header : map row (mrsModules st)
  ++ ["unknown-imports:" ++ intercalate "," (mrsUnknownImports st)])
  where
    header = "epoch:" ++ show (mrsEpoch st)
      ++ " fingerprint:" ++ (if null (mrsFingerprint st) then "unbound" else mrsFingerprint st)
      ++ " cas:" ++ mrsCasKey st
    row r = "module:" ++ mmsModule r
      ++ " files:" ++ intercalate "," (mmsFiles r)
      ++ " decls:" ++ intercalate "," (mmsDecls r)
      ++ " imports:" ++ intercalate "," (mmsImports r)
      ++ " dependents:" ++ intercalate "," (mmsDependents r)
      ++ " cas:" ++ mmsCasKey r

-- ---------------------------------------------------------------------------
-- W280-s7c JSON-RPC request schema, bounded payload, epoch errors
-- ---------------------------------------------------------------------------

-- Note [W280-s7c MCP request schema and epoch errors]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The standalone entry ('GhcdMcpMain') runs every frame through
-- 'validateMcpRequestText' and 'checkMcpRequestEpoch' before dispatch:
-- the frame must fit 'maxMcpFrameBytes'; the envelope must be a
-- duplicate-free object with @jsonrpc == "2.0"@, a non-empty string
-- @method@, a string/number/null @id@ when present, and object
-- @params@; typed params must have their tool shapes (epoch tokens are
-- non-negative @Word64@ integers -- a negative token used to wrap to a
-- huge unknown epoch -- @depth@/@num_tests@ keep their bounded ranges,
-- text params are non-empty, control-free and within
-- 'maxToolTextBytes', @edits@ converts to 'TextEdit's accepted by
-- 'validateSpeculateArgs'). Envelope/schema refusals are @-32600@/
-- @-32602@; a present epoch that is stale/unknown, or a well-formed
-- @daemon_epoch@ that is unbound or mismatched (INV-COMP-008), refuses
-- @-32000@ before any snapshot is touched. Params a tool does not
-- name stay ignored for forward compatibility, and a missing epoch
-- keeps the dispatcher's epoch-0 default. See Note [W280-s7c MCP
-- request schema and epoch errors] at 'validateMcpRequestText' and
-- 'checkMcpRequestEpoch'.

-- | One JSON-RPC error response: echoed valid id (or null), code, message.
data McpRpcError = McpRpcError
  { mreId :: !JVal
  , mreCode :: !Integer
  , mreMessage :: !String
  } deriving (Eq, Show)

-- | Render one error response as a single JSON line. See Note
-- [W280-s7c MCP request schema and epoch errors].
renderMcpRpcError :: McpRpcError -> String
renderMcpRpcError e = renderJson (jObj
  [ ("jsonrpc", jStr "2.0")
  , ("id", mreId e)
  , ("error", jObj [("code", jNum (mreCode e)), ("message", jStr (mreMessage e))])
  ])

rpcErr :: JVal -> Integer -> String -> Either McpRpcError a
rpcErr i code msg = Left (McpRpcError i code msg)

-- Note [W281-s7d strict JSON-RPC ids and interleaved cancels]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A JSON-RPC id must be usable as an opaque correlation token under
-- interleaving: a non-empty, control-free string of at most
-- 'maxRpcIdStringLength' characters, or a @Word64@-range number
-- (negative and over-wide numbers refused, never wrapped). Null stays
-- valid as the anonymous id but never registers in-flight. Cancel
-- notifications (@$/cancelRequest@, @notifications/cancelled@) name
-- their target in @params.requestId@ (or @params.id@); a missing,
-- null, or malformed target refuses @-32602@ before dispatch, so a
-- cancel can never be dispatched as an ordinary rebuild. The
-- in-flight registry ('registerMcpInFlight' et al.) is the single
-- arbiter when connections interleave: pre-cancelled tombstones and
-- duplicate active ids refuse registration, a cancel landing during
-- dispatch suppresses the result with @-32800@ (see
-- 'checkMcpInFlight'), and tombstones are bounded FIFO so a cancel
-- flood cannot grow resident state without bound.
-- See Note [W281-s7d strict JSON-RPC ids and interleaved cancels].

-- | Maximum accepted string-id length, in UTF-8 bytes (W292-g07:
-- 'Char' counting admitted up to 4x the budget in multibyte ids).
-- See Note [W281-s7d strict JSON-RPC ids and interleaved cancels].
maxRpcIdStringLength :: Int
maxRpcIdStringLength = 256

-- | Strict JSON-RPC id predicate. See Note
-- [W281-s7d strict JSON-RPC ids and interleaved cancels].
validRpcId :: JVal -> Bool
validRpcId v = case v of
  JString s -> not (null s) && utf8ByteLength s <= maxRpcIdStringLength
    && not (any isControl s)
  JNumber n -> 0 <= n && n <= maxWord64Int
  JNull -> True
  JObject _kvs -> False
  JArray _xs -> False
  JBool _b -> False

-- | The cancel notification methods. See Note
-- [W281-s7d strict JSON-RPC ids and interleaved cancels].
mcpIsCancelMethod :: String -> Bool
mcpIsCancelMethod m = m == "$/cancelRequest" || m == "notifications/cancelled"

-- | The id a cancel notification targets, when the method is a
-- cancel method. See Note
-- [W281-s7d strict JSON-RPC ids and interleaved cancels].
mcpCancelTargetId :: JVal -> Maybe JVal
mcpCancelTargetId req@(JObject kvs) = case lookup "method" kvs of
  Just (JString m) | mcpIsCancelMethod m ->
    case lookupField "params" req of
      Just p -> case lookupField "requestId" p of
        Just t -> Just t
        Nothing -> lookupField "id" p
      Nothing -> Nothing
  _other -> Nothing
mcpCancelTargetId _nonObject = Nothing

-- | The registrable request id of a request: present, strict-valid,
-- and non-null. Notifications and anonymous requests register
-- nothing. See Note [W281-s7d strict JSON-RPC ids and interleaved
-- cancels].
requestIdOf :: JVal -> Maybe JVal
requestIdOf (JObject kvs) = case lookup "id" kvs of
  Just i | validRpcId i && i /= JNull -> Just i
  _other -> Nothing
requestIdOf _nonObject = Nothing

-- | Render one success response as a single JSON line. See Note
-- [W281-s7d strict JSON-RPC ids and interleaved cancels].
renderMcpResult :: JVal -> JVal -> String
renderMcpResult i v = renderJson (jObj
  [ ("jsonrpc", jStr "2.0"), ("id", i), ("result", v) ])

-- | Bounded FIFO tombstone cap for cancelled ids. See Note
-- [W281-s7d strict JSON-RPC ids and interleaved cancels].
maxMcpInFlightTombstones :: Int
maxMcpInFlightTombstones = 1024

-- | Shared in-flight/cancelled id registry (one per server, across
-- all connections). See Note
-- [W281-s7d strict JSON-RPC ids and interleaved cancels].
data McpInFlightState = McpInFlightState
  { mifsActive :: !(Set.Set String)
  , mifsCancelled :: ![String]
  }

-- | Opaque in-flight registry handle.
newtype McpInFlight = McpInFlight (MVar McpInFlightState)

-- | A fresh registry with no active or cancelled ids.
newMcpInFlight :: IO McpInFlight
newMcpInFlight = McpInFlight <$> newMVar (McpInFlightState Set.empty [])

-- | Canonical registry key for a registrable id (rendered JSON, so
-- string @\"1\"@ and number @1@ never collide).
mcpIdKey :: JVal -> Maybe String
mcpIdKey v | validRpcId v && v /= JNull = Just (renderJson v)
           | otherwise = Nothing

-- | Register an id as in-flight. Refuses ('False') when the id is
-- malformed, already active, or tombstoned by an earlier cancel.
-- See Note [W281-s7d strict JSON-RPC ids and interleaved cancels].
registerMcpInFlight :: McpInFlight -> JVal -> IO Bool
registerMcpInFlight (McpInFlight mv) v = case mcpIdKey v of
  Nothing -> pure False
  Just k -> modifyMVar mv (\st ->
    if Set.member k (mifsActive st) || k `elem` mifsCancelled st
      then pure (st, False)
      else pure (st { mifsActive = Set.insert k (mifsActive st) }, True))

-- | Cancel an id: an active id moves to the bounded tombstone set
-- ('True'); an unknown id is tombstoned pre-emptively ('False') so a
-- late-arriving request with that id refuses registration. See Note
-- [W281-s7d strict JSON-RPC ids and interleaved cancels].
cancelMcpInFlight :: McpInFlight -> JVal -> IO Bool
cancelMcpInFlight (McpInFlight mv) v = case mcpIdKey v of
  Nothing -> pure False
  Just k -> modifyMVar mv (\st ->
    let wasActive = Set.member k (mifsActive st)
        tombstones
          | k `elem` mifsCancelled st = mifsCancelled st
          | otherwise = let xs = mifsCancelled st ++ [k]
                        in drop (length xs - maxMcpInFlightTombstones) xs
    in pure ( McpInFlightState (Set.delete k (mifsActive st)) tombstones
            , wasActive ))

-- | Release an id after dispatch (normal completion only; a
-- tombstone from a cancel survives so the id stays refused).
finishMcpInFlight :: McpInFlight -> JVal -> IO ()
finishMcpInFlight (McpInFlight mv) v = case mcpIdKey v of
  Nothing -> pure ()
  Just k -> modifyMVar mv (\st ->
    pure (st { mifsActive = Set.delete k (mifsActive st) }, ()))

-- | Has this id been cancelled (tombstoned)?
mcpInFlightCancelled :: McpInFlight -> JVal -> IO Bool
mcpInFlightCancelled (McpInFlight mv) v = case mcpIdKey v of
  Nothing -> pure False
  Just k -> do
    st <- readMVar mv
    pure (k `elem` mifsCancelled st)

-- | Post-dispatch gate: a request cancelled while in flight refuses
-- @-32800@ instead of delivering its (now unwanted) result. See
-- Note [W281-s7d strict JSON-RPC ids and interleaved cancels].
checkMcpInFlight :: McpInFlight -> JVal -> IO (Either McpRpcError ())
checkMcpInFlight flight v = do
  cancelled <- mcpInFlightCancelled flight v
  pure (if cancelled
          then Left (McpRpcError v (-32800) "request cancelled")
          else Right ())

rpcIdOf :: [(String, JVal)] -> JVal
rpcIdOf kvs = case lookup "id" kvs of
  Just i | validRpcId i -> i
  _other -> JNull

hasDupKeys :: [String] -> Bool
hasDupKeys ks = length ks /= Set.size (Set.fromList ks)

-- | Duplicate keys anywhere in a value tree. Wire text never reaches
-- here with duplicates ('GhcdMcpJson.parseJson' refuses them), but a
-- programmatically built 'JVal' can carry them, and every 'lookup'
-- downstream silently resolves first-wins — so a repeated
-- @run_props@/@edits@/@arguments@ key would smuggle a second,
-- unchecked value past the schema gate. See Note [W292-g07 strict
-- MCP framing].
hasDupKeysDeep :: JVal -> Bool
hasDupKeysDeep (JObject kvs) =
  hasDupKeys (map fst kvs) || any (hasDupKeysDeep . snd) kvs
hasDupKeysDeep (JArray xs) = any hasDupKeysDeep xs
hasDupKeysDeep _scalar = False

maxWord64Int :: Integer
maxWord64Int = 18446744073709551615

-- | Bound one frame by 'maxMcpFrameBytes', parse it, and validate the
-- envelope + tool-param schema (See Note [W280-s7c MCP request schema
-- and epoch errors]).
validateMcpRequestText :: String -> Either McpRpcError JVal
validateMcpRequestText frame = case checkFrameTextBytes frame of
  Left tokErr -> rpcErr JNull (-32600)
    ("invalid request: " ++ renderEpochTokenError tokErr)
  Right () -> case parseJson frame of
    Left _parseErr -> rpcErr JNull (-32700) "parse error"
    Right req -> validateMcpRequest req

-- | Validate one parsed request (See Note [W280-s7c MCP request schema
-- and epoch errors]). Returns the request unchanged when it passes.
validateMcpRequest :: JVal -> Either McpRpcError JVal
validateMcpRequest req@(JObject kvs)
  | hasDupKeys (map fst kvs) =
      rpcErr (rpcIdOf kvs) (-32600) "invalid request: duplicate envelope keys"
  | version /= Just (JString "2.0") =
      rpcErr rid (-32600) "invalid request: bad jsonrpc version"
  | badId =
      rpcErr JNull (-32600) "invalid request: bad id"
  | methodBad =
      rpcErr rid (-32600) "invalid request: missing method"
  | paramsBad =
      rpcErr rid (-32602) "invalid params: params must be an object"
  | dupParamKeys =
      rpcErr rid (-32602) "invalid params: duplicate param keys"
  | otherwise = case shapeErr of
      Just msg -> rpcErr rid (-32602) msg
      Nothing -> Right req
  where
    rid = rpcIdOf kvs
    version = lookup "jsonrpc" kvs
    badId = case lookup "id" kvs of
      Just i -> not (validRpcId i)
      Nothing -> False
    methodBad = case lookup "method" kvs of
      Just (JString msock) ->
        either (const True) (const False) (checkMethodText msock)
      _other -> True
    paramsBad = case lookup "params" kvs of
      Just (JObject _ps) -> False
      Just _nonObject -> True
      Nothing -> False
    parms = case lookup "params" kvs of
      Just p@(JObject _ps) -> p
      _other -> JObject []
    dupParamKeys = hasDupKeysDeep parms
    shapeErr = firstErr (shapesFor parms ++ toolArgsShapes
                        ++ [cancelShape, toolCallShape, directToolShape])
    shapesFor p = [epochShape p, fpShape p, textShape p, rangeShape p
                  , depthShape p, countShape p, editsShape p, runPropsShape p]
    -- @tools/call@ carries its tool params one level down, in
    -- @params.arguments@; the same shapes must run there or a nested
    -- bad epoch/depth/count/text sails past the schema gate while
    -- the direct @ghcd.*@ spelling refuses (W295-g02). See Note
    -- [W295 unified DAP/MCP bounds] in GhcdDapEngine.
    toolArgsShapes = case lookup "method" kvs of
      Just (JString "tools/call") -> case lookupField "arguments" parms of
        Just args@(JObject _aks) -> shapesFor args
        _other -> []
      _other -> []
    -- See Note [W288-g09 MCP tool effects and bounded framing].
    toolCallShape = case lookup "method" kvs of
      Just (JString "tools/call") -> case validateMcpToolCall req of
        Left e -> Just (mreMessage e)
        Right _canonical -> Nothing
      _other -> Nothing
    directToolShape = case lookup "method" kvs of
      Just (JString msock) | isReadOnlyMcpTool msock ->
        case checkReadOnlyToolParams msock parms of
          Left msg -> Just ("invalid params: " ++ msg)
          Right _ok -> Nothing
      _other -> Nothing
    cancelShape = case lookup "method" kvs of
      Just (JString msock) | mcpIsCancelMethod msock ->
        case mcpCancelTargetId req of
          Just t | validRpcId t && t /= JNull -> Nothing
          _badTarget -> Just "invalid params: bad cancel requestId"
      _nonCancel -> Nothing
    epochShape p = firstErr (map (epochOne p) ["epoch", "base_epoch", "old_epoch", "new_epoch"])
    epochOne p name = case lookupField name p of
      Nothing -> Nothing
      Just (JNumber n) | 0 <= n && n <= maxWord64Int -> Nothing
      Just (JNumber n) -> Just ("invalid params: " ++ name ++ " out of range: " ++ show n)
      Just _type -> Just ("invalid params: " ++ name ++ " must be a number")
    fpShape p = case lookupField "daemon_epoch" p of
      Nothing -> Nothing
      Just (JString fp) | validMcpEpochFp fp -> Nothing
      Just (JString fp) -> Just ("daemon epoch refused: malformed fingerprint: " ++ fp)
      Just _type -> Just "invalid params: daemon_epoch must be a string"
    textShape p = firstErr (map (textOne p) ["symbol", "decl", "hole", "candidate", "file"])
    textOne p name = case lookupField name p of
      Nothing -> Nothing
      Just (JString sval) -> case checkToolText name sval of
        Left msg -> Just ("invalid params: " ++ msg)
        Right _ok | any isControl sval -> Just ("invalid params: " ++ name ++ ": control characters refused")
        Right _ok -> Nothing
      Just _type -> Just ("invalid params: " ++ name ++ " must be a string")
    rangeShape p = firstErr [ rangeOne p "budget" 0 2147483647
                            , rangeOne p "seed" 0 maxWord64Int
                            , rangeOne p "line" 1 2147483647
                            , rangeOne p "col" 0 2147483647 ]
    rangeOne p name lo hi = case lookupField name p of
      Nothing -> Nothing
      Just (JNumber n) | lo <= n && n <= hi -> Nothing
      Just (JNumber n) -> Just ("invalid params: " ++ name ++ " out of range: " ++ show n)
      Just _type -> Just ("invalid params: " ++ name ++ " must be a number")
    depthShape p = case lookupField "depth" p of
      Nothing -> Nothing
      Just (JNumber n) | 0 <= n && n <= 32 -> Nothing
      Just (JNumber n) -> Just ("invalid params: bad depth " ++ show n ++ ": depth must be 0..32")
      Just _type -> Just "invalid params: depth must be a number"
    countShape p = case lookupField "num_tests" p of
      Nothing -> Nothing
      Just (JNumber n) | 1 <= n && n <= 100000 -> Nothing
      Just (JNumber n) -> Just ("invalid params: bad num_tests " ++ show n ++ ": num_tests must be 1..100000")
      Just _type -> Just "invalid params: num_tests must be a number"
    editsShape p = case lookupField "edits" p of
      Nothing -> Nothing
      Just (JArray es) -> case parseEdits es of
        Nothing -> Just "invalid params: bad edit in edits array"
        Just tedits -> case validateSpeculateArgs tedits of
          Left msg -> Just ("invalid params: " ++ msg)
          Right _ok -> Nothing
      Just _type -> Just "invalid params: edits must be an array"
    runPropsShape p = case lookupField "run_props" p of
      Nothing -> Nothing
      Just (JObject _rps) -> Nothing
      Just _type -> Just "invalid params: run_props must be an object"
    parseEdits es = mapM parseEdit es
    parseEdit (JObject ekvs) = do
      f <- case lookup "file" ekvs of Just (JString s) -> Just s; _other -> Nothing
      sl <- case lookup "start_line" ekvs of Just (JNumber n) -> Just n; _other -> Nothing
      el <- case lookup "end_line" ekvs of Just (JNumber n) -> Just n; _other -> Nothing
      rep <- case lookup "replacement" ekvs of
        Just (JArray ls) -> mapM (\x -> case x of JString s -> Just s; _other -> Nothing) ls
        _other -> Nothing
      if 0 <= sl && sl <= 2147483647 && 0 <= el && el <= 2147483647
        then Just (TextEdit f (fromInteger sl) (fromInteger el) rep)
        else Nothing
    parseEdit _nonObject = Nothing
    firstErr [] = Nothing
    firstErr (Just msg : _rest) = Just msg
    firstErr (Nothing : rest) = firstErr rest
validateMcpRequest _nonObject = rpcErr JNull (-32600) "invalid request: not an object"

-- | Resolve a validated request's epoch token(s) and daemon fingerprint
-- against the resident store (See Note [W280-s7c MCP request schema and
-- epoch errors]). Stale/unknown epochs and unbound/mismatched
-- fingerprints refuse @-32000@; nothing is mutated.
checkMcpRequestEpoch :: MVar EpochStore -> JVal -> IO (Either McpRpcError ())
checkMcpRequestEpoch mv req = do
  let parms = case lookupField "params" req of
        Just p@(JObject _ps) -> p
        _other -> JObject []
      rid = case req of
        JObject kvs -> rpcIdOf kvs
        _nonObject -> JNull
      argParms = case lookupField "arguments" parms of
        Just ap@(JObject _ps) -> ap
        _other -> JObject []
      epochs = [n | src <- [parms, argParms]
                  , name <- ["epoch", "base_epoch", "old_epoch", "new_epoch"]
                  , Just (JNumber n) <- [lookupField name src]]
      fp = case lookupField "daemon_epoch" parms of
        Just (JString s) -> Just s
        _other -> Nothing
  case fp of
    Just presented | not (validMcpEpochFp presented) ->
      pure (Left (McpRpcError rid (-32000)
        ("daemon epoch refused: malformed fingerprint: " ++ presented)))
    Just presented -> case epochs of
      (_e0 : _rest) -> goBound rid presented epochs
      [] -> do
        bound <- storeFingerprint mv
        pure (if null bound
                then Left (McpRpcError rid (-32000) "daemon epoch refused: unbound resident epoch")
                else if bound == presented
                  then Right ()
                  else Left (McpRpcError rid (-32000)
                    ("daemon epoch mismatch: resident " ++ bound ++ " presented " ++ presented)))
    Nothing -> go rid epochs
  where
    -- Every carried epoch must resolve under the presented fingerprint
    -- (INV-COMP-008); checking only the first let a stale second token
    -- (e.g. @new_epoch@ beside a live @old_epoch@) slip through.
    -- See Note [W282-s7c MCP artifact edits and epoch check].
    goBound _rid _presented [] = pure (Right ())
    goBound rid _presented (n : _rest)
      | n < 0 || n > maxWord64Int =
          pure (Left (McpRpcError rid (-32000)
            ("daemon epoch refused: epoch token out of range: " ++ show n)))
    goBound rid presented (n : rest) = do
      r <- validateEpochTokenBoundIO mv presented (fromInteger n)
      case r of
        Left tokErr -> pure (Left (McpRpcError rid (-32000) (renderEpochTokenError tokErr)))
        Right _ep -> goBound rid presented rest
    go _rid [] = pure (Right ())
    go rid (n : _rest)
      | n < 0 || n > maxWord64Int =
          pure (Left (McpRpcError rid (-32000)
            ("daemon epoch refused: epoch token out of range: " ++ show n)))
    go rid (n : rest) = do
      r <- requireEpochForTool mv (fromInteger n)
      case r of
        Left msg -> pure (Left (McpRpcError rid (-32000) msg))
        Right _ep -> go rid rest
