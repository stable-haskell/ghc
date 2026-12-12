-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GHC2021 #-}
-- | Persistent HAMT-style 'WorkspaceEpoch' DAG for @ghcd.speculate_patch@.
--
-- Epochs are immutable snapshots with structural sharing (persistent
-- 'Data.Map's: memory proportional to the edited cone, never the
-- workspace). The live store keeps a bounded set of branches with
-- LRU/TTL eviction (default 32 branches, idle TTL in logical ticks).
--
-- Disk discipline (S10): the speculative overlay is memory-only. The
-- store carries a 'stDiskWrites' counter incremented solely by
-- 'persistStore'; every speculation path leaves it at zero and never
-- touches the filesystem.
--
-- CAF isolation (INV-RTS-003): each speculative episode binds a fresh
-- 'EpisodeId' with a private 'CafRegistry'; concurrent agents probing a
-- shared warm base cannot observe each other's mutable cells.
--
-- Impurity gate: speculative splices/edits pass a fail-closed scan
-- ('checkEditPure'); rejection names @(span, category, symbol)@ and the
-- branch is never created.
module GhcdMcpEpoch
  ( EpochId
  , EpisodeId
  , DeclRecord (..)
  , WorkspaceFile (..)
  , WorkspaceEpoch (..)
  , EBranch (..)
  , EpochStore
  , TextEdit (..)
  , ImpurityCategory (..)
  , GateRejection (..)
  , SpeculateError (..)
  , newStore
  , baseEpoch
  , speculatePatch
  , commitOverlay
  , lookupEpoch
  , epochDecls
  , storeDiskWrites
  , persistStore
  , storeLiveBranches
  , advanceClock
  , checkEditPure
  , applyEditsToFile
  , CafRegistry
  , emptyCaf
  , cafRead
  , cafWrite
  , maxLiveBranches
  , branchTtlTicks
    -- * W185 fail-closed epoch-token and frame enforcement
  , maxMcpFrameBytes
  , EpochTokenError (..)
  , renderEpochTokenError
  , checkFrameBytes
  , utf8ByteLength
  , checkFrameTextBytes
  , validateEpochToken
    -- * W275 daemon epoch binding (INV-COMP-008)
  , storeFingerprint
  , bindStoreFingerprint
  , validateEpochTokenBound
  , validateEpochTokenBoundIO
  , validEpochFingerprint
  ) where

import Control.Concurrent.MVar (MVar, newMVar, readMVar, modifyMVar, modifyMVar_)
import Data.Char (ord)
import qualified Data.Foldable as Foldable
import Data.List (isInfixOf)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Word (Word64)
import GhcdMcpTypes

type EpochId = Word64
type EpisodeId = Word64

-- | Upper bound on live speculative branches (LRU eviction beyond this).
maxLiveBranches :: Int
maxLiveBranches = 32

-- | Idle TTL in logical clock ticks (advances once per 'speculatePatch').
branchTtlTicks :: Word64
branchTtlTicks = 600

-- | One top-level declaration in an epoch: stable identity plus content
-- fingerprints. @declHSig@ is the interface early-cutoff hash (signature
-- + fixity environment); @declHSem@ is the transitive content hash.
-- @declParams@ are the value parameters in source order (read back from
-- the declaration site at parse time, so tools never re-derive them
-- from types; See Note [Real-Haskell workspace loading] for the @.hs@
-- population path).
data DeclRecord = DeclRecord
  { declSym :: !SymId
  , declName :: !String
  , declSig :: !String
  , declBody :: !String
  , declFile :: !String
  , declSpan :: !Span
  , declParams :: ![String]
  , declHSig :: !Word64
  , declHSem :: !Word64
  } deriving (Eq, Show)

-- | One workspace source file (raw lines; chunk repair re-parses only the
-- damaged file, sibling decls share structure with the parent epoch).
data WorkspaceFile = WorkspaceFile
  { wfPath :: !String
  , wfLines :: ![String]
  } deriving (Eq, Show)

-- | Immutable workspace snapshot. All maps are persistent: a child epoch
-- shares unchanged entries with its parent by pointer.
data WorkspaceEpoch = WorkspaceEpoch
  { epId :: !EpochId
  , epParent :: !(Maybe EpochId)
  , epEpisode :: !EpisodeId
  , epFiles :: !(Map String WorkspaceFile)
  , epDecls :: !(Map SymId DeclRecord)
  , epTick :: !Word64
  , epLastAccess :: !Word64
  } deriving (Eq, Show)

-- Note [CAF isolation]
-- ~~~~~~~~~~~~~~~~~~~~~
-- Every speculative episode binds a fresh 'EpisodeId' (equal to its
-- epoch id) with a private 'CafRegistry': the registry is keyed by
-- @(episode, cell)@, so concurrent agents probing a shared warm base
-- can never observe each other's mutable cells (see 'speculatePatch',
-- which mints the episode, and 'GhcdMcpTools.speculateTool', which
-- propagates it). The speculative overlay is memory-only throughout:
-- 'stDiskWrites' moves solely via 'persistStore', and the impurity gate
-- ('checkEditPure') fails closed on file/network/process/FFI surface
-- before any branch is created — See Note [WorkspaceEpoch DAG] for the
-- refresh path that the gate guards.
--
-- | Per-episode isolated mutable-cell registry (CAF isolation). Keyed by
-- (episode, cell); episodes never observe each other's writes.
newtype CafRegistry = CafRegistry { unCaf :: Map (EpisodeId, String) Integer }
  deriving (Eq, Show)

emptyCaf :: CafRegistry
emptyCaf = CafRegistry Map.empty

cafRead :: CafRegistry -> EpisodeId -> String -> Maybe Integer
cafRead (CafRegistry m) ep k = Map.lookup (ep, k) m

cafWrite :: CafRegistry -> EpisodeId -> String -> Integer -> CafRegistry
cafWrite (CafRegistry m) ep k v = CafRegistry (Map.insert (ep, k) v m)

-- | Fail-closed impurity categories for speculative edits (§5.1).
data ImpurityCategory
  = CatRunIO
  | CatFileIO
  | CatNetworkIO
  | CatProcessIO
  | CatForeignImport
  | CatIservRpc
  | CatUnsafePerform
  | CatDependentFile
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Structured gate rejection naming the exact span, category and symbol.
data GateRejection = GateRejection
  { rejSpan :: !Span
  , rejCategory :: !ImpurityCategory
  , rejSymbol :: !String
  } deriving (Eq, Show)

-- | Fail-closed scan of a replacement text. Any forbidden token fails the
-- whole edit with the line-relative span, category and symbol.
checkEditPure :: String -> Int -> Either GateRejection ()
checkEditPure replacement baseLine = go (zip [baseLine ..] (lines replacement))
  where
    probes :: [(String, ImpurityCategory)]
    probes =
      [ ("runIO", CatRunIO)
      , ("unsafePerformIO", CatUnsafePerform)
      , ("unsafeDupablePerformIO", CatUnsafePerform)
      , ("readFile", CatFileIO)
      , ("writeFile", CatFileIO)
      , ("appendFile", CatFileIO)
      , ("qAddDependentFile", CatDependentFile)
      , ("addDependentFile", CatDependentFile)
      , ("foreign import", CatForeignImport)
      , ("iserv", CatIservRpc)
      , ("Network.", CatNetworkIO)
      , ("System.Process", CatProcessIO)
      , ("createProcess", CatProcessIO)
      ]
    go [] = Right ()
    go ((ln, text) : rest) = case hit text of
      Just (sym, cat) -> Left (GateRejection (spanOf ln text sym) cat sym)
      Nothing -> go rest
    hit text = case filter (\(sym, _) -> sym `isInfixOf` text) probes of
      (sym, cat) : _rest -> Just (sym, cat)
      [] -> Nothing
    spanOf ln text sym =
      let firstChar = case sym of
            (c : _) -> c
            [] -> '?'
          col = 1 + length (takeWhile (/= firstChar) text)
      in Span "<edit>" ln col ln (col + length sym)

-- | Errors from 'speculatePatch'.
data SpeculateError
  = UnknownBaseEpoch !EpochId
  | ImpureEdit !GateRejection
  deriving (Eq, Show)

-- | A live branch: epoch plus eviction metadata.
data EBranch = EBranch
  { brEpoch :: !WorkspaceEpoch
  , brCommitted :: !Bool
  } deriving (Eq, Show)

-- | The resident store. 'stDiskWrites' counts bytes persisted via
-- 'persistStore' only; speculation never increments it.
data EpochStore = EpochStore
  { stNext :: !EpochId
  , stClock :: !Word64
  , stBranches :: !(Map EpochId EBranch)
  , stDiskWrites :: !Integer
  , stFingerprint :: !String
  }

newStore :: IO (MVar EpochStore)
newStore = newMVar (EpochStore 1 0 Map.empty 0 "")

-- | Install the committed base workspace (epoch 0, never evicted).
baseEpoch :: MVar EpochStore -> [(String, [String])] -> [(SymId, DeclRecord)] -> IO EpochId
baseEpoch mv files decls = do
  modifyMVar_ mv $ \st ->
    let ep = WorkspaceEpoch
          { epId = 0
          , epParent = Nothing
          , epEpisode = 0
          , epFiles = Map.fromList [(p, WorkspaceFile p ls) | (p, ls) <- files]
          , epDecls = Map.fromList decls
          , epTick = 0
          , epLastAccess = 0
          }
    in pure st { stBranches = Map.insert 0 (EBranch ep True) (stBranches st) }
  pure 0

lookupEpoch :: MVar EpochStore -> EpochId -> IO (Maybe WorkspaceEpoch)
lookupEpoch mv eid = do
  st <- readMVar mv
  pure (brEpoch <$> Map.lookup eid (stBranches st))

epochDecls :: WorkspaceEpoch -> [(SymId, DeclRecord)]
epochDecls = Map.toList . epDecls

storeDiskWrites :: MVar EpochStore -> IO Integer
storeDiskWrites mv = stDiskWrites <$> readMVar mv

storeLiveBranches :: MVar EpochStore -> IO Int
storeLiveBranches mv = Map.size . stBranches <$> readMVar mv

-- | Advance the logical clock (drives TTL expiry in tests and agents).
advanceClock :: MVar EpochStore -> Word64 -> IO ()
advanceClock mv n = modifyMVar_ mv $ \st -> pure st { stClock = stClock st + n }

-- | A single text edit: replace lines @[startLine..endLine]@ (1-based,
-- inclusive) of @editFile@ with @editReplacement@ lines.
data TextEdit = TextEdit
  { editFile :: !String
  , editStartLine :: !Int
  , editEndLine :: !Int
  , editReplacement :: ![String]
  } deriving (Eq, Show)

-- | Apply a list of edits to one workspace file's lines (pure). Edits
-- for other files are ignored; edits to unknown positions clamp to the
-- file bounds. 'speculatePatch' uses this for the atomic refresh, and
-- the @.hs@ bridge ('GhcdMcpHs') uses it to compute post-edit texts
-- before invoking the real GHC parser (See Note [Real-Haskell workspace
-- loading]).
applyEditsToFile :: WorkspaceFile -> [TextEdit] -> WorkspaceFile
applyEditsToFile wf edits =
  wf { wfLines = applyAll (wfLines wf) relevant }
  where
    relevant = [e | e <- edits, editFile e == wfPath wf]
    applyAll ls [] = ls
    applyAll ls (e : rest) =
      let ls' = apply ls e
      in ls' `seq` applyAll ls' rest
    apply ls e =
      let pre = take (max 0 (editStartLine e - 1)) ls
          post = drop (max 0 (editEndLine e)) ls
      in pre ++ editReplacement e ++ post

-- Note [WorkspaceEpoch DAG]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- Epochs form a persistent DAG with structural sharing: a child shares
-- every untouched file and declaration with its parent by pointer, and
-- only the damaged file is re-parsed ('refreshFile' below drops that
-- file's records and re-runs the parser). Memory per branch is
-- proportional to the edited cone, never the workspace. The live store
-- keeps a bounded set of branches with LRU/TTL eviction ('evict':
-- default 32 branches, idle TTL in logical ticks); epoch 0 is pinned
-- and every commit is in-memory only (the store's disk counter moves
-- solely via 'persistStore'). See Note [Real-Haskell workspace loading]
-- for how @.hs@ files re-parse through the real GHC parser on refresh.
--
-- | Branch @base@ with @edits@: gate-check, apply to the chunk layer,
-- refresh the damaged file's 'DeclRecord's, bump the clock, evict
-- LRU/TTL branches. Returns the child epoch id. Performs zero I/O.
speculatePatch
  :: MVar EpochStore
  -> EpochId
  -> [TextEdit]
  -> (String -> Int -> Either GateRejection ())
  -> (WorkspaceFile -> Map SymId DeclRecord -> [(SymId, DeclRecord)])
  -> IO (Either SpeculateError EpochId)
-- | The whole step runs inside one 'modifyMVar': concurrent agents
-- serialize here, so epoch ids are distinct and no branch overwrites
-- another's (read-compute-write in two steps would collide @stNext@).
speculatePatch mv base edits gate reparse = modifyMVar mv $ \st ->
  let st1 = st { stClock = stClock st + 1 }
  in case Map.lookup base (stBranches st1) of
    Nothing -> pure (st1, Left (UnknownBaseEpoch base))
    Just (EBranch parent _) ->
      case mapM_ (\e -> gate (unlines (editReplacement e)) (editStartLine e)) edits of
        Left rej -> pure (st1, Left (ImpureEdit rej))
        Right () ->
          let files1 = applyEdits (epFiles parent) edits
              damaged = [f | e <- edits, let f = editFile e]
              decls1 = refreshDamaged files1 (epDecls parent) damaged
              eid = stNext st1
              ep = WorkspaceEpoch
                { epId = eid
                , epParent = Just base
                , epEpisode = eid
                , epFiles = files1
                , epDecls = decls1
                , epTick = stClock st1
                , epLastAccess = stClock st1
                }
              brs2 = evict (stClock st1) (Map.insert eid (EBranch ep False) (stBranches st1))
              st2 = st1 { stNext = eid + 1, stBranches = brs2 }
          in pure (st2, Right eid)
  where
    applyEdit files e = case Map.lookup (editFile e) files of
      Nothing -> files
      Just wf -> Map.insert (editFile e) (applyEditsToFile wf [e]) files
    refreshFile files decls path = case Map.lookup path files of
      Nothing -> decls
      Just wf ->
        let without = Map.filter (\d -> declFile d /= path) decls
            fresh = reparse wf decls
        in insertFresh without fresh
    insertFresh m [] = m
    insertFresh m ((k, v) : rest) =
      let m' = Map.insert k v m
      in m' `seq` insertFresh m' rest
    applyEdits files [] = files
    applyEdits files (e : rest) =
      let files' = applyEdit files e
      in files' `seq` applyEdits files' rest
    refreshDamaged _files decls [] = decls
    refreshDamaged files decls (p : rest) =
      let decls' = refreshFile files decls p
      in decls' `seq` refreshDamaged files decls' rest

-- Note [Total ghcd sources]
-- Every @native-hs/ghcd/*.hs@ production module is free of the partial
-- Prelude/Data.List/Data.Map functions (@head@, @tail@, @init@, @last@,
-- @fromJust@, @!!@, @read@, @maximum@, @minimum@, @foldr1@, @foldl1@,
-- @Map.!@), so a malformed request can never crash the daemon with a
-- bare exception. 'evict' reads the epoch from the branch it is already
-- visiting instead of re-indexing the map. Enforced by
-- tests/foundation/test_unified_w179_ghcd_strict_triad.py.

-- | LRU/TTL eviction: drop uncommitted branches past the live cap
-- (oldest access first) or idle beyond the TTL. Epoch 0 is pinned.
evict :: Word64 -> Map EpochId EBranch -> Map EpochId EBranch
evict now brs =
  let isEvictable eid (EBranch ep committed) =
        eid /= 0 && not committed
        && (now - epLastAccess ep > branchTtlTicks)
      ttlDropped = Map.filterWithKey (\eid br -> not (isEvictable eid br)) brs
      live = Map.filter (not . brCommitted) ttlDropped
  in if Map.size live <= maxLiveBranches
     then ttlDropped
     else
       let byAge = Map.toList live
           oldestFirst = map fst (sortOnAccess byAge)
           dropN = Map.size live - maxLiveBranches
           dropSet = take dropN oldestFirst
       in deleteAll ttlDropped dropSet
  where
    deleteAll m [] = m
    deleteAll m (eid : rest) =
      let m' = Map.delete eid m
      in m' `seq` deleteAll m' rest
    sortOnAccess = foldr insertAge []
    insertAge (eid, br) acc =
      let t = epLastAccess (brEpoch br)
          (lo, hi) = span (\(_, b) -> epLastAccess (brEpoch b) <= t) acc
      in lo ++ [(eid, br)] ++ hi

-- | Promote an overlay branch to committed (in-memory only). The only
-- filesystem write in this module is 'persistStore', never commit.
commitOverlay :: MVar EpochStore -> EpochId -> IO Bool
commitOverlay mv eid = do
  found <- readMVar mv >>= \st -> pure (Map.member eid (stBranches st))
  if not found
    then pure False
    else do
      modifyMVar_ mv $ \st -> pure st
        { stBranches = Map.adjust (\br -> br { brCommitted = True }) eid (stBranches st) }
      pure True

-- Note [W185 fail-closed epoch tokens and frames]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Goal 0037 runs @ghcd --mcp@ against one resident 'EpochStore'
-- (INV-COMP-008): every tool call carries an epoch token minted by
-- 'speculatePatch' (or epoch 0, installed by 'baseEpoch'), and the
-- daemon must fail closed on anything else. 'validateEpochToken'
-- resolves a token against a store snapshot: a resident branch passes
-- with its epoch; a token below 'stNext' that no longer resolves was
-- evicted by 'evict' (a stale pre-reload token); a token at or above
-- 'stNext' was never issued. 'checkFrameBytes' bounds a request frame
-- at 'maxMcpFrameBytes' (the same 64 MiB as the unified @ghcd --mcp@
-- entry), so a hostile oversized line refuses before any parse.
-- 'GhcdMcpTools.requireEpochForTool' wires these to dispatcher-style
-- messages. See Note [W185 fail-closed epoch tokens and frames] at
-- 'validateEpochToken', 'checkFrameBytes' and
-- 'GhcdMcpTools.requireEpochForTool'.
--
-- | Largest accepted request frame: 64 MiB, matching the unified
-- @ghcd --mcp@ entry. See Note [W185 fail-closed epoch tokens and
-- frames].
maxMcpFrameBytes :: Int
maxMcpFrameBytes = 64 * 1024 * 1024

-- | Fail-closed epoch-token refusal. See Note [W185 fail-closed epoch
-- tokens and frames].
data EpochTokenError
  = EpochTokenBad !String
  | EpochTokenUnknown !EpochId
  | EpochTokenStale !EpochId
  | EpochTokenFingerprintMismatch !String !String
  deriving (Eq, Show)

-- | Dispatcher-style render of an 'EpochTokenError'. See Note [W185
-- fail-closed epoch tokens and frames].
renderEpochTokenError :: EpochTokenError -> String
renderEpochTokenError e = case e of
  EpochTokenBad why -> "bad epoch token: " ++ why
  EpochTokenUnknown eid -> "unknown epoch " ++ show eid
  EpochTokenStale eid -> "stale epoch " ++ show eid
  EpochTokenFingerprintMismatch bound presented ->
    "daemon epoch mismatch: store bound to " ++ bound ++ " presented " ++ presented

-- | Refuse a negative or oversized request frame. See Note [W185
-- fail-closed epoch tokens and frames].
checkFrameBytes :: Int -> Either EpochTokenError ()
checkFrameBytes n
  | n < 0 = Left (EpochTokenBad ("negative frame size " ++ show n))
  | n > maxMcpFrameBytes =
      Left (EpochTokenBad ("oversized frame " ++ show n
        ++ " bytes (limit " ++ show maxMcpFrameBytes ++ ")"))
  | otherwise = Right ()

-- | UTF-8 byte length of a 'Char' string, counted from code-point
-- ranges (1 byte below U+0080, then 2/3/4). Frame and text budgets
-- are wire budgets: counting 'Char's undercounts multibyte input by
-- up to 4x, so every size check on text goes through this. Total.
utf8ByteLength :: String -> Int
utf8ByteLength = Foldable.foldl' (\acc c -> acc + charBytes c) 0
  where
    charBytes c
      | ord c < 128 = 1
      | ord c < 2048 = 2
      | ord c < 65536 = 3
      | otherwise = 4

-- | Refuse a text frame whose UTF-8 byte length exceeds
-- 'maxMcpFrameBytes'. See Note [W185 fail-closed epoch tokens and
-- frames].
checkFrameTextBytes :: String -> Either EpochTokenError ()
checkFrameTextBytes frame = checkFrameBytes (utf8ByteLength frame)

-- | Resolve an epoch token against a store snapshot (INV-COMP-008).
-- Resident branches pass with their epoch; issued-but-evicted tokens
-- are stale; never-issued tokens are unknown. Total. See Note [W185
-- fail-closed epoch tokens and frames].
validateEpochToken :: EpochStore -> EpochId -> Either EpochTokenError WorkspaceEpoch
validateEpochToken st eid = case Map.lookup eid (stBranches st) of
  Just (EBranch ep _committed) -> Right ep
  Nothing
    | eid < stNext st -> Left (EpochTokenStale eid)
    | otherwise -> Left (EpochTokenUnknown eid)

-- Note [W275 store epoch binding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008: the MCP store is bound to the daemon-epoch
-- fingerprint (SHA-256 over compiler + RTS ABI + opt tier + target
-- triple, minted by 'GHC.Driver.Daemon.daemonEpochFingerprint' in the
-- unified binary; this module validates the 64-lower-hex shape
-- locally so the standalone @ghcd-mcp@ package stays dependency-free).
-- 'bindStoreFingerprint' binds an unbound store exactly once and
-- refuses malformed or differing fingerprints fail-closed (no silent
-- rebind: a stale daemon must exit, not drift). 'validateEpochTokenBound'
-- additionally requires the presented fingerprint to equal the bound
-- one before the resident-epoch check runs. See Note [W275 store
-- epoch binding].

-- | A well-formed epoch fingerprint: 64 lowercase hex chars.
validEpochFingerprint :: String -> Bool
validEpochFingerprint fp =
  length fp == 64 && all (\c -> ('0' <= c && c <= '9') || ('a' <= c && c <= 'f')) fp

-- | The fingerprint this store is bound to ("" if unbound).
storeFingerprint :: MVar EpochStore -> IO String
storeFingerprint mv = stFingerprint <$> readMVar mv

-- | Bind an unbound store to a well-formed fingerprint; 'False' (and
-- no change) on malformed input or a differing existing binding.
-- Rebinding the same fingerprint is idempotent 'True'.
-- See Note [W275 store epoch binding].
bindStoreFingerprint :: MVar EpochStore -> String -> IO Bool
bindStoreFingerprint mv fp = modifyMVar mv $ \st ->
  if validEpochFingerprint fp
    && (null (stFingerprint st) || stFingerprint st == fp)
    then pure (st { stFingerprint = fp }, True)
    else pure (st, False)

-- | Epoch-bound token validation: fingerprint first (fail closed on
-- malformed, unbound, or mismatched), then 'validateEpochToken'.
-- See Note [W275 store epoch binding].
validateEpochTokenBound
  :: EpochStore -> String -> EpochId -> Either EpochTokenError WorkspaceEpoch
validateEpochTokenBound st presented eid
  | not (validEpochFingerprint presented) =
      Left (EpochTokenBad "daemon epoch refused: malformed fingerprint")
  | null (stFingerprint st) =
      Left (EpochTokenBad "daemon epoch refused: unbound epoch store")
  | not (validEpochFingerprint (stFingerprint st)) =
      Left (EpochTokenBad "daemon epoch refused: bound fingerprint malformed")
  | stFingerprint st /= presented =
      Left (EpochTokenFingerprintMismatch (stFingerprint st) presented)
  | otherwise = validateEpochToken st eid

-- | 'validateEpochTokenBound' against the live store. See Note [W275
-- store epoch binding].
validateEpochTokenBoundIO
  :: MVar EpochStore -> String -> EpochId -> IO (Either EpochTokenError WorkspaceEpoch)
validateEpochTokenBoundIO mv presented eid = do
  st <- readMVar mv
  pure (validateEpochTokenBound st presented eid)

-- | Explicit, auditable persistence: the single place that performs disk
-- writes. Counts bytes written so tests can assert S10 (0 B pre-commit).
persistStore :: MVar EpochStore -> FilePath -> IO Integer
persistStore mv path = do
  st <- readMVar mv
  let payload = unlines
        [ "ghcd-mcp-epoch-store v1"
        , "branches: " ++ show (Map.size (stBranches st))
        , "clock: " ++ show (stClock st)
        ]
  writeFile path payload
  let n = toInteger (length payload)
  modifyMVar_ mv $ \s -> pure s { stDiskWrites = stDiskWrites s + n }
  pure n
