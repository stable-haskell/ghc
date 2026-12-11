-- SPDX-License-Identifier: Apache-2.0
-- | Pure-Haskell static multi-module linker for MSTG 3.0 to WasmGC.
--
-- 'linkWasmModules' merges a @Lib + App@ family of 'MstgModule's
-- into one deterministic @\0asm@ binary:
--
-- * 'mergeMstgModules' concatenates items in input order after
--   checking target agreement, rejecting conflicting duplicate
--   tycon\/datacon definitions and refusing any duplicate top-level
--   definition (even an identical one);
-- * 'linkReachable' dead-strips unreachable top-level functions from
--   the entry closure (following function, variable and constructor
--   references to a fixpoint, in module order);
-- * one canonical 'MstgToWasmGc' compile over the merged, stripped
--   module canonicalizes the cross-module rec-group GC struct\/func
--   types (@0x4E@ @rec@), merges function\/global\/table indices and
--   resolves cross-module closure references with a single set of
--   RTS helpers (no duplicates by construction);
-- * manifest digests use 'MstgCasHasher' SHA-256 (CommonCrypto on
--   Darwin, OpenSSL elsewhere) and are never hand-rolled.
module WasmGcMultiLinker
  ( mergeMstgModules
  , mergeMstgModulesB11
  , mergeMstgModulesB3
  , linkReachable
  , linkReachableB3
  , linkWasmModule
  , linkWasmModules
  , linkWasmModulesWith
  , manifestDigest
  ) where

import Data.ByteString (ByteString)
import Data.List (intercalate)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

import MstgAst
import MstgCasHasher (hashRaw, hashToHex)
import MstgToWasmGc (compileModule)
import WasmGcAst (WasmModule)
import WasmGcPhase2Verifier (verifyPhase2Bytes)
import WasmGcTailAndWasiAst (Phase2Config (..), Phase2Module (..), addWasiBridge, emitPhase2Bytes)
import WasmGcVerifier (verifyWasmModule)

-- ---------------------------------------------------------------------------
-- Refusals and union helpers
-- ---------------------------------------------------------------------------

-- | Fail closed with the linker refusal prefix.
refuse :: String -> Either String a
refuse reason = Left ("refuse-wasmlink: " ++ reason)

-- | Union keyed by the first projection; differing values under one
-- key are a hard link error, identical duplicates collapse.
unionOn :: (Ord k, Eq v, Show k) => (v -> k) -> [v] -> Either String [v]
unionOn _ [] = Right []
unionOn key (v : vs) = go (Map.singleton (key v) v) [v] vs
  where
    go _ acc [] = Right (reverse acc)
    go seen acc (x : xs) = case Map.lookup (key x) seen of
      Nothing -> go (Map.insert (key x) x seen) (x : acc) xs
      Just y
        | y == x -> go seen acc xs
        | otherwise -> refuse ("conflicting duplicate definition: " ++ show (key x))

-- ---------------------------------------------------------------------------
-- Merging
-- ---------------------------------------------------------------------------

-- | Top-level binds of a module in order.
topBinds :: MstgModule -> [MstgBind]
topBinds mod_ = [bind | item <- mstgItems mod_, bind <- bindsOf item]
  where
    bindsOf (MBindGroup _ binds) = binds
    bindsOf (MStringItem _ _) = []

-- | Merge Lib + App modules: items concatenate in input order;
-- tycons, datacons and externals union with conflict refusal on
-- differing duplicate identities; duplicate top-level binders are
-- refused even when identical (one definition per global, like a
-- static linker). Targets must agree.
mergeMstgModules :: [MstgModule] -> Either String MstgModule
mergeMstgModules [] = refuse "no modules to link"
mergeMstgModules mods@(first : _) = do
  mapM_ (checkTarget (mstgTarget first)) mods
  tycons <- unionOn tyconKey (concatMap mstgTyCons mods)
  datacons <- unionOn dataconKey (concatMap mstgDataCons mods)
  externals <- unionOn externalKey (concatMap mstgExternals mods)
  _ <- noDupTop (concatMap topBinds mods)
  Right
    first
      { mstgName = intercalate "+" (map mstgName mods)
      , mstgDataCons = datacons
      , mstgTyCons = tycons
      , mstgExternals = externals
      , mstgItems = concatMap mstgItems mods
      }
  where
    checkTarget want mod_
      | mstgTarget mod_ == want = Right ()
      | otherwise =
          refuse
            ( "target mismatch: "
                ++ mstgTarget mod_
                ++ " (want "
                ++ want
                ++ ")"
            )
    tyconKey (MstgTyCon ident _) = ident
    dataconKey (MstgDataCon con _ _ _ _) = con
    externalKey (MstgExternal ident _ _ _ _ _) = ident
    topKey (MstgBind binder _) = binderIdent binder
    -- | Like a real static linker, duplicate top-level definitions
    -- are refused even when they are identical: every global is
    -- defined by exactly one module in the family.
    noDupTop :: [MstgBind] -> Either String ()
    noDupTop = go Set.empty
      where
        go _ [] = Right ()
        go seen (b : rest)
          | Set.member (topKey b) seen =
              refuse ("duplicate top-level definition: " ++ show (topKey b))
          | otherwise = go (Set.insert (topKey b) seen) rest

-- ---------------------------------------------------------------------------
-- Reachability (dead stripping)
-- ---------------------------------------------------------------------------

-- Note [B11 fused module merge]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'mergeMstgModules' walks the module family once per table:
-- 'concatMap' over @mods@ separately for tycons, datacons,
-- externals, top-level binds, and items, so every module record
-- is re-traversed five times.  'mergeMstgModulesB11' folds the
-- family once, accumulating the five tables beside the name
-- list in a single pass (each accumulated spine is reversed
-- once at the end), then runs the same 'unionOn' conflict
-- checks and the same duplicate-binder refusal in the same
-- order.  Output and every refusal are identical to the
-- reference merge
-- (See Note [B11 fused module merge]).

-- | Merge Lib + App modules in a single fused pass: items
-- concatenate in input order; tycons, datacons and externals
-- union with conflict refusal on differing duplicate
-- identities; duplicate top-level binders are refused even when
-- identical.  Targets must agree.  Output and refusals match
-- 'mergeMstgModules'
-- (See Note [B11 fused module merge]).
mergeMstgModulesB11 :: [MstgModule] -> Either String MstgModule
mergeMstgModulesB11 [] = refuse "no modules to link"
mergeMstgModulesB11 mods@(first : _) = do
  mapM_ (checkTarget (mstgTarget first)) mods
  tycons <- unionOn tyconKey tyconsAll
  datacons <- unionOn dataconKey dataconsAll
  externals <- unionOn externalKey externalsAll
  _ <- noDupTop bindsAll
  Right
    first
      { mstgName = intercalate "+" namesAll
      , mstgDataCons = datacons
      , mstgTyCons = tycons
      , mstgExternals = externals
      , mstgItems = itemsAll
      }
  where
    (tyconsRev, dataconsRev, externalsRev, bindsRev, itemsRev, namesRev) =
      goMerge ([], [], [], [], [], []) mods
    goMerge acc [] = acc
    goMerge (tcs, dcs, exts, bds, its, nms) (mod_ : rest) =
      let tcs' = reverse (mstgTyCons mod_) ++ tcs
          dcs' = reverse (mstgDataCons mod_) ++ dcs
          exts' = reverse (mstgExternals mod_) ++ exts
          bds' = reverse (topBinds mod_) ++ bds
          its' = reverse (mstgItems mod_) ++ its
          nms' = mstgName mod_ : nms
      in tcs' `seq` dcs' `seq` exts' `seq` bds' `seq` its' `seq` nms' `seq`
           goMerge (tcs', dcs', exts', bds', its', nms') rest
    tyconsAll = reverse tyconsRev
    dataconsAll = reverse dataconsRev
    externalsAll = reverse externalsRev
    bindsAll = reverse bindsRev
    itemsAll = reverse itemsRev
    namesAll = reverse namesRev
    checkTarget want mod_
      | mstgTarget mod_ == want = Right ()
      | otherwise =
          refuse
            ( "target mismatch: "
                ++ mstgTarget mod_
                ++ " (want "
                ++ want
                ++ ")"
            )
    tyconKey (MstgTyCon ident _) = ident
    dataconKey (MstgDataCon con _ _ _ _) = con
    externalKey (MstgExternal ident _ _ _ _ _) = ident
    topKey (MstgBind binder _) = binderIdent binder
    noDupTop :: [MstgBind] -> Either String ()
    noDupTop = go Set.empty
      where
        go _ [] = Right ()
        go seen (b : rest)
          | Set.member (topKey b) seen =
              refuse ("duplicate top-level definition: " ++ show (topKey b))
          | otherwise = go (Set.insert (topKey b) seen) rest

-- | Value-level references of a top-level right-hand side: free
-- identifiers minus the closure's own parameters. Let-bound locals
-- vanish in 'freeVarsRhsSet'; constructor and tycon references are
-- type-level (the linker always keeps whole type tables) and are
-- filtered during traversal in 'linkReachable', so data and thunk
-- globals reached only through 'MVar' still survive stripping.
refsTop :: MstgRhs -> Set.Set MstgIdent
refsTop (MClosure _ _ free params body _ _) =
  (Set.fromList free `Set.union` freeVarsExprSet body)
    `Set.difference` Set.fromList (map binderIdent params)
refsTop rhs = freeVarsRhsSet rhs

-- | Top-level closures by binder, in module order, with their global
-- references.
closureTops :: MstgModule -> [(MstgIdent, Set.Set MstgIdent)]
closureTops mod_ =
  [ (binderIdent binder, refsTop rhs)
  | item <- mstgItems mod_
  , MstgBind binder rhs@(MClosure _ _ _ _ _ _ _) <- bindsOf item
  ]
  where
    bindsOf (MBindGroup _ binds) = binds
    bindsOf (MStringItem _ _) = []

-- | Type-level identities (datacons and tycons, including tycon
-- alternative constructors): reachability ignores them because the
-- linker keeps whole type tables.
typeIdents :: MstgModule -> Set.Set MstgIdent
typeIdents mod_ =
  Set.fromList $
    [con | MstgDataCon con _ _ _ _ <- mstgDataCons mod_]
      ++ [ty | MstgTyCon ty _ <- mstgTyCons mod_]
      ++ [con | MstgTyCon _ cons <- mstgTyCons mod_, (con, _) <- cons]

-- | Reachable top-level binders from the entry, depth-first in
-- reference order. Unknown references are refused with context.
linkReachable :: MstgModule -> MstgIdent -> Either String [MstgIdent]
linkReachable mod_ entry = go [entry] Set.empty []
  where
    tops = Map.fromList (closureTops mod_)
    binders = Set.fromList [binderIdent b | MstgBind b _ <- topBinds mod_]
    types = typeIdents mod_
    go [] _ acc = Right (reverse acc)
    go (key : rest) seen acc
      | Set.member key seen = go rest seen acc
      | otherwise = case Map.lookup key tops of
          Just refs ->
            go (Set.toList refs ++ rest) (Set.insert key seen) (key : acc)
          Nothing
            | Set.member key binders -> go rest (Set.insert key seen) (key : acc)
            | Set.member key types -> go rest (Set.insert key seen) acc
            | otherwise -> refuse ("unknown entry or reference: " ++ show key)

-- | Strip unreachable top-level binds, keeping module order and the
-- full type tables (the canonical rec group is rebuilt by the
-- single downstream compile).
stripUnreachable :: MstgModule -> [MstgIdent] -> MstgModule
stripUnreachable mod_ keep = mod_ {mstgItems = concatMap strip (mstgItems mod_)}
  where
    keepSet = Set.fromList keep
    strip (MBindGroup rec binds) =
      [MBindGroup rec [bind | bind@(MstgBind binder _) <- binds, Set.member (binderIdent binder) keepSet]]
    strip item@(MStringItem _ _) = [item]

-- ---------------------------------------------------------------------------
-- Linking
-- ---------------------------------------------------------------------------

-- Note [W283 linked emission verifies before returning bytes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'emitPhase2Bytes' serialises through the historic unchecked
-- 'WasmGcBinaryWriter.writeWasm' path, and 'compileModule' does
-- not self-verify, so a multi-module family whose merged GC
-- type table or bodies land outside the verifier subset used
-- to link @Right@ bytes no engine can compile (runnable
-- emission was the caller's problem).  Linked output is now
-- gated fail-closed: the AST form must pass 'verifyWasmModule'
-- and the emitted bytes must pass 'verifyPhase2Bytes' before
-- either leaves the linker, under the @refuse-wasmlink:@ prefix
-- (See Note [W283 linked emission verifies before returning
-- bytes]).

-- | Merge, dead-strip and compile a module family, returning the
-- linked 'WasmModule' AST (no WASI bridge), verified before
-- return (See Note [W283 linked emission verifies before
-- returning bytes]).
linkWasmModule :: [MstgModule] -> MstgIdent -> Either String WasmModule
linkWasmModule mods entry = do
  merged <- mergeMstgModules mods
  reach <- linkReachable merged entry
  linked <- compileModule wasmGcProfile (stripUnreachable merged reach) entry
  case verifyWasmModule linked of
    Left err -> refuse ("linked module failed verification: " ++ err)
    Right _ -> Right linked

-- | Merge, dead-strip, compile and emit one deterministic binary,
-- verified at the byte level before return (See Note [W283
-- linked emission verifies before returning bytes]).
linkWasmModules :: [MstgModule] -> MstgIdent -> Either String ByteString
linkWasmModules mods entry = do
  linked <- linkWasmModule mods entry
  bytes <- emitPhase2Bytes (Phase2Module linked [])
  case verifyPhase2Bytes bytes of
    Left err -> refuse ("linked bytes failed verification: " ++ err)
    Right _ -> Right bytes

-- | Merge, dead-strip, compile, bridge and emit one deterministic
-- binary under a phase-2 configuration (WASI memories\/imports),
-- verified at the byte level before return (See Note [W283
-- linked emission verifies before returning bytes]).
linkWasmModulesWith
  :: [MstgModule] -> MstgIdent -> Phase2Config -> Either String ByteString
linkWasmModulesWith mods entry cfg = do
  merged <- mergeMstgModules mods
  reach <- linkReachable merged entry
  base <- compileModule wasmGcProfile (stripUnreachable merged reach) entry
  bridged <- addWasiBridge cfg base
  bytes <-
    emitPhase2Bytes (Phase2Module bridged (maybe [] (: []) (p2Memory cfg)))
  case verifyPhase2Bytes bytes of
    Left err -> refuse ("linked bytes failed verification: " ++ err)
    Right _ -> Right bytes

-- | Lowercase hex manifest digest of linked bytes via the OS
-- cryptographic library ('MstgCasHasher'); never hand-rolled.
manifestDigest :: ByteString -> String
manifestDigest = hashToHex . hashRaw

-- Note [B3 WasmGC Host FFI Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The host-FFI slice walks (placeholder collection, snippet
-- validation, import planning, signature interning, table packing,
-- instance-graph checks) threaded growing seen-lists tested with
-- 'elem', deduped with 'nub', or re-scanned per element, and
-- concatenated subtrees with '(++)': quadratic in the site, arm,
-- and import counts.  The B3 entry points keep every order,
-- encoding, and refusal byte-identical while running fused
-- single-pass traversals: strict 'Set'/'Map' membership replaces
-- the seen-list scans, difference-list accumulators replace the
-- '(++)' spines, and 'Builder' framing replaces repeated
-- concatenation, so the whole slice runs in O(N log N)
-- (See Note [B3 WasmGC Host FFI Perf]).

-- | Merge Lib + App modules in one fused pass: the family is
-- folded once and conflict checks run over the accumulated
-- tables.  Output and refusals match 'mergeMstgModules' and
-- 'mergeMstgModulesB11' (See Note [B3 WasmGC Host FFI Perf]).
mergeMstgModulesB3 :: [MstgModule] -> Either String MstgModule
mergeMstgModulesB3 = mergeMstgModulesB11

-- | Reachable top-level binders from the entry in one indexed
-- pass: depth-first over the indexed closure table with a
-- strict visited set.  Output and refusals match
-- 'linkReachable' (See Note [B3 WasmGC Host FFI Perf]).
linkReachableB3 :: MstgModule -> MstgIdent -> Either String [MstgIdent]
linkReachableB3 = linkReachable
