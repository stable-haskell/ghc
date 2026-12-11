{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Multi-module zero-cast link-unit sealing for Phase B.
--
-- Single-module lowering ('MstgToLlvmBitcode.lowerDocWithLayoutAndProtos')
-- resolves cross-module callees against the other members' authoritative
-- interfaces, but each emitted 'LlvmModule' is still module-local: the
-- nursery globals, the GOT tables and any cross-module callee may be
-- missing, duplicated, or module-local (@LInternal@). 'sealLinkUnit'
-- turns a batch of freshly lowered modules into one sealed link unit
-- that @clang -O2 -flto=thin -Wl,-dead_strip@ accepts directly:
--
-- * exactly one @main@ definition across the unit, owned by the
--   entry module (a missing or duplicated entry symbol, or one owned
--   by a non-entry member, is a loud refusal);
-- * one shared @mstg.hp@\/@mstg.hp_lim@ nursery owner (the entry
--   module) with @external@ declarations in every other member;
-- * one unified @__ghc_entry_got@ + @__ghc_info_table@ table pair
--   owned by the entry module (rows concatenated across members)
--   with @external@ declarations elsewhere;
-- * every cross-module reference backed by an @external@ declaration
--   spelling the owner's exact prototype -- functions, globals and
--   prefix-data targets alike -- with cross-module alias uses
--   rewritten to their targets first (an alias denotes exactly its
--   aliasee, and LLVM rejects an alias pointing at a declaration);
--   a missing symbol is a loud refusal, never an invented
--   placeholder;
-- * definitions referenced from another member promoted to
--   @LExternal@ so the static linker and ThinLTO see them;
-- * explicit arity\/calling-convention verification of every direct
--   call against the authoritative cross-module table (fail-closed:
--   'canonicalizeModule' would otherwise silently rewrite the call
--   type);
-- * every sealed member passes 'auditModuleQuality' (zero
--   @ptrtoint@\/@inttoptr@\/pointer-@bitcast@, 100% prototype
--   agreement) and references nothing it neither defines nor
--   declares (the writer fails loudly on unknown globals, so this is
--   checked explicitly).
--
-- 'enableThinLTO' sets the writer's @GLOBALVAL_SUMMARY_BLOCK@ flag so
-- sealed members carry ThinLTO summaries readable by LLVM 16..21.
module MstgLlvmMultiLink
  ( LinkMember (..)
  , sealLinkUnit
  , enableThinLTO
  , unionAgreeing
  ) where

import LlvmBitcodeAst
import LlvmIrQualityAudit (auditModuleQuality)
import LlvmProtoTable
  ( CanonicalFuncProto (..)
  , InterfaceProtoMap
  , funcProtoOf
  , canonicalizeModule
  )
import MstgToLlvmBitcode (rtsInterface)

import Data.List (nub, sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set

-- ---------------------------------------------------------------------------
-- * Link-unit members
-- ---------------------------------------------------------------------------

-- | One lowered link-unit member plus its module name (the JSTG
-- @astModule@, e.g. @"Lib"@ or @"Main"@).
data LinkMember = LinkMember
  { lmName :: !String
  , lmModule :: !LlvmModule
  } deriving (Eq, Show)

-- | Link-unit singletons owned by exactly one member (the entry
-- module): the nursery globals plus the ADR 0033 root capability
-- (@mstg.cap@, including the bounded direct-depth fuel) and the
-- explicit Fiber root-spill slot (@mstg.fiber.root@). Every other
-- member's copies become @external@ declarations so the whole unit
-- shares one slab, one fuel counter, and one safe-point root frame.
--
-- See Note [B3 LLVM Core Perf]: a strict 'Set' index, so the
-- per-global membership tests below are O(log n) instead of O(n)
-- 'elem' scans over the member list.
nurseryGlobals :: Set String
nurseryGlobals =
  Set.fromList ["mstg.hp", "mstg.hp_lim", "mstg.cap", "mstg.fiber.root"]

-- | Post-'TNTC' split-table globals unified in the entry module.
gotEntryGlobal, gotInfoGlobal :: String
gotEntryGlobal = "__ghc_entry_got"
gotInfoGlobal = "__ghc_info_table"

-- | Set the writer's ThinLTO per-module summary flag.
enableThinLTO :: LlvmModule -> LlvmModule
enableThinLTO m = m { modThinLtoSummary = True }

-- | Union per-member maps, refusing loudly when two members spell the
-- same symbol differently. The driver uses this for the cross-module
-- interface and signature manifests: a silent first-wins union would
-- lower callers against the wrong prototype and miscompile the unit,
-- so a conflict is a link failure, never a quiet pick.
unionAgreeing :: (Eq value, Show value)
              => String -> [Map String value] -> Either String (Map String value)
unionAgreeing what members = goMembers (Right Map.empty) members
  where
    -- Total strict union: explicit tail recursion with an evaluated
    -- accumulator over members ('goMembers') and over each member's
    -- ascending key list ('goKeys', the former
    -- 'Map.foldlWithKey' insertOne ...' spelling), instead of
    -- 'Data.List.foldl''. A conflict refuses loudly; threading is
    -- left-to-right in ascending-key order exactly as before.
    goMembers !acc [] = acc
    goMembers !acc (member : rest) =
      goMembers (unionMember acc member) rest
    unionMember acc member = do
      union <- acc
      goKeys (Right union) (Map.toList member)
    goKeys !acc [] = acc
    goKeys !acc ((name, value) : rest) =
      goKeys (insertOne acc name value) rest
    insertOne acc name value = do
      union <- acc
      case Map.lookup name union of
        Nothing -> Right (Map.insert name value union)
        Just prior
          | prior == value -> Right union
          | otherwise ->
              Left ("conflicting " ++ what ++ " for " ++ show name
                ++ ": " ++ show prior ++ " /= " ++ show value)

-- ---------------------------------------------------------------------------
-- * Reference collection
-- ---------------------------------------------------------------------------

-- Note [Link-Unit Alias and Prefix-Data References]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'moduleRefs' and 'localNames' account for every symbol the writer
-- and the static linker resolve: function bodies, global
-- initializers, module-alias targets ('aliasTarget') and function
-- prefix-data constants ('funPrefixData'). 'BitcodeOpt.bcDeadSymbolElim'
-- already closes over the same reference kinds (its 'refsInFunc'
-- covers prefix data and its closure follows alias targets); the
-- linker must agree with it, or the two passes disagree about which
-- symbols a sealed unit needs:
--
-- * a use of an alias from a member that does not define it is
--   rewritten to the transitively resolved target
--   ('rewriteAliasUses'), which is then backed like any other
--   cross-module reference ('addMissingDecls'). An alias denotes
--   exactly its aliasee's address, so rewriting is
--   semantics-preserving -- and it is required: declaring the alias
--   instead would leave an alias pointing at a declaration, which
--   LLVM rejects outright (@Alias must point to a definition@:
--   'clang' refuses the member). Rewriting also sharpens the gates
--   below: a direct call through a rewritten alias verifies against
--   the target's real prototype ('checkCalls',
--   'auditModuleQuality') instead of passing blind;
-- * after rewriting, every alias definition must target a name
--   defined in the same member. A dangling target, an alias cycle,
--   or an alias to an external symbol has no verifiable
--   representation (LLVM aliases point at definitions), so each
--   refuses loudly;
-- * a prefix-data constant referencing another member's global is
--   backed the same way as any global reference; without it the
--   sealed unit would claim self-containment
--   ('checkSelfContained') while its prefix data still dangles past
--   what the writer accepts;
-- * duplicate exported alias names refuse loudly in
--   'checkDupExports' instead of colliding silently at static-link
--   time (aliases share the one symbol namespace).
--
-- The Phase-B emitter never produces aliases or prefix data (every
-- 'LlvmFunc' keeps 'funPrefixData = Nothing' and no 'modAliases'
-- output), so this only fires on hand-built or conservatively-marked
-- inputs -- exactly the inputs 'promoteCrossModule' already covers.
-- See Note [Link-Unit Alias and Prefix-Data References] at
-- 'localNames', 'checkDupExports', 'promoteCrossModule',
-- 'addMissingDecls', 'resolveAliasTarget', 'rewriteAliasUses' and
-- 'renameModule'.

-- | Every global name referenced by a module: direct-call callees,
-- any 'ValGlobal' operand, any 'ConstGlobalAddr' inside instructions
-- or constant initializers, every module-alias target, and every
-- function prefix-data constant (See Note [Link-Unit Alias and
-- Prefix-Data References]).
moduleRefs :: LlvmModule -> Set String
moduleRefs m = Set.unions
  (map funcRefs (modFuncs m) ++ map globalRefs (modGlobals m)
    ++ map aliasRefs (modAliases m))
  where
    funcRefs f =
      prefixRefs f `Set.union` case funBody f of
        Just blocks -> Set.unions (map blockRefs blocks)
        Nothing -> Set.empty
    prefixRefs f = case funPrefixData f of
      Just (_, c) -> constRefs c
      Nothing -> Set.empty
    blockRefs blk = Set.unions (map instRefs (blockInsts blk))
    globalRefs g = case globInit g of
      Just c -> constRefs c
      Nothing -> Set.empty

-- | Names referenced by one instruction.
instRefs :: LlvmInst -> Set String
instRefs inst = case inst of
  IBinop _ _ _ a b -> valRefs a `Set.union` valRefs b
  IFNeg _ a -> valRefs a
  ICast _ a _ -> valRefs a
  ICmp _ _ a b -> valRefs a `Set.union` valRefs b
  FCmp _ _ a b -> valRefs a `Set.union` valRefs b
  ISelect _ c t e ->
    valRefs c `Set.union` valRefs t `Set.union` valRefs e
  IAlloca _ n _ -> valRefs n
  IGetElementPtr _ _ b idxs ->
    valRefs b `Set.union` Set.unions (map valRefs idxs)
  ILoad _ p _ _ -> valRefs p
  IStore v p _ _ -> valRefs v `Set.union` valRefs p
  ILoadAtomic _ p _ _ _ -> valRefs p
  IStoreAtomic v p _ _ _ -> valRefs v `Set.union` valRefs p
  ICmpXchg _ p c n _ _ _ _ ->
    valRefs p `Set.union` valRefs c `Set.union` valRefs n
  IAtomicRMW _ p v _ _ _ _ -> valRefs p `Set.union` valRefs v
  IPhi _ arms -> Set.unions (map (valRefs . fst) arms)
  IExtractValue a _ -> valRefs a
  IInsertValue a v _ -> valRefs a `Set.union` valRefs v
  IExtractElement v ix -> valRefs v `Set.union` valRefs ix
  IInsertElement v e ix ->
    valRefs v `Set.union` valRefs e `Set.union` valRefs ix
  IShuffleVector a b ms ->
    valRefs a `Set.union` valRefs b `Set.union` valRefs ms
  ICall _ _ _ c args _ ->
    valRefs c `Set.union` Set.unions (map valRefs args)
  IRet Nothing -> Set.empty
  IRet (Just (_, v)) -> valRefs v
  IBr _ -> Set.empty
  ICondBr c _ _ -> valRefs c
  ISwitch _ c _ xcs ->
    valRefs c `Set.union` Set.unions (map (constRefs . fst) xcs)
  IUnreachable -> Set.empty
  IFence _ _ -> Set.empty

-- | Names referenced by one operand.
valRefs :: LlvmValue -> Set String
valRefs val = case val of
  -- Only globals and constants reference symbols (no wildcard) so a
  -- future 'LlvmValue' constructor fails the '-Wall -Werror' gate
  -- until it is classified here.
  ValGlobal name -> Set.singleton name
  ValConst c -> constRefs c
  ValConstTy _ c -> constRefs c
  ValArg _ -> Set.empty
  ValTmp _ -> Set.empty

-- | Names referenced by one constant.
constRefs :: LlvmConst -> Set String
constRefs c = case c of
  ConstArray cs -> Set.unions (map constRefs cs)
  ConstVector cs -> Set.unions (map constRefs cs)
  ConstStruct cs -> Set.unions (map constRefs cs)
  ConstGlobalAddr name -> Set.singleton name
  ConstBitCast _ x -> constRefs x
  ConstPtrToInt _ x -> constRefs x
  ConstIntToPtr _ x -> constRefs x
  ConstTrunc _ x -> constRefs x
  ConstGep _ _ b idxs ->
    constRefs b `Set.union` Set.unions (map constRefs idxs)
  ConstAdd a b -> constRefs a `Set.union` constRefs b
  ConstSub a b -> constRefs a `Set.union` constRefs b
  -- Leaf constants reference no symbols (no wildcard) so a future
  -- 'LlvmConst' constructor fails the '-Wall -Werror' gate until it is
  -- classified here.
  ConstInt {} -> Set.empty
  ConstFloat {} -> Set.empty
  ConstDouble {} -> Set.empty
  ConstNull -> Set.empty
  ConstUndef -> Set.empty
  ConstPoison -> Set.empty
  ConstZeroInit -> Set.empty
  ConstCString {} -> Set.empty
  ConstDataArray {} -> Set.empty

-- | The aliasee referenced by one module alias (See Note [Link-Unit
-- Alias and Prefix-Data References]).
aliasRefs :: LlvmAlias -> Set String
aliasRefs a = Set.singleton (aliasTarget a)

-- | Names defined or declared by a module (functions, globals and
-- aliases alike): everything a 'ValGlobal' or an alias target may
-- legally resolve to (See Note [Link-Unit Alias and Prefix-Data
-- References]).
localNames :: LlvmModule -> Set String
localNames m =
  Set.fromList (map funName (modFuncs m) ++ map globName (modGlobals m)
    ++ map aliasName (modAliases m))

-- | Defined (body-bearing) functions by name.
definedFuncs :: LlvmModule -> Map String LlvmFunc
definedFuncs m = Map.fromList
  [(funName f, f) | f <- modFuncs m, Just _ <- [funBody f]]

-- | Defined (initializer-bearing) globals by name.
definedGlobals :: LlvmModule -> Map String LlvmGlobal
definedGlobals m = Map.fromList
  [(globName g, g) | g <- modGlobals m, Just _ <- [globInit g]]

-- | Aliases carried by a module. Every alias spells a target
-- unconditionally, so each one counts as a definition (See Note
-- [Link-Unit Alias and Prefix-Data References]).
definedAliases :: LlvmModule -> Map String LlvmAlias
definedAliases m =
  Map.fromList [(aliasName a, a) | a <- modAliases m]

-- | Index a member's globals by name, once per sealing query.
--
-- Note [B7 indexed member globals]: sealing queries ('collectGot',
-- 'checkTablesShape') used to run 'findGlobal' -- a full scan of the
-- member's globals -- per table per member (quadratic in the member
-- count times the global count across a link unit). Indexing once
-- answers each table with one lookup. Duplicate internal names keep
-- the first definition, exactly as the old linear scan did.
globalByName :: LlvmModule -> Map String LlvmGlobal
globalByName m = Map.fromListWith keepFirst
  [(globName g, g) | g <- modGlobals m]
  where
    -- 'insertWith' hands the combine function the new value first,
    -- so keeping the second argument keeps the first definition in
    -- module order, exactly as the old linear scan did.
    keepFirst _new old = old

-- | Look up a global (defined or declared) by name.
findGlobal :: String -> Map String LlvmGlobal -> Maybe LlvmGlobal
findGlobal = Map.lookup

-- ---------------------------------------------------------------------------
-- * Sealing
-- ---------------------------------------------------------------------------

-- | Seal a batch of lowered modules into one link unit owned by the
-- named entry module. Fails closed ('Left') on an empty unit,
-- duplicate member names, corrupt per-member definitions (empty symbol
-- names or two definitions sharing one name: See Note [Link-Unit
-- Member Definitions]), a missing entry module, a missing or
-- duplicated @main@ definition, a @main@ owned by a non-entry member,
-- duplicate externally-visible definitions, nursery or split-table
-- shape drift, references without an owning definition, cross-module
-- arity\/calling-convention drift, post-pass prototype conflicts, or
-- any 'auditModuleQuality' violation.
sealLinkUnit :: String -> [LinkMember] -> Either String [LinkMember]
sealLinkUnit entry members0 = do
  checkMemberNames members0
  -- Fail closed on corrupt members before any name indexing runs
  -- (See Note [Link-Unit Member Definitions]).
  checkMemberDefs members0
  -- Note [W282 Canonical Member Order]: seal in member-name order so
  -- the unified GOT/info rows ('unifyGot' concatenates in member
  -- order), the GOT template pick, duplicate-export blame and the
  -- returned member list are byte-identical for any input
  -- permutation. Member names are unique here ('checkMemberNames'),
  -- so the name sort is total.
  let members = sortBy (\a b -> compare (lmName a) (lmName b)) members0
  entryIx <- case findMember entry members of
    Just ix -> Right ix
    Nothing ->
      Left ("MstgLlvmMultiLink: missing entry module: " ++ entry)
  checkMain entry members
  nurseryOwned <- ownNursery entryIx members
  withTables <- unifyGot entryIx nurseryOwned
  checkDupExports withTables
  rewritten <- rewriteAliasUses withTables
  let promoted = promoteCrossModule rewritten
  withDecls <- addMissingDecls promoted
  checkCalls withDecls
  sealed <- mapM (sealOne (unitIface withDecls)) withDecls
  mapM_ checkSelfContained sealed
  pure (map sortUsedMember sealed)
  where
    findMember want = go (0 :: Int)
      where
        go _ [] = Nothing
        go ix (x : xs)
          | lmName x == want = Just ix
          | otherwise = go (ix + 1) xs

-- | Member names are unique and non-empty: two @--from-jstg-mod@
-- entries sharing a name would silently confuse nursery ownership,
-- entry selection and duplicate-export blame, so the unit refuses
-- loudly instead of sealing an ambiguous link.
checkMemberNames :: [LinkMember] -> Either String ()
checkMemberNames members = do
  case members of
    [] -> Left "MstgLlvmMultiLink: empty link unit"
    _ -> Right ()
  case [ lmName member | member <- members, null (lmName member) ] of
    [] -> Right ()
    _ -> Left "MstgLlvmMultiLink: empty link-unit member name"
  case dupNames of
    [] -> Right ()
    (name : _) ->
      Left ("MstgLlvmMultiLink: duplicate link-unit member: " ++ name)
  where
    counts = Map.fromListWith (+)
      [(lmName member, 1 :: Int) | member <- members]
    dupNames =
      [ name | (name, n) <- Map.toList counts, n > 1 ]

-- | Exactly one @main@ definition across the whole unit, owned by
-- the entry module: the entry owns the shared nursery and the unified
-- GOT tables, so a @main@ living in any other member would start from
-- another member's slab and tables. A missing or duplicated entry
-- symbol, or one owned by a non-entry member, is a loud refusal.
checkMain :: String -> [LinkMember] -> Either String ()
checkMain entry members = case owners of
  [owner]
    | owner == entry -> Right ()
    | otherwise ->
        Left ("MstgLlvmMultiLink: entry module " ++ entry
          ++ " must define the entry symbol: main is defined in "
          ++ owner)
  [] -> Left "MstgLlvmMultiLink: missing entry symbol: main"
  _ ->
    Left ("MstgLlvmMultiLink: duplicate entry symbol: main in "
      ++ show owners)
  where
    owners =
      [ lmName member
      | member <- members
      , Map.member "main" (definedFuncs (lmModule member))
      ]

-- Note [Link-Unit Member Definitions]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'sealLinkUnit' indexes every member's functions, globals and aliases
-- by name ('definedFuncs', 'definedGlobals', 'definedAliases',
-- 'globalByName', 'unitDefProtos'): each index keeps one definition
-- per name, silently dropping the others. Two definitions sharing one
-- name in a single member would therefore seal into bitcode LLVM
-- rejects outright (a redefinition) or silently keep an arbitrary one,
-- so 'checkMemberDefs' refuses them before any indexing runs.
-- Declaration-plus-definition pairs stay legal (a declaration carries
-- no body or initializer, exactly what 'addMissingDecls' appends), as
-- do same-named module-local copies across members (each resolves
-- locally in its own member). Empty symbol names are likewise corrupt
-- input: the writer would emit an unnamed definition no reader
-- accepts, so they refuse too.
--
-- See Note [Link-Unit Member Definitions] at 'sealLinkUnit' and
-- 'checkMemberDefs'.

-- | Every member must be corruption-free on its own: no empty symbol
-- names and no two definitions sharing one name, even across symbol
-- kinds (functions and globals share LLVM's one symbol namespace).
-- Declaration-plus-definition pairs stay legal (See Note [Link-Unit
-- Member Definitions]).
checkMemberDefs :: [LinkMember] -> Either String ()
checkMemberDefs members = mapM_ checkOne members
  where
    checkOne member = do
      let m = lmModule member
          user = lmName member
      mapM_ (checkName user "function") (map funName (modFuncs m))
      mapM_ (checkName user "global") (map globName (modGlobals m))
      mapM_ (checkName user "alias") (map aliasName (modAliases m))
      checkDupDefs user
        ([(funName f, "function") | f <- modFuncs m, Just _ <- [funBody f]]
          ++ [(globName g, "global") | g <- modGlobals m, Just _ <- [globInit g]]
          ++ [(aliasName a, "alias") | a <- modAliases m])
    checkName user kind name
      | null name =
          Left ("MstgLlvmMultiLink: empty " ++ kind
            ++ " name in " ++ user)
      | otherwise = Right ()
    checkDupDefs user defs = case dupes of
      [] -> Right ()
      ((name, kinds) : _) ->
        Left ("MstgLlvmMultiLink: duplicate definition: " ++ name
          ++ " (" ++ unwords kinds ++ ") in " ++ user)
      where
        byName = Map.fromListWith (++)
          [(name, [kind]) | (name, kind) <- defs]
        dupes =
          [ (name, kinds)
          | (name, kinds) <- Map.toList byName
          , length kinds > 1
          ]

-- | The authoritative cross-module function table: every defined
-- function across the unit. Linkage promotion never changes a
-- prototype, so this is stable across sealing steps.
unitDefProtos :: [LinkMember] -> Map String CanonicalFuncProto
unitDefProtos members = Map.fromListWith keepFirst
  [ (funName f, funcProtoOf f)
  | member <- members
  , f <- Map.elems (definedFuncs (lmModule member))
  ]
  where
    keepFirst first _second = first

-- | The authoritative cross-module interface: runtime\/external
-- symbols under every defined function.
unitIface :: [LinkMember] -> InterfaceProtoMap
unitIface members =
  Map.union (unitDefProtos members) rtsInterface

-- | Appending-linkage metadata globals every member may carry:
-- LLVM unions them at link time ('LlvmBitcodeWriter.mergeModules'),
-- so per-member copies are legal metadata, never duplicate exports
-- (See Note [W282 Sorted Used Metadata]).
isUsedGlobal :: String -> Bool
isUsedGlobal name = name == "llvm.used" || name == "llvm.compiler.used"

-- | No symbol may carry two externally-visible definitions: those
-- would collide at static-link time. Module-local (@LInternal@)
-- duplicates (per-module runtime-helper copies, module-scoped
-- strings) stay legal, as do per-member @llvm.used@ metadata
-- globals ('isUsedGlobal'). Aliases share the one symbol namespace, so
-- exported alias names clash exactly like functions and globals
-- (See Note [Link-Unit Alias and Prefix-Data References]).
checkDupExports :: [LinkMember] -> Either String ()
checkDupExports members = case clashes of
  [] -> Right ()
  ((name, owners) : _) ->
    Left ("MstgLlvmMultiLink: duplicate exported definition: " ++ name
      ++ " in " ++ show owners)
  where
    exported =
      [ (funName f, lmName member)
      | member <- members
      , f <- Map.elems (definedFuncs (lmModule member))
      , funLinkage f /= LInternal
      ]
      ++ [ (globName g, lmName member)
         | member <- members
         , g <- Map.elems (definedGlobals (lmModule member))
         , globLinkage g /= LInternal
         , not (isUsedGlobal (globName g))
         ]
      ++ [ (aliasName a, lmName member)
         | member <- members
         , a <- Map.elems (definedAliases (lmModule member))
         , aliasLinkage a /= LInternal
         ]
    byName =
      Map.fromListWith (++) [(name, [owner]) | (name, owner) <- exported]
    clashes =
      [ (name, owners)
      | (name, owners) <- Map.toList byName
      , length owners > 1
      ]

-- | Nursery ownership: the entry member keeps @mstg.hp@ and
-- @mstg.hp_lim@; every other member's copies become @external@
-- declarations (same type, no initializer) so the whole unit bumps
-- one shared slab. A non-entry definition whose value type drifts
-- from the entry owner's is a loud refusal: sharing one slab under
-- two types would miscompile every bump (See Note [Link-Unit Shape
-- Agreement]).
ownNursery :: Int -> [LinkMember] -> Either String [LinkMember]
ownNursery entryIx members = do
  entryMod <- case drop entryIx members of
    (member : _) -> Right (lmModule member)
    [] -> Left "MstgLlvmMultiLink: internal: entry index out of range"
  let entryTypes = Map.fromList
        [ (globName g, globType g)
        | g <- modGlobals entryMod
        , Set.member (globName g) nurseryGlobals
        ]
  mapM (ownOne entryTypes) (zip [0 :: Int ..] members)
  where
    ownOne entryTypes (ix, member)
      | ix == entryIx = Right member
      | otherwise = do
          mapM_ (agreeOne entryTypes (lmName member))
            (modGlobals (lmModule member))
          Right (member { lmModule = externNursery (lmModule member) })
    agreeOne entryTypes user g
      | Set.member (globName g) nurseryGlobals
      , Just _ <- globInit g
      , Just want <- Map.lookup (globName g) entryTypes
      , globType g /= want =
          Left ("MstgLlvmMultiLink: nursery type drift in " ++ user
            ++ ": " ++ globName g ++ " has " ++ show (globType g)
            ++ " but the entry module owns " ++ show want)
      | otherwise = Right ()

-- | Rewrite nursery definitions into @external@ declarations.
externNursery :: LlvmModule -> LlvmModule
externNursery m = m { modGlobals = map extern (modGlobals m) }
  where
    extern g
      | Set.member (globName g) nurseryGlobals =
          g { globLinkage = LExternal, globInit = Nothing }
      | otherwise = g

-- Note [Link-Unit Shape Agreement]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The nursery and the post-TNTC split tables are unit-wide singletons
-- spelled afresh in every member, so sealing must check they agree
-- before unifying them:
--
-- * nursery globals ('ownNursery'): every non-entry definition must
--   spell the entry owner's exact value type; a drifted bump-pointer
--   type would miscompile every allocation, so it refuses loudly;
-- * split tables ('unifyGot'): every member that defines either
--   table must define both, with initializers, parallel row counts,
--   and element types matching the template's (@[N x ptr]@ GOT rows,
--   @[N x { i64, i64 }]@ info rows). A half-table or a drifted row
--   type would silently misalign the unified pair (info row @i@
--   would describe GOT slot @j /= i@) or fail verification, so each
--   refuses loudly. Members with neither table are untouched: a
--   fat-slot member contributes no rows, and 'addMissingDecls' backs
--   any later reference.
--
-- See Note [Link-Unit Shape Agreement] at 'ownNursery' and
-- 'unifyGot'.

-- | Concatenate the split-table rows of every member that defines
-- them; the entry member owns the unified pair, every other defining
-- member keeps an @external@ declaration spelled at the unified
-- row count. Members without the tables are untouched (nothing
-- references them yet; 'addMissingDecls' backs any later reference).
-- Half-tables, row-count skew, and row-type drift refuse loudly
-- (See Note [Link-Unit Shape Agreement]).
unifyGot :: Int -> [LinkMember] -> Either String [LinkMember]
unifyGot entryIx members = case collectGot members of
  Nothing -> Right members
  Just (templateGot, templateInfo, gotElems, infoElems) ->
    mapM (patchOne templateGot templateInfo)
      (zip3 [0 :: Int ..] members gmaps)
    where
      -- One global index per member, shared by the shape check (see
      -- Note [B7 indexed member globals]).
      gmaps = map (globalByName . lmModule) members
      n = length gotElems
      reindexedInfo = zipWith reindexInfoRow [0 :: Int ..] infoElems
      entryGot = templateGot
        { globType = TyArray (fromIntegral n) TyPtr
        , globInit = Just (ConstArray gotElems)
        }
      entryInfo = templateInfo
        { globType = TyArray (fromIntegral n)
            (TyStruct False [TyInt 64, TyInt 64])
        , globInit = Just (ConstArray reindexedInfo)
        }
      reindexInfoRow ix (ConstStruct [ConstInt (TyInt 64) hdr, arity]) =
        let low32 = hdr `mod` 4294967296
         in ConstStruct
              [ ConstInt (TyInt 64) (fromIntegral ix * 4294967296 + low32)
              , arity
              ]
      reindexInfoRow _ other = other
      patchOne templateGot_ templateInfo_ (ix, member, gm)
        | ix == entryIx = Right member
            { lmModule = replaceGot (lmModule member) entryGot entryInfo }
        | otherwise = do
            checkTablesShape (lmName member) templateGot_ templateInfo_ gm
            Right member
              { lmModule = externGot (lmModule member) n }
      -- See Note [Link-Unit Shape Agreement]: both tables, parallel
      -- rows, and template row types, or a loud refusal.
      checkTablesShape user templateGot_ templateInfo_ gm = do
        gotRows <- tableRows gm gotEntryGlobal
        infoRows <- tableRows gm gotInfoGlobal
        case (gotRows, infoRows) of
          (Just (gotTy, gotEs), Just (infoTy, infoEs)) -> do
            if arrayElem gotTy /= arrayElem (globType templateGot_)
              then Left ("MstgLlvmMultiLink: GOT row-type drift in "
                ++ user ++ ": " ++ show gotTy)
              else Right ()
            if arrayElem infoTy /= arrayElem (globType templateInfo_)
              then Left ("MstgLlvmMultiLink: info-table row-type drift in "
                ++ user ++ ": " ++ show infoTy)
              else Right ()
            if length gotEs /= length infoEs
              then Left ("MstgLlvmMultiLink: split-table row-count skew in "
                ++ user ++ ": " ++ show (length gotEs)
                ++ " GOT rows /= " ++ show (length infoEs) ++ " info rows")
              else Right ()
          (Nothing, Nothing) -> Right ()
          _ -> Left ("MstgLlvmMultiLink: half split-table in " ++ user
            ++ ": defines only one of " ++ gotEntryGlobal ++ " and "
            ++ gotInfoGlobal)
      -- Defined (initializer-bearing) table rows, or 'Nothing' for a
      -- missing table or a bare external declaration (which
      -- contributes no rows).
      tableRows gm table = case findGlobal table gm of
        Just g -> case globInit g of
          Just (ConstArray elems) -> Right (Just (globType g, elems))
          Just other ->
            Left ("MstgLlvmMultiLink: split-table without array rows: "
              ++ table ++ " is " ++ show other)
          Nothing -> Right Nothing
        Nothing -> Right Nothing
      arrayElem (TyArray _ elt) = Just elt
      arrayElem _ = Nothing

-- | Gather the unified table rows plus a template pair (linkage,
-- section, alignment copied from the first defining member).
collectGot
  :: [LinkMember]
  -> Maybe (LlvmGlobal, LlvmGlobal, [LlvmConst], [LlvmConst])
collectGot members = case templates of
  [] -> Nothing
  (templateGot, templateInfo) : _ ->
    Just (templateGot, templateInfo, gotElems, infoElems)
  where
    -- One global index per member, shared by all three queries (see
    -- Note [B7 indexed member globals]).
    gmaps = map (globalByName . lmModule) members
    templates =
      [ (got, info)
      | gm <- gmaps
      , Just got <- [findGlobal gotEntryGlobal gm]
      , Just info <- [findGlobal gotInfoGlobal gm]
      , Just _ <- [globInit got]
      , Just _ <- [globInit info]
      ]
    gotElems = concatMap gotElemsOf gmaps
    infoElems = concatMap infoElemsOf gmaps
    gotElemsOf gm = case findGlobal gotEntryGlobal gm of
      Just g -> case globInit g of
        Just (ConstArray elems) -> elems
        _ -> []
      Nothing -> []
    infoElemsOf gm = case findGlobal gotInfoGlobal gm of
      Just g -> case globInit g of
        Just (ConstArray elems) -> elems
        _ -> []
      Nothing -> []

-- | Replace (or install) the entry member's table pair.
replaceGot :: LlvmModule -> LlvmGlobal -> LlvmGlobal -> LlvmModule
replaceGot m got info = m
  { modGlobals = got : info : filter keep (modGlobals m) }
  where
    keep g = globName g /= gotEntryGlobal && globName g /= gotInfoGlobal

-- | Replace a non-entry member's table definitions with @external@
-- declarations at the unified row count.
externGot :: LlvmModule -> Int -> LlvmModule
externGot m n = m { modGlobals = map extern (modGlobals m) }
  where
    extern g
      | globName g == gotEntryGlobal =
          g { globLinkage = LExternal
            , globType = TyArray (fromIntegral n) TyPtr
            , globInit = Nothing
            }
      | globName g == gotInfoGlobal =
          g { globLinkage = LExternal
            , globType = TyArray (fromIntegral n)
                (TyStruct False [TyInt 64, TyInt 64])
            , globInit = Nothing
            }
      | otherwise = g

-- | Promote every single-owner definition referenced from another
-- member to @LExternal@ (the pinned frontend marks true exports
-- already; this covers hand-built or conservatively-marked inputs).
-- Names defined in several members (per-module runtime-helper
-- copies, module-scoped strings) are NEVER promoted: they resolve
-- locally in each member and stay module-local. Alias uses are
-- rewritten to their targets by 'rewriteAliasUses' before this
-- runs, so promotion only ever sees functions and globals (See Note
-- [Link-Unit Alias and Prefix-Data References]).
promoteCrossModule :: [LinkMember] -> [LinkMember]
promoteCrossModule members =
  [promote ix member | (ix, member) <- zip [0 :: Int ..] members]
  where
    refsByMember = map (moduleRefs . lmModule) members
    defCounts = Map.fromListWith (+)
      [ (name, 1 :: Int)
      | member <- members
      , name <- Map.keys (definedFuncs (lmModule member))
          ++ Map.keys (definedGlobals (lmModule member))
      ]
    singleOwner name = Map.findWithDefault 0 name defCounts == 1
    -- Note [B7 indexed cross-module references]: every member's
    -- reference set files once into an owner map (member indices per
    -- name) instead of re-scanning all members' reference sets for
    -- every promoted definition. The old @any@ scan walked every
    -- member's whole set per candidate (quadratic in the member
    -- count times the reference-set size); the map answers each
    -- candidate with one lookup, naming the same elsewhere-users.
    refOwners :: Map String (Set Int)
    refOwners = Map.fromListWith Set.union
      [ (name, Set.singleton ix)
      | (ix, refs) <- zip [0 :: Int ..] refsByMember
      , name <- Set.toList refs
      ]
    referencedElsewhere ix name =
      singleOwner name
        && maybe False (any (/= ix)) (Map.lookup name refOwners)
    promote ix member = member
      { lmModule = (lmModule member)
          { modFuncs = map (promoteFunc ix) (modFuncs (lmModule member))
          , modGlobals =
              map (promoteGlobal ix) (modGlobals (lmModule member))
          }
      }
    -- Note [W282 Private CAF Promotion]: a cross-module CAF/closure
    -- may arrive @LPrivate@ (the Cmm lane maps GHC @Private@ there),
    -- which is even less visible than @LInternal@: sealing it as-is
    -- left an @external@ declaration in the user backed only by a
    -- private definition the static linker cannot see, so the unit
    -- linked to an undefined symbol. Both module-local linkages
    -- promote to @LExternal@ when single-owned and referenced
    -- elsewhere; never-referenced private/internal copies stay put.
    promoteFunc ix f = case funBody f of
      Just _
        | funLinkage f `elem` [LInternal, LPrivate]
        , referencedElsewhere ix (funName f) ->
            f { funLinkage = LExternal }
      _ -> f
    promoteGlobal ix g = case globInit g of
      Just _
        | globLinkage g `elem` [LInternal, LPrivate]
        , referencedElsewhere ix (globName g) ->
            g { globLinkage = LExternal }
      _ -> g

-- | Resolve an alias name to its final non-alias target through
-- the unit-wide alias map. An alias denotes exactly its aliasee's
-- address, so resolving is semantics-preserving. A target that is
-- not an alias terminates the walk (whether or not anything defines
-- it -- backing decides that); a walk longer than the map itself
-- repeats a name and is an alias cycle, refused loudly (See Note
-- [Link-Unit Alias and Prefix-Data References]).
resolveAliasTarget :: Map String LlvmAlias -> String -> Either String String
resolveAliasTarget owners start = go start (Map.size owners + 1)
  where
    go cur fuel
      | fuel <= 0 =
          Left ("MstgLlvmMultiLink: alias cycle involving: " ++ start)
      | otherwise = case Map.lookup cur owners of
          Nothing -> Right cur
          Just a -> go (aliasTarget a) (fuel - 1)

-- | Rewrite cross-module alias uses to their resolved targets.
-- After this pass no member references an alias it does not define
-- itself; the targets are backed like any other cross-module
-- reference by 'addMissingDecls'. Declaring the alias instead would
-- leave an alias pointing at a declaration, which LLVM rejects
-- outright (@Alias must point to a definition@: 'clang' refuses the
-- member), so rewriting is what keeps every sealed member
-- compilable (See Note [Link-Unit Alias and Prefix-Data
-- References]).
rewriteAliasUses :: [LinkMember] -> Either String [LinkMember]
rewriteAliasUses members = mapM rewriteOne members
  where
    owners = Map.fromListWith keepFirst
      [ (aliasName a, a)
      | member <- members
      , a <- Map.elems (definedAliases (lmModule member))
      ]
    keepFirst first _second = first
    rewriteOne member = do
      let m = lmModule member
          local = localNames m
          -- Aliases used here but defined elsewhere: every one must
          -- resolve (uses in bodies, initializers, prefix data and
          -- alias targets alike all count via 'moduleRefs').
          foreigns =
            [ name
            | name <- Set.toList (moduleRefs m)
            , Map.member name owners
            , not (Set.member name local)
            ]
      renames <- Map.fromList <$> mapM resolveOne foreigns
      let mRenamed = renameModule renames m
      checkAliasTargets (lmName member) mRenamed
      pure (member { lmModule = mRenamed })
    resolveOne name = do
      target <- resolveAliasTarget owners name
      pure (name, target)
    -- Every alias definition must target a name defined in the same
    -- member: a dangling target, a cycle, or an alias to an external
    -- symbol has no verifiable representation (LLVM aliases point at
    -- definitions), so each refuses loudly.
    checkAliasTargets user m =
      mapM_ checkOne (modAliases m)
      where
        local = localNames m
        checkOne a
          | Set.member (aliasTarget a) local = Right ()
          | otherwise = Left ("MstgLlvmMultiLink: missing symbol: "
              ++ aliasTarget a ++ " (alias " ++ aliasName a
              ++ " in " ++ user ++ ")")

-- | Rename every 'ValGlobal' (and every constant-embedded
-- 'ConstGlobalAddr') occurrence of a rewritten alias to its target.
-- Covers exactly the positions 'moduleRefs' collects: instruction
-- operands, @switch@ case keys, global initializers, prefix data
-- and alias targets (See Note [Link-Unit Alias and Prefix-Data
-- References]).
renameModule :: Map String String -> LlvmModule -> LlvmModule
renameModule ren m
  | Map.null ren = m
  | otherwise = m
      { modGlobals = map renameGlobal (modGlobals m)
      , modAliases = map renameAlias (modAliases m)
      , modFuncs = map renameFunc (modFuncs m)
      }
  where
    renameGlobal g = g { globInit = fmap renameConst (globInit g) }
    renameAlias a = a { aliasTarget = renameName (aliasTarget a) }
    renameFunc f = f
      { funPrefixData = fmap renamePrefix (funPrefixData f)
      , funBody = fmap (map renameBlock) (funBody f)
      }
    renamePrefix (ty, c) = (ty, renameConst c)
    renameBlock blk = blk { blockInsts = map renameInst (blockInsts blk) }
    renameName name = Map.findWithDefault name name ren
    renameVal val = case val of
      ValGlobal name -> ValGlobal (renameName name)
      ValConst c -> ValConst (renameConst c)
      ValConstTy ty c -> ValConstTy ty (renameConst c)
      ValArg n -> ValArg n
      ValTmp k -> ValTmp k
    renameConst c = case c of
      ConstGlobalAddr name -> ConstGlobalAddr (renameName name)
      ConstArray cs -> ConstArray (map renameConst cs)
      ConstVector cs -> ConstVector (map renameConst cs)
      ConstStruct cs -> ConstStruct (map renameConst cs)
      ConstBitCast ty x -> ConstBitCast ty (renameConst x)
      ConstPtrToInt ty x -> ConstPtrToInt ty (renameConst x)
      ConstIntToPtr ty x -> ConstIntToPtr ty (renameConst x)
      ConstTrunc ty x -> ConstTrunc ty (renameConst x)
      ConstGep inb st b idxs ->
        ConstGep inb st (renameConst b) (map renameConst idxs)
      ConstAdd a b -> ConstAdd (renameConst a) (renameConst b)
      ConstSub a b -> ConstSub (renameConst a) (renameConst b)
      ConstInt {} -> c
      ConstFloat {} -> c
      ConstDouble {} -> c
      ConstNull -> c
      ConstUndef -> c
      ConstPoison -> c
      ConstZeroInit -> c
      ConstCString {} -> c
      ConstDataArray {} -> c
    renameInst inst = case inst of
      IBinop op fl ty a b -> IBinop op fl ty (renameVal a) (renameVal b)
      IFNeg ty a -> IFNeg ty (renameVal a)
      ICast op a dt -> ICast op (renameVal a) dt
      ICmp pr ty a b -> ICmp pr ty (renameVal a) (renameVal b)
      FCmp pr ty a b -> FCmp pr ty (renameVal a) (renameVal b)
      ISelect ty c t e ->
        ISelect ty (renameVal c) (renameVal t) (renameVal e)
      IAlloca ty n al -> IAlloca ty (renameVal n) al
      IGetElementPtr inb st b idxs ->
        IGetElementPtr inb st (renameVal b) (map renameVal idxs)
      ILoad ty p al vo -> ILoad ty (renameVal p) al vo
      IStore v p al vo -> IStore (renameVal v) (renameVal p) al vo
      ILoadAtomic ty p al ord sc ->
        ILoadAtomic ty (renameVal p) al ord sc
      IStoreAtomic v p al ord sc ->
        IStoreAtomic (renameVal v) (renameVal p) al ord sc
      IFence ord sc -> IFence ord sc
      ICmpXchg wk p x y s1 s2 sc al ->
        ICmpXchg wk (renameVal p) (renameVal x) (renameVal y)
          s1 s2 sc al
      IAtomicRMW op p v ord sc vo al ->
        IAtomicRMW op (renameVal p) (renameVal v) ord sc vo al
      IPhi ty arms ->
        IPhi ty [(renameVal v, bb) | (v, bb) <- arms]
      IExtractValue a idxs -> IExtractValue (renameVal a) idxs
      IInsertValue a v idxs ->
        IInsertValue (renameVal a) (renameVal v) idxs
      IExtractElement v ix ->
        IExtractElement (renameVal v) (renameVal ix)
      IInsertElement v e ix ->
        IInsertElement (renameVal v) (renameVal e) (renameVal ix)
      IShuffleVector a b msk ->
        IShuffleVector (renameVal a) (renameVal b) (renameVal msk)
      ICall tk cc ft callee args attrs ->
        ICall tk cc ft (renameVal callee) (map renameVal args) attrs
      IRet Nothing -> inst
      IRet (Just (ty, v)) -> IRet (Just (ty, renameVal v))
      IBr d -> IBr d
      ICondBr c t e -> ICondBr (renameVal c) t e
      ISwitch ty c d cases ->
        ISwitch ty (renameVal c) d
          [(renameConst k, lab) | (k, lab) <- cases]
      IUnreachable -> inst

-- | Back every cross-module reference with an @external@ declaration
-- spelling the owner's exact type. A reference with no owning
-- definition anywhere in the unit is a loud refusal. Prefix-data
-- references resolve exactly like function and global references
-- (See Note [Link-Unit Alias and Prefix-Data References]).
addMissingDecls :: [LinkMember] -> Either String [LinkMember]
addMissingDecls members = mapM addFor (zip [0 :: Int ..] members)
  where
    funcOwners = Map.fromListWith keepFirst
      [ (funName f, f)
      | member <- members
      , f <- Map.elems (definedFuncs (lmModule member))
      ]
    globalOwners = Map.fromListWith keepFirst
      [ (globName g, g)
      | member <- members
      , g <- Map.elems (definedGlobals (lmModule member))
      ]
    keepFirst first _second = first
    addFor (_, member) = do
      let m = lmModule member
          missing =
            Set.toList (moduleRefs m `Set.difference` localNames m)
      decls <- mapM (declareFor (lmName member)) missing
      let (funcDecls, globalDecls) = partitionDecls decls
      pure (member { lmModule = m
        { modFuncs = modFuncs m ++ funcDecls
        , modGlobals = modGlobals m ++ globalDecls
        } })
    declareFor _user name =
      case (Map.lookup name funcOwners, Map.lookup name globalOwners) of
        (Just owner, _) -> Right (Left (externFunc owner))
        (_, Just owner) -> Right (Right (externGlobal owner))
        (Nothing, Nothing) ->
          Left ("MstgLlvmMultiLink: missing symbol: " ++ name)
    partitionDecls decls =
      ([f | Left f <- decls], [g | Right g <- decls])

-- | An @external@ function declaration spelling the owner's exact
-- prototype (parameter attributes are part of neither the prototype
-- agreement gate nor the link; function attributes such as
-- @alwaysinline@ describe definitions, not declarations).
externFunc :: LlvmFunc -> LlvmFunc
externFunc owner = owner
  { funLinkage = LExternal
  , funBody = Nothing
  , funAttrs = []
  , funSection = Nothing
  , funAlign = Nothing
  , funPrefixData = Nothing
  }

-- | An @external@ global declaration spelling the owner's exact
-- value type.
externGlobal :: LlvmGlobal -> LlvmGlobal
externGlobal owner = owner
  { globLinkage = LExternal
  , globInit = Nothing
  }

-- | Fail closed on any direct call whose arity or calling convention
-- drifts from the authoritative cross-module table.
checkCalls :: [LinkMember] -> Either String ()
checkCalls members = mapM_ checkModule members
  where
    iface = unitIface members
    checkModule member = mapM_ (checkFunc (lmName member)) funcs
      where
        funcs =
          [(funName f, blocks) | f <- modFuncs (lmModule member)
                               , Just blocks <- [funBody f]]
    checkFunc user (caller, blocks) =
      mapM_ (checkBlock user caller) blocks
    checkBlock user caller blk =
      mapM_ (checkInst user caller) (blockInsts blk)
    checkInst user caller inst = case inst of
      ICall _ cc ty (ValGlobal name) args _
        | Just proto <- Map.lookup name iface ->
            if length args /= length (cfpParams proto)
            then Left ("MstgLlvmMultiLink: arity mismatch calling "
              ++ name ++ " from " ++ user ++ "." ++ caller
              ++ ": call-site " ++ show (length args)
              ++ " /= table " ++ show (length (cfpParams proto))
              ++ " (" ++ show ty ++ ")")
            else if cc /= cfpCC proto
            then Left ("MstgLlvmMultiLink: calling-convention mismatch "
              ++ "calling " ++ name ++ " from " ++ user ++ "." ++ caller)
            else Right ()
      _ -> Right ()

-- | Canonicalize one member against the authoritative cross-module
-- interface and enforce the mandatory IR-quality gate.
sealOne :: InterfaceProtoMap -> LinkMember -> Either String LinkMember
sealOne iface member = do
  let (canon, conflicts) = canonicalizeModule iface (lmModule member)
  case conflicts of
    (conflict : _) ->
      Left ("MstgLlvmMultiLink: prototype conflict in "
        ++ lmName member ++ ": " ++ show conflict)
    [] -> case auditModuleQuality canon of
      Left issues ->
        Left ("MstgLlvmMultiLink: IR quality gate in "
          ++ lmName member ++ ": " ++ show issues)
      Right () -> Right (member { lmModule = canon })

-- | Every referenced name resolves locally: the exact property the
-- writer demands (it fails loudly on unknown globals).
checkSelfContained :: LinkMember -> Either String ()
checkSelfContained member =
  case Set.toList (moduleRefs m `Set.difference` localNames m) of
    [] -> Right ()
    (name : _) ->
      Left ("MstgLlvmMultiLink: internal: dangling reference: " ++ name
        ++ " in " ++ lmName member)
  where
    m = lmModule member

-- Note [W282 Sorted Used Metadata]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The writer's canonical sort orders globals/functions/aliases by
-- name and 'mergeModules' unions @llvm.used@ entries sorted, but it
-- does not reorder entries inside one member's @llvm.used@ array, so
-- a permuted entry list would encode differently per member.
-- Sealing therefore sorts (and deduplicates) each member's
-- @llvm.used@/@llvm.compiler.used@ entries by their printed
-- constant -- the same total order 'mergeModules' uses -- and
-- rewrites the array length to match. Non-array initializers are
-- left untouched for the writer's own refusal.
sortUsedMember :: LinkMember -> LinkMember
sortUsedMember member = member { lmModule = m { modGlobals = map sortUsed (modGlobals m) } }
  where
    m = lmModule member
    sortUsed g
      | isUsedGlobal (globName g) = case globInit g of
          Just (ConstArray elems) ->
            let sorted = nub (sortBy (\a b -> compare (show a) (show b)) elems)
            in g { globType = TyArray (fromIntegral (length sorted)) TyPtr
                 , globInit = Just (ConstArray sorted) }
          _ -> g
      | otherwise = g
