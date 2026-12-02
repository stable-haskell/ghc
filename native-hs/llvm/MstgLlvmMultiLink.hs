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
-- * exactly one @main@ definition across the unit (a missing or
--   duplicated entry symbol is a loud refusal);
-- * one shared @mstg.hp@\/@mstg.hp_lim@ nursery owner (the entry
--   module) with @external@ declarations in every other member;
-- * one unified @__ghc_entry_got@ + @__ghc_info_table@ table pair
--   owned by the entry module (rows concatenated across members)
--   with @external@ declarations elsewhere;
-- * every cross-module reference backed by an @external@ declaration
--   spelling the owner's exact prototype (a missing symbol is a loud
--   refusal, never an invented placeholder);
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
nurseryGlobals :: [String]
nurseryGlobals =
  ["mstg.hp", "mstg.hp_lim", "mstg.cap", "mstg.fiber.root"]

-- | Post-'TNTC' split-table globals unified in the entry module.
gotEntryGlobal, gotInfoGlobal :: String
gotEntryGlobal = "__ghc_entry_got"
gotInfoGlobal = "__ghc_info_table"

-- | Set the writer's ThinLTO per-module summary flag.
enableThinLTO :: LlvmModule -> LlvmModule
enableThinLTO m = m { modThinLtoSummary = True }

-- ---------------------------------------------------------------------------
-- * Reference collection
-- ---------------------------------------------------------------------------

-- | Every global name referenced by a module: direct-call callees,
-- any 'ValGlobal' operand, and any 'ConstGlobalAddr' inside
-- instructions or constant initializers.
moduleRefs :: LlvmModule -> Set String
moduleRefs m =
  Set.unions (map funcRefs (modFuncs m) ++ map globalRefs (modGlobals m))
  where
    funcRefs f = case funBody f of
      Just blocks -> Set.unions (map blockRefs blocks)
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

-- | Names defined or declared by a module (functions plus globals):
-- everything a 'ValGlobal' may legally resolve to.
localNames :: LlvmModule -> Set String
localNames m =
  Set.fromList (map funName (modFuncs m) ++ map globName (modGlobals m))

-- | Defined (body-bearing) functions by name.
definedFuncs :: LlvmModule -> Map String LlvmFunc
definedFuncs m = Map.fromList
  [(funName f, f) | f <- modFuncs m, Just _ <- [funBody f]]

-- | Defined (initializer-bearing) globals by name.
definedGlobals :: LlvmModule -> Map String LlvmGlobal
definedGlobals m = Map.fromList
  [(globName g, g) | g <- modGlobals m, Just _ <- [globInit g]]

-- | Look up a global (defined or declared) by name.
findGlobal :: String -> LlvmModule -> Maybe LlvmGlobal
findGlobal name m = case filter ((== name) . globName) (modGlobals m) of
  (g : _) -> Just g
  [] -> Nothing

-- ---------------------------------------------------------------------------
-- * Sealing
-- ---------------------------------------------------------------------------

-- | Seal a batch of lowered modules into one link unit owned by the
-- named entry module. Fails closed ('Left') on a missing entry
-- module, a missing or duplicated @main@ definition, duplicate
-- externally-visible definitions, references without an owning
-- definition, cross-module arity\/calling-convention drift, post-pass
-- prototype conflicts, or any 'auditModuleQuality' violation.
sealLinkUnit :: String -> [LinkMember] -> Either String [LinkMember]
sealLinkUnit entry members = do
  entryIx <- case findMember entry members of
    Just ix -> Right ix
    Nothing ->
      Left ("MstgLlvmMultiLink: missing entry module: " ++ entry)
  checkMain members
  let nurseryOwned = ownNursery entryIx members
      withTables = unifyGot entryIx nurseryOwned
  checkDupExports withTables
  let promoted = promoteCrossModule withTables
  withDecls <- addMissingDecls promoted
  checkCalls withDecls
  sealed <- mapM (sealOne (unitIface withDecls)) withDecls
  mapM_ checkSelfContained sealed
  pure sealed
  where
    findMember want = go (0 :: Int)
      where
        go _ [] = Nothing
        go ix (x : xs)
          | lmName x == want = Just ix
          | otherwise = go (ix + 1) xs

-- | Exactly one @main@ definition across the whole unit.
checkMain :: [LinkMember] -> Either String ()
checkMain members = case owners of
  [] -> Left "MstgLlvmMultiLink: missing entry symbol: main"
  [_] -> Right ()
  _ ->
    Left ("MstgLlvmMultiLink: duplicate entry symbol: main in "
      ++ show owners)
  where
    owners =
      [ lmName member
      | member <- members
      , Map.member "main" (definedFuncs (lmModule member))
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

-- | No symbol may carry two externally-visible definitions: those
-- would collide at static-link time. Module-local (@LInternal@)
-- duplicates (per-module runtime-helper copies, module-scoped
-- strings) stay legal.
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
-- one shared slab.
ownNursery :: Int -> [LinkMember] -> [LinkMember]
ownNursery entryIx members =
  [ if ix == entryIx then member
    else member { lmModule = externNursery (lmModule member) }
  | (ix, member) <- zip [0 :: Int ..] members
  ]

-- | Rewrite nursery definitions into @external@ declarations.
externNursery :: LlvmModule -> LlvmModule
externNursery m = m { modGlobals = map extern (modGlobals m) }
  where
    extern g
      | globName g `elem` nurseryGlobals =
          g { globLinkage = LExternal, globInit = Nothing }
      | otherwise = g

-- | Concatenate the split-table rows of every member that defines
-- them; the entry member owns the unified pair, every other defining
-- member keeps an @external@ declaration spelled at the unified
-- row count. Members without the tables are untouched (nothing
-- references them yet; 'addMissingDecls' backs any later reference).
unifyGot :: Int -> [LinkMember] -> [LinkMember]
unifyGot entryIx members = case collectGot members of
  Nothing -> members
  Just (templateGot, templateInfo, gotElems, infoElems) ->
    [patch ix member | (ix, member) <- zip [0 :: Int ..] members]
    where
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
      patch ix member
        | ix == entryIx = member
            { lmModule = replaceGot (lmModule member) entryGot entryInfo }
        | otherwise = member
            { lmModule = externGot (lmModule member) n }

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
    templates =
      [ (got, info)
      | member <- members
      , Just got <- [findGlobal gotEntryGlobal (lmModule member)]
      , Just info <- [findGlobal gotInfoGlobal (lmModule member)]
      , Just _ <- [globInit got]
      , Just _ <- [globInit info]
      ]
    gotElems = concatMap gotElemsOf members
    infoElems = concatMap infoElemsOf members
    gotElemsOf member = case findGlobal gotEntryGlobal (lmModule member) of
      Just g -> case globInit g of
        Just (ConstArray elems) -> elems
        _ -> []
      Nothing -> []
    infoElemsOf member = case findGlobal gotInfoGlobal (lmModule member) of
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
-- locally in each member and stay module-local.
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
    referencedElsewhere ix name =
      singleOwner name
        && any (\(jx, refs) -> jx /= ix && Set.member name refs)
          (zip [0 :: Int ..] refsByMember)
    promote ix member = member
      { lmModule = (lmModule member)
          { modFuncs = map (promoteFunc ix) (modFuncs (lmModule member))
          , modGlobals =
              map (promoteGlobal ix) (modGlobals (lmModule member))
          }
      }
    promoteFunc ix f = case funBody f of
      Just _
        | funLinkage f == LInternal
        , referencedElsewhere ix (funName f) ->
            f { funLinkage = LExternal }
      _ -> f
    promoteGlobal ix g = case globInit g of
      Just _
        | globLinkage g == LInternal
        , referencedElsewhere ix (globName g) ->
            g { globLinkage = LExternal }
      _ -> g

-- | Back every cross-module reference with an @external@ declaration
-- spelling the owner's exact type. A reference with no owning
-- definition anywhere in the unit is a loud refusal.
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
