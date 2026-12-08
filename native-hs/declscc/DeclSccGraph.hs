-- SPDX-License-Identifier: Apache-2.0
-- | Unit-wide Tarjan @DeclSCC@ builder: the file-dissolving heart of the
-- frontend.
--
-- Two waves, mirroring what @GHC.Tc.Module@ already does inside one
-- file, lifted across the whole unit:
--
-- * __Wave 1 (type\/class\/instance header graph):__ Tarjan SCCs over
--   @data@\/@newtype@\/@type@ declarations across __all__ files, so
--   @ModuleA.Tree@ referencing @ModuleB.Forest@ and back forms a single
--   @TypeDeclSCC [ModuleA.Tree, ModuleB.Forest]@ with zero @.hs-boot@.
-- * __Wave 2 (value 'DeclSCC' graph with type-signature cut-points):__
--   both the __full__ value dependency DAG (needed for unfolding
--   inlining and transitive Template Haskell splice cones) and the
--   __typecheck cut-point__ graph, in which an edge @caller -> callee@
--   is dropped whenever the callee carries an explicit top-level
--   signature (the signature is published into the sealed signature
--   environment up front, so the caller typechecks concurrently with
--   the callee's right-hand side).
--
-- 'verifyBoot' checks legacy @.hs-boot@ files as redundant assertions:
-- every boot signature must match the implementation, or the unit
-- fails loudly.
module DeclSccGraph
  ( typeSccGraph
  , valueGraphFull
  , valueGraphCut
  , sccsOf
  , declSccLabelOf
  , sccCallGraph
  , sccMembersByKey
  , sccLayers
  , condensationDepth
  , typecheckDepth
  , spliceCone
  , ordNub
  , occIndexOf
  , BootMismatch (..)
  , verifyBoot
  ) where

import Data.Graph (SCC (..), stronglyConnComp)
import Data.List (intercalate, sort)

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set

import SurfaceSyntax
import UnitSymbolResolver

-- ------------------------------------------------------------ Wave 1: types

-- Note [B3 DeclSCC Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~
-- Every graph, symbol, and cutoff scan in this slice is O(N log N) or
-- better; the B3 pass removed the last quadratic leftovers:
--
-- * occurrence fallback resolution ('resolveTypeRefIx') consults a
--   single prebuilt occurrence index ('occIndexOf') instead of
--   scanning 'Map.keys' per reference;
-- * dependency-list dedup is order-preserving single-pass
--   ('ordNub': one 'Set' threaded through the list) or sorted-set
--   construction ('Set.toAscList . Set.fromList'), never 'nub';
-- * membership tests thread strict 'Set's ('Set.member' /
--   'Set.notMember'), never list 'elem' over a growing worklist;
-- * topological layering ('sccLayers', 'DeclSccWaveScheduler.kahn')
--   is one indegree-driven Kahn pass over 'Map'/'Set' structures
--   (each edge decrements exactly one counter), never a per-level
--   rescan of the remaining nodes;
-- * cone collection ('spliceCone') pushes dependencies onto the
--   worklist front (O(out-degree)); appending to the worklist tail
--   would re-traverse the whole queue per node;
-- * archive frames elsewhere in the slice ('PkgCasBundle.takeLines'
--   \/ 'parseOneFrame') parse in one cursor pass over the shared
--   input tail and pack each payload into a strict 'ByteString',
--   never re-splitting and rejoining the whole remainder per frame.
-- Outputs are bit-identical to the naive passes: sorted orders stay
-- sorted, first-occurrence orders stay first-occurrence, and every
-- error diagnostic keeps its exact text.

-- | Order-preserving single-pass dedup: the first occurrence wins,
-- exactly like 'nub', in O(N log N). See Note [B3 DeclSCC Perf].
ordNub :: Ord a => [a] -> [a]
ordNub = go Set.empty
  where
    go _seen [] = []
    go seen (x : xs)
      | x `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- | Occurrence-name index over a declaration map: each occurrence
-- maps to every qualified name carrying it. Built once per graph
-- pass, consulted per reference. See Note [B3 DeclSCC Perf].
occIndexOf :: Map QName a -> Map Name [QName]
occIndexOf = Map.foldlWithKey' step Map.empty
  where
    step acc q _ = Map.insertWith (++) (snd q) [q] acc

-- | Index-driven resolver for one surface type constructor occurring
-- in 'ModName' to a unit type 'QName' ('Nothing' for primitives and
-- parameters).
resolveTypeRefIx :: Map Name [QName] -> ResolvedUnit -> ModName -> [Name] -> Name -> Maybe QName
resolveTypeRefIx occIx ru mo params n =
  let (mq, occ) = splitQualLocal n
  in case mq of
    Just q
      | Map.member (q, occ) (ruTypes ru) -> Just (q, occ)
      | otherwise -> Nothing
    Nothing
      | occ `elem` ["Int", "Bool", "Char"] -> Nothing
      | occ `elem` params -> Nothing
      | Map.member (mo, occ) (ruTypes ru) -> Just (mo, occ)
      | otherwise -> case Map.findWithDefault [] occ occIx of
          [q] -> Just q
          _ -> Nothing

-- | Type references of one type declaration (constructor argument
-- types plus synonym bodies). First-occurrence order is preserved by
-- 'ordNub'. The occurrence index is built once per graph pass, not
-- once per reference. See Note [B3 DeclSCC Perf].
typeDeclRefsIx :: Map Name [QName] -> ResolvedUnit -> QName -> [QName]
typeDeclRefsIx occIx ru q = case Map.lookup q (ruTypes ru) of
  Nothing -> []
  Just rt ->
    let argTys = concatMap snd (rtCons rt)
        synTys = case rtKind rt of
          TkSynonym (Just t) -> [t]
          _ -> []
    in ordNub (concatMap (tyRefs (rtParams rt)) (argTys ++ synTys))
  where
    tyRefs params t = case t of
      TVar _ -> []
      TCon n -> maybe [] (: []) (resolveTypeRefIx occIx ru (fst q) params n)
      TApp a b -> tyRefs params a ++ tyRefs params b
      TFun a b -> tyRefs params a ++ tyRefs params b
      TList a -> tyRefs params a
      TForall vs b -> tyRefs (vs ++ params) b

-- | Wave-1 graph: every declared type maps to the types it mentions.
-- Unknown type constructors fail loudly (they are 'ResError'-shaped
-- 'String's so 'WorkStealingDriver' can report them uniformly).
-- The occurrence index is built once for the whole graph.
-- See Note [B3 DeclSCC Perf].
typeSccGraph :: ResolvedUnit -> Either String (Map QName [QName])
typeSccGraph ru =
  let keys = Map.keys (ruTypes ru)
      occIx = occIndexOf (ruTypes ru)
      known q = Map.member q (ruTypes ru)
      edge q =
        let refs = typeDeclRefsIx occIx ru q
            bad = filter (not . known) refs
        in if null bad
          then Right (q, refs)
          else Left ("unknown type(s) " ++ show bad ++ " in declaration of " ++ show q)
  in Map.fromList <$> mapM edge keys

-- ------------------------------------------------------------ Wave 2: values

-- | The full value dependency DAG: every reference, signatures
-- ignored. Needed for unfolding\/inlining ('H_sem' summaries join at
-- @Core2Core@ time) and for transitive splice cones.
valueGraphFull :: ResolvedUnit -> Map QName [QName]
valueGraphFull ru =
  Map.map (\rv -> Set.toAscList (Set.fromList (rvRefs rv ++ spliceDeps rv))) (ruValues ru)
  where
    spliceDeps rv = case rvSpliceTarget rv of
      Nothing -> []
      Just tq -> [tq]

-- Note [Tri-cluster cut points]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Cut-point sharding generalizes from pairs to N-way value cycles: when
-- every member of a declaration cycle carries an explicit top-level
-- signature, the cut graph holds N singletons (each checks concurrently
-- against the sealed signature environment) while the full graph retains
-- the single N-member SCC, so 'H_sem' still hashes the whole mutual group
-- once. An unsigned N-cycle stays whole in BOTH graphs: splitting it
-- would feed inference fragments that only solve together, so the group
-- typechecks as one wave on exactly one worker. The
-- 'DeclSccFrontendCheck' tri-cluster legs pin the N=3 instance (3 cut
-- SCCs versus 1 full SCC signed; 1 versus 1 unsigned).
--
-- | The typecheck cut-point graph: edges into explicitly-signed
-- callees are dropped, because the caller's checking only needs the
-- already-sealed signature, never the callee's right-hand side.
-- Splice edges survive the cut: @$(s)@ needs @s@'s evaluated code (a
-- staging dependency), never just its type.
-- See Note [Tri-cluster cut points].
valueGraphCut :: ResolvedUnit -> Map QName [QName]
valueGraphCut ru =
  let full = valueGraphFull ru
      signed = Set.fromList [ q | (q, rv) <- Map.toList (ruValues ru)
                                , hasSig rv ]
      spliceTarget q = case Map.lookup q (ruValues ru) of
        Just rv -> rvSpliceTarget rv
        Nothing -> Nothing
  in Map.mapWithKey
      (\q deps -> filter (\d -> Set.notMember d signed || spliceTarget q == Just d) deps)
      full
  where
    -- See Note [B3 DeclSCC Perf]: the splice-target test is one
    -- 'Map.lookup' per caller, not a list 'elem' over a rebuilt list.
    hasSig rv = case rvSig rv of
      Just _ -> True
      Nothing -> False

-- | Deterministic SCC label: sorted occurrence names joined with
-- @+@. Occurrence-only by construction, so file splits and declaration
-- order never leak into the label.
-- See Note [Granular Decl-SCC Cutoff] in 'DeclSccGranularCutoff'. This
-- is the bare analysis label; the lowering work key
-- ('DeclSccToMstg.sccKeyOf') adds the @scc:@ prefix carried by cached
-- store entries.
declSccLabelOf :: [QName] -> String
declSccLabelOf scc = intercalate "+" (sort (map qnameOcc scc))

-- | SCC condensation call graph over SCC labels: each label maps to the
-- sorted labels of the SCCs it directly depends on (self-edges dropped,
-- unknown targets dropped). The granular cutoff planner
-- ('DeclSccGranularCutoff.planGranularCutoff') consumes exactly this
-- graph, so per-declaration ABI invalidation stays file-split
-- invariant end to end.
sccCallGraph :: Map QName [QName] -> Map String [String]
sccCallGraph graph =
  Map.fromList [(declSccLabelOf members, depsOf members) | members <- sccs]
  where
    -- See Note [B3 DeclSCC Perf]: one SCC pass feeds both the label
    -- keys and the member index; the label per member list is
    -- computed once, not once per dependency edge.
    sccs = sccsOf graph
    sccOf = Map.fromList [(v, declSccLabelOf scc) | scc <- sccs, v <- scc]
    depsOf members =
      let self = declSccLabelOf members
      in Set.toAscList (Set.fromList
           [depKey | v <- members, d <- Map.findWithDefault [] v graph
                   , Just depKey <- [Map.lookup d sccOf], depKey /= self])

-- | Index full-graph value SCCs by their deterministic label.
sccMembersByKey :: Map QName [QName] -> Map String [QName]
sccMembersByKey graph =
  Map.fromList [(declSccLabelOf members, members) | members <- sccsOf graph]

-- | Minimal Tarjan SCCs of a dependency graph. Singletons and cycles
-- alike; each member list is sorted for determinism.
sccsOf :: Map QName [QName] -> [[QName]]
sccsOf graph =
  [ sort members
  | scc <- stronglyConnComp nodes
  , let members = case scc of
          AcyclicSCC v -> [v]
          CyclicSCC vs -> vs
  ]
  where
    nodes = [(v, v, deps) | (v, deps) <- Map.toList graph]

-- | Kahn layering of the SCC condensation DAG: layer @0@ holds the
-- SCCs with no dependencies; every later layer depends only on
-- earlier ones. The layering is iterative (no lazy knot), so it
-- cannot blackhole on deep graphs. One indegree-driven pass: each
-- condensation edge decrements exactly one counter, and the ready
-- set keeps layers sorted. See Note [B3 DeclSCC Perf].
sccLayers :: Map QName [QName] -> [[[QName]]]
sccLayers graph = go initialReady indeg0 (Set.fromList idxs)
  where
    sccs = sccsOf graph
    idxs = [0 .. length sccs - 1]
    sccArr = Map.fromList (zip [0 :: Int ..] sccs)
    sccOf = Map.fromList [(v, i) | (i, vs) <- zip [0 :: Int ..] sccs, v <- vs]
    atScc :: QName -> Int
    atScc q = Map.findWithDefault 0 q sccOf
    depSet :: Int -> Set Int
    depSet i = Set.fromList
      [ atScc d
      | v <- Map.findWithDefault [] i sccArr
      , d <- Map.findWithDefault [] v graph
      , Map.member d sccOf
      , atScc d /= i
      ]
    dependents :: Map Int (Set Int)
    dependents = Map.fromListWith Set.union
      [(d, Set.singleton i) | i <- idxs, d <- Set.toList (depSet i)]
    indeg0 :: Map Int Int
    indeg0 = Map.fromList [(i, Set.size (depSet i)) | i <- idxs]
    initialReady = Set.fromList [i | (i, 0) <- Map.toList indeg0]
    atSccMembers :: Int -> [QName]
    atSccMembers i = Map.findWithDefault [] i sccArr
    go :: Set Int -> Map Int Int -> Set Int -> [[[QName]]]
    go ready indeg left
      | Set.null ready =
          -- Total fallback: the SCC condensation is acyclic by
          -- construction ('sccsOf' over 'stronglyConnComp'), so a
          -- non-empty leftover here is unreachable on real inputs.
          -- Emitting it as one final sorted layer (instead of failing)
          -- keeps the function total without dropping a node.
          -- See Note [B3 DeclSCC Perf].
          if Set.null left then []
          else [map atSccMembers (Set.toAscList left)]
      | otherwise =
          let level = Set.toAscList ready
              left' = deleteEach left level
              (newReady, indeg') = releaseEach (Set.empty, indeg) level
          in map atSccMembers level : go newReady indeg' left'
    release :: (Set Int, Map Int Int) -> Int -> (Set Int, Map Int Int)
    release acc u = releaseDeps acc
      (Set.toList (Map.findWithDefault Set.empty u dependents))
    -- Total explicit strict recursion over one Kahn wave, replacing
    -- the old strict left folds one site at a time: each step is
    -- forced with 'seq' before recursing, so a deep graph seals the
    -- same indegree map with no piled thunks. See Note [B3 DeclSCC
    -- Perf].
    deleteEach :: Set Int -> [Int] -> Set Int
    deleteEach seen [] = seen
    deleteEach seen (x : xs) =
      let seenNext = Set.delete x seen
      in seenNext `seq` deleteEach seenNext xs
    releaseEach :: (Set Int, Map Int Int) -> [Int] -> (Set Int, Map Int Int)
    releaseEach acc [] = acc
    releaseEach acc (u : us) =
      let accNext = release acc u
      in accNext `seq` releaseEach accNext us
    releaseDeps :: (Set Int, Map Int Int) -> [Int] -> (Set Int, Map Int Int)
    releaseDeps acc [] = acc
    releaseDeps acc (m : ms) =
      let accNext = releaseOne acc m
      in accNext `seq` releaseDeps accNext ms
    releaseOne :: (Set Int, Map Int Int) -> Int -> (Set Int, Map Int Int)
    releaseOne (rq, im) m =
      let c = Map.findWithDefault 0 m im - 1
          im' = Map.insert m c im
      in if c == 0 then (Set.insert m rq, im') else (rq, im')

-- | Longest path (in SCCs) through the condensation DAG of a
-- dependency graph. A chain of @n@ singletons has depth @n@; @n@
-- mutually independent singletons have depth @1@.
condensationDepth :: Map QName [QName] -> Int
condensationDepth graph = length (sccLayers graph)

-- | Typecheck depth over the __cut__ graph: with an explicit signature
-- on every binding the depth is @1@ (everything checks concurrently);
-- with no signatures it is the full inference-chain depth.
typecheckDepth :: ResolvedUnit -> Int
typecheckDepth = condensationDepth . valueGraphCut

-- | Transitive value cone of a splice target over the __full__ graph:
-- the minimal set of 'DeclSCC's the splice fences on (never the whole
-- module or unit). Includes the target itself.
spliceCone :: ResolvedUnit -> QName -> Set QName
spliceCone ru target = go Set.empty [target]
  where
    graph = valueGraphFull ru
    go seen [] = seen
    go seen (q : qs)
      | q `Set.member` seen = go seen qs
      -- See Note [B3 DeclSCC Perf]: dependencies push onto the
      -- worklist front (O(out-degree)); appending to the tail would
      -- re-traverse the whole queue per node. The collected set is
      -- identical either way.
      | otherwise = go (Set.insert q seen) (Map.findWithDefault [] q graph ++ qs)

-- ------------------------------------------------------------ .hs-boot verifier

-- | One legacy @.hs-boot@ incompatibility. Boot files are redundant
-- compatibility assertions: any mismatch refuses the unit loudly.
data BootMismatch = BootMismatch
  { bmMod :: ModName
  , bmMsg :: String
  } deriving (Eq, Show)

-- | Check every boot declaration against the implementation: abstract
-- @data@ names must exist as @data@\/@newtype@, and boot signatures
-- must be byte-identical (after canonical pretty-printing) to the
-- implementation signatures. Missing implementation signatures fail:
-- a boot assertion about an unsigned binding proves nothing.
verifyBoot :: ResolvedUnit -> ModName -> [BootDecl] -> Either [BootMismatch] ()
verifyBoot ru mo boots =
  case concatMap check boots of
    [] -> Right ()
    es -> Left es
  where
    mism s = [BootMismatch mo s]
    check (BData t) = case Map.lookup (mo, t) (ruTypes ru) of
      Just rt -> case rtKind rt of
        TkSynonym _ -> mism ("boot `data " ++ t ++ "` is a type synonym in " ++ mo)
        _ -> []
      Nothing -> mism ("boot `data " ++ t ++ "` has no implementation in " ++ mo)
    check (BNewtype t) = case Map.lookup (mo, t) (ruTypes ru) of
      Just rt -> case rtKind rt of
        TkNewtype -> []
        _ -> mism ("boot `newtype " ++ t ++ "` is not a newtype in " ++ mo)
      Nothing -> mism ("boot `newtype " ++ t ++ "` has no implementation in " ++ mo)
    check (BTypeSyn t) = case Map.lookup (mo, t) (ruTypes ru) of
      Just rt -> case rtKind rt of
        TkSynonym _ -> []
        _ -> mism ("boot synonym `" ++ t ++ "` is not a synonym in " ++ mo)
      Nothing -> mism ("boot synonym `" ++ t ++ "` has no implementation in " ++ mo)
    check (BSig v t) = case Map.lookup (mo, v) (ruValues ru) of
      Nothing -> mism ("boot signature `" ++ v ++ "` has no implementation in " ++ mo)
      Just rv -> case rvSig rv of
        Nothing -> mism ("boot signature `" ++ v ++ "` has no matching"
          ++ " implementation signature in " ++ mo ++ " (unsigned binding)")
        Just impl
          | ppTy impl == ppTy t -> []
          | otherwise -> mism ("boot signature mismatch for `" ++ v ++ "` in " ++ mo
              ++ ": boot says `" ++ ppTy t ++ "`, implementation says `" ++ ppTy impl ++ "`")

-- | Canonical pretty-printing for signature comparison (whitespace-
-- and parenthesis-insensitive by construction: 'parseTy' never retains
-- either).
ppTy :: Ty -> String
ppTy t = case t of
  TVar v -> v
  TCon c -> c
  TApp a b -> ppTy a ++ " " ++ ppAtom b
  TFun a b -> ppAtom a ++ " -> " ++ ppTy b
  TList a -> "[" ++ ppTy a ++ "]"
  TForall vs b -> "forall " ++ unwords vs ++ ". " ++ ppTy b
  where
    ppAtom x@(TFun _ _) = "(" ++ ppTy x ++ ")"
    ppAtom x@(TForall _ _) = "(" ++ ppTy x ++ ")"
    ppAtom x = ppTy x
