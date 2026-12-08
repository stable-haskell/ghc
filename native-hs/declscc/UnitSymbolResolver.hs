{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Surface module dissolution into a unit-wide global symbol table.
--
-- 'resolveUnit' consumes every 'Module' of a unit at once and dissolves
-- file boundaries:
--
-- * all top-level declarations keep their identity as qualified
--   'QName's (@(Module, OccName)@); nothing is keyed by file,
-- * @module\/import\/export@ environments are computed unit-wide, so a
--   use of @Odd.oddN@ inside @Even.hs@ resolves exactly like a use in
--   the same file — cyclic imports need no @.hs-boot@ indirection,
-- * every free variable of every right-hand side is classified as a
--   local, a value reference, a constructor, or a splice target, and
--   structured 'ResError's are reported for ambiguity,
--   unexported-symbol, and unknown-identifier cases,
-- * type\/class\/instance headers are collected for the Wave-1
--   'DeclSccGraph' header graph, and instance coherence (duplicate\/
--   overlapping detection, orphan recording) is sealed here.
--
-- Naming rules enforced (mirroring Haskell's lexical classes, loudly):
-- value\/method names start lowercase, type\/class\/constructor names
-- start uppercase. The wired-in constructors @True@, @False@, @[]@ and
-- @:@ and the primitive types @Int@, @Bool@, @Char@ live in every
-- scope; user declarations may not shadow them.
module UnitSymbolResolver
  ( QName
  , RPat (..)
  , RExpr (..)
  , ResVal (..)
  , ResType (..)
  , TypeKind (..)
  , ResClass (..)
  , ResInst (..)
  , ResolvedUnit (..)
  , ResError (..)
  , resolveUnit
  , qnameMod
  , qnameOcc
  , splitQualLocal
  , instMethodName
  , IndefUnitDesc (..)
  , mkIndefUnit
  , instKeyOf
  , parseInstKey
  , verifyInstKey
  , verifyInstKeys
  ) where

import Data.Graph (SCC (..), stronglyConnComp)
import Data.List (sortOn)

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as Set

import SurfaceSyntax

-- | Unit-wide qualified name: @(defining Module, occurrence Name)@.
type QName = (ModName, Name)

qnameMod :: QName -> ModName
qnameMod = fst

qnameOcc :: QName -> Name
qnameOcc = snd

-- | Resolved patterns: constructors are verified global constructor
-- names (unqualified; constructors are unit-unique by construction).
data RPat
  = RPVar Name
  | RPWild
  | RPLit Integer
  | RPBool Bool
  | RPCon Name [RPat]
  | RPAs Name RPat
  deriving (Eq, Show)

-- | Resolved expressions. 'RVar' is a value reference, 'RCon' a
-- verified constructor, 'RLocal' a lambda\/let\/case\/clause binder,
-- and 'RSplice' a Template Haskell splice target (fenced by
-- 'DeclSccGraph.spliceCone').
data RExpr
  = RVar QName
  | RLocal Name
  | RCon Name
  | RLit Lit
  | RApp RExpr RExpr
  | RInfix Name RExpr RExpr
  | RLam [Name] RExpr
  | RLet [(Name, RExpr)] RExpr
  | RCase RExpr [(RPat, RExpr)]
  | RIf RExpr RExpr RExpr
  | RSplice QName
  deriving (Eq, Show)

-- | One resolved top-level value binding.
data ResVal = ResVal
  { rvMod :: ModName
  , rvName :: Name
  , rvSig :: Maybe Ty
  , rvSigTypeRefs :: [QName]
  , rvBody :: RExpr
  , rvRefs :: [QName]
  , rvSpliceTarget :: Maybe QName
  } deriving (Show)

-- | Data \/ newtype \/ synonym declarations.
data TypeKind = TkData | TkNewtype | TkSynonym (Maybe Ty)
  deriving (Show)

data ResType = ResType
  { rtMod :: ModName
  , rtName :: Name
  , rtParams :: [Name]
  , rtCons :: [(Name, [Ty])]
  , rtKind :: TypeKind
  } deriving (Show)

-- | Class declaration with method signatures.
data ResClass = ResClass
  { rcMod :: ModName
  , rcName :: Name
  , rcParams :: [Name]
  , rcMethods :: [(Name, Ty)]
  } deriving (Show)

-- | Instance declaration with resolved method bodies.
data ResInst = ResInst
  { riMod :: ModName
  , riClass :: Name
  , riHead :: Ty
  , riMethods :: [(Name, RExpr)]
  } deriving (Show)

-- | The dissolved unit: every declaration addressable by 'QName',
-- nothing keyed by file.
data ResolvedUnit = ResolvedUnit
  { ruModules :: [ModName]
  , ruValues :: Map QName ResVal
  , ruTypes :: Map QName ResType
  , ruCons :: Map Name QName
  , ruClasses :: Map QName ResClass
  , ruInstances :: [ResInst]
  , ruOrphanInstances :: [ResInst]
  , ruMethods :: Map QName (QName, Ty)
  } deriving (Show)

-- | A structured resolution failure.
data ResError = ResError
  { reMod :: ModName
  , reMsg :: String
  } deriving (Eq, Show)

-- ------------------------------------------------------------ wired-in names

-- | Wired-in constructors: @(constructor, defining type)@.
-- Primitive type names (@Int@, @Bool@, @Char@) are recognized inline
-- by 'resolveTyRefs' and need no table.
wiredCons :: [(Name, QName)]
wiredCons =
  [ ("True", ("*prim*", "Bool"))
  , ("False", ("*prim*", "Bool"))
  , ("[]", ("*prim*", "List"))
  , (":", ("*prim*", "List"))
  ]

-- ------------------------------------------------------------ resolution

-- | Everything one module exports, split by namespace. All entries
-- are defining 'QName's (never the re-exporter), so @module Other@
-- re-exports resolve to the original binding.
data Exports = Exports
  { exVals :: Set QName
  , exTypes :: Set QName
  , exClasses :: Set QName
  , exCons :: Map QName (Set Name)
  } deriving (Show)

emptyExports :: Exports
emptyExports = Exports Set.empty Set.empty Set.empty Map.empty

-- | Scope entries for one occurrence name.
data Entry = EntVal QName | EntCon Name | EntType QName | EntClass QName
  deriving (Eq, Show)

data Scope = Scope
  { scUnqual :: Map Name [Entry]
  , scQual :: Map (ModName, Name) [Entry]
  } deriving (Show)

emptyScope :: Scope
emptyScope = Scope Map.empty Map.empty

addUnqual :: Name -> Entry -> Scope -> Scope
addUnqual n e sc = sc { scUnqual = Map.insertWith (++) n [e] (scUnqual sc) }

addQual :: ModName -> Name -> Entry -> Scope -> Scope
addQual q n e sc = sc { scQual = Map.insertWith (++) (q, n) [e] (scQual sc) }

-- | Method table: method occurrence name -> (class 'QName', signature).
-- Method names must be unit-unique (mirrors the no-duplicate-method
-- rule inside one Haskell class, lifted unit-wide so unqualified
-- method resolution stays total).
type MethodTable = Map Name (QName, Ty)

-- | Raw instance index: class name -> [(head constructor, module)].
type InstanceIndex = Map Name [(String, ModName)]

-- Note [B3 DeclSCC Resolver Perf]
-- Unit-wide resolution used to scan lists quadratically: 'nub' over
-- method, module, value, type, and signature names (O(N^2) per
-- unit); per-element 'elem' \/ 'notElem' \/ 'any' probes of export,
-- binder, class, and constructor tables inside tight loops
-- (O(imports x exports), O(bindings x binders)); quadratic '(++)'
-- spine appends in the 'RExpr' free-variable universes (O(depth^2)
-- per body); an O(N^2) clause-grouping pass ('mergeVals' with
-- 'partitionSame'); and pairwise instance-overlap enumeration over
-- the whole instance list. The replacements below are single-pass
-- and order-preserving, so every success value and every 'ResError'
-- string is byte-identical:
--
-- * 'ordNub' \/ 'dupsByCount': 'Set' \/ 'Map' counting with
--   first-occurrence order (exactly 'nub' order, O(N log N));
-- * export, binder, signature, and class tables are 'Set's built
--   once per module instead of per-probe list scans;
-- * 'universe' traversals are difference lists (O(1) per spine
--   level, same left-to-right order), deduplicated with
--   'Set.toAscList' (exactly 'sort' . 'nub');
-- * 'mergeVals' groups clauses through one strict 'Map' pass keyed
--   by binding name with first-occurrence indexes (same order,
--   same concatenated clause lists);
-- * 'checkInstanceOverlap' groups by (class, head constructor) and
--   sorts the emitted index pairs, reproducing the pairwise order
--   exactly while each group stays local;
-- * scope binders are 'Set's (membership is all the resolver ever
--   tests), and explicit strict recursion replaces lazy 'foldl' in
--   scope construction.
-- Membership tests over grammar- or policy-bounded spellings (the
-- primitive-type names, import-spec constructor lists) stay
-- list-based: those lists are bounded by the language, not the
-- input. See Note [B3 DeclSCC Resolver Perf] at 'ordNub',
-- 'collectMethods', 'checkDupModules', 'ownValNames',
-- 'moduleExportsWith', 'buildScopes', 'groupDecls',
-- 'resolveOneInst', 'checkInstanceOverlap', 'checkUnknownClasses',
-- 'isOrphan', and 'resolveExprBody'.

-- | Order-preserving deduplication: exactly 'nub' order
-- (first occurrence wins) in O(N log N).
-- See Note [B3 DeclSCC Resolver Perf].
ordNub :: Ord a => [a] -> [a]
ordNub = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | x `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- | Elements occurring more than once, in first-occurrence order:
-- exactly @[x | x <- nub xs, length (filter (== x) xs) > 1]@ in
-- O(N log N). Error strings showing duplicates keep byte-identical
-- order. See Note [B3 DeclSCC Resolver Perf].
dupsByCount :: Ord a => [a] -> [a]
dupsByCount xs =
  ordNub [ x | x <- xs, Map.findWithDefault 0 x counts > (1 :: Int) ]
  where
    counts = Map.fromListWith (+) [(x, 1 :: Int) | x <- xs]

resolveUnit :: [Module] -> Either [ResError] ResolvedUnit
resolveUnit mods = do
  checkDupModules
  conMap <- collectCons
  methodTable <- collectMethods unitClassMap
  -- See Note [B3 DeclSCC Resolver Perf]: unit-wide indexes built
  -- once so per-declaration probes are O(log N).
  let instIndex = collectInstIndex
  exportMaps <- collectExports unitTypeMap unitClassMap
  scopes <- buildScopes exportMaps methodTable
  _ <- checkRawInstClasses unitClassMap
  vals <- resolveValues scopes conMap methodTable instIndex
  insts <- resolveInstances scopes conMap unitClassMap methodTable instIndex
  let synth = synthInstVals insts
      allVals = Map.union vals synth
  _ <- checkDangling allVals unitTypeMap
  let dups = checkInstanceOverlap insts
  case dups ++ checkUnknownClasses unitClassMap insts of
    [] -> Right ResolvedUnit
      { ruModules = map modName mods
      , ruValues = allVals
      , ruTypes = unitTypeMap
      , ruCons = conMap
      , ruClasses = unitClassMap
      , ruInstances = insts
      , ruOrphanInstances = filter (isOrphan typeDefMods classDefMods) insts
      , ruMethods = methodTableQ unitClassMap
      }
    errs -> Left errs
  where
    -- All class methods keyed by method 'QName'.
    methodTableQ :: Map QName ResClass -> Map QName (QName, Ty)
    methodTableQ cmap = Map.fromList
      [ ((rcMod rc, m), ((rcMod rc, rcName rc), t))
      | ((_, _), rc) <- Map.toList cmap
      , (m, t) <- rcMethods rc
      ]

    -- Method occurrence names must be unit-unique.
    -- See Note [B3 DeclSCC Resolver Perf]: duplicates counted with
    -- one 'Map' pass instead of 'nub' plus per-name scans.
    collectMethods :: Map QName ResClass -> Either [ResError] MethodTable
    collectMethods cmap =
      let pairs = [ (m, ((rcMod rc, rcName rc), t))
                  | ((_, _), rc) <- Map.toList cmap, (m, t) <- rcMethods rc ]
          dups = dupsByCount (map fst pairs)
      in if null dups
        then Right (Map.fromList pairs)
        else Left [ResError "" ("duplicate method names across classes: " ++ show dups)]

    -- Unit-wide indexes built once so per-declaration probes are
    -- O(log N). See Note [B3 DeclSCC Resolver Perf].
    unitTypeMap :: Map QName ResType
    unitTypeMap = collectTypes
    unitClassMap :: Map QName ResClass
    unitClassMap = collectClasses
    typeNamesByMod :: Map ModName (Set Name)
    typeNamesByMod = Map.fromList
      [ (modName m, Set.fromList (concatMap definedNames (modDecls m)))
      | m <- mods ]
      where
        definedNames (DData tn _ _) = [tn]
        definedNames (DNewtype tn _ _) = [tn]
        definedNames (DTypeSyn tn _ _) = [tn]
        definedNames (DClass cn _ _) = [cn]
        definedNames _ = []
    classDefMods :: Map Name (Set ModName)
    classDefMods = Map.fromListWith Set.union
      [(rcName rc, Set.singleton (rcMod rc)) | (_, rc) <- Map.toList unitClassMap]
    typeDefMods :: Map Name (Set ModName)
    typeDefMods = Map.fromListWith Set.union
      [(rtName rt, Set.singleton (rtMod rt)) | (_, rt) <- Map.toList unitTypeMap]
    methodsByClass :: Map Name [[(Name, Ty)]]
    methodsByClass = Map.fromListWith (++)
      [(c, [rcMethods rc]) | ((_, c), rc) <- Map.toList unitClassMap]

    -- Raw class\/head\/module index from declarations (no bodies needed).
    collectInstIndex :: InstanceIndex
    collectInstIndex = Map.fromListWith (++)
      [ (cls, [(tyHeadCon h, modName m)])
      | m <- mods, DInst cls h _ <- modDecls m ]

    -- Instances of unknown classes fail before method resolution can
    -- misattribute their methods.
    checkRawInstClasses :: Map QName ResClass -> Either [ResError] ()
    checkRawInstClasses cmap =
      let known = Set.fromList [ rcName rc | (_, rc) <- Map.toList cmap ]
          bad = [ (modName m, cls)
                | m <- mods, DInst cls _ _ <- modDecls m
                , cls `Set.notMember` known ]
      in if null bad then Right ()
        else Left [ ResError mo ("unknown class `" ++ c
          ++ "` in instance declaration") | (mo, c) <- bad ]

    -- Every 'RVar'\/'RSplice' target must be a resolved value, and
    -- every signature type reference must be a known type
    -- (signatures without bindings and dangling references fail here).
    checkDangling :: Map QName ResVal -> Map QName ResType -> Either [ResError] ()
    checkDangling vals types =
      let missing =
            [ (rv, tq)
            | (_, rv) <- Map.toList vals
            , tq <- rvRefs rv ++ maybe [] (: []) (rvSpliceTarget rv)
            , Map.notMember tq vals
            ]
          missingTypes =
            [ (rv, tq)
            | (_, rv) <- Map.toList vals
            , tq <- rvSigTypeRefs rv
            , Map.notMember tq types
            ]
      in if null missing && null missingTypes
        then Right ()
        else Left
          ([ ResError (rvMod rv)
            ("`" ++ rvMod rv ++ "." ++ rvName rv ++ "` refers to `" ++ show tq
              ++ "` which has no binding in the unit")
          | (rv, tq) <- missing ]
          ++
          [ ResError (rvMod rv)
            ("signature of `" ++ rvMod rv ++ "." ++ rvName rv
              ++ "` mentions unknown type `" ++ show tq ++ "`")
          | (rv, tq) <- missingTypes ])

    -- One synthetic value node per instance method implementation, so
    -- method references are ordinary graph edges and ordinary
    -- Hindley-Milner bindings.
    synthInstVals :: [ResInst] -> Map QName ResVal
    synthInstVals insts = Map.fromList
      [ ((riMod i, synthName i m), ResVal
          { rvMod = riMod i
          , rvName = synthName i m
          , rvSig = Nothing
          , rvSigTypeRefs = []
          , rvBody = b
          , rvRefs = Set.toAscList (Set.fromList [ q | RVar q <- universe b ])
          , rvSpliceTarget = case [ q | RSplice q <- universe b ] of
              [] -> Nothing
              (q : _) -> Just q
          })
      | i <- insts, (m, b) <- riMethods i
      ]
      where
        -- See Note [B3 DeclSCC Resolver Perf]: difference-list
        -- traversal, same left-to-right order as the old '(++)'
        -- version; 'Set.toAscList' is exactly 'sort' . 'nub'.
        universe b = go b []
          where
            go x acc = x : case x of
              RApp f a -> go f (go a acc)
              RInfix _ x2 y -> go x2 (go y acc)
              RLam _ x2 -> go x2 acc
              RLet bs x2 -> foldr (\(_, rhs) rest -> go rhs rest) (go x2 acc) bs
              RCase s as -> go s (foldr (\(_, rhs) rest -> go rhs rest) acc as)
              RIf c t f2 -> go c (go t (go f2 acc))
              _ -> acc

    synthName :: ResInst -> Name -> Name
    synthName i m = instMethodName (riClass i) (tyHeadCon (riHead i)) m

    modByName :: Map ModName Module
    modByName = Map.fromList [(modName m, m) | m <- mods]

    -- See Note [B3 DeclSCC Resolver Perf]: one counting pass,
    -- first-occurrence order preserved for the error string.
    checkDupModules =
      let allNames = map modName mods
          dups = dupsByCount allNames
      in if null dups then Right ()
        else Left [ResError "" ("duplicate modules: " ++ show dups)]

    -- Every constructor in the unit, wired-in plus declared.
    -- Constructors must be unit-unique (mirrors the no-duplicate-
    -- constructor rule inside one Haskell module, lifted unit-wide so
    -- unqualified constructor resolution stays total).
    collectCons :: Either [ResError] (Map Name QName)
    collectCons =
      let declared =
            [ (c, (modName m, t))
            | m <- mods
            , d <- modDecls m
            , (t, cs) <- typeConsOf d
            , ConDecl c _ <- cs
            ]
          base = Map.fromList [(c, q) | (c, q) <- wiredCons]
      in combineAll (Right base) declared
      where
        -- Total: explicit strict recursion over declarations (no bare 'foldl').
        combineAll !acc [] = acc
        combineAll !acc ((c, q) : rest) = combineAll (combine acc (c, q)) rest
        combine (Left es) _ = Left es
        combine (Right acc) (c, q) = insertOne acc (c, q)
        insertOne acc (c, q) =
          case Map.lookup c acc of
            Nothing -> Right (Map.insert c q acc)
            Just q2 -> Left [ResError (fst q)
              ("duplicate constructor `" ++ c ++ "` also defined in " ++ show q2)]

    typeConsOf :: Decl -> [(Name, [ConDecl])]
    typeConsOf (DData t _ cs) = [(t, cs)]
    typeConsOf (DNewtype t _ c) = [(t, [c])]
    typeConsOf _ = []

    collectTypes :: Map QName ResType
    collectTypes = Map.fromList
      [ ((modName m, t), ResType (modName m) t ps cs kind)
      | m <- mods
      , d <- modDecls m
      , (t, ps, cs, kind) <- typeInfoOf d
      ]
      where
        typeInfoOf (DData t ps cs) = [(t, ps, [(c, as) | ConDecl c as <- cs], TkData)]
        typeInfoOf (DNewtype t ps (ConDecl cn as)) =
          [(t, ps, [(cn, as)], TkNewtype)]
        typeInfoOf (DTypeSyn t ps ty) = [(t, ps, [], TkSynonym (Just ty))]
        typeInfoOf _ = []

    collectClasses :: Map QName ResClass
    collectClasses = Map.fromList
      [ ((modName m, c), ResClass (modName m) c ps ms)
      | m <- mods
      , DClass c ps ms <- modDecls m
      ]

    -- Every module's own value names (signatures are attached to
    -- bindings, never exported alone).
    -- See Note [B3 DeclSCC Resolver Perf]: 'ordNub' keeps 'nub'
    -- order in O(N log N).
    ownValNames :: Module -> [Name]
    ownValNames m = ordNub [ v | DVal v _ <- modDecls m ]

    -- Every module's own method names.
    ownMethodNames :: Module -> [Name]
    ownMethodNames m =
      ordNub [ method | DClass _ _ ms <- modDecls m, (method, _) <- ms ]

    -- Every module's own top-level names, before export filtering.
    ownNames :: Module -> ([Name], [Name], [Name], [(Name, [Name])])
    ownNames m =
      let vals = ownValNames m
          types = ordNub [ t | d <- modDecls m, t <- typeNamesOf d ]
          classes = ordNub [ c | DClass c _ _ <- modDecls m ]
          cons = ordNub [ (t, [ c | ConDecl c _ <- cs ]) | d <- modDecls m, (t, cs) <- typeConsOf d ]
      in (vals, types, classes, [(t, cs) | (t, cs) <- cons])
      where
        typeNamesOf (DData t _ _) = [t]
        typeNamesOf (DNewtype t _ _) = [t]
        typeNamesOf (DTypeSyn t _ _) = [t]
        typeNamesOf _ = []

    -- Apply the export list (or export-all) to a module's own names.
    -- Re-exports (@module Other@) union the already-computed exports of
    -- the re-exported module from the bottom-up 'exportCache'.
    moduleExportsWith :: Map ModName Exports -> Module -> Either [ResError] Exports
    -- See Note [B3 DeclSCC Resolver Perf]: name tables are
    -- 'Set's built once per module (not per-spec list scans) and
    -- the constructor table is a 'Map'; the missing-constructor
    -- filter keeps spec order, so errors are byte-identical.
    moduleExportsWith cache m =
      let (vals, types, classes, cons) = ownNames m
          valSet = Set.fromList vals
          typeSet = Set.fromList types
          classSet = Set.fromList classes
          sigSet = Set.fromList [v | DSig v _ <- modDecls m]
          consMap = Map.fromList cons
      in case modExports m of
        Nothing -> Right Exports
          { exVals = Set.fromList [(modName m, v) | v <- vals]
          , exTypes = Set.fromList [(modName m, t) | t <- types]
          , exClasses = Set.fromList [(modName m, c) | c <- classes]
          , exCons = Map.fromList [((modName m, t), Set.fromList cs) | (t, cs) <- cons]
          }
        Just specs -> applyAllSpecs valSet typeSet classSet consMap sigSet
          (Right emptyExports) specs
      where
        -- Total: explicit strict recursion over export specs (no bare 'foldl'').
        applyAllSpecs _ _ _ _ _ !acc [] = acc
        applyAllSpecs vts tts cts cms sgs !acc (spec : rest) =
          applyAllSpecs vts tts cts cms sgs (applySpec vts tts cts cms sgs acc spec) rest
        applySpec vals types classes cons sigs acc spec = do
          e <- acc
          let err s = Left [ResError (modName m) ("export list: " ++ s)]
          case spec of
            XVar v
              | v `Set.member` vals -> Right e { exVals = Set.insert (modName m, v) (exVals e) }
              | v `Set.member` types -> Right e { exTypes = Set.insert (modName m, v) (exTypes e) }
              | v `Set.member` classes -> Right e { exClasses = Set.insert (modName m, v) (exClasses e) }
              -- A signature without a binding still owns its export:
              -- 'groupDecls' refuses the dangling signature itself.
              | v `Set.member` sigs -> Right e { exVals = Set.insert (modName m, v) (exVals e) }
              | otherwise -> err ("`" ++ v ++ "` is not defined in " ++ modName m)
            XData t mcs
              | t `Set.member` types ->
                let allCs = fromMaybe [] (Map.lookup t cons)
                    allSet = Set.fromList allCs
                    tq = (modName m, t)
                in case mcs of
                  Nothing -> Right e
                    { exTypes = Set.insert tq (exTypes e)
                    , exCons = Map.insert tq (Set.fromList allCs) (exCons e)
                    }
                  Just cs ->
                    case filter (`Set.notMember` allSet) cs of
                      [] -> Right e
                        { exTypes = Set.insert tq (exTypes e)
                        , exCons = Map.insertWith Set.union tq (Set.fromList cs) (exCons e)
                        }
                      missing -> err ("constructor(s) " ++ show missing ++ " of `" ++ t
                        ++ "` are not defined in " ++ modName m)
              -- @Class(..)@ exports the class and all its methods.
              | t `Set.member` classes ->
                Right e { exClasses = Set.insert (modName m, t) (exClasses e) }
              | otherwise -> err ("type `" ++ t ++ "` is not defined in " ++ modName m)
            XMod other ->
              -- Re-exporting a module requires importing it first.
              if not (any ((== other) . impMod) (modImports m))
                then err ("re-exported module `" ++ other ++ "` is not imported by " ++ modName m)
                else case Map.lookup other cache of
                  Nothing -> err ("re-exported module `" ++ other ++ "` does not exist")
                  Just oe -> Right Exports
                    { exVals = Set.union (exVals e) (exVals oe)
                    , exTypes = Set.union (exTypes e) (exTypes oe)
                    , exClasses = Set.union (exClasses e) (exClasses oe)
                    , exCons = Map.unionWith Set.union (exCons e) (exCons oe)
                    }

    -- Bottom-up export cache over the re-export graph: every module is
    -- processed after the modules it re-exports, so the cache is an
    -- ordinary strict left fold. The previous lazily self-referential
    -- knot through 'Data.Map.Strict' blackholed ('<<loop>>') on any
    -- unit using @module Other@ re-exports, because 'fromList' forces
    -- value thunks whose evaluation re-enters the cache. Cyclic
    -- re-exports are refused loudly instead of hanging.
    exportCache :: Either [ResError] (Map ModName Exports)
    exportCache = go Map.empty (stronglyConnComp nodes)
      where
        nodes = [(m, modName m, xmodDeps m) | m <- mods]
        xmodDeps mo = case modExports mo of
          Just specs -> [other | XMod other <- specs]
          Nothing -> []
        go cache [] = Right cache
        go cache (scc : rest) = case scc of
          AcyclicSCC mo -> case moduleExportsWith cache mo of
            Left errs -> Left errs
            Right e -> go (Map.insert (modName mo) e cache) rest
          CyclicSCC mos -> Left [ResError (modOf mos)
            ("cyclic re-exports among: " ++ show (map modName mos))]
        modOf [] = ""
        modOf (mo : _) = modName mo

    collectExports :: Map QName ResType -> Map QName ResClass
                   -> Either [ResError] (Map ModName Exports)
    collectExports _ _ = exportCache

    -- Build one scope per module from its imports plus its own
    -- names. Every import target must be a unit module: dangling
    -- imports are refused loudly instead of resolving to empty
    -- environments. Class methods ride along with their class, both
    -- locally and through imports.
    buildScopes :: Map ModName Exports -> MethodTable -> Either [ResError] (Map ModName Scope)
    -- See Note [B3 DeclSCC Resolver Perf]: the per-class
    -- method index is built once (sorted exactly like the old
    -- 'Map.toList' scan) and each import's entry list is built
    -- once, not once per import spec.
    buildScopes exports methods = do
      scopes <- mapM (buildScope exports) mods
      return (Map.fromList scopes)
      where
        classMethodIndex :: Map QName [Name]
        classMethodIndex =
          Map.map (sortOn id)
            (Map.fromListWith (++)
              [(cq, [m2]) | (m2, (cq, _)) <- Map.toList methods])
        buildScope exps m = do
          let own = ownScope m
          withImports <- applyAllImports exps m (Right own) (modImports m)
          return (modName m, withImports)
        -- Total: explicit strict recursion over imports (no bare 'foldl'').
        applyAllImports _ _ !acc [] = acc
        applyAllImports expsA mA !acc (imp : rest) =
          applyAllImports expsA mA (applyImport expsA mA acc imp) rest
        ownScope m =
          let (vals, _, _, _) = ownNames m
              meths = ownMethodNames m
              entries = [(v, EntVal (modName m, v)) | v <- vals]
                ++ [(mt, EntVal (modName m, mt)) | mt <- meths]
              s0 = addScopeEntries emptyScope entries
              s1 = addQualScopeEntries m s0 entries
          in s1
        -- Total: explicit strict recursion over scope entries (no bare 'foldl'').
        addScopeEntries !sc [] = sc
        addScopeEntries !sc ((v, e) : rest) = addScopeEntries (addUnqual v e sc) rest
        addQualScopeEntries _ !sc [] = sc
        addQualScopeEntries mo !sc ((v, e) : rest) =
          addQualScopeEntries mo (addQual (modName mo) v e sc) rest
        applyImport exps m acc imp = do
          sc <- acc
          target <- case Map.lookup (impMod imp) modByName of
            Nothing -> Left [ResError (modName m)
              ("imported module `" ++ impMod imp ++ "` is not part of the unit")]
            Just t -> Right t
          te <- case Map.lookup (impMod imp) exps of
            Nothing -> Left [ResError (modName m)
              ("exports of `" ++ impMod imp ++ "` unavailable")]
            Just e -> Right e
          _ <- Right target
          let qual = fromMaybe (impMod imp) (impAlias imp)
              teEntries = allEntries te
          -- Qualified entries always land, under both the real name and
          -- the alias (Haskell allows both @M.x@ and @A.x@).
          case selectedNames teEntries te imp of
            Left es -> Left es
            Right names ->
              -- Hiding only removes unqualified names: qualified
              -- access always sees the full export list.
              let qualNames = if impHiding imp then teEntries else names
                  scQ = addQEntries qual sc qualNames
                  scQA = if qual /= impMod imp
                    then addQEntries (impMod imp) scQ qualNames
                    else scQ
              -- Unqualified entries land only for non-qualified imports,
              -- minus hiding.
              in if impQualified imp
                then Right scQA
                else Right (addUEntries scQA names)
          where
            -- Total: explicit strict recursion over import entries
            -- (no bare 'foldl'').
            addQEntries _ !sc [] = sc
            addQEntries q !sc ((n, e) : rest) = addQEntries q (addQual q n e sc) rest
            addUEntries !sc [] = sc
            addUEntries !sc ((n, e) : rest) = addUEntries (addUnqual n e sc) rest
            selectedNames allE teM impS =
              case impSpecs impS of
                Nothing -> Right allE
                Just ss
                  | impHiding impS -> Right (filter (not . matchesAny ss) allE)
                  | otherwise -> concat <$> mapM (matchSpec allE teM) ss
            allEntries teA =
              [ (v, EntVal q) | q@(_, v) <- Set.toList (exVals teA) ] ++
              [ (c, EntCon c)
              | (_, cs) <- Map.toList (exCons teA), c <- Set.toList cs ] ++
              [ (t, EntType q) | q@(_, t) <- Set.toList (exTypes teA) ] ++
              [ (c, EntClass q) | q@(_, c) <- Set.toList (exClasses teA) ] ++
              -- Importing a class brings its methods into scope, exactly
              -- like the class itself (under their defining module).
              [ (mth, EntVal (qm, mth))
              | qc@(_, c) <- Set.toList (exClasses teA)
              , let qm = fst qc
              , mth <- classMethodsOf qm c ]
            -- See Note [B3 DeclSCC Resolver Perf]: indexed
            -- once per unit (same ascending order as the old scan).
            classMethodsOf qm c =
              Map.findWithDefault [] (qm, c) classMethodIndex
            matchesAny ss (n, _) = any (specMatches n) ss
              where
                specMatches nm (IVar v) = nm == v
                specMatches nm (IData t Nothing) = nm == t
                specMatches nm (IData t (Just cs)) = nm == t || nm `elem` cs
            -- Selecting a name the target does not export is a loud
            -- unexported-symbol error (no silent empty scope).
            -- See Note [B3 DeclSCC Resolver Perf]: the entry
            -- list is built once per import and shared; the 'IVar'
            -- probe is a single filter pass.
            matchSpec allE teM spec =
              let unexp n = Left [ResError (modName m)
                    ("import of `" ++ impMod imp ++ "`: `" ++ n
                      ++ "` is not exported (unexported symbol)")]
              in case spec of
                IVar v -> case filter ((== v) . fst) allE of
                  [] -> unexp v
                  found -> Right found
                IData t mcs ->
                  let tyQs = [ q | q@(_, o) <- Set.toList (exTypes teM), o == t ]
                      clsQs = [ q | q@(_, o) <- Set.toList (exClasses teM), o == t ]
                  in case (tyQs, clsQs) of
                    ([tq], _) ->
                      let exportedCs = Set.toList
                            (fromMaybe Set.empty (Map.lookup tq (exCons teM)))
                          exportedSet = Set.fromList exportedCs
                          wantCs = fromMaybe exportedCs mcs
                      in case filter (`Set.notMember` exportedSet) wantCs of
                        (c : _) -> unexp c
                        [] -> Right ((t, EntType tq)
                          : [(c, EntCon c) | c <- wantCs])
                    ([], [cq]) ->
                      let exportedMs = classMethodsOf (fst cq) t
                          exportedMSet = Set.fromList exportedMs
                          wantMs = fromMaybe exportedMs mcs
                      in case filter (`Set.notMember` exportedMSet) wantMs of
                        (c : _) -> unexp c
                        [] -> Right ((t, EntClass cq)
                          : [(c, EntVal (fst cq, c)) | c <- wantMs])
                    _ -> unexp t

    -- Resolve all value bindings of all modules.
    resolveValues :: Map ModName Scope -> Map Name QName -> MethodTable -> InstanceIndex
                  -> Either [ResError] (Map QName ResVal)
    resolveValues scopes conMap methodTable instIndex = do
      perMod <- mapM (resolveModuleVals scopes conMap) mods
      return (Map.unions perMod)
      where
        resolveModuleVals scs cons m = do
          let sc = mustFind (modName m) scs
          grouped <- groupDecls m
          vals <- mapM (resolveOne sc cons m) grouped
          return (Map.fromList [((modName m, v), rv) | (v, rv) <- vals])
        mustFind k mp = fromMaybe emptyScope (Map.lookup k mp)
        -- Merge every same-name 'DVal' in the module (clauses may be
        -- separated by signatures) and attach the optional signature.
        -- Signatures without a binding fail loudly; value names
        -- colliding with the module's own method names fail loudly.
        -- See Note [B3 DeclSCC Resolver Perf]: duplicate and
        -- dangling signatures are counted through one 'Map' pass;
        -- clause groups merge through one strict indexed pass
        -- (same first-occurrence order, same clause lists).
        groupDecls :: Module -> Either [ResError] [(Name, Maybe Ty, [([Pat], Expr)])]
        groupDecls mo =
          let sigs = [(v, t) | DSig v t <- modDecls mo]
              vals = [(v, cs) | DVal v cs <- modDecls mo] ++
                     [("$splice$" ++ s, [([], ESplice s)]) | DSplice s <- modDecls mo]
              valSet = Set.fromList (map fst vals)
              methSet = Set.fromList (ownMethodNames mo)
              sigMap = Map.fromList sigs
              dupSigs = dupsByCount (map fst sigs)
              danglingSigs = [ v | (v, _) <- sigs, v `Set.notMember` valSet ]
              collisions = [ v | v <- map fst vals
                           , v `Set.member` methSet && take 8 v /= "$splice$" ]
          in if not (null dupSigs)
            then Left [ResError (modName mo) ("duplicate signatures for " ++ show dupSigs)]
            else if not (null danglingSigs)
              then Left [ResError (modName mo)
                ("signatures without bindings: " ++ show danglingSigs)]
              else if not (null collisions)
                then Left [ResError (modName mo)
                  ("value bindings collide with methods: " ++ show collisions)]
                else mapM (attachSig sigMap) (mergeVals vals)
          where
            mergeVals pairs =
              [ (v, concat chunks)
              | (_, (v, chunks)) <- sortOn fst
                  [(i, (v, reverse revs)) | (v, (i, revs)) <- Map.toList idxMap] ]
              where
                idxMap = snd (indexPairs (0 :: Int, Map.empty) pairs)
                -- Total: explicit strict recursion over value pairs
                -- (no bare 'foldl'').
                indexPairs !(next, acc) [] = (next, acc)
                indexPairs !(next, acc) ((v, cs) : rest) =
                  indexPairs (step (next, acc) (v, cs)) rest
                step (next, acc) (v, cs) = case Map.lookup v acc of
                  Nothing -> (next + 1, Map.insert v (next, [cs]) acc)
                  Just (i, revs) -> (next, Map.insert v (i, cs : revs) acc)
            attachSig sigs (v, cs) = do
              let arity = map (length . fst) cs
              if Set.size (Set.fromList arity) > 1
                then Left [ResError (modName mo)
                  ("clauses of `" ++ v ++ "` disagree on arity: " ++ show arity)]
                else Right (v, Map.lookup v sigs, cs)
        resolveOne sc cons mo (v, msig, cs) = do
          _ <- checkValName mo v
          let sigRefs = maybe [] (resolveTyRefs mo) msig
          -- Empty clause lists fail closed here (see 'lowerClauses').
          lowered <- case lowerClauses cs of
            Left err -> Left [ResError (modName mo) ("`" ++ v ++ "`: " ++ err)]
            Right loweredBody -> Right loweredBody
          body <- resolveExprBody sc cons mo methodTable instIndex lowered
          let refs = Set.toAscList (Set.fromList [ q | RVar q <- universe body ])
              splice = case [ q | RSplice q <- universe body ] of
                [] -> Nothing
                (q : _) -> Just q
          case sequence sigRefs of
            Left e -> Left [e]
            -- Primitive types need no header edge.
            Right refsT -> Right (v, ResVal (modName mo) v msig
              (filter ((/= "*prim*") . fst) refsT) body refs splice)
          where
            -- See Note [B3 DeclSCC Resolver Perf]: difference-list
            -- traversal, same left-to-right order as the old '(++)'
            -- version; 'Set.toAscList' is exactly 'sort' . 'nub'.
            -- (Patterns bind only names, contributing no references,
            -- so the old 'universePat' concatenation is the identity.)
            universe b = go b []
              where
                go x acc = x : case x of
                  RApp f a -> go f (go a acc)
                  RInfix _ x2 y -> go x2 (go y acc)
                  RLam _ x2 -> go x2 acc
                  RLet bs x2 -> foldr (\(_, rhs) rest -> go rhs rest) (go x2 acc) bs
                  RCase s as -> go s (foldr (\(_, rhs) rest -> go rhs rest) acc as)
                  RIf c t f2 -> go c (go t (go f2 acc))
                  _ -> acc
        -- Type references inside signatures: primitives need no
        -- import; anything else must be the own module or an imported
        -- type\/class.
        -- See Note [B3 DeclSCC Resolver Perf]: difference-list
        -- collection, same left-to-right order as the old '(++)'
        -- version; the per-module defined-name 'Set' replaces the
        -- per-occurrence declaration scan.
        resolveTyRefs mo t = map (resolveTyCon mo) (tyConNames t)
          where
            tyConNames ty = go ty []
              where
                go s acc = case s of
                  TVar _ -> acc
                  TCon n -> n : acc
                  TApp a b -> go a (go b acc)
                  TFun a b -> go a (go b acc)
                  TList a -> go a acc
                  TForall _ b -> go b acc
            resolveTyCon mo2 n =
              let (mq, occ) = splitQualLocal n
              in case mq of
                Just q ->
                  if q == modName mo2 && typeDefinedHere mo2 occ
                    then Right (q, occ)
                    else case Map.lookup q modByName of
                      Just _ -> Right (q, occ)
                      Nothing -> Left (ResError (modName mo2)
                        ("unknown type `" ++ n ++ "` in signature"))
                Nothing
                  | occ `elem` ["Int", "Bool", "Char"] -> Right ("*prim*", occ)
                  | typeDefinedHere mo2 occ -> Right (modName mo2, occ)
                  | otherwise -> Left (ResError (modName mo2)
                      ("unknown type `" ++ n ++ "` in signature; import it first"))
            typeDefinedHere mo2 occ =
              occ `Set.member` Map.findWithDefault Set.empty (modName mo2) typeNamesByMod

    -- Resolve instance methods (clauses are lowered, then resolved
    -- like ordinary bodies). Bodies reuse the top-level 'checkValName',
    -- 'resolveExprBody', and 'resolvePat'.
    resolveInstances :: Map ModName Scope -> Map Name QName -> Map QName ResClass
                     -> MethodTable -> InstanceIndex
                     -> Either [ResError] [ResInst]
    resolveInstances scopes conMap classMap methodTable instIndex =
      concat <$> mapM (resolveModInsts scopes conMap classMap) mods
      where
        resolveModInsts scs cons cmap m = mapM (resolveOneInst sc cons cmap m) instDecls
          where
            sc = fromMaybe emptyScope (Map.lookup (modName m) scs)
            instDecls = [(c, h, ms) | DInst c h ms <- modDecls m]
        -- See Note [B3 DeclSCC Resolver Perf]: same-named
        -- classes share one precomputed bucket; agreement is an
        -- all-equal check, exactly the old 'nub' pattern match.
        resolveOneInst sc cons cmap mo (cls, headTy, methods) = do
          let methodTys = case Map.lookup (modName mo, cls) cmap of
                Just rc -> rcMethods rc
                Nothing -> case Map.findWithDefault [] cls methodsByClass of
                  [] -> []
                  (ms : rest) -> if all (== ms) rest then ms else []
          rms <- mapM (resolveMethod sc cons mo cls methodTys) methods
          return ResInst
            { riMod = modName mo
            , riClass = cls
            , riHead = headTy
            , riMethods = rms
            }
        resolveMethod sc cons mo cls methodTys (v, cs) = do
          _ <- checkValName mo v
          -- Empty clause lists fail closed here (see 'lowerClauses').
          lowered <- case lowerClauses cs of
            Left err -> Left [ResError (modName mo) ("`" ++ v ++ "`: " ++ err)]
            Right loweredBody -> Right loweredBody
          body <- resolveExprBody sc cons mo methodTable instIndex lowered
          case lookup v methodTys of
            Just _ -> Right (v, body)
            Nothing -> Left [ResError (modName mo)
              ("`" ++ v ++ "` is not a method of class `" ++ cls ++ "`")]

    -- Two instances with the same class and head constructor overlap:
    -- coherence must never depend on worker scheduling, so the seal
    -- refuses them deterministically (sorted, before any checking).
    -- See Note [B3 DeclSCC Resolver Perf]: instances group by
    -- (class, head constructor) through one 'Map' pass; each group
    -- emits its index pairs in ascending order and the union is
    -- sorted, reproducing the old pairwise enumeration order
    -- exactly while each group stays local.
    checkInstanceOverlap :: [ResInst] -> [ResError]
    checkInstanceOverlap insts =
      [ ResError (riMod b)
        ("overlapping instances for `" ++ riClass a ++ " " ++ headCon (riHead a)
          ++ "`: " ++ riMod a ++ " and " ++ riMod b)
      | (_, (a, b)) <- sortOn fst allPairs ]
      where
        headCon = tyHeadCon
        keyed = zip [0 :: Int ..] insts
        groups = Map.fromListWith (++)
          [((riClass i, headCon (riHead i)), [(n, i)]) | (n, i) <- keyed]
        allPairs =
          [ ((m, n), (a, b))
          | members <- Map.elems groups
          , let ordered = sortOn fst members
          , (m, a) <- ordered
          , (n, b) <- ordered
          , m < n ]

    tyHeadCon :: Ty -> String
    tyHeadCon (TCon n) = snd (splitQualLocal n)
    tyHeadCon (TApp f _) = tyHeadCon f
    tyHeadCon (TList _) = "[]"
    tyHeadCon _ = "<variable>"

    -- Instances whose class is unknown fail loudly (a misspelled class
    -- must never become an empty dictionary).
    -- See Note [B3 DeclSCC Resolver Perf]: the known-class 'Set' is
    -- built once, not scanned per instance.
    checkUnknownClasses :: Map QName ResClass -> [ResInst] -> [ResError]
    checkUnknownClasses cmap insts =
      let known = Set.fromList [rcName rc | (_, rc) <- Map.toList cmap]
      in [ ResError (riMod i) ("unknown class `" ++ riClass i
            ++ "` in instance declaration")
         | i <- insts
         , riClass i `Set.notMember` known
         ]

    -- An orphan instance defines neither the class nor the head type's
    -- constructor in its own module. Recorded (not fatal): the seal
    -- still refuses overlap deterministically.
    -- See Note [B3 DeclSCC Resolver Perf]: defining-module 'Set's
    -- are indexed once per unit ('classDefMods', 'typeDefMods'),
    -- not filtered per instance.
    isOrphan :: Map Name (Set ModName) -> Map Name (Set ModName) -> ResInst -> Bool
    isOrphan typeDefs classDefs inst =
      let classHere = riMod inst `Set.member`
            Map.findWithDefault Set.empty (riClass inst) classDefs
          hc = tyHeadCon (riHead inst)
          typeHere = riMod inst `Set.member`
            Map.findWithDefault Set.empty hc typeDefs
      in not classHere && not typeHere

-- | Synthetic value name for one instance method implementation.
-- Deterministic in (class, head constructor, method): file-independent.
instMethodName :: Name -> String -> Name -> Name
instMethodName cls hc m = "$inst$" ++ cls ++ "$" ++ hc ++ "$" ++ m

splitQualLocal :: String -> (Maybe ModName, Name)
splitQualLocal w = case break (== '.') w of
  (q, '.' : rest) | not (null q) && not (null rest) ->
    case splitQualLocal rest of
      (Nothing, n) -> (Just q, n)
      (Just q2, n) -> (Just (q ++ "." ++ q2), n)
  _ -> (Nothing, w)

intercalate :: String -> [String] -> String
intercalate _ [] = []
intercalate _ [x] = x
intercalate sep (x : xs) = x ++ sep ++ intercalate sep xs

-- ------------------------------------------------------------ expression resolution

-- | Value names start lowercase; type\/class\/constructor positions
-- are rejected here with a loud, local error.
checkValName :: Module -> Name -> Either [ResError] ()
checkValName mo v = case v of
  ('$' : _) -> Right ()
  (c : _) | c >= 'a' && c <= 'z' -> Right ()
  _ -> Left [ResError (modName mo)
    ("value binding `" ++ v ++ "` must start lowercase")]

-- | Resolve one lowered body under a scope and constructor map.
-- Method references select the unit's unique instance implementation
-- ('selectMethod'); zero or several instances fail loudly.
resolveExprBody :: Scope -> Map Name QName -> Module -> MethodTable -> InstanceIndex
                -> Expr -> Either [ResError] RExpr
-- See Note [B3 DeclSCC Resolver Perf]: binders are a 'Set'
-- (membership is all the resolver ever tests), so shadowing probes
-- and binder extensions are O(log N), never O(bound) scans and
-- '(++)' copies.
resolveExprBody sc cons mo methodTable instIndex = go Set.empty
  where
    selectMethod :: Name -> Either [ResError] RExpr
    selectMethod mth = case Map.lookup mth methodTable of
      Nothing -> error "selectMethod: not a method"
      Just ((_, cls), _) -> case fromMaybe [] (Map.lookup cls instIndex) of
        [] -> Left [ResError (modName mo)
          ("no instance of `" ++ cls ++ "` for method `" ++ mth ++ "`")]
        [(hc, im)] -> Right (RVar (im, instMethodName cls hc mth))
        many -> Left [ResError (modName mo)
          ("ambiguous method use `" ++ mth ++ "`: " ++ show (length many)
            ++ " instances of `" ++ cls ++ "`; type-directed selection is"
            ++ " outside this subset")]
    -- A scope entry whose occurrence is a class method always goes
    -- through instance selection: method names are unit-unique and
    -- top-level bindings may not shadow them, so the occurrence alone
    -- decides (comparing the class 'QName' against the value 'QName'
    -- could never succeed).
    isMethodOcc :: Name -> Bool
    isMethodOcc = (`Map.member` methodTable)
    go bound e = case e of
      EVar mq n -> resolveVar bound mq n
      ELit l -> Right (RLit l)
      EApp f a -> RApp <$> go bound f <*> go bound a
      EInfix o x y -> RInfix o <$> go bound x <*> go bound y
      ELam vs b -> RLam vs <$> go (Set.union (Set.fromList vs) bound) b
      ELet bs b ->
        let boundNow = Set.union (Set.fromList (map fst bs)) bound
        in RLet <$> mapM (\(v, x) -> (,) v <$> go boundNow x) bs
             <*> go boundNow b
      ECase s alts -> RCase <$> go bound s <*> mapM (goAlt bound) alts
      EIf c t f -> RIf <$> go bound c <*> go bound t <*> go bound f
      ESplice n -> case resolveSpliceTarget n of
        Just q -> Right (RSplice q)
        Nothing -> Left [ResError (modName mo)
          ("splice target `" ++ n ++ "` is not a visible value")]
    goAlt bound (p, b) = do
      (rp, binders) <- resolvePat mo cons p
      rb <- go (Set.union (Set.fromList binders) bound) b
      return (rp, rb)
    resolveSpliceTarget n =
      case Map.lookup n (scUnqual sc) of
        Just [EntVal q] | not (isMethodOcc (snd q)) -> Just q
        _ -> Nothing
    resolveVar bound mq n = case mq of
      Just q
        | n `Set.member` bound -> Left [ResError (modName mo)
            ("qualified name `" ++ q ++ "." ++ n ++ "` is shadowed by a local")]
        | otherwise -> case Map.lookup (q, n) (scQual sc) of
            Just [EntVal tq]
              | isMethodOcc (snd tq) -> selectMethod (snd tq)
              | otherwise -> Right (RVar tq)
            Just [EntCon c] ->
              if conOwnerOk c q then Right (RCon c)
              else Left [ResError (modName mo)
                ("qualified constructor `" ++ q ++ "." ++ n
                  ++ "` belongs to another module")]
            Just [_] -> Left [ResError (modName mo)
              ("qualified name `" ++ q ++ "." ++ n ++ "` is not a value")]
            Just es -> Left [ResError (modName mo)
              ("ambiguous qualified name `" ++ q ++ "." ++ n ++ "`: "
                ++ show (length es) ++ " candidates")]
            Nothing -> case Map.lookup n cons of
              -- Qualified constructor used through its owner.
              Just owner
                | owner == (q, n) -> Right (RCon n)
                | otherwise -> Left [ResError (modName mo)
                    ("unknown qualified name `" ++ q ++ "." ++ n ++ "`")]
              Nothing -> Left [ResError (modName mo)
                ("unknown qualified name `" ++ q ++ "." ++ n ++ "`")]
      Nothing
        | n `Set.member` bound -> Right (RLocal n)
        | otherwise -> case Map.lookup n cons of
            Just _ -> Right (RCon n)
            Nothing -> case Map.lookup n (scUnqual sc) of
              Just [EntVal tq]
                | isMethodOcc (snd tq) -> selectMethod (snd tq)
                | otherwise -> Right (RVar tq)
              Just [EntType _] -> Left [ResError (modName mo)
                ("type `" ++ n ++ "` used as a value")]
              Just [EntClass _] -> Left [ResError (modName mo)
                ("class `" ++ n ++ "` used as a value")]
              Just [EntCon c] -> Right (RCon c)
              Just es -> Left [ResError (modName mo)
                ("ambiguous identifier `" ++ n ++ "`: "
                  ++ intercalate ", " (map showEntry es))]
              Nothing -> Left [ResError (modName mo)
                ("unknown identifier `" ++ n ++ "`")]
    showEntry (EntVal q) = show q
    showEntry (EntCon c) = "constructor " ++ c
    showEntry (EntType q) = "type " ++ show q
    showEntry (EntClass q) = "class " ++ show q
    conOwnerOk c q = case Map.lookup c cons of
      Just (qm, _) -> qm == q
      Nothing -> False

-- | Verify one pattern against the constructor map.
resolvePat :: Module -> Map Name QName -> Pat
           -> Either [ResError] (RPat, [Name])
resolvePat mo cons p = case p of
  PVar v -> Right (RPVar v, [v])
  PWild -> Right (RPWild, [])
  PLit n -> Right (RPLit n, [])
  PBool b -> Right (RPBool b, [])
  PAs v inner -> do
    (rp, bs) <- resolvePat mo cons inner
    return (RPAs v rp, v : bs)
  PView _ _ -> Left [ResError (modName mo)
    "view pattern reached the resolver (SurfaceSyntax must eliminate it)"]
  PCon c ps
    | c == ":" && length ps == 2 -> do
      (rps, bs) <- unzip <$> mapM (resolvePat mo cons) ps
      return (RPCon ":" rps, concat bs)
    | otherwise -> case Map.lookup c cons of
        Nothing -> Left [ResError (modName mo)
          ("unknown constructor `" ++ c ++ "` in pattern")]
        Just _ -> do
          (rps, bs) <- unzip <$> mapM (resolvePat mo cons) ps
          return (RPCon c rps, concat bs)

-- ------------------------------------------------------------ Backpack indefinite units
--
-- An indefinite Backpack unit carries signature holes; instantiating
-- it assigns every hole an implementation identity. The canonical
-- instantiation key (@unit[hole:=impl,...]@ with holes in ascending
-- order) seals one assignment into the driver\/multiunit packaging
-- layer: unknown holes, missing assignments, duplicate assignments,
-- and empty names fail closed loudly instead of sealing a suspect
-- key, and a rendered key re-verifies byte-identically.

-- | One indefinite Backpack unit: its unit name plus its required
-- signature holes @(hole name, required signature identity)@.
data IndefUnitDesc = IndefUnitDesc
  { iudName :: String
  , iudHoles :: Map String String
  } deriving (Eq, Show)

-- | Seal one indefinite-unit description: the unit name, every hole
-- name, and every required signature identity must be non-empty, and
-- hole names must be unique. A doubled hole fails closed loudly,
-- never sealing either claimant.
mkIndefUnit :: String -> [(String, String)] -> Either [ResError] IndefUnitDesc
mkIndefUnit name holes = do
  case name of
    [] -> Left [ResError "" "backpack unit has an empty unit name"]
    _named -> Right ()
  sealed <- go holes Map.empty
  Right (IndefUnitDesc name sealed)
  where
    go remaining acc = case remaining of
      [] -> Right acc
      ((hole, sig) : rest) -> do
        case hole of
          [] -> Left [ResError name "backpack unit holds an empty hole name"]
          _named -> Right ()
        case sig of
          [] -> Left [ResError name
            ("backpack unit hole `" ++ hole ++ "` holds an empty signature identity")]
          _named -> Right ()
        case Map.lookup hole acc of
          Just _dup ->
            Left [ResError name
              ("backpack unit holds a duplicate hole: " ++ show hole)]
          Nothing -> go rest (Map.insert hole sig acc)

-- | Canonical instantiation key of one indefinite unit under a full
-- hole assignment: @unit[hole:=impl,...]@ with holes in ascending
-- order, so the key is insertion-order invariant. Unknown holes,
-- missing assignments, and empty implementation identities fail
-- closed loudly.
instKeyOf :: IndefUnitDesc -> Map String String -> Either [ResError] String
instKeyOf desc assigns = do
  mapM_ checkUnknown (Map.keys assigns)
  parts <- mapM bindOne (Map.toList (iudHoles desc))
  Right (iudName desc ++ "[" ++ intercalate "," parts ++ "]")
  where
    checkUnknown hole = case Map.member hole (iudHoles desc) of
      True -> Right ()
      False -> Left [ResError (iudName desc)
        ("backpack unit instantiation names an unknown hole: " ++ show hole)]
    bindOne (hole, _sig) = case Map.lookup hole assigns of
      Nothing -> Left [ResError (iudName desc)
        ("backpack unit instantiation misses a hole assignment for " ++ show hole)]
      Just impl -> case impl of
        [] -> Left [ResError (iudName desc)
          ("backpack unit instantiation holds an empty implementation for "
            ++ show hole)]
        _named -> Right (hole ++ ":=" ++ impl)

-- | Split a comma-separated instantiation body, keeping empty
-- segments so corrupt keys fail closed instead of vanishing.
splitKeyBody :: String -> [String]
splitKeyBody input = case break (== ',') input of
  (chunk, []) -> [chunk]
  (chunk, _sep : rest) -> chunk : splitKeyBody rest

-- | Split one @hole:=impl@ segment. A segment without @:=@ is
-- corrupt and fails closed.
splitKeyAssign :: String -> Maybe (String, String)
splitKeyAssign text = go text []
  where
    go remaining acc = case remaining of
      (':' : '=' : rest) -> Just (reverse acc, rest)
      (c : rest) -> go rest (c : acc)
      [] -> Nothing

-- | Parse one canonical instantiation key back into its unit name
-- and hole assignment, failing closed on truncation, bad brackets,
-- empty names, corrupt segments, and duplicate holes.
parseInstKey :: String -> Either [ResError] (String, Map String String)
parseInstKey input = case break (== '[') input of
  (name, '[' : rest) -> do
    case name of
      [] -> Left [ResError ""
        "backpack unit instantiation key holds an empty unit name"]
      _named -> Right ()
    body <- case rest of
      [] -> Left [ResError name
        "backpack unit instantiation key is truncated: missing ']'"]
      _some -> case reverse rest of
        (']' : revBody) -> Right (reverse revBody)
        _otherwise -> Left [ResError name
          "backpack unit instantiation key is truncated: missing ']'"]
    pairs <- case body of
      [] -> Right []
      _some -> mapM (parsePair name) (splitKeyBody body)
    uniq <- foldPairs name pairs Map.empty
    Right (name, uniq)
  _otherwise -> Left [ResError ""
    "backpack unit instantiation key is truncated: missing '['"]
  where
    parsePair uname segment = case splitKeyAssign segment of
      Nothing -> Left [ResError uname
        "backpack unit instantiation key holds a corrupt segment"]
      Just (hole, impl) -> do
        case hole of
          [] -> Left [ResError uname
            "backpack unit instantiation key holds an empty hole name"]
          _named -> Right ()
        case impl of
          [] -> Left [ResError uname
            ("backpack unit instantiation key holds an empty implementation for "
              ++ show hole)]
          _named -> Right ()
        Right (hole, impl)
    foldPairs uname remaining acc = case remaining of
      [] -> Right acc
      ((hole, impl) : rest) -> case Map.lookup hole acc of
        Just _dup -> Left [ResError uname
          ("backpack unit instantiation key holds a duplicate hole: "
            ++ show hole)]
        Nothing -> foldPairs uname rest (Map.insert hole impl acc)

-- | Verify a rendered instantiation key against its indefinite unit:
-- the key must parse, name this unit, and re-render byte-identically
-- through 'instKeyOf'. A reordered or tampered key fails closed
-- loudly instead of sealing.
verifyInstKey :: IndefUnitDesc -> String -> Either [ResError] ()
verifyInstKey desc key = do
  (name, assigns) <- parseInstKey key
  case name == iudName desc of
    False -> Left [ResError (iudName desc)
      ("backpack unit instantiation key names another unit: " ++ show name)]
    True -> Right ()
  sealed <- instKeyOf desc assigns
  case sealed == key of
    True -> Right ()
    False -> Left [ResError (iudName desc)
      "backpack unit instantiation key is not canonical"]

-- | Seal every indefinite unit of a driver\/multiunit session from
-- one assignment list @(unit, hole, implementation)@: unknown units,
-- unknown holes, duplicate assignments, missing assignments, and
-- empty implementations fail closed loudly. Returns the canonical
-- instantiation key per unit, in ascending unit order.
verifyInstKeys ::
  [IndefUnitDesc] -> [(String, String, String)] -> Either [ResError] (Map String String)
verifyInstKeys descs triples = do
  table <- goDescs descs Map.empty
  assigns <- goTriples table triples Map.empty
  sealed <- mapM (sealOne assigns) (Map.toList table)
  Right (Map.fromList sealed)
  where
    goDescs remaining acc = case remaining of
      [] -> Right acc
      (desc : rest) -> case Map.lookup (iudName desc) acc of
        Just _dup -> Left [ResError (iudName desc)
          "backpack unit session holds a duplicate unit name"]
        Nothing -> goDescs rest (Map.insert (iudName desc) desc acc)
    goTriples table remaining acc = case remaining of
      [] -> Right acc
      ((unit, hole, impl) : rest) -> do
        desc <- case Map.lookup unit table of
          Nothing -> Left [ResError unit
            "backpack unit instantiation names an unknown unit"]
          Just known -> Right known
        case Map.member hole (iudHoles desc) of
          False -> Left [ResError unit
            ("backpack unit instantiation names an unknown hole: "
              ++ show hole)]
          True -> Right ()
        case impl of
          [] -> Left [ResError unit
            ("backpack unit instantiation holds an empty implementation for "
              ++ show hole)]
          _named -> Right ()
        case Map.lookup (unit, hole) acc of
          Just _dup -> Left [ResError unit
            ("backpack unit instantiation holds a duplicate assignment for "
              ++ show (unit, hole))]
          Nothing ->
            goTriples table rest (Map.insert (unit, hole) impl acc)
    sealOne assigns (name, desc) = do
      let scoped = Map.fromList
            [(hole, impl) | ((unit, hole), impl) <- Map.toList assigns, unit == name]
      key <- instKeyOf desc scoped
      Right (name, key)
