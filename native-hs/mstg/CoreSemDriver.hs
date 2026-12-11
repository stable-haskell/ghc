-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
-- | Incremental multi-module package driver over real GHC 9.14 desugared
-- 'Core' (@GHC.parseModule >=> GHC.typecheckModule >=> GHC.desugarModule@
-- -> @ModGuts@: @mg_binds@, @mg_tcs@).
--
-- The driver compiles a multi-module Haskell package graph in
-- topological dependency order:
--
-- * Each module is desugared to 'CoreProgram' + @[TyCon]@ in one GHC
--   session (@-fno-code@, interface files confined to a scratch @hiDir@
--   under @\/tmp@: nothing is written into the source tree).
-- * @(H_sem, projIdx)@ is computed for every SCC with
--   'CoreSemHasher.hashValueSccs' \/ 'hashTyConSccs'. Cross-module home
--   imports resolve through name-keyed environments
--   ('ExportSemEnv' for values, plus 'TyCon' and 'DataCon'-worker maps
--   of the same shape): a use site looks up @(ModuleName, OccName,
--   NameSpace)@, so renaming or editing an unrelated sibling never
--   changes a downstream reference. Same-session 'Unique' maps are
--   deliberately NOT threaded across modules: re-desugaring after
--   'load' allocates fresh local uniques while imports keep interface
--   uniques, so only names are stable across the two passes.
-- * Each SCC slot is looked up in 'CoreSemCache': a HIT reuses
--   @{OptFacts, Unfolding, H_mstg, PropertyReceipt}@ and records the
--   SCC in @cachedSccs@ (@0@ downstream recompilations); a MISS
--   synthesizes @{OptFacts, Unfolding}@, runs the optional
--   lowering\/receipt hook, stores the entry (memory + atomic disk)
--   and records the SCC in @recompiledSccs@.
-- * CLI subcommands: @--hash-core@, @--compile-graph --cache-dir DIR@,
--   @--verify-receipt@ (see 'driverMain').
--
-- Cyclic home-module imports have no topological order: the driver
-- processes the leftover cycle members in 'ModuleName' order with
-- canonical-external fallback for not-yet-hashed backward references
-- (deterministic, but a backward edge is name- rather than
-- content-addressed). Acyclic graphs -- the tested shape -- resolve
-- exactly.
--
-- Pinned toolchain: GHC 9.14
-- (@-package ghc -package bytestring -package containers -package directory -package filepath@).
module CoreSemDriver
  ( -- * Configuration
    DriverConfig (..)
  , defaultDriverConfig
  , LowerReceiptHook
    -- * Results
  , ModuleHash (..)
  , SccOutcome (..)
  , PackageGraphResult (..)
  , cachedSccs
  , recompiledSccs
  , outcomeFor
    -- * Driver entry points
  , hashCoreFiles
  , compilePackageGraph
  , driverSemEpoch
  , verifyReceipt
  , verifyReceiptEpoch
    -- * CLI
  , driverMain
  , main
  ) where

import Control.Exception (SomeException, try)
import Control.Monad (forM, forM_, when)
import Control.Monad.IO.Class (liftIO)
import Data.List (intercalate, partition, sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Ord (comparing)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Word (Word64)
import qualified Data.ByteString as BS
import Data.Unique (hashUnique, newUnique)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import CoreSemCache
  ( CoreSemCache
  , Hash256
  , PropertyReceipt (..)
  , SemOptFacts (..)
  , SemSummaryEntry (..)
  , SymbolEntry (..)
  , defaultMaxBytes
  , defaultMaxEntries
  , defaultSemEpoch
  , hash256FromHex
  , hash256Hex
  , insertSemCache
  , lookupSemCache
  , newCoreSemCacheEpoch
  , readEntryDisk
  , readEntryDiskEpoch
  , semEpochFor
  )
import CoreSemHasher
  ( ExportSemEnv
  , ExtKey
  , HasherConfig (..)
  , SccHash (..)
  , TyConSccHash (..)
  , defaultHasherConfig
  , emptyExportEnv
  , extKeyOfTyCon
  , extKeyOfVar
  , hashTyConSccs
  , hashValueSccs
  , insertExportEnv
  , synthOptFacts
  )

import qualified GHC as G
import GHC (DesugaredModule (..))
import GHC.Core (Alt (..), AltCon (..), Bind (..), CoreExpr, CoreProgram, Expr (..))
import GHC.Core.Coercion.Axiom (CoAxiomRule (..))
import qualified GHC.Core.Coercion.Axiom as Axiom
import qualified GHC.Core.DataCon as DC
import GHC.Core.TyCo.Rep
  ( Coercion (..)
  , CoercionHole (..)
  , MCoercion (..)
  , Type (..)
  , scaledMult
  , scaledThing
  )
import qualified GHC.Core.TyCon as TC
import GHC.Driver.Env (hsc_logger)
import GHC.Driver.Monad (getSession)
import GHC.Driver.Session (DynFlags (..))
import GHC.Types.Name (getOccName, nameModule_maybe)
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Types.SrcLoc (noLoc, unLoc)
import GHC.Types.Tickish (GenTickish (..))
import GHC.Types.Unique (getKey)
import GHC.Types.Unique.Supply (initUniqSupply)
import GHC.Types.Var (Var, binderVar, varName, varType, varUnique)
import GHC.Unit.Module (moduleName, moduleNameString)
import GHC.Unit.Module.Location (ml_hs_file)
import GHC.Unit.Module.ModGuts (ModGuts (..))
import GHC.Unit.Module.ModSummary (ModSummary, ms_home_imps, ms_location)

-- ------------------------------------------------------------ configuration

-- | Lowering \/ verification callback invoked on a cache MISS with
-- @(defining module, occ name, H_sem, projIdx)@: returns the optional
-- lowered @H_mstg@ link plus immutable verification certificates to
-- store with the new entry. 'Nothing' ('defaultDriverConfig') stores
-- entries with no link and no receipts.
type LowerReceiptHook
  = String -> String -> Hash256 -> Int -> IO (Maybe Hash256, [PropertyReceipt])

-- | Driver configuration.
data DriverConfig = DriverConfig
  { dcGhcLibdir :: !FilePath
    -- ^ Pinned GHC libdir (default: the Slice 4 oracle toolchain).
  , dcHiDir :: !(Maybe FilePath)
    -- ^ Scratch directory for @.hi@ files written by the session
    -- 'load'. Defaults to a fresh @\/tmp\/coresem-hi-*@ directory.
    -- Never the source tree.
  , dcExtraFlags :: ![String]
    -- ^ Extra GHC dynamic flags (e.g. @["-i" ++ srcDir]@).
  , dcCacheDir :: !(Maybe FilePath)
    -- ^ 'CoreSemCache' disk level. 'Nothing' disables disk.
  , dcNominalTags :: !(Set String)
    -- ^ Qualified @Module.TyCon@ names whose nominal identity salts
    -- @H_adt@ (see 'CoreSemHasher').
  , dcHook :: !(Maybe LowerReceiptHook)
    -- ^ Optional lowering \/ receipt callback (cache misses only).
  }

-- | Defaults: pinned oracle libdir, scratch hi dir, memory-only cache,
-- no nominal tags, no hook.
defaultDriverConfig :: DriverConfig
defaultDriverConfig = DriverConfig
  { dcGhcLibdir = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/lib"
  , dcHiDir = Nothing
  , dcExtraFlags = []
  , dcCacheDir = Nothing
  , dcNominalTags = Set.empty
  , dcHook = Nothing
  }

-- ------------------------------------------------------------ results

-- | Hashes of one module: unified tycon and value SCC hashes.
data ModuleHash = ModuleHash
  { mhModule :: !String
  , mhFile :: !FilePath
  , mhTyCons :: ![TyConSccHash]
  , mhSccs :: ![SccHash]
  }

-- | Per-SCC cache outcome.
data SccOutcome = SccOutcome
  { soModule :: !String
  , soMembers :: ![String]
  , soSem :: !Hash256
  , soSlots :: ![(String, Int)]
  , soCached :: !Bool
  } deriving (Show, Eq)

-- | Whole-package result in dependency order.
data PackageGraphResult = PackageGraphResult
  { pgrModules :: ![String]
  , pgrOutcomes :: ![SccOutcome]
  , pgrExportEnv :: !ExportSemEnv
  }

-- | SCCs served from cache (no downstream recompilation).
cachedSccs :: PackageGraphResult -> [SccOutcome]
cachedSccs = filter soCached . pgrOutcomes

-- | SCCs recomputed in this run.
recompiledSccs :: PackageGraphResult -> [SccOutcome]
recompiledSccs = filter (not . soCached) . pgrOutcomes

-- | Find an outcome by defining module and member occ name.
outcomeFor :: PackageGraphResult -> String -> String -> Maybe SccOutcome
outcomeFor r wantMod occ =
  case [o | o <- pgrOutcomes r, soModule o == wantMod, occ `elem` soMembers o] of
    (o : _) -> Just o
    [] -> Nothing

-- ------------------------------------------------------------ GHC session

-- | Desugar every file in one GHC session: a single dependency-analysis
-- pass, one 'load' (@-fno-code@, @.hi@ files confined to a scratch
-- directory), then @parseModule >=> typecheckModule >=> desugarModule@
-- per module.
runDesugar :: DriverConfig -> [FilePath] -> IO (Either String [(ModSummary, ModGuts)])
runDesugar cfg files = do
  hiTmp <- case dcHiDir cfg of
    Just d -> pure d
    Nothing -> do
      base <- getTemporaryDirectory
      u <- newUnique
      pure (base ++ "/coresem-hi-" ++ show (abs (hashUnique u)))
  createDirectoryIfMissing True hiTmp
  res <- try (G.runGhc (Just (dcGhcLibdir cfg)) (session hiTmp))
    :: IO (Either SomeException (Either String [(ModSummary, ModGuts)]))
  case res of
    Left e -> return (Left ("GHC session failed: " ++ show e))
    Right v -> return v
  where
    session :: FilePath -> G.Ghc (Either String [(ModSummary, ModGuts)])
    session hiTmp = do
      env <- getSession
      df0 <- G.getSessionDynFlags
      (df1, _args, _warns) <- G.parseDynamicFlags
        (hsc_logger env) df0 (map noLoc (dcExtraFlags cfg ++ ["-fno-code"]))
      liftIO $ initUniqSupply (initialUnique df1) (uniqueIncrement df1)
      _ <- G.setSessionDynFlags df1
        { hiDir = Just hiTmp, objectDir = Just hiTmp, stubDir = Just hiTmp }
      targets <- mapM (\f -> G.guessTarget f Nothing Nothing) files
      G.setTargets targets
      ok <- G.load G.LoadAllTargets
      if not (G.succeeded ok)
        then return (Left "GHC load failed")
        else do
          graph <- G.getModuleGraph
          fmap sequence (mapM desugarOne (G.mgModSummaries graph))
    desugarOne :: ModSummary -> G.Ghc (Either String (ModSummary, ModGuts))
    desugarOne ms = do
      pm <- G.parseModule ms
      tm <- G.typecheckModule pm
      dm <- G.desugarModule tm
      return (Right (ms, dm_core_module dm))

-- ------------------------------------------------------------ reference collectors

cat2 :: ([Var], [TC.TyCon]) -> ([Var], [TC.TyCon]) -> ([Var], [TC.TyCon])
cat2 (vs1, ts1) (vs2, ts2) = (vs1 ++ vs2, ts1 ++ ts2)

-- | Concatenate reference collections linearly. The old code folded
-- 'cat2' left-associatively ('foldl''), re-copying the accumulated
-- prefix per element (quadratic in the binder count). Concatenating
-- each component once with 'concat' yields the identical
-- element-for-element sequence in linear time.
concatRefs :: [([Var], [TC.TyCon])] -> ([Var], [TC.TyCon])
concatRefs xs = (concat [vs | (vs, _) <- xs], concat [ts | (_, ts) <- xs])

-- | All term variables and all mentioned 'TyCon's anywhere in a
-- 'CoreProgram' (binders, bodies, binder types\/kinds, coercions):
-- the name-keyed cross-module resolution input. Over-collection is
-- harmless (upstream-env lookups miss for locals).
progRefs :: CoreProgram -> ([Var], [TC.TyCon])
progRefs prog = concatRefs (map bindRefs prog)
  where
    bindRefs (NonRec b rhs) = memberRefs b rhs
    bindRefs (Rec prs) = concatRefs (map (uncurry memberRefs) prs)
    memberRefs b rhs = varRefs b `cat2` exprRefs rhs
    varRefs = varRefsTop

-- | One variable plus everything its type mentions (kinds).
varRefsTop :: Var -> ([Var], [TC.TyCon])
varRefsTop b = ([b], []) `cat2` typeRefs (varType b)

-- | References inside one expression.
exprRefs :: CoreExpr -> ([Var], [TC.TyCon])
exprRefs e = case e of
  Var v -> ([v], [])
  Lit _ -> ([], [])
  App f a -> exprRefs f `cat2` exprRefs a
  Lam b body -> varRefs b `cat2` exprRefs body
  Let b body -> bindRefs b `cat2` exprRefs body
  Case s b _ alts -> exprRefs s `cat2` varRefs b `cat2` altsRefs alts
  Cast x co -> exprRefs x `cat2` coRefs co
  Tick ti x -> tickRefs ti `cat2` exprRefs x
  Type t -> typeRefs t
  Coercion co -> coRefs co
  where
    bindRefs (NonRec b rhs) = memberRefs b rhs
    bindRefs (Rec prs) = concatRefs (map (uncurry memberRefs) prs)
    memberRefs b rhs = varRefs b `cat2` exprRefs rhs
    varRefs = varRefsTop
    altRefs (Alt con bs rhs) =
      let dcRefs = case con of
            DataAlt dc -> ([], [DC.dataConTyCon dc])
            _ -> ([], [])
          bsRefs = concatRefs (map varRefs bs)
      in dcRefs `cat2` bsRefs `cat2` exprRefs rhs
    altsRefs alts = concatRefs (map altRefs alts)
    tickRefs ti = case ti of
      Breakpoint _ _ fvs -> (fvs, [])
      _ -> ([], [])

-- | References inside a type (covers kinds via binder 'varType's).
typeRefs :: Type -> ([Var], [TC.TyCon])
typeRefs t = case t of
  TyVarTy v -> varRefsTop v
  AppTy a b -> typeRefs a `cat2` typeRefs b
  TyConApp tc args ->
    ([], [tc]) `cat2` concatRefs (map typeRefs args)
  ForAllTy b body ->
    varRefsTop (binderVar b) `cat2` typeRefs body
  FunTy { ft_mult = m, ft_arg = a, ft_res = r } ->
    typeRefs m `cat2` typeRefs a `cat2` typeRefs r
  LitTy _ -> ([], [])
  CastTy ty co -> typeRefs ty `cat2` coRefs co
  CoercionTy co -> coRefs co

-- | References inside a coercion (mirrors the encoder's 16 cases).
coRefs :: Coercion -> ([Var], [TC.TyCon])
coRefs co = case co of
  Refl t -> typeRefs t
  GRefl _ t m -> typeRefs t `cat2` mcoRefs m
  TyConAppCo _ tc coArgs -> ([], [tc]) `cat2` cosRefs coArgs
  AppCo c1 c2 -> coRefs c1 `cat2` coRefs c2
  ForAllCo { fco_tcv = v, fco_kind = k, fco_body = b } ->
    varRefsTop v `cat2` coRefs k `cat2` coRefs b
  FunCo { fco_mult = m, fco_arg = a, fco_res = r } ->
    coRefs m `cat2` coRefs a `cat2` coRefs r
  CoVarCo v -> ([v], [])
  AxiomCo rule coArgs -> axiomRefs rule `cat2` cosRefs coArgs
  UnivCo { uco_lty = l, uco_rty = r, uco_deps = ds } ->
    typeRefs l `cat2` typeRefs r `cat2` cosRefs ds
  SymCo c -> coRefs c
  TransCo c1 c2 -> coRefs c1 `cat2` coRefs c2
  SelCo _ c -> coRefs c
  LRCo _ c -> coRefs c
  InstCo c t -> coRefs c `cat2` coRefs t
  KindCo c -> coRefs c
  SubCo c -> coRefs c
  HoleCo h -> ([ch_co_var h], [])

mcoRefs :: MCoercion -> ([Var], [TC.TyCon])
mcoRefs m = case m of
  MRefl -> ([], [])
  MCo c -> coRefs c

cosRefs :: [Coercion] -> ([Var], [TC.TyCon])
cosRefs = concatRefs . map coRefs

-- | 'TyCon's mentioned by an axiom rule (mirrors the encoder).
axiomRefs :: CoAxiomRule -> ([Var], [TC.TyCon])
axiomRefs rule = case rule of
  BranchedAxiom coax _ -> ([], [Axiom.coAxiomTyCon coax])
  UnbranchedAxiom coax -> ([], [Axiom.coAxiomTyCon coax])
  BuiltInFamRew rw -> ([], [Axiom.bifrw_fam_tc rw])
  BuiltInFamInj inj -> axiomRefs (Axiom.bifinj_axr inj)

-- | References inside a 'TyCon' definition (kind, type-variable kinds,
-- 'DataCon' workers\/wrappers, universe\/existential binders and
-- argument types with multiplicities).
tyConRefs :: TC.TyCon -> ([Var], [TC.TyCon])
tyConRefs tc =
  typeRefs (TC.tyConKind tc)
  `cat2` concatRefs [varRefsTop tv | tv <- TC.tyConTyVars tc]
  `cat2` concatRefs [dcRefs dc | Just cons <- [TC.tyConDataCons_maybe tc], dc <- cons]
  where
    dcRefs dc =
      ([DC.dataConWorkId dc, DC.dataConWrapId dc], [])
      `cat2` concatRefs
        [ typeRefs (scaledMult s) `cat2` typeRefs (scaledThing s)
        | s <- DC.dataConOrigArgTys dc
        ]
      `cat2` concatRefs
        [varRefsTop u | u <- DC.dataConUnivTyVars dc]
      `cat2` concatRefs
        [varRefsTop e | e <- DC.dataConExTyCoVars dc]

-- ------------------------------------------------------------ package state

-- | Name-keyed cross-module environments accumulated in dependency
-- order: value @(H_sem, projIdx)@, 'TyCon' @(H_adt, tyIdx)@ and
-- 'DataCon'-worker @(H_adt, tyIdx, conTag)@ entries.
data PkgState = PkgState
  { psValEnv :: !ExportSemEnv
  , psTyEnv :: !(Map ExtKey (Hash256, Int))
  , psDataEnv :: !(Map ExtKey (Hash256, Int, Int))
  , psOutcomes :: ![SccOutcome]
  }

emptyPkgState :: PkgState
emptyPkgState = PkgState emptyExportEnv Map.empty Map.empty []

-- | Topological processing order over the desugared modules (Kahn
-- over home-import edges). Leftover cycle members fall back to
-- 'ModuleName' order (see the module header).
topoOrder :: [(ModSummary, ModGuts)] -> [(ModSummary, ModGuts)]
topoOrder pairs = kahn Set.empty id tagged
  where
    -- Scheduler order for one Kahn round: 'ModuleName' order.
    -- Hoisted out of the per-round closure so the comparator is
    -- allocated once per ordering instead of per round.
    cmpSched = comparing (\(_, n, _) -> n)
    nameOf (ms, _) = moduleNameString (G.ms_mod_name ms)
    home = Set.fromList (map nameOf pairs)
    tagged =
      [ (p, nameOf p, depsOf ms)
      | p@(ms, _) <- pairs
      ]
    depsOf ms =
      [ moduleNameString n
      | (_, _, loc) <- ms_home_imps ms
      , let n = unLoc loc
      , moduleNameString n `Set.member` home
      ]
    -- The accumulator is a difference list: the old version kept
    -- it newest-first with @reverse [...] ++ acc@ and reversed once at
    -- the end (copying the whole prefix per round). Composing sorted
    -- segments yields the identical emission order in linear time.
    kahn _ acc [] = acc []
    kahn done acc rest =
      let ready (_, _, ds) = all (`Set.member` done) ds
          (now, later) = partition ready rest
      in case now of
        [] -> acc (sortedPs rest)
        _ ->
          let done' = insertNames done now
          in kahn done' (acc . (sortedPs now ++)) later
    sortedPs xs = [p | (p, _, _) <- sortBy cmpSched xs]
    -- Total: explicit strict recursion over scheduled names replacing
    -- the former 'Data.List.foldl'' site (identical 'Set').
    insertNames s [] = s
    insertNames s ((_, n, _) : rest) =
      let s' = Set.insert n s in s' `seq` insertNames s' rest

-- | Hash one module (pure): resolves cross-module home imports
-- through the name-keyed environments, hashes 'TyCon' then value
-- SCCs, and extends the environments with this module's entries.
-- Returns the updated state, the 'TyCon' hashes, the value hashes and
-- the member RHS map (definition-site uniques).
hashModule
  :: HasherConfig
  -> Set String
  -> PkgState
  -> (ModSummary, ModGuts)
  -> Either String (PkgState, [TyConSccHash], [SccHash], Map Word64 CoreExpr)
hashModule hcfg home st (ms, guts) = do
  let modName = moduleNameString (G.ms_mod_name ms)
      prog = mg_binds guts
      (pVs, pTcs) = progRefs prog
      (tcVs, tcTcs) =
        concatRefs (map tyConRefs (mg_tcs guts))
      allVs = pVs ++ tcVs
      allTcs = pTcs ++ tcTcs
      isHomeVar v = case nameModule_maybe (varName v) of
        Just m -> moduleNameString (moduleName m) `Set.member` home
        Nothing -> False
      isHomeTc tc = case nameModule_maybe (TC.tyConName tc) of
        Just m -> moduleNameString (moduleName m) `Set.member` home
        Nothing -> False
      valDeps = Map.fromList
        [ (getKey (varUnique v), hp)
        | v <- allVs
        , isHomeVar v
        , Just k <- [extKeyOfVar v]
        , Just hp <- [Map.lookup k (psValEnv st)]
        ]
      tyDepsUp = Map.fromList
        [ (getKey (TC.tyConUnique tc), hp)
        | tc <- allTcs
        , isHomeTc tc
        , Just k <- [extKeyOfTyCon tc]
        , Just hp <- [Map.lookup k (psTyEnv st)]
        ]
      dataDeps = Map.fromList
        [ (getKey (varUnique v), t)
        | v <- allVs
        , isHomeVar v
        , Just k <- [extKeyOfVar v]
        , Just t <- [Map.lookup k (psDataEnv st)]
        ]
  (thashes, tyMapThis) <- case hashTyConSccs hcfg tyDepsUp (mg_tcs guts) of
    Left e -> Left ("tycon " ++ modName ++ ": " ++ e)
    Right x -> Right x
  (shashes, _) <- case hashValueSccs hcfg valDeps tyMapThis dataDeps prog of
    Left e -> Left ("value " ++ modName ++ ": " ++ e)
    Right x -> Right x
  let valEnv' = insertVals (psValEnv st) shashes
      tyEnv' = insertTys (psTyEnv st) thashes
      dataEnv' = insertDatas (psDataEnv st) thashes
      -- Total: explicit strict recursions over SCC member slots
      -- replacing the former 'Data.List.foldl'' sites (identical envs).
      insertVals :: ExportSemEnv -> [SccHash] -> ExportSemEnv
      insertVals env [] = env
      insertVals env (sh : rest) =
        let env' = insertValMembers env (shSem sh) (shMembers sh)
        in env' `seq` insertVals env' rest
      insertValMembers :: ExportSemEnv -> Hash256 -> [(Var, Int)] -> ExportSemEnv
      insertValMembers e _ [] = e
      insertValMembers e h ((v, i) : rest) =
        let e' = case extKeyOfVar v of
              Just k -> insertExportEnv k (h, i) e
              Nothing -> e
        in e' `seq` insertValMembers e' h rest
      insertTys :: Map ExtKey (Hash256, Int) -> [TyConSccHash] -> Map ExtKey (Hash256, Int)
      insertTys env [] = env
      insertTys env (th : rest) =
        let env' = insertTySlots env (thAdt th) (thSlots th)
        in env' `seq` insertTys env' rest
      insertTySlots :: Map ExtKey (Hash256, Int) -> Hash256 -> [(TC.TyCon, Int)] -> Map ExtKey (Hash256, Int)
      insertTySlots e _ [] = e
      insertTySlots e h ((tc, i) : rest) =
        let e' = case extKeyOfTyCon tc of
              Just k -> Map.insert k (h, i) e
              Nothing -> e
        in e' `seq` insertTySlots e' h rest
      insertDatas :: Map ExtKey (Hash256, Int, Int) -> [TyConSccHash] -> Map ExtKey (Hash256, Int, Int)
      insertDatas env [] = env
      insertDatas env (th : rest) =
        let env' = insertDataTySlots env (thAdt th) (thSlots th)
        in env' `seq` insertDatas env' rest
      insertDataTySlots :: Map ExtKey (Hash256, Int, Int) -> Hash256 -> [(TC.TyCon, Int)] -> Map ExtKey (Hash256, Int, Int)
      insertDataTySlots e _ [] = e
      insertDataTySlots e h ((tc, i) : rest) =
        let e' = insertDataCons e h i (fromMaybe [] (TC.tyConDataCons_maybe tc))
        in e' `seq` insertDataTySlots e' h rest
      insertDataCons :: Map ExtKey (Hash256, Int, Int) -> Hash256 -> Int -> [DC.DataCon] -> Map ExtKey (Hash256, Int, Int)
      insertDataCons e _ _ [] = e
      insertDataCons e h i (dc : rest) =
        let e' = insertWorker (insertWorker e h i dc (DC.dataConWorkId dc)) h i dc (DC.dataConWrapId dc)
        in e' `seq` insertDataCons e' h i rest
      insertWorker :: Map ExtKey (Hash256, Int, Int) -> Hash256 -> Int -> DC.DataCon -> Var -> Map ExtKey (Hash256, Int, Int)
      insertWorker e h i dc w =
        case extKeyOfVar w of
          Just k -> Map.insert k (h, i, DC.dataConTag dc) e
          Nothing -> e
      rhsMap = Map.fromList
        [ (getKey (varUnique x), r)
        | b <- prog
        , (x, r) <- case b of
            NonRec y rr -> [(y, rr)]
            Rec prs -> prs
        ]
      st' = PkgState valEnv' tyEnv' dataEnv' (psOutcomes st)
  return (st', thashes, shashes, rhsMap)

-- ------------------------------------------------------------ hashing entry point

-- | Epoch for one driver configuration: session flags (path-only
-- @-i@ flags excluded, they do not change semantics), the pinned
-- GHC libdir, the nominal-tag set, the unfolding policy, and the
-- cache-format epoch 'defaultSemEpoch' (W287g07: folding it in
-- means a cache-format bump re-salts every @H_sem@ \/ @H_adt@ and
-- re-stamps every disk entry, per INV-COMP-008).
-- Any drift changes every @H_sem@ \/ @H_adt@ and every cache
-- namespace, so stale entries miss safely; identical configs
-- derive identical epochs deterministically across runs.
driverSemEpoch :: DriverConfig -> Word64
driverSemEpoch cfg = semEpochFor
  -- Tag bumped -2 -> -3 (W291g02): the flag normalization below
  -- changes which flags partition the epoch, so old and new
  -- derivations must never alias.
  (["core-sem-driver-3", "rts-abi-1", "unfolding-std", "cache-format-epoch:" ++ show defaultSemEpoch]
  ++ epochFlags (dcExtraFlags cfg)
  ++ ["ghc-libdir:" ++ dcGhcLibdir cfg]
  ++ ["nominal:" ++ t | t <- Set.toList (dcNominalTags cfg)])
  where
    -- Fail-closed flag normalization (W291g02): only unambiguous
    -- include-path forms are excluded -- the separate @-i DIR@ pair
    -- (flag and path argument together) and attached @-i/@DIR@,
    -- @-i.@DIR@ spellings. The old @('-':'i':_)@ prefix test also
    -- dropped semantic flags such as @-imacros FILE@ (preprocessor
    -- input, which changes Core) and left the @DIR@ of a separate
    -- @-i DIR@ pair behind as a stray epoch component. Anything
    -- not provably path-only stays in the epoch: uncertainty
    -- partitions the cache (safe miss), never shares it.
    --
    -- W295g01: every remaining attached @-iDIR@ spelling (relative
    -- @-isrc@, @-i=src@, absolute paths) is path-only too and is
    -- now excluded, so equivalent sessions spelled @-i src@,
    -- @-isrc@ or @-i=src@ derive ONE epoch and hit
    -- deterministically instead of partitioning on spelling. The
    -- two semantic lookalikes stay in the epoch (fail closed):
    -- @-imacros@ (and any @-imacros*@ prefix form, whose argument
    -- is preprocessor input) and the exact @-interactive@ flag.
    -- A bare trailing @-i@ (path-list reset, semantic) also stays.
    epochFlags [] = []
    epochFlags ("-i" : _arg : rest) = epochFlags rest
    epochFlags (f : rest)
      | isAttachedInclude f = epochFlags rest
      | otherwise = f : epochFlags rest
    isAttachedInclude f@('-' : 'i' : _c : _)
      | f == "-interactive" = False
      | hasMacrosPrefix (drop 2 f) = False
      | otherwise = True
    isAttachedInclude _ = False
    hasMacrosPrefix ('m' : 'a' : 'c' : 'r' : 'o' : 's' : _) = True
    hasMacrosPrefix _ = False

hasherConfigOf :: DriverConfig -> Set String -> HasherConfig
hasherConfigOf cfg home = defaultHasherConfig
  { hcNominalTags = dcNominalTags cfg
  , hcHomeModules = home
  , hcEpoch = driverSemEpoch cfg
  , hcUnfolding = "std"
  }

homeOf :: [(ModSummary, ModGuts)] -> Set String
homeOf pairs = Set.fromList
  [moduleNameString (G.ms_mod_name ms) | (ms, _) <- pairs]

-- | Hash every file's 'CoreProgram' (no cache interaction): returns
-- per-module hashes in dependency order.
hashCoreFiles :: DriverConfig -> [FilePath] -> IO (Either String [ModuleHash])
hashCoreFiles cfg files = do
  desugared <- runDesugar cfg files
  case desugared of
    Left e -> return (Left e)
    Right pairs ->
      let home = homeOf pairs
          hcfg = hasherConfigOf cfg home
      in return (go home hcfg emptyPkgState (topoOrder pairs))
  where
    go _ _ _ [] = Right []
    go home hcfg st ((ms, guts) : rest) =
      case hashModule hcfg home st (ms, guts) of
        Left e -> Left e
        Right (st', thashes, shashes, _) ->
          case go home hcfg st' rest of
            Left e -> Left e
            Right mhs -> Right (mkModuleHash ms thashes shashes : mhs)

mkModuleHash :: ModSummary -> [TyConSccHash] -> [SccHash] -> ModuleHash
mkModuleHash ms thashes shashes = ModuleHash
  { mhModule = moduleNameString (G.ms_mod_name ms)
  , mhFile = fromMaybe "" (ml_hs_file (ms_location ms))
  , mhTyCons = thashes
  , mhSccs = shashes
  }

-- ------------------------------------------------------------ cached package graph

-- | Compile a multi-module package graph with 'CoreSemCache' lookup:
-- cache hits reuse summaries in dependency order, misses synthesize
-- entries (hook, then memory + atomic disk insert).
compilePackageGraph :: DriverConfig -> [FilePath] -> IO (Either String PackageGraphResult)
compilePackageGraph cfg files = do
  desugared <- runDesugar cfg files
  case desugared of
    Left e -> return (Left e)
    Right pairs -> do
      -- Epoch-bound cache: the epoch derives from this config, so
      -- flag\/toolchain drift partitions memory and salted hashes.
      cache <- newCoreSemCacheEpoch (driverSemEpoch cfg) (dcCacheDir cfg)
        defaultMaxEntries defaultMaxBytes
      let home = homeOf pairs
          hcfg = hasherConfigOf cfg home
          mods = [moduleNameString (G.ms_mod_name ms) | (ms, _) <- pairs]
      go home hcfg cache mods emptyPkgState (topoOrder pairs)
  where
    go _ _ _ mods st [] =
      return (Right (PackageGraphResult
        { pgrModules = mods
        , pgrOutcomes = reverse (psOutcomes st)
        , pgrExportEnv = psValEnv st
        }))
    go home hcfg cache mods st ((ms, guts) : rest) = do
      case hashModule hcfg home st (ms, guts) of
        Left e -> return (Left e)
        Right (st', _thashes, shashes, rhsMap) -> do
          outs <- mapM (cacheScc cache cfg modName rhsMap) shashes
          case sequence outs of
            Left e -> return (Left e)
            Right outcomes ->
              let st'' = st' { psOutcomes = reverse outcomes ++ psOutcomes st' }
              in go home hcfg cache mods st'' rest
      where
        modName = moduleNameString (G.ms_mod_name ms)

-- | Look up every slot of one value SCC: hits reuse the stored
-- summary, misses synthesize @{OptFacts, Unfolding}@, run the hook
-- and insert (memory + atomic disk).
cacheScc
  :: CoreSemCache
  -> DriverConfig
  -> String
  -> Map Word64 CoreExpr
  -> SccHash
  -> IO (Either String SccOutcome)
cacheScc cache cfg modName rhsMap sh = do
  let h = shSem sh
      members = shMembers sh
      occOf v = occNameString (getOccName (varName v))
      unfOf v = fromMaybe BS.empty (lookupUnf v)
      unfMap = Map.fromList
        [(getKey (varUnique v), u) | (v, u) <- shUnfoldings sh]
      lookupUnf v = Map.lookup (getKey (varUnique v)) unfMap
  slots <- forM members $ \(v, i) -> do
    hit <- lookupSemCache cache h i
    case hit of
      Just _ -> return (Right (occOf v, i, True))
      Nothing -> case Map.lookup (getKey (varUnique v)) rhsMap of
        Nothing -> return (Left ("member RHS missing: " ++ modName ++ "." ++ occOf v))
        Just rhs -> do
          (mMstg, receipts) <- case dcHook cfg of
            Nothing -> return (Nothing, [])
            Just hk -> hk modName (occOf v) h i
          let entry = SemSummaryEntry
                { semHash = h
                , semProjIdx = i
                , semFacts = synthOptFacts rhs (unfOf v)
                , semUnfolding = unfOf v
                , semMstg = mMstg
                , semReceipts = receipts
                }
              syms =
                [ s
                | s <- shSymbols sh
                , symProj s == i
                , symSem s == h
                ]
          insertSemCache cache entry syms
          return (Right (occOf v, i, False))
  case sequence slots of
    Left e -> return (Left e)
    Right ss -> return (Right SccOutcome
      { soModule = modName
      , soMembers = sortStrings [o | (o, _, _) <- ss]
      , soSem = h
      , soSlots = [(o, i) | (o, i, _) <- ss]
      , soCached = all (\(_, _, c) -> c) ss
      })
  where
    sortStrings = sortBy compare

-- ------------------------------------------------------------ receipt verification

-- | Look up one cached entry by hex hash (disk level included).
-- Legacy unstamped read: accepts entries with any (or no) epoch
-- stamp. Prefer 'verifyReceiptEpoch' for INV-COMP-008 checking.
verifyReceipt :: FilePath -> String -> Int -> IO (Either String SemSummaryEntry)
verifyReceipt cacheDir hex proj = case hash256FromHex hex of
  Left e -> return (Left e)
  Right h -> do
    m <- readEntryDisk cacheDir h proj
    case m of
      Nothing -> return (Left "entry not found on disk")
      Just (e, _) -> return (Right e)

-- | Epoch-checked receipt lookup (INV-COMP-008): the on-disk
-- entry's stamp must equal @epoch@ exactly. Entries written by
-- 'compilePackageGraph' carry the instance stamp
-- @driverSemEpoch cfg@ (W290g10: the cache stamps its bound
-- epoch, not 'defaultSemEpoch'); plain 'insertSemCache' entries
-- from a 'newCoreSemCache' carry 'defaultSemEpoch'. Missing or
-- mismatched stamps, a negative projection index, and malformed
-- hex all fail closed.
verifyReceiptEpoch :: Word64 -> FilePath -> String -> Int -> IO (Either String SemSummaryEntry)
verifyReceiptEpoch epoch cacheDir hex proj
  | proj < 0 = return (Left "projIdx: need non-negative")
  | otherwise = case hash256FromHex hex of
      Left e -> return (Left e)
      Right h -> do
        m <- readEntryDiskEpoch cacheDir epoch h proj
        case m of
          Nothing -> return (Left "entry not found on disk for epoch")
          Just (e, _) -> return (Right e)

-- ------------------------------------------------------------ CLI

driverUsage :: String
driverUsage = intercalate "\n"
  [ "coresem-driver (--hash-core | --compile-graph --cache-dir DIR | --verify-receipt) [options] FILES..."
  , "  --hash-core [--ghc-libdir DIR] [--hi-dir DIR] [--nominal-tag Mod.TyCon]... FILE..."
  , "  --compile-graph --cache-dir DIR [--ghc-libdir DIR] [--hi-dir DIR] FILE..."
  , "  --verify-receipt --cache-dir DIR HEX PROJIDX"
  ]

-- | Common CLI flags shared by the subcommands. A flag missing its
-- argument is a hard 'Left' (W291g02): the old fall-through treated
-- a trailing @--ghc-libdir@ as an input filename and failed later
-- inside the GHC session with an unrelated message.
parseCommon :: [String] -> Either String (DriverConfig, [String])
parseCommon = go defaultDriverConfig
  where
    go cfg [] = Right (cfg, [])
    go cfg ("--ghc-libdir" : d : rest) = go (cfg { dcGhcLibdir = d }) rest
    go cfg ("--hi-dir" : d : rest) = go (cfg { dcHiDir = Just d }) rest
    go cfg ("--cache-dir" : d : rest) = go (cfg { dcCacheDir = Just d }) rest
    go cfg ("--nominal-tag" : t : rest) =
      go (cfg { dcNominalTags = Set.insert t (dcNominalTags cfg) }) rest
    go cfg (f : rest)
      | f `elem` knownValueFlags = Left (f ++ " requires an argument")
      | otherwise = case go cfg rest of
          Right (cfg', fs) -> Right (cfg', f : fs)
          Left e -> Left e
    knownValueFlags = ["--ghc-libdir", "--hi-dir", "--cache-dir", "--nominal-tag"]

-- | CLI entry point: @--hash-core@, @--compile-graph --cache-dir DIR@,
-- @--verify-receipt@.
driverMain :: [String] -> IO ()
driverMain args = case args of
  ("--hash-core" : rest) -> do
    (cfg, files) <- case parseCommon rest of
      Left e -> usageFail e
      Right cf -> return cf
    when (null files) (usageFail "no input files")
    r <- hashCoreFiles cfg files
    case r of
      Left e -> dieErr e
      Right mhs -> forM_ mhs $ \mh ->
        forM_ (mhSccs mh) $ \sh ->
          forM_ (shMembers sh) $ \(v, i) ->
            putStrLn (mhModule mh ++ " " ++ occOf v ++ " " ++ show i ++ " " ++ hash256Hex (shSem sh))
  ("--compile-graph" : rest) -> do
    (cfg, files) <- case parseCommon rest of
      Left e -> usageFail e
      Right cf -> return cf
    when (null files) (usageFail "no input files")
    when (dcCacheDir cfg == Nothing) (usageFail "--cache-dir is required")
    r <- compilePackageGraph cfg files
    case r of
      Left e -> dieErr e
      Right res -> do
        forM_ (pgrOutcomes res) $ \o ->
          putStrLn ((if soCached o then "HIT " else "MISS ") ++ soModule o ++ " "
            ++ intercalate "," (soMembers o) ++ " " ++ hash256Hex (soSem o))
        putStrLn ("cached=" ++ show (length (cachedSccs res))
          ++ " recompiled=" ++ show (length (recompiledSccs res)))
  ("--verify-receipt" : rest) -> do
    (cfg, positional) <- case parseCommon rest of
      Left e -> usageFail e
      Right cf -> return cf
    case (dcCacheDir cfg, positional) of
      (Just dir, [hex, projS]) -> case cliProj projS of
        Just proj -> do
          -- Epoch-checked (W290g10): the CLI flags above must
          -- reproduce the compile-time 'driverSemEpoch', or the
          -- receipt is refused fail-closed.
          r <- verifyReceiptEpoch (driverSemEpoch cfg) dir hex proj
          case r of
            Left e -> dieErr e
            Right e -> do
              let f = semFacts e
              putStrLn ("arity=" ++ show (factArity f)
                ++ " isWhnf=" ++ show (factIsWhnf f)
                ++ " inlineSize=" ++ show (factInlineSize f))
              putStrLn ("mstg=" ++ show (semMstg e))
              forM_ (semReceipts e) $ \rc ->
                putStrLn ("receipt " ++ receiptProperty rc
                  ++ " seed=" ++ show (receiptSeed rc)
                  ++ " tests=" ++ show (receiptNumTests rc)
                  ++ " passed=" ++ show (receiptPassed rc))
        Nothing -> usageFail "PROJIDX must be a non-negative decimal integer"
      _ -> usageFail "--verify-receipt --cache-dir DIR HEX PROJIDX"
  _ -> usageFail "expected --hash-core | --compile-graph | --verify-receipt"
  where
    -- Strict CLI projIdx (W291g02): unsigned ASCII decimal in 'Int'
    -- range only. Bare 'reads' accepted hex (@0x10@), signs and
    -- surrounding spaces, and wrapped overflow modulo 2^64.
    cliProj s
      | null s || not (all isDigit s) = Nothing
      | otherwise = case reads s :: [(Integer, String)] of
          [(n, "")] | n <= toInteger (maxBound :: Int) -> Just (fromIntegral n)
          _ -> Nothing
      where
        isDigit c = c >= '0' && c <= '9'
    occOf v = occNameString (getOccName (varName v))
    dieErr e = hPutStrLn stderr ("coresem-driver: " ++ e) >> exitFailure
    usageFail e = hPutStrLn stderr ("coresem-driver: " ++ e ++ "\n" ++ driverUsage) >> exitFailure

-- | 'main' reads 'getArgs' and runs 'driverMain'. Build the CLI with
-- @-main-is CoreSemDriver.main@.
main :: IO ()
main = getArgs >>= driverMain

