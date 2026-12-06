-- SPDX-License-Identifier: Apache-2.0
-- | Lower a typechecked unit-wide 'DeclSCC' graph directly to a
-- lint-clean 'MstgModule', preserving per-SCC 'H_sem' and 'H_mstg'
-- content hashes.
--
-- The frontend ('ParallelUnitParser', 'UnitSymbolResolver',
-- 'DeclSccGraph', 'HindleyMilnerTc') dissolves file boundaries: a
-- cross-file cycle such as @FileA.TreeA \<-\> FileB.TreeB@ or
-- @FileA.evenN \<-\> FileB.oddN@ forms one 'DeclSCC' with zero
-- @.hs-boot@ files. This module lowers every full-graph value SCC to
-- 'MstgBind's, every type to 'MstgDataCon'\/'MstgTyCon' entries, and
-- verifies the result with 'MstgLint.lintModule'.
--
-- File-split invariance: global 'MstgIdent's carry the occurrence name
-- only (never the defining module or file), 'MstgModule' header fields
-- are fixed constants, constructor tags come from sorted occurrence
-- order, and both canonical hash encodings name only occurrence names.
-- Moving a declaration between files therefore preserves 'H_sem',
-- 'H_mstg', and every emitted target binary byte-for-byte, provided
-- occurrence names stay unit-unique (duplicates are refused loudly).
--
-- Supported surface subset (loud refusal outside it): integer and
-- boolean literals, the arithmetic\/comparison operators
-- @+ - * == \/= < \<= > >= \@ (lowered to the matching @*@#@ primops),
-- application, @if@, @case@ (variable, wildcard, literal, boolean and
-- constructor patterns, including nested constructor patterns and
-- literal or boolean fields inside constructors, in both @case@
-- expressions and multi-clause bindings; See Note [Nested Constructor Pattern Desugaring]),
-- as-patterns @x\@p@ (See Note [As-Pattern Desugaring]),
-- non-recursive @let@ (lowered to nested
-- single-binding @MLet False@ groups; local @let rec@ is refused loudly
-- and recursion must live in top-level @MBindGroup True@ groups),
-- top-level (possibly mutually recursive) function bindings, nullary
-- integer CAFs (referenced through generated nullary calls, never bare
-- global @MVar@s), and user algebraic data types with integer or
-- nested-ADT fields. Nested lambdas and Template Haskell splices are
-- refused loudly. Every local binder carries its exact 'MstgRep'
-- (@int@ for @Int@\/@Bool@\/@Char@, @ref:\<TyCon\>@ for ADT positions)
-- so 'MstgLint', 'MstgToWasmGc', and all native backends agree.
module DeclSccToMstg
  ( DeclUnit (..)
  , SccWork (..)
  , LowerError (..)
  , compileDeclUnit
  , compileModules
  , compileModulesIO
  , renderLowerError
  , sccHsem
  , sccHmstg
  , globalIdentFor
  , renderTy
  , renderRExpr
  ) where

import Control.Monad (foldM, when)
import Data.Char (ord)
import Data.List (intercalate, sort, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.ByteString.Char8 as BSC
import Numeric (showHex)

import SurfaceSyntax
import ParallelUnitParser (ParseError (..), parseUnitParallel)
import UnitSymbolResolver
import DeclSccGraph
import DeclSccReproWaves (checkCutWavesPar, checkCutWavesSeq, weSchemes)
import HindleyMilnerTc hiding (MVar, MCon, MApp)
import qualified HindleyMilnerTc as HTc
import MstgAst
import MstgLint (lintModule)
import qualified MstgCasHasher as Cas

-- ------------------------------------------------------------ errors

-- | A lowering failure naming the offending declaration and reason.
data LowerError = LowerError
  { leDecl :: String
  , leMsg :: String
  } deriving (Eq, Show)

renderLowerError :: LowerError -> String
renderLowerError e = leDecl e ++ ": " ++ leMsg e

-- ------------------------------------------------------------ global naming
-- Occurrence-only identities: file-split invariant by construction.

unitTag :: String
unitTag = "declscc"

-- | Dissolved-unit module tag carried by every global identity. The unit
-- is dissolved across files, so the module is a fixed constant (never a
-- source file or module name): occurrence names stay the only
-- file-varying part and file-split invariance is preserved. 'MstgLint'
-- requires every global reference to carry a module, so the constant
-- must be present (not 'Nothing').
modTag :: String
modTag = "Unit"

-- | Global function\/CAF identity for an occurrence name.
globalIdentFor :: String -> MstgIdent
globalIdentFor occ = MstgIdent (Just unitTag) (Just modTag) "v" occ Nothing Nothing

conIdentFor :: String -> MstgIdent
conIdentFor con = MstgIdent (Just unitTag) (Just modTag) "c" con Nothing Nothing

tyIdentFor :: String -> MstgIdent
tyIdentFor ty = MstgIdent (Just unitTag) (Just modTag) "t" ty Nothing Nothing

intRep :: MstgRep
intRep = MstgRep "int"

ptrRep :: MstgRep
ptrRep = MstgRep "ptr"

-- | Lowering environment: the resolved unit plus the exact
-- representation of every top-level value (its scheme result rep) and
-- of every constructor (parent tycon plus per-field reps). All binder
-- reps in the emitted module are drawn from here, so 'MstgLint',
-- 'MstgToWasmGc', and every native backend agree on every position.
data LowerEnv = LowerEnv
  { leUnit :: ResolvedUnit
  , leSchemes :: Map QName Scheme
  , leTopRep :: Map QName MstgRep
  , leConParent :: Map String String
  , leConFields :: Map String [MstgRep]
  } deriving (Show)

-- | Representation of a surface constructor-field type: integers ride
-- the @int@ lane, every other named type rides its @ref:\<TyCon\>@ lane
-- (occurrence name). Anything else keeps the legacy @ptr@ spelling,
-- which downstream backends refuse loudly (fail closed).
repOfTy :: Ty -> MstgRep
repOfTy ty = case ty of
  TCon n | dropQual n == "Int" -> intRep
  TCon n | dropQual n == "Bool" -> intRep
  TCon n | dropQual n == "Char" -> intRep
  TCon n -> MstgRep ("ref:" ++ dropQual n)
  _ -> ptrRep

-- | Representation of a checked monotype. Polymorphic, higher-order,
-- list, and applied positions are outside the six-target subset and
-- are refused loudly (never silently given the @int@ lane).
monoRep :: QName -> MonoTy -> Either LowerError MstgRep
monoRep q ty = case ty of
  HTc.MCon n
    | n == "Int" || n == "Bool" || n == "Char" -> Right intRep
    | "@skolem:" `isPrefixOf'` n ->
        Left (LowerError (show q) ("polymorphic rep out of slice: " ++ n))
    | otherwise -> Right (MstgRep ("ref:" ++ n))
  HTc.MVar _ -> Left (LowerError (show q) "polymorphic rep out of slice")
  HTc.MFun _ _ -> Left (LowerError (show q) "higher-order rep out of slice")
  HTc.MList _ -> Left (LowerError (show q) "list rep out of slice")
  HTc.MApp _ _ -> Left (LowerError (show q) "applied type rep out of slice")
  where
    isPrefixOf' pre str = take (length pre) str == pre

-- | Split a monotype function spine into argument types and result.
splitFun :: MonoTy -> ([MonoTy], MonoTy)
splitFun (HTc.MFun a b) = let (as, r) = splitFun b in (a : as, r)
splitFun t = ([], t)

-- | Build the lowering environment from the resolved unit and its
-- checked schemes. Every value needs a scheme (post-typecheck
-- invariant); constructor tables skip wired-in types and synonyms.
lowerEnvOf :: ResolvedUnit -> Map QName Scheme -> Either LowerError LowerEnv
lowerEnvOf ru schemes = do
  topRep <- Map.traverseWithKey schemeValueRep (ruValues ru)
  let declared =
        Map.toList (Map.filterWithKey (\q _ -> fst q /= "*prim*") (ruTypes ru))
  conPairs <- concat <$> mapM conReps declared
  return LowerEnv
    { leUnit = ru
    , leSchemes = schemes
    , leTopRep = topRep
    , leConParent = Map.fromList [(c, t) | (c, t, _) <- conPairs]
    , leConFields = Map.fromList [(c, reps) | (c, _, reps) <- conPairs]
    }
  where
    schemeValueRep :: QName -> ResVal -> Either LowerError MstgRep
    schemeValueRep q _ = case Map.lookup q schemes of
      Nothing -> Left (LowerError (show q) "missing checked scheme")
      Just (Forall _ mono) -> monoRep q (snd (splitFun mono))
    conReps :: (QName, ResType) -> Either LowerError [(String, String, [MstgRep])]
    conReps (q, rt) = case rtKind rt of
      TkSynonym _ -> Right []
      _ -> Right [(c, snd q, map repOfTy argTys) | (c, argTys) <- rtCons rt]

-- ------------------------------------------------------------ SCC work

-- | One full-graph value SCC with its content hashes and lowering.
data SccWork = SccWork
  { swMembers :: [QName]
  -- ^ Sorted member qualified names.
  , swKey :: String
  -- ^ Deterministic SCC key: @scc:occ1+occ2@ (occurrence names only).
  , swHsem :: String
  -- ^ Hex 'H_sem': canonical surface encoding hashed with OS SHA-256.
  , swHmstg :: String
  -- ^ Hex 'H_mstg': canonical lowered-bind encoding hashed likewise.
  , swBinds :: [MstgBind]
  -- ^ Lowered top-level bindings (one per member, sorted by occurrence).
  } deriving (Show)

-- | A fully compiled unit: the dissolved frontend products, the
-- lint-clean module, per-SCC work, schemes, and layer depths.
data DeclUnit = DeclUnit
  { duModules :: [Module]
  , duResolved :: ResolvedUnit
  , duFullSccs :: [[QName]]
  , duCutDepth :: Int
  , duFullDepth :: Int
  , duTypeSccCount :: Int
  , duValueSccCount :: Int
  , duSchemes :: Map QName Scheme
  , duSccWork :: [SccWork]
  , duModule :: MstgModule
  } deriving (Show)

-- ------------------------------------------------------------ H_sem encoding

-- | Render one surface type (module-independent: occurrence names only).
renderTy :: Ty -> String
renderTy ty = case ty of
  TVar n -> "v(" ++ n ++ ")"
  TCon n -> "c(" ++ dropQual n ++ ")"
  TApp a b -> "@(" ++ renderTy a ++ " " ++ renderTy b ++ ")"
  TFun a b -> "->(" ++ renderTy a ++ " " ++ renderTy b ++ ")"
  TList a -> "[" ++ renderTy a ++ "]"
  TForall vs b -> "A(" ++ unwords vs ++ "." ++ renderTy b ++ ")"

dropQual :: String -> String
dropQual n = case break (== '.') n of
  (_, []) -> n
  (_, _ : rest) -> dropQual rest

-- | Render one resolved expression canonically. Intra-SCC references
-- become @MutualRef\<i\>@ slots over the SCC's sorted occurrence
-- order; external references name occurrence names only.
renderRExpr :: Set String -> Map String Int -> RExpr -> String
renderRExpr _ _ (RLocal n) = "L(" ++ n ++ ")"
renderRExpr _ intra (RVar q) =
  case Map.lookup (qnameOcc q) intra of
    Just i -> "MutualRef(" ++ show i ++ ")"
    Nothing -> "ExtRef(" ++ qnameOcc q ++ ")"
renderRExpr _ _ (RCon c) = "Con(" ++ c ++ ")"
renderRExpr _ _ (RLit l) = "Lit(" ++ renderLit l ++ ")"
renderRExpr s intra (RApp f x) =
  "App(" ++ renderRExpr s intra f ++ " " ++ renderRExpr s intra x ++ ")"
renderRExpr s intra (RInfix op a b) =
  "Infix(" ++ op ++ " " ++ renderRExpr s intra a ++ " " ++ renderRExpr s intra b ++ ")"
renderRExpr s intra (RLam ns b) =
  "Lam(" ++ unwords ns ++ "." ++ renderRExpr s intra b ++ ")"
renderRExpr s intra (RLet bs b) =
  "Let(" ++ unwords [n ++ "=" ++ renderRExpr s intra e | (n, e) <- bs]
    ++ "." ++ renderRExpr s intra b ++ ")"
renderRExpr s intra (RCase scrut alts) =
  "Case(" ++ renderRExpr s intra scrut ++ "."
    ++ intercalate "|" [renderRPat p ++ "=>" ++ renderRExpr s intra e | (p, e) <- alts] ++ ")"
renderRExpr s intra (RIf c t e) =
  "If(" ++ renderRExpr s intra c ++ " " ++ renderRExpr s intra t ++ " " ++ renderRExpr s intra e ++ ")"
renderRExpr _ intra (RSplice q) =
  case Map.lookup (qnameOcc q) intra of
    Just i -> "SpliceRef(" ++ show i ++ ")"
    Nothing -> "SpliceExt(" ++ qnameOcc q ++ ")"

renderRPat :: RPat -> String
renderRPat pat = case pat of
  RPVar n -> "P(" ++ n ++ ")"
  RPWild -> "P(_)"
  RPLit i -> "P#" ++ show i
  RPBool b -> "P?" ++ show b
  RPCon c ps -> "PC(" ++ c ++ " " ++ unwords (map renderRPat ps) ++ ")"
  RPAs n p -> "PA(" ++ n ++ " " ++ renderRPat p ++ ")"

renderLit :: Lit -> String
renderLit lit = case lit of
  LInt i -> show i
  LBool b -> show b
  LChar c -> show c
  LString str -> show str

-- | Canonical surface renderers, shared with the granular declaration
-- cutoff. Per-declaration interface\/body ABI hashes reuse exactly
-- these encodings, so split hashes agree byte-for-byte with the
-- SCC-level 'sccHsem' they refine.
-- See Note [Granular Decl-SCC Cutoff] in 'DeclSccGranularCutoff'.
--
-- | Canonical 'H_sem' of one full-graph value SCC (hex SHA-256 over
-- the occurrence-sorted canonical surface encoding).
sccHsem :: ResolvedUnit -> [QName] -> String
sccHsem ru members =
  let occs = sort (map qnameOcc members)
      intra = Map.fromList (zip occs [0 :: Int ..])
      sccSet = Set.fromList occs
      renderMember q = case Map.lookup q (ruValues ru) of
        Nothing -> qnameOcc q ++ ":<missing>"
        Just rv ->
          qnameOcc q ++ ":"
            ++ maybe "_" renderTy (rvSig rv) ++ "="
            ++ renderRExpr sccSet intra (rvBody rv)
      body = intercalate "\n" (map renderMember (sortOn qnameOcc members))
  in Cas.hashToHex (Cas.hashRaw (BSC.pack body))

-- | Canonical 'H_mstg' of one lowered SCC (hex SHA-256 over the
-- occurrence-sorted lowered-bind rendering).
sccHmstg :: [MstgBind] -> String
sccHmstg binds =
  Cas.hashToHex (Cas.hashRaw (BSC.pack (intercalate "\n" (map renderBind binds))))

renderBind :: MstgBind -> String
renderBind (MstgBind binder rhs) =
  "bind(" ++ miName (binderIdent binder) ++ " " ++ renderRhs rhs ++ ")"
  where
    renderRhs (MClosure _ _ _ args body _ _) =
      unwords (map (miName . binderIdent) args) ++ "="
        ++ renderMExpr body
    renderRhs (MConRhs tag con args _) =
      "conrhs(" ++ tag ++ " " ++ miName con ++ " "
        ++ unwords (map renderMArg args) ++ ")"
    renderRhs (MThunk body) = "thunk(" ++ renderMExpr body ++ ")"
    renderRhs (MSingleEntry body) = "single(" ++ renderMExpr body ++ ")"
    renderRhs (MSelector i con arg) =
      "sel(" ++ show i ++ " " ++ miName con ++ " " ++ renderMArg arg ++ ")"

renderMExpr :: MstgExpr -> String
renderMExpr expr = case expr of
  MApp f args -> "App(" ++ miName f ++ " " ++ unwords (map renderMArg args) ++ ")"
  MVar i -> "V(" ++ miName i ++ ")"
  MLit l -> "Lit(" ++ show l ++ ")"
  MCon c args -> "Con(" ++ miName c ++ " " ++ unwords (map renderMArg args) ++ ")"
  MOp op args _ _ -> "Op(" ++ show op ++ " " ++ unwords (map renderMArg args) ++ ")"
  MCase s b _ alts ->
    "Case(" ++ renderMExpr s ++ "." ++ miName (binderIdent b) ++ "."
      ++ intercalate "|" (map renderMAlt alts) ++ ")"
  MLet _ bs b ->
    "Let(" ++ unwords (map renderBind bs) ++ "." ++ renderMExpr b ++ ")"
  MLetNoEscape _ bs b ->
    "LetNE(" ++ unwords (map renderBind bs) ++ "." ++ renderMExpr b ++ ")"
  MTick t b -> "Tick(" ++ t ++ "." ++ renderMExpr b ++ ")"
  MDirectCall f args _ -> "DCall(" ++ miName f ++ " " ++ unwords (map renderMArg args) ++ ")"
  MPureRecCall f args n _ ->
    "PCall(" ++ miName f ++ " " ++ unwords (map renderMArg args) ++ "@" ++ show n ++ ")"
  MUnboxedReturn c args -> "URet(" ++ miName c ++ " " ++ unwords (map renderMArg args) ++ ")"
  MAllocCon _ c args -> "Alloc(" ++ miName c ++ " " ++ unwords (map renderMArg args) ++ ")"
  MAllocSelector i c a -> "Sel(" ++ show i ++ " " ++ miName c ++ " " ++ renderMArg a ++ ")"
  MSpeculativeEval n a b -> "Spec(" ++ show n ++ " " ++ renderMExpr a ++ " " ++ renderMExpr b ++ ")"
  MRegionVirtualCon c args -> "Virt(" ++ miName c ++ " " ++ unwords (map renderMArg args) ++ ")"
  MTmcLoop {} -> "TmcLoop"
  MManagedSlice a b c -> "Slice(" ++ renderMArg a ++ renderMArg b ++ renderMArg c ++ ")"
  MSimdCountedLoop {} -> "SimdLoop"
  MMakeHaskellWeak {} -> "Weak"
  MChargeBytes n b -> "Charge(" ++ show n ++ " " ++ renderMExpr b ++ ")"

renderMArg :: MstgArg -> String
renderMArg arg = case arg of
  MVarArg i -> miName i
  MLitArg l -> show l

renderMAlt :: MstgAlt -> String
renderMAlt (MstgAlt con bs rhs) =
  show con ++ "(" ++ unwords (map (miName . binderIdent) bs) ++ ")=>" ++ renderMExpr rhs

-- ------------------------------------------------------------ pipeline

-- | Compile one unit's sources end to end: parse, resolve, typecheck
-- in cut-point wave order, lower every full-graph SCC, lint the
-- assembled module. Occurrence names must be unit-unique. The worker
-- count selects the wave checker: @1@ runs the sequential reference
-- while @N > 1@ checks every wave's cut-point SCCs on the
-- deterministic parallel pool ('DeclSccReproWaves.checkCutWavesPar').
-- Both schedules seal bit-for-bit identical schemes, digests, and
-- modules; See Note [Reproducible -jN Waves] in 'DeclSccReproWaves'.
compileDeclUnit :: Int -> [(String, String)] -> IO (Either String DeclUnit)
compileDeclUnit jobs files = do
  parsed <- parseUnitParallel files
  case sequence parsed of
    Left err -> return (Left ("parse: " ++ peFile err ++ ": " ++ peMsg err))
    Right mods -> compileModulesIO (max 1 jobs) mods

-- | Compile already-parsed modules with an explicit worker count:
-- @1@ is the sequential reference, @N > 1@ the deterministic
-- parallel wave schedule. See Note [Reproducible -jN Waves] in
-- 'DeclSccReproWaves'.
compileModulesIO :: Int -> [Module] -> IO (Either String DeclUnit)
compileModulesIO jobs mods = case resolveUnit mods of
  Left errs ->
    return (Left ("resolve: " ++ intercalate "; " (map renderResErr errs)))
  Right ru -> case buildTcEnv ru of
    Left tcErr ->
      return (Left ("tc-env: " ++ show (tcDecl tcErr) ++ ": " ++ tcMsg tcErr))
    Right env ->
      let fullGraph = valueGraphFull ru
          cutGraph = valueGraphCut ru
          fullSccs = sccsOf fullGraph
          layers = sccLayers cutGraph
      in do
        eSchemes <- case jobs <= 1 of
          True -> return (checkCutWavesSeq env ru layers)
          False -> fmap (fmap weSchemes) (checkCutWavesPar jobs env ru layers)
        case eSchemes of
          Left tcErr ->
            return (Left ("typecheck: " ++ show (tcDecl tcErr) ++ ": " ++ tcMsg tcErr))
          Right schemes -> return (assembleUnit mods ru env fullSccs schemes)

-- | Compile already-parsed modules end to end: resolve, typecheck
-- in cut-point wave order, lower every full-graph SCC, lint the
-- assembled module. This is the 'GHC.Parser' entry point: feed it
-- modules extracted by 'GhcParserExtractor' to compile real Haskell
-- 2010 \/ GHC2021 multi-file units with zero @.hs-boot@ files.
-- Occurrence names must be unit-unique.
compileModules :: [Module] -> Either String DeclUnit
compileModules mods = case resolveUnit mods of
  Left errs ->
    Left ("resolve: " ++ intercalate "; " (map renderResErr errs))
  Right ru -> case buildTcEnv ru of
    Left tcErr ->
      Left ("tc-env: " ++ show (tcDecl tcErr) ++ ": " ++ tcMsg tcErr)
    Right env ->
      let fullGraph = valueGraphFull ru
          cutGraph = valueGraphCut ru
          fullSccs = sccsOf fullGraph
          layers = sccLayers cutGraph
      in case checkCutWavesSeq env ru layers of
        Left tcErr ->
          Left ("typecheck: " ++ show (tcDecl tcErr) ++ ": " ++ tcMsg tcErr)
        Right schemes -> assembleUnit mods ru env fullSccs schemes

renderResErr :: ResError -> String
renderResErr e = reMod e ++ ": " ++ reMsg e

-- | Shared assembly tail: instance coherence, lowering, lint, and the
-- sealed 'DeclUnit'. Identical for the sequential reference and every
-- parallel worker count, so @-j1@ and @-jN@ seal the same unit.
assembleUnit :: [Module] -> ResolvedUnit -> TcEnv -> [[QName]]
             -> Map QName Scheme -> Either String DeclUnit
assembleUnit mods ru env fullSccs schemes =
  case checkInstanceMethods env schemes of
    Left tcErr ->
      Left ("instance: " ++ show (tcDecl tcErr) ++ ": " ++ tcMsg tcErr)
    Right _ -> case lowerUnit ru schemes fullSccs of
      Left lerr -> Left ("lower: " ++ renderLowerError lerr)
      Right (sccWorks, cons, tycons) ->
        let mm = MstgModule
              { mstgUnit = unitTag
              , mstgName = "Unit"
              , mstgTarget = "declscc-mstg-3.0"
              , mstgJstgVersion = mstgVersion
              , mstgHeader = []
              , mstgAdvisory = []
              , mstgDataCons = cons
              , mstgTyCons = tycons
              , mstgExternals = []
              , mstgItems = [MBindGroup (length (swMembers w) > 1) (swBinds w) | w <- sccWorks]
              }
        in case lintModule mm of
          Left errs ->
            Left ("lint: " ++ intercalate "; " (take 5 (map show errs)))
          Right _ -> Right DeclUnit
            { duModules = mods
            , duResolved = ru
            , duFullSccs = fullSccs
            , duCutDepth = typecheckDepth ru
            , duFullDepth = condensationDepth (valueGraphFull ru)
            , duTypeSccCount = length (sccsOf (either (const Map.empty) id (typeSccGraph ru)))
            , duValueSccCount = length fullSccs
            , duSchemes = schemes
            , duSccWork = sccWorks
            , duModule = mm
            }

-- ------------------------------------------------------------ lowering

-- | Lowering scope: local name to binder plus its exact rep, plus a
-- fresh-ordinal counter. Ordinals are threaded linearly through every
-- lowering function (never discarded), so every binder in one member is
-- unique; shadowing rebinds the name to the newer (unique) ident.
data LowerSt = LowerSt
  { lsScope :: Map String MstgIdent
  , lsRep :: Map String MstgRep
  , lsFresh :: Integer
  } deriving (Show)

freshLocal :: String -> LowerSt -> (MstgIdent, LowerSt)
freshLocal base st =
  let k = lsFresh st
      ident = MstgIdent Nothing Nothing "v" base Nothing (Just k)
  in (ident, st { lsFresh = k + 1 })

freshBinder :: String -> MstgRep -> LowerSt -> (MstgBinder, LowerSt)
freshBinder base rep st =
  let (ident, stNext) = freshLocal base st
  in (MstgBinder ident [rep] Nothing, stNext)

-- | Allocate binders with exact reps, extending the scope and rep
-- maps. Duplicate names in one group are refused; shadowing an outer
-- binder rebinds the name to a fresh (unique) ident, which is sound.
-- Duplicates are found by one counting pass (leftmost duplicate
-- reported, exactly as before), not by an 'elem' scan per binder.
-- See Note [B3 DeclSCC Perf] in 'DeclSccGraph'.
freshBinders :: [(Name, MstgRep)] -> LowerSt -> Either LowerError ([MstgBinder], LowerSt)
freshBinders pairs st =
  let counts = Map.fromListWith (+) [(n, 1 :: Int) | (n, _) <- pairs]
  in case [n | (n, _) <- pairs, Map.findWithDefault 0 n counts > 1] of
    (dupe : _) -> Left (LowerError dupe "duplicate binder in group")
    [] -> alloc pairs st
  where
    alloc [] s = Right ([], s)
    alloc ((n, rep) : rest) s =
      let (binder, stNext) = freshBinder n rep s
          stScoped = stNext
            { lsScope = Map.insert n (binderIdent binder) (lsScope stNext)
            , lsRep = Map.insert n rep (lsRep stNext)
            }
      in case alloc rest stScoped of
        Left err -> Left err
        Right (binders, stFinal) -> Right (binder : binders, stFinal)

-- | Lower every full-graph value SCC plus the type tables.
lowerUnit :: ResolvedUnit -> Map QName Scheme -> [[QName]]
          -> Either LowerError ([SccWork], [MstgDataCon], [MstgTyCon])
lowerUnit ru schemes fullSccs = do
  checkUniqueOccs ru
  env <- lowerEnvOf ru schemes
  works <- mapM (lowerScc env) (sortOn sccKeyOf fullSccs)
  (cons, tycons) <- lowerTypes env
  return (works, cons, tycons)

sccKeyOf :: [QName] -> String
sccKeyOf members = "scc:" ++ intercalate "+" (sort (map qnameOcc members))

-- | Occurrence names must be unit-unique: every canonical encoding
-- and every global identity is occurrence-keyed. One counting pass
-- over a strict 'Map'; the quadratic
-- @nub [o | o <- nub occs, length (filter (== o) occs) > 1]@ is gone.
-- See Note [B3 DeclSCC Perf] in 'DeclSccGraph'.
checkUniqueOccs :: ResolvedUnit -> Either LowerError ()
checkUniqueOccs ru =
  let counts = Map.fromListWith (+)
        [(qnameOcc q, 1 :: Int) | q <- Map.keys (ruValues ru)]
      dupes = sort [o | (o, c) <- Map.toList counts, c > 1]
  in if null dupes
    then Right ()
    else Left (LowerError "<unit>" ("duplicate occurrence names: " ++ intercalate "," dupes))

lowerScc :: LowerEnv -> [QName] -> Either LowerError SccWork
lowerScc env members = do
  let occs = sort (map qnameOcc members)
      key = "scc:" ++ intercalate "+" occs
      hsem = sccHsem (leUnit env) members
  binds <- mapM (lowerMember env) (sortOn qnameOcc members)
  let hmstg = sccHmstg binds
  return SccWork
    { swMembers = sortOn qnameOcc members
    , swKey = key
    , swHsem = hsem
    , swHmstg = hmstg
    , swBinds = binds
    }

-- | Lower one top-level value binding. 'SurfaceSyntax.lowerClauses'
-- already wrapped the body in 'RLam' over the match arguments, so the
-- top 'RLam' becomes the 'MClosure' parameter list; nested lambdas
-- are refused. Parameter reps come from the checked scheme (exact for
-- every position); the top binder carries the scheme result rep.
lowerMember :: LowerEnv -> QName -> Either LowerError MstgBind
lowerMember env q = case Map.lookup q (ruValues (leUnit env)) of
  Nothing -> Left (LowerError (show q) "missing resolved value")
  Just rv -> do
    let occ = qnameOcc q
        st0 = LowerSt Map.empty Map.empty 1
    scheme <- case Map.lookup q (leSchemes env) of
      Just s -> Right s
      Nothing -> Left (LowerError (show q) "missing checked scheme")
    let (argTys, resTy) = case scheme of
          Forall _ mono -> splitFun mono
    resRep <- monoRep q resTy
    (params, body) <- case rvBody rv of
      RLam argNames lamBody -> do
        when (length argNames /= length argTys) $
          Left (LowerError occ "lambda arity disagrees with checked scheme")
        argReps <- mapM (monoRep q) argTys
        (binders, st1) <- freshBinders (zip argNames argReps) st0
        (lowered, _st) <- lowerRExpr env occ st1 lamBody
        return (binders, lowered)
      bare -> do
        when (not (null argTys)) $
          Left (LowerError occ "bare body with function scheme (out of slice)")
        case bare of
          RVar tq | isBareCaf env tq -> do
            cafRep <- case Map.lookup tq (leTopRep env) of
              Just r -> Right r
              Nothing -> Left (LowerError occ ("unknown value: " ++ qnameOcc tq))
            return ([], MDirectCall (globalIdentFor (qnameOcc tq)) [] [cafRep])
          _ -> do
            (lowered, _st) <- lowerRExpr env occ st0 bare
            return ([], lowered)
    let paramSet = Set.fromList (map binderIdent params)
        free =
          [ i | i <- freeVarsExpr body, isLocalIdent i, i `Set.notMember` paramSet ]
    return (MstgBind (MstgBinder (globalIdentFor occ) [resRep] (Just True))
                     (MClosure "reentrant" "current" free params body Nothing Nothing))

-- | Lower one resolved expression, threading the local scope and the
-- fresh-ordinal counter linearly: every returned state accounts for
-- every binder the returned expression binds, so binders are unique
-- across the whole member.
lowerRExpr :: LowerEnv -> String -> LowerSt -> RExpr
           -> Either LowerError (MstgExpr, LowerSt)
lowerRExpr env occ st expr = case expr of
  RLocal n -> case Map.lookup n (lsScope st) of
    Just ident -> Right (MVar ident, st)
    Nothing -> Left (LowerError occ ("unbound local: " ++ n))
  RVar q -> Right (MVar (globalIdentFor (qnameOcc q)), st)
  RCon "True" -> Right (MLit (NumberLit "int" "1"), st)
  RCon "False" -> Right (MLit (NumberLit "int" "0"), st)
  RCon c -> Right (MCon (conIdentFor c) [], st)
  RLit l -> (, st) <$> lowerLit l
  RApp _ _ -> lowerApp env occ st expr
  RInfix op a b -> lowerInfix env occ st op a b
  RLam _ _ -> Left (LowerError occ "nested lambda needs lambda-lifting (out of slice)")
  RLet binds body -> lowerLet env occ st binds body
  RCase scrut alts -> lowerCase env occ st scrut alts
  RIf c t e -> lowerIf env occ st c t e
  RSplice q -> Left (LowerError occ ("splice target needs staging: " ++ qnameOcc q))

lowerLit :: Lit -> Either LowerError MstgExpr
lowerLit lit = case lit of
  LInt i -> Right (MLit (NumberLit "int" (show i)))
  LBool True -> Right (MLit (NumberLit "int" "1"))
  LBool False -> Right (MLit (NumberLit "int" "0"))
  LChar c -> Right (MLit (CharLit (show (ord c))))
  LString s -> Right (MLit (StringLit (concatMap hexByte s)))
    where hexByte c = let h = showHex (ord c) "" in if length h == 1 then '0' : h else h

-- | Head of an application spine: a constructor with its collected
-- arguments, if constructor-headed.
-- See Note [B3 Spine Lowering Perf].
--
-- Note [B3 Spine Lowering Perf]
-- Collecting a constructor spine of depth D used to append one
-- argument per level (@as ++ [x]@, O(D^2) total per binding; every
-- saturated constructor allocation paid it in 'lowerOneBind'). The
-- collector below walks to the head once, consing arguments onto a
-- difference list: O(D) total, same head and same argument order,
-- and 'Nothing' for exactly the same non-constructor heads.
rconHead :: RExpr -> Maybe (Name, [RExpr])
rconHead e = go e []
  where
    go (RCon c) acc = Just (c, acc)
    go (RApp f x) acc = go f (x : acc)
    go _ _ = Nothing

-- | Parent tycon occurrence of a constructor, or a loud refusal.
conParentOf :: LowerEnv -> String -> Name -> Either LowerError String
conParentOf env occ c = case Map.lookup c (leConParent env) of
  Just t -> Right t
  Nothing -> Left (LowerError occ ("unknown constructor: " ++ c))

-- | Collect an application spine and lower it to a direct call or a
-- constructor allocation, let-lifting every non-atom argument.
-- Constructor allocations are bound through a single 'MConRhs' let
-- (binder carries the parent ADT @ref@ rep) so every backend upcasts
-- the concrete struct to the parent ADT ref cleanly.
lowerApp :: LowerEnv -> String -> LowerSt -> RExpr
         -> Either LowerError (MstgExpr, LowerSt)
lowerApp env occ st expr =
  let (head_, args) = spineOf expr
  in case head_ of
    RVar q -> do
      calleeRep <- case Map.lookup q (leTopRep env) of
        Just r -> Right r
        Nothing -> Left (LowerError occ ("unknown function: " ++ qnameOcc q))
      (atoms, lets, st1) <- liftArgs env occ st args
      return (applyLets lets (MDirectCall (globalIdentFor (qnameOcc q)) atoms [calleeRep]), st1)
    RCon c | c == "True" || c == "False" ->
      Left (LowerError occ "applied boolean constructor")
    RCon c -> do
      parent <- conParentOf env occ c
      (atoms, lets, st1) <- liftArgs env occ st args
      let rep = MstgRep ("ref:" ++ parent)
          (conBinder, st2) = freshBinder "con" rep st1
          conBind = MstgBind conBinder (MConRhs "current" (conIdentFor c) atoms Nothing)
      return (applyLets (lets ++ [conBind]) (MVar (binderIdent conBinder)), st2)
    RLocal n -> Left (LowerError occ ("higher-order local application: " ++ n))
    _ -> Left (LowerError occ "application head is not a name")
  where
    spineOf :: RExpr -> (RExpr, [RExpr])
    spineOf = go []
      where
        go acc (RApp f x) = go (x : acc) f
        go acc h = (h, acc)

-- | Lower call arguments left to right, collecting thunk lets.
liftArgs :: LowerEnv -> String -> LowerSt -> [RExpr]
         -> Either LowerError ([MstgArg], [MstgBind], LowerSt)
liftArgs _ _ st [] = Right ([], [], st)
liftArgs env occ st (a : rest) = do
  (atom, lets, stNext) <- liftArg env occ st a
  (atoms, moreLets, stFinal) <- liftArgs env occ stNext rest
  return (atom : atoms, lets ++ moreLets, stFinal)

-- | A resolved right-hand side with an empty lambda spine is a nullary
-- CAF; anything with parameters is a function.
isBareRhs :: RExpr -> Bool
isBareRhs (RLam (_ : _) _) = False
isBareRhs _ = True

-- | True when a top-level name is a nullary CAF (callable with no
-- arguments); functions are never nullary-callable.
isBareCaf :: LowerEnv -> QName -> Bool
isBareCaf env q = case Map.lookup q (ruValues (leUnit env)) of
  Just rv -> isBareRhs (rvBody rv)
  Nothing -> False

-- | Bind a nullary top-level CAF call through a local updatable thunk.
-- The native and WasmGC subsets refuse bare global 'MVar's, so every
-- value-position reference to a CAF goes through a generated call.
cafCallBind :: LowerEnv -> String -> LowerSt -> QName
            -> Either LowerError (MstgBind, LowerSt)
cafCallBind env occ st q = do
  cafRep <- case Map.lookup q (leTopRep env) of
    Just r -> Right r
    Nothing -> Left (LowerError occ ("unknown value: " ++ qnameOcc q))
  let (binder, st1) = freshBinder "caf" cafRep st
      call = MDirectCall (globalIdentFor (qnameOcc q)) [] [cafRep]
      frees = [i | i <- freeVarsExpr call, isLocalIdent i]
  return (MstgBind binder (MClosure "updatable" "current" frees [] call Nothing Nothing), st1)

-- | Lower an argument position: atoms stay inline, nullary constructors
-- are bound through a single 'MConRhs' let, nullary top-level CAFs are
-- called through a local thunk (bare global 'MVar's are refused by the
-- native and WasmGC subsets), and anything else is let-lifted through
-- a fresh updatable thunk carrying its inferred rep.
liftArg :: LowerEnv -> String -> LowerSt -> RExpr
        -> Either LowerError (MstgArg, [MstgBind], LowerSt)
liftArg env occ st arg = case arg of
  RLocal n -> case Map.lookup n (lsScope st) of
    Just ident -> Right (MVarArg ident, [], st)
    Nothing -> Left (LowerError occ ("unbound local arg: " ++ n))
  RVar q
    | isBareCaf env q -> do
        (thunk@(MstgBind binder _), st1) <- cafCallBind env occ st q
        return (MVarArg (binderIdent binder), [thunk], st1)
    | otherwise -> Right (MVarArg (globalIdentFor (qnameOcc q)), [], st)
  RLit (LInt i) -> Right (MLitArg (NumberLit "int" (show i)), [], st)
  RLit (LBool True) -> Right (MLitArg (NumberLit "int" "1"), [], st)
  RLit (LBool False) -> Right (MLitArg (NumberLit "int" "0"), [], st)
  RLit (LChar c) -> Right (MLitArg (CharLit (show (ord c))), [], st)
  RLit (LString s) -> Right (MLitArg (StringLit (concatMap hexByte s)), [], st)
  RCon "True" -> Right (MLitArg (NumberLit "int" "1"), [], st)
  RCon "False" -> Right (MLitArg (NumberLit "int" "0"), [], st)
  RCon c -> do
    parent <- conParentOf env occ c
    let rep = MstgRep ("ref:" ++ parent)
        (binder, st1) = freshBinder "con" rep st
        conBind = MstgBind binder (MConRhs "current" (conIdentFor c) [] Nothing)
    return (MVarArg (binderIdent binder), [conBind], st1)
  _ -> do
    rep <- surfaceRep env (lsRep st) arg
    (lowered, st1) <- lowerRExpr env occ st arg
    return (thunkLiftRep st1 rep lowered)
  where
    hexByte c = let h = showHex (ord c) "" in if length h == 1 then '0' : h else h

-- | Thunk-lift a lowered expression into a fresh updatable binding
-- with its exact rep, returning the variable argument plus its let
-- binding. Callers pass the state already advanced past the lowering
-- of the expression, so ordinals never collide.
thunkLiftRep :: LowerSt -> MstgRep -> MstgExpr -> (MstgArg, [MstgBind], LowerSt)
thunkLiftRep st rep lowered =
  let (binder, stNext) = freshBinder "arg" rep st
      frees = [i | i <- freeVarsExpr lowered, isLocalIdent i]
      thunk = MstgBind binder (MClosure "updatable" "current" frees [] lowered Nothing Nothing)
  in (MVarArg (binderIdent binder), [thunk], stNext)

-- | Lower an infix operator to its integer primop.
lowerInfix :: LowerEnv -> String -> LowerSt -> Name -> RExpr -> RExpr
           -> Either LowerError (MstgExpr, LowerSt)
lowerInfix env occ st op a b = case lookup op primopOf of
  Nothing -> Left (LowerError occ ("unsupported operator: " ++ op))
  Just prim -> do
    (aAtom, aLets, st1) <- liftArg env occ st a
    (bAtom, bLets, st2) <- liftArg env occ st1 b
    return (applyLets (aLets ++ bLets) (MOp (MPrimOp prim) [aAtom, bAtom] [intRep] Nothing), st2)

primopOf :: [(Name, String)]
primopOf =
  [ ("+", "+#")
  , ("-", "-#")
  , ("*", "*#")
  , ("==", "==#")
  , ("/=", "/=#")
  , ("<", "<#")
  , ("<=", "<=#")
  , (">", ">#")
  , (">=", ">=#")
  ]

-- | Nest non-recursive bindings as single-binding lets, innermost
-- last: @foldr (\b acc -> MLet False [b] acc) body binds@. Every
-- backend subset (in particular WasmGC, which refuses multi-binding
-- lets) consumes exactly this shape.
applyLets :: [MstgBind] -> MstgExpr -> MstgExpr
applyLets binds body = foldr (\b acc -> MLet False [b] acc) body binds

-- | Pattern-bound names with positionally indexed wildcard placeholders
-- (one binder per constructor field; user names preserved).
patVars :: [RPat] -> [Name]
patVars = go (0 :: Int)
  where
    go _ [] = []
    go i (RPVar n : rest) = n : go (i + 1) rest
    go i (RPWild : rest) = ("_wild" ++ show i) : go (i + 1) rest
    go i (RPLit _ : rest) = ("_lit" ++ show i) : go (i + 1) rest
    go i (RPBool _ : rest) = ("_bool" ++ show i) : go (i + 1) rest
    go i (RPCon _ inner : rest) = patVars inner ++ go (i + 1) rest
    go i (RPAs n inner : rest) = n : patVars [inner] ++ go (i + 1) rest

-- | A field the flat 'MDataAlt' binder can carry by itself: a variable
-- or a wildcard. A literal, boolean, or constructor field needs a
-- nested match. See Note [Nested Constructor Pattern Desugaring].
trivialField :: RPat -> Bool
trivialField pat = case pat of
  RPVar _name -> True
  RPWild -> True
  RPLit _lit -> False
  RPBool _bit -> False
  RPCon _con _fields -> False
  RPAs _name _inner -> False

-- | True when this pattern cannot be one flat 'MDataAlt'.
-- See Note [Nested Constructor Pattern Desugaring].
patternNeedsDesugar :: RPat -> Bool
patternNeedsDesugar pat = case pat of
  RPCon _con ps -> any (not . trivialField) ps
  RPVar _name -> False
  RPWild -> False
  RPLit _lit -> False
  RPBool _bit -> False
  RPAs _name _inner -> True

-- | True when any field is itself a constructor pattern. The flat
-- lowerer still refuses that shape if it is reached; 'lowerCase'
-- sends it through 'lowerNestedCase' first.
hasNestedConPat :: [RPat] -> Bool
hasNestedConPat = any isCon
  where
    isCon (RPCon _ _) = True
    isCon _ = False

-- | Free local names of a resolved expression, respecting shadowing by
-- lambda, let, case-pattern, and clause binders.
surfaceFreeLocals :: RExpr -> Set.Set String
surfaceFreeLocals = go Set.empty
  where
    go bound (RLocal n)
      | Set.member n bound = Set.empty
      | otherwise = Set.singleton n
    go _ (RVar _) = Set.empty
    go _ (RCon _) = Set.empty
    go _ (RLit _) = Set.empty
    go bound (RApp f x) = go bound f `Set.union` go bound x
    go bound (RInfix _ a b) = go bound a `Set.union` go bound b
    go bound (RLam ns b) = go (extend bound ns) b
    go bound (RLet bs b) =
      let bound' = extend bound (map fst bs)
      in Set.unions (map (go bound' . snd) bs) `Set.union` go bound' b
    go bound (RCase s alts) =
      go bound s `Set.union` Set.unions (map (altF bound) alts)
    go bound (RIf c t e) =
      go bound c `Set.union` go bound t `Set.union` go bound e
    go _ (RSplice _) = Set.empty
    altF bound (p, e) = go (extend bound (patVars [p])) e
    extend = foldr Set.insert

-- | Representation of a surface expression for binder allocation:
-- locals from the rep scope, globals from the top-level table,
-- constructors from the parent ADT, literals and primop positions
-- @int@, applications from the head (function result or constructor
-- parent; higher-order heads are refused). Case\/if\/let branches must
-- agree (the checker guarantees it).
surfaceRep :: LowerEnv -> Map String MstgRep -> RExpr -> Either LowerError MstgRep
surfaceRep env lrep expr = case expr of
  RLocal n -> case Map.lookup n lrep of
    Just r -> Right r
    Nothing -> Left (LowerError "<rep>" ("unbound local in rep inference: " ++ n))
  RVar q -> topRepOf q
  RCon "True" -> Right intRep
  RCon "False" -> Right intRep
  RCon c -> conRefOf c
  RLit _ -> Right intRep
  RInfix _ _ _ -> Right intRep
  RApp f _ -> surfaceHeadRep f
  RLam _ _ -> Left (LowerError "<rep>" "nested lambda needs lambda-lifting (out of slice)")
  RLet bs b -> do
    lrep' <- foldM extendLet lrep bs
    surfaceRep env lrep' b
  RCase s alts -> do
    srep <- surfaceRep env lrep s
    reps <- mapM (altRep srep) alts
    agree reps
  RIf _ t e -> do
    rt <- surfaceRep env lrep t
    re <- surfaceRep env lrep e
    agree [rt, re]
  RSplice q -> Left (LowerError "<rep>" ("splice target needs staging: " ++ qnameOcc q))
  where
    topRepOf q = case Map.lookup q (leTopRep env) of
      Just r -> Right r
      Nothing -> Left (LowerError "<rep>" ("unknown value in rep inference: " ++ qnameOcc q))
    conRefOf c = MstgRep . ("ref:" ++) <$> conParentOf env "<rep>" c
    surfaceHeadRep f = case f of
      RVar q -> topRepOf q
      RCon c -> conRefOf c
      RLocal _ -> Left (LowerError "<rep>" "higher-order head rep out of slice")
      RApp g _ -> surfaceHeadRep g
      _ -> Left (LowerError "<rep>" "application head rep out of slice")
    extendLet m (n, e) = do
      r <- surfaceRep env m e
      return (Map.insert n r m)
    altRep srep (p, e) = do
      binds <- patRepBinds srep p
      surfaceRep env (Map.union (Map.fromList binds) lrep) e
    patRepBinds srep pat = case pat of
      RPVar n -> Right [(n, srep)]
      RPWild -> Right []
      RPLit _ -> Right []
      RPBool _ -> Right []
      RPAs n inner -> ((n, srep) :) <$> patRepBinds srep inner
      RPCon c ps -> case Map.lookup c (leConFields env) of
        Nothing -> Left (LowerError "<rep>" ("unknown constructor: " ++ c))
        Just freps
          | length ps /= length freps ->
              Left (LowerError "<rep>" "constructor pattern arity disagrees with field count")
          -- Flat fields keep the historical dummy-name zip so rep
          -- inference of existing programs does not move. Nested
          -- fields bind each variable at its own field rep.
          -- See Note [Nested Constructor Pattern Desugaring].
          | any (not . trivialField) ps -> bindNested ps freps
          | otherwise -> Right (zip (patVars ps) freps)
    bindNested [] [] = Right []
    bindNested (p : ps') (r : rs) = do
      here <- patRepBinds r p
      more <- bindNested ps' rs
      return (here ++ more)
    bindNested _ _ =
      Left (LowerError "<rep>" "constructor pattern arity disagrees with field count")
    agree (r : rs)
      | all (== r) rs = Right r
      | otherwise = Left (LowerError "<rep>" "branches disagree on rep (out of slice)")
    agree [] = Left (LowerError "<rep>" "empty case (out of slice)")

-- | Lower a non-recursive let to nested single-binding 'MLet False'
-- groups, in order (each right-hand side sees only earlier siblings,
-- matching the nested emission exactly). Constructor-allocated
-- right-hand sides become direct 'MConRhs' bindings with the parent
-- ADT @ref@ rep; everything else becomes an updatable thunk with its
-- inferred rep. Any right-hand side referencing its own or a later
-- sibling is refused loudly: recursion must live in top-level
-- 'MBindGroup True' groups, which every backend subset supports.
lowerLet :: LowerEnv -> String -> LowerSt -> [(Name, RExpr)] -> RExpr
         -> Either LowerError (MstgExpr, LowerSt)
lowerLet env occ st binds body = do
  checkNonRecursive occ binds
  (pairs, stSeq) <- lowerBindsSeq st binds
  (bodyNext, stFinal) <- lowerRExpr env occ stSeq body
  let ordered = concatMap (\(b, rhs, pre) -> pre ++ [MstgBind b rhs]) pairs
  return (applyLets ordered bodyNext, stFinal)
  where
    checkNonRecursive :: String -> [(Name, RExpr)] -> Either LowerError ()
    checkNonRecursive _ [] = Right ()
    checkNonRecursive o ((n, e) : rest) = do
      let later = Set.fromList (n : map fst rest)
          refs = surfaceFreeLocals e
      when (not (Set.null (Set.intersection refs later))) $
        Left (LowerError o ("local recursive let needs top-level recursion: " ++ n))
      checkNonRecursive o rest
    lowerBindsSeq :: LowerSt -> [(Name, RExpr)]
                  -> Either LowerError ([(MstgBinder, MstgRhs, [MstgBind])], LowerSt)
    lowerBindsSeq stAcc [] = Right ([], stAcc)
    lowerBindsSeq stAcc ((n, e) : rest) = do
      (b, rhs, pre, st1) <- lowerOneBind stAcc n e
      repNext <- case binderReps b of
        [r] -> Right r
        _ -> Left (LowerError occ "internal: binder rep count mismatch")
      let stScoped = st1
            { lsScope = Map.insert n (binderIdent b) (lsScope st1)
            , lsRep = Map.insert n repNext (lsRep st1)
            }
      (more, st2) <- lowerBindsSeq stScoped rest
      return ((b, rhs, pre) : more, st2)
    lowerOneBind :: LowerSt -> Name -> RExpr
                 -> Either LowerError (MstgBinder, MstgRhs, [MstgBind], LowerSt)
    lowerOneBind stAcc n e = case rconHead e of
      Just (c, args) | c /= "True" && c /= "False" -> do
        parent <- conParentOf env occ c
        (atoms, argLets, st1) <- liftArgs env occ stAcc args
        let rep = MstgRep ("ref:" ++ parent)
            (binder, st2) = freshBinder n rep st1
        return (binder, MConRhs "current" (conIdentFor c) atoms Nothing, argLets, st2)
      _ -> case e of
        RVar q | isBareCaf env q -> do
          (MstgBind binder rhs, st1) <- cafCallBind env occ stAcc q
          return (binder, rhs, [], st1)
        _ -> do
          rep <- surfaceRep env (lsRep stAcc) e
          (lowered, st1) <- lowerRExpr env occ stAcc e
          let (binder, st2) = freshBinder n rep st1
              frees = [i | i <- freeVarsExpr lowered, isLocalIdent i]
          return (binder, MClosure "updatable" "current" frees [] lowered Nothing Nothing, [], st2)

-- | Lower a case: integer\/boolean scrutiny uses 'MPrimAlt', constructor
-- scrutiny uses 'MAlgAlt' over the constructor's tycon (the scrutinee
-- binder carries the scrutinee ADT's @ref@ rep), and a lone variable
-- pattern becomes a catch-all 'MDefaultAlt'. Every constructor-pattern
-- binder carries its exact 'FieldReps' rep.
--
-- Alternatives that nest a constructor, or that test a literal or
-- boolean field, take 'lowerNestedCase'. Every other case stays on
-- 'lowerFlatCase', so existing 'H_mstg' bytes do not move.
-- See Note [Nested Constructor Pattern Desugaring].
lowerCase :: LowerEnv -> String -> LowerSt -> RExpr -> [(RPat, RExpr)]
          -> Either LowerError (MstgExpr, LowerSt)
lowerCase env occ st scrut alts
  | any (patternNeedsDesugar . fst) alts =
      lowerNestedCase env occ st scrut alts
  | otherwise = lowerFlatCase env occ st scrut alts

lowerFlatCase :: LowerEnv -> String -> LowerSt -> RExpr -> [(RPat, RExpr)]
              -> Either LowerError (MstgExpr, LowerSt)
lowerFlatCase env occ st scrut alts = do
  (scrutNext, st1) <- lowerRExpr env occ st scrut
  let hasCon = any isConPat (map fst alts)
      mTycon = case mapMaybe (conTycon (leUnit env)) (map fst alts) of
        (t : _) -> Just t
        [] -> Nothing
  scrutRep <- case (hasCon, mTycon) of
    (True, Just t) -> Right (MstgRep ("ref:" ++ t))
    (True, Nothing) -> Right ptrRep
    (False, _) -> Right intRep
  let (binder, st2) = freshBinder "scrut" scrutRep st1
  (loweredAlts, stFinal) <- lowerAltsSeq scrutRep st2 alts
  let altTy = case (hasCon, mTycon) of
        (True, Just t) -> MAlgAlt (tyIdentFor t)
        (True, Nothing) -> MPolyAlt
        (False, _) -> MPrimAlt intRep
  return (MCase scrutNext binder altTy loweredAlts, stFinal)
  where
    isConPat (RPCon _ _) = True
    isConPat _ = False
    lowerAltsSeq _ stAcc [] = Right ([], stAcc)
    lowerAltsSeq srep stAcc (a : rest) = do
      (alt, stNext) <- lowerAlt env occ srep stAcc a
      (more, stFinal) <- lowerAltsSeq srep stNext rest
      return (alt : more, stFinal)

conTycon :: ResolvedUnit -> RPat -> Maybe String
conTycon ru pat = case pat of
  RPCon c _ -> fmap qnameOcc (Map.lookup c (ruCons ru))
  _ -> Nothing

lowerAlt :: LowerEnv -> String -> MstgRep -> LowerSt -> (RPat, RExpr)
         -> Either LowerError (MstgAlt, LowerSt)
lowerAlt env occ scrutRep st (pat, rhs) = case pat of
  RPVar n -> do
    (binders, st1) <- freshBinders [(n, scrutRep)] st
    case binders of
      [binder] -> do
        (body, st2) <- lowerRExpr env occ st1 rhs
        return (MstgAlt MDefaultAlt [binder] body, st2)
      _ -> Left (LowerError occ "internal: binder count mismatch")
  RPWild -> do
    (body, st1) <- lowerRExpr env occ st rhs
    return (MstgAlt MDefaultAlt [] body, st1)
  RPLit i -> do
    (body, st1) <- lowerRExpr env occ st rhs
    return (MstgAlt (MLitAlt (NumberLit "int" (show i))) [] body, st1)
  RPBool True -> do
    (body, st1) <- lowerRExpr env occ st rhs
    return (MstgAlt (MLitAlt (NumberLit "int" "1")) [] body, st1)
  RPBool False -> do
    (body, st1) <- lowerRExpr env occ st rhs
    return (MstgAlt (MLitAlt (NumberLit "int" "0")) [] body, st1)
  RPCon c fps -> do
    fieldReps <- case Map.lookup c (leConFields env) of
      Just reps -> Right reps
      Nothing -> Left (LowerError occ ("unknown constructor: " ++ c))
    when (hasNestedConPat fps) $
      Left (LowerError occ "internal: nested constructor pattern reached flat lowering")
    let flat = patVars fps
    when (length flat /= length fieldReps) $
      Left (LowerError occ "constructor pattern arity disagrees with field count")
    (binders, st1) <- freshBinders (zip flat fieldReps) st
    (body, st2) <- lowerRExpr env occ st1 rhs
    return (MstgAlt (MDataAlt (conIdentFor c)) binders body, st2)
  RPAs _ _ ->
    Left (LowerError occ "internal: as-pattern reached flat lowering")

-- | Lower @if@ to a case on the @1@ literal with a default else.
lowerIf :: LowerEnv -> String -> LowerSt -> RExpr -> RExpr -> RExpr
        -> Either LowerError (MstgExpr, LowerSt)
lowerIf env occ st c t e = do
  (scrut, st1) <- lowerRExpr env occ st c
  (tNext, st2) <- lowerRExpr env occ st1 t
  (eNext, st3) <- lowerRExpr env occ st2 e
  let (binder, st4) = freshBinder "cond" intRep st3
  return (MCase scrut binder (MPrimAlt intRep)
    [ MstgAlt (MLitAlt (NumberLit "int" "1")) [] tNext
    , MstgAlt MDefaultAlt [] eNext
    ], st4)

-- Note [Nested Constructor Pattern Desugaring]
-- Flat 'MDataAlt' binders are one name per field, so a nested
-- constructor ('Node n (ConsF r NilF)') cannot be a single
-- alternative. The same flat path miscompiled a literal or boolean
-- field ('Wrap 1', 'Flag True'): it bound a dummy and never tested
-- the field, so the first clause matched every value of the outer
-- constructor and later clauses were dead.
--
-- 'lowerNestedCase' runs only when some alternative needs that
-- desugaring. A nullary constructor in an argument pattern is an
-- atomic pattern ('NilF' inside 'ConsF r NilF'); a qualified name
-- there is still a parse error. The lowerer forces the scrutinee
-- once, then compiles alternatives from the right. Each refutable
-- alternative let-binds
-- its failure continuation (the remainder of the case) a single time;
-- the outer default and every nested field default share that
-- thunk. Irrefutable alternatives (a variable or a wildcard) ignore
-- the continuation. A missing last alternative stays inexhaustive:
-- evaluation reports no matching alternative and invents no value.
-- Cases whose fields are all variables or wildcards stay on
-- 'lowerFlatCase', so their 'H_mstg' bytes do not move.
-- See Note [Nested Constructor Pattern Desugaring].
--
-- Note [As-Pattern Desugaring]
-- @x\@p@ (RPAs) binds @x@ to the scrutinee and then matches @p@
-- against that same value. 'matchAgainst' emits a default alternative
-- that binds @x@ to the (already forced, atomic) scrutinee, then
-- matches @p@ against the new binder, so no scrutinee expression is
-- evaluated twice and the failure thunk stays shared. The as-binder is
-- in scope in the right-hand side of its own alternative only. An as-pattern is never a flat 'MDataAlt' binder, so it is a
-- non-trivial field ('trivialField') and sends its case through
-- 'lowerNestedCase'; it is refutable exactly when its inner pattern
-- is ('refutablePat'). Case alternatives that use no as-pattern keep
-- their existing 'H_mstg' bytes.

-- | Continuation that lowers the success expression once the pattern
-- binders are in scope.
type NestedSuccess = LowerSt -> Either LowerError (MstgExpr, LowerSt)

-- | Case discriminant for a representation. Integers (including
-- 'Bool' and 'Char') use a prim alt; ADT refs use their tycon.
altTypeOf :: MstgRep -> MstgAltType
altTypeOf (MstgRep r)
  | r == "int" = MPrimAlt intRep
  | take 4 r == "ref:" = MAlgAlt (tyIdentFor (drop 4 r))
  | otherwise = MPolyAlt

-- | A pattern that can fail to match.
refutablePat :: RPat -> Bool
refutablePat pat = case pat of
  RPVar _name -> False
  RPWild -> False
  RPLit _lit -> True
  RPBool _bit -> True
  RPCon _con _fields -> True
  RPAs _name inner -> refutablePat inner

-- | Binder name for one constructor field. Source variables keep
-- their name; wildcards and nested fields get an index-local spelling
-- that 'MDataAlt' can carry. The fresh ordinal keeps those spellings
-- off any name the source program bound in the same group.
fieldBinderName :: Integer -> Int -> RPat -> Name
fieldBinderName fresh i pat = case pat of
  RPVar n -> n
  RPWild -> "_wild" ++ show i
  RPLit _lit -> "_nest" ++ show fresh ++ "_" ++ show i
  RPBool _bit -> "_nest" ++ show fresh ++ "_" ++ show i
  RPCon _con _fields -> "_nest" ++ show fresh ++ "_" ++ show i
  RPAs _name _inner -> "_nest" ++ show fresh ++ "_" ++ show i

-- | Lower one case that needs nested desugaring.
-- See Note [Nested Constructor Pattern Desugaring].
lowerNestedCase :: LowerEnv -> String -> LowerSt -> RExpr -> [(RPat, RExpr)]
                -> Either LowerError (MstgExpr, LowerSt)
lowerNestedCase env occ st scrut alts = do
  when (null alts) $
    Left (LowerError occ "empty case (out of slice)")
  (scrutExpr, st1) <- lowerRExpr env occ st scrut
  scrutRep <- surfaceRep env (lsRep st) scrut
  resultRep <- surfaceRep env (lsRep st) (RCase scrut alts)
  let (scrutB, st2) = freshBinder "scrut" scrutRep st1
  (mMatch, st3) <-
    lowerNestedAlts env occ (MVar (binderIdent scrutB)) scrutRep resultRep st2 alts
  matchExpr <- case mMatch of
    Just expr -> Right expr
    Nothing -> Left (LowerError occ "empty case (out of slice)")
  return
    ( MCase scrutExpr scrutB (altTypeOf scrutRep) [MstgAlt MDefaultAlt [] matchExpr]
    , st3
    )

-- | Compile alternatives right to left so each one's failure
-- continuation is already an expression. Scope changes from a later
-- alternative do not leak into an earlier one; only the fresh-ordinal
-- counter is threaded, so binder idents stay unique.
lowerNestedAlts :: LowerEnv -> String -> MstgExpr -> MstgRep -> MstgRep
                -> LowerSt -> [(RPat, RExpr)]
                -> Either LowerError (Maybe MstgExpr, LowerSt)
lowerNestedAlts _ _ _ _ _ st [] = Right (Nothing, st)
lowerNestedAlts env occ scrutE scrutRep resultRep st ((pat, rhs) : rest) = do
  (mFail, stRest) <-
    lowerNestedAlts env occ scrutE scrutRep resultRep st rest
  let stHere = st { lsFresh = lsFresh stRest }
  (expr, stOne) <-
    lowerOneNested env occ scrutE scrutRep resultRep pat rhs mFail stHere
  return (Just expr, stOne)

-- | Lower one alternative. A refutable pattern with a real failure
-- continuation let-binds that continuation once and shares it.
lowerOneNested :: LowerEnv -> String -> MstgExpr -> MstgRep -> MstgRep
               -> RPat -> RExpr -> Maybe MstgExpr -> LowerSt
               -> Either LowerError (MstgExpr, LowerSt)
lowerOneNested env occ scrutE scrutRep resultRep pat rhs mFail st =
  let kont = lowerRExpr env occ
      go failExpr st0 =
        matchAgainst env occ scrutE scrutRep pat (\st' -> kont st' rhs) failExpr st0
  in case refutablePat pat of
    False -> go Nothing st
    True -> case mFail of
      Nothing -> go Nothing st
      Just failExpr -> do
        let (failB, stB) = freshBinder "pfail" resultRep st
        (core, st1) <- go (Just (MVar (binderIdent failB))) stB
        let frees = [i | i <- freeVarsExpr failExpr, isLocalIdent i]
            thunk = MstgBind failB
              (MClosure "updatable" "current" frees [] failExpr Nothing Nothing)
        return (applyLets [thunk] core, st1)

-- | Match one pattern against an already-lowered scrutinee. 'mFail'
-- is the shared failure expression, or 'Nothing' when a miss must
-- stay inexhaustive.
matchAgainst :: LowerEnv -> String -> MstgExpr -> MstgRep -> RPat
             -> NestedSuccess -> Maybe MstgExpr -> LowerSt
             -> Either LowerError (MstgExpr, LowerSt)
matchAgainst env occ scrutE rep pat kont mFail st = case pat of
  RPVar n -> do
    (binders, st1) <- freshBinders [(n, rep)] st
    case binders of
      [binder] -> do
        (body, st2) <- kont st1
        let (caseB, st3) = freshBinder "scrut" rep st2
        return
          ( MCase scrutE caseB (altTypeOf rep) [MstgAlt MDefaultAlt [binder] body]
          , st3
          )
      other -> Left (LowerError occ
        ("internal: binder count mismatch (" ++ show (length other) ++ ")"))
  RPWild -> do
    (body, st1) <- kont st
    let (caseB, st2) = freshBinder "scrut" rep st1
    return
      ( MCase scrutE caseB (altTypeOf rep) [MstgAlt MDefaultAlt [] body]
      , st2
      )
  RPLit i -> do
    (body, st1) <- kont st
    let (caseB, st2) = freshBinder "scrut" intRep st1
        litAlt = MstgAlt (MLitAlt (NumberLit "int" (show i))) [] body
    return (MCase scrutE caseB (MPrimAlt intRep) (litAlt : failAlt mFail), st2)
  RPBool b -> do
    (body, st1) <- kont st
    let bit = if b then "1" else "0"
        (caseB, st2) = freshBinder "scrut" intRep st1
        litAlt = MstgAlt (MLitAlt (NumberLit "int" bit)) [] body
    return (MCase scrutE caseB (MPrimAlt intRep) (litAlt : failAlt mFail), st2)
  RPAs n inner -> do
    (binders, st1) <- freshBinders [(n, rep)] st
    case binders of
      [binder] -> do
        (body, st2) <- matchAgainst env occ (MVar (binderIdent binder)) rep inner kont mFail st1
        let (caseB, st3) = freshBinder "scrut" rep st2
        return
          ( MCase scrutE caseB (altTypeOf rep) [MstgAlt MDefaultAlt [binder] body]
          , st3
          )
      other -> Left (LowerError occ
        ("internal: binder count mismatch (" ++ show (length other) ++ ")"))
  RPCon c ps -> do
    parent <- conParentOf env occ c
    freps <- case Map.lookup c (leConFields env) of
      Just reps -> Right reps
      Nothing -> Left (LowerError occ ("unknown constructor: " ++ c))
    when (length ps /= length freps) $
      Left (LowerError occ "constructor pattern arity disagrees with field count")
    let names = zipWith (fieldBinderName (lsFresh st)) [0 :: Int ..] ps
    (fieldBs, st1) <- freshBinders (zip names freps) st
    (success, st2) <- chainFields env occ (zip3 ps fieldBs freps) mFail kont st1
    let conRep = MstgRep ("ref:" ++ parent)
        (caseB, st3) = freshBinder "scrut" conRep st2
        dataAlt = MstgAlt (MDataAlt (conIdentFor c)) fieldBs success
    return
      ( MCase scrutE caseB (MAlgAlt (tyIdentFor parent)) (dataAlt : failAlt mFail)
      , st3
      )

-- | Default alternative for a shared failure expression. 'Nothing'
-- leaves the case inexhaustive.
failAlt :: Maybe MstgExpr -> [MstgAlt]
failAlt mFail = case mFail of
  Nothing -> []
  Just failExpr -> [MstgAlt MDefaultAlt [] failExpr]

-- | Walk constructor fields left to right. Trivial fields are already
-- bound by the 'MDataAlt'. Every other field becomes its own case
-- whose failure is the alternative's shared continuation.
chainFields :: LowerEnv -> String -> [(RPat, MstgBinder, MstgRep)]
            -> Maybe MstgExpr -> NestedSuccess -> LowerSt
            -> Either LowerError (MstgExpr, LowerSt)
chainFields _ _ [] _ kont st = kont st
chainFields env occ ((p, b, r) : rest) mFail kont st = case trivialField p of
  True -> chainFields env occ rest mFail kont st
  False ->
    matchAgainst env occ (MVar (binderIdent b)) r p
      (chainFields env occ rest mFail kont) mFail st

-- | Lower the type tables. Wired-in types are skipped; constructor
-- tags follow sorted constructor-occurrence order (1-based), so the
-- tables are file-split invariant. Field reps come from the shared
-- 'LowerEnv' table, so binders and tables agree exactly.
lowerTypes :: LowerEnv -> Either LowerError ([MstgDataCon], [MstgTyCon])
lowerTypes env = do
  let ru = leUnit env
      userTypes = Map.toList (Map.filterWithKey (\q _ -> fst q /= "*prim*") (ruTypes ru))
  cons <- concat <$> mapM lowerTypeCons (sortOn (snd . fst) userTypes)
  let tycons =
        [ MstgTyCon (tyIdentFor (snd q))
            [(conIdentFor c, tag) | (c, tag) <- conTags rt]
        | (q, rt) <- sortOn (snd . fst) userTypes
        ]
  return (cons, tycons)
  where
    conTags rt =
      zip (sort (map fst (rtCons rt))) [1 :: Integer ..]
    lowerTypeCons (q, rt) = case rtKind rt of
      TkSynonym _ -> Right []
      _ -> do
        let tags = Map.fromList (conTags rt)
        mapM (lowerCon q tags) (rtCons rt)
    lowerCon q tags (c, argTys) = case Map.lookup c tags of
      Nothing -> Left (LowerError (snd q) ("constructor without tag: " ++ c))
      Just tag -> case Map.lookup c (leConFields env) of
        Nothing -> Left (LowerError (snd q) ("constructor without field reps: " ++ c))
        Just freps -> Right (MstgDataCon (conIdentFor c) (tyIdentFor (snd q)) tag
          (fromIntegral (length argTys)) (FieldReps freps))

-- (Constructor field reps now live in 'LowerEnv', built by 'lowerEnvOf'
-- from the same 'repOfTy' mapping, so tables and binders agree.)
