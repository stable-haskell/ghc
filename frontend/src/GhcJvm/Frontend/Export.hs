-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE LambdaCase #-}

-- | The JSTG v2 serializer (ADR 0010; docs/spec/JSTG-V2.md).
--
-- It reads the codegen-input STG that 'GHC.Driver.Main.doCodeGen' passes to
-- @stgToCmmHook@ and renders one module document. It decides no support:
-- every construct is serialized, or the module fails with a message.
--
-- Identity (ADR 0010 §4): an external name is its unit, module, namespace and
-- name. An internal top-level binder adds an ordinal counted over earlier
-- internal top-level binders with the same namespace and name, in document
-- order. A local binder has no unit or module, and an ordinal counted within
-- its top-level binding in pre-order. No GHC unique reaches the document.
module GhcJvm.Frontend.Export
  ( ExportInput (..)
  , exportModule
  , neverEmptyCase -- mutant seam: referenced by a1-never-reconstruct patch; export silences unused-bind without waiver
  ) where

import Control.Monad (forM, when)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.List (sortOn)
import Data.Word (Word64)
import GHC.Float (castDoubleToWord64, castFloatToWord32)
import Numeric (showHex)

import GHC.Builtin.PrimOps (PrimCall (..), PrimOp, primOpOcc)
import GHC.Core
  ( AltCon (..)
  , CoreArg
  , Expr (..)
  , Unfolding (..)
  , collectArgs
  , isEvaldUnfolding
  , uf_tmpl
  )
import GHC.Core.DataCon
  ( DataCon
  , dataConInstArgTys
  , dataConName
  , dataConRepArgTys
  , dataConRepArity
  , dataConTag
  , dataConTyCon
  , isUnboxedSumDataCon
  , isUnboxedTupleDataCon
  )
import GHC.Core.Type (splitForAllTyVars, splitFunTy_maybe, splitTyConApp_maybe)
import GHC.Core.TyCo.FVs (tyCoVarsOfType)
import GHC.Core.TyCo.Rep (Type, scaledThing)
import GHC.Core.TyCon
  ( PrimElemRep (..)
  , PrimRep (..)
  , TyCon
  , isAlgTyCon
  , isClassTyCon
  , isEnumerationTyCon
  , isNewTyCon
  , isUnboxedTupleTyCon
  , tyConDataCons
  , tyConName
  )
import GHC.Data.FastString (unpackFS)
-- Note [GHC 9.14 Adapter Boundary]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Codegen-input STG/LF surface arrives only through the compat adapter
-- (canonical home: 'GhcJvm.Frontend.GhcCompatAdapter').
-- Note [Stg Normalizer Compat Shim]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The import list is explicit: the serializer names no raw 'GHC.Stg.Syntax'
-- or 'GHC.Types.Literal' constructor, only the versioned 'Compat*' surface
-- (canonical home: 'GhcJvm.Frontend.GhcCompatAdapter').
import GhcJvm.Frontend.GhcCompatAdapter
  ( BinderP
  , CompatAltType
  , CompatLiteral
  , CompatStgArg
  , CompatStgExpr
  , CompatStgOp
  , CompatStgRhs
  , CompatStgTopBinding
  , CompatUpdateFlag
  , GenStgBinding
  , GenStgRhs
  , LambdaFormInfo
      ( LFCon
      , LFLetNoEscape
      , LFReEntrant
      , LFThunk
      , LFUnknown
      , LFUnlifted
      )
  , compatLitNumIsBigNat
  , compatLitNumTypeName
  , compatStgTopBinders
  , data CompatAlgAlt
  , data CompatJumpedTo
  , data CompatLitChar
  , data CompatLitDouble
  , data CompatLitFloat
  , data CompatLitLabel
  , data CompatLitNullAddr
  , data CompatLitNumber
  , data CompatLitRubbish
  , data CompatLitString
  , data CompatMultiValAlt
  , data CompatPolyAlt
  , data CompatPrimAlt
  , data CompatReEntrant
  , data CompatSingleEntry
  , data CompatStgAlt
  , data CompatStgApp
  , data CompatStgCase
  , data CompatStgConApp
  , data CompatStgFCallOp
  , data CompatStgLet
  , data CompatStgLetNoEscape
  , data CompatStgLit
  , data CompatStgLitArg
  , data CompatStgOpApp
  , data CompatStgPrimCallOp
  , data CompatStgPrimOp
  , data CompatStgNonRec
  , data CompatStgRec
  , data CompatStgRhsClosure
  , data CompatStgRhsCon
  , data CompatStgTick
  , data CompatStgTopLifted
  , data CompatStgTopStringLit
  , data CompatStgVarArg
  , data CompatUpdatable
  )
import GHC.Types.Basic (FunctionOrData (..), Levity (..), isOneShotInfo)
import GHC.Types.CostCentre (CostCentreStack, isCafCCS, isCurrentCCS, maybeSingletonCCS)
import GHC.Types.Cpr (CprSig (..), CprType (..), asConCpr, flatConCpr)
import GHC.Types.Demand (isAbsDmd, isDeadEndAppSig, isStrictDmd, splitDmdSig)
import GHC.Types.ForeignCall
  ( CCallConv (..)
  , CCallSpec (..)
  , CCallTarget (..)
  , ForeignCall (..)
  , Safety (..)
  )
import GHC.Types.Id (Id, idArity, idCprSig, idDetails, idDmdSig, idFunRepArity, idLFInfo_maybe, idName, idOneShotInfo, idType, idUnfolding, isDataConId_maybe, isExportedId)
import GHC.Types.Id.Info (IdDetails (..))
import GHC.Types.Name (Name, isExternalName, nameModule_maybe, nameOccName)
import GHC.Types.Name.Occurrence
  ( OccName
  , fieldOcc_maybe
  , isDataConNameSpace
  , isTcClsNameSpace
  , isTvNameSpace
  , isVarNameSpace
  , mkVarOcc
  , occNameSpace
  , occNameString
  )
import GHC.Types.RepType (runtimeRepPrimRep_maybe, typePrimRep_maybe)
import GHC.Types.Tickish (GenTickish (..), StgTickish)
import GHC.Types.Unique (getKey, getUnique)
import GHC.Types.Var.Set (DIdSet, dVarSetElems, isEmptyVarSet)
import GHC.Unit.Module (Module, moduleName, moduleNameString, moduleUnit)
import GHC.Unit.Types (unitString)

import GhcJvm.Frontend.Json

data ExportInput = ExportInput
  { eiModule :: Module
  , eiOpt :: String
  -- ^ The last @-O@ argument as given, or @-O0@ when none was.
  , eiOptFlags :: [String]
  -- ^ The optimisation switches from 'optLevelFlags' that are on, sorted.
  -- The pinned GHC keeps no level in DynFlags; these switches are what
  -- change STG.
  , eiGhcVersion :: String
  , eiFrontendVersion :: String
  , eiTyCons :: [TyCon]
  , eiBinds :: [CompatStgTopBinding]
  }

-- ---------------------------------------------------------------------------
-- A small state monad. The ghc package exposes no mtl to a -package ghc build.

-- | SHOW-A1 D3: what the P1-P5 trigger needs about an intra-document
-- callee: its emitted (post-unarise) formal count, its closure result
-- type, and whether it has the admission FUNCTION shape (reentrant).
data CalleeInfo = CalleeInfo
  { ciFormals :: !Int
  , ciResTy :: Type
  , ciReentrant :: !Bool
  }

data St = St
  { stTop :: !(M.Map Word64 J)
  , stLocal :: !(M.Map Word64 J)
  , stLocalOrd :: !(M.Map String Int)
  , stExt :: !(M.Map String J)
  , stCons :: !(M.Map String J)
  , stTyCons :: !(M.Map String J)
  , stFeat :: !(S.Set String)
  , stErr :: ![String]
  , stCallee :: !(M.Map Word64 CalleeInfo)
  , stTopOrd :: !(M.Map String Int)
  , stClaimed :: !(S.Set String)
  , stManifest :: !(M.Map String ManifestConst)
  , stHome :: !(String, String)
  }

newtype Ex a = Ex {runEx :: St -> (a, St)}

instance Functor Ex where
  fmap f (Ex g) = Ex $ \s -> let (a, s') = g s in (f a, s')

instance Applicative Ex where
  pure a = Ex $ \s -> (a, s)
  Ex f <*> Ex g = Ex $ \s -> let (h, s1) = f s; (a, s2) = g s1 in (h a, s2)

instance Monad Ex where
  Ex g >>= k = Ex $ \s -> let (a, s1) = g s in runEx (k a) s1

getsSt :: (St -> a) -> Ex a
getsSt f = Ex $ \s -> (f s, s)

modifySt :: (St -> St) -> Ex ()
modifySt f = Ex $ \s -> ((), f s)

feature :: String -> Ex ()
feature x = modifySt $ \s -> s {stFeat = S.insert x (stFeat s)}

failWith :: String -> Ex J
failWith msg = do
  modifySt $ \s -> s {stErr = msg : stErr s}
  pure (JStr "<error>")

-- ---------------------------------------------------------------------------

-- | The producer's part of the ADR 0006 profile tuple (spec V2.6).
-- tests/e2e/test_jstg_export.py checks it against profiles/initial-profile.json.
profileJ :: J
profileJ =
  obj
    [ ("profile_id", JStr "stable-ghc-9.14")
    , ("source_profile", JStr "stable-ghc-9.14")
    , ("jstg_abi", JStr "jstg-2.3-draft")
    , ("machine_model", JStr "jvm64")
    , ("word_bits", JNum 64)
    ]

exportModule :: ExportInput -> Either [String] J
exportModule ei = case reverse (stErr final) of
  [] -> Right doc
  errs -> Left errs
  where
    (doc, final) = runEx build (St M.empty M.empty M.empty M.empty M.empty M.empty S.empty [] M.empty M.empty S.empty M.empty (unit, modName))
    unit = unitString (moduleUnit (eiModule ei))
    modName = moduleNameString (moduleName (eiModule ei))

    build = do
      assignTop M.empty (concatMap topIds (eiBinds ei))
      mapM_ recordCallee (eiBinds ei)
      mapM_ localTyCon (eiTyCons ei)
      items <- mapM topItem (eiBinds ei)
      -- Emit private ordinals in allocation order within each name.
      manis <- getsSt (sortOn (\c -> (manifestOrd c, manifestKey c)) . M.elems . stManifest)
      synths <- mapM synthManifest manis
      s <- getsSt id
      -- See Note [External Manifest Constants] in StgToMstg: a
      -- synthesized home binding is a definition, so its stale
      -- external entry is dropped.
      let synthKeys = S.fromList (map manifestKey manis)
          exts = M.elems (M.filterWithKey (\k _ -> k `S.notMember` synthKeys) (stExt s))
      pure $
        obj
          [ ("format", JStr "jstg")
          , ("version", JStr "2.3-draft")
          , ("producer", obj [("ghc", JStr (eiGhcVersion ei)), ("frontend", JStr (eiFrontendVersion ei))])
          , ("module", obj [("unit", JStr unit), ("name", JStr modName)])
          , ("opt", JStr (eiOpt ei))
          , ("opt_flags", JArr (map JStr (eiOptFlags ei)))
          , ("profile", profileJ)
          , ("requires", JArr (map JStr (S.toAscList (stFeat s))))
          , ("bindings", JArr (items ++ synths))
          , ("constructors", JArr (M.elems (stCons s)))
          , ("tycons", JArr (M.elems (stTyCons s)))
          , ("externals", JArr exts)
          ]

    -- Top-level identities are fixed before any body is read, so a use that
    -- precedes its definition in document order still resolves.
    assignTop counts [] = modifySt $ \s -> s {stTopOrd = counts}
    assignTop counts (i : is) = do
      let n = idName i
          occ = nameOccName n
      if isExternalName n
        then do
          j <- globalId "binding" n
          modifySt $ \s -> s
            { stTop = M.insert (key i) j (stTop s)
            , stClaimed = S.insert (nsKey occ) (stClaimed s) }
          assignTop counts is
        else do
          let nk = nsKey occ
              k = M.findWithDefault 0 nk counts
              j =
                obj $
                  [ ("entity", JStr "binding")
                  , ("unit", JStr unit)
                  , ("module", JStr modName)
                  , ("name", JStr (occNameString occ))
                  , ("ord", JNum k)
                  ]
                    ++ nsFields occ
          modifySt $ \s -> s {stTop = M.insert (key i) j (stTop s)}
          assignTop (M.insert nk (k + 1) counts) is

    -- SHOW-A1 D3: pre-scan every top-level closure for the P1-P5
    -- trigger (P2/P3/P4 read the callee side from here).
    recordCallee = \case
      CompatStgTopLifted b -> mapM_ recordPair (snd (groupPairs b))
      CompatStgTopStringLit _ _ -> pure ()
      where
        recordPair (i, CompatStgRhsClosure _ _ upd args _ ty) =
          modifySt $ \s -> s {stCallee = M.insert (key i) (CalleeInfo (length args) ty (isReEntr upd)) (stCallee s)}
        recordPair _ = pure ()
        isReEntr = \case
          CompatReEntrant -> True
          _ -> False

    localTyCon tc
      | isAlgTyCon tc && not (isClassTyCon tc) && not (isNewTyCon tc) = do
          _ <- tyConRef tc
          mapM_ conRef (tyConDataCons tc)
      | otherwise = pure ()

    topItem = \case
      CompatStgTopStringLit i bs -> do
        j <- topRef i
        reps <- idReps i
        pure $
          obj
            [ ("kind", JStr "string")
            , ("binder", obj [("id", j), ("reps", reps), ("exported", JBool (isExportedId i))])
            , ("bytes", JStr (hexBytes bs))
            ]
      CompatStgTopLifted b -> do
        let (isRec, ps) = groupPairs b
        binds <- forM ps $ \(i, r) -> do
          resetLocals
          j <- topRef i
          reps <- idReps i
          rj <- rhsTop i r
          pure (obj ([("binder", obj [("id", j), ("reps", reps), ("exported", JBool (isExportedId i))]), ("rhs", rj)] ++ optFactsFields i r))
        pure (obj [("kind", JStr "bind"), ("rec", JBool isRec), ("binds", JArr binds)])

    topRef i = getsSt (M.lookup (key i) . stTop) >>= maybe (failWith ("top-level binder not assigned: " ++ occOf i)) pure

-- ---------------------------------------------------------------------------
-- Identity

key :: Id -> Word64
key = getKey . getUnique

occOf :: Id -> String
occOf = occNameString . nameOccName . idName

nsFields :: OccName -> [(String, J)]
nsFields occ = case fieldOcc_maybe occ of
  Just parent -> [("ns", JStr "f"), ("parent", JStr (unpackFS parent))]
  Nothing -> [("ns", JStr ns)]
  where
    sp = occNameSpace occ
    ns
      | isDataConNameSpace sp = "d"
      | isTcClsNameSpace sp = "t"
      | isTvNameSpace sp = "tv"
      | isVarNameSpace sp = "v"
      | otherwise = "?"

-- Note [Constructor namespaces are entity-keyed]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A 'DataCon' 'Name' is not always in the data namespace: 'type data'
-- constructors ('TypeData') elaborate to types, so GHC files them in the
-- type namespace ('isTcClsNameSpace'), while every JSTG consumer keys
-- constructor identities in @"d"@ (schema @constructorIdentity@, validator
-- V3.1/V9.1, 'conKeyOfWorker', the wired-in 'Codegen' matches) and tycon
-- identities in @"t"@. Deriving the JSTG @ns@ from the emitted entity --
-- rather than the GHC 'OccName' namespace -- keeps the producer on the
-- same invariant for all current and future GHC namespace placements.
-- Binding identities keep the 'OccName'-derived @ns@ ('v'/'tv'/'f'),
-- which stays significant there (see the local-ordinal 'nsKey').
entityNsFields :: String -> OccName -> [(String, J)]
entityNsFields "constructor" _ = [("ns", JStr "d")]
entityNsFields "tycon" _ = [("ns", JStr "t")]
entityNsFields _ occ = nsFields occ

-- | The ordinal counter key: namespace (and field parent) plus name.
nsKey :: OccName -> String
nsKey occ = render (obj (("name", JStr (occNameString occ)) : nsFields occ))

globalId :: String -> Name -> Ex J
globalId entity n = case nameModule_maybe n of
  Nothing -> failWith ("external name without a module: " ++ occNameString occ)
  Just m ->
    pure . obj $
      [ ("entity", JStr entity)
      , ("unit", JStr (unitString (moduleUnit m)))
      , ("module", JStr (moduleNameString (moduleName m)))
      , ("name", JStr (occNameString occ))
      ]
        ++ entityNsFields entity occ
  where
    occ = nameOccName n

resetLocals :: Ex ()
resetLocals = modifySt $ \s -> s {stLocal = M.empty, stLocalOrd = M.empty}

-- | Run a lexically scoped emission, restoring the local map afterwards
-- (Goal 0028). Only 'stLocal' is restored: ordinal allocation, accumulated
-- globals, features, and errors are preserved exactly.
withSavedLocals :: Ex a -> Ex a
withSavedLocals m = do
  saved <- getsSt stLocal
  a <- m
  modifySt $ \s -> s {stLocal = saved}
  pure a

-- | Introduce a local binder, in pre-order, and return its binder object.
introLocal :: Id -> Ex J
introLocal i = do
  j <- allocLocal i
  reps <- idReps i
  pure (obj [("id", j), ("reps", reps)])

-- | Allocate the identity half of a local binder ('introLocal'): the
-- pre-order ordinal entry, without any representation derivation.
allocLocal :: Id -> Ex J
allocLocal i = do
  let occ = nameOccName (idName i)
      nk = nsKey occ
  k <- getsSt (M.findWithDefault 0 nk . stLocalOrd)
  let j = obj ([("entity", JStr "binding"), ("name", JStr (occNameString occ)), ("ord", JNum k)] ++ nsFields occ)
  modifySt $ \s -> s {stLocal = M.insert (key i) j (stLocal s), stLocalOrd = M.insert nk (k + 1) (stLocalOrd s)}
  pure j

-- | Introduce a @let@/@let-no-escape@ binder, in pre-order, and return its
-- binder object.
--
-- Every STG @let@ binder is a heap closure, so its binder representation is
-- @["lifted"]@. The whole-type derivation ('idReps') fails only for a
-- 0-argument closure whose result type is representation-polymorphic: a
-- diverging join point such as the pattern-synonym fail continuation in
-- 'Distribution.Types.VersionRange.Internal.$mTZUpperBound'
-- (@$j :: forall (r :: RuntimeRep) (a :: TYPE r). a@, with its
-- type/RuntimeRep arguments erased in CoreToStg). The binder still denotes
-- the lifted closure; 'closureTypeReps' already omits @type_reps@ for the
-- unknowable result type.
introLetBinder :: Id -> CompatStgRhs -> Ex J
introLetBinder i (CompatStgRhsClosure _ _ _ args _ _)
  | null args
  , Nothing <- typePrimRep_maybe (idType i) = do
      j <- allocLocal i
      pure (obj [("id", j), ("reps", JArr [JStr "lifted"])])
introLetBinder i _ = introLocal i

-- | Resolve a use: local, then this module's top level, then external.
useId :: Id -> Ex J
useId i = do
  loc <- getsSt (M.lookup (key i) . stLocal)
  top <- getsSt (M.lookup (key i) . stTop)
  case (loc, top) of
    (Just j, _) -> pure j
    (Nothing, Just j) -> pure j
    (Nothing, Nothing)
      | isExternalName (idName i) -> case manifestConst i of
          -- See Note [External Manifest Constants] in StgToMstg: a
          -- manifest constant resolves to its synthesized home alias,
          -- so the foreign unit never appears as a binder (Rule V3.2)
          -- and no foreign external entry is recorded for it.
          Just (dc, lits) -> noteManifest i dc lits
          Nothing -> do
            j <- globalId "binding" (idName i)
            external i j
            pure j
      | otherwise -> failWith ("unbound internal binder: " ++ occOf i)

-- See Note [Private identities for manifest constants].
manifestAlias :: OccName -> Maybe Int -> Ex J
manifestAlias occ ordinal = do
  (homeUnit, homeMod) <- getsSt stHome
  pure . obj $
    [ ("entity", JStr "binding")
    , ("unit", JStr homeUnit)
    , ("module", JStr homeMod)
    , ("name", JStr (occNameString occ))
    ] ++ maybe [] (\n -> [("ord", JNum n)]) ordinal ++ nsFields occ

external :: Id -> J -> Ex ()
external i j = do
  let k = render j
  seen <- getsSt (M.member k . stExt)
  when (not seen) $ do
    det <- details (idDetails i)
    repsField <- case typePrimRep_maybe (idType i) of
      Just rs -> (\x -> [("reps", JArr x)]) <$> mapM repJ rs
      Nothing -> pure []
    dj <- deadEndFieldExt i
    let entry =
          obj $
            [ ("id", j)
            , ("arity", JNum (idArity i))
            , ("lf", JStr (lfName (idLFInfo_maybe i)))
            , ("details", JStr det)
            ]
              ++ repsField
              ++ dj
    modifySt $ \s -> s {stExt = M.insert k entry (stExt s)}
  where
    details = \case
      DataConWorkId dc -> conRef dc >> pure "con-worker"
      DataConWrapId _ -> pure "con-wrapper"
      RecSelId {} -> pure "record-selector"
      ClassOpId {} -> pure "class-op"
      PrimOpId {} -> pure "primop"
      FCallId {} -> pure "foreign"
      _ -> pure "other"
    lfName = \case
      Nothing -> "absent"
      Just LFReEntrant {} -> "function"
      Just LFThunk {} -> "thunk"
      Just LFCon {} -> "constructor"
      Just LFUnknown {} -> "unknown"
      Just LFUnlifted {} -> "unlifted"
      Just LFLetNoEscape {} -> "let-no-escape"

-- | One external manifest constant awaiting a synthesized home
-- binding (see Note [External Manifest Constants] in StgToMstg).
data ManifestConst = ManifestConst
  { manifestKey :: !String
  , manifestOrd :: !(Maybe Int)
  , manifestId :: !Id
  , manifestIdent :: !J
  , manifestCon :: !DataCon
  , manifestLits :: ![CompatLiteral]
  }

-- Note [Private identities for manifest constants]
-- A module can export a wrapper with the same occurrence as the
-- imported constant it wraps. Key the cache by the original foreign
-- identity so repeated uses agree and distinct imports stay distinct.
-- Only the synthesized definition moves into the home module. If the
-- global name is taken by a top-level definition or an earlier alias,
-- continue the top-level ordinal supply for that namespace (V3.3).
-- No foreign binder or GHC Unique reaches the document (V3.2).
noteManifest :: Id -> DataCon -> [CompatLiteral] -> Ex J
noteManifest i dc lits = do
  original <- globalId "binding" (idName i)
  let origin = render original
  cached <- getsSt (M.lookup origin . stManifest)
  case cached of
    Just entry -> pure (manifestIdent entry)
    Nothing -> do
      let occ = nameOccName (idName i)
          nk = nsKey occ
      taken <- getsSt (S.member nk . stClaimed)
      next <- getsSt (M.findWithDefault 0 nk . stTopOrd)
      let ordinal = if taken then Just next else Nothing
      j <- manifestAlias occ ordinal
      let entry = ManifestConst (render j) ordinal i j dc lits
      modifySt $ \s -> s
        { stManifest = M.insert origin entry (stManifest s)
        , stClaimed = S.insert nk (stClaimed s)
        , stTopOrd = if taken then M.insert nk (next + 1) (stTopOrd s) else stTopOrd s }
      pure j

-- | The manifest-constant subset of interface unfoldings: a lifted
-- heap constant whose evaluated unfolding template is a
-- data-constructor worker applied to types and literals only (see
-- Note [External Manifest Constants] in StgToMstg).
manifestConst :: Id -> Maybe (DataCon, [CompatLiteral])
manifestConst i = case typePrimRep_maybe (idType i) of
  -- Only lifted heap values materialize as home bindings: unlifted
  -- and erased tokens ('void#', 'realWorld#', '(##)') keep their
  -- backend token treatment and must never gain a heap binding.
  Just [BoxedRep (Just Lifted)] -> case idUnfolding i of
    u@(CoreUnfolding {})
      | isEvaldUnfolding u -> case collectArgs (uf_tmpl u) of
          (Var f, args)
            | Just dc <- isDataConId_maybe f -> case mapM argLit args of
                Just mparts -> Just (dc, [l | Just l <- mparts])
                Nothing -> Nothing
          _ -> Nothing
    _ -> Nothing
  _ -> Nothing
  where
    -- Type arguments instantiate the constructor; every other
    -- non-literal argument (coercions, ticks, casts, nested values)
    -- refuses, keeping materialization to closed literals.
    argLit :: CoreArg -> Maybe (Maybe CompatLiteral)
    argLit (Type _) = Just Nothing
    -- BigNat exclusion, twin of StgToMstg's 'argLit': a
    -- 'LitNumBigNat' rides an 'unlifted' ByteArray# field with no
    -- static-wire encoding, so keep the plain external entry
    -- (upstream simpl021). See Note [External Manifest Constants].
    argLit (Lit (CompatLitNumber nt _)) | compatLitNumIsBigNat nt = Nothing
    argLit (Lit l) = Just (Just l)
    argLit _ = Nothing

-- | Emit the synthesized home binding for one external manifest
-- constant (see Note [External Manifest Constants] in StgToMstg): a
-- non-recursive constructor binding over translated literal
-- arguments, shaped exactly like a home 'CompatStgRhsCon' item. The binder
-- defines the home alias from 'manifestAlias' (which 'useId' already
-- handed to every recorded use), so the foreign unit never appears as
-- a binder (Rule V3.2). The alias is module-private materialization,
-- never an export of this module, so 'exported' is 'False'.
synthManifest :: ManifestConst -> Ex J
synthManifest mc = do
  resetLocals
  reps <- idReps (manifestId mc)
  cid <- conRef (manifestCon mc)
  as <- mapM (fmap (\lj -> obj [("lit", lj)]) . lit) (manifestLits mc)
  let j = manifestIdent mc
      rj = obj [("kind", JStr "con"), ("ccs", JStr "caf"), ("con", cid), ("args", JArr as)]
      bindJ =
        obj
          [ ("binder", obj [("id", j), ("reps", reps), ("exported", JBool False)])
          , ("rhs", rj)
          ]
  pure (obj [("kind", JStr "bind"), ("rec", JBool False), ("binds", JArr [bindJ])])

conRef :: DataCon -> Ex J
conRef dc = do
  -- See Note [Constructor namespaces are entity-keyed].
  cid <- globalId "constructor" (dataConName dc)
  let k = render cid
  seen <- getsSt (M.member k . stCons)
  when (not seen) $ do
    -- Insert first, so a type that refers back to this constructor terminates.
    modifySt $ \s -> s {stCons = M.insert k (obj [("id", cid)]) (stCons s)}
    tc <- tyConRef (dataConTyCon dc)
    shape <-
      if isUnboxedTupleDataCon dc
        then pure [("unboxed", JStr "tuple")]
        else
          if isUnboxedSumDataCon dc
            then pure [("unboxed", JStr "sum")]
            else do
              fields <- forM (dataConRepArgTys dc) $ \st ->
                case typePrimRep_maybe (scaledThing st) of
                  Just rs -> mapM repJ rs
                  Nothing -> (: []) <$> failWith ("constructor field representation not known: " ++ render cid)
              pure [("field_reps", JArr (concat fields))]
    let entry =
          obj $
            [ ("id", cid)
            , ("tycon", tc)
            , ("tag", JNum (dataConTag dc))
            , ("rep_arity", JNum (dataConRepArity dc))
            ]
              ++ shape
    modifySt $ \s -> s {stCons = M.insert k entry (stCons s)}
  pure cid

tyConRef :: TyCon -> Ex J
tyConRef tc = do
  tid <- globalId "tycon" (tyConName tc)
  let k = render tid
  seen <- getsSt (M.member k . stTyCons)
  when (not seen) $ do
    cons <- forM (tyConDataCons tc) $ \dc -> do
      cid <- globalId "constructor" (dataConName dc)
      pure (obj [("id", cid), ("tag", JNum (dataConTag dc))])
    modifySt $ \s -> s {stTyCons = M.insert k (obj [("id", tid), ("constructors", JArr cons)]) (stTyCons s)}
  pure tid

-- ---------------------------------------------------------------------------
-- Representations

repJ :: PrimRep -> Ex J
repJ = \case
  BoxedRep (Just Lifted) -> s "lifted"
  BoxedRep (Just Unlifted) -> s "unlifted"
  BoxedRep Nothing -> s "boxed"
  Int8Rep -> s "int8"
  Int16Rep -> s "int16"
  Int32Rep -> s "int32"
  Int64Rep -> s "int64"
  IntRep -> s "int"
  Word8Rep -> s "word8"
  Word16Rep -> s "word16"
  Word32Rep -> s "word32"
  Word64Rep -> s "word64"
  WordRep -> s "word"
  AddrRep -> s "addr"
  FloatRep -> s "float"
  DoubleRep -> s "double"
  VecRep n e -> feature "vec" >> s ("vec:" ++ show n ++ ":" ++ elemName e)
  where
    s = pure . JStr
    elemName = \case
      Int8ElemRep -> "int8"
      Int16ElemRep -> "int16"
      Int32ElemRep -> "int32"
      Int64ElemRep -> "int64"
      Word8ElemRep -> "word8"
      Word16ElemRep -> "word16"
      Word32ElemRep -> "word32"
      Word64ElemRep -> "word64"
      FloatElemRep -> "float"
      DoubleElemRep -> "double"

repsOf :: String -> Type -> Ex J
repsOf what t = case typePrimRep_maybe t of
  Just rs -> JArr <$> mapM repJ rs
  Nothing -> failWith ("representation not known: " ++ what)

idReps :: Id -> Ex J
idReps i = repsOf ("binder " ++ occOf i) (idType i)

-- Note [Representation-polymorphic operation results]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A primop application can reach codegen input with a
-- representation-polymorphic result type: GHC tolerates representation
-- polymorphism in a primop's result (positive) position, e.g. @raise# ::
-- a_levpoly -> b_reppoly@ (Note [Positional information in
-- representation-polymorphism errors] in GHC.Tc.Types.Origin), so @error@,
-- @undefined@ and @throw@ end in @raise#@ at @a :: TYPE r@. On such a type
-- 'typePrimRep_maybe' answers 'Nothing' for a scalar result and panics for
-- an unboxed-tuple one (@raiseIO#@), because the TupleRep mapping applies
-- the panicking 'runtimeRepPrimRep' per element ('tupleRepDataCon' in
-- GHC.Builtin.Types).
--
-- Native codegen assigns no result registers from @res_ty@ for these
-- out-of-line never-returning operators ('cmmPrimOpApp' takes the external
-- path in GHC.StgToCmm.Prim), and the backend carries a LIFTED
-- representative per result lane ('Primops.resultRepPoly' checks void
-- against non-void only). So a closed result type keeps the whole-type
-- derivation (identical output), while a result type mentioning variables
-- is split into unboxed-tuple lanes: lanes with a known representation
-- keep their exact derivation (including @[]@ for 'State#' and @"boxed"@
-- for levity polymorphism). An unknowable lane is written as the @"lifted"@
-- representative (spec V8.1) only for the five never-returning raise
-- primops ('neverReturningRaisePrimops'); any other primop with an
-- unknowable lane refuses the module, so a future GHC pin that relaxes the
-- representation-polymorphism check for a returning primop cannot silently
-- gain a placeholder lane. GHC's check currently rejects every other
-- representation-polymorphic primop use (GHC-55287), so only the raise
-- family reaches the placeholder through source. Foreign and primcall
-- results are always concrete (Note [Foreign call results] in
-- GHC.StgToCmm.Prim), so those keep the whole-type derivation and its
-- refusal. Closure @type_reps@ (the 'CompatStgRhsClosure' result type, optional
-- in the schema) omits the field when any lane is unknowable, matching the
-- scalar rule; that also avoids the tuple panic there.
opResultReps :: CompatStgOp -> Type -> Ex J
opResultReps (CompatStgPrimOp p) ty
  | isEmptyVarSet (tyCoVarsOfType ty) = case typePrimRep_maybe ty of
      Just rs -> JArr <$> mapM repJ rs
      Nothing -> failWith "representation not known: operation result"
  | otherwise = JArr . concat <$> mapM (laneReps p) (laneTypes ty)
opResultReps _ ty = repsOf "operation result" ty

-- | The unboxed-tuple lanes of a result type, recursively; any other type
-- is its own single lane. Instantiation is through the tuple 'DataCon', so
-- kind and levity arguments never surface as lanes.
laneTypes :: Type -> [Type]
laneTypes t = case splitTyConApp_maybe t of
  Just (tc, args)
    | isUnboxedTupleTyCon tc
    , [dc] <- tyConDataCons tc ->
        concatMap (laneTypes . scaledThing) (dataConInstArgTys dc args)
  _ -> [t]

-- | The primops that may use the @"lifted"@ representative (spec V8.1)
-- for an unknowable result lane: exactly the five never-returning raise
-- primops, matched by 'GHC.Builtin.PrimOps.primOpOcc' name. The
-- membership test lives here alone; 'laneReps' is its only caller.
neverReturningRaisePrimops :: [String]
neverReturningRaisePrimops =
  [ "raise#"
  , "raiseIO#"
  , "raiseUnderflow#"
  , "raiseOverflow#"
  , "raiseDivZero#"
  ]

laneReps :: PrimOp -> Type -> Ex [J]
laneReps p t = case typePrimRep_maybe t of
  Just rs -> mapM repJ rs
  Nothing
    | occNameString (primOpOcc p) `elem` neverReturningRaisePrimops ->
        pure [JStr "lifted"]
    | otherwise ->
        failWith "representation not known: operation result" >> pure []

-- | The primops whose sites carry @result_tycon@ (ADR 0017 D1 closed
-- list, spec V6.6). Naming another primop here requires a numbered
-- spec Revision. The membership test lives here alone;
-- 'resultTyconField' is its only caller.
resultTyconPrimops :: [String]
resultTyconPrimops =
  [ "tagToEnum#"
  ]

-- | The @result_tycon@ field of an operation expression (spec V6.6):
-- the 'TYCON' identity of the @CompatStgOpApp@ result type's head type
-- constructor. Absent on every other operation, including primops
-- with an enumeration result type ('raise#', ADR 0017 D1).
--
-- The result type MUST be a @TyConApp@ of an 'isEnumerationTyCon'
-- type constructor, mirroring GHC's own backend read
-- (@tyConAppTyCon_maybe res_ty@ asserted 'isEnumerationTyCon' in
-- @GHC.StgToCmm.Prim@). Anything else refuses the module (R9
-- 'failWith'): GHC's typechecker already rejects non-enumeration
-- sites (GHC-49356), so through source this is unreachable, exactly
-- like native's own backend assertion.
--
-- Completeness (ADR 0017 D3): every constructor of the named type
-- constructor gets a 'conRef', so the validator's nullary check and
-- the reader's tag resolution always have entries to read.
resultTyconField :: CompatStgOp -> Type -> Ex [(String, J)]
resultTyconField (CompatStgPrimOp p) ty
  | occNameString (primOpOcc p) `elem` resultTyconPrimops =
      case splitTyConApp_maybe ty of
        Just (tc, _)
          | isEnumerationTyCon tc -> do
              tid <- tyConRef tc
              mapM_ conRef (tyConDataCons tc)
              pure [("result_tycon", tid)]
          | otherwise ->
              failWith
                ( "tagToEnum# result type "
                    ++ occNameString (nameOccName (tyConName tc))
                    ++ " is not an enumeration"
                )
                >> pure []
        Nothing ->
          failWith "tagToEnum# applied to a non-concrete result type" >> pure []
resultTyconField _ _ = pure []

-- | The @type_reps@ of a closure RHS: the exact derivation when every lane
-- is known, omitted otherwise.
closureTypeReps :: Type -> Ex [(String, J)]
closureTypeReps ty = maybe [] (\x -> [("type_reps", JArr x)]) <$> closureTypeRepsAtoms ty

-- | The same derivation as 'closureTypeReps' as bare rep atoms, for the
-- SHOW-A1 P4 comparison (which reads what the callee emits).
closureTypeRepsAtoms :: Type -> Ex (Maybe [J])
closureTypeRepsAtoms ty
  | isEmptyVarSet (tyCoVarsOfType ty) = case typePrimRep_maybe ty of
      Just rs -> Just <$> mapM repJ rs
      Nothing -> pure Nothing
  | otherwise = case mapM typePrimRep_maybe (laneTypes ty) of
      Just rss -> Just <$> mapM repJ (concat rss)
      Nothing -> pure Nothing

-- ---------------------------------------------------------------------------
-- Bindings and expressions

-- | SHOW-A1 exporter plumbing (D3): the trigger deciding whether a tail call
-- is GHC's erased empty case. 'Nothing' keeps the bare @app@; @Just reps@
-- wraps it, with @reps@ the callee's concrete result-rep atoms (what
-- admission checks, D4 binder rule). The live trigger is
-- 'a1EmptyCaseTrigger'; the parameter stays for the never-reconstruct
-- mutant.
type EmptyCaseTrigger = CompatStgExpr -> Type -> Ex (Maybe [J])

-- | Fail-closed default trigger: never reconstruct. Kept for the
-- never-reconstruct mutant; the live wiring is 'a1EmptyCaseTrigger'.
neverEmptyCase :: EmptyCaseTrigger
neverEmptyCase _ _ = pure Nothing

-- | The normative SHOW-A1 D3 P1-P5 trigger: reconstruct the erased empty
-- case iff the tail is a saturated call to a known dead-ending function
-- whose concrete result reps mismatch the tail's. Returns the callee's
-- concrete result-rep atoms (what admission checks, D4 binder rule).
a1EmptyCaseTrigger :: EmptyCaseTrigger
a1EmptyCaseTrigger (CompatStgApp f args) ty = do
  callee <- getsSt (M.lookup (key f) . stCallee)
  isLocal <- getsSt (M.member (key f) . stLocal)
  -- P2 excludes local join/function binders (never in stTop).
  if isLocal
    then pure Nothing
    else case callee of
      Just ci -> intraTrigger f args ty ci
      Nothing
        | isExternalName (idName f) -> importTrigger f args ty
        | otherwise -> pure Nothing
a1EmptyCaseTrigger _ _ = pure Nothing

-- | P1-P5 with the callee side from the intra-document pre-scan (D3).
intraTrigger :: Id -> [CompatStgArg] -> Type -> CalleeInfo -> Ex (Maybe [J])
intraTrigger f args ty ci
  -- P2: the admission FUNCTION shape (SDA-9).
  | not (ciReentrant ci && ciFormals ci >= 1) = pure Nothing
  -- P3: saturated on the post-unarise formal count the callee emits.
  | length args /= ciFormals ci = pure Nothing
  | otherwise = do
      mHave <- closureTypeRepsAtoms (ciResTy ci)
      p4p5 f args ty mHave

-- | P1-P5 with the callee side derived from the interface (D3 P3/P4:
-- 'idFunRepArity', Core-arity result stripping; D6f census-checked).
importTrigger :: Id -> [CompatStgArg] -> Type -> Ex (Maybe [J])
importTrigger f args ty
  -- P2: interface type/arity plus the FUNCTION shape.
  | idArity f < 1 = pure Nothing
  | not (isFunLf (idLFInfo_maybe f)) = pure Nothing
  -- P3: saturated on the RepArity (void counts 1).
  | length args /= idFunRepArity f = pure Nothing
  | otherwise = do
      mHave <- closureTypeRepsAtoms (stripResultTy (idArity f) (idType f))
      p4p5 f args ty mHave
  where
    isFunLf = \case
      Just LFReEntrant {} -> True
      _ -> False

-- | P4 (concrete rep mismatch on emitted reps, both sides present,
-- non-empty, @boxed@-free, differing) then P5 (GHC confirms divergence
-- at this arity, F1/SA1-2). Either failing keeps the bare @app@.
p4p5 :: Id -> [CompatStgArg] -> Type -> Maybe [J] -> Ex (Maybe [J])
p4p5 f args ty mHave = do
  mWant <- closureTypeRepsAtoms ty
  case (mHave, mWant) of
    (Just have, Just want)
      | not (null have)
      , not (null want)
      , all (not . isBoxedAtom) have
      , all (not . isBoxedAtom) want
      , repAtomsDiffer have want
      , isDeadEndAppSig (idDmdSig f) (length args) -> pure (Just have)
    _ -> pure Nothing

-- | 'J' carries no 'Eq' instance; rep atoms compare by rendering.
repAtomsDiffer :: [J] -> [J] -> Bool
repAtomsDiffer a b = render (JArr a) /= render (JArr b)

isBoxedAtom :: J -> Bool
isBoxedAtom (JStr "boxed") = True
isBoxedAtom _ = False

-- | Strip @forall@s and @n@ arrows (Core arity) to reach a result type
-- (D3 P4 cross-module derivation).
stripResultTy :: Int -> Type -> Type
stripResultTy n t
  | n <= 0 = snd (splitForAllTyVars t)
  | otherwise = case splitFunTy_maybe (snd (splitForAllTyVars t)) of
      Just (_, _, _, res) -> stripResultTy (n - 1) res
      Nothing -> snd (splitForAllTyVars t)

-- | Wrap the already-built @app@ node in the reconstructed empty-case marker
-- when the trigger fires. @dead_end@ emission lives at the top-level bind
-- site ('rhsTop') and on @externals[]@ ('external').
-- SHOW-A1 D3/F2: the trigger is offered every tail call, with the
-- expected tail type threaded down by 'exprExp' (closure bodies, alt
-- rhs, let bodies; LNE closures take the ENCLOSING tail, SDR-6).
reconstructEmptyCase :: CompatStgExpr -> Type -> J -> Ex J
reconstructEmptyCase = reconstructEmptyCaseWith a1EmptyCaseTrigger

reconstructEmptyCaseWith :: EmptyCaseTrigger -> CompatStgExpr -> Type -> J -> Ex J
reconstructEmptyCaseWith trigger body ty appJ = do
  decision <- trigger body ty
  case decision of
    Nothing -> pure appJ
    Just reps -> emitEmptyCase reps appJ

-- | Emit the reconstructed marker @case \<app> of \<binder> { alts: [] }@.
-- The binder carries the callee's concrete result reps (D4 binder rule) and
-- the @alt_type@ follows the D3/SDA-8 length rule.
emitEmptyCase :: [J] -> J -> Ex J
emitEmptyCase reps appJ = do
  bid <- emptyCaseBinderId
  let binder = obj [("id", bid), ("reps", JArr reps)]
  pure (obj [("e", JStr "case"), ("scrut", appJ), ("binder", binder), ("alt_type", emptyCaseAltType reps), ("alts", JArr [])])

-- | The D3/SDA-8 length rule: 2+ lanes -> @multi@, one @lifted@ lane ->
-- @poly@, one other lane -> @prim@ with that rep. V6.4'a checks this
-- mechanically (A1-TODO(SDR) SDA-8: the validator rule itself is SDR-owned).
emptyCaseAltType :: [J] -> J
emptyCaseAltType [JStr "lifted"] = obj [("t", JStr "poly")]
emptyCaseAltType [r] = obj [("t", JStr "prim"), ("rep", r)]
emptyCaseAltType rs = obj [("t", JStr "multi"), ("arity", JNum (length rs))]

-- | The @$jvm_empty_case@ binder id: per-top-level-binding pre-order ordinal
-- under the reserved name (V3.4), allocated through 'stLocalOrd' exactly like
-- 'introLocal' (SDR-1). No 'stLocal' entry: nothing references the binder.
emptyCaseBinderId :: Ex J
emptyCaseBinderId = do
  let occ = mkVarOcc "$jvm_empty_case"
      nk = nsKey occ
  k <- getsSt (M.findWithDefault 0 nk . stLocalOrd)
  modifySt $ \s -> s {stLocalOrd = M.insert nk (k + 1) (stLocalOrd s)}
  pure (obj ([("entity", JStr "binding"), ("name", JStr "$jvm_empty_case"), ("ord", JNum k)] ++ nsFields occ))

groupPairs :: GenStgBinding pass -> (Bool, [(BinderP pass, GenStgRhs pass)])
groupPairs (CompatStgNonRec i r) = (False, [(i, r)])
groupPairs (CompatStgRec ps) = (True, ps)

topIds :: CompatStgTopBinding -> [Id]
topIds = map fst . compatStgTopBinders

-- | 'CostCentreStack' is abstract; its forms are told apart by the exported
-- predicates. GHC gives a CAF a singleton stack of its CAF cost centre even
-- without profiling (measured on the corpus: N01Thunk, S10Unused), so that
-- form is "caf" and declares no feature. Any other singleton means profiling.
ccsJ :: CostCentreStack -> Ex J
ccsJ ccs
  | isCurrentCCS ccs = pure (JStr "current")
  | isCafCCS ccs = pure (JStr "caf")
  | Just _ <- maybeSingletonCCS ccs = feature "profiling" >> pure (JStr "singleton")
  | otherwise = pure (JStr "dont-care")

-- | Top-level 'rhs' with the F1 @dead_end@ fact (D3-P5 emission).
rhsTop :: Id -> CompatStgRhs -> Ex J
rhsTop i r = do
  rj <- rhs r
  dj <- deadEndFieldTop i r
  pure (addFields dj rj)

-- | The F1 @dead_end@ fact for a top-level closure: reentrant, with
-- formals, whose demand signature dead-ends at its saturated arity.
deadEndFieldTop :: Id -> CompatStgRhs -> Ex [(String, J)]
deadEndFieldTop i (CompatStgRhsClosure _ _ CompatReEntrant args _ _)
  | not (null args)
  , isDeadEndAppSig (idDmdSig i) (length args) = pure [("dead_end", JBool True)]
deadEndFieldTop _ _ = pure []

-- | The F1 @dead_end@ fact for an @externals[]@ entry: an interface Id
-- with the FUNCTION shape and a dead-ending signature at its RepArity.
deadEndFieldExt :: Id -> Ex [(String, J)]
deadEndFieldExt i = case idLFInfo_maybe i of
  Just LFReEntrant {}
    | isDeadEndAppSig (idDmdSig i) (idFunRepArity i) -> pure [("dead_end", JBool True)]
  _ -> pure []

-- Note [OptFacts WHNF soundness]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The 2.3-draft @opt_facts@ keys on a @binds[]@ entry (@tag_sig@,
-- @one_shot@, @strictness@, @cpr@) may only claim what GHC's own
-- analysis guarantees; an unevaluated thunk must never be announced as
-- evaluated. @tag_sig@ is therefore emitted only when WHNF is certain:
-- a constructor RHS ('CompatStgRhsCon') is that constructor's application, an
-- STG closure with formals is a function (a value by construction), and
-- 'idLFInfo_maybe' is trusted only for 'LFCon' (known constructor),
-- 'LFReEntrant' on a function, and 'LFUnlifted' (always evaluated).
-- 'LFThunk', 'LFUnknown', and a bare 'LFReEntrant' on a nullary closure
-- claim nothing. Tags outside the reader's @con_tag_1..8@ vocabulary,
-- and unboxed tuple/sum constructors (whose tag is not a case-dispatch
-- tag), fall back to @"whnf"@. @strictness@ reuses GHC's own demand
-- predicates ('isAbsDmd' to @"A"@, 'isStrictDmd' to @"S"@, anything else
-- to @"L"@) and @one_shot@ reuses 'isOneShotInfo'; both ride closures
-- only and only when the demand arity matches the closure's formal
-- count, so the reader's V-opt arity gate can never refuse our own
-- documents. @cpr@ is @"flat_con"@ exactly when 'idCprSig' says so.
-- Absent facts are omitted keys, never @"unknown"@ sentinels.

-- | The 2.3-draft @opt_facts@ keys for one @binds[]@ entry (pure: the
-- tag arithmetic needs no table). See Note [OptFacts WHNF soundness].
optFactsFields :: Id -> CompatStgRhs -> [(String, J)]
optFactsFields i r = tagField ++ cprField ++ argFields
  where
    tagField = maybe [] (\t -> [("tag_sig", JStr t)]) (tagSigOf i r)
    -- The raw 'Cpr' constructors are hidden; 'asConCpr' maps both the
    -- nested and the flat constructor form to 'Just (tag, [])', so flatness
    -- is decided by structural equality against the 'flatConCpr' smart
    -- constructor. A nested 'ConCpr_' (even nullary) is never "flat_con".
    cprField =
      let CprSig (CprType _ cpr) = idCprSig i
       in case asConCpr cpr of
            Just (tag, []) | cpr == flatConCpr tag -> [("cpr", JStr "flat_con")]
            _ -> []
    argFields = case r of
      CompatStgRhsClosure _ _ _ args _ _
        | not (null args)
        , ds <- fst (splitDmdSig (idDmdSig i))
        , length ds == length args ->
            [ ("one_shot", JArr (map (JBool . isOneShotInfo . idOneShotInfo) args))
            , ("strictness", JArr (map (JStr . demandToken) ds))
            ]
      _ -> []
    demandToken d
      | isAbsDmd d = "A"
      | isStrictDmd d = "S"
      | otherwise = "L"

-- | The @tag_sig@ value for one binder, or 'Nothing' when WHNF cannot
-- be proven. See Note [OptFacts WHNF soundness].
tagSigOf :: Id -> CompatStgRhs -> Maybe String
tagSigOf _ (CompatStgRhsCon _ dc _ _ _ _) = Just (conTagName dc)
tagSigOf i (CompatStgRhsClosure _ _ _ args _ _) = case idLFInfo_maybe i of
  Just (LFCon dc) -> Just (conTagName dc)
  Just LFReEntrant {}
    | not (null args) -> Just "whnf"
  Just LFUnlifted {} -> Just "whnf"
  Just LFLetNoEscape {}
    | not (null args) -> Just "whnf"
  Just LFThunk {} -> Nothing
  Just (LFUnknown _) -> Nothing
  Nothing
    | not (null args) -> Just "whnf"
  _ -> Nothing

-- | A constructor's @tag_sig@: @con_tag_k@ inside the reader's
-- vocabulary, @"whnf"@ otherwise. Unboxed tuple/sum constructors are
-- values but carry no case-dispatch tag.
conTagName :: DataCon -> String
conTagName dc
  | isUnboxedTupleDataCon dc || isUnboxedSumDataCon dc = "whnf"
  | tag >= 1 && tag <= 8 = "con_tag_" ++ show tag
  | otherwise = "whnf"
  where
    tag = dataConTag dc

addFields :: [(String, J)] -> J -> J
addFields fs (JObj kvs) = JObj (kvs ++ fs)
addFields _ j = j

rhs :: CompatStgRhs -> Ex J
rhs = \case
  CompatStgRhsClosure fvs ccs upd args body ty ->
    closureJ fvs ccs upd args body ty (Just ty)
  CompatStgRhsCon ccs dc _conNumber ticks args _ty -> do
    c <- ccsJ ccs
    cid <- conRef dc
    as <- mapM arg args
    tickField <- if null ticks then pure [] else feature "ticks" >> pure [("ticks", JArr (map (JStr . tickName) ticks))]
    pure . obj $ [("kind", JStr "con"), ("ccs", c), ("con", cid), ("args", JArr as)] ++ tickField

-- | LNE-bound RHS (SHOW-A1 D3/F2, SDR-6): the expected tail is the
-- ENCLOSING tail, never the closure's own 'ty' (admission checks LNE
-- bodies against the outer tail). 'Nothing' (the let sits outside any
-- tail position) disables the trigger throughout the closure.
rhsLne :: Maybe Type -> CompatStgRhs -> Ex J
rhsLne mTail = \case
  CompatStgRhsClosure fvs ccs upd args body ty ->
    closureJ fvs ccs upd args body ty mTail
  r -> rhs r

-- | Closure RHS with the SHOW-A1 D3/F2 expected tail threaded to
-- 'exprExp': the closure's own result type, except for
-- let-no-escape-bound closures, where the caller passes the enclosing
-- tail (SDR-6).
closureJ :: DIdSet -> CostCentreStack -> CompatUpdateFlag -> [Id] -> CompatStgExpr -> Type -> Maybe Type -> Ex J
closureJ fvs ccs upd args body ty mTail = do
  c <- ccsJ ccs
  free <- mapM useId (dVarSetElems fvs)
  (as, b) <- withSavedLocals $ do
    as <- mapM introLocal args
    b <- exprExp mTail body
    pure (as, b)
  tyReps <- closureTypeReps ty
  pure . obj $
    [ ("kind", JStr "closure")
    , ("update", JStr (updName upd))
    , ("ccs", c)
    , ("free", JArr free)
    , ("args", JArr as)
    , ("body", b)
    ]
      ++ tyReps
  where
    updName = \case
      CompatReEntrant -> "reentrant"
      CompatUpdatable -> "updatable"
      CompatSingleEntry -> "single-entry"
      CompatJumpedTo -> "jumped-to"

expr :: CompatStgExpr -> Ex J
expr = exprExp Nothing

-- | 'expr' with the SHOW-A1 D3/F2 expected tail type: 'Just' at tail
-- positions (closure bodies via 'rhs'/'rhsLne', alt rhs, let bodies,
-- through ticks), 'Nothing' elsewhere (scrutinees). A tail 'CompatStgApp'
-- is offered to the reconstruction trigger (fail-closed default:
-- keep the bare app).
exprExp :: Maybe Type -> CompatStgExpr -> Ex J
exprExp mTail = \case
  CompatStgApp f as -> do
    fj <- useId f
    aj <- mapM arg as
    let appJ = obj [("e", JStr "app"), ("fun", fj), ("args", JArr aj)]
    case mTail of
      Nothing -> pure appJ
      Just ty -> reconstructEmptyCase (CompatStgApp f as) ty appJ
  CompatStgLit l -> do
    lj <- lit l
    pure (obj [("e", JStr "lit"), ("lit", lj)])
  CompatStgConApp dc _conNumber as _reps -> do
    cj <- conRef dc
    aj <- mapM arg as
    rj <- conAppReps dc
    pure (obj [("e", JStr "con"), ("con", cj), ("args", JArr aj), ("arg_reps", rj)])
  CompatStgOpApp op as ty -> do
    oj <- opJ op
    aj <- mapM arg as
    rr <- opResultReps op ty
    tc <- resultTyconField op ty
    pure (obj ([("e", JStr "op"), ("op", oj), ("args", JArr aj), ("result_reps", rr)] ++ tc))
  CompatStgCase scrut b at alts -> do
    sj <- expr scrut
    atj <- altType at
    (bj, aj) <- withSavedLocals $ do
      bj <- introLocal b
      aj <- mapM (alt mTail) alts
      pure (bj, aj)
    pure (obj [("e", JStr "case"), ("scrut", sj), ("binder", bj), ("alt_type", atj), ("alts", JArr aj)])
  CompatStgLet _ b body -> letExpr "let" rhs b body mTail
  CompatStgLetNoEscape _ b body -> letExpr "let-no-escape" (rhsLne mTail) b body mTail
  CompatStgTick t body -> do
    feature "ticks"
    bj <- exprExp mTail body
    pure (obj [("e", JStr "tick"), ("tick", JStr (tickName t)), ("body", bj)])
  where
    letExpr tag rhsB b body mTailLet = do
      let (isRec, ps) = groupPairs b
      (binders, rhss, bj) <- withSavedLocals $ do
        binders <- mapM (uncurry introLetBinder) ps
        rhss <- mapM (rhsB . snd) ps
        bj <- exprExp mTailLet body
        pure (binders, rhss, bj)
      pure . obj $
        [ ("e", JStr tag)
        , ("rec", JBool isRec)
        , ("binds", JArr [obj ([("binder", x), ("rhs", rj)] ++ optFactsFields i rhsStg) | ((i, rhsStg), x, rj) <- zip3 ps binders rhss])
        , ("body", bj)
        ]
    alt mTailAlt (CompatStgAlt con bs r) = do
      cj <- altCon con
      (bjs, rj) <- withSavedLocals $ do
        bjs <- mapM introLocal bs
        rj <- exprExp mTailAlt r
        pure (bjs, rj)
      pure (obj [("con", cj), ("binders", JArr bjs), ("rhs", rj)])

arg :: CompatStgArg -> Ex J
arg = \case
  CompatStgVarArg i -> (\j -> obj [("var", j)]) <$> useId i
  CompatStgLitArg l -> (\j -> obj [("lit", j)]) <$> lit l

-- | The @arg_reps@ of a constructor application, derived from the 'DataCon'
-- representation and argument types rather than the 'CompatStgConApp' field.
--
-- GHC's 'CompatStgConApp' carries a @[[PrimRep]]@ field, but at codegen input it
-- is never a usable value: the unariser writes @[]@ at every 'CompatStgConApp' it
-- builds, and 'GHC.Stg.EnforceEpt' replaces the field with a bottom
-- (@panic "mkSeqs shouldn't use the type arg"@) when it rebuilds a
-- strict-field application with possibly untagged arguments. Native codegen
-- never reads the field, and neither do we: the pattern above ignores it.
--
-- Only unboxed sums ever carry a non-empty field (Note [Representations in
-- CompatStgConApp] in GHC.Stg.Unarise), and unarise eliminates those before
-- codegen, so in codegen-input STG the derived value is always @[]@
-- (spec V6.2). The sum case is unreachable and fails loudly if it ever
-- fires.
conAppReps :: DataCon -> Ex J
conAppReps dc
  | isUnboxedSumDataCon dc = failWith "unboxed sum application in codegen-input STG"
  | otherwise = pure (JArr [])

altType :: CompatAltType -> Ex J
altType = \case
  CompatPolyAlt -> pure (obj [("t", JStr "poly")])
  CompatMultiValAlt n -> pure (obj [("t", JStr "multi"), ("arity", JNum n)])
  CompatAlgAlt tc -> (\j -> obj [("t", JStr "alg"), ("tycon", j)]) <$> tyConRef tc
  CompatPrimAlt r -> (\j -> obj [("t", JStr "prim"), ("rep", j)]) <$> repJ r

altCon :: AltCon -> Ex J
altCon = \case
  DEFAULT -> pure (obj [("c", JStr "default")])
  DataAlt dc -> (\j -> obj [("c", JStr "data"), ("con", j)]) <$> conRef dc
  LitAlt l -> (\j -> obj [("c", JStr "lit"), ("lit", j)]) <$> lit l

lit :: CompatLiteral -> Ex J
lit = \case
  CompatLitChar c -> pure (obj [("l", JStr "char"), ("value", JStr (show (fromEnum c)))])
  CompatLitNumber nt n -> do
    when (compatLitNumIsBigNat nt) (feature "bignat")
    pure (obj [("l", JStr "number"), ("type", JStr (compatLitNumTypeName nt)), ("value", JStr (show n))])
  CompatLitString bs -> pure (obj [("l", JStr "string"), ("bytes", JStr (hexBytes bs))])
  CompatLitNullAddr -> pure (obj [("l", JStr "null-addr")])
  CompatLitRubbish _ rr -> do
    feature "rubbish"
    reps <- case runtimeRepPrimRep_maybe rr of
      Just rs -> JArr <$> mapM repJ rs
      Nothing -> failWith "rubbish literal representation not known"
    pure (obj [("l", JStr "rubbish"), ("reps", reps)])
  CompatLitFloat r -> pure (obj [("l", JStr "float"), ("bits", JStr (hexN 8 (fromIntegral (castFloatToWord32 (fromRational r)))))])
  CompatLitDouble r -> pure (obj [("l", JStr "double"), ("bits", JStr (hexN 16 (castDoubleToWord64 (fromRational r))))])
  CompatLitLabel fs fod -> do
    feature "ffi"
    pure (obj [("l", JStr "label"), ("name", JStr (unpackFS fs)), ("what", JStr (case fod of IsFunction -> "function"; IsData -> "data"))])

opJ :: CompatStgOp -> Ex J
opJ = \case
  CompatStgPrimOp p -> pure (obj [("k", JStr "primop"), ("name", JStr (occNameString (primOpOcc p)))])
  CompatStgPrimCallOp (PrimCall lbl u) -> do
    feature "prim-call"
    pure (obj [("k", JStr "primcall"), ("label", JStr (unpackFS lbl)), ("unit", JStr (unitString u))])
  CompatStgFCallOp (CCall (CCallSpec target conv safety)) _ -> do
    feature "ffi"
    pure . obj $
      [ ("k", JStr "foreign")
      , ("conv", JStr (convName conv))
      , ("safety", JStr (safetyName safety))
      ]
        ++ targetFields target
  where
    targetFields = \case
      StaticTarget _ lbl _ isFun -> [("target", JStr "static"), ("label", JStr (unpackFS lbl)), ("is_function", JBool isFun)]
      DynamicTarget -> [("target", JStr "dynamic")]
    convName = \case
      CCallConv -> "ccall"
      CApiConv -> "capi"
      StdCallConv -> "stdcall"
      PrimCallConv -> "prim"
      JavaScriptCallConv -> "javascript"
    safetyName = \case
      PlaySafe -> "safe"
      PlayInterruptible -> "interruptible"
      PlayRisky -> "unsafe"

tickName :: StgTickish -> String
tickName = \case
  ProfNote {} -> "prof"
  HpcTick {} -> "hpc"
  Breakpoint {} -> "breakpoint"
  SourceNote {} -> "source"

hexBytes :: BS.ByteString -> String
hexBytes = concatMap (hexN 2 . fromIntegral) . BS.unpack

hexN :: Int -> Word64 -> String
hexN width w = let h = showHex w "" in replicate (width - length h) '0' ++ h
