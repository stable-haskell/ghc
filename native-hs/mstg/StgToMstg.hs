-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE LambdaCase #-}

-- | Direct in-memory translation of GHC post-unarise codegen-input STG
-- (@[CgStgTopBinding]@ plus @[TyCon]@) into an 'MstgModule', with zero JSON.
--
-- This is a line-for-line port of @GhcJvm.Frontend.Export@'s @Ex@-monad
-- structure, replacing @J@ constructors with 'MstgAst' constructors. For
-- every module the commutation goal holds:
--
-- @exportMstgModule profile input == (fromJstgDoc profile <=< readAstDocWithEnvelope bootArchiveAstEnvelope <=< normalize <=< parseJson <=< render) (exportModule (toExportInput input))@
--
-- where @normalize@ is specified by See Note [Direct MSTG emission normalizations].
module StgToMstg
  ( StgInput (..)
  , EmptyCaseTrigger
  , exportMstgModule
  , exportBmstgBytes
  , exportMstgTextBytes
  , demandInfoKey
  , neverEmptyCase
  , K (..)
  , renderK
  , renderKChecked
  ) where

import Control.Monad (forM, when)
import qualified Data.ByteString as BS
import Data.Char (ord)
import Data.List (intercalate, sortOn)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Word (Word64)
import GHC.Float (castDoubleToWord64, castFloatToWord32)
import Numeric (showHex)

import GHC.Builtin.Names (rOOT_MAIN, rootMainKey)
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
import GHC.Stg.Syntax
import GHC.StgToCmm.Types (LambdaFormInfo (..))
import GHC.Types.Basic (FunctionOrData (..), Levity (..), OneShotInfo (..))
import GHC.Types.CostCentre (CostCentreStack, isCafCCS, isCurrentCCS, maybeSingletonCCS)
import GHC.Types.Cpr (CprSig (..), CprType (..), asConCpr, botCpr, topCpr)
import GHC.Types.Demand (Demand (..), DmdSig (..), DmdType (..), isDeadEndAppSig, isStrictDmd)
import GHC.Types.ForeignCall
  ( CCallConv (..)
  , CCallSpec (..)
  , CCallTarget (..)
  , ForeignCall (..)
  , Safety (..)
  )
import GHC.Types.Id (Id, idArity, idDetails, idDmdSig, idFunRepArity, idInfo, idLFInfo_maybe, idName, idType, idUnfolding, isDataConId_maybe, isExportedId)
import GHC.Types.Id.Info (IdDetails (..), cprSigInfo, oneShotInfo)
import GHC.Types.Literal (LitNumType (..), Literal (..))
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

import Jstg.Json (JVal (..))
import MstgAst
  ( MstgAlt (..)
  , MstgAltCon (..)
  , MstgAltType (..)
  , MstgArg (..)
  , MstgBind (..)
  , MstgBinder (..)
  , MstgConLayout (..)
  , MstgDataCon (..)
  , MstgExpr (..)
  , MstgExternal (..)
  , MstgIdent (..)
  , MstgItem (..)
  , MstgLit (..)
  , MstgModule (..)
  , MstgOp (..)
  , MstgRep (..)
  , MstgRhs (..)
  , MstgTyCon (..)
  , TargetProfile (..)
  , localIdent
  )
import MstgCodec (freezeBinary, freezeText)
import MstgTotal (padHexLeft, zipExactOrRemainder)

-- Note [Direct MSTG emission normalizations]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- This library must agree with the JSON round trip
-- @exportModule@, 'GhcJvm.Frontend.Json.render', 'Jstg.Json.parseJson',
-- @normalize@, 'Jstg.Ast.readAstDocWithEnvelope',
-- 'MstgBridge.fromJstgDoc'. Two normalizations bridge the 2.3-draft
-- document and the 2.2 reader contract; both are applied at construction:
--
-- (a) Versions: the module carries @mstgJstgVersion "2.2-draft"@ (not
--     @2.3-draft@) and @profile.jstg_abi "jstg-2.2-draft"@ (not
--     @jstg-2.3-draft@), because the reader admits exactly @2.2-draft@.
-- (b) Advisory facts: the per-@binds[]@ 2.3 keys @tag_sig@, @cpr@,
--     @one_shot@ and @strictness@ are dropped (the @optFactsFields@ family
--     of @GhcJvm.Frontend.Export@ is not ported), because the reader
--     admits exactly @binder@+@rhs@ per binding, so those keys are
--     unobservable through 'MstgBridge.fromJstgDoc'.

data StgInput = StgInput
  { siModule :: Module
  , siOpt :: String
  -- ^ The last @-O@ argument as given, or @-O0@ when none was.
  , siOptFlags :: [String]
  -- ^ The optimisation switches from 'optLevelFlags' that are on, sorted.
  , siGhcVersion :: String
  , siFrontendVersion :: String
  , siTyCons :: [TyCon]
  , siBinds :: [CgStgTopBinding]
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
  { stTop :: !(M.Map Word64 MstgIdent)
  , stLocal :: !(M.Map Word64 MstgIdent)
  , stLocalOrd :: !(M.Map String Int)
  , stExt :: !(M.Map String MstgExternal)
  , stCons :: !(M.Map String MstgDataCon)
  , stTyCons :: !(M.Map String MstgTyCon)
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

failWith :: String -> Ex ()
failWith msg = modifySt $ \s -> s {stErr = msg : stErr s}

-- | Placeholder identity used only on error paths; a recorded error
-- always turns the whole export into @Left@, so it never escapes.
errorIdent :: MstgIdent
errorIdent = MstgIdent Nothing Nothing "v" "<error>" Nothing Nothing

-- ---------------------------------------------------------------------------
-- Canonical identity keys. Tables are keyed by strings that EQUAL
-- @GhcJvm.Frontend.Json.render@ output for the corresponding identity
-- objects, so 'M.elems' replicates the render-key order of the JSON path.

data K
  = KStr String
  | KNum Int
  | KBool Bool
  | KArr [K]
  | KObj [(String, K)]

-- Note [Total Key Rendering]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'renderK' used to call the partial 'error' on a number outside
-- @[0, 2^31)@ and on duplicate object keys (INV-QUAL-004: no partial
-- Prelude escape hatches in the MSTG translation). Both defects are
-- now values: 'renderKChecked' returns @Left@ with the diagnostic, and
-- 'renderK' maps @Left@ to a marker string that
--
-- * starts with @!@, so it can never equal a valid render (those start
--   with @{@, @[@, @\"@, a digit, @t@ or @f@), and
-- * embeds the diagnostic, so distinct defects stay distinct map keys.
--
-- Every key built inside this module uses literal, distinct field names
-- and an 'Int' ordinal drawn from a counter, so the marker is
-- unreachable for well-formed input; valid renders are byte-identical
-- to the previous implementation.

-- | Verbatim copy of the canonical rendering (sorted keys, @\"@ and @\\@
-- escapes, @\<0x20@ as @\\u00xx@ lowercase, @JNum@ unquoted decimal).
-- Total: see Note [Total Key Rendering].
renderK :: K -> String
renderK k = either (\msg -> "!invalid-key: " ++ msg ++ " :: " ++ fingerprintK k) id (renderKChecked k)

-- | Total structural fingerprint of a 'K' value, embedded in the
-- invalid-key marker by 'renderK'. The diagnostic alone did not
-- identify the defective value: two duplicate-key objects with the
-- same repeated field name but different values rendered the identical
-- marker, so distinct identity tables keyed by 'renderK' would collide
-- on the marker. The fingerprint spells every constructor and leaf
-- value (numbers via total 'show', even out-of-range ones), so
-- distinct 'K' values fingerprint distinctly; it is only ever computed
-- on the 'Left' path, where the export refuses anyway.
fingerprintK :: K -> String
fingerprintK (KStr s) = "str:" ++ show s
fingerprintK (KNum n) = "num:" ++ show n
fingerprintK (KBool b) = "bool:" ++ show b
fingerprintK (KArr xs) = "arr:[" ++ intercalate "," (map fingerprintK xs) ++ "]"
fingerprintK (KObj kvs) = "obj:{" ++ intercalate "," [show keyName ++ "=" ++ fingerprintK value | (keyName, value) <- kvs] ++ "}"

-- | The checking renderer behind 'renderK'.
renderKChecked :: K -> Either String String
renderKChecked v = fmap ($ "") (go v)
  where
    go (KStr s) = Right (str s)
    go (KNum n)
      | n < 0 || n >= 2 ^ (31 :: Int) = Left ("number out of range: " ++ show n)
      | otherwise = Right (showString (show n))
    go (KBool b) = Right (showString (if b then "true" else "false"))
    go (KArr xs) = (\parts -> showChar '[' . commas parts . showChar ']') <$> traverse go xs
    go (KObj kvs) =
      let sorted = sortOn fst kvs
       in if distinct (map fst sorted)
            then
              (\parts -> showChar '{' . commas parts . showChar '}')
                <$> traverse (\(k, x) -> (\r -> str k . showChar ':' . r) <$> go x) sorted
            else Left ("duplicate key in " ++ show (map fst sorted))
    commas [] = id
    commas (y : ys) = y . foldr (\z acc -> showChar ',' . z . acc) id ys
    str s = showChar '"' . foldr (\c acc -> esc c . acc) id s . showChar '"'
    esc '"' = showString "\\\""
    esc '\\' = showString "\\\\"
    esc c
      | ord c < 0x20 = showString "\\u00" . showString (pad2 (showHex (ord c) ""))
      | otherwise = showChar c
    pad2 h = padHexLeft 2 h
    distinct (a : b : rest) = a /= b && distinct (b : rest)
    distinct _ = True

-- Note [B3 StgToMstg Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 133 keeps this translation linear:
--
-- * 'identKey' builds its optional identity fields with one
--   cons-chain ('optField') instead of splicing four
--   @maybe [] [...]@ fragments with @(++)@ (each splice re-copied
--   the fixed prefix).
-- * Key and module rendering already thread 'ShowS' difference
--   lists ('renderK'); object keys sort with 'Data.List.sortOn'
--   (merge sort, O(N log N)); per-node state lives in strict
--   'Map'/'Set' tables with single-pass traversals. Fixed primop
--   tables stay direct comparisons (O(1) constants).
--
-- No new flags, no benchmark-specific behavior: emitted MSTG is
-- byte-identical to the pre-B3 implementation.

-- | The canonical key of one identity object: the render of the exact
-- field set the reader admits for that entity. Optional fields cons
-- in one pass ('optField'); field order is unchanged.
identKey :: String -> MstgIdent -> String
identKey entity ident =
  renderK
    ( KObj
        ( ("entity", KStr entity)
            : ("name", KStr (miName ident))
            : ("ns", KStr (miNamespace ident))
            : optField "unit" (KStr <$> miUnit ident)
              ( optField "module" (KStr <$> miModule ident)
                ( optField "parent" (KStr <$> miParent ident)
                  (optField "ord" (KNum . fromIntegral <$> miOrdinal ident) [])
                )
              )
        )
    )
  where
    optField _ Nothing rest = rest
    optField fieldKey (Just value) rest = (fieldKey, value) : rest

exportMstgModule :: TargetProfile -> StgInput -> Either [String] MstgModule
exportMstgModule profile si = case reverse (stErr final) of
  [] -> Right mm
  errs -> Left errs
  where
    (mm, final) = runEx build (St M.empty M.empty M.empty M.empty M.empty M.empty S.empty [] M.empty M.empty S.empty M.empty (unit, modName))
    unit = unitString (moduleUnit (siModule si))
    modName = moduleNameString (moduleName (siModule si))

    build = do
      assignTop (M.empty :: M.Map String Int) (concatMap topIds (siBinds si))
      mapM_ recordCallee (siBinds si)
      mapM_ localTyCon (siTyCons si)
      items <- mapM topItem (siBinds si)
      facts <- fmap concat (mapM topFacts (siBinds si))
      -- Emit private ordinals in allocation order within each name.
      manis <- getsSt (sortOn (\c -> (manifestOrd c, manifestKey c)) . M.elems . stManifest)
      synths <- mapM synthManifest manis
      s <- getsSt id
      -- See Note [External Manifest Constants]: a synthesized home
      -- binding is a definition, so its stale external entry is dropped.
      let synthKeys = S.fromList (map manifestKey manis)
          exts =
            [ e
            | e@(MstgExternal eIdent _ _ _ _ _) <- M.elems (stExt s)
            , identKey "binding" eIdent `S.notMember` synthKeys
            ]
      pure $
        MstgModule
          unit
          modName
          (tpName profile)
          "2.2-draft"
          (headerVals (stFeat s))
          facts
          (M.elems (stCons s))
          (M.elems (stTyCons s))
          exts
          (items ++ synths)

    -- See Note [Direct MSTG emission normalizations]: @version@ and
    -- @profile.jstg_abi@ are the normalized 2.2 spellings. Keys are in
    -- ascending code-point order at every level, matching what the JSON
    -- bridge path observes after 'render' sorts object keys; the
    -- @interface@ header is completed post-load by the driver on both
    -- sides (see @GhcJvm.Frontend.Export@ consumers), slotting in
    -- between @format@ and @opt@.
    headerVals feat =
      [ ("format", JStr "jstg")
      , ("opt", JStr (siOpt si))
      , ("opt_flags", JArr (map JStr (siOptFlags si)))
      , ("producer", JObj [("frontend", JStr (siFrontendVersion si)), ("ghc", JStr (siGhcVersion si))])
      , ( "profile"
        , JObj
            [ ("jstg_abi", JStr "jstg-2.2-draft")
            , ("machine_model", JStr "jvm64")
            , ("profile_id", JStr "stable-ghc-9.14")
            , ("source_profile", JStr "stable-ghc-9.14")
            , ("word_bits", JNum "64")
            ]
        )
      , ("requires", JArr (map JStr (S.toAscList feat)))
      , ("version", JStr "2.2-draft")
      ]

    -- Note [Home unit of the synthetic main]
    -- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    -- GHC.Tc.Module builds its runMainIO wrapper with rootMainKey and
    -- rOOT_MAIN, which always names main/:Main even with -this-unit-id.
    -- The JVM linker requires the actual declaring unit. Translate just
    -- this definition while GHC's unique is available. Uses resolve via
    -- stTop. Neither imports nor replayed identities get this privilege.
    --
    -- Top-level identities are fixed before any body is read, so a use that
    -- precedes its definition in document order still resolves.
    assignTop counts [] = modifySt $ \s -> s {stTopOrd = counts}
    assignTop counts (i : is) = do
      let n = idName i
          occ = nameOccName n
      if isExternalName n
        then do
          raw <- globalId "binding" n
          -- See Note [Home unit of the synthetic main].
          let j | getUnique n == rootMainKey
                , nameModule_maybe n == Just rOOT_MAIN
                , raw == MstgIdent (Just "main") (Just ":Main") "v" "main" Nothing Nothing
                = raw {miUnit = Just unit}
                | otherwise = raw
          modifySt $ \s -> s
            { stTop = M.insert (key i) j (stTop s)
            , stClaimed = S.insert (nsKey occ) (stClaimed s) }
          assignTop counts is
        else do
          let (ns, parent) = nsPair occ
              k = M.findWithDefault 0 (nsKey occ) counts
              j = MstgIdent (Just unit) (Just modName) ns (occNameString occ) parent (Just (fromIntegral k))
          modifySt $ \s -> s {stTop = M.insert (key i) j (stTop s)}
          assignTop (M.insert (nsKey occ) (k + 1) counts) is

    -- SHOW-A1 D3: pre-scan every top-level closure for the P1-P5
    -- trigger (P2/P3/P4 read the callee side from here).
    recordCallee = \case
      StgTopLifted b -> mapM_ recordPair (snd (groupPairs b))
      StgTopStringLit _ _ -> pure ()
      where
        recordPair (i, StgRhsClosure _ _ upd args _ ty) =
          modifySt $ \s -> s {stCallee = M.insert (key i) (CalleeInfo (length args) ty (isReEntr upd)) (stCallee s)}
        recordPair (_, StgRhsCon _ _ _ _ _ _) = pure ()
        isReEntr = \case
          ReEntrant -> True
          Updatable -> False
          SingleEntry -> False
          JumpedTo -> False

    localTyCon tc
      | isAlgTyCon tc && not (isClassTyCon tc) && not (isNewTyCon tc) = do
          _ <- tyConRef tc
          mapM_ conRef (tyConDataCons tc)
      | otherwise = pure ()

    topItem = \case
      StgTopStringLit i bs -> do
        j <- topRef i
        reps <- idReps i
        pure (MStringItem (MstgBinder j reps (Just (isExportedId i))) (hexBytes bs))
      StgTopLifted b -> do
        let (isRec, ps) = groupPairs b
        binds <- forM ps $ \(i, r) -> do
          resetLocals
          j <- topRef i
          reps <- idReps i
          rj <- rhsTop i r
          -- No optFactsFields: See Note [Direct MSTG emission normalizations].
          pure (MstgBind (MstgBinder j reps (Just (isExportedId i))) rj)
        pure (MBindGroup isRec binds)

    topRef i = do
      m <- getsSt (M.lookup (key i) . stTop)
      case m of
        Just j -> pure j
        Nothing -> failWith ("top-level binder not assigned: " ++ occOf i) >> pure errorIdent

-- ---------------------------------------------------------------------------
-- Identity

key :: Id -> Word64
key = getKey . getUnique

occOf :: Id -> String
occOf = occNameString . nameOccName . idName

-- | Namespace and field parent of an occurrence, mirroring the reader's
-- identity contract.
nsPair :: OccName -> (String, Maybe String)
nsPair occ = case fieldOcc_maybe occ of
  Just parent -> ("f", Just (unpackFS parent))
  Nothing -> (nsOf occ, Nothing)
  where
    sp = occNameSpace occ
    nsOf _
      | isDataConNameSpace sp = "d"
      | isTcClsNameSpace sp = "t"
      | isTvNameSpace sp = "tv"
      | isVarNameSpace sp = "v"
      | otherwise = "?"

-- | The ordinal counter key: namespace (and field parent) plus name.
nsKey :: OccName -> String
nsKey occ =
  renderK
    ( KObj
        ( ("name", KStr (occNameString occ))
            : ("ns", KStr ns)
            : maybe [] (\p -> [("parent", KStr p)]) parent
        )
    )
  where
    (ns, parent) = nsPair occ

globalId :: String -> Name -> Ex MstgIdent
globalId _entity n = case nameModule_maybe n of
  Nothing -> failWith ("external name without a module: " ++ occNameString occ) >> pure errorIdent
  Just m ->
    let (ns, parent) = nsPair occ
     in do
          -- See Note [Unknown occurrence namespaces fail closed].
          when (ns == "?") $ failWith ("unknown occurrence namespace: " ++ occNameString occ)
          pure (MstgIdent (Just (unitString (moduleUnit m))) (Just (moduleNameString (moduleName m))) ns (occNameString occ) parent Nothing)
  where
    occ = nameOccName n

-- Note [Unknown occurrence namespaces fail closed]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'nsPair' maps the four GHC 9.14 occurrence namespaces (var, data
-- constructor, type variable, type/class) to @v@/@d@/@tv@/@t@ and every
-- other namespace to @\"?\"@. The @\"?\"@ spelling is not an admitted
-- MSTG identity namespace, so emitting it would manufacture an invalid
-- identity that only a downstream linter could refuse (cryptically, and
-- possibly after a silent mis-keying of the identity tables). The two
-- monadic identity constructors ('allocLocal' for locals, 'globalId'
-- for globals/top level) now record a translation error on @\"?\"@
-- instead: the whole export refuses fail-closed. 'nsPair' itself stays
-- pure (it also feeds the ordinal counter key), and on every GHC 9.14
-- namespace the emitted identities are unchanged.

resetLocals :: Ex ()
resetLocals = modifySt $ \s -> s {stLocal = M.empty, stLocalOrd = M.empty}

-- | Run a lexically scoped emission, restoring the local map afterwards.
-- Only 'stLocal' is restored: ordinal allocation, accumulated globals,
-- features, and errors are preserved exactly.
withSavedLocals :: Ex a -> Ex a
withSavedLocals m = do
  saved <- getsSt stLocal
  a <- m
  modifySt $ \s -> s {stLocal = saved}
  pure a

-- | Introduce a local binder, in pre-order, and return its binder.
introLocal :: Id -> Ex MstgBinder
introLocal i = do
  j <- allocLocal i
  reps <- idReps i
  pure (MstgBinder j reps Nothing)

-- | Allocate the identity half of a local binder ('introLocal'): the
-- pre-order ordinal entry, without any representation derivation.
allocLocal :: Id -> Ex MstgIdent
allocLocal i = do
  let occ = nameOccName (idName i)
      nk = nsKey occ
      (ns, parent) = nsPair occ
  -- See Note [Unknown occurrence namespaces fail closed].
  when (ns == "?") $ failWith ("unknown occurrence namespace: " ++ occNameString occ)
  k <- getsSt (M.findWithDefault 0 nk . stLocalOrd)
  let j = MstgIdent Nothing Nothing ns (occNameString occ) parent (Just (fromIntegral k))
  modifySt $ \s -> s {stLocal = M.insert (key i) j (stLocal s), stLocalOrd = M.insert nk (k + 1) (stLocalOrd s)}
  pure j

-- | Introduce a @let@/@let-no-escape@ binder, in pre-order, and return its
-- binder. Every STG @let@ binder is a heap closure, so its representation
-- is @["lifted"]@ when the whole-type derivation fails: a 0-argument
-- closure with a representation-polymorphic result type (a diverging
-- thunk), or a join point (a @JumpedTo@ closure, recursive groups
-- included), which is a control label rather than a first-order value,
-- so a polymorphic join type (for example a recursive loop join over a
-- type variable) still denotes the lifted label.
introLetBinder :: Id -> CgStgRhs -> Ex MstgBinder
introLetBinder i (StgRhsClosure _ _ upd args _ _)
  | (null args || isJumpedTo upd)
  , Nothing <- typePrimRep_maybe (idType i) = do
      j <- allocLocal i
      pure (MstgBinder j [MstgRep "lifted"] Nothing)
  where
    isJumpedTo = \case
      JumpedTo -> True
      ReEntrant -> False
      Updatable -> False
      SingleEntry -> False
introLetBinder i _ = introLocal i

-- | Resolve a use: local, then this module's top level, then external.
useId :: Id -> Ex MstgIdent
useId i = do
  loc <- getsSt (M.lookup (key i) . stLocal)
  top <- getsSt (M.lookup (key i) . stTop)
  case (loc, top) of
    (Just j, _) -> pure j
    (Nothing, Just j) -> pure j
    (Nothing, Nothing)
      | isExternalName (idName i) -> case manifestConst i of
          -- See Note [External Manifest Constants]: a manifest
          -- constant resolves to its synthesized home alias, so the
          -- foreign unit never appears as a binder and no foreign
          -- external entry is recorded for it.
          Just (dc, lits) -> noteManifest i dc lits
          Nothing -> do
            j <- globalId "binding" (idName i)
            external i j
            pure j
      | otherwise -> failWith ("unbound internal binder: " ++ occOf i) >> pure errorIdent

-- See Note [Private identities for manifest constants].
manifestAlias :: OccName -> Maybe Int -> Ex MstgIdent
manifestAlias occ ordinal = do
  (homeUnit, homeMod) <- getsSt stHome
  let (ns, parent) = nsPair occ
  pure (MstgIdent (Just homeUnit) (Just homeMod) ns (occNameString occ) parent (fromIntegral <$> ordinal))

external :: Id -> MstgIdent -> Ex ()
external i j = do
  let k = identKey "binding" j
  seen <- getsSt (M.member k . stExt)
  when (not seen) $ do
    det <- details (idDetails i)
    repsField <- case typePrimRep_maybe (idType i) of
      Just rs -> Just <$> mapM repJ rs
      Nothing -> pure Nothing
    dj <- deadEndFieldExt i
    let entry = MstgExternal j (fromIntegral (idArity i)) (lfName (idLFInfo_maybe i)) det repsField dj
    modifySt $ \s -> s {stExt = M.insert k entry (stExt s)}
  where
    -- Every 'IdDetails' constructor is spelled out (INV-QUAL-004: no
    -- silent catch-all on an extensible GHC sum); the constructors
    -- without a dedicated details spelling keep the historical
    -- @"other"@ atom, so emitted externals are unchanged.
    details = \case
      DataConWorkId dc -> conRef dc >> pure "con-worker"
      DataConWrapId _ -> pure "con-wrapper"
      RecSelId {} -> pure "record-selector"
      ClassOpId {} -> pure "class-op"
      PrimOpId {} -> pure "primop"
      FCallId {} -> pure "foreign"
      VanillaId -> pure "other"
      CoVarId -> pure "other"
      RepPolyId {} -> pure "other"
      TickBoxOpId {} -> pure "other"
      DFunId {} -> pure "other"
      JoinId {} -> pure "other"
      WorkerLikeId {} -> pure "other"
    lfName = \case
      Nothing -> "absent"
      Just LFReEntrant {} -> "function"
      Just LFThunk {} -> "thunk"
      Just LFCon {} -> "constructor"
      Just LFUnknown {} -> "unknown"
      Just LFUnlifted {} -> "unlifted"
      Just LFLetNoEscape {} -> "let-no-escape"

-- Note [External Manifest Constants]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A closed link unit cannot observe a library-private static constant
-- (for example @GHC.Internal.Real.$fEnumRatio1@, the @IS 1#@ CAF the
-- @Rational@ recurrence of @benchmarks\/suite\/tier2\/bernoulli@
-- threads through @integerMul@): the defining module is never linked,
-- so the bare external reference would refuse downstream as an
-- unknown identifier. When the external 'Id' carries a manifest
-- interface unfolding -- a value unfolding whose template is a
-- data-constructor worker applied to types and literals only -- the
-- adapter materializes it as a synthesized non-recursive home binding
-- defining a home-unit alias: the foreign occurrence re-homed under
-- the linking module's own unit and module, with a private ordinal
-- when the home name is taken. Every use of the constant recorded during the module
-- traversal resolves to that alias ('useId' hands out the alias and
-- records no foreign external entry), and 'synthManifest' defines the
-- alias at assembly, so the foreign unit never appears as a binder
-- (JSTG Rule V3.2) and a multi-module link supplying the foreign
-- module cannot collide with it. The alias is module-private
-- materialization ('exported' is 'False'), never an export.
--
-- The predicate is deliberately narrow and fail-closed: lifted heap
-- types only (unlifted and erased tokens keep their backend token
-- treatment), evaluated value unfoldings only ('isEvaldUnfolding'),
-- the head must be a data constructor ('isDataConId_maybe'), every
-- argument is a dropped 'Type' or a translated 'Lit' other than a
-- 'LitNumBigNat' (whose '@unlifted@' @ByteArray#@ field has no
-- static-wire encoding; see the 'argLit' refusal below), and any
-- coercion, tick, cast, or nested value keeps the plain external
-- entry. Recursive manifest constants (for example @:%@ over two
-- manifest arguments) are not unfolded; they stay external until a
-- dedicated slice teaches recursive materialization. Each importing
-- module owns its alias. Repeated uses in that module share it
-- (see Note [Private identities for manifest constants]). Both adapters
-- implement the same rule, here and 'GhcJvm.Frontend.Export', so the
-- commute check in 'InTreeMstgPipeline.verifyCommuteModule' still
-- holds.

-- | One external manifest constant awaiting a synthesized home
-- binding (See Note [External Manifest Constants]).
data ManifestConst = ManifestConst
  { manifestKey :: !String
  , manifestOrd :: !(Maybe Int)
  , manifestId :: !Id
  , manifestIdent :: !MstgIdent
  , manifestCon :: !DataCon
  , manifestLits :: ![Literal]
  }

-- Note [Private identities for manifest constants]
-- A module can export a wrapper with the same occurrence as the
-- imported constant it wraps. Key the cache by the original foreign
-- identity so repeated uses agree and distinct imports stay distinct.
-- Only the synthesized definition moves into the home module. If the
-- global name is taken by a top-level definition or an earlier alias,
-- continue the top-level ordinal supply for that namespace (V3.3).
-- No foreign binder or GHC Unique reaches the document (V3.2).
noteManifest :: Id -> DataCon -> [Literal] -> Ex MstgIdent
noteManifest i dc lits = do
  original <- globalId "binding" (idName i)
  let origin = identKey "binding" original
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
      let entry = ManifestConst (identKey "binding" j) ordinal i j dc lits
      modifySt $ \s -> s
        { stManifest = M.insert origin entry (stManifest s)
        , stClaimed = S.insert nk (stClaimed s)
        , stTopOrd = if taken then M.insert nk (next + 1) (stTopOrd s) else stTopOrd s }
      pure j

-- | The manifest-constant subset of interface unfoldings: a lifted
-- heap constant whose evaluated unfolding template is a
-- data-constructor worker applied to types and literals only
-- (See Note [External Manifest Constants]).
manifestConst :: Id -> Maybe (DataCon, [Literal])
manifestConst i = case typePrimRep_maybe (idType i) of
  -- Only lifted heap values materialize as home bindings: unlifted
  -- and erased tokens ('void#', 'realWorld#', '(##)') keep their
  -- backend token treatment and must never gain a heap binding.
  Just [BoxedRep (Just Lifted)] -> case idUnfolding i of
    u@(CoreUnfolding {}) ->
      if isEvaldUnfolding u
        then case collectArgs (uf_tmpl u) of
          (Var f, args)
            | Just dc <- isDataConId_maybe f -> case mapM argLit args of
                Just mparts -> Just (dc, [l | Just l <- mparts])
                Nothing -> Nothing
          _ -> Nothing
        else Nothing
    NoUnfolding -> Nothing
    BootUnfolding -> Nothing
    OtherCon _ -> Nothing
    DFunUnfolding {} -> Nothing
  Nothing -> Nothing
  Just _ -> Nothing
  where
    -- Type arguments instantiate the constructor; every other
    -- non-literal argument (coercions, ticks, casts, nested values)
    -- refuses, keeping materialization to closed literals. Every
    -- 'Expr' constructor is spelled out so a future GHC argument
    -- shape refuses here instead of falling through a catch-all.
    argLit :: CoreArg -> Maybe (Maybe Literal)
    argLit (Type _) = Just Nothing
    -- A BigNat literal is not a closed literal the static wire can
    -- carry: its field rep is @unlifted@ (a @ByteArray#@), the linker
    -- admits no byte-array payload in a static argument, and
    -- @JvmProductionStatics@ rightly refuses it ("invalid static
    -- literal for unlifted", upstream @simpl021@: the imported
    -- @IP# (LitNumBigNat ...)#@ constant). Genuine BigNat values are
    -- materialized by CorePrep's @newByteArray#@ sequence in the
    -- defining (home) module, so refuse materialization here and
    -- keep the plain external entry, exactly like every other
    -- non-materializable argument shape below.
    argLit (Lit (LitNumber LitNumBigNat _)) = Nothing
    argLit (Lit l) = Just (Just l)
    argLit (Var _) = Nothing
    argLit (App _ _) = Nothing
    argLit (Lam _ _) = Nothing
    argLit (Let _ _) = Nothing
    argLit (Case _ _ _ _) = Nothing
    argLit (Cast _ _) = Nothing
    argLit (Tick _ _) = Nothing
    argLit (Coercion _) = Nothing

-- | Emit the synthesized home binding for one external manifest
-- constant (See Note [External Manifest Constants]): a non-recursive
-- constructor binding over translated literal arguments. The binder
-- defines the home alias from 'manifestAlias' (which 'useId' already
-- handed to every recorded use), so the foreign unit never appears as
-- a binder. The alias is module-private materialization, so
-- 'exported' is 'False'.
synthManifest :: ManifestConst -> Ex MstgItem
synthManifest mc = do
  resetLocals
  reps <- idReps (manifestId mc)
  cid <- conRef (manifestCon mc)
  as <- mapM (fmap MLitArg . lit) (manifestLits mc)
  let j = manifestIdent mc
  pure (MBindGroup False [MstgBind (MstgBinder j reps (Just False)) (MConRhs "caf" cid as Nothing)])

-- Note [Flattened constructor fields (arity108)]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'dataConRepArity' counts representation-argument slots of the
-- declared constructor (plus erased coercion variables), but the
-- codegen-input STG this translation consumes is post-unarise: a
-- slot whose type has more than one 'PrimRep' reaches the emitted
-- application as that many flattened arguments. That is an unboxed
-- tuple field (its lanes) and an unboxed sum field (the tag slot
-- plus the merged alternative slots of 'ubxSumRepType', which is
-- what 'typePrimRep_maybe' returns for a sum type). 'FieldReps'
-- already lists the flattened physical fields, so the descriptor
-- arity must count the same expansion: each known slot contributes
-- @max 0 (length primReps - 1)@ beyond its single pre-unarise slot.
-- A void slot (zero primreps) still counts one logical field with
-- no physical rep, and coercion variables keep counting through
-- the 'dataConRepArity' base, so erased-field descriptors are
-- unchanged; single-rep slots contribute nothing, so the
-- 207-module corpus descriptors are byte-identical. Before this
-- expansion, @BoxS@ of @unpack_sums_8@ (one unpacked
-- @(# Int | Char #)@ field: rep arity 1, flattened reps
-- @[int, lifted]@) was refused by the capture lint for having
-- more field reps than its declared arity. An unknown slot
-- representation keeps the fail-closed diagnostic and contributes
-- no expansion; the recorded error refuses the module regardless.
-- The @length fieldReps <= repArity@ invariant in "MstgLint"
-- (Note [Zero-Width Constructor Fields (w297-g01)]) is satisfied
-- by this producer by construction.
conRef :: DataCon -> Ex MstgIdent
conRef dc = do
  cid <- globalId "constructor" (dataConName dc)
  let k = identKey "constructor" cid
  seen <- getsSt (M.member k . stCons)
  when (not seen) $ do
    -- Insert first, so a type that refers back to this constructor terminates.
    modifySt $ \s -> s {stCons = M.insert k (MstgDataCon cid errorIdent 0 0 (FieldReps [])) (stCons s)}
    tc <- tyConRef (dataConTyCon dc)
    (shape, extraArity) <-
      if isUnboxedTupleDataCon dc
        then pure (UnboxedLayout "tuple", 0)
        else
          if isUnboxedSumDataCon dc
            then pure (UnboxedLayout "sum", 0)
            else do
              fields <- forM (dataConRepArgTys dc) $ \st ->
                case typePrimRep_maybe (scaledThing st) of
                  Just rs -> do
                    fs <- mapM repJ rs
                    pure (fs, max 0 (length rs - 1))
                  Nothing -> failWith ("constructor field representation not known: " ++ k) >> pure ([], 0)
              pure (FieldReps (concatMap fst fields), sum (map snd fields))
    let entry = MstgDataCon cid tc (fromIntegral (dataConTag dc)) (fromIntegral (dataConRepArity dc) + fromIntegral extraArity) shape
    modifySt $ \s -> s {stCons = M.insert k entry (stCons s)}
  pure cid

tyConRef :: TyCon -> Ex MstgIdent
tyConRef tc = do
  tid <- globalId "tycon" (tyConName tc)
  let k = identKey "tycon" tid
  seen <- getsSt (M.member k . stTyCons)
  when (not seen) $ do
    cons <- forM (tyConDataCons tc) $ \dc -> do
      cid <- globalId "constructor" (dataConName dc)
      pure (cid, fromIntegral (dataConTag dc))
    modifySt $ \s -> s {stTyCons = M.insert k (MstgTyCon tid cons) (stTyCons s)}
  pure tid

-- ---------------------------------------------------------------------------
-- Representations

repJ :: PrimRep -> Ex MstgRep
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
    s = pure . MstgRep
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

repsOf :: String -> Type -> Ex [MstgRep]
repsOf what t = case typePrimRep_maybe t of
  Just rs -> mapM repJ rs
  Nothing -> failWith ("representation not known: " ++ what) >> pure []

idReps :: Id -> Ex [MstgRep]
idReps i = repsOf ("binder " ++ occOf i) (idType i)

-- Note [Representation-polymorphic operation results]
-- A closed result type keeps the whole-type derivation, a type mentioning
-- variables splits into unboxed-tuple lanes, and only the five
-- never-returning raise primops may use the @"lifted"@ placeholder for an
-- unknowable lane (see 'neverReturningRaisePrimops').
opResultReps :: StgOp -> Type -> Ex [MstgRep]
opResultReps (StgPrimOp p) ty
  | isEmptyVarSet (tyCoVarsOfType ty) = case typePrimRep_maybe ty of
      Just rs -> mapM repJ rs
      Nothing -> failWith "representation not known: operation result" >> pure []
  | otherwise = case laneTypes ty of
      Just lanes -> concat <$> mapM (laneReps p) lanes
      Nothing -> failWith "representation not known: operation result" >> pure []
opResultReps _ ty = repsOf "operation result" ty

-- Note [Total unboxed-tuple lanes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'laneTypes' used a guarded pattern @[dc] <- tyConDataCons tc@, so an
-- unboxed-tuple tycon whose data-constructor count was not exactly one
-- fell through to the single-lane case @[t]@: the whole tuple would be
-- treated as one lane and could silently acquire a single whole-type
-- representation. GHC 9.14 unboxed-tuple tycons always carry exactly
-- one data constructor, so the fall-through was unreachable, but a
-- silent fall-through on an extensible GHC sum type is exactly the
-- INV-QUAL-004 hazard. 'laneTypes' is now total-explicit: 'Nothing'
-- refuses the lane decomposition, and both callers handle 'Nothing'
-- fail-closed (a recorded error here, 'Nothing' reps at the
-- closure-type site). On every GHC 9.14 unboxed tuple the decomposition
-- is byte-identical to the guarded version.

-- | The unboxed-tuple lanes of a result type, recursively; any other type
-- is its own single lane. 'Nothing' when an unboxed-tuple tycon does not
-- carry exactly one data constructor (see Note [Total unboxed-tuple lanes]).
laneTypes :: Type -> Maybe [Type]
laneTypes t = case splitTyConApp_maybe t of
  Just (tc, args)
    | isUnboxedTupleTyCon tc -> tupleLanes tc args
  Just (_, _) -> Just [t]
  Nothing -> Just [t]
  where
    tupleLanes tc args = case tyConDataCons tc of
      [dc] -> concat <$> mapM (laneTypes . scaledThing) (dataConInstArgTys dc args)
      _ -> Nothing

-- | The primops that may use the @"lifted"@ representative for an
-- unknowable result lane: exactly the five never-returning raise primops.
neverReturningRaisePrimops :: [String]
neverReturningRaisePrimops =
  [ "raise#"
  , "raiseIO#"
  , "raiseUnderflow#"
  , "raiseOverflow#"
  , "raiseDivZero#"
  ]

laneReps :: PrimOp -> Type -> Ex [MstgRep]
laneReps p t = case typePrimRep_maybe t of
  Just rs -> mapM repJ rs
  Nothing
    | occNameString (primOpOcc p) `elem` neverReturningRaisePrimops ->
        pure [MstgRep "lifted"]
    | otherwise ->
        failWith "representation not known: operation result" >> pure []

-- | The primops whose sites carry @result_tycon@: exactly @tagToEnum#@.
resultTyconPrimops :: [String]
resultTyconPrimops =
  [ "tagToEnum#"
  ]

-- | The result tycon of an operation expression: the head type constructor
-- of the @StgOpApp@ result type. Present exactly on @tagToEnum#@ applied
-- to an enumeration, with every constructor registered.
resultTyconField :: StgOp -> Type -> Ex (Maybe MstgIdent)
resultTyconField (StgPrimOp p) ty
  | occNameString (primOpOcc p) `elem` resultTyconPrimops =
      case splitTyConApp_maybe ty of
        Just (tc, _)
          | isEnumerationTyCon tc -> do
              tid <- tyConRef tc
              mapM_ conRef (tyConDataCons tc)
              pure (Just tid)
          | otherwise ->
              failWith
                ( "tagToEnum# result type "
                    ++ occNameString (nameOccName (tyConName tc))
                    ++ " is not an enumeration"
                )
                >> pure Nothing
        Nothing ->
          failWith "tagToEnum# applied to a non-concrete result type" >> pure Nothing
resultTyconField _ _ = pure Nothing

-- | The @type_reps@ of a closure RHS: the exact derivation when every lane
-- is known, omitted otherwise.
closureTypeReps :: Type -> Ex (Maybe [MstgRep])
closureTypeReps = closureTypeRepsAtoms

-- | The same derivation as 'closureTypeReps' as bare rep atoms, for the
-- SHOW-A1 P4 comparison (which reads what the callee emits).
closureTypeRepsAtoms :: Type -> Ex (Maybe [MstgRep])
closureTypeRepsAtoms ty
  | isEmptyVarSet (tyCoVarsOfType ty) = case typePrimRep_maybe ty of
      Just rs -> Just <$> mapM repJ rs
      Nothing -> pure Nothing
  | otherwise = case laneTypes ty >>= mapM typePrimRep_maybe of
      Just rss -> Just <$> mapM repJ (concat rss)
      Nothing -> pure Nothing

-- ---------------------------------------------------------------------------
-- Bindings and expressions

-- | SHOW-A1 trigger deciding whether a tail call is GHC's erased empty
-- case. 'Nothing' keeps the bare use; @Just reps@ wraps it, with @reps@
-- the callee's concrete result-rep atoms. The live trigger is
-- 'a1EmptyCaseTrigger'; the parameter stays for the never-reconstruct
-- mutant.
type EmptyCaseTrigger = CgStgExpr -> Type -> Ex (Maybe [MstgRep])

-- | Fail-closed default trigger: never reconstruct. Kept for the
-- never-reconstruct mutant; the live wiring is 'a1EmptyCaseTrigger'.
neverEmptyCase :: EmptyCaseTrigger
neverEmptyCase _ _ = pure Nothing

-- | The SHOW-A1 P1-P5 trigger: reconstruct the erased empty case iff the
-- tail is a saturated call to a known dead-ending function whose concrete
-- result reps mismatch the tail's.
a1EmptyCaseTrigger :: EmptyCaseTrigger
a1EmptyCaseTrigger (StgApp f args) ty = do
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

-- | P1-P5 with the callee side from the intra-document pre-scan.
intraTrigger :: Id -> [StgArg] -> Type -> CalleeInfo -> Ex (Maybe [MstgRep])
intraTrigger f args ty ci
  -- P2: the admission FUNCTION shape (reentrant, at least one formal).
  | not (ciReentrant ci && ciFormals ci >= 1) = pure Nothing
  -- P3: saturated on the post-unarise formal count the callee emits.
  | length args /= ciFormals ci = pure Nothing
  | otherwise = do
      mHave <- closureTypeRepsAtoms (ciResTy ci)
      p4p5 f args ty mHave

-- | P1-P5 with the callee side derived from the interface.
importTrigger :: Id -> [StgArg] -> Type -> Ex (Maybe [MstgRep])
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
      Just LFThunk {} -> False
      Just LFCon {} -> False
      Just LFUnknown {} -> False
      Just LFUnlifted {} -> False
      Just LFLetNoEscape {} -> False
      Nothing -> False

-- | P4 (concrete rep mismatch on emitted reps, both sides present,
-- non-empty, @boxed@-free, differing) then P5 (GHC confirms divergence
-- at this arity). Either failing keeps the bare use.
p4p5 :: Id -> [StgArg] -> Type -> Maybe [MstgRep] -> Ex (Maybe [MstgRep])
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
    (Just _, Just _) -> pure Nothing
    (Just _, Nothing) -> pure Nothing
    (Nothing, _) -> pure Nothing

-- | Rep atoms compare by spelling; that is exactly what comparing the
-- canonical renders of the corresponding string arrays compares.
repAtomsDiffer :: [MstgRep] -> [MstgRep] -> Bool
repAtomsDiffer a b = map repSpelling a /= map repSpelling b

isBoxedAtom :: MstgRep -> Bool
isBoxedAtom r = repSpelling r == "boxed"

-- | Strip @forall@s and @n@ arrows (Core arity) to reach a result type.
stripResultTy :: Int -> Type -> Type
stripResultTy n t
  | n <= 0 = snd (splitForAllTyVars t)
  | otherwise = case splitFunTy_maybe (snd (splitForAllTyVars t)) of
      Just (_, _, _, res) -> stripResultTy (n - 1) res
      Nothing -> snd (splitForAllTyVars t)

-- | Wrap the already-built node in the reconstructed empty-case marker
-- when the trigger fires. The trigger is offered every tail call, with the
-- expected tail type threaded down by 'exprExp'.
reconstructEmptyCase :: CgStgExpr -> Type -> MstgExpr -> Ex MstgExpr
reconstructEmptyCase = reconstructEmptyCaseWith a1EmptyCaseTrigger

reconstructEmptyCaseWith :: EmptyCaseTrigger -> CgStgExpr -> Type -> MstgExpr -> Ex MstgExpr
reconstructEmptyCaseWith trigger body ty appJ = do
  decision <- trigger body ty
  case decision of
    Nothing -> pure appJ
    Just reps -> emitEmptyCase reps appJ

-- | Emit the reconstructed marker @case \<app> of \<binder> { alts: [] }@.
-- The binder carries the callee's concrete result reps.
emitEmptyCase :: [MstgRep] -> MstgExpr -> Ex MstgExpr
emitEmptyCase reps scrut = do
  -- See Note [Total unboxed-tuple lanes] for the fail-closed pattern: the
  -- trigger only ever offers non-empty reps (the P4 check in 'p4p5'), so
  -- an empty list here is a defect, not a shape to lower. Record the
  -- error (the whole export refuses) and emit a placeholder marker that
  -- never escapes (a recorded error always turns the export into @Left@),
  -- instead of a zero-lane @MMultiAlt 0@ that no reader admits.
  ecAltType <- case emptyCaseAltType reps of
    Just at -> pure at
    Nothing ->
      failWith "empty-case reconstruction with no result representations"
        >> pure MPolyAlt
  bid <- emptyCaseBinderId
  let binder = MstgBinder bid reps Nothing
  pure (MCase scrut binder ecAltType [])

-- | The length rule: 2+ lanes -> @multi@, one @lifted@ lane -> @poly@,
-- one other lane -> @prim@ with that rep; no lanes -> 'Nothing'
-- (fail-closed, see 'emitEmptyCase'), never a zero-lane @multi@.
emptyCaseAltType :: [MstgRep] -> Maybe MstgAltType
emptyCaseAltType [] = Nothing
emptyCaseAltType [r]
  | repSpelling r == "lifted" = Just MPolyAlt
  | otherwise = Just (MPrimAlt r)
emptyCaseAltType rs = Just (MMultiAlt (fromIntegral (length rs)))

-- | The @$jvm_empty_case@ binder id: per-top-level-binding pre-order
-- ordinal under the reserved name, allocated through 'stLocalOrd' exactly
-- like 'allocLocal'. No 'stLocal' entry: nothing references the binder.
emptyCaseBinderId :: Ex MstgIdent
emptyCaseBinderId = do
  let occ = mkVarOcc "$jvm_empty_case"
      nk = nsKey occ
  k <- getsSt (M.findWithDefault 0 nk . stLocalOrd)
  modifySt $ \s -> s {stLocalOrd = M.insert nk (k + 1) (stLocalOrd s)}
  pure (localIdent "$jvm_empty_case" (fromIntegral k))

groupPairs :: GenStgBinding pass -> (Bool, [(BinderP pass, GenStgRhs pass)])
groupPairs (StgNonRec i r) = (False, [(i, r)])
groupPairs (StgRec ps) = (True, ps)

topIds :: CgStgTopBinding -> [Id]
topIds (StgTopStringLit i _) = [i]
topIds (StgTopLifted b) = map fst (snd (groupPairs b))

-- | 'CostCentreStack' is abstract; a CAF singleton stack of its CAF cost
-- centre is "caf" and declares no feature, any other singleton means
-- profiling.
ccsJ :: CostCentreStack -> Ex String
ccsJ ccs
  | isCurrentCCS ccs = pure "current"
  | isCafCCS ccs = pure "caf"
  | Just _ <- maybeSingletonCCS ccs = feature "profiling" >> pure "singleton"
  | otherwise = pure "dont-care"

-- | Top-level 'rhs' with the F1 @dead_end@ fact.
rhsTop :: Id -> CgStgRhs -> Ex MstgRhs
rhsTop i r = do
  rj <- rhs r
  dj <- deadEndFieldTop i r
  pure (addDeadEnd dj rj)
  where
    addDeadEnd Nothing x = x
    addDeadEnd (Just True) (MClosure u c free args body tyReps _) =
      MClosure u c free args body tyReps (Just True)
    addDeadEnd (Just _) x = x

-- | The F1 @dead_end@ fact for a top-level closure: reentrant, with
-- formals, whose demand signature dead-ends at its saturated arity.
deadEndFieldTop :: Id -> CgStgRhs -> Ex (Maybe Bool)
deadEndFieldTop i (StgRhsClosure _ _ ReEntrant args _ _)
  | not (null args)
  , isDeadEndAppSig (idDmdSig i) (length args) = pure (Just True)
deadEndFieldTop _ (StgRhsClosure _ _ ReEntrant _ _ _) = pure Nothing
deadEndFieldTop _ (StgRhsClosure _ _ Updatable _ _ _) = pure Nothing
deadEndFieldTop _ (StgRhsClosure _ _ SingleEntry _ _ _) = pure Nothing
deadEndFieldTop _ (StgRhsClosure _ _ JumpedTo _ _ _) = pure Nothing
deadEndFieldTop _ (StgRhsCon _ _ _ _ _ _) = pure Nothing

-- | The F1 @dead_end@ fact for an @externals[]@ entry: an interface Id
-- with the FUNCTION shape and a dead-ending signature at its RepArity.
deadEndFieldExt :: Id -> Ex (Maybe Bool)
deadEndFieldExt i = case idLFInfo_maybe i of
  Just LFReEntrant {}
    | isDeadEndAppSig (idDmdSig i) (idFunRepArity i) -> pure (Just True)
  Just LFReEntrant {} -> pure Nothing
  Just LFThunk {} -> pure Nothing
  Just LFCon {} -> pure Nothing
  Just LFUnknown {} -> pure Nothing
  Just LFUnlifted {} -> pure Nothing
  Just LFLetNoEscape {} -> pure Nothing
  Nothing -> pure Nothing

-- Note [Demand-Info Advisory Facts]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Every top-level binder contributes one @demandInfoKey@ advisory fact:
-- emitted arity, per-argument strictness pattern from its demand
-- signature (@S@ strict, @L@ lazy, @A@ absent, @B@ bottoming, @-@ when
-- the signature carries no arguments), CPR kind with its arity,
-- one-shot flag, and known-constructor evidence (the binder is a
-- data-con work/wrap id, or its RHS is a constructor application: the
-- constructor identity plus tag, @-@ otherwise). The JSON path drops
-- the per-bind advisory keys (@tag_sig@, @cpr@, @one_shot@,
-- @strictness@) because the reader admits exactly @binder@+@rhs@ per
-- binding (See Note [Direct MSTG emission normalizations]), so this
-- MSTG-native channel is the only lossless route; the driver's
-- commute check strips exactly this key before comparing. Facts are
-- lint-neutral (backends that do
-- not consume them ignore them) and the derivation is total: absent
-- signatures render as @-@, never a partial escape.

-- | Advisory key of the per-top-binder demand facts (see
-- Note [Demand-Info Advisory Facts]).
demandInfoKey :: String
demandInfoKey = "demand-info"

topFacts :: CgStgTopBinding -> Ex [(String, String)]
topFacts (StgTopStringLit i _) = demandFact i 0 Nothing
topFacts (StgTopLifted b) = concat <$> mapM (uncurry demandFactRhs) (snd (groupPairs b))
  where
    demandFactRhs i r = demandFact i (emittedArity r) (knownConOf i r)

-- | The arity the emitted node carries: closure formals, constructor
-- representation arity, or zero.
emittedArity :: CgStgRhs -> Int
emittedArity = \case
  StgRhsClosure _ _ _ args _ _ -> length args
  StgRhsCon _ dc _ _ _ _ -> dataConRepArity dc

-- | Known-constructor evidence for one top binder: a data-con
-- work/wrap id, or a constructor-application RHS.
knownConOf :: Id -> CgStgRhs -> Maybe DataCon
knownConOf i r = case idDetails i of
  DataConWorkId dc -> Just dc
  DataConWrapId dc -> Just dc
  VanillaId -> rhsConOf r
  CoVarId -> rhsConOf r
  RecSelId {} -> rhsConOf r
  PrimOpId {} -> rhsConOf r
  FCallId {} -> rhsConOf r
  ClassOpId {} -> rhsConOf r
  RepPolyId {} -> rhsConOf r
  TickBoxOpId {} -> rhsConOf r
  DFunId {} -> rhsConOf r
  JoinId {} -> rhsConOf r
  WorkerLikeId {} -> rhsConOf r
  where
    rhsConOf = \case
      StgRhsCon _ dc _ _ _ _ -> Just dc
      StgRhsClosure _ _ _ _ _ _ -> Nothing

-- | The top-level identity of a fact subject, mirroring the
-- builder-local @topRef@ lookup (facts are derived after every top
-- identity is assigned, so the @Nothing@ arm is the same fail-closed
-- error path, never a partial escape).
topFactRef :: Id -> Ex MstgIdent
topFactRef i = do
  m <- getsSt (M.lookup (key i) . stTop)
  case m of
    Just j -> pure j
    Nothing -> failWith ("top-level binder not assigned: " ++ occOf i) >> pure errorIdent

demandFact :: Id -> Int -> Maybe DataCon -> Ex [(String, String)]
demandFact i arity mCon = do
  j <- topFactRef i
  conText <- case mCon of
    Nothing -> pure "-"
    Just dc -> do
      cid <- conRef dc
      pure (renderFactIdent cid ++ "#" ++ show (dataConTag dc))
  pure
    [ ( demandInfoKey
      , renderFactIdent j
          ++ "|arity=" ++ show arity
          ++ "|strict=" ++ strictPattern i
          ++ "|cpr=" ++ cprText i
          ++ "|oneshot=" ++ oneShotText i
          ++ "|con=" ++ conText
      )
    ]

-- | Stable identity rendering for advisory facts, mirroring
-- @renderW41Ident@ (backend re-parses these; @-@ marks absence).
renderFactIdent :: MstgIdent -> String
renderFactIdent ident =
  optText (miUnit ident)
    ++ "."
    ++ optText (miModule ident)
    ++ "."
    ++ miNamespace ident
    ++ ":"
    ++ miName ident
    ++ optText (miParent ident)
    ++ "#"
    ++ ordText (miOrdinal ident)
  where
    optText Nothing = "-"
    optText (Just text) = text
    ordText Nothing = "-"
    ordText (Just n) = show n

strictPattern :: Id -> String
strictPattern i = case idDmdSig i of
  DmdSig (DmdType _ ds)
    | null ds -> "-"
    | otherwise -> concatMap demandChar ds

demandChar :: Demand -> String
demandChar = \case
  BotDmd -> "B"
  AbsDmd -> "A"
  -- The remaining 'Demand' constructor is not exported by
  -- "GHC.Types.Demand", so the strict/lazy classification goes
  -- through the exported predicate on the named demand value.
  dmd -> if isStrictDmd dmd then "S" else "L"

cprText :: Id -> String
-- | CPR kind via the exported helpers only: the @Cpr@ constructors
-- other than the @ConCpr@ pattern are not exported by
-- @GHC.Types.Cpr@ on either pinned frontend, so bottom/top compare
-- against @botCpr@/@topCpr@ and product-ness goes through
-- @asConCpr@; the remaining shape is the flat-constructor kind.
cprText i = case getCprSig (cprSigInfo (idInfo i)) of
  CprType arty cpr -> show arty ++ ":" ++ cprKind cpr
  where
    cprKind c
      | c == botCpr = "bot"
      | c == topCpr = "top"
      | otherwise = case asConCpr c of
          Just _ -> "prod"
          Nothing -> "flat"

oneShotText :: Id -> String
oneShotText i = case oneShotInfo (idInfo i) of
  OneShotLam -> "1"
  NoOneShotInfo -> "0"

rhs :: CgStgRhs -> Ex MstgRhs
rhs = \case
  StgRhsClosure fvs ccs upd args body ty ->
    closureJ fvs ccs upd args body ty (Just ty)
  StgRhsCon ccs dc _ ticks args _ -> do
    c <- ccsJ ccs
    cid <- conRef dc
    as <- mapM arg args
    -- Fail-closed parity with 'conAppReps' (See Note [Unboxed-sum lane
    -- validation on every constructor path]): a constructor-valued
    -- binder (a CAF-shaped top binding or a local @let@ con binder)
    -- must not bypass the payload-lane check an application gets.
    _lanes <- unboxedSumLanes dc
    tickField <- if null ticks then pure Nothing else feature "ticks" >> pure (Just (map tickName ticks))
    pure (MConRhs c cid as tickField)

-- | LNE-bound RHS: the expected tail is the ENCLOSING tail, never the
-- closure's own 'ty'. 'Nothing' (the let sits outside any tail position)
-- disables the trigger throughout the closure.
rhsLne :: Maybe Type -> CgStgRhs -> Ex MstgRhs
rhsLne mTail = \case
  StgRhsClosure fvs ccs upd args body ty ->
    closureJ fvs ccs upd args body ty mTail
  StgRhsCon ccs dc ty ticks args mField ->
    rhs (StgRhsCon ccs dc ty ticks args mField)

-- | Closure RHS with the expected tail threaded to 'exprExp': the
-- closure's own result type, except for let-no-escape-bound closures,
-- where the caller passes the enclosing tail.
closureJ :: DIdSet -> CostCentreStack -> UpdateFlag -> [Id] -> CgStgExpr -> Type -> Maybe Type -> Ex MstgRhs
closureJ fvs ccs upd args body ty mTail = do
  c <- ccsJ ccs
  free <- mapM useId (dVarSetElems fvs)
  (as, b) <- withSavedLocals $ do
    as <- mapM introLocal args
    b <- exprExp mTail body
    pure (as, b)
  tyReps <- closureTypeReps ty
  pure (MClosure (updName upd) c free as b tyReps Nothing)
  where
    updName = \case
      ReEntrant -> "reentrant"
      Updatable -> "updatable"
      SingleEntry -> "single-entry"
      JumpedTo -> "jumped-to"

expr :: CgStgExpr -> Ex MstgExpr
expr = exprExp Nothing

-- | 'expr' with the expected tail type: 'Just' at tail positions
-- (closure bodies, alt rhs, let bodies, through ticks), 'Nothing'
-- elsewhere (scrutinees). A tail 'StgApp' is offered to the
-- reconstruction trigger.
exprExp :: Maybe Type -> CgStgExpr -> Ex MstgExpr
exprExp mTail = \case
  StgApp f as -> do
    fj <- useId f
    aj <- mapM arg as
    let base = case as of
          [] -> MVar fj
          _ -> MApp fj aj
    case mTail of
      Nothing -> pure base
      Just ty -> reconstructEmptyCase (StgApp f as) ty base
  StgLit l -> do
    lj <- lit l
    pure (MLit lj)
  StgConApp dc _ as _ -> do
    cj <- conRef dc
    aj <- mapM arg as
    _lanes <- conAppReps dc
    pure (MCon cj aj)
  StgOpApp op as ty -> do
    oj <- opJ op
    aj <- mapM arg as
    rr <- opResultReps op ty
    tc <- resultTyconField op ty
    pure (MOp oj aj rr tc)
  StgCase scrut b at alts -> do
    sj <- expr scrut
    atj <- altType at
    (bj, aj) <- withSavedLocals $ do
      bj <- introLocal b
      aj <- mapM (alt mTail) alts
      pure (bj, aj)
    pure (MCase sj bj atj aj)
  StgLet _ b body -> letExpr "let" rhs b body mTail
  StgLetNoEscape _ b body -> letExpr "let-no-escape" (rhsLne mTail) b body mTail
  StgTick t body -> do
    feature "ticks"
    bj <- exprExp mTail body
    pure (MTick (tickName t) bj)
  where
    letExpr tag rhsB b body mTailLet = do
      let (isRec, ps) = groupPairs b
      (binders, rhss, bj) <- withSavedLocals $ do
        binders <- mapM (uncurry introLetBinder) ps
        rhss <- mapM (rhsB . snd) ps
        bj <- exprExp mTailLet body
        pure (binders, rhss, bj)
      -- See Note [Exact pairing or refusal] in "MstgTotal": binders and
      -- RHSs are constructed by mapping over the same pair list, so the
      -- lengths agree by construction; a mismatch is a defect and must
      -- refuse. The non-truncating pairing keeps the unpaired tails
      -- explicit in the diagnostic, and the refused let carries no
      -- binds at all (a recorded error always turns the whole export
      -- into @Left@, so the empty placeholder never escapes) instead
      -- of a silently truncated prefix via 'zipWith'.
      binds <- case zipExactOrRemainder binders rhss of
        (pairs, [], []) -> pure (map (uncurry MstgBind) pairs)
        (_, leftBinders, leftRhss) ->
          failWith
            ( "let binders and RHSs length mismatch: "
                ++ show (length leftBinders)
                ++ " unpaired binder(s), "
                ++ show (length leftRhss)
                ++ " unpaired RHS(s)"
            )
            >> pure []
      -- No optFactsFields: See Note [Direct MSTG emission normalizations].
      pure (if tag == "let" then MLet isRec binds bj else MLetNoEscape isRec binds bj)
    alt mTailAlt (GenStgAlt con bs r) = do
      cj <- altCon con
      (bjs, rj) <- withSavedLocals $ do
        bjs <- mapM introLocal bs
        rj <- exprExp mTailAlt r
        pure (bjs, rj)
      pure (MstgAlt cj bjs rj)

arg :: StgArg -> Ex MstgArg
arg = \case
  StgVarArg i -> (\j -> MVarArg j) <$> useId i
  StgLitArg l -> (\j -> MLitArg j) <$> lit l

-- | Validate one constructor application's field lanes. The channel for
-- a 'StgConApp' is always empty: unarise writes @[]@ at every application
-- it builds, and only unboxed sums ever carry a non-empty field, which
-- unarise eliminates before codegen input. The node itself is lowered
-- unconditionally by the caller ('MCon' over the constructor registered
-- by 'conRef', whose descriptor carries @UnboxedLayout "sum"@ plus the
-- alternative's tag): a sum application that nevertheless reaches this
-- translation (a hand-built codegen-input fixture, a future unarise
-- change) must not refuse the whole module. Its payload lanes are
-- validated here instead, so an alternative whose field representation
-- is unknowable fails closed with the same diagnostic 'conRef' uses,
-- while every known-lane sum lowers exactly like any other application.
conAppReps :: DataCon -> Ex [MstgRep]
conAppReps = unboxedSumLanes

-- Note [Unboxed-sum lane validation on every constructor path]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'conAppReps' historically validated unboxed-sum payload lanes only
-- on the 'StgConApp' expression path. A sum-valued binder reaches the
-- translation through 'StgRhsCon' instead (a top-level CAF-shaped
-- binding, a local @let@/@let-no-escape@ con binder, or a
-- manifest-constant synthesis target), and that path registered the
-- @UnboxedLayout "sum"@ descriptor via 'conRef' with no lane check at
-- all: an alternative whose payload representation is unknowable
-- (for example a polymorphic payload lane) lowered silently there
-- while the identical application refused the module. Both paths now
-- call 'unboxedSumLanes', so every constructor-valued occurrence of
-- an unboxed sum fails closed with the same diagnostic. Post-unarise
-- monomorphic sums keep their known lanes and lower exactly as
-- before; the descriptor shape, tag and arity are unchanged, so the
-- JSON commute on the 207-document corpus is unaffected (unarise
-- eliminates the polymorphic shapes this guard refuses).

-- | Payload lanes of an unboxed-sum alternative: the concatenated
-- field representations, fail-closed (recorded error, empty lanes)
-- when any lane's representation is unknowable. Non-sum constructors
-- have no lanes to validate.
unboxedSumLanes :: DataCon -> Ex [MstgRep]
unboxedSumLanes dc
  | isUnboxedSumDataCon dc = do
      lanes <- forM (dataConRepArgTys dc) $ \st -> case typePrimRep_maybe (scaledThing st) of
        Just rs -> mapM repJ rs
        Nothing -> failWith ("unboxed sum field representation not known: " ++ occNameString (nameOccName (dataConName dc))) >> pure []
      pure (concat lanes)
  | otherwise = pure []

altType :: AltType -> Ex MstgAltType
altType = \case
  PolyAlt -> pure MPolyAlt
  MultiValAlt n -> pure (MMultiAlt (fromIntegral n))
  AlgAlt tc -> (\j -> MAlgAlt j) <$> tyConRef tc
  PrimAlt r -> (\j -> MPrimAlt j) <$> repJ r

altCon :: AltCon -> Ex MstgAltCon
altCon = \case
  DEFAULT -> pure MDefaultAlt
  DataAlt dc -> (\j -> MDataAlt j) <$> conRef dc
  LitAlt l -> (\j -> MLitAlt j) <$> lit l

lit :: Literal -> Ex MstgLit
lit = \case
  LitChar c -> pure (CharLit (show (fromEnum c)))
  LitNumber nt n -> do
    when (nt == LitNumBigNat) (feature "bignat")
    pure (NumberLit (numType nt) (show n))
  LitString bs -> pure (StringLit (hexBytes bs))
  LitNullAddr -> pure NullAddrLit
  LitRubbish _ rr -> do
    feature "rubbish"
    reps <- case runtimeRepPrimRep_maybe rr of
      Just rs -> mapM repJ rs
      Nothing -> failWith "rubbish literal representation not known" >> pure []
    pure (RubbishLit reps)
  LitFloat r -> pure (FloatBits (hexN 8 (fromIntegral (castFloatToWord32 (fromRational r)))))
  LitDouble r -> pure (DoubleBits (hexN 16 (castDoubleToWord64 (fromRational r))))
  LitLabel fs fod -> do
    feature "ffi"
    pure (LabelLit (unpackFS fs) (case fod of IsFunction -> "function"; IsData -> "data"))
  where
    numType = \case
      LitNumBigNat -> "bignat"
      LitNumInt -> "int"
      LitNumInt8 -> "int8"
      LitNumInt16 -> "int16"
      LitNumInt32 -> "int32"
      LitNumInt64 -> "int64"
      LitNumWord -> "word"
      LitNumWord8 -> "word8"
      LitNumWord16 -> "word16"
      LitNumWord32 -> "word32"
      LitNumWord64 -> "word64"

opJ :: StgOp -> Ex MstgOp
opJ = \case
  StgPrimOp p -> pure (MPrimOp (occNameString (primOpOcc p)))
  StgPrimCallOp (PrimCall lbl u) -> do
    feature "prim-call"
    pure (MPrimCall (unpackFS lbl) (unitString u))
  StgFCallOp (CCall (CCallSpec target conv safety)) _ -> do
    feature "ffi"
    pure (mForeign target conv safety)
  where
    mForeign target conv safety = case target of
      StaticTarget _ lbl _ isFun -> MForeignStatic (convName conv) (safetyName safety) (unpackFS lbl) isFun
      DynamicTarget -> MForeignDynamic (convName conv) (safetyName safety)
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
hexN width w = padHexLeft width (showHex w "")

-- ---------------------------------------------------------------------------
-- Wire projections.

-- | Deterministic binary freeze of the translated module.
exportBmstgBytes :: TargetProfile -> StgInput -> Either [String] BS.ByteString
exportBmstgBytes profile si = freezeBinary <$> exportMstgModule profile si

-- | Canonical S-expression text freeze of the translated module.
exportMstgTextBytes :: TargetProfile -> StgInput -> Either [String] BS.ByteString
exportMstgTextBytes profile si = freezeText <$> exportMstgModule profile si
