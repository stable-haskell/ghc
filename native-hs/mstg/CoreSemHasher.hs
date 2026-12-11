-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
{-# LANGUAGE RecordWildCards #-}
-- | Canonical pre-inlining GHC 'Core' SCC hasher (@H_sem@ + @H_adt@).
--
-- Operates on real GHC 9.14 desugared 'Core' ('GHC.parseModule' '=>>'
-- 'GHC.typecheckModule' '=>>' 'GHC.desugarModule' '->' 'ModGuts':
-- 'mg_binds', 'mg_tcs'):
--
-- * Minimal Tarjan SCC partitioning of top-level 'CoreProgram'
--   bindings (splitting oversized @Rec@ groups) and of 'TyCon's.
-- * @O(1)@-lookup scoped De Bruijn environment ('Map' 'Unique' 'Int'
--   storing the outer binding level; no @O(N * depth)@ frame scans)
--   across 'Lam', local 'Let', 'Case', 'Type' and 'Coercion'.
-- * 'SourceNote' ticks stripped into a 'SymbolEntry' sidecar; 'HpcTick',
--   counting 'ProfNote' and 'Breakpoint' stay in the canonical stream.
-- * Cross-SCC references encode as @ExtSemRef(H_dep, projIdx)@,
--   resolved through the home unique maps (same-session) with an
--   'ExportSemEnv' ('ExtKey' '->' @(H_sem, projIdx)@) maintained in
--   parallel for cross-module inspection.
-- * Trivial top-level variable aliases (@$dEq_1 = $dEq_2@, floated
--   per-use-site dictionaries) are inlined before SCC partitioning, so
--   declaration order never leaks through the chosen alias.
-- * Mutually recursive SCCs (@k >= 2@): 'SelfEdge' 'preHash', sort,
--   1D Weisfeiler-Lehman color refinement on ties, fallback
--   lexicographic permutation canonicalization for exact
--   automorphisms, then 'MutualRef(0..k-1)' final encoding.
-- * 'TyCon' SCCs canonicalize kind/type variables to De Bruijn
--   indices, positional 'DataCon' tags, and opt-in 'NominalTag'
--   boundary salting.
--
-- Hashing uses standard OS crypto only: CommonCrypto @CC_SHA256@ on
-- macOS (in @libSystem@, zero extra linker flags) and OpenSSL @SHA256@
-- (@-lcrypto@) on Linux. No hand-written crypto, per @AGENTS.md@.
--
-- Pinned toolchain: GHC 9.14
-- (@-package ghc -package bytestring -package containers -package directory -package filepath@).
module CoreSemHasher
  ( -- * Configuration
    HasherConfig (..)
  , defaultHasherConfig
  , ExtKey (..)
  , ExportSemEnv
  , emptyExportEnv
  , insertExportEnv
  , lookupExportEnv
  , extKeyOfVar
  , extKeyOfTyCon
    -- * Hashing entry points
  , SccHash (..)
  , TyConSccHash (..)
  , hashValueSccs
  , hashTyConSccs
  , synthOptFacts
    -- * Primitives (tests / driver)
  , sha256
  , frameEncs
  , sccDigest
  , wlCanonicalOrder
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Char (ord)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List (intercalate, minimumBy, partition, permutations, sortBy)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import Data.Ratio (denominator, numerator)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Word (Word8, Word32, Word64)
import Foreign (Ptr, castPtr)
import Foreign.Marshal.Alloc (allocaBytes)
import System.IO.Unsafe (unsafeDupablePerformIO)

import CoreSemCache
  ( Hash256
  , SemOptFacts (..)
  , SymbolEntry (..)
  , costCenterIdFor
  , defaultSemEpoch
  , hash256Bytes
  , hash256FromBytes
  , hash256Hex
  , utf8Bytes
  , zeroHash256
  )

import GHC.Core (Alt (..), AltCon (..), Bind (..), CoreExpr, CoreProgram, Expr (..))
import qualified GHC.Core.DataCon as DC
import qualified GHC.Core.TyCon as TC
import GHC.Core.TyCo.Rep
  ( CoSel (..)
  , Coercion (..)
  , CoercionHole (..)
  , FunSel (..)
  , MCoercion (..)
  , Scaled
  , TyLit (..)
  , scaledMult
  , scaledThing
  , Type (..)
  , UnivCoProvenance (..)
  )
import qualified GHC.Core.Coercion.Axiom as Axiom
import GHC.Data.FastString (unpackFS)
import GHC.Types.Basic (FunctionOrData (..), LeftOrRight (..), TypeOrConstraint (..))
import GHC.Types.CostCentre (CostCentre (..))
import GHC.Types.Literal (LitNumType (..), Literal (..))
import GHC.Types.Name (getOccName, nameModule_maybe)
import GHC.Types.Name.Occurrence
  ( NameSpace
  , isDataConNameSpace
  , isTcClsNameSpace
  , isTvNameSpace
  , isVarNameSpace
  , occNameSpace
  , occNameString
  )
import GHC.Types.SrcLoc (srcSpanEndCol, srcSpanEndLine, srcSpanFile, srcSpanStartCol, srcSpanStartLine)
import GHC.Types.Tickish (BreakpointId (..), CoreTickish, GenTickish (..))
import GHC.Types.Unique (getKey)
import GHC.Types.Var
  ( FunTyFlag (..)
  , Var
  , VarBndr (..)
  , binderVar
  , isId
  , varName
  , varType
  , varUnique
  )
import qualified GHC.Unit.Types as Unit
import Language.Haskell.Syntax.Basic (Role (..))
import Language.Haskell.Syntax.Module.Name (moduleNameString)
import qualified Language.Haskell.Syntax.Specificity as Spec

-- ------------------------------------------------------------ config

-- | Hasher configuration.
data HasherConfig = HasherConfig
  { hcNominalTags :: !(Set String)
    -- ^ Qualified @Module.TyCon@ names whose nominal identity salts
    -- @H_adt@ (and hence @H_sem@ of users).
  , hcHomeModules :: !(Set String)
    -- ^ Home-package module names tracked in this run. A variable
    -- whose name sits in a home module resolves through the
    -- home-package maps; anything else encodes canonically as
    -- @(UnitId, ModuleName, OccName, NameSpace)@.
  , hcEpoch :: !Word64
    -- ^ Epoch salt mixed into every SCC digest: compiler flags,
    -- libdir, nominal-tag set and RTS ABI drift change the epoch
    -- and therefore every @H_sem@ \/ @H_adt@, so stale cache
    -- entries miss safely. Alpha-equivalent inputs in one epoch
    -- still hit deterministically.
  , hcUnfolding :: !String
    -- ^ Unfolding-policy tag (e.g. @\"std\"@ vs
    -- @\"expose-all\"@), also salted into every digest.
  } deriving (Show)

defaultHasherConfig :: HasherConfig
defaultHasherConfig = HasherConfig
  { hcNominalTags = Set.empty
  , hcHomeModules = Set.empty
  , hcEpoch = defaultSemEpoch
  , hcUnfolding = "std"
  }

-- | Canonical external key: @(UnitId, ModuleName, OccName, NameSpace)@.
data ExtKey = ExtKey
  { ekUnit :: !String
  , ekModule :: !String
  , ekOcc :: !String
  , ekNs :: !String
  } deriving (Show, Eq, Ord)

-- | Cross-module home-package environment.
type ExportSemEnv = Map ExtKey (Hash256, Int)

emptyExportEnv :: ExportSemEnv
emptyExportEnv = Map.empty

insertExportEnv :: ExtKey -> (Hash256, Int) -> ExportSemEnv -> ExportSemEnv
insertExportEnv = Map.insert

lookupExportEnv :: ExtKey -> ExportSemEnv -> Maybe (Hash256, Int)
lookupExportEnv = Map.lookup

nameSpaceTag :: NameSpace -> String
nameSpaceTag ns
  | isVarNameSpace ns = "v"
  | isDataConNameSpace ns = "d"
  | isTvNameSpace ns = "tv"
  | isTcClsNameSpace ns = "tc"
  | otherwise = "u"

-- | Best-effort canonical key for a variable's name. Returns 'Nothing'
-- for local/anonymous names with no module (callers fall back to
-- unique-free structural encoding, never to uniques).
extKeyOfVar :: Var -> Maybe ExtKey
extKeyOfVar v = do
  let occ = getOccName (varName v)
  m <- nameModule_maybe (varName v)
  let u = Unit.unitString (Unit.moduleUnit m)
      modS = moduleNameString (Unit.moduleName m)
  return ExtKey
    { ekUnit = u
    , ekModule = modS
    , ekOcc = occNameString occ
    , ekNs = nameSpaceTag (occNameSpace occ)
    }

extKeyOfTyCon :: TC.TyCon -> Maybe ExtKey
extKeyOfTyCon tc = do
  let n = TC.tyConName tc
      occ = getOccName n
  m <- nameModule_maybe n
  let u = Unit.unitString (Unit.moduleUnit m)
      modS = moduleNameString (Unit.moduleName m)
  return ExtKey
    { ekUnit = u
    , ekModule = modS
    , ekOcc = occNameString occ
    , ekNs = nameSpaceTag (occNameSpace occ)
    }

-- ------------------------------------------------------------ SHA-256 (OS crypto)

#if defined(darwin_HOST_OS)
foreign import ccall unsafe "CC_SHA256" c_sha256
  :: Ptr Word8 -> Word32 -> Ptr Word8 -> IO (Ptr Word8)
#else
foreign import ccall unsafe "SHA256" c_sha256
  :: Ptr Word8 -> Word32 -> Ptr Word8 -> IO (Ptr Word8)
#endif

-- Linux note: link with @-lcrypto@ (OpenSSL). macOS needs no extra flags.

-- | Single-shot SHA-256 over the input bytes (32-byte digest).
sha256 :: BS.ByteString -> Hash256
sha256 bs = unsafeDupablePerformIO $
  BS.useAsCStringLen bs $ \(ptr, len) ->
    allocaBytes 32 $ \out -> do
      _ <- c_sha256 (castPtr ptr) (fromIntegral len) out
      raw <- BS.packCStringLen (castPtr out, 32)
      case hash256FromBytes raw of
        Right h -> return h
        -- Total (INV-QUAL-004): the pack above always yields
        -- exactly 32 bytes, so this branch never fires; returning
        -- the zero hash keeps the function total without a
        -- partial crash path. See Note [Fail-closed WL indexing].
        Left _ -> return zeroHash256
{-# NOINLINE sha256 #-}

-- ------------------------------------------------------------ builders

tag :: Word8 -> BB.Builder
tag = BB.word8

varint :: Int -> BB.Builder
varint n0 = go (fromIntegral n0 :: Word64)
  where
    go w
      | w < 128 = BB.word8 (fromIntegral w)
      | otherwise = BB.word8 (fromIntegral (w `mod` 128) + 128) <> go (w `div` 128)

len32 :: Int -> BB.Builder
len32 n =
  BB.word8 (fromIntegral ((n `div` 16777216) `mod` 256))
  <> BB.word8 (fromIntegral ((n `div` 65536) `mod` 256))
  <> BB.word8 (fromIntegral ((n `div` 256) `mod` 256))
  <> BB.word8 (fromIntegral (n `mod` 256))

putBytes :: BS.ByteString -> BB.Builder
putBytes bs = len32 (BS.length bs) <> BB.byteString bs

putText :: String -> BB.Builder
putText s = putBytes (utf8Bytes s)

-- | Unsigned LEB128 over a full 'Word64' (epoch values exceed the
-- non-negative 'Int' range 'varint' is used for).
varint64 :: Word64 -> BB.Builder
varint64 w0
  | w0 < 128 = BB.word8 (fromIntegral w0)
  | otherwise =
      BB.word8 (fromIntegral (w0 `mod` 128) + 128) <> varint64 (w0 `div` 128)

-- | Epoch salt prefixing every SCC digest stream. The nominal-tag
-- set is folded in sorted ('Set.toList' order) beside the epoch
-- and unfolding policy (W290g10): previously only tagged
-- 'TyCon's saw the set (via 'nominalSalt'), so two configs
-- differing only in nominal tags shared digests for every
-- untagged SCC. The salt is now a pure function of the whole
-- config, encoded canonically (sorted, length-prefixed), so
-- identical configs hash identically and any drift re-salts
-- every digest deterministically.
--
-- The home-module set joins the salt in W291g02, by the same
-- argument: whether a reference resolves as a home 'ExtSemRef'
-- or a canonical external triple is a property of the whole
-- compilation context, so hashing one file standalone and inside
-- a package must not silently share digests for its leaf SCCs.
-- Drift partitions (safe miss); identical contexts still hit.
epochSalt :: HasherConfig -> BB.Builder
epochSalt cfg =
  tag 0x60 <> varint64 (hcEpoch cfg) <> putText (hcUnfolding cfg)
  <> varint (length nominals) <> mconcat (map putText nominals)
  <> varint (length homes) <> mconcat (map putText homes)
  where
    nominals = Set.toList (hcNominalTags cfg)
    homes = Set.toList (hcHomeModules cfg)

-- | Length-prefixed framing of the canonical per-member encodings
-- folded into one SCC digest. Each encoding is written as
-- @len32 ++ bytes@ ('putBytes'), so the framed stream is injective
-- in the encoding list: distinct lists never share a digest stream
-- by concatenation split ambiguity.
--
-- Note [W295g01 Framed SCC Digest Encodings]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Both SCC digest sites previously folded
-- @mconcat (map BB.byteString finalEncs)@ -- the raw encodings
-- concatenated with no framing. Two different SCCs whose encoding
-- lists split the same byte stream differently (e.g. @["ab","c"]@
-- vs @["a","bc"]@ at the same member count) therefore shared one
-- digest stream and hence one @H_sem@ \/ @H_adt@: the cache slot
-- keyed by that digest would serve the first SCC's summary for the
-- second (an unsafe hit, INV-COMP-008). Framing every member
-- encoding restores injectivity of the digest input; identical
-- SCCs in one epoch still hit deterministically. Epochs need no
-- bump: the digest value itself changes, so pre-framing disk
-- entries are simply unreachable under the new digests (safe
-- miss, recompute), never served.
frameEncs :: [BS.ByteString] -> BB.Builder
frameEncs encs = mconcat (map putBytes encs)

-- | Domain-separated SCC digest: @tag ++ epochSalt ++ varint k ++
-- framed member encodings@ under SHA-256. Total: the member count
-- is the length of the encoding list the caller supplies, every
-- field is length-prefixed or fixed-width, and no partial lookup
-- is involved.
sccDigest :: Word8 -> HasherConfig -> Int -> [BS.ByteString] -> Hash256
sccDigest t cfg k encs =
  sha256 (buildStrict (tag t <> epochSalt cfg <> varint k <> frameEncs encs))

putRole :: Role -> BB.Builder
putRole Nominal = tag 0x01
putRole Representational = tag 0x02
putRole Phantom = tag 0x03

putHash :: Hash256 -> BB.Builder
putHash h = BB.byteString (hash256Bytes h)

buildStrict :: BB.Builder -> BS.ByteString
buildStrict = BL.toStrict . BB.toLazyByteString

-- ------------------------------------------------------------ encoder environment

-- | Scoped encoder environment. 'eeLevels' maps bound-variable
-- uniques to their binding level; the De Bruijn index is
-- @eeDepth - 1 - level@. Map lookup is @O(log N)@ with no frame
-- scans. One depth counter serves term, type and coercion binders
-- (uniques are globally distinct, so sharing the counter stays
-- canonical and alpha-invariant).
data EncEnv = EncEnv
  { eeDepth :: !Int
  , eeLevels :: !(Map Word64 Int)
  , eeMembers :: !(Map Word64 Int)
    -- ^ Intra-SCC member unique keys to canonical slot. Consulted only
    -- when 'eePreHash' is False ('MutualRef'); during 'preHash' every
    -- member reference is the indistinguishable 'SelfEdge' token.
  , eePreHash :: !Bool
  , eeValDeps :: !(Map Word64 (Hash256, Int))
    -- ^ Resolved cross-SCC / upstream home value refs.
  , eeTyDeps :: !(Map Word64 (Hash256, Int))
    -- ^ Resolved home TyCon refs ('H_adt', tyIdx).
  , eeDataDeps :: !(Map Word64 (Hash256, Int, Int))
    -- ^ Resolved home 'DataCon' worker refs ('H_adt', tyIdx, conTag).
  , eeCfg :: !HasherConfig
  }

emptyEnv :: HasherConfig -> EncEnv
emptyEnv cfg = EncEnv
  { eeDepth = 0
  , eeLevels = Map.empty
  , eeMembers = Map.empty
  , eePreHash = True
  , eeValDeps = Map.empty
  , eeTyDeps = Map.empty
  , eeDataDeps = Map.empty
  , eeCfg = cfg
  }

bindVar :: Var -> EncEnv -> EncEnv
bindVar v ee = ee
  { eeDepth = eeDepth ee + 1
  , eeLevels = Map.insert (getKey (varUnique v)) (eeDepth ee) (eeLevels ee)
  }

bindVars :: [Var] -> EncEnv -> EncEnv
bindVars [] ee = ee
bindVars (v : vs) ee =
  -- Total: explicit strict recursion replacing the former
  -- 'Data.List.foldl'' site (identical environment).
  let ee' = bindVar v ee in ee' `seq` bindVars vs ee'

-- ------------------------------------------------------------ expressions

-- | Encode a variable reference. Resolution order: local De Bruijn,
-- intra-SCC ('SelfEdge' in 'preHash', 'MutualRef' in final),
-- resolved cross-SCC home ref, home 'DataCon', canonical external.
encVarRef :: EncEnv -> Var -> BB.Builder
encVarRef ee v =
  case Map.lookup (getKey (varUnique v)) (eeLevels ee) of
    Just lvl -> tag 0x10 <> varint (eeDepth ee - 1 - lvl)
    Nothing -> case Map.lookup (getKey (varUnique v)) (eeMembers ee) of
      Just idx
        | eePreHash ee -> tag 0x11
        | otherwise -> tag 0x12 <> varint idx
      Nothing -> case Map.lookup (getKey (varUnique v)) (eeValDeps ee) of
        Just (h, p) -> tag 0x13 <> putHash h <> varint p
        Nothing -> case Map.lookup (getKey (varUnique v)) (eeDataDeps ee) of
          Just (h, ti, c) -> tag 0x15 <> putHash h <> varint ti <> varint c
          -- Home and external 'DataCon' workers are distinguished by
          -- the resolved home map, never by name or unique: external
          -- constructor workers encode canonically by name below,
          -- exactly like any other external 'Var'.
          Nothing -> encExternalVar (varName v) v

-- | Canonical external variable: @(UnitId, ModuleName, OccName, NameSpace)@.
encExternalVar :: a -> Var -> BB.Builder
encExternalVar _ v = tag 0x14 <> putExtKey (varExtKey v)
  where
    varExtKey w = case extKeyOfVar w of
      Just k -> k
      Nothing -> ExtKey "builtin" "Builtin" (occNameString (getOccName (varName w))) "v"

putExtKey :: ExtKey -> BB.Builder
putExtKey k =
  putText (ekUnit k) <> putText (ekModule k) <> putText (ekOcc k) <> putText (ekNs k)

-- | Home 'DataCon' reference: @(H_adt, tyIdx, conTag)@, else canonical
-- external triple.
encDataConRef :: EncEnv -> DC.DataCon -> BB.Builder
encDataConRef ee dc =
  case Map.lookup (getKey (TC.tyConUnique (DC.dataConTyCon dc))) (eeTyDeps ee) of
    Just (h, ti) -> tag 0x15 <> putHash h <> varint ti <> varint (DC.dataConTag dc)
    Nothing -> tag 0x16 <> putDataConExt dc

putDataConExt :: DC.DataCon -> BB.Builder
putDataConExt dc =
  let n = DC.dataConName dc
      occ = getOccName n
      (u, m) = case nameModule_maybe n of
        Just mm -> (Unit.unitString (Unit.moduleUnit mm), moduleNameString (Unit.moduleName mm))
        Nothing -> ("builtin", "Builtin")
      tc = DC.dataConTyCon dc
      tcn = TC.tyConName tc
      tcOcc = occNameString (getOccName tcn)
  in putText u <> putText m <> putText tcOcc <> putText (occNameString occ) <> varint (DC.dataConTag dc)

encLit :: EncEnv -> Literal -> BB.Builder
encLit ee lit = tag 0x17 <> case lit of
  LitChar c -> tag 0x01 <> varint (ord c)
  LitNumber t i -> tag 0x02 <> putLitNumType t <> putText (show i)
  LitString bs -> tag 0x03 <> putBytes bs
  LitNullAddr -> tag 0x04
  LitRubbish torc rep -> tag 0x05 <> putToC torc <> encType ee rep
  -- Exact rationals: rendering through 'Double' merged distinct
  -- literals that round to the same double (unsafe cache hit).
  LitFloat r -> tag 0x06 <> putRational r
  LitDouble r -> tag 0x07 <> putRational r
  LitLabel fs fod -> tag 0x08 <> putText (unpackFS fs) <> putFoD fod

-- | Exact rational encoding: numerator and denominator verbatim.
putRational :: Rational -> BB.Builder
putRational r = putText (show (numerator r)) <> putText (show (denominator r))

-- | 'TypeOrConstraint' tag for 'LitRubbish'.
putToC :: TypeOrConstraint -> BB.Builder
putToC t = tag $ case t of
  TypeLike -> 0x01
  ConstraintLike -> 0x02

-- | 'FunctionOrData' tag for 'LitLabel'.
putFoD :: FunctionOrData -> BB.Builder
putFoD d = tag $ case d of
  IsFunction -> 0x01
  IsData -> 0x02

putLitNumType :: LitNumType -> BB.Builder
putLitNumType t = tag $ case t of
  LitNumInt -> 0x01
  LitNumInt8 -> 0x02
  LitNumInt16 -> 0x03
  LitNumInt32 -> 0x04
  LitNumInt64 -> 0x05
  LitNumWord -> 0x06
  LitNumWord8 -> 0x07
  LitNumWord16 -> 0x08
  LitNumWord32 -> 0x09
  LitNumWord64 -> 0x0A
  LitNumBigNat -> 0x0B

-- | Main expression encoder. 'SourceNote' ticks vanish here (spans go
-- to the sidecar); every other tick stays in the stream.
encExpr :: EncEnv -> CoreExpr -> BB.Builder
encExpr ee e = case e of
  Var v -> encVarRef ee v
  Lit l -> encLit ee l
  App f a -> tag 0x18 <> encExpr ee f <> encExpr ee a
  Lam b body ->
    -- The binder's type is part of the hash (same body shape at
    -- different types must differ); GHC 'IdInfo' is absent
    -- pre-inlining and never hashed.
    tag 0x19 <> encType ee (varType b) <> encExpr (bindVar b ee) body
  Let b body -> encLet ee b body
  Case s b t alts ->
    let ee' = bindVar b ee
    -- Scrutinee type AND binder type (mirrors 'Lam'): pinning only
    -- the scrutinee type assumed binder type = scrutinee type on
    -- every Core shape; hashing both keeps distinct cases distinct
    -- (W287g07) while staying alpha-invariant (types encode in the
    -- outer environment, never by binder name).
    in tag 0x1B <> encType ee t <> encType ee (varType b) <> encExpr ee s <> encAlts ee' alts
  Cast x co -> tag 0x1C <> encExpr ee x <> encCo ee co
  Tick ti x -> encTick ee ti x
  Type t -> tag 0x1E <> encType ee t
  Coercion co -> tag 0x1F <> encCo ee co

-- | Local 'let': 'NonRec' binds one level; local 'Rec' groups go
-- through 'encLocalRec' (structural WL order with blob-minimal
-- tie-breaking). All group binders are bound up front in canonical
-- order, so every RHS and the body share one deterministic level
-- assignment.
encLet :: EncEnv -> Bind Var -> CoreExpr -> BB.Builder
encLet ee b body = case b of
  NonRec x rhs ->
    tag 0x1A <> tag 0x00 <> encType ee (varType x)
    <> encExpr ee rhs <> encExpr (bindVar x ee) body
  Rec pairs -> encLocalRec ee pairs body

-- | Local 'Rec' encoding with canonical member order: structural
-- WL refinement over the whole group, then lexicographic
-- permutation minimization of the full member+body blob over
-- structurally tied blocks (bound 8, mirroring 'resolveSccOrder').
-- All binders are bound up front in canonical order, so every RHS
-- and the body share one deterministic level assignment. Tied
-- blocks larger than the bound keep WL order (documented bound;
-- the encoding stays total because this encoder is pure 'Builder').
--
-- Known limitation: the desugarer rewrites mutually recursive
-- local /function/ groups behind a generated selector tuple with
-- declaration-order projections, correlating inner and outer
-- swaps; per-let canonicalization cannot absorb that joint
-- relabeling, so declaration order of such groups can still
-- affect the hash (alpha-renaming invariance is unaffected).
-- Top-level mutual recursion has no such rewriting and is fully
-- order-invariant via 'resolveSccOrder'.
encLocalRec :: EncEnv -> [(Var, CoreExpr)] -> CoreExpr -> BB.Builder
encLocalRec ee pairs body =
  case pairs of
    [] -> tag 0x1A <> tag 0x01 <> varint 0 <> encExpr ee body
    (p0 : _) ->
      let k = length pairs
          pairKeys = map (getKey . varUnique . fst) pairs
          memberSet = Set.fromList pairKeys
          tmpMembers = Map.fromList (zip pairKeys [0 ..])
          preEnv = ee { eeMembers = tmpMembers, eePreHash = True }
          preHashes = [ buildStrict (encMember preEnv b rhs) | (b, rhs) <- pairs ]
          outEdges =
            [ [ posOf key | key <- exprMemberKeys memberSet rhs ]
            | (_, rhs) <- pairs ]
          posOf key = Map.findWithDefault k key tmpMembers
          pairAt = lookupPos p0 (posMap pairs)
          encodeOrdered ordPos =
            let ordered = map pairAt ordPos
                full = bindVars (map fst ordered) ee
            in tag 0x1A <> tag 0x01 <> varint k
               <> mconcat [ encType full (varType b) <> encExpr full rhs
                          | (b, rhs) <- ordered ]
               <> encExpr full body
          blobOf ordPos = buildStrict (encodeOrdered ordPos)
          -- Structural WL colors (pre-hashes ignored): the desugarer
          -- merges mutually recursive local functions behind a
          -- generated selector binder with declaration-order tags, so
          -- members can have distinct pre-hashes yet be symmetric.
          -- Tying by structure alone and minimizing the full blob
          -- over each structural block restores order invariance.
          colors = wlColors (replicate k BS.empty) outEdges
          colorAt = lookupPos (-1) (posMap colors)
          hashAt = lookupPos BS.empty (posMap preHashes)
          baseOrder = sortBy (comparing (\i -> (colorAt i, hashAt i))) [0 .. k - 1]
          groups = groupTies baseOrder
          groupTies [] = []
          groupTies (i : is) =
            let (tied, rest) = span (\j -> colorAt j == colorAt i) is
            in (i : tied) : groupTies rest
          searchGroups [] order = order
          searchGroups (g : gs) order
            | length g <= 1 || length g > 8 = searchGroups gs order
            | otherwise =
                let inBlock = Set.fromList g
                    splice p =
                      let (pre, rest) = span (`Set.notMember` inBlock) order
                      in pre ++ p ++ drop (length g) rest
                    cands = [ splice p | p <- permutations g ]
                    best = minimumBy (comparing blobOf) cands
                in searchGroups gs best
      in encodeOrdered (searchGroups groups baseOrder)

-- | Free-variable keys of an expression restricted to a member set.
-- Keys are 'Unique' keys ('Word64' in GHC 9.14).
--
-- The collector threads a difference list: the old version combined
-- sub-results with @(++)@ (quadratic in the expression size for
-- deep or binder-heavy right-hand sides). The emitted key sequence
-- is unchanged (order and duplicates preserved).
exprMemberKeys :: Set Word64 -> CoreExpr -> [Word64]
exprMemberKeys members expr = go expr []
  where
    go (Var v) rest
      | k `Set.member` members = k : rest
      | otherwise = rest
      where k = getKey (varUnique v)
    go (Lit _) rest = rest
    go (App f a) rest = go f (go a rest)
    go (Lam _ body) rest = go body rest
    go (Let b body) rest = bindEdges b (go body rest)
    go (Case s _ _ alts) rest = go s (foldr (\a r -> altEdges a r) rest alts)
    go (Cast x _) rest = go x rest
    go (Tick _ x) rest = go x rest
    go (Type _) rest = rest
    go (Coercion _) rest = rest
    bindEdges (NonRec _ rhs) rest = go rhs rest
    bindEdges (Rec prs) rest = foldr (\(_, rhs) r -> go rhs r) rest prs
    altEdges (Alt _ _ rhs) rest = go rhs rest

-- | Alternatives sort canonically with DEFAULT first, then by
-- constructor/literal encoding bytes. Alt binders (term, type and
-- coercion variables, e.g. GADT equality evidence) are De Bruijn in
-- the branch body.
encAlts :: EncEnv -> [Alt Var] -> BB.Builder
encAlts ee alts =
  let one a@(Alt con bs rhs) =
        let (isDef, conB) = case con of
              DEFAULT -> (0 :: Int, buildStrict (tag 0x00))
              LitAlt l -> (1, buildStrict (tag 0x01 <> encLit ee l))
              DataAlt dc -> (1, buildStrict (tag 0x02 <> encDataConRef ee dc))
            -- Full branch blob as tie-break (W290g10): binder
            -- types are encoded progressively exactly as emitted
            -- below, so the sort key is the emitted bytes. Ties
            -- on @conB@ alone previously fell back to input order
            -- (stable sort), leaking alt declaration order into
            -- @H_sem@ for duplicate-key branches.
            blobB = buildStrict
              (encAltBinderTypes ee bs <> encExpr (bindVars bs ee) rhs)
        in ((isDef, conB, blobB), a)
      keyed = sortBy (comparing fst) (map one alts)
  in varint (length keyed) <> mconcat
       [ BB.byteString conB <> varint (length bs) <> BB.byteString blobB
       | ((_, conB, blobB), Alt _ bs _) <- keyed
       ]

encTick :: EncEnv -> CoreTickish -> CoreExpr -> BB.Builder
encTick ee ti x = case ti of
  SourceNote _ _ -> encExpr ee x
  ProfNote cc _ _ -> tag 0x1D <> tag 0x01 <> encCostCentre cc <> encExpr ee x
  HpcTick modName _ ->
    tag 0x1D <> tag 0x02
    <> putText (moduleNameString (Unit.moduleName modName)) <> encExpr ee x
  Breakpoint _ bid fvs ->
    tag 0x1D <> tag 0x03 <> encBreakpointId bid <> encBreakFVs ee fvs <> encExpr ee x

-- | Alternative binder types\/kinds, encoded progressively (each
-- binder type sees the binders before it, as in dependent GADT
-- refinements where existential variables are leading alt binders).
-- Omitting them merged branches differing only in binder type.
encAltBinderTypes :: EncEnv -> [Var] -> BB.Builder
encAltBinderTypes ee0 = go ee0
  where
    go _ [] = mempty
    go env (b : rest) = encType env (varType b) <> go (bindVar b env) rest

encCostCentre :: CostCentre -> BB.Builder
encCostCentre cc = case cc of
  NormalCC { cc_name = n, cc_mod = m } ->
    tag 0x01 <> putText (unpackFS n) <> putText (moduleNameString (Unit.moduleName m))
  AllCafsCC { cc_mod = m } ->
    tag 0x02 <> putText (moduleNameString (Unit.moduleName m))

encBreakFVs :: EncEnv -> [Var] -> BB.Builder
encBreakFVs ee fvs = varint (length fvs) <> mconcat (map (encVarRef ee) fvs)

-- | 'BreakpointId': ticking module plus tick index.
encBreakpointId :: BreakpointId -> BB.Builder
encBreakpointId bid =
  putText (moduleNameString (Unit.moduleName (bi_tick_mod bid)))
  <> varint (bi_tick_index bid)

-- ------------------------------------------------------------ types

-- | Type encoder. Universally quantified kind/type variables bind De
-- Bruijn levels (in binder order); free type variables fall back to
-- canonical name encoding; 'TyCon' references resolve to
-- @(H_adt, tyIdx)@ for home types, canonical triples otherwise.
encType :: EncEnv -> Type -> BB.Builder
encType ee t = case t of
  TyVarTy v -> case Map.lookup (getKey (varUnique v)) (eeLevels ee) of
    Just lvl -> tag 0x20 <> varint (eeDepth ee - 1 - lvl)
    Nothing -> tag 0x21 <> putText (tyVarExt v)
  AppTy a b -> tag 0x24 <> encType ee a <> encType ee b
  TyConApp tc args -> encTyConRef ee tc args
  ForAllTy b body ->
    -- Binder kind included: @forall a@ at kind @*@ and at kind
    -- @* -> *@ are different types even when every use encodes
    -- alike; omitting the kind merged them unsafely.
    let v = binderVar b
    in tag 0x25 <> putForAllFlag (forAllFlagOf b)
       <> encType ee (varType v) <> encType (bindVar v ee) body
  FunTy { ft_af = af, ft_mult = m, ft_arg = a, ft_res = r } ->
    tag 0x26 <> encFunArgFlag af <> encType ee m <> encType ee a <> encType ee r
  LitTy l -> tag 0x27 <> encTyLit l
  CastTy ty co -> tag 0x28 <> encType ee ty <> encCo ee co
  CoercionTy co -> tag 0x29 <> encCo ee co

tyVarExt :: Var -> String
tyVarExt v =
  let occ = getOccName (varName v)
  in case nameModule_maybe (varName v) of
    Just m -> Unit.unitString (Unit.moduleUnit m) ++ "\x00"
      ++ moduleNameString (Unit.moduleName m) ++ "\x00"
      ++ occNameString occ
    Nothing -> "builtin\x00Builtin\x00" ++ occNameString occ

encTyConRef :: EncEnv -> TC.TyCon -> [Type] -> BB.Builder
encTyConRef ee tc args =
  case Map.lookup (getKey (TC.tyConUnique tc)) (eeMembers ee) of
    -- Intra 'H_adt' SCC: 'SelfEdge' in preHash. Final member slots
    -- are assigned at the SCC level; inside types we reference the
    -- slot via the member map the same way as values.
    Just idx
      | eePreHash ee -> tag 0x11 <> encTypeArgs ee args
      | otherwise -> tag 0x12 <> varint idx <> encTypeArgs ee args
    Nothing -> case Map.lookup (getKey (TC.tyConUnique tc)) (eeTyDeps ee) of
      Just (h, ti) -> tag 0x22 <> putHash h <> varint ti <> encTypeArgs ee args
      Nothing -> tag 0x23 <> putTyConExt tc <> encTypeArgs ee args

encTypeArgs :: EncEnv -> [Type] -> BB.Builder
encTypeArgs ee args = varint (length args) <> mconcat (map (encType ee) args)

putTyConExt :: TC.TyCon -> BB.Builder
putTyConExt tc =
  let n = TC.tyConName tc
      occ = getOccName n
      (u, m) = case nameModule_maybe n of
        Just mm -> (Unit.unitString (Unit.moduleUnit mm), moduleNameString (Unit.moduleName mm))
        Nothing -> ("builtin", "Builtin")
  in putText u <> putText m <> putText (occNameString occ)

encTyLit :: TyLit -> BB.Builder
encTyLit l = case l of
  NumTyLit i -> tag 0x01 <> putText (show i)
  StrTyLit fs -> tag 0x02 <> putText (unpackFS fs)
  CharTyLit c -> tag 0x03 <> varint (ord c)

-- | Visibility/specificity of a 'forall' binder as a stable byte,
-- derived from the public visibility predicates (never uniques).
putForAllFlag :: Spec.ForAllTyFlag -> BB.Builder
putForAllFlag fl
  | Spec.isVisibleForAllTyFlag fl = tag 0x01
  | Spec.isSpecifiedForAllTyFlag fl = tag 0x02
  | otherwise = tag 0x03

forAllFlagOf :: VarBndr Var Spec.ForAllTyFlag -> Spec.ForAllTyFlag
forAllFlagOf (Bndr _ fl) = fl

-- | 'FunTy' argument flag: the four 'TypeOrConstraint' combinations.
encFunArgFlag :: FunTyFlag -> BB.Builder
encFunArgFlag f = tag $ case f of
  FTF_T_T -> 0x01
  FTF_T_C -> 0x02
  FTF_C_T -> 0x03
  FTF_C_C -> 0x04

-- ------------------------------------------------------------ coercions

-- | Coercion encoder covering all 16 'Coercion' constructors
-- ('Refl', 'GRefl', 'TyConAppCo', 'AppCo', 'ForAllCo', 'FunCo',
-- 'CoVarCo', 'AxiomCo', 'UnivCo', 'SymCo', 'TransCo', 'SelCo',
-- 'LRCo', 'InstCo', 'KindCo', 'SubCo', 'HoleCo'): bound 'CoVar's are
-- De Bruijn, free 'CoVar's canonical by name, axiom rules by home
-- 'TyCon' ref or canonical triple.
encCo :: EncEnv -> Coercion -> BB.Builder
encCo ee co = case co of
  Refl t -> tag 0x30 <> encType ee t
  GRefl r t m -> tag 0x31 <> putRole r <> encType ee t <> encMCo ee m
  TyConAppCo r tc coArgs -> tag 0x32 <> putRole r <> encTyConCoRef ee tc <> encCos ee coArgs
  AppCo c1 c2 -> tag 0x33 <> encCo ee c1 <> encCo ee c2
  ForAllCo { fco_tcv = v, fco_visL = vl, fco_visR = vr, fco_kind = k, fco_body = b } ->
    tag 0x34 <> putForAllFlag vl <> putForAllFlag vr
    <> encCo (bindVar v ee) k <> encCo (bindVar v ee) b
  FunCo { fco_role = r, fco_afl = afl, fco_afr = afr, fco_mult = m, fco_arg = a, fco_res = res } ->
    tag 0x35 <> putRole r <> encFunArgFlag afl <> encFunArgFlag afr
    <> encCo ee m <> encCo ee a <> encCo ee res
  CoVarCo v -> case Map.lookup (getKey (varUnique v)) (eeLevels ee) of
    Just lvl -> tag 0x36 <> tag 0x00 <> varint (eeDepth ee - 1 - lvl)
    Nothing -> tag 0x36 <> tag 0x01 <> putText (tyVarExt v)
  AxiomCo rule coArgs -> tag 0x37 <> encAxiomRule ee rule <> encCos ee coArgs
  UnivCo { uco_prov = p, uco_role = r, uco_lty = l, uco_rty = rt, uco_deps = ds } ->
    tag 0x38 <> encProv p <> putRole r <> encType ee l <> encType ee rt <> encCos ee ds
  SymCo c -> tag 0x39 <> encCo ee c
  TransCo c1 c2 -> tag 0x3A <> encCo ee c1 <> encCo ee c2
  SelCo s c -> tag 0x3B <> encCoSel s <> encCo ee c
  LRCo lr c -> tag 0x3C <> encLR lr <> encCo ee c
  InstCo c t -> tag 0x3D <> encCo ee c <> encCo ee t
  KindCo c -> tag 0x3E <> encCo ee c
  SubCo c -> tag 0x3F <> encCo ee c
  HoleCo h -> tag 0x40 <> encCoHole ee h

encMCo :: EncEnv -> MCoercion -> BB.Builder
encMCo ee m = case m of
  MRefl -> tag 0x00
  MCo c -> tag 0x01 <> encCo ee c

encCos :: EncEnv -> [Coercion] -> BB.Builder
encCos ee coArgs = varint (length coArgs) <> mconcat (map (encCo ee) coArgs)

encTyConCoRef :: EncEnv -> TC.TyCon -> BB.Builder
encTyConCoRef ee tc =
  case Map.lookup (getKey (TC.tyConUnique tc)) (eeTyDeps ee) of
    Just (h, ti) -> putHash h <> varint ti
    Nothing -> putTyConExt tc

encAxiomRule :: EncEnv -> Axiom.CoAxiomRule -> BB.Builder
encAxiomRule ee rule = case rule of
  Axiom.BranchedAxiom coax _ ->
    tag 0x01 <> encTyConCoRef ee (Axiom.coAxiomTyCon coax)
  Axiom.UnbranchedAxiom coax ->
    tag 0x02 <> encTyConCoRef ee (Axiom.coAxiomTyCon coax)
  Axiom.BuiltInFamRew rw ->
    tag 0x03 <> putText (unpackFS (Axiom.bifrw_name rw))
    <> encTyConCoRef ee (Axiom.bifrw_fam_tc rw)
  Axiom.BuiltInFamInj inj ->
    tag 0x04 <> putText (unpackFS (Axiom.bifinj_name inj))
    <> encAxiomRule ee (Axiom.bifinj_axr inj)

encProv :: UnivCoProvenance -> BB.Builder
encProv p = case p of
  PhantomProv -> tag 0x01
  ProofIrrelProv -> tag 0x02
  PluginProv s -> tag 0x03 <> putText s

encCoSel :: CoSel -> BB.Builder
encCoSel s = case s of
  SelTyCon n r -> tag 0x01 <> varint n <> putRole r
  SelFun f -> tag 0x02 <> case f of
    SelMult -> tag 0x01
    SelArg -> tag 0x02
    SelRes -> tag 0x03
  SelForAll -> tag 0x03

encLR :: LeftOrRight -> BB.Builder
encLR lr = case lr of
  CLeft -> tag 0x01
  CRight -> tag 0x02

encCoHole :: EncEnv -> CoercionHole -> BB.Builder
encCoHole ee h = encVarRef ee (ch_co_var h)

-- ------------------------------------------------------------ TyCon hashing

-- | One hashed 'TyCon' SCC: unified @H_adt@ plus canonical slots.
data TyConSccHash = TyConSccHash
  { thAdt :: !Hash256
  , thSlots :: ![(TC.TyCon, Int)]
  , thUnfoldings :: ![(TC.TyCon, BS.ByteString)]
  }

instance Show TyConSccHash where
  show th =
    "TyConSccHash " ++ hash256Hex (thAdt th)
    ++ " [" ++ intercalate "," [tcOcc tc ++ "@" ++ show i | (tc, i) <- thSlots th] ++ "]"
    where
      tcOcc tc = occNameString (getOccName (TC.tyConName tc))

-- | Hash a module's 'TyCon's: partition into minimal Tarjan SCCs over
-- 'TyCon' free-variable edges, canonicalize kind/type variables to
-- De Bruijn indices, positional 'DataCon' tags, optional 'NominalTag'
-- salting. Returns SCCs in dependency order with the resolved map
-- (tyCon unique '->' @(H_adt, tyIdx)@) for downstream use.
hashTyConSccs
  :: HasherConfig
  -> Map Word64 (Hash256, Int)
  -> [TC.TyCon]
  -> Either String ([TyConSccHash], Map Word64 (Hash256, Int))
hashTyConSccs cfg upstream tcs = do
  let homeKeys = Set.fromList (map (getKey . TC.tyConUnique) tcs)
      nodes =
        [ (tc, getKey (TC.tyConUnique tc)
          , Set.toList (Set.intersection (tyConDepKeys tc) homeKeys))
        | tc <- tcs
        ]
      sccs = stronglyConnComp nodes
  go upstream [] sccs
  where
    go acc out [] = Right (reverse out, acc)
    go acc out (s : rest) = do
      let members = case s of
            AcyclicSCC tc -> [tc]
            CyclicSCC ms -> ms
      th <- hashTyConScc cfg acc members
      let acc' = insertTySlots acc (thAdt th) (thSlots th)
      go acc' (th : out) rest
    -- Total: explicit strict recursion over TyCon slots replacing
    -- the former 'Data.List.foldl'' site (identical map).
    insertTySlots m _ [] = m
    insertTySlots m h ((tc, i) : rest) =
      let m' = Map.insert (getKey (TC.tyConUnique tc)) (h, i) m
      in m' `seq` insertTySlots m' h rest

-- | Free 'TyCon' keys referenced by a 'TyCon' (kind, type-variable
-- kinds, 'DataCon' argument types).
tyConDepKeys :: TC.TyCon -> Set Word64
tyConDepKeys tc =
  Set.unions $
    [ tyKindKeys (TC.tyConKind tc)
    , Set.unions [ tyKindKeys (varType tv) | tv <- TC.tyConTyVars tc ]
    ]
    ++ [ dataConDepKeys dc
       | dcs <- [TC.tyConDataCons_maybe tc]
       , Just cons <- [dcs]
       , dc <- cons
       ]

tyKindKeys :: Type -> Set Word64
tyKindKeys = go Set.empty
  where
    go bound t = case t of
      TyVarTy v
        | getKey (varUnique v) `Set.member` bound -> Set.empty
        | otherwise -> Set.empty
      -- Free term-level type variables are never 'TyCon' edges.
      AppTy a b -> go bound a `Set.union` go bound b
      TyConApp tc args ->
        Set.insert (getKey (TC.tyConUnique tc)) (Set.unions (map (go bound) args))
      ForAllTy b body -> go (Set.insert (getKey (varUnique (binderVar b))) bound) body
      FunTy { ft_mult = m, ft_arg = a, ft_res = r } ->
        go bound m `Set.union` go bound a `Set.union` go bound r
      LitTy _ -> Set.empty
      CastTy ty _ -> go bound ty
      CoercionTy _ -> Set.empty

dataConDepKeys :: DC.DataCon -> Set Word64
dataConDepKeys dc =
  Set.unions $
    [ tyKindKeys (varType v)
    | v <- DC.dataConUnivTyVars dc ++ DC.dataConExTyCoVars dc ]
    ++ map (tyKindKeysWith (conBound dc) . scaledThing) (DC.dataConOrigArgTys dc)
  where
    conBound d =
      Set.fromList
        (map (getKey . varUnique)
          (DC.dataConUnivTyVars d ++ DC.dataConExTyCoVars d))
    tyKindKeysWith bound t = case t of
      TyVarTy v
        | getKey (varUnique v) `Set.member` bound -> Set.empty
        | otherwise -> Set.empty
      AppTy a b -> tyKindKeysWith bound a `Set.union` tyKindKeysWith bound b
      TyConApp tc args ->
        Set.insert (getKey (TC.tyConUnique tc)) (Set.unions (map (tyKindKeysWith bound) args))
      ForAllTy b body ->
        tyKindKeysWith (Set.insert (getKey (varUnique (binderVar b))) bound) body
      FunTy { ft_mult = m, ft_arg = a, ft_res = r } ->
        tyKindKeysWith bound m `Set.union` tyKindKeysWith bound a `Set.union` tyKindKeysWith bound r
      LitTy _ -> Set.empty
      CastTy ty _ -> tyKindKeysWith bound ty
      CoercionTy _ -> Set.empty

-- Note [Fail-closed WL indexing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The Weisfeiler-Lehman canonicalizer addresses members by position
-- in @[0 .. k-1]@. List indexing ('!!') is banned (INV-QUAL-004
-- partial Prelude): every position list is materialized once into a
-- 'Map Int' ('posMap') and read back through 'lookupPos', which
-- returns a deterministic default for out-of-range positions instead
-- of crashing. All callers range over @[0 .. k-1]@, so the defaults
-- never fire on reachable inputs and canonical hashes are unchanged;
-- an out-of-range index (a caller bug) degrades to a stable order,
-- never an exception.
--
-- | Total positional lookup over a dense position list. Out-of-range
-- positions return the default. See Note [Fail-closed WL indexing].
lookupPos :: a -> Map Int a -> Int -> a
lookupPos def m i = Map.findWithDefault def i m

-- | Materialize a position list for total lookup.
posMap :: [a] -> Map Int a
posMap xs = Map.fromList (zip [0 ..] xs)

-- | 1D Weisfeiler-Lehman color refinement over the directed
-- intra-SCC call multigraph. Returns declaration positions sorted by
-- @(finalColor, preHash)@ (stable by position). Positions sharing
-- both color and 'preHash' are structurally symmetric and need the
-- permutation search in 'resolveSccOrder'.
-- See Note [Fail-closed WL indexing].
wlCanonicalOrder :: [BS.ByteString] -> [[Int]] -> [Int]
wlCanonicalOrder preHashes outEdges =
  let colors = wlColors preHashes outEdges
      colorAt = lookupPos (-1) (posMap colors)
      hashAt = lookupPos BS.empty (posMap preHashes)
  in sortBy (comparing (\i -> (colorAt i, hashAt i))) [0 .. length preHashes - 1]

-- | 1D WL colors to fixpoint (bounded by member count).
-- See Note [Fail-closed WL indexing].
wlColors :: [BS.ByteString] -> [[Int]] -> [Int]
wlColors preHashes outEdges = go (replicate k 0) 0
  where
    k = length preHashes
    hashAt = lookupPos BS.empty (posMap preHashes)
    edgeAt = lookupPos [] (posMap outEdges)
    go colors it
      | it >= k = colors
      | otherwise =
          let colorAt = lookupPos (-1) (posMap colors)
              sig i = (hashAt i, sortBy compare (map colorAt (edgeAt i)))
              -- Signatures computed once per round and shared by the
              -- ranking and the recoloring (the old version evaluated
              -- 'sig' twice per member per round).
              sigs = map sig [0 .. k - 1]
              uniqSigs = Set.toList (Set.fromList sigs)
              rank = Map.fromList (zip uniqSigs [0 ..])
              colors' = map (\s -> Map.findWithDefault (-1) s rank) sigs
          in if colors' == colors then colors else go colors' (it + 1)

-- | Resolve canonical slot order for one SCC: WL base order plus
-- lexicographic permutation canonicalization over exactly tied
-- blocks (symmetric mutual recursion such as @ping@/@pong@). Blocks
-- larger than 8 refuse loudly rather than risk an order-dependent
-- hash. The encoder callback receives the ordered member uniques and
-- the (unique '->' slot) map and returns final encodings in slot
-- order.
resolveSccOrder
  :: [Word64]
  -> [BS.ByteString]
  -> [[Int]]
  -> ([Word64] -> Map Word64 Int -> [BS.ByteString])
  -> Either String ([Word64], [BS.ByteString])
resolveSccOrder uniqs preHashes outEdges encodeFinal = do
  let k = length uniqs
      colors = wlColors preHashes outEdges
      -- See Note [Fail-closed WL indexing].
      colorAt = lookupPos (-1) (posMap colors)
      hashAt = lookupPos BS.empty (posMap preHashes)
      baseOrder = sortBy (comparing (\i -> (colorAt i, hashAt i))) [0 .. k - 1]
      groups = groupTies baseOrder
      groupTies [] = []
      groupTies (i : is) =
        let (tied, rest) = span (\j -> colorAt j == colorAt i && hashAt j == hashAt i) is
        in (i : tied) : groupTies rest
  finalOrder <- searchGroups groups baseOrder
  let orderedU = map uniqAt finalOrder
      idxMap = Map.fromList (zip orderedU [0 ..])
      encs = encodeFinal orderedU idxMap
  return (orderedU, encs)
  where
    -- Total member lookup shared by the result and the permutation
    -- scorer. See Note [Fail-closed WL indexing].
    uniqAt = lookupPos 0 (posMap uniqs)
    searchGroups [] order = Right order
    searchGroups (g : gs) order
      | length g <= 1 = searchGroups gs order
      | length g > 8 =
          Left ("resolveSccOrder: symmetric block of " ++ show (length g)
            ++ " members exceeds permutation canonicalization bound")
      | otherwise =
          -- The block set is built once per group, not per candidate
          -- permutation.
          let inBlock = Set.fromList g
              cands = [ replaceBlock order inBlock g p | p <- permutations g ]
              scored = [(encsOf c, c) | c <- cands]
              (_, best) = minimumBy (comparing fst) scored
          in searchGroups gs best
    -- Tied groups are contiguous in the sorted order; splice the
    -- permutation over the block, preserving the surrounding order.
    replaceBlock order inBlock g p =
      let (pre, rest) = span (`Set.notMember` inBlock) order
          post = drop (length g) rest
      in pre ++ p ++ post
    encsOf cand =
      let orderedC = map uniqAt cand
      in encodeFinal orderedC (Map.fromList (zip orderedC [0 ..]))

-- | Hash one 'TyCon' SCC with the WL pipeline shared with values.
hashTyConScc
  :: HasherConfig -> Map Word64 (Hash256, Int) -> [TC.TyCon] -> Either String TyConSccHash
hashTyConScc _ _ [] = Left "hashTyConScc: empty SCC"
hashTyConScc cfg tyDeps members@(tc0 : _) = do
  let base = (emptyEnv cfg) { eeTyDeps = tyDeps }
      k = length members
      uniqs = map (getKey . TC.tyConUnique) members
      memberKeys = Set.fromList uniqs
      tmpMembers = Map.fromList (zip uniqs [0 ..])
      preEnv = base { eeMembers = tmpMembers, eePreHash = True }
      preHashes = [ buildStrict (encTyCon preEnv tc) | tc <- members ]
      outEdges =
        [ [ posOf key | key <- tyConEdgeKeys memberKeys tc ]
        | tc <- members
        ]
      -- Positional lookup through the shared slot map: the old
      -- version scanned the zipped member list per edge (quadratic
      -- in the SCC size). Out-of-range keys take the total default
      -- (see Note [Fail-closed WL indexing]); 'tyConEdgeKeys' only
      -- emits member keys, so the default never fires (W287g07).
      posOf key = Map.findWithDefault (length uniqs) key tmpMembers
      encodeFinal orderedU idxMap =
        [ buildStrict (encTyCon (base { eeMembers = idxMap, eePreHash = False }) tc)
        | u <- orderedU
        , tc <- [memberBy u]
        ]
      -- Member lookup through a shared map: the old version scanned
      -- the member list per slot (quadratic across permutations and
      -- slots). Total default is the first member (W287g07; see
      -- Note [Fail-closed WL indexing]): slot keys come from
      -- 'resolveSccOrder' over exactly these members, so the
      -- default never fires on reachable inputs.
      memberMap = Map.fromList [(getKey (TC.tyConUnique tc), tc) | tc <- members]
      memberBy u = Map.findWithDefault tc0 u memberMap
  (orderedU, finalEncs) <- resolveSccOrder uniqs preHashes outEdges encodeFinal
  let digest = sccDigest 0x02 cfg k finalEncs
  return TyConSccHash
    { thAdt = digest
    , thSlots = zip [memberBy u | u <- orderedU] [0 ..]
    , thUnfoldings = zip [memberBy u | u <- orderedU] finalEncs
    }

-- | Intra-SCC 'TyCon' edge keys (no binder tracking needed: no binder
-- binds a 'TyCon').
tyConEdgeKeys :: Set Word64 -> TC.TyCon -> [Word64]
tyConEdgeKeys members tc =
  concatMap (typeTyConKeys members)
    (TC.tyConKind tc
     : [varType tv | tv <- TC.tyConTyVars tc]
     ++ concat
          [ map scaledThing (DC.dataConOrigArgTys dc)
          | Just cons <- [TC.tyConDataCons_maybe tc]
          , dc <- cons
          ])

typeTyConKeys :: Set Word64 -> Type -> [Word64]
typeTyConKeys members ty = go ty []
  where
    -- Difference-list collector (see 'exprMemberKeys'): identical
    -- emission order to the old @(++)@ version, linear cost.
    go t rest = case t of
      TyVarTy _ -> rest
      AppTy a b -> go a (go b rest)
      TyConApp tc args ->
        (if getKey (TC.tyConUnique tc) `Set.member` members
          then (getKey (TC.tyConUnique tc) :)
          else id)
        (foldr (\a r -> go a r) rest args)
      ForAllTy _ body -> go body rest
      FunTy { ft_mult = m, ft_arg = a, ft_res = r } -> go m (go a (go r rest))
      LitTy _ -> rest
      CastTy inner _ -> go inner rest
      CoercionTy _ -> rest

-- ------------------------------------------------------------ value SCC hashing

-- | One hashed value SCC: unified @H_sem@ plus canonical slots,
-- per-member canonical unfoldings and symbol rows.
data SccHash = SccHash
  { shSem :: !Hash256
  , shMembers :: ![(Var, Int)]
  , shUnfoldings :: ![(Var, BS.ByteString)]
  , shSymbols :: ![SymbolEntry]
  }

-- | Inline trivial top-level variable aliases (@b = Var v@) and drop the
-- alias binders. GHC's desugarer floats one dictionary binding per use
-- site into the top-level @Rec@ group (@$dEq_1 = $dEq_2@,
-- @$dEq_2 = $fEqInt@), and which alias a given function mentions depends
-- on source declaration order (@evenN@-first grabs a different @$dEq@
-- than @oddN@-first). Substituting the transitive target everywhere
-- keeps @H_sem@ declaration-order invariant. Self-referential and cyclic
-- aliases are left untouched.
inlineTopAliases :: [(Var, CoreExpr)] -> [(Var, CoreExpr)]
inlineTopAliases flat =
  let aliasTgt = Map.fromList [(getKey (varUnique b), v) | (b, Var v) <- flat]
      -- Ultimate replacement variable for an alias binder ('Nothing'
      -- when the key is not an alias or the chain cycles).
      resolveVar :: Var -> Maybe Var
      resolveVar v0
        | Map.notMember (getKey (varUnique v0)) aliasTgt = Nothing
        | otherwise = go v0 Set.empty
        where
          go cur seen =
            let k = getKey (varUnique cur)
            in case Map.lookup k aliasTgt of
              Nothing -> Just cur
              Just nxt
                | getKey (varUnique nxt) == k -> Nothing
                | k `Set.member` seen -> Nothing
                | otherwise -> go nxt (Set.insert k seen)
      sub = Map.fromList
        [(getKey (varUnique b), w) | (b, Var _) <- flat, Just w <- [resolveVar b]]
      subst = substTopAlias sub
  in [(b, subst rhs) | (b, rhs) <- flat, Map.notMember (getKey (varUnique b)) sub]

-- | Substitute inlined alias targets for variable references. Binders
-- are never renamed (uniques are globally distinct, so no capture is
-- possible); types and coercions contain no term aliases.
substTopAlias :: Map Word64 Var -> CoreExpr -> CoreExpr
substTopAlias sub = go
  where
    sv v = fromMaybe v (Map.lookup (getKey (varUnique v)) sub)
    go (Var v) = Var (sv v)
    go (Lit l) = Lit l
    go (App f a) = App (go f) (go a)
    go (Lam b body) = Lam b (go body)
    go (Let b body) = Let (goB b) (go body)
    go (Case s b t alts) = Case (go s) b t (map goA alts)
    go (Cast x co) = Cast (go x) co
    go (Tick ti x) = Tick (goT ti) (go x)
    go (Type t) = Type t
    go (Coercion co) = Coercion co
    goB (NonRec b rhs) = NonRec b (go rhs)
    goB (Rec prs) = Rec [(b, go rhs) | (b, rhs) <- prs]
    goA (Alt c bs rhs) = Alt c bs (go rhs)
    goT (Breakpoint u bid fvs) = Breakpoint u bid (map sv fvs)
    goT ti = ti

-- | Hash one module's 'CoreProgram': flatten top-level binds
-- (splitting oversized @Rec@ groups), partition into minimal Tarjan
-- SCCs over home-module free-variable edges, then hash SCCs in
-- dependency order so every cross-SCC reference resolves to an
-- already-hashed @(H_dep, projIdx)@. Returns SCCs in dependency order
-- plus the extended value map for downstream modules.
hashValueSccs
  :: HasherConfig
  -> Map Word64 (Hash256, Int)
  -> Map Word64 (Hash256, Int)
  -> Map Word64 (Hash256, Int, Int)
  -> CoreProgram
  -> Either String ([SccHash], Map Word64 (Hash256, Int))
hashValueSccs cfg valDeps tyDeps dataDeps prog = do
  let flat = inlineTopAliases (concatMap flatten prog)
      homeKeys = Set.fromList (map (getKey . varUnique . fst) flat)
      nodes =
        [ (pair, getKey (varUnique (fst pair))
          , filter (`Set.member` homeKeys) (exprMemberKeys homeKeys (snd pair)))
        | pair <- flat
        ]
      sccs = stronglyConnComp nodes
      parts = map (\s -> case s of
        AcyclicSCC one -> [one]
        CyclicSCC ms -> ms) sccs
      -- Each part annotated once with its member set and its
      -- intra-module dependency keys: the old loop recomputed both
      -- (plus a full free-variable traversal per member) on every
      -- round.
      annotated =
        [ let inside = Set.fromList (map (getKey . varUnique . fst) ms)
          in (inside, depKeys inside ms, ms)
        | ms <- parts
        ]
      depKeys inside ms =
        [ k
        | (_, rhs) <- ms
        , k <- exprMemberKeys homeKeys rhs
        , k `Set.member` homeKeys
        , k `Set.notMember` inside
        ]
  kahn cfg tyDeps dataDeps homeKeys valDeps id annotated
  where
    flatten (NonRec b rhs) = [(b, rhs)]
    flatten (Rec pairs) = pairs

-- | Kahn over the SCC DAG: hash every part whose intra-module deps
-- are all resolved, extending the map, until no parts remain. Parts
-- that become ready together are independent, so processing order
-- cannot affect any hash.
--
-- The output accumulator is a difference list: the old version kept
-- it newest-first with @reverse ths ++ out@ and reversed once at the
-- end (copying the whole prefix per round). Composing segments
-- yields the identical dependency order in linear time.
kahn
  :: HasherConfig
  -> Map Word64 (Hash256, Int)
  -> Map Word64 (Hash256, Int, Int)
  -> Set Word64
  -> Map Word64 (Hash256, Int)
  -> ([SccHash] -> [SccHash])
  -> [(Set Word64, [Word64], [(Var, CoreExpr)])]
  -> Either String ([SccHash], Map Word64 (Hash256, Int))
kahn _ _ _ _ acc out [] = Right (out [], acc)
kahn cfg tyDeps dataDeps homeKeys acc out remaining =
  let resolved = Map.keysSet acc
      ready (_, deps, _) = all (`Set.member` resolved) deps
      (readyNow, rest) = partition ready remaining
  in case readyNow of
    [] -> Left "hashValueSccs: SCC dependency cycle (impossible over SCC DAG)"
    _ -> do
      ths <- mapM (hashValueScc cfg acc tyDeps dataDeps . partOf) readyNow
      let acc' = insertSccHashes acc ths
      kahn cfg tyDeps dataDeps homeKeys acc' (out . (ths ++)) rest
  where
    partOf (_, _, ms) = ms
    -- Total: explicit strict recursions over SCC member slots
    -- replacing the former 'Data.List.foldl'' sites (identical map).
    insertSccHashes m [] = m
    insertSccHashes m (th : rest) =
      let m' = insertMembers m (shSem th) (shMembers th)
      in m' `seq` insertSccHashes m' rest
    insertMembers m2 _ [] = m2
    insertMembers m2 h ((b, i) : rest) =
      let m2' = Map.insert (getKey (varUnique b)) (h, i) m2
      in m2' `seq` insertMembers m2' h rest

-- | Hash one value SCC with SelfEdge preHash, WL ordering and
-- MutualRef final encoding.
hashValueScc
  :: HasherConfig
  -> Map Word64 (Hash256, Int)
  -> Map Word64 (Hash256, Int)
  -> Map Word64 (Hash256, Int, Int)
  -> [(Var, CoreExpr)]
  -> Either String SccHash
hashValueScc _ _ _ _ [] = Left "hashValueScc: empty SCC"
hashValueScc cfg valDeps tyDeps dataDeps members@(mb0 : _) = do
  let base = (emptyEnv cfg)
        { eeValDeps = valDeps, eeTyDeps = tyDeps, eeDataDeps = dataDeps }
      k = length members
      uniqs = map (getKey . varUnique . fst) members
      memberKeys = Set.fromList uniqs
      tmpMembers = Map.fromList (zip uniqs [0 ..])
      preEnv = base { eeMembers = tmpMembers, eePreHash = True }
      preHashes =
        [ buildStrict (encMember preEnv b rhs) | (b, rhs) <- members ]
      outEdges =
        [ [ posOf key | key <- exprMemberKeys memberKeys rhs ]
        | (_, rhs) <- members
        ]
      -- Positional lookup through the shared slot map: the old
      -- version scanned the zipped member list per edge (quadratic
      -- in the SCC size). The out-of-range default is unchanged.
      posOf key = Map.findWithDefault (length uniqs) key tmpMembers
      encodeFinal orderedU idxMap =
        [ buildStrict (encMember (base { eeMembers = idxMap, eePreHash = False }) b rhs)
        | u <- orderedU
        , (b, rhs) <- [memberBy u]
        ]
      -- Member lookup through a shared map: the old version scanned
      -- the member list per slot (quadratic across permutations and
      -- slots). Total default is the first member (W287g07; see
      -- Note [Fail-closed WL indexing]): slot keys come from
      -- 'resolveSccOrder' over exactly these members, so the
      -- default never fires on reachable inputs.
      memberMap = Map.fromList [(getKey (varUnique b), (b, rhs)) | (b, rhs) <- members]
      memberBy u = Map.findWithDefault mb0 u memberMap
  (orderedU, finalEncs) <- resolveSccOrder uniqs preHashes outEdges encodeFinal
  let orderedBR = [memberBy u | u <- orderedU]
      -- 'finalEncs' already run in canonical slot order.
      digest = sccDigest 0x03 cfg k finalEncs
      slots = zip orderedBR [0 ..]
      syms = concat
        [ collectMemberSyms digest b i rhs
        | ((b, rhs), i) <- slots
        ]
  return SccHash
    { shSem = digest
    , shMembers = [(b, i) | ((b, _), i) <- slots]
    , shUnfoldings = [(b, e) | ((b, _), e) <- zip orderedBR finalEncs]
    , shSymbols = syms
    }

-- | Member encoding: binder type then RHS (binder identity is the
-- slot, never a name). The binder's top-level @forall@ variables are
-- bound for the RHS traversal too, so polymorphic bodies stay
-- renaming-invariant (the type encoding and the body share one
-- level assignment).
encMember :: EncEnv -> Var -> CoreExpr -> BB.Builder
encMember ee b rhs =
  encType ee (varType b) <> encExpr (bindForAllTyVars (varType b) ee) rhs

-- | Bind the leading @forall@ variables of a binder type (binder
-- order), so term-level 'Type'/'Coercion' nodes mentioning them
-- encode as De Bruijn indices.
bindForAllTyVars :: Type -> EncEnv -> EncEnv
bindForAllTyVars t ee = case t of
  ForAllTy b body -> bindForAllTyVars body (bindVar (binderVar b) ee)
  _ -> ee

-- ------------------------------------------------------------ symbols

-- | Raw span row: (file, line1, col1, line2, col2).
type RawSpan = (String, Int, Int, Int, Int)

-- | Collect 'SourceNote' spans anywhere inside a member RHS.
--
-- Difference-list collector (see 'exprMemberKeys'): identical
-- emission order to the old @(++)@ version, linear cost.
collectSpans :: CoreExpr -> [RawSpan]
collectSpans expr = go expr []
  where
    go (Var _) rest = rest
    go (Lit _) rest = rest
    go (App f a) rest = go f (goA a rest)
    go (Lam _ body) rest = go body rest
    go (Let b body) rest = goB b (go body rest)
    go (Case s _ _ alts) rest = go s (foldr (\a r -> goA' a r) rest alts)
    go (Cast x _) rest = go x rest
    go (Tick ti x) rest = tickSpan ti (go x rest)
    go (Type _) rest = rest
    go (Coercion _) rest = rest
    goA (Type _) rest = rest
    goA (Coercion _) rest = rest
    goA e rest = go e rest
    goB (NonRec _ rhs) rest = go rhs rest
    goB (Rec prs) rest = foldr (\(_, rhs) r -> go rhs r) rest prs
    goA' (Alt _ _ rhs) rest = go rhs rest
    tickSpan (SourceNote sp _) rest = spanRow sp : rest
    tickSpan _ rest = rest
    spanRow sp =
      ( unpackFS (srcSpanFile sp)
      , srcSpanStartLine sp, srcSpanStartCol sp
      , srcSpanEndLine sp, srcSpanEndCol sp
      )

-- | Symbol rows for one member slot.
collectMemberSyms :: Hash256 -> Var -> Int -> CoreExpr -> [SymbolEntry]
collectMemberSyms h b i rhs =
  let n = varName b
      occ = getOccName n
      (u, m) = case nameModule_maybe n of
        Just mm -> (Unit.unitString (Unit.moduleUnit mm), moduleNameString (Unit.moduleName mm))
        Nothing -> ("unknown", "Unknown")
      cc = costCenterIdFor h i
  in [ SymbolEntry
         { symCostCenterId = cc
         , symUnit = u
         , symModule = m
         , symOcc = occNameString occ
         , symNs = nameSpaceTag (occNameSpace occ)
         , symFile = f
         , symLine1 = l1, symCol1 = c1, symLine2 = l2, symCol2 = c2
         , symSem = h
         , symProj = i
         }
     | (f, l1, c1, l2, c2) <- collectSpans rhs
     ]

-- ------------------------------------------------------------ OptFacts

-- | Synthesize manifest 'SemOptFacts' from a member RHS and its
-- canonical unfolding bytes. Only manifest facts are reported:
-- pre-simplifier unknowns stay empty, never fabricated.
synthOptFacts :: CoreExpr -> BS.ByteString -> SemOptFacts
synthOptFacts rhs unfolding = SemOptFacts
  { factArity = manifestArity rhs
  , factIsWhnf = isWhnfRhs rhs
  , factOneShotArgs = []
  , factStrictArgs = []
  , factCprTag = Nothing
  , factInlineSize = BS.length unfolding
  }

manifestArity :: CoreExpr -> Int
manifestArity = go 0
  where
    go n (Lam b body)
      | isId b = go (n + 1) body
      | otherwise = go n body
    go n (Tick _ x) = go n x
    go n _ = n
    -- Term-level binders only; type/coercion lambdas are not arity.

isWhnfRhs :: CoreExpr -> Bool
isWhnfRhs e = case e of
  Lam {} -> True
  Lit {} -> True
  Type {} -> True
  Tick _ x -> isWhnfRhs x
  _ -> False

-- | Encode one 'TyCon': kind, De Bruijn type-variable binders,
-- positional 'DataCon's, optional 'NominalTag' salt. Intra-SCC
-- 'TyCon' references use 'SelfEdge'/'MutualRef' via the member map
-- (shared with value encoding tags).
encTyCon :: EncEnv -> TC.TyCon -> BB.Builder
encTyCon ee tc =
  tag 0x50 <> encType full (TC.tyConKind tc)
  <> varint nTv
  <> encTvKinds ee tvs
  <> varint (length cons)
  <> mconcat (zipWith (encDataCon ee full) [0 ..] cons)
  <> nominalSalt (eeCfg ee) tc
  where
    tvs = TC.tyConTyVars tc
    nTv = length tvs
    full = bindVars tvs ee
    cons = maybe [] id (TC.tyConDataCons_maybe tc)

-- | Type-variable kinds encoded progressively: a later variable's
-- kind may mention an earlier variable, which must encode as a De
-- Bruijn index, never by (renamable) name.
encTvKinds :: EncEnv -> [Var] -> BB.Builder
encTvKinds ee0 = go ee0
  where
    go _ [] = mempty
    go env (v : rest) = encType env (varType v) <> go (bindVar v env) rest

-- | One 'DataCon' at its positional tag: universe binder kinds,
-- existential variables (count, kinds, then bound for the argument
-- types), original argument types. Existentials were previously
-- unbound, so renaming one changed @H_adt@ (alpha miss) and two
-- constructors differing only in an existential kind collided.
encDataCon :: EncEnv -> EncEnv -> Int -> DC.DataCon -> BB.Builder
encDataCon _ee full pos dc =
  let univ = DC.dataConUnivTyVars dc
      exs = DC.dataConExTyCoVars dc
      (univB, uEnv) = goKinds full univ
      (exB, exBnd) = goKinds uEnv exs
      args = DC.dataConOrigArgTys dc
  in tag 0x51 <> varint pos <> varint (length args)
     <> varint (length univ) <> univB
     <> varint (length exs) <> exB
     <> mconcat (map (encScaledArg exBnd) args)
  where
    goKinds env0 = go env0
      where
        go env [] = (mempty, env)
        go env (v : rest) =
          let (restB, env') = go (bindVar v env) rest
          in (encType env (varType v) <> restB, env')

-- | A 'DataCon' argument with its multiplicity: both affect identity.
encScaledArg :: EncEnv -> Scaled Type -> BB.Builder
encScaledArg ee s = tag 0x54 <> encType ee (scaledMult s) <> encType ee (scaledThing s)

-- | Opt-in nominal salt: mix the qualified @Module.TyCon@ name into
-- @H_adt@ for human-locked boundary types only.
nominalSalt :: HasherConfig -> TC.TyCon -> BB.Builder
nominalSalt cfg tc =
  let n = TC.tyConName tc
      qual = case nameModule_maybe n of
        Just m -> moduleNameString (Unit.moduleName m) ++ "." ++ occNameString (getOccName n)
        Nothing -> occNameString (getOccName n)
  in if qual `Set.member` hcNominalTags cfg
    then tag 0x52 <> putText qual
    else tag 0x53
