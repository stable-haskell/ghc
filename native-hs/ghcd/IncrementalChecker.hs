{-# LANGUAGE CPP #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Wave 1\/1b\/2 incremental checker with the @H_sig@ early-cutoff
-- firewall (PRD Part I Slice 2).
--
-- Three hashes with disjoint roles (PRD @0): 'SymId' is the stable symbol
-- identity; 'HSig' is the interface early-cutoff hash (exported signature,
-- elaborated kind\/forall visibility, 'FixityEnv', 'TyCon'\/@Class@
-- headers); 'HSem' is the transitive pre-inlining body hash. A body-only
-- edit behind a valid cut-point re-checks only its own 'DeclSCC': @0@
-- downstream re-typechecks unless 'HSig' changed.
--
-- Propagation rules (normative, PRD @3.2): header edit -> Wave 1 reseal +
-- cone; splice edit -> Wave 1b re-stage; signature-frozen RHS edit ->
-- single 'DeclSCC'; unannotated edit -> inferred cone over the full graph;
-- instance\/family edit -> exact coherence-footprint intersection;
-- @COMPLETE@ edit -> coverage recheck only; comment edit -> @H_sem@-equal
-- short-circuit, no recheck.
--
-- Note [SHA-256 OS crypto]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- Both content hashes ('HSig', 'HSem') are SHA-256 digests over canonical
-- byte streams, computed with standard OS crypto only: CommonCrypto
-- @CC_SHA256@ on macOS (in @libSystem@, zero extra linker flags) and
-- OpenSSL @SHA256@ on Linux (link with @-lcrypto@, see @ghcd-lsp.cabal@).
-- No hand-written crypto. 'String' inputs are encoded with the total
-- pure-Haskell 'utf8Bytes' encoder; Haskell 'Char' values in the surrogate
-- range (which have no strict UTF-8 encoding) hash as deterministic 3-byte
-- sequences, so 'sha256String' is total and equal strings always agree.
-- Digests are 'Hash256' (four big-endian 'Word64's) rendered as lowercase
-- hex by 'hsigHex'\/'hsemHex'.
--
-- Note [SCC hashing]
-- ~~~~~~~~~~~~~~~~~~
-- The caller->callee graph is partitioned with
-- 'Data.Graph.stronglyConnComp' into 'DeclSCC's. Each declaration hashes
-- with 'hashDeclSem': occurrences of callees in the same SCC hash via
-- canonical SCC-local De Bruijn indices (member names sorted,
-- @name -> 0..k-1@, so a self-edge is @SelfRef 0@), which means
-- self-recursive (@f -> f@) and mutually recursive (@even \<-> odd@)
-- bindings hash without forcing each other and can never diverge
-- (@<<loop>>@, P6-3). Occurrences of callees outside the SCC embed the
-- callee's already-sealed 'HSem' hex (@ExtRef@); unknown names embed as
-- @Missing@. Payloads never embed raw declaration order: member indices
-- come from sorted names and reference lists are sorted, so hashing is
-- independent of input declaration order. SCCs seal bottom-up with
-- 'hashSccSet', a strict worklist fold over the condensation DAG
-- ('Data.Map.Strict' environments, 'Data.Sequence' queue, every inserted
-- hash forced with 'seq'); there is no lazy knot. The exported 'hashHSem'
-- is the singleton projection of the same core (the declaration alone
-- forms its SCC, so its self-edges are @SelfRef 0@ and every other callee
-- resolves through the supplied environment).
--
-- Note [Cone recomputation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- A body edit reseals more than one declaration: the edited declaration's
-- whole 'DeclSCC' plus the transitive caller cone must rehash bottom-up,
-- otherwise stored 'HSem's of callers would disagree with their callees.
-- 'recomputeCone' (used by 'applyBodyEdit') finds that set with
-- 'callerConeSccs' over the reverse condensation edges and reseals it with
-- 'hashSccSet', so every stored 'HSem' stays consistent. Transitive callers
-- by name come from 'conesFrom', which builds the reverse-callee map once
-- and walks it with a 'Data.Sequence' worklist: @O(V + E)@ with no
-- per-vertex full-map scans and no @++@ accumulation. The edited root
-- itself is excluded from its own cone (callers only); use sites union the
-- root back in explicitly.
module IncrementalChecker
  ( -- * Identity vs content hashes
    UnitIdHash (..)
  , ModSymIdx (..)
  , NameSpaceTag (..)
  , OccStrIdx (..)
  , SymId (..)
  , DefKey
  , Hash256 (..)
  , HSig (..)
  , HSem (..)
  , hsigHex
  , hsemHex
    -- * Slice 7 multi-module dirty propagation
  , ModGraph (..)
  , buildModGraph
  , modDependents
  , multiDirtyModules
    -- * Slice 9 interface-ABI invalidation
  , abiFingerprint
  , abiFingerprintDecls
  , contentFingerprint
  , planAbiInvalidation
    -- * INV-COMP-008 epoch fingerprints (w183 unified ghcd)
  , epochFingerprint
  , diagCacheKey
  , isDiagCacheStale
  , DiagCacheVerdict (..)
  , isWellFormedDiagKey
  , classifyDiagCache
  , diagCacheStaleVerdict
    -- * Safe rename invalidation (w279)
  , planRenameInvalidation
  , renameDecls
  , renameCallPairs
  , renameWord
    -- * Provably-unused imports (w281 quick fixes)
  , unusedImportsOf
    -- * Declarations and worlds
  , SigStatus (..)
  , Decl (..)
  , World (..)
  , buildWorld
  , lookupDecl
    -- * Hashers
  , hashHSig
  , normBody
  , hashHSem
  , hsSigOf
  , hsSemOf
    -- * Wave 2 cut-points and propagation
  , isCutPoint
  , EditEffect (..)
  , applyBodyEdit
  , applyCommentEdit
  , applyFixityEdit
  , applyInstanceEdit
  , applyCompleteEdit
  , inferredCone
  , coherenceHit
    -- * Two-stage facts
  , InlinePragma (..)
  , Wave2SigFacts (..)
  , WorkerTier (..)
  , LoweredPerfFacts (..)
  , stageA
  , stageB
  , hoverStageA
  , upgradeHover
    -- * Wave 1b splice staging
  , SpliceOutcome (..)
  , stageSplice
    -- * Fixity environment (reused from GreenCst)
  , Assoc (..)
  , FixityEnv
  , defaultFixity
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import Data.Bits ((.&.), (.|.), shiftR)
import Data.Char (isAlpha, isAlphaNum, isSpace, ord)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List (isPrefixOf, sort)
import Data.Maybe (fromMaybe)
import Data.Word (Word8, Word32, Word64)
import Foreign (Ptr)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (peekArray, pokeArray)
import System.IO.Unsafe (unsafeDupablePerformIO)

import GreenCst (Assoc (..), FixityEnv, defaultFixity)

-- ------------------------------------------------------------ identity

-- | Stable symbol identity (PRD @0). Independent of every content hash:
-- it survives edits that change a body's signature or unfolding.
newtype UnitIdHash = UnitIdHash Word64 deriving (Eq, Ord, Show)
newtype ModSymIdx = ModSymIdx Word64 deriving (Eq, Ord, Show)
newtype NameSpaceTag = NameSpaceTag Word64 deriving (Eq, Ord, Show)
newtype OccStrIdx = OccStrIdx Word64 deriving (Eq, Ord, Show)

data SymId = SymId
  { symUnit :: !UnitIdHash
  , symMod :: !ModSymIdx
  , symNS :: !NameSpaceTag
  , symOcc :: !OccStrIdx
  } deriving (Eq, Ord, Show)

-- | Definition key: stable symbol identity across edits, never @H_sem@.
type DefKey = SymId

-- ------------------------------------------------------------ content

-- | SHA-256 digest as four big-endian words. See Note [SHA-256 OS crypto].
data Hash256 = Hash256 !Word64 !Word64 !Word64 !Word64
  deriving (Eq, Ord, Show)

-- | Interface early-cutoff hash: exported signature + kind\/forall
-- elaboration + fixity + header. The Wave-2 firewall.
newtype HSig = HSig Hash256 deriving (Eq, Ord, Show)

-- | Transitive pre-inlining body hash: callers embed callees' hashes.
newtype HSem = HSem Hash256 deriving (Eq, Ord, Show)

-- | Lowercase hex rendering of a digest. See Note [SHA-256 OS crypto].
hash256Hex :: Hash256 -> String
hash256Hex (Hash256 a b c d) = concatMap wordHex [a, b, c, d]
  where
    wordHex w = [hexDig ((w `shiftR` s) .&. 0xF) | s <- [60, 56 .. 0]]
    hexDig n
      | n == 0 = '0'
      | n == 1 = '1'
      | n == 2 = '2'
      | n == 3 = '3'
      | n == 4 = '4'
      | n == 5 = '5'
      | n == 6 = '6'
      | n == 7 = '7'
      | n == 8 = '8'
      | n == 9 = '9'
      | n == 10 = 'a'
      | n == 11 = 'b'
      | n == 12 = 'c'
      | n == 13 = 'd'
      | n == 14 = 'e'
      | n == 15 = 'f'
      -- Unreachable: every caller masks its input to four bits first.
      | otherwise = '?'

-- | Hex rendering of an interface hash (diagnostics, sidecar keys).
hsigHex :: HSig -> String
hsigHex (HSig h) = hash256Hex h

-- | Hex rendering of a body hash (diagnostics, sidecar keys).
hsemHex :: HSem -> String
hsemHex (HSem h) = hash256Hex h

-- ------------------------------------------------------------ SHA-256

#if defined(darwin_HOST_OS)
foreign import ccall unsafe "CC_SHA256" c_sha256
  :: Ptr Word8 -> Word32 -> Ptr Word8 -> IO (Ptr Word8)
#else
foreign import ccall unsafe "SHA256" c_sha256
  :: Ptr Word8 -> Word32 -> Ptr Word8 -> IO (Ptr Word8)
#endif

-- Linux note: link with @-lcrypto@ (see @ghcd-lsp.cabal@).
-- macOS needs no extra flags (@CC_SHA256@ lives in @libSystem@).

-- | Total pure-Haskell 'String' to UTF-8-bytes encoder. Haskell 'Char'
-- values in the surrogate range have no strict UTF-8 encoding; they hash
-- as deterministic 3-byte sequences, which keeps 'sha256String' total.
-- See Note [SHA-256 OS crypto].
utf8Bytes :: String -> [Word8]
utf8Bytes = concatMap encodeOrd . map ord
  where
    encodeOrd o
      | o < 0 = [0xEF, 0xBF, 0xBD]
      | o <= 0x7F = [fromIntegral o]
      | o <= 0x7FF =
          [ fromIntegral (0xC0 .|. ((o `shiftR` 6) .&. 0x1F))
          , cont 0
          ]
      | o <= 0xFFFF =
          [ fromIntegral (0xE0 .|. ((o `shiftR` 12) .&. 0x0F))
          , cont 6
          , cont 0
          ]
      | otherwise =
          [ fromIntegral (0xF0 .|. ((o `shiftR` 18) .&. 0x07))
          , cont 12
          , cont 6
          , cont 0
          ]
      where
        cont sh = fromIntegral (0x80 .|. ((o `shiftR` sh) .&. 0x3F))

-- | Fold 32 digest bytes (big-endian) into a 'Hash256'. Short inputs are
-- zero-padded; long inputs are truncated. Total on every input.
bytesToHash256 :: [Word8] -> Hash256
bytesToHash256 bs =
  let padded = take 32 (bs ++ repeat 0)
      (w0, r0) = splitAt 8 padded
      (w1, r1) = splitAt 8 r0
      (w2, w3) = splitAt 8 r1
  in Hash256 (beWord64 w0) (beWord64 w1) (beWord64 w2) (beWord64 w3)
  where
    beWord64 = goBe 0
    goBe acc [] = acc
    goBe acc (b : rest) =
      let acc' = acc * 256 + fromIntegral b
      in acc' `seq` goBe acc' rest

-- | Single-shot SHA-256 digest of a 'String'. See Note [SHA-256 OS crypto].
sha256String :: String -> Hash256
sha256String s = unsafeDupablePerformIO $ do
  let bytes = utf8Bytes s
      n = length bytes
  allocaBytes (max 1 n) $ \inp ->
    allocaBytes 32 $ \out -> do
      pokeArray inp bytes
      _ <- c_sha256 inp (fromIntegral n) out
      outBytes <- peekArray 32 out
      return (bytesToHash256 outBytes)
{-# NOINLINE sha256String #-}

-- ------------------------------------------------------------ decls

-- | Signature status: only complete signatures (no @PartialTypeSignatures@
-- wildcards, fully elaborated kind\/forall visibility) are Wave-2
-- cut-points.
data SigStatus = SigComplete | SigPartial deriving (Eq, Show)

data Decl = Decl
  { declName :: !String
  , declSig :: !(Maybe String)
  , declSigStatus :: !SigStatus
  , declKindElab :: !Bool
  , declBody :: !String
  , declFixity :: !(Maybe (Int, Assoc))
  , declFootprint :: ![(String, String)]
  , declIsHeader :: !Bool
  , declIsInstance :: !Bool
  , declCompleteOnly :: !Bool
  } deriving (Eq, Show)

-- | A checked world: declarations, the caller->callee call graph, the
-- fixity environment, and the sealed per-symbol hashes.
data World = World
  { wDecls :: !(Map.Map String Decl)
  , wCalls :: !(Map.Map String [String])
  , wFixities :: !(Map.Map String (Int, Assoc))
  , wSigEnv :: !(Map.Map String HSig)
  , wSemEnv :: !(Map.Map String HSem)
  , wEpoch :: !Int
  } deriving (Eq, Show)

-- | One strongly connected component of declarations: a single
-- non-recursive binding ('AcyclicSCC') or a recursive group
-- ('CyclicSCC'). See Note [SCC hashing].
type DeclSCC = SCC Decl

-- | Condensation of the caller->callee graph over known declarations:
-- sorted member names per SCC id, external SCC dependencies per id, and
-- reverse dependents per id. Edges to unknown names are dropped, so the
-- result depends only on declaration contents, never on input order.
-- See Note [SCC hashing].
condensation :: Map.Map String Decl
             -> Map.Map String [String]
             -> ( Map.Map Int [String]
                , Map.Map Int (Set.Set Int)
                , Map.Map Int [Int]
                , Map.Map String Int
                )
condensation dm cm =
  let nodes = [(d, n, [c | c <- Map.findWithDefault [] n cm, Map.member c dm])
              | (n, d) <- Map.toAscList dm]
      sccs = stronglyConnComp nodes
      members = Map.fromList (zip [(0 :: Int) ..] (map sccNames sccs))
      nameToScc = Map.fromList [(n, i) | (i, ns) <- Map.toList members, n <- ns]
      deps = Map.fromList
        [(i, sccDep nameToScc i (Map.findWithDefault [] i members))
        | i <- Map.keys members]
      dependents = Map.fromListWith (++)
        [(j, [i]) | (i, ds) <- Map.toList deps, j <- Set.toList ds]
  in (members, deps, dependents, nameToScc)
  where
    sccNames :: DeclSCC -> [String]
    sccNames (AcyclicSCC d) = [declName d]
    sccNames (CyclicSCC ds) = sort (map declName ds)
    sccDep :: Map.Map String Int -> Int -> [String] -> Set.Set Int
    sccDep nameToScc i ns =
      Set.fromList
        [ j
        | n <- ns
        , c <- Map.findWithDefault [] n cm
        , j <- case Map.lookup c nameToScc of
                 Just j0 -> [j0]
                 Nothing -> []
        , j /= i
        ]

-- | Hash the listed SCC ids bottom-up. Every external dependency must
-- already be sealed in the base environment. Each iteration pops one SCC
-- off the queue, seals its members (forcing every hash with 'seq'), and
-- releases dependents whose last pending dependency just resolved; each
-- SCC is enqueued at most once, so the fold always terminates with no
-- laziness knot. See Note [SCC hashing].
hashSccSet :: Map.Map String Decl
           -> Map.Map String [String]
           -> Map.Map Int [String]
           -> Map.Map Int (Set.Set Int)
           -> Map.Map String HSem
           -> [Int]
           -> Map.Map String HSem
hashSccSet dm cm members deps base ids =
  let wanted = Set.fromList ids
      depOf i = Set.intersection (Map.findWithDefault Set.empty i deps) wanted
      indeg0 = Map.fromList [(i, Set.size (depOf i)) | i <- Set.toList wanted]
      dependents = Map.fromListWith (++)
        [(j, [i]) | i <- Set.toList wanted, j <- Set.toList (depOf i)]
      queue0 = Seq.fromList
        (sort [i | i <- Set.toList wanted, Map.findWithDefault 0 i indeg0 == 0])
      go acc indeg queue = case Seq.viewl queue of
        Seq.EmptyL -> acc
        (i Seq.:< rest) ->
          let ns = Map.findWithDefault [] i members
              midx = Map.fromList (zip ns ([0 ..] :: [Int]))
              acc' = insertAll midx acc ns
              released = Map.findWithDefault [] i dependents
              (queue', indeg') = releaseAll (rest, indeg) released
          in go acc' indeg' queue'
      insertDecl midx acc n =
        case Map.lookup n dm of
          Nothing -> acc
          Just d ->
            let h = hashDeclSem midx acc d (Map.findWithDefault [] n cm)
            in h `seq` Map.insert n h acc
      release (q, ig) k =
        let v = Map.findWithDefault 0 k ig - 1
        in (if v == 0 then q Seq.|> k else q, Map.insert k v ig)
      insertAll _m a [] = a
      insertAll m a (x : xs) =
        let a' = insertDecl m a x
        in a' `seq` insertAll m a' xs
      releaseAll st [] = st
      releaseAll st (k : ks) =
        let st' = release st k
        in st' `seq` releaseAll st' ks
  in go base indeg0 queue0

-- | Transitive reverse closure over the condensation: the SCC holding
-- @name@ plus every SCC that (transitively) depends on it. Strict
-- 'Data.Sequence' worklist, each SCC visited once.
-- See Note [Cone recomputation].
callerConeSccs :: Map.Map Int [Int] -> Map.Map String Int -> String -> [Int]
callerConeSccs dependents nameToScc name =
  case Map.lookup name nameToScc of
    Nothing -> []
    Just root -> go (Seq.singleton root) (Set.singleton root)
      where
        go queue seen = case Seq.viewl queue of
          Seq.EmptyL -> Set.toList seen
          (i Seq.:< rest) ->
            let fresh = filter (`Set.notMember` seen)
                  (Map.findWithDefault [] i dependents)
                seen' = insertFresh seen fresh
                queue' = rest Seq.>< Seq.fromList fresh
            in go queue' seen'
        insertFresh s [] = s
        insertFresh s (x : xs) =
          let s' = Set.insert x s
          in s' `seq` insertFresh s' xs

-- | Build and seal a world: compute every 'HSig' and 'HSem' up front,
-- bottom-up over the condensation DAG. See Note [SCC hashing].
buildWorld :: [Decl] -> [(String, String)] -> [(String, (Int, Assoc))] -> World
buildWorld decls calls fixities =
  let dm = Map.fromList [(declName d, d) | d <- decls]
      cm = Map.fromListWith (++) [(a, [b]) | (a, b) <- calls]
      fm = Map.fromList fixities
      sigs = Map.map (hashHSig fm) dm
      (members, deps, _, _) = condensation dm cm
      sems = hashSccSet dm cm members deps Map.empty (Map.keys members)
  in World dm cm fm sigs sems 0

lookupDecl :: World -> String -> Maybe Decl
lookupDecl w n = Map.lookup n (wDecls w)

-- ------------------------------------------------------------ hashers

-- | @H_sig@: signature text + kind\/forall elaboration flag + fixity of
-- the binder + header flag. A fixity-only edit changes @H_sig@ without
-- touching bodies, so Wave 2 re-checks exactly the operator's use cone.
-- Components pass through 'escapeSealed' (identity on ordinary source
-- text). See Note [SHA-256 OS crypto] and Note [Sealed component
-- escaping].
hashHSig :: FixityEnv -> Decl -> HSig
hashHSig fx d = HSig (sha256String payload)
  where
    sigT = fromMaybe "" (declSig d)
    fixT = case (declFixity d, Map.lookup (declName d) fx) of
             (Just (p, a), _) -> show p ++ show a
             (Nothing, Just (p, a)) -> show p ++ show a
             (Nothing, Nothing) -> ""
    payload = "SIG\0" ++ escapeSealed (declName d) ++ "\0" ++ escapeSealed sigT
              ++ "\0" ++ show (declKindElab d)
              ++ "\0" ++ escapeSealed fixT
              ++ "\0" ++ show (declIsHeader d)

-- | Normalize a body: strip line and nested block comments and collapse
-- whitespace, so comment-only edits are @H_sem@-equal.
normBody :: String -> String
normBody = unwords . words . stripComments
  where
    stripComments [] = []
    stripComments ('-' : '-' : cs) = stripComments (dropLine cs)
    stripComments ('{' : '-' : cs) = stripComments (dropBlock (1 :: Int) cs)
    stripComments (c : cs) = c : stripComments cs
    dropLine [] = []
    dropLine ('\n' : cs) = '\n' : cs
    dropLine (_ : cs) = dropLine cs
    dropBlock 0 cs = cs
    dropBlock _ [] = []
    dropBlock n ('{' : '-' : cs) = dropBlock (n + 1) cs
    dropBlock n ('-' : '}' : cs) = dropBlock (n - 1) cs
    dropBlock n (_ : cs) = dropBlock n cs

-- | Hash one declaration against its SCC-local member index and an
-- environment of already-sealed external hashes. Callees in the same SCC
-- hash as @SelfRef \<localIndex\>@ (canonical De Bruijn position, so
-- recursion never forces another hash); external callees hash as
-- @ExtRef \<callee HSem hex\>@; unknown names hash as @Missing@.
-- Reference strings are sorted, so the result never depends on the order
-- of the input call edges. See Note [SCC hashing].
hashDeclSem :: Map.Map String Int
            -> Map.Map String HSem
            -> Decl
            -> [String]
            -> HSem
hashDeclSem memberIdx extSem d callees = HSem (sha256String payload)
  where
    refOf c = case Map.lookup c memberIdx of
      Just i -> "SelfRef:" ++ show i
      Nothing -> case Map.lookup c extSem of
        Just h -> "ExtRef:" ++ hsemHex h
        Nothing -> "Missing:" ++ c
    refs = sort (map refOf callees)
    payload = "SEM\0" ++ normBody (declBody d) ++ "\0" ++ unwords refs

-- | @H_sem@ for one declaration treated as a singleton SCC: its own name
-- maps to @SelfRef 0@ and every other callee resolves through the supplied
-- environment. Total on every input; never diverges. See Note [SCC hashing].
hashHSem :: Map.Map String Decl -> Map.Map String [String]
         -> Map.Map String HSem -> Decl -> HSem
hashHSem _dm cm sems d =
  hashDeclSem (Map.singleton (declName d) 0) sems d callees
  where
    callees = Map.findWithDefault [] (declName d) cm

hsSigOf :: World -> String -> Maybe HSig
hsSigOf w n = Map.lookup n (wSigEnv w)

hsSemOf :: World -> String -> Maybe HSem
hsSemOf w n = Map.lookup n (wSemEnv w)

-- | Recompute one declaration's hashes for a comment-equality probe,
-- using the declaration's true SCC member map so the probe agrees with
-- the sealed environment. Comparison only; edits go through
-- 'recomputeCone'. See Note [SCC hashing].
recheckOne :: World -> Decl -> (HSig, HSem)
recheckOne w d =
  let sig = hashHSig (wFixities w) d
      cm = wCalls w
      (members, _, _, nameToScc) = condensation (wDecls w) cm
      midx = case Map.lookup (declName d) nameToScc of
        Nothing -> Map.singleton (declName d) 0
        Just i -> Map.fromList (zip (Map.findWithDefault [declName d] i members) ([0 ..] :: [Int]))
      sem = hashDeclSem midx (wSemEnv w) d (Map.findWithDefault [] (declName d) cm)
  in (sig, sem)

-- | Reseal the edited declaration's whole 'DeclSCC' plus the transitive
-- caller cone bottom-up, so every stored 'HSem' stays consistent. The base
-- environment already seals every unaffected SCC.
-- See Note [Cone recomputation].
recomputeCone :: World -> Map.Map String Decl -> String -> Map.Map String HSem
recomputeCone w dm name =
  let cm = wCalls w
      (members, deps, dependents, nameToScc) = condensation dm cm
      affected = callerConeSccs dependents nameToScc name
  in hashSccSet dm cm members deps (wSemEnv w) affected

-- ------------------------------------------------------------ cut-points

-- | Exact cut-point eligibility (normative, PRD @3.2): a complete
-- signature with fully elaborated kind\/forall visibility. Partial
-- signatures and unannotated bindings stay in the full graph.
isCutPoint :: Decl -> Bool
isCutPoint d = case declSig d of
  Just _sig -> declSigStatus d == SigComplete && declKindElab d
  Nothing -> False

-- | Effect of an edit: which @DeclSCC@s must be re-checked and which
-- symbols changed @H_sig@.
data EditEffect = EditEffect
  { eeRecheck :: ![String]
  , eeSigChanged :: ![String]
  , eeSemEqual :: !Bool
  } deriving (Eq, Show)

-- | Body-only edit behind a signature: re-check only the edited @DeclSCC@
-- when @H_sig@ is unchanged; @0@ caller re-typechecks. The edited SCC
-- plus its transitive caller cone reseal bottom-up, then the new world
-- and the effect are returned. See Note [Cone recomputation].
applyBodyEdit :: World -> String -> String -> (World, EditEffect)
applyBodyEdit w name newBody =
  case Map.lookup name (wDecls w) of
    Nothing -> (w, EditEffect [] [] True)
    Just d ->
      let d' = d { declBody = newBody }
          dm' = Map.insert name d' (wDecls w)
          sig' = hashHSig (wFixities w) d'
          sems' = recomputeCone w dm' name
          sigSame = Map.lookup name (wSigEnv w) == Just sig'
          semSame = Map.lookup name (wSemEnv w) == Map.lookup name sems'
          cone = Set.toList (Set.insert name (Set.fromList (conesFrom w [name])))
          re = if sigSame && isCutPoint d then [name] else sort cone
          sigCh = if sigSame then [] else [name]
          w' = w { wDecls = dm'
                 , wSigEnv = Map.insert name sig' (wSigEnv w)
                 , wSemEnv = sems'
                 , wEpoch = wEpoch w + 1
                 }
      in (w', EditEffect re sigCh semSame)

-- | Comment-only (or whitespace-only) edit: @H_sem@-equal short-circuit,
-- no recheck at all.
applyCommentEdit :: World -> String -> String -> (World, EditEffect)
applyCommentEdit w name newBody =
  case Map.lookup name (wDecls w) of
    Nothing -> (w, EditEffect [] [] True)
    Just d ->
      let d' = d { declBody = newBody }
          (_, sem') = recheckOne w d'
          semSame = Map.lookup name (wSemEnv w) == Just sem'
      in if semSame
         then (w, EditEffect [] [] True)
         else applyBodyEdit w name newBody

-- | Fixity-only edit: @H_sig@ changes without touching bodies, so Wave 2
-- re-checks exactly the operator's use cone (callers whose normalized
-- body mentions the operator).
applyFixityEdit :: World -> String -> (Int, Assoc) -> (World, EditEffect)
applyFixityEdit w op fx =
  let w' = w { wFixities = Map.insert op fx (wFixities w)
             , wEpoch = wEpoch w + 1 }
      fx' = wFixities w'
      uses = [n | (n, d) <- Map.toList (wDecls w), op `isInfixOfBody` declBody d]
      useSet = Set.fromList uses
      cone = conesFrom w' uses
      resig = Map.fromList
        [(n, hashHSig fx' d) | (n, d) <- Map.toList (wDecls w), n `Set.member` useSet]
      sigs' = Map.union resig (wSigEnv w)
      w'' = w' { wSigEnv = sigs' }
      re = sort (Set.toList (Set.union useSet (Set.fromList cone)))
  in (w'', EditEffect re uses False)
  where
    isInfixOfBody o body = any (== o) (words (map sep body))
    sep c
      | isSpace c = ' '
      | c `elem` ("()[],;{}" :: String) = ' '
      | otherwise = c

-- | Instance\/family addition or change: exact coherence-footprint
-- intersection, never module-granular.
applyInstanceEdit :: World -> (String, String) -> (World, EditEffect)
applyInstanceEdit w bucket =
  let hit = coherenceHit w bucket
  in (w { wEpoch = wEpoch w + 1 }, EditEffect hit [] False)

-- | @COMPLETE@ pragma edit: coverage recheck only for the affected
-- @DeclSCC@s; diagnostics change, never @H_sem@ or codegen.
applyCompleteEdit :: World -> [String] -> (World, EditEffect)
applyCompleteEdit w names =
  (w { wEpoch = wEpoch w + 1 }, EditEffect (sort names) [] True)

-- | Transitive callers of a set of roots over the full graph, excluding
-- the roots themselves. The reverse-callee map is built once and walked
-- with a 'Data.Sequence' worklist: @O(V + E)@. See Note [Cone recomputation].
conesFrom :: World -> [String] -> [String]
conesFrom w roots =
  let rev = Map.fromListWith (++)
        [(c, [a]) | (a, bs) <- Map.toList (wCalls w), c <- bs]
      start = Set.fromList roots
      queue0 = Seq.fromList
        (concatMap (\r -> Map.findWithDefault [] r rev) roots)
      go seen queue = case Seq.viewl queue of
        Seq.EmptyL -> sort (Set.toList (Set.difference seen start))
        (x Seq.:< xs)
          | x `Set.member` seen -> go seen xs
          | otherwise ->
              go (Set.insert x seen)
                 (xs Seq.>< Seq.fromList (Map.findWithDefault [] x rev))
  in go start queue0

-- | Transitive callers over the full graph ('valueGraphFull'): the
-- inferred-type cone of an unannotated (or partial-signature) binding.
-- See Note [Cone recomputation].
inferredCone :: World -> String -> [String]
inferredCone w name = conesFrom w [name]

-- | Declarations whose queried coherence footprint intersects the
-- changed @(ClassId, FamTyConId)@ bucket.
coherenceHit :: World -> (String, String) -> [String]
coherenceHit w bucket =
  sort [n | (n, d) <- Map.toList (wDecls w), bucket `elem` declFootprint d]

-- ------------------------------------------------------------ facts
--
-- 'Assoc', 'FixityEnv' and 'defaultFixity' are reused from 'GreenCst':
-- one fixity environment feeds both re-association and @H_sig@.

data InlinePragma
  = InlineAlways | InlineNever | InlineDefault
  deriving (Eq, Show)

-- | Stage A facts (PRD @3.3): synchronous, always available, everything
-- cursor hover renders immediately.
data Wave2SigFacts = Wave2SigFacts
  { factType :: !String
  , factArity :: !Int
  , factInline :: !InlinePragma
  , factFixity :: !(Maybe (Int, Assoc))
  } deriving (Eq, Show)

data WorkerTier
  = TierUnboxed | TierPureRec | TierJvmDirect | TierBoxed | TierRefused
  deriving (Eq, Show)

-- | Stage B facts (PRD @3.3): cached asynchronously by @H_sem@, available
-- post-@DmdAnal@ + @MstgOpt@. Never fabricated from Stage A.
data LoweredPerfFacts = LoweredPerfFacts
  { perfDemand :: !String
  , perfCpr :: !String
  , perfTag :: !String
  , perfTier :: !WorkerTier
  , perfRefusal :: !(Maybe String)
  , perfAllocBytes :: !Word64
  } deriving (Eq, Show)

-- | Stage A from a declaration: instantiated type (here the declared
-- signature or @inferred@), manifest lambda arity, inline pragma, fixity.
stageA :: Decl -> Wave2SigFacts
stageA d = Wave2SigFacts
  { factType = fromMaybe "inferred" (declSig d)
  , factArity = manifestArity (declBody d)
  , factInline = InlineDefault
  , factFixity = declFixity d
  }

manifestArity :: String -> Int
manifestArity body = case dropWhile isSpace body of
  ('\\' : _) -> 1
  _other -> 0

-- | Stage B lookup by @H_sem@: 'Nothing' until lowering lands.
stageB :: Map.Map HSem LoweredPerfFacts -> HSem -> Maybe LoweredPerfFacts
stageB = flip Map.lookup

hoverStageA :: Decl -> String
hoverStageA d =
  let f = stageA d
  in declName d ++ " :: " ++ factType f
     ++ "  [arity " ++ show (factArity f) ++ "]"

upgradeHover :: Decl -> LoweredPerfFacts -> String
upgradeHover d p =
  hoverStageA d
  ++ "  {demand " ++ perfDemand p
  ++ ", tier " ++ show (perfTier p)
  ++ fromMaybe "" (fmap (", refused: " ++) (perfRefusal p)) ++ "}"

-- ------------------------------------------------------------ Wave 1b

-- | Iterative @PureTH@ splice staging outcome (PRD @3.2): materialized
-- groups re-seal Wave 1; exceeding the fuel bound keeps the group a
-- @DeclErrorStub@ without poisoning siblings.
data SpliceOutcome
  = SpliceDone [String]
  | SpliceFuelExhausted String
  deriving (Eq, Show)

-- | Stage top-level splice groups to fixpoint within a fuel bound. Groups
-- are opaque binder-name lists staged in order (one fuel unit per group);
-- this stage performs no parsing or evaluation itself, it only schedules
-- Wave-1 resealing of already-materialized groups. A negative fuel bound
-- fails closed to 'SpliceFuelExhausted' on the head group instead of
-- silently staging with no fuel: @go@ would otherwise never match the
-- zero-fuel clause and consume every group.
stageSplice :: Int -> [[String]] -> SpliceOutcome
stageSplice fuel groups = go fuel groups []
  where
    go _ [] acc = SpliceDone (reverse acc)
    go n (g : _) _ | n <= 0 = SpliceFuelExhausted (unwords g)
    go n (g : gs) acc = go (n - 1) gs (unwords g : acc)

-- ------------------------------------------------------------ Slice 7 multi-module

-- Note [Slice 7 multi-module dirty propagation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A 'ModGraph' is the home-module import DAG: each module names the home
-- modules it directly imports. 'modDependents' walks the reverse edges
-- (importers) with a strict 'Data.Sequence' worklist, @O(V + E)@ with
-- each module visited once. 'multiDirtyModules' is the re-check plan for
-- one edited module: an upstream signature or export change (@True@)
-- re-checks the edited module plus every transitive importer; a
-- signature-frozen edit (@False@) re-checks only the edited module.
-- Unrelated modules never re-check, so no full-workspace rebuild runs on
-- the hot path and repair keeps the Slice-2 @< 2 ms@ budget. Unknown
-- modules plan the empty set (fail closed). The single-file 'Workspace'
-- projection is 'LspServer.workspaceDirtyFiles' (See Note [Slice 7
-- workspace dirty files] in LspServer); the @--mcp@ projection is
-- 'GhcdMcpTools.mcpMultiDirty'.
--
-- See Note [Cone recomputation] for the single-module analogue (caller
-- cones over @DeclSCC@s).

-- | Home-module import DAG: each module names its direct home imports.
-- The graph is built from real import edges (see 'LspServer.importsOf');
-- edges to unknown names are dropped at query time, never stored.
data ModGraph = ModGraph
  { mgImports :: !(Map.Map String [String])
  } deriving (Eq, Show)

-- | Build the import DAG from @(module, direct imports)@ pairs. Duplicate
-- pairs union; the result never depends on pair order.
buildModGraph :: [(String, [String])] -> ModGraph
buildModGraph pairs =
  ModGraph (Map.fromListWith (++) [(m, imps) | (m, imps) <- pairs])

-- | Reverse edges: each imported module names its direct importers.
modImporters :: ModGraph -> Map.Map String [String]
modImporters g = Map.fromListWith (++)
  [(i, [m]) | (m, imps) <- Map.toList (mgImports g), i <- imps]

-- | Whether a module participates in the graph: either as an importing
-- module or as an imported one. Anything else is unknown (fail closed).
knownModule :: ModGraph -> String -> Bool
knownModule g m =
  Map.member m (mgImports g) || Map.member m (modImporters g)

-- | Transitive importers of a module, sorted, excluding the module
-- itself. Strict 'Data.Sequence' worklist over the reverse edges: @O(V
-- + E)@ with no per-vertex full-map scans. Unknown modules have no
-- dependents. See Note [Slice 7 multi-module dirty propagation].
modDependents :: ModGraph -> String -> [String]
modDependents g root
  | not (knownModule g root) = []
  | otherwise = sort (Set.toList (Set.delete root seen))
  where
    rev = modImporters g
    seen = walk (Set.singleton root)
             (Seq.fromList (Map.findWithDefault [] root rev))
    walk visited queue = case Seq.viewl queue of
      Seq.EmptyL -> visited
      (x Seq.:< rest)
        | x `Set.member` visited -> walk visited rest
        | otherwise -> walk (Set.insert x visited)
                         (rest Seq.>< Seq.fromList (Map.findWithDefault [] x rev))

-- | Re-check plan for one edited module: the module itself plus, on a
-- signature or export change, every transitive importer. A
-- signature-frozen edit re-checks only the edited module; an unknown
-- module re-checks nothing. See Note [Slice 7 multi-module dirty
-- propagation].
multiDirtyModules :: ModGraph -> String -> Bool -> [String]
multiDirtyModules g root sigChanged
  | not (knownModule g root) = []
  | sigChanged = root : modDependents g root
  | otherwise = [root]

-- ------------------------------------------------------------ Slice 9 ABI invalidation

-- Note [Slice 9 transitive ABI invalidation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'abiFingerprint' is the module interface early-cutoff hash: the sorted
-- exported @(name, signature, exported)@ triples sealed with the same OS
-- SHA-256 as 'HSig'. Bodies, comments and whitespace never enter the
-- payload, so a body-only or comment-only edit is 'abiFingerprint'-equal
-- and stays cutoff-pruned. 'planAbiInvalidation' compares the edited
-- module's pre- and post-edit fingerprints: equal fingerprints re-check
-- only the edited module, differing fingerprints cascade through every
-- transitive importer ('multiDirtyModules'). A missing fingerprint on
-- either side re-checks the cone (conservative, never silent); an
-- unknown module plans nothing (fail closed).
--
-- See Note [Slice 9 transitive ABI invalidation] at 'abiFingerprint'
-- and 'planAbiInvalidation'.

-- Note [ABI sealed component escaping]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'abiFingerprint' and 'abiFingerprintDecls' joined their rows with
-- bare NUL separators over unescaped name\/signature text, so
-- @("a", "b\\0c")@ and @("a\\0b", "c")@ sealed to the identical
-- payload: a real interface change hashed ABI-equal and
-- 'planAbiInvalidation' cutoff-pruned to the edited module alone,
-- serving stale downstream interfaces past a signature change (the
-- same boundary-shift class 'escapeSealed' already closed for
-- 'epochFingerprint' and 'hashHSig'; see Note [Sealed component
-- escaping]). Every text component now passes through
-- 'escapeSealed', which is injective and the identity on ordinary
-- source text, so fingerprints of NUL\/US-free interfaces are
-- unchanged while boundary-shifted pairs always differ.
--
-- See Note [ABI sealed component escaping] at 'abiFingerprint' and
-- 'abiFingerprintDecls'.

-- | Interface-ABI fingerprint of one module: sorted @(name, signature,
-- exported)@ triples over the canonical @"ABI"@ payload. Total: a
-- missing signature hashes as the empty string.
-- See Note [Slice 9 transitive ABI invalidation] and
-- Note [ABI sealed component escaping].
abiFingerprint :: [(String, Maybe String, Bool)] -> HSig
abiFingerprint decls = HSig (sha256String payload)
  where
    rows = sort [(n, fromMaybe "" s, e) | (n, s, e) <- decls]
    renderRow (n, s, e) =
      escapeSealed n ++ "\0" ++ escapeSealed s ++ "\0" ++ show e ++ "\0"
    payload = "ABI\0" ++ concatMap renderRow rows

-- | Declaration-level interface fingerprint: the full 'HSig' payload
-- per declaration (signature text, signature status, kind\/forall
-- elaboration, fixity, header and instance flags) under a distinct
-- @"ABI2"@ domain tag. Bodies never enter the payload, so body-only
-- and comment-only edits stay fingerprint-equal and cutoff-pruned,
-- while a kind-elaboration, fixity, header or instance change --
-- each of which changes 'HSig' -- cascades to transitive importers
-- instead of silently serving stale downstream interfaces. Total.
-- See Note [Slice 9 transitive ABI invalidation] and
-- Note [ABI sealed component escaping].
abiFingerprintDecls :: [Decl] -> HSig
abiFingerprintDecls decls = HSig (sha256String payload)
  where
    renderRow d = concat
      [ escapeSealed (declName d), "\0"
      , escapeSealed (fromMaybe "" (declSig d)), "\0"
      , show (declSigStatus d), "\0", show (declKindElab d), "\0"
      , escapeSealed fixT, "\0", show (declIsHeader d), "\0"
      , show (declIsInstance d), "\0" ]
      where
        fixT = case declFixity d of
          Nothing -> ""
          Just (p, a) -> show p ++ show a
    rows = sort (map renderRow decls)
    payload = "ABI2\0" ++ concat rows

-- | Full-content fingerprint: SHA-256 over the exact source text under a
-- distinct @"CONTENT"@ domain tag, so a content hash can never collide
-- with an 'abiFingerprint' or epoch payload by construction. Any byte
-- edit (including comment-only and whitespace edits) changes it, which
-- is what makes the edited module itself dirty in a warm cache even
-- when its ABI fingerprint is unchanged.
contentFingerprint :: String -> HSig
contentFingerprint src = HSig (sha256String ("CONTENT\0" ++ src))

-- | ABI-gated re-check plan for one edited module: the module itself
-- when its pre- and post-edit fingerprints agree (cutoff-pruned), the
-- full transitive importer cone when they differ, nothing for an
-- unknown module. Missing fingerprints cascade conservatively.
-- See Note [Slice 9 transitive ABI invalidation].
planAbiInvalidation :: ModGraph -> Map.Map String HSig -> Map.Map String HSig
                    -> String -> [String]
planAbiInvalidation g oldAbi newAbi root
  | not (knownModule g root) = []
  | otherwise =
      case (Map.lookup root oldAbi, Map.lookup root newAbi) of
        (Just o, Just n)
          | o == n -> [root]
          | otherwise -> multiDirtyModules g root True
        _missing -> multiDirtyModules g root True

-- ------------------------------------------------------------ INV-COMP-008 epoch fingerprints

-- Note [INV-COMP-008 epoch fingerprints]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008 binds every running ghcd cache to the active toolchain:
-- a stale daemon, '.pkg-cas' entry, or boot snapshot from an older
-- compiler, RTS, codegen, or CAS-schema revision must never serve fresh
-- requests. The checker epoch alone ('wEpoch', bumped per edit) cannot
-- see an out-of-band RTS or '.pkg-cas' rebuild: the edit count is
-- identical before and after the bump, so an epoch-only tag would
-- re-serve the stale snapshot. 'epochFingerprint' therefore seals the
-- triple @(epoch, rtsFingerprint, pkgCasFingerprint)@ with the same OS
-- SHA-256 as 'HSig' (see Note [SHA-256 OS crypto]); 'diagCacheKey'
-- binds that epoch tag to the deterministically sorted diagnostic
-- snapshot, and 'isDiagCacheStale' rejects anything that does not
-- recompute to the identical key. A toolchain bump always changes the
-- key (deterministic miss, never silent reuse); equal inputs always
-- agree byte-for-byte.
--
-- See Note [INV-COMP-008 epoch fingerprints] at 'epochFingerprint',
-- 'diagCacheKey' and 'isDiagCacheStale'.

-- Note [Sealed component escaping]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'epochFingerprint' and 'hashHSig' join components with NUL
-- separators, but the components themselves are opaque strings: an
-- RTS fingerprint containing a NUL shifted the boundary, so
-- @(rts, pkg) = ("a", "b\\0c")@ and @("a\\0b", "c")@ sealed to the
-- same payload -- a stale diagnostic cache would hit across a real
-- toolchain change (INV-COMP-008). 'escapeSealed' encodes NUL as
-- @US 0@ and the unit separator itself as @US 1@, which is injective
-- (an escaped component never contains a bare NUL, so the separator
-- boundary is unambiguous) and the identity on every string without
-- NUL or US characters, so fingerprints of ordinary toolchain
-- strings (hex digests, paths, version tags) are unchanged.
--
-- See Note [Sealed component escaping] at 'escapeSealed',
-- 'epochFingerprint' and 'hashHSig'.

-- | Injective @NUL@-separator escaping for sealed hash payloads.
-- See Note [Sealed component escaping].
escapeSealed :: String -> String
escapeSealed [] = []
escapeSealed ('\NUL' : cs) = '\x1f' : '0' : escapeSealed cs
escapeSealed ('\x1f' : cs) = '\x1f' : '1' : escapeSealed cs
escapeSealed (c : cs) = c : escapeSealed cs

-- | Cryptographic epoch tag over @(epoch, RTS fingerprint,
-- @.pkg-cas@ fingerprint)@: the INV-COMP-008 daemon/CAS binding.
-- Total: fingerprints are opaque strings, the epoch renders with 'show'.
-- Components pass through 'escapeSealed' so no embedded NUL can move
-- the separator boundary. See Note [INV-COMP-008 epoch fingerprints]
-- and Note [Sealed component escaping].
epochFingerprint :: Int -> String -> String -> String
epochFingerprint epoch rts pkg = hsigHex (HSig (sha256String payload))
  where
    payload = "EPOCH\0" ++ show epoch ++ "\0"
              ++ escapeSealed rts ++ "\0" ++ escapeSealed pkg

-- | Deterministic incremental-diagnostic cache key: the epoch tag plus
-- the content hash of the sorted snapshot. A toolchain bump or a
-- semantic edit changes the key; identical inputs agree byte-for-byte.
-- See Note [INV-COMP-008 epoch fingerprints].
diagCacheKey :: Int -> String -> String -> [(String, Int, String)] -> String
diagCacheKey epoch rts pkg items =
  "diag-" ++ epochFingerprint epoch rts pkg ++ "-" ++ contentHex
  where
    contentHex = hsigHex (HSig (sha256String ("DIAG\0" ++ show (sort items))))

-- | Stale-cache predicate: 'True' exactly when the stored key differs
-- from the recomputed key for the current epoch, toolchain, and
-- snapshot (fail closed: unknown or truncated keys miss, never hit).
-- See Note [INV-COMP-008 epoch fingerprints].
isDiagCacheStale :: String -> Int -> String -> String
                 -> [(String, Int, String)] -> Bool
isDiagCacheStale stored epoch rts pkg items =
  classifyDiagCache stored epoch rts pkg items /= DiagFresh

-- Note [Epoch diagnostic classification]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'isDiagCacheStale' answers only fresh/stale; operators deciding
-- whether to re-seal a snapshot, re-warm a daemon, or merely recompute
-- diagnostics need the reason. 'classifyDiagCache' is that total
-- classifier over the stored key: 'DiagMalformedKey' for anything that
-- is not exactly @diag-<64 lowercase hex>-<64 lowercase hex>@ (the
-- shape 'diagCacheKey' mints), 'DiagStaleEpochToolchain' when the key
-- is well-formed but its epoch-fingerprint segment differs from the
-- current @(epoch, RTS, .pkg-cas)@ triple -- an out-of-band toolchain
-- rebuild and an edit-count bump are indistinguishable inside the
-- sealed fingerprint, so they share one verdict -- 'DiagStaleContent'
-- when the epoch segment matches but the snapshot segment does not,
-- and 'DiagFresh' when the recomputed key agrees byte-for-byte.
-- Malformed keys are stale (fail closed, never a hit). The classifier
-- is the single source for 'isDiagCacheStale' and
-- 'diagCacheStaleVerdict', so predicate and diagnosis cannot drift.
--
-- See Note [Epoch diagnostic classification] at 'DiagCacheVerdict',
-- 'isWellFormedDiagKey', 'classifyDiagCache' and
-- 'diagCacheStaleVerdict'.

-- | Why a stored diagnostic-cache key is (or is not) reusable.
-- See Note [Epoch diagnostic classification].
data DiagCacheVerdict
  = DiagFresh
  | DiagStaleEpochToolchain
  | DiagStaleContent
  | DiagMalformedKey
  deriving (Eq, Show)

-- | Exactly the keys 'diagCacheKey' can mint: @diag-@, 64 lowercase
-- hex digits, @-@, 64 lowercase hex digits, and nothing else.
-- See Note [Epoch diagnostic classification].
isWellFormedDiagKey :: String -> Bool
isWellFormedDiagKey key =
  case stripDiagPrefix key of
    Nothing -> False
    Just rest -> case splitAt 64 rest of
      (epochHex, '-' : contentHex) ->
        isHex64 epochHex && isHex64 contentHex
      _other -> False
  where
    stripDiagPrefix k = case k of
      ('d' : 'i' : 'a' : 'g' : '-' : rest) -> Just rest
      _no -> Nothing
    isHex64 s = length s == 64 && all isLowerHex s
    isLowerHex c = c `elem` "0123456789abcdef"

-- | Epoch segment of a well-formed key, 'Nothing' for malformed keys.
-- Total: malformed input never reaches the segment comparison.
epochSegmentOf :: String -> Maybe String
epochSegmentOf key
  | isWellFormedDiagKey key =
      Just ("diag-" ++ take 64 (drop 5 key) ++ "-")
  | otherwise = Nothing

-- | Classify a stored key against the current epoch, toolchain
-- fingerprints, and diagnostic snapshot. Total on every stored
-- string; malformed keys classify 'DiagMalformedKey' (fail closed).
-- See Note [Epoch diagnostic classification].
classifyDiagCache :: String -> Int -> String -> String
                  -> [(String, Int, String)] -> DiagCacheVerdict
classifyDiagCache stored epoch rts pkg items
  | not (isWellFormedDiagKey stored) = DiagMalformedKey
  | epochPrefix /= storedPrefix = DiagStaleEpochToolchain
  | stored /= diagCacheKey epoch rts pkg items = DiagStaleContent
  | otherwise = DiagFresh
  where
    epochPrefix = "diag-" ++ epochFingerprint epoch rts pkg ++ "-"
    storedPrefix = case epochSegmentOf stored of
      Just p -> p
      Nothing -> ""

-- | The stale-reason form of 'isDiagCacheStale': 'DiagFresh' exactly
-- when the stored key is reusable, otherwise the refusal reason.
-- See Note [Epoch diagnostic classification].
diagCacheStaleVerdict :: String -> Int -> String -> String
                      -> [(String, Int, String)] -> DiagCacheVerdict
diagCacheStaleVerdict = classifyDiagCache

-- ------------------------------------------------------------ safe rename invalidation

-- Note [Safe rename invalidation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'planRenameInvalidation' is the module-level dirty plan for a rename
-- of a binder defined in @defMod@: the defining module's interface
-- changes (the exported name itself), so its full transitive importer
-- cone re-checks ('multiDirtyModules' @True@), unioned with every
-- module carrying a rename site. Unknown defining modules plan
-- nothing (fail closed, matching 'multiDirtyModules').
-- 'renameDecls' / 'renameCallPairs' rewrite the checker metadata
-- (declaration names, bodies, footprints, call edges) with the same
-- whole-word rule 'renameWord' applies, so a rebuilt world never
-- mixes the old binder into hashes. Callers validate every site
-- against the current source before applying any of them, so a
-- stale site refuses the whole rename with no partial mutation.
--
-- See Note [Safe rename invalidation] at 'planRenameInvalidation',
-- 'renameDecls' and 'renameCallPairs'.

-- | Dirty-module plan for renaming a binder defined in the first
-- module: its transitive importer cone plus every affected module,
-- sorted and deduplicated. Unknown defining module: @[]@.
-- See Note [Safe rename invalidation].
planRenameInvalidation :: ModGraph -> String -> [String] -> [String]
planRenameInvalidation g defMod affected
  | not (knownModule g defMod) = []
  | otherwise = Set.toList (Set.fromList
      (multiDirtyModules g defMod True ++ affected))

-- | Replace every whole-word occurrence of @old@ in a text fragment
-- with @new@, preserving all other characters. Identifiers are
-- maximal @[A-Za-z_][A-Za-z0-9_']*@ spans, so @old@ never matches
-- inside a longer name, and a span immediately preceded by an
-- identifier-tail character (a digit-led fragment such as @1foo@)
-- is not an identifier start and never matches either. A dot
-- resets the predecessor, so qualified spellings (@ALib.foo@)
-- rename their base binder while the qualifier is preserved.
-- Operator binders (@++@ and kin) rename over maximal operator runs
-- the same way: a run matches only whole (@++++@ never matches
-- @++@), and one leading qualifier dot is preserved (@ALib.++@).
-- Total. See Note [Safe rename invalidation].
renameWord :: String -> String -> String -> String
renameWord old new = go False
  where
    go _prev [] = []
    go prev (c : cs)
      | isAlpha c || c == '_' =
          let (w, rest) = span isIdentTail (c : cs)
          in (if w == old && not prev then new else w) ++ go True rest
      | isOperatorOld && isOpChar c =
          let (w, rest) = span isOpChar (c : cs)
          in renameOpRun w ++ go False rest
      | otherwise = c : go (isIdentTail c) cs
    isIdentTail ch = isAlphaNum ch || ch == '_' || ch == '\''
    isOpChar ch = ch `elem` ("!#$%&*+./<=>?@\\^|-~:" :: String)
    isOperatorOld = case old of
      (ch : _restOld) -> not (isAlphaNum ch || ch == '_' || ch == '\'')
                        && isOpChar ch
      [] -> False
    renameOpRun w = case w of
      ('.' : opRun)
        | opRun == old -> '.' : new
      _uOpRun -> if w == old then new else w

-- | Rename one binder throughout declaration metadata: declaration
-- name, body text, and footprint callees. Signatures do not mention
-- the bound name and are left untouched.
-- See Note [Safe rename invalidation].
renameDecls :: String -> String -> [Decl] -> [Decl]
renameDecls old new = map renameDecl
  where
    ren w = if w == old then new else w
    renameDecl d = d { declName = ren (declName d)
                     , declBody = renameWord old new (declBody d)
                     , declFootprint = [(a, ren b) | (a, b) <- declFootprint d] }

-- | Rename one binder throughout @(caller, callee)@ call pairs.
-- See Note [Safe rename invalidation].
renameCallPairs :: String -> String -> [(String, String)] -> [(String, String)]
renameCallPairs old new = map (\(a, b) -> (ren a, ren b))
  where
    ren w = if w == old then new else w

-- ------------------------------------------------------------ provably-unused imports

-- Note [Provably-unused imports]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A quick fix may only propose removing an import when the removal is
-- provably behavior-preserving from the evidence supplied. 'unusedImportsOf'
-- takes @(module, completeExportList)@ pairs plus every identifier
-- spelling used in the importing file (qualified spellings such as
-- @Data.Map.lookup@ arrive as single tokens, see 'GreenCst.spanQualified').
-- A module is used when any of its exported binders appears unqualified,
-- when any used spelling is qualified under it (@Module.@ prefix), or
-- when the bare module name itself is used. Anything else is reported,
-- sorted and deduplicated. The contract is deliberately narrow: callers
-- must supply the module's *complete* export list (home-module decls or
-- the pinned boot binder index); modules with unknown exports are never
-- passed in, so an unqualified name that could come from an unlisted
-- module can never be misjudged as unused.
-- See Note [Provably-unused imports].

-- | Modules from @(module, complete exports)@ pairs that no used
-- identifier spelling can resolve to. Sorted, duplicate-free, total.
-- See Note [Provably-unused imports].
unusedImportsOf :: [(String, [String])] -> [String] -> [String]
unusedImportsOf imports used =
  Set.toList (Set.fromList [m | (m, exports) <- imports, not (moduleUsed m exports)])
  where
    usedSet = Set.fromList used
    moduleUsed m exports =
      m `Set.member` usedSet
      || any (`Set.member` usedSet) exports
      || any (isPrefixOf (m ++ ".")) used

