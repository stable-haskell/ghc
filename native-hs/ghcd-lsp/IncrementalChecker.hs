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
module IncrementalChecker
  ( -- * Identity vs content hashes
    UnitIdHash (..)
  , ModSymIdx (..)
  , NameSpaceTag (..)
  , OccStrIdx (..)
  , SymId (..)
  , DefKey
  , HSig (..)
  , HSem (..)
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

import qualified Data.Map.Lazy as LMap
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Bits (xor)
import Data.Char (isSpace, ord)
import Data.List (sort)
import Data.Word (Word64)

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

-- | Interface early-cutoff hash: exported signature + elaborated kind\/
-- forall visibility + fixity + header. The Wave-2 firewall.
newtype HSig = HSig Word64 deriving (Eq, Ord, Show)

-- | Transitive pre-inlining body hash: callers embed callees' hashes.
newtype HSem = HSem Word64 deriving (Eq, Ord, Show)

fnvOffset :: Word64
fnvOffset = 14695981039346656037

fnvPrime :: Word64
fnvPrime = 1099511628211

hashStep :: Word64 -> Char -> Word64
hashStep h c = (h `xor` fromIntegral (ord c)) * fnvPrime

hashStr :: String -> Word64
hashStr = foldl' hashStep fnvOffset

hashCombine :: Word64 -> Word64 -> Word64
hashCombine a b = (a `xor` b) * fnvPrime + 0x9e3779b97f4a7c15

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

-- | Build and seal a world: compute every 'HSig' and 'HSem' up front.
buildWorld :: [Decl] -> [(String, String)] -> [(String, (Int, Assoc))] -> World
buildWorld decls calls fixities =
  let dm = Map.fromList [(declName d, d) | d <- decls]
      cm = Map.fromListWith (++) [(a, [b]) | (a, b) <- calls]
      fm = Map.fromList fixities
      sigs = Map.map (hashHSig fm) dm
      -- Lazily tied knot: a caller's @H_sem@ embeds callees' @H_sem@s.
      -- This must be 'Data.Map.Lazy.map' (values stay thunks); the strict
      -- 'Map.map' would force the knot during construction and diverge.
      sems = LMap.map (hashHSem dm cm sems) dm
  in World dm cm fm sigs sems 0

lookupDecl :: World -> String -> Maybe Decl
lookupDecl w n = Map.lookup n (wDecls w)

-- ------------------------------------------------------------ hashers

-- | @H_sig@: signature text + kind\/forall elaboration flag + fixity of
-- the binder + header flag. A fixity-only edit changes @H_sig@ without
-- touching bodies, so Wave 2 re-checks exactly the operator's use cone.
hashHSig :: FixityEnv -> Decl -> HSig
hashHSig fx d = HSig h
  where
    sigT = maybe "" id (declSig d)
    fixT = case (declFixity d, Map.lookup (declName d) fx) of
             (Just (p, a), _) -> show p ++ show a
             (Nothing, Just (p, a)) -> show p ++ show a
             (Nothing, Nothing) -> ""
    h = hashStr ("SIG\0" ++ declName d ++ "\0" ++ sigT
                 ++ "\0" ++ show (declKindElab d)
                 ++ "\0" ++ fixT
                 ++ "\0" ++ show (declIsHeader d))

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

-- | @H_sem@: normalized body combined with the sorted @H_sem@s of direct
-- callees (transitive Merkle embedding).
hashHSem :: Map.Map String Decl -> Map.Map String [String]
         -> Map.Map String HSem -> Decl -> HSem
hashHSem _dm cm sems d = HSem h
  where
    callees = sort (Map.findWithDefault [] (declName d) cm)
    ch = foldl' hashCombine fnvOffset
           [s | c <- callees, HSem s <- maybe [] (: []) (Map.lookup c sems)]
    h = hashCombine (hashStr ("SEM\0" ++ normBody (declBody d))) ch

hsSigOf :: World -> String -> Maybe HSig
hsSigOf w n = Map.lookup n (wSigEnv w)

hsSemOf :: World -> String -> Maybe HSem
hsSemOf w n = Map.lookup n (wSemEnv w)

-- ------------------------------------------------------------ cut-points

-- | Exact cut-point eligibility (normative, PRD @3.2): a complete
-- signature with fully elaborated kind\/forall visibility. Partial
-- signatures and unannotated bindings stay in the full graph.
isCutPoint :: Decl -> Bool
isCutPoint d = case declSig d of
  Just _ -> declSigStatus d == SigComplete && declKindElab d
  Nothing -> False

-- | Effect of an edit: which @DeclSCC@s must be re-checked and which
-- symbols changed @H_sig@.
data EditEffect = EditEffect
  { eeRecheck :: ![String]
  , eeSigChanged :: ![String]
  , eeSemEqual :: !Bool
  } deriving (Eq, Show)

-- | Recompute one declaration's hashes after a body change.
recheckOne :: World -> Decl -> (HSig, HSem)
recheckOne w d =
  let sig = hashHSig (wFixities w) d
      sem = hashHSem (wDecls w) (wCalls w) (wSemEnv w) d
  in (sig, sem)

-- | Body-only edit behind a signature: re-check only the edited @DeclSCC@
-- when @H_sig@ is unchanged; @0@ caller re-typechecks. Returns the new
-- world and the effect.
applyBodyEdit :: World -> String -> String -> (World, EditEffect)
applyBodyEdit w name newBody =
  case Map.lookup name (wDecls w) of
    Nothing -> (w, EditEffect [] [] True)
    Just d ->
      let d' = d { declBody = newBody }
          (sig', sem') = recheckOne w d'
          sigSame = Map.lookup name (wSigEnv w) == Just sig'
          semSame = Map.lookup name (wSemEnv w) == Just sem'
          cone = Set.toList (Set.insert name (Set.fromList (inferredCone w name)))
          re = if sigSame && isCutPoint d then [name] else cone
          sigCh = if sigSame then [] else [name]
          w' = w { wDecls = Map.insert name d' (wDecls w)
                 , wSigEnv = Map.insert name sig' (wSigEnv w)
                 , wSemEnv = Map.insert name sem' (wSemEnv w)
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
      uses = [n | (n, d) <- Map.toList (wDecls w), op `isInfixOfBody` declBody d]
      recheckAll = concatMap (\n -> n : inferredCone w n) uses
      sigs' = Map.mapWithKey
        (\n d -> if n `elem` uses then hashHSig (wFixities w') d
                 else Map.findWithDefault (HSig 0) n (wSigEnv w))
        (wDecls w)
      w'' = w' { wSigEnv = sigs' }
  in (w'', EditEffect (sort (Set.toList (Set.fromList recheckAll))) uses False)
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

-- | Transitive callers over the full graph ('valueGraphFull'): the
-- inferred-type cone of an unannotated (or partial-signature) binding.
inferredCone :: World -> String -> [String]
inferredCone w name = sort (Set.toList (go Set.empty [name]))
  where
    callersOf c = [a | (a, bs) <- Map.toList (wCalls w), c `elem` bs]
    go _ [] = Set.empty
    go seen (x : xs)
      | x `Set.member` seen = go seen xs
      | otherwise =
          let seen' = Set.insert x seen
              callers = callersOf x
          in Set.union (Set.fromList callers) (go seen' (xs ++ callers))

-- | Declarations whose queried coherence footprint intersects the
-- changed @(ClassId, FamTyConId)@ bucket.
coherenceHit :: World -> (String, String) -> [String]
coherenceHit w bucket =
  sort [n | (n, d) <- Map.toList (wDecls w), bucket `elem` declFootprint d]

-- ------------------------------------------------------------ facts
--
-- 'Assoc', 'FixityEnv' and 'defaultFixity' are reused from 'GreenCst':
-- one fixity environment feeds both re-association and @H_sig@.

data InlinePragma = InlineAlways | InlineNever | InlineDefault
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
  { factType = maybe "inferred" id (declSig d)
  , factArity = manifestArity (declBody d)
  , factInline = InlineDefault
  , factFixity = declFixity d
  }

manifestArity :: String -> Int
manifestArity body = case dropWhile isSpace body of
  ('\\' : _) -> 1
  _ -> 0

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
  ++ maybe "" (", refused: " ++) (perfRefusal p) ++ "}"

-- ------------------------------------------------------------ Wave 1b

-- | Iterative @PureTH@ splice staging outcome (PRD @3.2): materialized
-- groups re-seal Wave 1; exceeding the fuel bound keeps the group a
-- @DeclErrorStub@ without poisoning siblings.
data SpliceOutcome
  = SpliceDone [String]
  | SpliceFuelExhausted String
  deriving (Eq, Show)

-- | Stage top-level splice groups to fixpoint within a fuel bound.
stageSplice :: Int -> [[String]] -> SpliceOutcome
stageSplice fuel groups = go fuel groups []
  where
    go _ [] acc = SpliceDone (reverse acc)
    go 0 (g : _) _ = SpliceFuelExhausted (unwords g)
    go n (g : gs) acc = go (n - 1) gs (unwords g : acc)
