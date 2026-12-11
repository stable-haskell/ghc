-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GHC2021 #-}
-- | Content-addressed splice cache.
--
-- The cache key is strictly @(spliceExpr_H_sem, reifiedEnv_H_sem)@:
-- the SHA-256 of the canonical splice expression rendering together
-- with the SHA-256 of the canonical reification-environment rendering.
-- Hashing reuses 'MstgCasHasher' ('CC_SHA256' from Darwin @libSystem@);
-- nothing here hand-rolls cryptography.
--
-- Consequences, proved by 'PureThCheck':
--
-- * editing an unrelated declaration leaves both hashes unchanged, so
--   the cached splice value is reused with zero re-evaluations;
-- * changing a reified @data@ type changes the environment hash, so the
--   stale entry deterministically misses and the splice re-evaluates.
module PureThCasCache
  ( CasKey (..)
  , CasEntry (..)
  , SpliceCache
  , emptyCache
  , cacheLookup
  , cacheInsert
  , cacheSize
  , spliceKey
  , Epoch (..)
  , EpochError (..)
  , mkEpoch
  , validateEpoch
  , epochValid
  , epochFingerprint
  , epochSpliceKey
  , epochSpliceKeyChecked
  , cacheLookupEpoch
  , cacheInsertEpoch
  , matchesEpoch
  , CasError (..)
  , validCasKey
  , cacheInsertChecked
  , cacheLookupTarget
  , cacheInsertEpochChecked
  , cacheLookupEpochTarget
  , cachePruneToKeys
  , sliceEnv
  , blankPart
  , renderKey
  , renderEnv
  ) where

-- Note [INV-COMP-008 epoch keying]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008 requires compiler, RTS, and codegen drift to miss the
-- cache deterministically rather than reuse an incompatible artifact.
-- The plain 'spliceKey' content address cannot see toolchain drift, so
-- epoch-scoped callers must use 'epochSpliceKey': the epoch fingerprint
-- (length-framed compiler, RTS, and codegen components, so distinct
-- triples never collide) is mixed into both digests, turning any
-- drift into a deterministic miss under the unchanged 'cacheLookup'.
-- 'mkEpoch' refuses empty components fail-closed, so no entry can be
-- keyed under a weakly specified epoch. Stale entries from a retired
-- epoch are unreachable (their keys are unforgeable without the old
-- fingerprint) and die with the cache generation. Epoch-scoped callers
-- must go through 'cacheLookupEpoch'/'cacheInsertEpoch' (which recompute
-- the live key) and 'matchesEpoch': hand-built keys bypass epoch scoping
-- and are forbidden whenever an 'Epoch' is in scope.

import qualified Data.ByteString.Char8 as BC
import Data.Char (isSpace)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as S
import MstgCasHasher (hashRaw, hashToHex)
import PureThAst
import PureThReify

-- | Content address: both components are hex SHA-256 digests.
data CasKey = CasKey
  { ckExprHash :: String
  , ckEnvHash :: String
  } deriving (Eq, Ord, Show)

-- | Cached splice value with the target it was evaluated for.
data CasEntry = CasEntry
  { ceValue :: Integer
  , ceTarget :: String
  } deriving (Eq, Show)

-- | The splice cache: key to entry.
type SpliceCache = Map.Map CasKey CasEntry

-- | The empty cache.
emptyCache :: SpliceCache
emptyCache = Map.empty

-- | Look up a cached splice value.
cacheLookup :: CasKey -> SpliceCache -> Maybe CasEntry
cacheLookup = Map.lookup

-- | Insert a splice value.
cacheInsert :: CasKey -> CasEntry -> SpliceCache -> SpliceCache
cacheInsert = Map.insert

-- | Number of cached entries.
cacheSize :: SpliceCache -> Int
cacheSize = Map.size

-- | Compute the content address of a splice occurrence: the hash of
-- the canonical expression rendering ('H_sem' of the splice) paired
-- with the hash of the canonical /splice-relevant/ environment
-- rendering ('H_sem' of the reified context). The environment is
-- sliced to names the splice actually mentions, so editing an
-- unrelated declaration provably preserves the key.
spliceKey :: Exp -> ReifyEnv -> CasKey
spliceKey e env = CasKey
  { ckExprHash = hexOf (renderExp e)
  , ckEnvHash = hexOf (renderEnv (sliceEnv e env))
  }

-- | Toolchain epoch: the compiler, RTS, and codegen fingerprints
-- identifying one artifact era. Part of every epoch-scoped key; see
-- Note [INV-COMP-008 epoch keying].
data Epoch = Epoch
  { epCompiler :: !String
  , epRts :: !String
  , epCodegen :: !String
  } deriving (Eq, Show)

-- | Fail-closed epoch refusals: no component may be empty.
data EpochError
  = EmptyCompilerFingerprint
  | EmptyRtsFingerprint
  | EmptyCodegenFingerprint
  | BlankCompilerFingerprint
  | BlankRtsFingerprint
  | BlankCodegenFingerprint
  deriving (Eq, Show)

-- | A fingerprint is blank when it carries no visible character
-- (all whitespace) or smuggles a frame separator ('\NUL').
blankPart :: String -> Bool
blankPart s = any (== '\NUL') s || all isSpace s
-- Full 'Data.Char.isSpace' class (incl. vertical tab / form feed):
-- the old four-character set let @"\v"@ / @"\f"@ pass as visible
-- fingerprints, keying epochs and targets under invisible parts.

-- | Smart constructor: empty or blank components refuse instead of
-- keying weakly under an underspecified epoch. See Note
-- [INV-COMP-008 epoch keying].
mkEpoch :: String -> String -> String -> Either EpochError Epoch
mkEpoch compiler rts codegen
  | null compiler = Left EmptyCompilerFingerprint
  | null rts = Left EmptyRtsFingerprint
  | null codegen = Left EmptyCodegenFingerprint
  | blankPart compiler = Left BlankCompilerFingerprint
  | blankPart rts = Left BlankRtsFingerprint
  | blankPart codegen = Left BlankCodegenFingerprint
  | otherwise = Right (Epoch compiler rts codegen)

-- | Re-validate a directly constructed 'Epoch': the record export
-- lets callers bypass 'mkEpoch' with empty\/blank components, which
-- would key cache entries under an underspecified epoch. Epoch-scoped
-- checked APIs run this first and refuse fail-closed.
validateEpoch :: Epoch -> Either EpochError Epoch
validateEpoch ep@(Epoch compiler rts codegen) = case mkEpoch compiler rts codegen of
  Right _ -> Right ep
  Left err -> Left err

-- | True exactly when 'validateEpoch' accepts the epoch.
epochValid :: Epoch -> Bool
epochValid ep = case validateEpoch ep of
  Right _ -> True
  Left _ -> False

-- | Length-framed epoch rendering: distinct triples never collide
-- (@"ab"+"c"@ and @"a"+"bc"@ frame differently).
epochFingerprint :: Epoch -> String
epochFingerprint (Epoch compiler rts codegen) =
  frame compiler ++ "\0" ++ frame rts ++ "\0" ++ frame codegen
  where
    frame part = show (length part) ++ ":" ++ part

-- | Sentinel key minted for an epoch 'validateEpoch' rejects: both
-- halves empty, so 'validCasKey' is 'False' and every checked or
-- target-scoped consumer refuses it. Without the sentinel an invalid
-- epoch still hashed into a well-formed-looking 64-hex key that
-- checked inserts accepted, laundering an underspecified epoch into
-- a live cache generation. See Note [INV-COMP-008 epoch keying].
invalidEpochKey :: CasKey
invalidEpochKey = CasKey "" ""

-- | Epoch-scoped content address: the epoch fingerprint is mixed into
-- both digests, so compiler, RTS, or codegen drift changes both key
-- halves and the stale entry deterministically misses under the
-- unchanged 'cacheLookup'. Key shape is unchanged (two 64-hex
-- digests), so 'renderKey' and epoch-agnostic tooling keep working.
-- An invalid epoch yields 'invalidEpochKey' instead of a hash: drift
-- must never mint a reusable key under a blank fingerprint.
epochSpliceKey :: Epoch -> Exp -> ReifyEnv -> CasKey
epochSpliceKey epoch e env
  | not (epochValid epoch) = invalidEpochKey
  | otherwise =
      let fp = epochFingerprint epoch
      in CasKey
        { ckExprHash = hexOf (fp ++ "\0" ++ renderExp e)
        , ckEnvHash = hexOf (fp ++ "\0" ++ renderEnv (sliceEnv e env))
        }

-- | Checked epoch key: refuses an epoch 'validateEpoch' rejects, so
-- a hand-built blank epoch cannot mint weakly scoped keys.
epochSpliceKeyChecked :: Epoch -> Exp -> ReifyEnv -> Either EpochError CasKey
epochSpliceKeyChecked epoch e env = case validateEpoch epoch of
  Left err -> Left err
  Right ep -> Right (epochSpliceKey ep e env)

-- | Epoch-scoped lookup: the key is recomputed under the live epoch, so
-- an entry cached under a retired epoch deterministically misses; see
-- Note [INV-COMP-008 epoch keying]. An invalid epoch misses
-- deterministically instead of probing under a weakly keyed entry.
cacheLookupEpoch :: Epoch -> Exp -> ReifyEnv -> SpliceCache -> Maybe CasEntry
cacheLookupEpoch epoch e env cache
  | not (epochValid epoch) = Nothing
  | otherwise = cacheLookup (epochSpliceKey epoch e env) cache

-- | Epoch-scoped insert: the entry is keyed under the live epoch, so a
-- later epoch's lookup can never observe it. An invalid epoch refuses
-- by leaving the cache unchanged, mirroring the checked insert.
cacheInsertEpoch :: Epoch -> Exp -> ReifyEnv -> CasEntry -> SpliceCache -> SpliceCache
cacheInsertEpoch epoch e env entry cache
  | not (epochValid epoch) = cache
  | otherwise = cacheInsert (epochSpliceKey epoch e env) entry cache

-- | Evict every entry whose key is not in the live set: after an epoch
-- rotation the retired generation is unreachable through
-- 'cacheLookupEpoch' but still occupies the cache, so callers prune to
-- the live epoch keys ('cachePruneToKeys' (map (epochSpliceKey ep e)
-- exprs) cache) to reclaim it deterministically. Pruning is total and
-- order-free: the result depends only on the live-key set and the
-- input cache, never on traversal order, so size and survivors are
-- identical on every run. See Note [INV-COMP-008 epoch keying].
cachePruneToKeys :: [CasKey] -> SpliceCache -> SpliceCache
cachePruneToKeys liveKeys cache =
  let live = S.fromList liveKeys
  in Map.filterWithKey (\k _ -> S.member k live) cache

-- | Stale-key predicate: 'True' exactly when the candidate key equals the
-- live epoch key. A retired-epoch key fails the predicate, so stale
-- entries are never reused across toolchain drift.
matchesEpoch :: Epoch -> Exp -> ReifyEnv -> CasKey -> Bool
matchesEpoch epoch e env k =
  epochValid epoch && epochSpliceKey epoch e env == k

-- Note [B3 PureTH Mstg Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 133 linearizes this module to O(N log N) with single-pass
-- traversals:
--
-- * The whole @*Names@ family threads an accumulator (@expNamesD@,
--   @decFreeNamesD@, ...): O(1) cons per name, no intermediate
--   lists, no nested @(++)@ re-copying. The collected /set/ of
--   names is unchanged (the traversal still over-approximates, see
--   'expNames'); only the traversal order is an implementation
--   detail, since 'sliceEnv' consumes the names as a 'Set'.
-- * 'sliceEnv' builds one 'Set' of mentioned names and probes it in
--   O(log N) per entry instead of a linear 'elem' scan per entry
--   (O(E*N) over environment and expression size).
-- * 'renderEnv' sorts with 'Data.List.sortOn' (merge sort,
--   O(N log N)) instead of the old insertion-sort @sortOn@
--   (O(N^2)), and renders through 'ShowS' difference lists
--   ('showsEnv', reusing 'PureThAst' builders) instead of
--   left-nested @(++)@.
--
-- No new flags, no benchmark-specific behavior: cache keys and
-- rendered environments are byte-identical to the pre-B3
-- implementation.

-- | Slice an environment to the entries a splice mentions: type
-- constructors, classes, variables, and data constructors whose names
-- occur in the expression (plus any module-qualified roots).
sliceEnv :: Exp -> ReifyEnv -> ReifyEnv
sliceEnv e env =
  let keep = keepFor env (expandClosure env (S.fromList (expNames e)))
  in ReifyEnv
    { envTyCons = filter (keep . fst) (envTyCons env)
    , envClasses = filter (keep . fst) (envClasses env)
    , envVars = filter (keep . fst) (envVars env)
    , envDataCons = filter (\(n, (parent, _)) -> keep n || keep parent) (envDataCons env)
    }

-- | Qualifier-compatible membership for a wanted-name set (either
-- side unqualified, or both equal): a splice may mention
-- @Mod.answer@ while the snapshot keys the unqualified @answer@ (or
-- vice versa); exact-only matching would slice that entry out and
-- turn a semantic change into a stale hit. Over-keeping costs a
-- re-evaluation; under-keeping is unsound. All probes are 'Set'
-- lookups.
keepFor :: ReifyEnv -> S.Set Name -> Name -> Bool
keepFor _ want =
  let (baseModSet, qualifiedBases) = S.foldl' step (S.empty, S.empty) want
      step (mods, quals) x = case nameModule x of
        Just _ -> (S.insert (nameBase x, nameModule x) mods, S.insert (nameBase x) quals)
        Nothing -> (S.insert (nameBase x, nameModule x) mods, quals)
  in \n -> S.member n want
    || S.member (nameBase n, nameModule n) baseModSet
    || S.member (nameBase n, Nothing) baseModSet
    || (case nameModule n of
          Nothing -> S.member (nameBase n) qualifiedBases
          Just _ -> False)

-- Note [Transitive dependency closure]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Slicing by mentioned names alone is unsound: a splice mentioning
-- only @answer :: Point@ renders the variable entry but not the
-- @Point@ declaration it depends on, so editing @Point@'s fields
-- left the environment hash unchanged (a stale cache hit).
-- 'expandClosure' therefore grows the wanted set to a fixpoint:
-- every name occurring in a kept entry (declaration bodies, types,
-- instances, data-constructor parents) is wanted too, transitively.
-- The wanted set grows monotonically over the finitely many names
-- occurring in the environment, so the fixpoint terminates; names
-- absent from the environment keep nothing extra. Unrelated entries
-- stay sliced out, preserving the unrelated-edit cache hit.
expandClosure :: ReifyEnv -> S.Set Name -> S.Set Name
expandClosure env want0 =
  let (entries, dataCons) = closureEntryNames env
      go want =
        let keep = keepFor env want
            found = concatMap snd (filter (keep . fst) entries)
              ++ concatMap snd (filter (\((n, parent), _) -> keep n || keep parent) dataCons)
            want' = S.union want (S.fromList found)
        in if want' == want then want else go want'
  in go want0

-- | Per-entry occurring names, computed once per 'expandClosure'
-- call. The fixpoint loop then only filters these precomputed
-- lists; was: every iteration re-traversed each kept entry's
-- declarations ('closureNames' rebuilt the same name lists to a
-- fixpoint), so deep dependency chains paid the full AST walk
-- once per closure round. Resulting wanted set is unchanged.
closureEntryNames :: ReifyEnv -> ([(Name, [Name])], [((Name, Name), [Name])])
closureEntryNames env =
  ( [ (n, decFreeNamesD (tyConDec x) (foldr decFreeNamesD [] (tyConInstances x)))
    | (n, x) <- envTyCons env ]
    ++ [ (n, decFreeNamesD (classDec c) (foldr decFreeNamesD [] (classInstances c)))
       | (n, c) <- envClasses env ]
    ++ [ (n, typeNamesD (varType v) (maybeD decFreeNamesD (varDec v) []))
       | (n, v) <- envVars env ]
  , [ ((n, parent), parent : typeNamesD t [])
    | (n, (parent, t)) <- envDataCons env ]
  )

-- | Fail-closed cache refusals for the checked accessors.
data CasError
  = MalformedCasKey
  | BlankEntryTarget
  | InvalidEpoch EpochError
  deriving (Eq, Show)

-- | A well-formed key: both halves are 64-digit lowercase hex
-- SHA-256 digests (the 'spliceKey'/'epochSpliceKey' shape).
validCasKey :: CasKey -> Bool
validCasKey k = isDigest (ckExprHash k) && isDigest (ckEnvHash k)
  where
    -- One strict pass counting and checking (was 'length' plus
    -- 'all': two traversals of every digest).
    isDigest s = go (0 :: Int) s
    go n []
      | n == 64 = True
      | otherwise = False
    go n (c : cs)
      | n >= 64 = False
      | isHexLower c =
          let n' = n + 1
          in n' `seq` go n' cs
      | otherwise = False
    isHexLower c =
      (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

-- | Insert refusing malformed keys and blank entry targets instead
-- of poisoning the cache with unreachable or untyped entries.
cacheInsertChecked :: CasKey -> CasEntry -> SpliceCache -> Either CasError SpliceCache
cacheInsertChecked k entry cache
  | not (validCasKey k) = Left MalformedCasKey
  | blankPart (ceTarget entry) = Left BlankEntryTarget
  | otherwise = Right (cacheInsert k entry cache)

-- | Target-scoped lookup: a blank requested target, a malformed
-- key, or an entry stamped for another target is a deterministic
-- miss, never a cross-target hit.
cacheLookupTarget :: String -> CasKey -> SpliceCache -> Maybe CasEntry
cacheLookupTarget target k cache
  | blankPart target || not (validCasKey k) = Nothing
  | otherwise = case cacheLookup k cache of
      Just entry | ceTarget entry == target -> Just entry
      _other -> Nothing

-- | Epoch-scoped checked insert: recomputes the live epoch key (never a
-- hand-built key), then applies the same malformed-key / blank-target
-- refusals as 'cacheInsertChecked'. See Note [INV-COMP-008 epoch keying].
cacheInsertEpochChecked :: Epoch -> Exp -> ReifyEnv -> CasEntry -> SpliceCache -> Either CasError SpliceCache
cacheInsertEpochChecked epoch e env entry cache =
  case epochSpliceKeyChecked epoch e env of
    Left eerr -> Left (InvalidEpoch eerr)
    Right key -> cacheInsertChecked key entry cache

-- | Epoch- and target-scoped lookup: hit only when the entry was keyed
-- under the live 'Epoch', its key is well-formed, and it was stamped for
-- exactly the requested target. Retired epochs, foreign targets, and
-- malformed keys deterministically miss.
cacheLookupEpochTarget :: Epoch -> String -> Exp -> ReifyEnv -> SpliceCache -> Maybe CasEntry
cacheLookupEpochTarget epoch target e env cache
  | not (epochValid epoch) = Nothing
  | blankPart target = Nothing
  | otherwise = case cacheLookup key cache of
      Just entry | validCasKey key && ceTarget entry == target -> Just entry
      _other -> Nothing
  where
    key = epochSpliceKey epoch e env

-- | All names occurring in an expression (functions, constructors,
-- quoted names, and names inside types, patterns, and nested
-- declarations). The traversal over-approximates: binder names are
-- kept alongside mentioned names, so the slice never drops a
-- reification entry the splice can observe. Under-approximation here
-- would be a soundness bug (a stale cache hit across a semantic
-- change); over-approximation only costs a re-evaluation.
-- Collection is a single pass ('expNamesD' threads the accumulator).
expNames :: Exp -> [Name]
expNames e = expNamesD e []

-- | Collect every name in an expression, O(1) cons per name.
expNamesD :: Exp -> [Name] -> [Name]
expNamesD e acc = case e of
  VarE n -> n : acc
  ConE n -> n : acc
  LitE _ -> acc
  AppE f x -> expNamesD f (expNamesD x acc)
  AppTypeE f t -> expNamesD f (typeNamesD t acc)
  InfixE ml o mr -> maybeD expNamesD ml (expNamesD o (maybeD expNamesD mr acc))
  UInfixE a o b -> expNamesD a (expNamesD o (expNamesD b acc))
  ParensE x -> expNamesD x acc
  LamE ps b -> patsD ps (expNamesD b acc)
  LamCaseE cs -> foldr clauseNamesD acc cs
  TupE xs -> foldr (maybeD expNamesD) acc xs
  UnboxedTupE xs -> foldr (maybeD expNamesD) acc xs
  UnboxedSumE x _ _ -> expNamesD x acc
  ListE xs -> foldr expNamesD acc xs
  SigE x t -> expNamesD x (typeNamesD t acc)
  LetE ds b -> foldr decFreeNamesD (expNamesD b acc) ds
  CaseE s ms -> expNamesD s (foldr matchNamesD acc ms)
  CondE c t f -> expNamesD c (expNamesD t (expNamesD f acc))
  MultiIfE gs -> foldr (\(g, x) rest -> guardNamesD g (expNamesD x rest)) acc gs
  DoE ss -> foldr stmtNamesD acc ss
  CompE ss -> foldr stmtNamesD acc ss
  ArithSeqE r -> rangeNamesD r acc
  TExpE x -> expNamesD x acc
  SpliceE _ _ x -> expNamesD x acc
  QuoteE _ raw -> rawNamesD raw acc
  QuasiE _ raw -> rawNamesD raw acc

-- | Identifier tokens in a raw quote body, as wanted names. Quote
-- and quasi-quoter bodies carry source text, not 'Name's, so
-- dropping them sliced every reified dependency the body mentions
-- out of the environment (a stale hit across a semantic change).
-- Tokens are over-approximated soundly: a dotted token contributes
-- both its qualified and its bare last-segment name. Non-ASCII
-- identifier letters are not tokenised (a missed token only costs
-- the closure the structured scan would have supplied).
rawNamesD :: String -> [Name] -> [Name]
rawNamesD [] acc = acc
rawNamesD rest@(c : cs) acc
  | isRawStart c =
      let (tok, after) = span isRawTokChar rest
      in rawNamesD after (rawTokenNames tok acc)
  | otherwise = rawNamesD cs acc
  where
    isRawStart d = (d >= 'a' && d <= 'z') || (d >= 'A' && d <= 'Z') || d == '_'
    isRawTokChar d = isRawStart d || (d >= '0' && d <= '9') || d == '\'' || d == '.'

-- | Names for one raw token: bare, plus qualified when dotted.
rawTokenNames :: String -> [Name] -> [Name]
rawTokenNames tok acc =
  let segs = filter (not . null) (splitRawTok tok)
  in case segs of
    [] -> acc
    [s] -> mkNameQ Nothing s : acc
    _ -> mkNameQ Nothing (lastSeg segs) : mkNameQ (Just (joinRawTok (initSegs segs))) (lastSeg segs) : acc
  where
    splitRawTok [] = [""]
    splitRawTok (d : ds) = case d of
      '.' -> "" : splitRawTok ds
      _ -> case splitRawTok ds of
        [] -> [[d]]
        (h : t) -> (d : h) : t
    joinRawTok [] = ""
    joinRawTok [s] = s
    joinRawTok (s : ss) = s ++ "." ++ joinRawTok ss
    initSegs [] = []
    initSegs [_] = []
    initSegs (s : ss) = s : initSegs ss
    lastSeg [] = ""
    lastSeg [s] = s
    lastSeg (_ : ss) = lastSeg ss

-- | Fold an optional subtree into the accumulator.
maybeD :: (a -> [Name] -> [Name]) -> Maybe a -> [Name] -> [Name]
maybeD _ Nothing acc = acc
maybeD f (Just x) acc = f x acc

-- | Fold a pattern list into the accumulator (single pass).
patsD :: [Pat] -> [Name] -> [Name]
patsD ps acc = foldr patFreeNamesD acc ps

-- | Collect every name here into the accumulator.
clauseNamesD :: Clause -> [Name] -> [Name]
clauseNamesD (Clause ps b ds) acc =
  foldr patFreeNamesD (bodyNamesD b (foldr decFreeNamesD acc ds)) ps

-- | Collect every name here into the accumulator.
matchNamesD :: Match -> [Name] -> [Name]
matchNamesD (Match p b ds) acc =
  patFreeNamesD p (bodyNamesD b (foldr decFreeNamesD acc ds))

-- | All names occurring anywhere in a declaration: bound names,
-- constructor names, and names inside types, right-hand sides,
-- patterns, and nested declarations. Kept over-approximate so
-- 'sliceEnv' never drops an entry a splice transitively mentions.
-- Collection is a single pass ('decFreeNamesD' threads the
-- accumulator).
-- | Collect every name here, O(1) cons per name.
decFreeNamesD :: Dec -> [Name] -> [Name]
decFreeNamesD d acc = case d of
  FunD n cs -> n : foldr clauseNamesD acc cs
  ValD p b ds -> patFreeNamesD p (bodyNamesD b (foldr decFreeNamesD acc ds))
  DataD cx n bs _ cons ders ->
    n : typesD cx (foldr tyVarBndrFreeNamesD (foldr conFreeNamesD (foldr derivFreeNamesD acc ders) cons) bs)
  NewtypeD cx n bs _ c ders ->
    n : typesD cx (foldr tyVarBndrFreeNamesD (conFreeNamesD c (foldr derivFreeNamesD acc ders)) bs)
  TySynD n bs t -> n : foldr tyVarBndrFreeNamesD (typeNamesD t acc) bs
  ClassD cx n bs _ ds ->
    n : typesD cx (foldr tyVarBndrFreeNamesD (foldr decFreeNamesD acc ds) bs)
  InstanceD _ cx t ds ->
    typesD cx (typeNamesD t (foldr decFreeNamesD acc ds))
  SigD n t -> n : typeNamesD t acc
  KiSigD n t -> n : typeNamesD t acc
  ForeignD f -> foreignFreeNamesD f acc
  InfixD _ _ n -> n : acc
  DefaultD ts -> typesD ts acc
  PragmaD _ -> acc
  DataFamilyD n bs mk ->
    n : foldr tyVarBndrFreeNamesD (maybeD typeNamesD mk acc) bs
  OpenTypeFamilyD t -> typeNamesD t acc
  ClosedTypeFamilyD t eqs -> typeNamesD t (typesD eqs acc)
  PatSynD n p q -> n : patFreeNamesD p (patFreeNamesD q acc)
  PatSynSigD n t -> n : typeNamesD t acc
  RoleAnnotD n _ -> n : acc
  StandaloneDerivD _ cx t -> typesD cx (typeNamesD t acc)
  DefaultSigD n t -> n : typeNamesD t acc
  TySynEqn mn l r -> maybeD (:) mn (typeNamesD l (typeNamesD r acc))

-- | Fold a type list into the accumulator (single pass).
typesD :: [Type] -> [Name] -> [Name]
typesD ts acc = foldr typeNamesD acc ts

-- | Names occurring in one pattern: constructor names plus names
-- inside embedded types ('SigP', 'TypeP'), expressions ('ViewP'),
-- and nested patterns. Binder names are included (over-approx).
-- | Collect every name here into the accumulator.
patFreeNamesD :: Pat -> [Name] -> [Name]
patFreeNamesD p acc = case p of
  LitP _ -> acc
  VarP n -> n : acc
  WildP -> acc
  TupP ps -> patsD ps acc
  UnboxedTupP ps -> patsD ps acc
  UnboxedSumP q _ _ -> patFreeNamesD q acc
  ConP n ps -> n : patsD ps acc
  InfixP a n b -> patFreeNamesD a (n : patFreeNamesD b acc)
  UInfixP a n b -> patFreeNamesD a (n : patFreeNamesD b acc)
  ParensP q -> patFreeNamesD q acc
  TildeP q -> patFreeNamesD q acc
  BangP q -> patFreeNamesD q acc
  AsP n q -> n : patFreeNamesD q acc
  RecP n fs -> n : foldr (\(FieldPat fn q) rest -> fn : patFreeNamesD q rest) acc fs
  ListP ps -> patsD ps acc
  SigP q t -> patFreeNamesD q (typeNamesD t acc)
  ViewP x q -> expNamesD x (patFreeNamesD q acc)
  TypeP t -> typeNamesD t acc

-- | Constructor names plus names inside field types.
-- | Collect every name here into the accumulator.
conFreeNamesD :: Con -> [Name] -> [Name]
conFreeNamesD c acc = case c of
  NormalC n fs -> n : foldr (typeNamesD . snd) acc fs
  RecC n fs -> n : foldr (\(_, _, t) rest -> typeNamesD t rest) acc fs
  InfixC a n b -> typeNamesD (snd a) (n : typeNamesD (snd b) acc)
  ForallC bs cx k ->
    foldr tyVarBndrFreeNamesD (typesD cx (conFreeNamesD k acc)) bs
  GadtC ns fs t ->
    foldr (:) (foldr (typeNamesD . snd) (typeNamesD t acc) fs) ns
  RecGadtC ns fs t ->
    foldr (:) (foldr (\(_, _, u) rest -> typeNamesD u rest) (typeNamesD t acc) fs) ns

-- | Names bound by one type-variable binder, plus names in its kind.
-- | Collect every name here into the accumulator.
tyVarBndrFreeNamesD :: TyVarBndr -> [Name] -> [Name]
tyVarBndrFreeNamesD b acc = case b of
  PlainTV n -> n : acc
  KindedTV n k -> n : typeNamesD k acc

-- | Names in one deriving clause context.
-- | Collect every name here into the accumulator.
derivFreeNamesD :: DerivClause -> [Name] -> [Name]
derivFreeNamesD (DerivClause _ cx) acc = typesD cx acc

-- | The name a foreign declaration binds, plus names in its type.
-- | Collect every name here into the accumulator.
foreignFreeNamesD :: Foreign -> [Name] -> [Name]
foreignFreeNamesD f acc = case f of
  ImportF _ _ _ n t -> n : typeNamesD t acc
  ExportF _ _ n t -> n : typeNamesD t acc

-- | Names in a body.
-- | Collect every name here into the accumulator.
bodyNamesD :: Body -> [Name] -> [Name]
bodyNamesD b acc = case b of
  NormalB x -> expNamesD x acc
  GuardedB gs -> foldr (\(g, x) rest -> guardNamesD g (expNamesD x rest)) acc gs

-- | Names in a guard.
-- | Collect every name here into the accumulator.
guardNamesD :: Guard -> [Name] -> [Name]
guardNamesD g acc = case g of
  NormalG x -> expNamesD x acc
  PatG s -> stmtNamesD s acc

-- | Names in a statement, including bound patterns and local
-- @let@ declarations (over-approximating, see 'expNames').
-- | Collect every name here into the accumulator.
stmtNamesD :: Stmt -> [Name] -> [Name]
stmtNamesD s acc = case s of
  BindS p x -> patFreeNamesD p (expNamesD x acc)
  LetS ds -> foldr decFreeNamesD acc ds
  NoBindS x -> expNamesD x acc
  ParS xss -> foldr (\ss rest -> foldr stmtNamesD rest ss) acc xss

-- | Names in an arithmetic sequence.
-- | Collect every name here into the accumulator.
rangeNamesD :: Range -> [Name] -> [Name]
rangeNamesD r acc = case r of
  FromR x -> expNamesD x acc
  FromThenR x y -> expNamesD x (expNamesD y acc)
  FromToR x y -> expNamesD x (expNamesD y acc)
  FromThenToR x y z -> expNamesD x (expNamesD y (expNamesD z acc))

-- | Names in a type.
-- | Collect every name here, O(1) cons per name.
typeNamesD :: Type -> [Name] -> [Name]
typeNamesD t acc = case t of
  ForallT _ cx x -> typesD cx (typeNamesD x acc)
  AppT f x -> typeNamesD f (typeNamesD x acc)
  SigT x k -> typeNamesD x (typeNamesD k acc)
  VarT n -> n : acc
  ConT n -> n : acc
  PromotedT n -> n : acc
  TupleT _ -> acc
  UnboxedTupleT _ -> acc
  UnboxedSumT _ -> acc
  ArrowT -> acc
  EqualityT -> acc
  ListT -> acc
  PromotedTupleT _ -> acc
  PromotedNilT -> acc
  PromotedConsT -> acc
  StarT -> acc
  ConstraintT -> acc
  LitT _ -> acc
  WildCardT -> acc
  InfixT a n b -> typeNamesD a (n : typeNamesD b acc)
  UInfixT a n b -> typeNamesD a (n : typeNamesD b acc)
  ParensT x -> typeNamesD x acc
  AppKindT x k -> typeNamesD x (typeNamesD k acc)
  ImplicitParamT _ x -> typeNamesD x acc

-- | SHA-256 hex of a canonical string.
hexOf :: String -> String
hexOf s = hashToHex (hashRaw (BC.pack s))

-- | Render a cache key for logs and goldens.
renderKey :: CasKey -> String
renderKey k = ckExprHash k ++ ":" ++ ckEnvHash k

-- | Canonical rendering of a reification environment: every entry
-- sorted by name, declarations rendered structurally. Sorting uses
-- 'Data.List.sortOn' (merge sort, O(N log N)); rendering is a single
-- 'ShowS' pass (O(1) append per fragment). Output is byte-identical
-- to the pre-B3 implementation.
renderEnv :: ReifyEnv -> String
renderEnv env = showsEnv env ""

-- | 'renderEnv' as a 'ShowS' difference list.
showsEnv :: ReifyEnv -> ShowS
showsEnv env =
  showString "tycons{" . foldShows showsTyCon (sortOn fst (envTyCons env)) . showString "}"
    . showString "classes{" . foldShows showsClass (sortOn fst (envClasses env)) . showString "}"
    . showString "vars{" . foldShows showsVar (sortOn fst (envVars env)) . showString "}"
    . showString "datacons{" . foldShows showsDataCon (sortOn fst (envDataCons env)) . showString "}"
  where
    showsTyCon (n, e) =
      showsName n . showChar '=' . showsDec (tyConDec e)
        . showChar '<' . foldShows showsDec (tyConInstances e) . showChar '>'
        . showChar '[' . foldShows showsRole (tyConRoles e) . showString "];"
    showsClass (n, c) =
      showsName n . showChar '=' . showsDec (classDec c)
        . showChar '<' . foldShows showsDec (classInstances c) . showString ">;"
    showsVar (n, v) =
      showsName n . showChar ':' . showsType (varType v)
        . maybe id (\d -> showChar '=' . showsDec d) (varDec v) . showChar ';'
    showsDataCon (n, (parent, t)) =
      showsName n . showChar '@' . showsName parent . showChar ':' . showsType t . showChar ';'

-- | Fold rendered items into one 'ShowS' pass (no intermediate
-- per-element 'String's).
foldShows :: (a -> ShowS) -> [a] -> ShowS
foldShows f xs = foldr (\x rest -> f x . rest) id xs
