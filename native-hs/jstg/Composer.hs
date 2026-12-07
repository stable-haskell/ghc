-- SPDX-License-Identifier: Apache-2.0
-- | Compose the committed envelope and expression slices over 'JVal'
-- (second checker, never the oracle).
--
-- Toolchain: @/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc@
-- @ghc --make -Wall@, base-only (base-4.22.0.0); no cabal, no extra
-- packages, no handwritten FFI. The JSON layer is the committed
-- 'Jstg.Json' module (imported read-only); the verdict constructors
-- are the committed 'Validate.Verdict' (this composer owns no verdict
-- fork: @Validate@, @ExprValidate@, @CaseValidate@ and @LetValidate@
-- are imported read-only and never edited).
--
-- Composition contract, each citing @schemas/jstg-v2.schema.json@
-- (frozen, read-only):
--
-- * The envelope ('Validate.validateDoc': R-TOP through R-CON plus
--   R-BIND\/R-REPS\/R-CLOSURE\/R-CONRHS shallow legs) runs first. Its
--   'Fail' refuses and its 'Uncovered' (duplicate top-level binder
--   identities, unknown item or @rhs@ kinds) propagates unchanged:
--   'Uncovered' is never a pass anywhere in this module.
-- * On an envelope 'Pass', the delivered whole-document slices run
--   next over the same document: 'BinderValidate.validateBinders'
--   (V3.2\/V3.3\/V3.4 binder ownership\/uniqueness\/ordinals),
--   'ScopeValidate.validateScope' (V4.1 lexical\/global reference
--   resolution), and 'FreeValidate.validateFree' (V4.2
--   captured-free-list legality), plus the seam arity walk
--   ('checkConAritySeam': use-site PrimRep arity balance with depth
--   fuel, see Note [W189 seam composer arity walk]). A slice 'Fail'
--   refuses; a slice 'Uncovered' stays uncovered. The slices'
--   schema\/header precondition is NOT discharged by this bare
--   composition: the actual barrier is 'FullValidation', and bare
--   'Composer' callers must establish the schema\/header prereqs
--   themselves; a document the envelope admits but a slice rejects
--   is refused (or left uncovered), never passed on the deep legs
--   alone.
-- * NOT wired here (still 'Uncovered' or deferred, never a pass):
--   V4.3 external-table exactness, V9.1\/V9.2\/V9.3
--   constructor\/tycon tables, feature flags, and every deeper shape
--   no slice owns.
--   This composition is therefore not full-schema validation, and
--   no verdict here claims it.
-- * On an envelope 'Pass', every top-level @bind@ entry's @rhs@ is
--   deepened by 'validateRhsDeep': closure @args@ elements go to
--   'ExprValidate.validateLocalBinder' (R-BINDER), closure @free@
--   elements go to 'ExprValidate.validateIdentity' (R-IDENT),
--   constructor @args@ elements go to 'ExprValidate.validateArg'
--   (R-ARG), and every @body@ goes to 'validateExprFull'. A nested
--   deep 'Fail' refuses; a nested 'Uncovered' stays uncovered.
-- * 'validateExprFull' is the recursive expression seam: the in-slice
--   @lit@\/@app@\/@con@\/@op@ forms go to 'ExprValidate.validateExpr'
--   (R-EXPR and below), @case@ goes to 'CaseValidate.validateCase'
--   with this module as the callback (R-CASE and below), and
--   @let@\/@let-no-escape@ first takes the shallow
--   'LetValidate.validateLet' verdict (R-LET and below) and, on
--   'Pass', deepens each @binds@ entry (@binder@ via R-BINDER, @rhs@
--   via 'validateRhsDeep') and the @body@ via 'validateExprFull'.
--   @tick@ takes 'TickValidate.validateTick' (R-TICK) with this
--   module as the body callback. A missing or unknown @e@
--   discriminator, and any deeper shape no slice owns, yield
--   'Uncovered', never a pass.
--
-- Helpers this module needs but no slice exports (closed-object
-- discipline, the closure @update@\/@ccs@ enums, the @ticks@ enum, the
-- constructor identity, the rep vocabulary for @type_reps@) are
-- replicated locally with schema citations, mirroring how the sibling
-- slices replicate rather than depend.
module Composer
  ( validateComposed
  , validateComposedJson
  , validateExprFull
  , validateRhsDeep
  ) where

import qualified BinderValidate
import qualified CaseValidate
import Data.List (sortOn)
import qualified ExprValidate
import qualified FreeValidate
import Jstg.Json (JVal (..), parseJson)
import qualified LetValidate
import qualified ScopeValidate
import qualified TickValidate
import Validate (Verdict (..))
import qualified Validate

-- | Parse then compose; a JSON syntax error is a 'Fail'.
validateComposedJson :: String -> Verdict
validateComposedJson input =
  case parseJson input of
    Left err -> Fail ("json syntax: " ++ err)
    Right val -> validateComposed val

-- | Envelope first, then the whole-document slices, then the
-- per-binding deepening. An envelope 'Fail' or 'Uncovered'
-- propagates unchanged; only an envelope 'Pass' reaches the slices
-- and the deep legs. 'combine' keeps refusal priority (first
-- 'Fail', else first 'Uncovered'), so a stricter slice verdict is
-- never masked by a passing deep leg.
validateComposed :: JVal -> Verdict
validateComposed v@(JObj top) =
  case Validate.validateDoc v of
    Pass ->
      case lookup "bindings" top of
        Just (JArr items) ->
          combine
            [ checkEach deepItem items
            , BinderValidate.validateBinders v
            , ScopeValidate.validateScope v
            , FreeValidate.validateFree v
            , checkConAritySeam top
            ]
        _ -> Fail "R-TOP: bindings is not an array"
    other -> other
validateComposed v = Validate.validateDoc v

-- | Deepen one top-level @bindings@ element. @bind@ entries deepen
-- each @rhs@; @string@ entries carry no expressions. Anything else is
-- outside the rule set ('Uncovered'); it is unreachable after an
-- envelope 'Pass' and is kept only so this function never passes
-- what the envelope did not admit.
deepItem :: JVal -> Verdict
deepItem (JObj kvs) =
  case lookup "kind" kvs of
    Just (JStr "bind") ->
      case lookup "binds" kvs of
        Just (JArr binds) -> checkEach deepBindEntry binds
        _ -> Fail "R-BIND: bind item needs binds array and rec"
    Just (JStr "string") -> Pass
    Just (JStr k) -> Uncovered ("outside rule set: bindings item kind: " ++ k)
    _ -> Fail "R-BIND: bindings item has no string kind"
deepItem _ = Fail "R-BIND: bindings item is not an object"

-- | Deepen one top-level @binds@ entry: the @binder@ shape already
-- passed the envelope, so only the @rhs@ is deepened here.
deepBindEntry :: JVal -> Verdict
deepBindEntry (JObj kvs) =
  case lookup "rhs" kvs of
    Just rhs@(JObj _) -> validateRhsDeep rhs
    _ -> Fail "R-BIND: bind entry needs binder and rhs objects"
deepBindEntry _ = Fail "R-BIND: bind entry is not an object"

-- Note [B3 JSTG Frontend Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Audit: this composer is already input-linear.  'checkEach' consumes
-- each mapped segment in order with no intermediate verdict list (one
-- worker call per element, short-circuit on the leftmost 'Fail'),
-- 'thenCombine' chains segment pairs without building verdict lists,
-- and every per-node probe ('lookup' over constant-size closed
-- objects) is O(1).  No traversal here re-scans its input, so no
-- rewrite was needed; the validator slices it drives
-- ('BinderValidate', 'ExternalValidate', 'FeatureValidate',
-- 'CanonicalValidate') carry their own O(N log N) linearizations.
-- See Note [B3 JSTG Frontend Perf] in 'NativeUnlit' for the
-- slice-wide linearization contract.
--
-- | Fused single-pass conjunction over one mapped segment: the same
-- verdict as 'combine' over 'map' of the worker (the leftmost 'Fail'
-- wins, else the leftmost 'Uncovered', else 'Pass'), but the worker
-- results are consumed in order with no intermediate verdict list.
-- A leftmost 'Fail' returns without forcing later workers, exactly
-- as the lazy 'combine' would.
checkEach :: (JVal -> Verdict) -> [JVal] -> Verdict
checkEach _ [] = Pass
checkEach worker (item : rest) =
  case worker item of
    Fail err -> Fail err
    Pass -> checkEach worker rest
    Uncovered found -> case checkEach worker rest of
      Fail err -> Fail err
      Pass -> Uncovered found
      Uncovered _later -> Uncovered found

-- | Two-verdict conjunction matching 'combine' over a pair: a 'Fail'
-- on either side refuses (the left one when both fail), else the
-- leftmost 'Uncovered' is kept. Segment combinators chain with this
-- instead of building and concatenating intermediate verdict lists.
thenCombine :: Verdict -> Verdict -> Verdict
thenCombine (Fail err) _ = Fail err
thenCombine _ (Fail err) = Fail err
thenCombine (Uncovered found) _ = Uncovered found
thenCombine _ verdict = verdict

-- | Deepen a right-hand side. Dispatch mirrors R-LET-RHS (schema
-- @$defs\/rhs@: closed @oneOf@ of @closure@, @conRhs@), so an unknown
-- @kind@ is a 'Fail', never Uncovered.
validateRhsDeep :: JVal -> Verdict
validateRhsDeep (JObj kvs) =
  case lookup "kind" kvs of
    Just (JStr "closure") -> deepClosure kvs
    Just (JStr "con") -> deepCon kvs
    Just (JStr k) -> Fail ("R-LET-RHS: unknown rhs kind: " ++ k)
    _ -> Fail "R-LET-RHS: rhs has no string kind"
validateRhsDeep _ = Fail "R-LET-RHS: rhs is not an object"

-- | Deepen a @closure@ rhs (schema @$defs\/closure@): the envelope
-- legs first (required keys, @kind@ const, @update@\/@ccs@ enums,
-- @type_reps@\/@dead_end@ optionals), then @args@ via R-BINDER,
-- @free@ via R-IDENT, and @body@ via 'validateExprFull'.
deepClosure :: [(String, JVal)] -> Verdict
deepClosure kvs =
  case closureContainers kvs of
    Left err -> Fail ("R-CLOSURE: " ++ err)
    Right (args, free, body) ->
      thenCombine
        (checkEach ExprValidate.validateLocalBinder args)
        (thenCombine
          (checkEach ExprValidate.validateIdentity free)
          (validateExprFull body))

-- | Deepen a @con@ rhs (schema @$defs\/conRhs@): the envelope legs
-- first (required keys, @kind@ const, @ccs@ enum, @ticks@
-- @minItems: 1@), then the @con@ constructor identity and each
-- @args@ element via R-ARG.
deepCon :: [(String, JVal)] -> Verdict
deepCon kvs =
  case conContainers kvs of
    Left err -> Fail ("R-CONRHS: " ++ err)
    Right (conIdent, args) ->
      case constructorIdentity conIdent of
        Left err -> Fail ("R-CONRHS: " ++ err)
        Right () -> checkEach ExprValidate.validateArg args

-- | The recursive expression seam. In-slice leaves go to R-EXPR;
-- @case@ recurses through 'CaseValidate' with this module as the
-- callback; @let@\/@let-no-escape@ deepens through 'deepLet';
-- @tick@ checks the R-TICK envelope through 'TickValidate' with
-- this module as the body callback (a nested 'Fail' refuses, a
-- nested 'Uncovered' stays uncovered). Unknown shapes are outside
-- every slice: 'Uncovered', never a pass.
validateExprFull :: JVal -> Verdict
validateExprFull v@(JObj kvs) =
  case lookup "e" kvs of
    Just (JStr e)
      | e `elem` ["lit", "app", "con", "op"] -> ExprValidate.validateExpr v
      | e == "case" -> CaseValidate.validateCase validateExprFull v
      | e == "let" || e == "let-no-escape" -> deepLet v
      | e == "tick" -> TickValidate.validateTick validateExprFull v
      | otherwise -> Uncovered ("outside expression slice: expression kind: " ++ e)
    _ -> Uncovered "outside expression slice: expression has no string e"
validateExprFull _ = Fail "R-EXPR: expression is not an object"

-- | Deepen a @let@\/@let-no-escape@ node (schema @$defs\/letExpr@):
-- the shallow 'LetValidate' verdict first, then each @binds@ entry
-- (@binder@ via R-BINDER, @rhs@ via 'validateRhsDeep') and the
-- @body@ via 'validateExprFull'. A shallow 'Fail' or 'Uncovered'
-- propagates unchanged.
deepLet :: JVal -> Verdict
deepLet v@(JObj kvs) =
  case LetValidate.validateLet v of
    Fail err -> Fail err
    Uncovered u -> Uncovered u
    Pass ->
      case (lookup "binds" kvs, lookup "body" kvs) of
        (Just (JArr binds), Just body@(JObj _)) ->
          thenCombine (checkEach deepLetBind binds) (validateExprFull body)
        _ -> Fail "R-LET: binds array and body object missing after shallow pass"
deepLet _ = Fail "R-LET: let is not an object"

-- | Deepen one nested @binds@ entry.
deepLetBind :: JVal -> Verdict
deepLetBind (JObj kvs) =
  case (lookup "binder" kvs, lookup "rhs" kvs) of
    (Just binder@(JObj _), Just rhs@(JObj _)) ->
      combine [ExprValidate.validateLocalBinder binder, validateRhsDeep rhs]
    _ -> Fail "R-LET: binds entry needs binder and rhs objects"
deepLetBind _ = Fail "R-LET: binds entry is not an object"

-- | Verdict conjunction with refusal priority: the first 'Fail'
-- wins, else the first 'Uncovered' wins, else 'Pass'. In
-- particular 'Uncovered' never becomes a pass. This strict
-- left-to-right recursion observes the same priority as the former
-- right fold (a leftmost 'Fail' returns without forcing the tail;
-- an 'Uncovered' head still scans the tail for a later 'Fail'),
-- but evaluates each verdict once with no fold-closure chain.
combine :: [Verdict] -> Verdict
combine [] = Pass
combine (Fail err : _) = Fail err
combine (Pass : rest) = combine rest
combine (Uncovered found : rest) =
  case combine rest of
    Fail err -> Fail err
    Pass -> Uncovered found
    Uncovered _later -> Uncovered found

-- Note [W189 seam composer arity walk]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Whole-document PrimRep arity balance plus depth fuel over the
-- envelope-admitted tree (the envelope half of the seam is
-- Note [W189 seam envelope gates] in Validate; see Note [W189 seam
-- envelope gates] in Validate):
--
-- * Every @con@ rhs and every @con@ expression must apply its
--   @constructors@-table @rep_arity@ many @args@, or the document is
--   refused ('R-CON: ...', the same needle the envelope gate reports
--   for top-level uses). A constructor missing from the table is
--   skipped (V9.1 owns table absence); a use missing a @con@ object
--   or @args@ array is skipped (the dispatched slices own malformed
--   shapes). Counts compare as canonical digit strings, so no
--   unbounded conversion runs and no new import is needed for the
--   comparison itself.
-- * The walk carries explicit depth fuel ('maxSeamDepth'): the
--   canonical text gate admits at most 2048 simultaneously-open
--   containers and 'Jstg.Json' parses at most 4096 nested containers,
--   so no text-admitted document can trip the fuel; a deeper
--   in-memory tree is refused fail-closed ('Uncovered', never a pass
--   -- mirroring the canonical preflight's bound exceedance) instead
--   of recursed blindly. JSON has no back-references, so a cycle
--   cannot be expressed -- unbounded self-nesting is the
--   cycle-shaped blow-up this fuel guards.
maxSeamDepth :: Int
maxSeamDepth = 4096

-- | Whole-document constructor-arity balance with depth fuel. Runs on
-- the envelope-admitted top level, last in the slice conjunction so
-- no existing refusal is masked.
checkConAritySeam :: [(String, JVal)] -> Verdict
checkConAritySeam top =
  case lookup "bindings" top of
    Just (JArr items) -> checkEach (walkVal table maxSeamDepth) items
    _ -> Fail "R-TOP: bindings is not an array"
  where
    table =
      case lookup "constructors" top of
        Just (JArr cons) -> concatMap tableRow cons
        _ -> []
    -- See Note [Post-unarisation field_reps arity] in Validate.hs.
    tableRow (JObj e) =
      case lookup "id" e of
        Just (JObj ident) ->
          case lookup "field_reps" e of
            Just (JArr reps) -> [(identKey ident, show (length reps))]
            _ ->
              case lookup "rep_arity" e of
                Just (JNum raw) -> [(identKey ident, raw)]
                _ -> []
        _ -> []
    tableRow _ = []

-- | One generic step: refuse an unbalanced @con@ use, refuse past the
-- depth fuel, else descend into every child value.
walkVal :: [(String, String)] -> Int -> JVal -> Verdict
walkVal _ fuel _ | fuel < 0 = Uncovered "seam container depth bound exceeded"
walkVal _ _ (JNum _) = Pass
walkVal _ _ (JStr _) = Pass
walkVal _ _ (JBool _) = Pass
walkVal _ _ JNull = Pass
walkVal table fuel (JArr xs) = checkEach (walkVal table (fuel - 1)) xs
walkVal table fuel (JObj kvs) =
  case conUseArity table kvs of
    Just verdict -> verdict
    Nothing -> checkEach (walkVal table (fuel - 1)) (map snd kvs)

-- | Balance one @con@-shaped object: a @con@ rhs (@kind@) or a @con@
-- expression (@e@) whose @args@ count disagrees with the table
-- @rep_arity@ for its @con@ identity. Anything else (or a
-- table-absent constructor) is 'Nothing': other slices own shapes,
-- V9.1 owns absence.
conUseArity :: [(String, String)] -> [(String, JVal)] -> Maybe Verdict
conUseArity table kvs =
  case (lookup "e" kvs, lookup "kind" kvs) of
    (Just (JStr "con"), _) -> useSite "expression"
    (_, Just (JStr "con")) -> useSite "rhs"
    _ -> Nothing
  where
    useSite what =
      case (lookup "con" kvs, lookup "args" kvs) of
        (Just (JObj con), Just (JArr args)) ->
          case lookup (identKey con) table of
            Just raw
              | show (length args) /= raw ->
                  Just (Fail ("R-CON: con " ++ what ++ " has " ++ show (length args) ++ " args but table rep_arity is " ++ raw))
            _ -> Nothing
        _ -> Nothing

-- | Canonical identity key: the same total rendering
-- ('Validate' uses its own 'canonicalIdent' for the same purpose)
-- applied to both table entries and use sites, so key order never
-- decides equality.
identKey :: [(String, JVal)] -> String
identKey kvs = show (sortOn fst kvs)

-- | Closed-object key discipline (schema @additionalProperties: false@
-- plus @required@): every required key present, no other key admitted.
closedKeys :: [String] -> [String] -> [(String, JVal)] -> Either String ()
closedKeys required optional kvs = do
  let names = map fst kvs
  mapM_ (requireName names) required
  case filter (`notElem` (required ++ optional)) names of
    (k : _) -> Left ("unexpected key: " ++ k)
    [] -> Right ()

-- | Required-key probe over one key-name pass: the names are computed
-- once by 'closedKeys' instead of once per required key.
requireName :: [String] -> String -> Either String ()
requireName names k
  | k `elem` names = Right ()
  | otherwise = Left ("missing key: " ++ k)

getKey :: String -> [(String, JVal)] -> Either String JVal
getKey k kvs =
  case lookup k kvs of
    Just v -> Right v
    Nothing -> Left ("missing key: " ++ k)

-- | Schema @$defs\/name@ (@minLength: 1@).
checkName :: JVal -> Either String ()
checkName (JStr s) | not (null s) = Right ()
checkName _ = Left "expected a non-empty string"

-- | Schema @$defs\/closure@ @update@ enum.
checkUpdate :: JVal -> Either String ()
checkUpdate (JStr u)
  | u `elem` ["reentrant", "updatable", "single-entry", "jumped-to"] = Right ()
checkUpdate _ = Left "unknown closure update"

-- | Schema @$defs\/ccs@.
checkCcs :: JVal -> Either String ()
checkCcs (JStr c)
  | c `elem` ["current", "dont-care", "caf", "singleton"] = Right ()
checkCcs _ = Left "unknown ccs"

-- | Schema @$defs\/tickKind@.
checkTickKind :: JVal -> Either String ()
checkTickKind (JStr t)
  | t `elem` ["prof", "hpc", "breakpoint", "source"] = Right ()
checkTickKind _ = Left "unknown tick kind"

-- | Schema @$defs\/rep@ pattern, including @vec:N:T@ (mirrors the
-- R-REPS vocabulary of the envelope slice).
checkRep :: JVal -> Either String ()
checkRep (JStr r) | validRep r = Right ()
checkRep (JStr r) = Left ("bad rep: " ++ r)
checkRep _ = Left "rep is not a string"

validRep :: String -> Bool
validRep r | r `elem` baseReps = True
validRep ('v' : 'e' : 'c' : ':' : rest) = validVec rest
validRep _ = False

baseReps :: [String]
baseReps =
  [ "lifted", "unlifted", "boxed"
  , "int", "int8", "int16", "int32", "int64"
  , "word", "word8", "word16", "word32", "word64"
  , "addr", "float", "double"
  ]

validVec :: String -> Bool
validVec s =
  case break (== ':') s of
    (n, ':' : t) -> validVecNat n && t `elem` vecTypes
    _ -> False

vecTypes :: [String]
vecTypes =
  [ "int8", "int16", "int32", "int64"
  , "word8", "word16", "word32", "word64"
  , "float", "double"
  ]

-- | Canonical non-negative decimal: @0@ or @[1-9][0-9]*@.
validVecNat :: String -> Bool
validVecNat "0" = True
validVecNat (c : cs) = c >= '1' && c <= '9' && all (`elem` "0123456789") cs
validVecNat _ = False

-- | Schema @$defs\/reps@ container (members via the rep vocabulary).
checkRepsArray :: JVal -> Either String ()
checkRepsArray (JArr xs) = mapM_ checkRep xs
checkRepsArray _ = Left "reps is not an array"

-- | Schema @$defs\/constructorIdentity@ (@entity@ constructor, @ns@ d).
constructorIdentity :: JVal -> Either String ()
constructorIdentity (JObj kvs) = do
  closedKeys ["entity", "module", "name", "ns", "unit"] [] kvs
  case lookup "entity" kvs of
    Just (JStr "constructor") -> Right ()
    _ -> Left "wrong entity const"
  getKey "module" kvs >>= checkName
  getKey "name" kvs >>= checkName
  getKey "unit" kvs >>= checkName
  case lookup "ns" kvs of
    Just (JStr "d") -> Right ()
    _ -> Left "constructor ns is not d"
constructorIdentity _ = Left "expected a constructor identity object"

-- | Closure envelope legs (schema @$defs\/closure@): required keys,
-- @kind@ const, @update@\/@ccs@ enums, array @args@\/@free@, object
-- @body@, optional @type_reps@ and @dead_end@ const true. Returns the
-- dispatched containers.
closureContainers :: [(String, JVal)] -> Either String ([JVal], [JVal], JVal)
closureContainers kvs = do
  closedKeys ["args", "body", "ccs", "free", "kind", "update"] ["type_reps", "dead_end"] kvs
  case lookup "kind" kvs of
    Just (JStr "closure") -> Right ()
    _ -> Left "closure kind is not closure"
  getKey "update" kvs >>= checkUpdate
  getKey "ccs" kvs >>= checkCcs
  args <- getKey "args" kvs
  argsList <- case args of
    JArr items -> Right items
    _ -> Left "closure args is not an array"
  free <- getKey "free" kvs
  freeList <- case free of
    JArr items -> Right items
    _ -> Left "closure free is not an array"
  body <- getKey "body" kvs
  case body of
    JObj _ -> Right ()
    _ -> Left "closure body is not an object"
  case lookup "type_reps" kvs of
    Just v -> checkRepsArray v
    Nothing -> Right ()
  case lookup "dead_end" kvs of
    Just (JBool True) -> Right ()
    Just _ -> Left "dead_end is not const true"
    Nothing -> Right ()
  Right (argsList, freeList, body)

-- | Constructor-rhs envelope legs (schema @$defs\/conRhs@): required
-- keys, @kind@ const @con@, @ccs@ enum, object @con@, array @args@,
-- optional @ticks@ with @minItems: 1@. Returns the dispatched
-- containers.
conContainers :: [(String, JVal)] -> Either String (JVal, [JVal])
conContainers kvs = do
  closedKeys ["args", "ccs", "con", "kind"] ["ticks"] kvs
  case lookup "kind" kvs of
    Just (JStr "con") -> Right ()
    _ -> Left "con rhs kind is not con"
  getKey "ccs" kvs >>= checkCcs
  conIdent <- getKey "con" kvs
  case conIdent of
    JObj _ -> Right ()
    _ -> Left "con is not an object"
  args <- getKey "args" kvs
  argsList <- case args of
    JArr items -> Right items
    _ -> Left "con rhs args is not an array"
  case lookup "ticks" kvs of
    Just (JArr ticks) | not (null ticks) -> mapM_ checkTickKind ticks
    Just _ -> Left "con rhs ticks needs minItems 1"
    Nothing -> Right ()
  Right (conIdent, argsList)
