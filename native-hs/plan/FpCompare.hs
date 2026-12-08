-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Additive IEEE comparison seam for direct Float# and Double#
-- two-argument-to-Int# predicates (Goal 0029; pre-freeze, source-UNRUN).
--
-- This module admits the narrow source envelope only: one selected, closed,
-- reentrant worker with two ordered [float] or [double] formals whose body
-- is exactly one direct comparison primop applied to those two formals,
-- returning Int#. It emits NO PlanModel plan: the frozen v1.4 vocabulary
-- (PlanModel.hs) carries FP bitcasts plus fadd/dadd and has NO fcmp/dcmp
-- operation, and shared files stay frozen until the integrator wires the
-- seam. The emission side is specified here as pure data
-- ('FpCmpOp', 'CmpKind', 'CmpTest' cascade) with proposed wire names, so a
-- later gate can promote it without changing this admission.
--
-- Pinned GHC primop spellings (primops/vendor/primops.txt.pp, never
-- invented): FloatGtOp "gtFloat#" (line 1301), FloatGeOp "geFloat#"
-- (1302), FloatEqOp "eqFloat#" (1304), FloatNeOp "neFloat#" (1308),
-- FloatLtOp "ltFloat#" (1312), FloatLeOp "leFloat#" (1313); DoubleGtOp
-- ">##" (1111), DoubleGeOp ">=##" (1114), DoubleEqOp "==##" (1117),
-- DoubleNeOp "/=##" (1122), DoubleLtOp "<##" (1127), DoubleLeOp "<=##"
-- (1130). Raw bit-level lcmp/integer comparison is INVALID for float
-- comparison: it cannot reproduce unordered (NaN) or signed-zero
-- semantics, so no such lowering is offered here.
--
-- Caller prerequisites mirror the sibling projectors: the pinned JSTG
-- document has passed canonical JSON, schema/header/semantic validation
-- and input resource bounds. Hashes are caller-provided assertions over
-- the actual document/source bytes, not semantic proofs. MethodSpec
-- supplies the existing compiler-resolved owner/entry label and banks.
module FpCompare
  ( FpLane (..)
  , FpRel (..)
  , FpClass (..)
  , CmpKind (..)
  , FpCmpOp (..)
  , CmpTest (..)
  , Arm (..)
  , FpCompareSpec (..)
  , projectFpCompareSpec
  , laneOfFormals
  , relOfOp
  , cmpKindFor
  , cmpOpFor
  , proposedWireOp
  , proposedGate
  , cascadeFor
  , allClasses
  , classRank
  , decide
  , simulate
  , truthTable
  ) where

import Control.Monad (unless)
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import T1Encoder (selectTopWorker)

-- Note [B3 Fp Char Plan Perf]
-- Single-pass plan projection for the FP\/Char projector slice.
--
-- The JSON projectors below used to validate each identity object with up
-- to seven linear traversals: a @map fst@ plus @all elem@ allowlist probe,
-- three 'text' reads, and three 'lookup' probes, each re-walking the same
-- tiny field list, on top of a two-pass duplicate-key probe (@map fst@,
-- 'Set.fromList', then 'length'). 'collectIdentCells' folds each validated
-- object ONCE, collecting the closed-key verdict plus every cell the
-- validators read; validation order and every diagnostic match the old
-- scans exactly (keys are unique after 'object', so first-wins equals the
-- old 'lookup'). 'noDupKeys' probes duplicates in the same single pass
-- with no intermediate key list. Canonical bounded-int spellings
-- ('canonicalOrd' and friends) fuse the old @length@\/@all@\/lexicographic
-- multi-pass into one strict walk of at most eleven characters with
-- identical verdicts. Multi-way operation tables ('relOfOp') match the
-- name directly instead of rebuilding and scanning an association list
-- per call. Plan code assembles with one 'concat' traversal rather than a
-- left-nested @++@ spine. The AST projectors hoist the wanted-worker key
-- out of the per-binder match, compare closed @ccs@\/rep pairs directly,
-- and fuse hex\/length validation into single strict passes. Scope
-- threading ('ByteArrayLifecycleEmit') and saturation environments
-- ('EqualProject') ride keyed 'Map's instead of repeated association
-- scans (keys are 'show'-injective full identities; newest binding wins
-- on both sides). 'FinishedMethod' validation collects branch targets,
-- recorded labels and info keys in single passes with 'Set' membership.
-- No new flags, no weakened refusals: every error string is byte-identical
-- to the old traversal's.

-- | Operand lane of the worker formals.
data FpLane = FpFloat | FpDouble
  deriving (Eq, Show)

-- | The six relations, lane-independent.
data FpRel = FpLt | FpLe | FpEq | FpNe | FpGe | FpGt
  deriving (Eq, Show)

-- | IEEE operand classes at class granularity. Normals of either sign
-- share one class per sign; payloads and NaN signaling/quiet flavors are
-- not distinguished (no signaling-NaN payload claim, per ADR 0028).
data FpClass
  = CNaN
  | CNegInf
  | CNegNum
  | CNegDenorm
  | CNegZero
  | CPosZero
  | CPosDenorm
  | CPosNum
  | CPosInf
  deriving (Eq, Show, Enum, Bounded)

-- | Which NaN-stranded value the physical comparison must produce.
-- KStrandedHigh strands NaN to +1 (JVM fcmpg/dcmpg); KStrandedLow
-- strands NaN to -1 (JVM fcmpl/dcmpl). Ordered operands always yield
-- the sign of (left rank - right rank); +0 and -0 compare equal (0).
data CmpKind = KStrandedHigh | KStrandedLow
  deriving (Eq, Show)

-- | Proposed physical comparison operations, one per lane per NaN
-- polarity. These do NOT exist in the frozen PlanModel vocabulary;
-- wire names and the gate literal below are the explicit seam proposal
-- for the integrator (decoder, typed verifier, writer, route, gate).
data FpCmpOp = FCmpG | FCmpL | DCmpG | DCmpL
  deriving (Eq, Show)

-- | Branch tests expressible with the EXISTING integer branch vocabulary
-- (ifeq/iflt shape): test the single comparison int against zero, or
-- take the arm unconditionally (fallthrough position).
data CmpTest = IsZero | IsNegative
  deriving (Eq, Show)

-- | One cascade arm: the first matching test wins; 'Arm Nothing' is the
-- final fallthrough. Values are Int# 0/1 carried in the Fiber word lane.
data Arm = Arm (Maybe CmpTest) Integer
  deriving (Eq, Show)

-- | Admitted comparison worker: lane, relation, physical op choice and
-- the bank slots of the left/right operands (first formal reads slot 2,
-- second reads slot 4, mirroring the sibling projectors).
data FpCompareSpec = FpCompareSpec
  { specLane :: FpLane
  , specRel :: FpRel
  , specCmp :: FpCmpOp
  , specLeftSlot :: Int
  , specRightSlot :: Int
  } deriving (Eq, Show)

-- | Resolve the lane of two formal rep annotations. Mixed lanes refuse.
-- Pinned source spellings per lane (Float: @ltFloat#@\/@leFloat#@\/
-- @eqFloat#@\/@neFloat#@\/@geFloat#@\/@gtFloat#@; Double: @<##@\/@<=##@\/
-- @==##@\/@\/=##@\/@>=##@\/@>##@ from primops.txt.pp lines 1111-1130).
-- Any other operation name refuses, including plusFloat#, +##, integer
-- predicates and invented compare names: raw bit-level comparison is not
-- a valid float comparison.
laneOfFormals :: [String] -> [String] -> Either String FpLane
laneOfFormals ["float"] ["float"] = Right FpFloat
laneOfFormals ["double"] ["double"] = Right FpDouble
laneOfFormals first second = Left
  ("worker formals are not exactly two matching [float] or [double] reps: "
    ++ show (first, second))

-- | Resolve an operation name under an admitted lane. The six pinned
-- spellings match directly: no association list is rebuilt and no linear
-- 'lookup' runs per call (See Note [B3 Fp Char Plan Perf]).
relOfOp :: FpLane -> String -> Either String FpRel
relOfOp FpFloat name = case name of
  "ltFloat#" -> Right FpLt
  "leFloat#" -> Right FpLe
  "eqFloat#" -> Right FpEq
  "neFloat#" -> Right FpNe
  "geFloat#" -> Right FpGe
  "gtFloat#" -> Right FpGt
  _ -> Left ("operation is not a direct Float# predicate: " ++ name)
relOfOp FpDouble name = case name of
  "<##" -> Right FpLt
  "<=##" -> Right FpLe
  "==##" -> Right FpEq
  "/=##" -> Right FpNe
  ">=##" -> Right FpGe
  ">##" -> Right FpGt
  _ -> Left ("operation is not a direct Double# predicate: " ++ name)

-- | NaN polarity per relation. Lt/Le/Eq/Ne strand NaN high so every
-- ordered-relation branch reads false and Ne reads true; Gt/Ge strand
-- NaN low for the same reason. Eq/Ne are exact under either polarity;
-- KStrandedHigh is chosen so one lane polarity covers four relations.
cmpKindFor :: FpRel -> CmpKind
cmpKindFor FpLt = KStrandedHigh
cmpKindFor FpLe = KStrandedHigh
cmpKindFor FpEq = KStrandedHigh
cmpKindFor FpNe = KStrandedHigh
cmpKindFor FpGe = KStrandedLow
cmpKindFor FpGt = KStrandedLow

-- | Physical operation per lane and relation.
cmpOpFor :: FpLane -> FpRel -> FpCmpOp
cmpOpFor FpFloat rel = case cmpKindFor rel of
  KStrandedHigh -> FCmpG
  KStrandedLow -> FCmpL
cmpOpFor FpDouble rel = case cmpKindFor rel of
  KStrandedHigh -> DCmpG
  KStrandedLow -> DCmpL

-- | Proposed single-key wire operation names for the integrator's gate
-- proposal. No such wire op decodes today; every current gate must keep
-- raw-refusing them in the historical unknown-op class.
proposedWireOp :: FpCmpOp -> String
proposedWireOp FCmpG = "fcmpg"
proposedWireOp FCmpL = "fcmpl"
proposedWireOp DCmpG = "dcmpg"
proposedWireOp DCmpL = "dcmpl"

-- | Proposed gate literal for the comparison extension. The frozen v1.4
-- gate, old IR and admission emitters are byte-identical and untouched;
-- this literal names the later proposal only.
proposedGate :: String
proposedGate = "native-plan-v1.6"

-- | Branch cascade over the single comparison int, using only
-- complement-free tests valid under NaN. Ordered-relation complements
-- (e.g. LE as NOT-LT with swapped operands, as integer predicates do)
-- are WRONG for unordered inputs, so each relation gets its own cascade:
-- Lt fires below zero; Le fires below or at zero; Ge/Gt fire only above
-- zero (two prefix arms read false); Eq/Ne test zero alone, which is an
-- exact complement pair under every NaN polarity.
cascadeFor :: FpRel -> [Arm]
cascadeFor FpLt = [Arm (Just IsNegative) 1, Arm Nothing 0]
cascadeFor FpLe = [Arm (Just IsNegative) 1, Arm (Just IsZero) 1, Arm Nothing 0]
cascadeFor FpEq = [Arm (Just IsZero) 1, Arm Nothing 0]
cascadeFor FpNe = [Arm (Just IsZero) 0, Arm Nothing 1]
cascadeFor FpGe = [Arm (Just IsNegative) 0, Arm Nothing 1]
cascadeFor FpGt =
  [Arm (Just IsNegative) 0, Arm (Just IsZero) 0, Arm Nothing 1]

-- | All operand classes in truth-table row/column order.
allClasses :: [FpClass]
allClasses = [minBound .. maxBound]

-- | Total order rank for ordered (non-NaN) operands. Signed zeros share
-- one rank: +0 and -0 compare equal under every relation.
--
-- Note [B4 Fp Total Rank]: 'classRank' is total over all nine 'FpClass'
-- constructors. NaN is unordered, so its rank is the stranded sentinel
-- (-1) below every ordered rank: 'decide' and 'simulate' both refuse NaN
-- operands before consulting ranks (every NaN relation except Ne reads
-- 0, Ne reads 1), hence the sentinel is never observed by an ordered
-- comparison. The old spelling raised @error@ on 'CNaN'; the sentinel
-- keeps byte-identical verdicts on every reachable input while staying
-- total under @-Wincomplete-uni-patterns@.
classRank :: FpClass -> Int
classRank CNaN = -1
classRank CNegInf = 0
classRank CNegNum = 1
classRank CNegDenorm = 2
classRank CNegZero = 3
classRank CPosZero = 3
classRank CPosDenorm = 4
classRank CPosNum = 5
classRank CPosInf = 6

-- | Reference decision: ordering logic with explicit NaN rules. NaN is
-- unordered, so every relation except Ne reads 0 (false) when either
-- operand is NaN, and Ne reads 1 (true).
decide :: FpRel -> FpClass -> FpClass -> Int
decide rel left right
  | left == CNaN || right == CNaN = if rel == FpNe then 1 else 0
  | otherwise = case rel of
      FpLt -> ordered (<)
      FpLe -> ordered (<=)
      FpEq -> ordered (==)
      FpNe -> ordered (/=)
      FpGe -> ordered (>=)
      FpGt -> ordered (>)
  where
    ordered test = if classRank left `test` classRank right then 1 else 0

-- | Simulate the proposed physical lowering at class granularity: the
-- comparison int is the rank-difference sign for ordered operands
-- (+0/-0 give 0) and the stranded value for NaN operands; the cascade
-- then runs first-match-wins. Must agree with 'truthTable' cell by cell.
simulate :: FpRel -> FpClass -> FpClass -> Int
simulate rel left right = normalize (runCascade (cascadeFor rel) cmpInt)
  where
    -- Arm payloads use the physical LONG's Integer representation. Every
    -- cascade in 'cascadeFor' carries only 0/1 payloads and ends in a
    -- fallthrough 'Arm Nothing', so 'normalize' is the identity on every
    -- reachable result. The catch-all keeps the function total over
    -- 'Integer' (which admits no finite constructor enumeration); it maps
    -- unreachable payloads to 1 and is never observed.
    -- (See Note [B4 Fp Total Rank]).
    normalize :: Integer -> Int
    normalize 0 = 0
    normalize _ = 1
    cmpInt
      | left == CNaN || right == CNaN = case cmpKindFor rel of
          KStrandedHigh -> 1
          KStrandedLow -> -1
      | otherwise = signum (classRank left - classRank right)
    -- Total cascade walk: every 'cascadeFor' entry ends in a fallthrough
    -- 'Arm Nothing', so the empty-list arm is unreachable; it yields the
    -- refusal value 0 and is never observed.
    -- (See Note [B4 Fp Total Rank]).
    runCascade :: [Arm] -> Int -> Integer
    runCascade [] _ = 0
    runCascade (Arm Nothing value : _) _ = value
    runCascade (Arm (Just IsZero) value : rest) n
      | n == 0 = value
      | otherwise = runCascade rest n
    runCascade (Arm (Just IsNegative) value : rest) n
      | n < 0 = value
      | otherwise = runCascade rest n

-- | Literal truth table: rows and columns follow 'allClasses' order
-- [NaN, -Inf, -Num, -Denorm, -0, +0, +Denorm, +Num, +Inf]. These rows
-- are hand-written from IEEE 754 ordering rules (NaN unordered against
-- every class including itself; +0 equals -0; infinities extend the
-- order), independent of the 'decide' encoding; the check asserts both
-- 'decide' and 'simulate' against every cell.
truthTable :: FpRel -> [[Int]]
truthTable FpEq =
  [ [0,0,0,0,0,0,0,0,0]
  , [0,1,0,0,0,0,0,0,0]
  , [0,0,1,0,0,0,0,0,0]
  , [0,0,0,1,0,0,0,0,0]
  , [0,0,0,0,1,1,0,0,0]
  , [0,0,0,0,1,1,0,0,0]
  , [0,0,0,0,0,0,1,0,0]
  , [0,0,0,0,0,0,0,1,0]
  , [0,0,0,0,0,0,0,0,1] ]
truthTable FpNe = map (map (1 -)) (truthTable FpEq)
truthTable FpLt =
  [ [0,0,0,0,0,0,0,0,0]
  , [0,0,1,1,1,1,1,1,1]
  , [0,0,0,1,1,1,1,1,1]
  , [0,0,0,0,1,1,1,1,1]
  , [0,0,0,0,0,0,1,1,1]
  , [0,0,0,0,0,0,1,1,1]
  , [0,0,0,0,0,0,0,1,1]
  , [0,0,0,0,0,0,0,0,1]
  , [0,0,0,0,0,0,0,0,0] ]
truthTable FpLe =
  [ [0,0,0,0,0,0,0,0,0]
  , [0,1,1,1,1,1,1,1,1]
  , [0,0,1,1,1,1,1,1,1]
  , [0,0,0,1,1,1,1,1,1]
  , [0,0,0,0,1,1,1,1,1]
  , [0,0,0,0,1,1,1,1,1]
  , [0,0,0,0,0,0,1,1,1]
  , [0,0,0,0,0,0,0,1,1]
  , [0,0,0,0,0,0,0,0,1] ]
truthTable FpGt =
  [ [0,0,0,0,0,0,0,0,0]
  , [0,0,0,0,0,0,0,0,0]
  , [0,1,0,0,0,0,0,0,0]
  , [0,1,1,0,0,0,0,0,0]
  , [0,1,1,1,0,0,0,0,0]
  , [0,1,1,1,0,0,0,0,0]
  , [0,1,1,1,1,1,0,0,0]
  , [0,1,1,1,1,1,1,0,0]
  , [0,1,1,1,1,1,1,1,0] ]
truthTable FpGe =
  [ [0,0,0,0,0,0,0,0,0]
  , [0,1,0,0,0,0,0,0,0]
  , [0,1,1,0,0,0,0,0,0]
  , [0,1,1,1,0,0,0,0,0]
  , [0,1,1,1,1,1,0,0,0]
  , [0,1,1,1,1,1,0,0,0]
  , [0,1,1,1,1,1,1,0,0]
  , [0,1,1,1,1,1,1,1,0]
  , [0,1,1,1,1,1,1,1,1] ]

type Fields = [(String, JVal)]

object :: String -> JVal -> Either String Fields
object site (JObj fields)
  | noDupKeys fields = Right fields
  | otherwise = Left (site ++ ": duplicate object key")
object site _ = Left (site ++ ": expected object")

-- | Duplicate-key probe in one strict pass over the pairs: no @map fst@
-- intermediate and no second @length@ traversal
-- (See Note [B3 Fp Char Plan Perf]).
noDupKeys :: Fields -> Bool
noDupKeys = go Set.empty
  where
    go _ [] = True
    go seen ((key, _) : rest)
      | key `Set.member` seen = False
      | otherwise = let seen' = Set.insert key seen in seen' `seq` go seen' rest

field :: String -> Fields -> Either String JVal
field name fields = maybe (Left ("missing field: " ++ name)) Right (lookup name fields)

string :: String -> JVal -> Either String String
string _ (JStr value) = Right value
string site _ = Left (site ++ ": expected string")

array :: String -> JVal -> Either String [JVal]
array _ (JArr values) = Right values
array site _ = Left (site ++ ": expected array")

text :: String -> Fields -> Either String String
text name fields = field name fields >>= string name

items :: String -> Fields -> Either String [JVal]
items name fields = field name fields >>= array name

-- | Single-rep readers over already-validated fields, replacing the old
-- 'repOf' helper (which re-ran 'object' on every call) with the same
-- diagnostics and no second validation
-- (See Note [B3 Fp Char Plan Perf]).
closureRepOf :: JVal -> Either String String
closureRepOf (JStr rep) = Right rep
closureRepOf _ = Left "rhs.type_reps: expected string rep"

resultRepOf :: JVal -> Either String String
resultRepOf (JStr rep) = Right rep
resultRepOf _ = Left "rhs.body.result_reps: expected string rep"

asciiDigit :: Char -> Bool
asciiDigit c = c >= '0' && c <= '9'

canonicalOrd :: String -> Bool
-- | Canonical bounded-int32 spelling in one strict pass: at most eleven
-- characters are examined, with the same verdicts as the old
-- @length@/@all@/lexicographic multi-pass
-- (See Note [B3 Fp Char Plan Perf]).
canonicalOrd "0" = True
canonicalOrd digits@(first : rest)
  | first < '1' || first > '9' = False
  | otherwise = go 1 rest
  where
    go :: Int -> String -> Bool
    go count [] = count <= 10 && (count < 10 || digits <= "2147483647")
    go count (c : cs)
      | not (asciiDigit c) = False
      | count + 1 > 10 = False
      | otherwise = go (count + 1) cs
canonicalOrd [] = False

-- Gate.readIdent accepts shallow shapes; close the value-identity shape
-- before relying on Ident's complete equality.
-- | Closed identity attribute names: one 'Set' membership probe per key
-- instead of a per-key @(==)@ chain over a rebuilt list
-- (See Note [B3 Fp Char Plan Perf]).
identityKeys :: Set.Set String
identityKeys = Set.fromList ["entity", "module", "name", "ns", "unit", "ord"]

-- | Single-pass identity cell extraction: one traversal collects the
-- closed-key verdict plus every cell the validators below read, replacing
-- the six former linear scans (three 'text' reads, three 'lookup' probes).
-- Validation order and every diagnostic match the old scans exactly: keys
-- are unique after 'object', so first-wins equals the old 'lookup'
-- (See Note [B3 Fp Char Plan Perf]).
collectIdentCells
  :: Fields
  -> (Bool, Maybe JVal, Maybe JVal, Maybe JVal, Maybe JVal, Maybe JVal, Maybe JVal)
collectIdentCells = go False Nothing Nothing Nothing Nothing Nothing Nothing
  where
    go bad entity name ns ord unit modul [] = (bad, entity, name, ns, ord, unit, modul)
    go bad entity name ns ord unit modul ((key, val) : rest) =
      let bad' = bad || key `Set.notMember` identityKeys
      in case key of
        "entity" -> go bad' (Just val) name ns ord unit modul rest
        "name" -> go bad' entity (Just val) ns ord unit modul rest
        "ns" -> go bad' entity name (Just val) ord unit modul rest
        "ord" -> go bad' entity name ns (Just val) unit modul rest
        "unit" -> go bad' entity name ns ord (Just val) modul rest
        "module" -> go bad' entity name ns ord unit (Just val) rest
        _ -> go bad' entity name ns ord unit modul rest

-- | Read one collected cell with the old 'text' diagnostics: a missing
-- cell reports the missing field, a non-string cell its expected shape.
cellText :: String -> Maybe JVal -> Either String String
cellText name Nothing = Left ("missing field: " ++ name)
cellText _ (Just (JStr s)) = Right s
cellText name _ = Left (name ++ ": expected string")

valueIdent :: String -> JVal -> Either String Ident
valueIdent site value = do
  fields <- object site value
  let (unknownKey, entityCell, nameCell, nsCell, ordCell, unitCell, moduleCell) =
        collectIdentCells fields
  unless (not unknownKey) (Left (site ++ ": unsupported identity field"))
  entity <- cellText "entity" entityCell
  name <- cellText "name" nameCell
  namespace <- cellText "ns" nsCell
  unless (entity == "binding" && namespace == "v" && not (null name))
    (Left (site ++ ": expected named value-binding identity"))
  case ordCell of
    Nothing -> Right ()
    Just (JNum ordinal) | canonicalOrd ordinal -> Right ()
    _ -> Left (site ++ ": ord is not a canonical bounded JSON integer")
  case (unitCell, moduleCell) of
    (Nothing, Nothing) -> Right ()
    (Just (JStr unit), Just (JStr modul)) | not (null unit) && not (null modul) -> Right ()
    _ -> Left (site ++ ": partial or malformed qualified identity")
  readIdent site value

isHexChar :: Char -> Bool
isHexChar c =
  (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

-- Same byte-identical rule as PlanLower.emitAdmission: 64 hex chars.
-- Replicated (not imported) so this seam adds no PlanModel dependency;
-- the integrator's emitter owns the real admission. One strict pass
-- replaces the old @length@ plus @all@ scans
-- (See Note [B3 Fp Char Plan Perf]).
checkHash :: String -> String -> Either String ()
checkHash ctx hash =
  if go 0 hash then Right () else Left (ctx ++ " is not 64-hex")
  where
    go :: Int -> String -> Bool
    go 64 [] = True
    go count (c : cs)
      | isHexChar c = go (count + 1) cs
      | otherwise = False
    go _ _ = False

formal :: JVal -> Either String (Ident, [String])
formal value = do
  fields <- object "formal" value
  -- Read the reps off the already-validated fields instead of
  -- re-validating the same object through 'repOf' a second time
  -- (See Note [B3 Fp Char Plan Perf]).
  repsVal <- items "reps" fields
  reps <- mapM repOfStr repsVal
  ident <- field "id" fields >>= valueIdent "formal.id"
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left "formal.id is not an ordinal-bearing local identity")
  Right (ident, reps)
  where
    repOfStr (JStr rep) = Right rep
    repOfStr _ = Left "formal.reps: expected string rep"

-- Operands are exact ordered formal vars. Either formal may appear in
-- either position (mirroring the integer predicate projector), but float
-- and double literals have no pinned JSTG spelling on this path and
-- refuse, as do calls, cases and captures.
fpOperand :: (Ident, Ident) -> JVal -> Either String Int
fpOperand (first, second) value = do
  fields <- object "operand" value
  case fields of
    [("var", variable)] -> do
      ident <- valueIdent "operand.var" variable
      if ident == first then Right 2
        else if ident == second then Right 4
        else Left "operand.var is not either exact formal identity"
    _ -> Left "operand must contain exactly one ordered formal var"

-- | Validate the narrow source envelope and resolve the comparison spec.
-- Production arguments are w[0]/w[1] with the Int# result in w[0];
-- MethodSpec cannot remap these banks. No plan is emitted: the physical
-- comparison operations are the integrator's explicit seam dependency.
projectFpCompareSpec
  :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String FpCompareSpec
projectFpCompareSpec want method docHash sourceHash doc = do
  unless (all (not . null) [wwUnit want, wwModule want, wwName want, wwNs want])
    (Left "admission worker has an empty identity string")
  checkHash "doc_sha256" docHash
  checkHash "source_sha256" sourceHash
  unless (wwNs want == "v") (Left "wanted namespace is not v")
  unless (msBankX method == 0 && msBankY method == 1)
    (Left "two-Float#/Double# argument banks must be exactly (0,1)")
  case msName method of
    'b' : digits | not (null digits) && all asciiDigit digits -> Right ()
    _ -> Left "method name is not b<label>"
  _ <- object "document" doc
  entry <- selectTopWorker (wwUnit want) (wwModule want) (wwName want) (wwNs want) doc
  entryFields <- object "binding" entry
  binder <- field "binder" entryFields >>= object "binding.binder"
  binderIdent <- field "id" binder >>= valueIdent "binding.binder.id"
  unless (identUnit binderIdent == Just (wwUnit want)
      && identModule binderIdent == Just (wwModule want)
      && identName binderIdent == Just (wwName want)
      && identNs binderIdent == Just (wwNs want)) (Left "binding full qualified identity differs")
  binderReps <- items "reps" binder
  unless (binderReps == [JStr "lifted"]) (Left "top-level closure binder reps must be [lifted]")
  rhsValue <- field "rhs" entryFields
  rhs <- object "rhs" rhsValue
  kind <- text "kind" rhs
  unless (kind == "closure") (Left "rhs.kind is not closure")
  checkUpdateReentrant rhsValue
  free <- items "free" rhs
  unless (null free) (Left "worker has free variables")
  -- Int#-returning worker: the closure and body result reps are [int],
  -- mirroring the integer predicate projector's Int# contract.
  -- Read off the already-validated @rhs@ fields: 'repOf' would re-run the
  -- same object validation a second time
  -- (See Note [B3 Fp Char Plan Perf]).
  closureRepsVal <- items "type_reps" rhs
  closureReps <- mapM closureRepOf closureRepsVal
  unless (closureReps == ["int"]) (Left "type_reps: expected exactly [int] for Int# result")
  args <- items "args" rhs
  (formals, lane) <- case args of
    [a, b] -> do
      (first, firstReps) <- formal a
      (second, secondReps) <- formal b
      unless (first /= second) (Left "worker has duplicate formal identities")
      lane <- laneOfFormals firstReps secondReps
      Right ((first, second), lane)
    _ -> Left "worker arity is not exactly two Float#/Double# formals"
  body <- field "body" rhs >>= object "rhs.body"
  tag <- text "e" body
  unless (tag == "op") (Left ("worker body is not a direct op: " ++ tag))
  operation <- field "op" body >>= object "rhs.body.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  unless (opKind == "primop") (Left "comparison is not a primop")
  rel <- relOfOp lane opName
  -- Reuse the already-validated @body@ fields for the result reps instead
  -- of re-reading and re-validating the same object
  -- (See Note [B3 Fp Char Plan Perf]).
  resultRepsVal <- items "result_reps" body
  resultReps <- mapM resultRepOf resultRepsVal
  unless (resultReps == ["int"]) (Left "result_reps: expected exactly [int] for Int# result")
  values <- items "args" body
  (leftSlot, rightSlot) <- case values of
    [a, b] -> do
      left <- fpOperand formals a
      right <- fpOperand formals b
      Right (left, right)
    _ -> Left "binary comparison arity is not two"
  Right FpCompareSpec
    { specLane = lane
    , specRel = rel
    , specCmp = cmpOpFor lane rel
    , specLeftSlot = leftSlot
    , specRightSlot = rightSlot
    }
