-- SPDX-License-Identifier: Apache-2.0
-- | Whole-method typed plan v1: Haskell-side types, exact-key JSON
-- encoding, strict decoding, and structural validation.
--
-- The normative contract is @docs/adr/0026-whole-method-plan-v1.md@
-- (ADOPTED): canonical JSON V1.1 (sorted keys) embedded as
-- @META-INF/ghcjvm/method-plan.json@, instance @(Fiber)I@ ABI with
-- reserved slots 0\/1, definite-initialization label states,
-- forward-only DAG, decoupled protocol receipt, legacy T1 and the
-- frozen 7-key receipt untouched.
--
-- Every record carries exactly its specified keys: the encoder
-- emits them by construction and the decoder refuses any extra,
-- missing, or duplicated key. Anything the contract leaves
-- ambiguous refuses here and is recorded by the caller.
module PlanModel
  ( WorkerIdent (..)
  , MethodRef (..)
  , TargetBinding (..)
  , SlotType (..)
  , SlotDecl (..)
  , ReservedSlot (..)
  , Op (..)
  , Admission (..)
  , Plan (..)
  , planSchema
  , planProfile
  , planDescriptor
  , planGate
  , planGateV11
  , planGateV12
  , planGateV13
  , planGateV14
  , planGateV15
  , planGateV16
  , planGateV17
  , planGateV18
  , planGateV19
  , planGateV110
  , planGateV111
  , planGateV112
  , planGateV113
  , limitMaxSlots
  , limitMaxInstructions
  , limitMaxLabels
  , exactReserved
  , checkCanonicalInt64
  , expandedEmissions
  , sortNubAsc
  , intersectAllSet
  , isSortedUniqueSet
  , exactKeysSet
  , insertSortedUnique
  , renderJsonBuilder
  , escapeJsonBuilder
  , joinWithBuilder
  , PJson (..)
  , renderJson
  , encodeWorker
  , decodeWorker
  , encodePlanValue
  , encodePlan
  , decodePlan
  , validatePlan
  , asObj
  , asArr
  , asStr
  , asInt
  , exactKeys
  , planField
  ) where

import Data.Char (isDigit, ord)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Jstg.Json (JVal (..))

-- Note [B3 Native Plan Core Perf]
-- Batch 134 replaces the quadratic list idioms on the admission /
-- collection / lowering path with single-pass builders and
-- @O(N log N)@ ordered-container probes, with byte-identical output:
--
-- * 'renderJson' renders through a 'renderJsonBuilder' @ShowS@
--   difference list (one linear pass, no per-node @(++)@ or
--   per-character appends); 'escapeJsonBuilder' streams escapes.
-- * 'exactKeysSet', 'isSortedUniqueSet', 'intersectAllSet' and
--   'sortNubAsc' replace 'nub'\/'sort'\/'elem'-filter scans with
--   'Set' probes. Callers in PlanAdmission, PlanCollection,
--   PlanLower, ModuleBody, ModuleRequest and NativePlanAuto share
--   this note (See Note [B3 Native Plan Core Perf]) instead of
--   restating it.
sortNubAsc :: Ord a => [a] -> [a]
sortNubAsc = Set.toAscList . Set.fromList

-- | Full worker identity @{unit, module, name, ns}@.
data WorkerIdent = WorkerIdent
  { wUnit :: String
  , wModule :: String
  , wName :: String
  , wNs :: String
  } deriving (Eq, Show)

-- | Emitted-method binding: generated @Code@ subclass owner plus
-- private instance @b<label>(Fiber)I@ name.
data MethodRef = MethodRef
  { mOwner :: String
  , mName :: String
  } deriving (Eq, Show)

-- | Physical slot value classes in v1.
data SlotType = TyLong | TyInt | TyRef
  deriving (Eq, Ord, Show)

-- | One nonoverlapping physical interval @{start, cat, type}@.
-- A cat-2 interval occupies @start@ and @start+1@ as an
-- unsplittable pair; only the start is addressable.
data SlotDecl = SlotDecl
  { sStart :: Int
  , sCat :: Int
  , sType :: SlotType
  } deriving (Eq, Show)

-- | One reserved entry slot @{slot, cat, type, role}@.
data ReservedSlot = ReservedSlot
  { rSlot :: Int
  , rCat :: Int
  , rType :: SlotType
  , rRole :: String
  } deriving (Eq, Show)

-- | Physical JVM ops (exact grammar, no generic @invoke*@). The four FP
-- bitcasts name only ADR 0028's fixed JDK methods, never caller-supplied calls.
data Op
  = OALoad Int
  | OLLoad Int
  | OILoad Int
  | OLStore Int
  | OIStore Int
  | OLdcLong Integer
  | OLdcInt Integer
  | OGetField
  | OLALoad
  | OLAStore
  | OLAdd
  | OLSub
  | OLMul
  | OLCmp
  | OLAnd
  | OLOr
  | OLXor
  | OLShl
  | OLShr
  | OLUShr
  | OLReverse
  | OLUDiv
  | OLURem
  | OL2I
  | OIntBitsToFloat
  | OFloatToRawIntBits
  | OLongBitsToDouble
  | ODoubleToRawLongBits
  | OFAdd
  | ODAdd
  | OFMul
  | ODMul
  | OFDiv
  | ODDiv
  | OFF2d
  | OD2f
  | ODSqrt
  | OI2L
  | OFCmpG
  | OFCmpL
  | ODCmpG
  | ODCmpL
  | OIfeq String
  | OIflt String
  | OGoto String
  | OLabel String [Int]
  | OIReturn
  | OGetOwnInfo TargetBinding
  | OPutNext
  | OReserve Int Int
  | OReserveFailed
  | OPushW
  | OPushInfo
  | OPopInfo
  | OPopW
  | OGetCalleeInfo TargetBinding
  | OResumeInfo String
  deriving (Eq, Show)

-- | Resolved tail-call target for the v1.5 terminal template (accepted
-- ADR 0029 amendment). @tbParent@ exists only to represent malformed
-- input for refusal: the decoder never admits a parent (@ns=v@
-- requires absence) and always builds @Nothing@; a @Just@ value
-- refuses downstream.
data TargetBinding = TargetBinding
  { tbEntity :: String
  , tbUnit :: String
  , tbModule :: String
  , tbName :: String
  , tbNs :: String
  , tbParent :: Maybe String
  , tbOrd :: Maybe Integer
  , tbMethod :: MethodRef
  , tbClassEntry :: String
  } deriving (Eq, Show)

-- | Attached producer assertion with exactly @{worker,
-- doc_sha256, source_sha256, gate}@. An assertion plus bindings,
-- NOT a semantic proof.
data Admission = Admission
  { aWorker :: WorkerIdent
  , aDocHash :: String
  , aSrcHash :: String
  , aGate :: String
  } deriving (Eq, Show)

-- | The whole-method plan. @regions@ is always @[]@ and
-- @source_meta@ always @{}@: nonempty either refuses.
data Plan = Plan
  { pWorker :: WorkerIdent
  , pMethod :: MethodRef
  , pDocHash :: String
  , pSrcHash :: String
  , pReserved :: [ReservedSlot]
  , pSlots :: [SlotDecl]
  , pCode :: [Op]
  , pAdmission :: Admission
  } deriving (Eq, Show)

-- | Required @plan_schema@ value.
planSchema :: Integer
planSchema = 1

-- | Required v1 ABI profile.
planProfile :: String
planProfile = "mplan-blockInt-v1"

-- | Required block descriptor @(Lghcjvm/rts/Fiber;)I@.
planDescriptor :: String
planDescriptor = "(Lghcjvm/rts/Fiber;)I"

-- | Required admission gate literal.
planGate :: String
planGate = "native-plan-v1"

-- | Explicit wire-dialect tag for the additive v1.1 table (accepted
-- ADR26 amendment only): the v1 grammar plus land/lor/lxor. The v1
-- constant and every v1 equation stay byte-identical; old readers
-- refuse v1.1 plans, new readers accept both dialects.
planGateV11 :: String
planGateV11 = "native-plan-v1.1"

-- | Explicit wire-dialect tag for the additive v1.2 table (frozen
-- shift seam): the v1.1 grammar plus lshl/lshr/lushr, each requiring
-- an immediately-preceding @ldc_int@ 0..63 count (LONG,INT->LONG,
-- no @l2i@, no dynamic count, no new carrier). The v1 and v1.1
-- constants and every v1/v1.1 equation stay byte-identical; older
-- readers refuse v1.2 plans, new readers accept all three dialects.
planGateV12 :: String
planGateV12 = "native-plan-v1.2"

-- | Explicit wire-dialect tag for the additive v1.3 table (frozen
-- dynamic-count shift seam): the v1.2 grammar plus @l2i@, admitted
-- ONLY inside the adjacent @lload@ (initialized LONG), @l2i@, shift
-- triple, alongside the unchanged literal @ldc_int@ 0..63 count form.
-- Arbitrary @iload@-fed counts, stores/reloads, and general
-- conversions refuse. The v1, v1.1, and v1.2 constants and every
-- older equation stay byte-identical; older readers refuse v1.3
-- plans, new readers accept all four dialects.
planGateV13 :: String
planGateV13 = "native-plan-v1.3"

-- | ADR 0028: v1.3 plus seven fixed typed FP stack operations. Float and
-- double values exist only on the operand stack; locals and the Fiber ABI
-- stay unchanged. The two constrained conversion templates are checked below.
planGateV14 :: String
planGateV14 = "native-plan-v1.4"

-- | Accepted ADR 0029 amendment: the v1.4 grammar plus the two
-- dedicated tail-call ops below, admitted ONLY in the exact terminal
-- template. Older constants and every older equation stay
-- byte-identical; older readers refuse v1.5 plans, new readers accept
-- all five dialects.
planGateV15 :: String
planGateV15 = "native-plan-v1.5"

-- | Proposed v1.6 FP comparison seam (frozen typed contract Goal29):
-- the v1.4 grammar plus four fixed typed comparison ops @fcmpg@,
-- @fcmpl@, @dcmpg@, @dcmpl@, each popping two same-lane stack values
-- (@F,F@ or @D,D@) and pushing one @I@ strand value (NaN strands to
-- +1 under @g@, to -1 under @l@). Int results return through the
-- established w0 word-bank store as LONG 0\/1 branch constants (the
-- Int-predicate convention), keeping @ldc_int 2, ireturn@ and every
-- template fixed. v1.6 is a closed comparison dialect: the v1.4
-- grammar plus the four comparison ops. Tail-transfer stays v1.5-only
-- at the typed level (raw decode stays structural); gate adoption
-- itself remains a later decision per Goal29. Older constants and
-- every older equation stay byte-identical; older readers refuse v1.6
-- plans.
planGateV16 :: String
planGateV16 = "native-plan-v1.6"

-- | Additive v1.7 multiply seam: the v1.6 grammar plus the two fixed
-- typed multiply ops @fmul@, @dmul@, each popping two same-lane stack
-- values (@F,F@ or @D,D@) and pushing one same-lane value through the
-- shared name-generic FP transition. Tail-transfer stays v1.5-only;
-- every older constant and equation stays byte-identical; older
-- readers refuse v1.7 plans.
planGateV17 :: String
planGateV17 = "native-plan-v1.7"

-- | Additive v1.8 division seam: the v1.7 grammar plus the two fixed
-- typed division ops @fdiv@, @ddiv@, each popping two same-lane stack
-- values (@F,F@ or @D,D@) and pushing one same-lane value through the
-- shared name-generic FP transition. Tail-transfer stays v1.5-only;
-- every older constant and equation stays byte-identical; older
-- readers refuse v1.8 plans.
planGateV18 :: String
planGateV18 = "native-plan-v1.8"

-- | Additive v1.9 conversion seam: the v1.8 grammar plus the two fixed
-- typed conversion ops @f2d@, @d2f@, each popping one cross-lane stack
-- value (@F@ or @D@) and pushing one converted value (@D@ or @F@)
-- through the shared name-generic FP transition. Tail-transfer stays
-- v1.5-only; every older constant and equation stays byte-identical;
-- older readers refuse v1.9 plans.
planGateV19 :: String
planGateV19 = "native-plan-v1.9"

-- | Additive v1.10 sqrt seam: the v1.9 grammar plus the single fixed
-- typed @dsqrt@ op, popping one @D@ stack value and pushing one @D@
-- value through the shared name-generic FP transition. Tail-transfer
-- stays v1.5-only; every older constant and equation stays
-- byte-identical; older readers refuse v1.10 plans.
planGateV110 :: String
planGateV110 = "native-plan-v1.10"

-- | Additive v1.11 single-word non-tail frame seam (Goal29): the v1.10
-- word vocabulary plus the eight fixed frame ops below, admitted ONLY
-- in the exact frozen entry/resume bodies owned by
-- 'IntNonTailCallFrame' (one reserve/push/transfer body plus one
-- pop/compute/return body sharing the symbolic @return_point@
-- label). No generic invoke, no arbitrary frames, no new carrier:
-- every older constant and equation stays byte-identical; older
-- readers refuse v1.11 plans, and the Java adapter replays only the
-- checked frozen bodies after binding the symbolic labels.
planGateV111 :: String
planGateV111 = "native-plan-v1.11"

-- | Additive v1.12 single-word reversal seam (Goal29): the existing v1.2
-- WORD vocabulary plus the single fixed @lreverse@ op below, admitted
-- ONLY under this exact gate. Every older constant and equation stays
-- byte-identical; older readers refuse v1.12 plans, and the Java adapter
-- replays only the checked fixed @Long.reverse@ call. No FP, tail, or
-- frame op is admitted here, and no limit or carrier changes.
planGateV112 :: String
planGateV112 = "native-plan-v1.12"

-- | Additive v1.13 unsigned Word quot/rem seam (Goal29): the existing
-- v1.2 WORD vocabulary plus ONLY the two fixed bare @ludiv@/@lurem@
-- ops below, admitted ONLY under this exact gate. Every older
-- constant and equation stays byte-identical; older readers refuse
-- v1.13 plans, and the Java adapter replays only the checked fixed
-- @Long.divideUnsigned@/@Long.remainderUnsigned@ calls. No FP, tail,
-- frame, or @lreverse@ op is admitted here, and no limit, carrier,
-- or new-ABI change.
planGateV113 :: String
planGateV113 = "native-plan-v1.13"

-- | Limit caps: usage above any of these refuses.
limitMaxSlots :: Int
limitMaxSlots = 16

limitMaxInstructions :: Int
limitMaxInstructions = 64

limitMaxLabels :: Int
limitMaxLabels = 16

-- | The exact required @reserved@ binding: slot 0 receiver, slot 1
-- fiber, both cat-1 refs.
exactReserved :: [ReservedSlot]
exactReserved =
  [ ReservedSlot 0 1 TyRef "receiver"
  , ReservedSlot 1 1 TyRef "fiber"
  ]

-- | Canonical decimal @int64@ text: optional single leading @-@,
-- no @+@, no leading zeros, no whitespace or fraction\/exponent,
-- @-0@ rejected, value in int64 range. This mirrors the refusal
-- semantics of @LowerAddLiteral.parseCanonicalInt64@ (which is not
-- exported, so the rule set is restated here without touching that
-- module); @ldc_long@ values must satisfy it.
checkCanonicalInt64 :: String -> Either String Integer
checkCanonicalInt64 text =
  let int64Min = -9223372036854775808
      int64Max = 9223372036854775807
      (neg, digs) = case text of
        ('-' : rest) -> (True, rest)
        _ -> (False, text)
  in if null digs || any (not . isDigit) digs
       then Left ("value is not canonical int64 text: " ++ text)
       else case digs of
         ('0' : _ : _) -> Left ("value has leading zeros: " ++ text)
         _ ->
          let mag = decimalValue digs
              val = if neg then negate mag else mag
          in if neg && mag == 0
               then Left ("value is not canonical int64 text: " ++ text)
               else if val < int64Min || val > int64Max
                 then Left ("value out of int64 range: " ++ text)
                 else Right val

-- ------------------------------------------------------------------
-- Minimal JSON AST with sorted-key rendering (canonical V1.1)
-- ------------------------------------------------------------------

data PJson
  = PStr String
  | PInt Integer
  | PBool Bool
  | PArr [PJson]
  | PObj [(String, PJson)]

renderJson :: PJson -> String
renderJson v = renderJsonBuilder v ""

-- | Single-pass @ShowS@ renderer: one linear pass over the value,
-- no per-node @(++)@ spine (See Note [B3 Native Plan Core Perf]).
renderJsonBuilder :: PJson -> ShowS
renderJsonBuilder (PStr t) = ('"' :) . escapeJsonBuilder t . ('"' :)
renderJsonBuilder (PInt n) = shows n
renderJsonBuilder (PBool True) = ("true" ++)
renderJsonBuilder (PBool False) = ("false" ++)
renderJsonBuilder (PArr vs) = ('[' :) . joinWithBuilder "," (map renderJsonBuilder vs) . (']' :)
renderJsonBuilder (PObj kvs) = ('{' :) . joinWithBuilder "," (map renderKV kvs) . ('}' :)
  where
    renderKV (k, v) = ('"' :) . escapeJsonBuilder k . ("\":" ++) . renderJsonBuilder v

joinWithBuilder :: String -> [ShowS] -> ShowS
joinWithBuilder _ [] = id
joinWithBuilder _ [one] = one
joinWithBuilder sep (one : rest) = one . (sep ++) . joinWithBuilder sep rest

-- | Streaming escape builder: each character emitted once, no
-- per-character @(++)@ (See Note [B3 Native Plan Core Perf]).
escapeJsonBuilder :: String -> ShowS
escapeJsonBuilder [] = id
escapeJsonBuilder (c : rest) = escapeCharBuilder c . escapeJsonBuilder rest

escapeCharBuilder :: Char -> ShowS
escapeCharBuilder '"' = ("\\\"" ++)
escapeCharBuilder '\\' = ("\\\\" ++)
escapeCharBuilder '\b' = ("\\b" ++)
escapeCharBuilder '\f' = ("\\f" ++)
escapeCharBuilder '\n' = ("\\n" ++)
escapeCharBuilder '\r' = ("\\r" ++)
escapeCharBuilder '\t' = ("\\t" ++)
escapeCharBuilder c
  | ord c < 0x20 = ("\\u" ++) . (hex4 (ord c) ++)
  | otherwise = (c :)

hex4 :: Int -> String
hex4 n = map (hexDigitAt n) ([12, 8, 4, 0] :: [Int])
  where
    -- Total nibble lookup: the index is masked to 0..15 by
    -- construction; the fallback arm closes 'Int' totality and is
    -- unreachable. No partial ('!!') indexing.
    hexDigitAt v shift = case ((v `div` (2 ^ shift)) `mod` 16) of
      0 -> '0'
      1 -> '1'
      2 -> '2'
      3 -> '3'
      4 -> '4'
      5 -> '5'
      6 -> '6'
      7 -> '7'
      8 -> '8'
      9 -> '9'
      10 -> 'a'
      11 -> 'b'
      12 -> 'c'
      13 -> 'd'
      14 -> 'e'
      15 -> 'f'
      _ -> '0'

-- ------------------------------------------------------------------
-- Exact-key JSON encoding (keys sorted by construction)
-- ------------------------------------------------------------------

encodeSlotType :: SlotType -> PJson
encodeSlotType TyLong = PStr "long"
encodeSlotType TyInt = PStr "int"
encodeSlotType TyRef = PStr "ref"

encodeWorker :: WorkerIdent -> PJson
encodeWorker w =
  PObj
    [ ("module", PStr (wModule w))
    , ("name", PStr (wName w))
    , ("ns", PStr (wNs w))
    , ("unit", PStr (wUnit w))
    ]

encodeMethod :: MethodRef -> PJson
encodeMethod m =
  PObj
    [ ("name", PStr (mName m))
    , ("owner", PStr (mOwner m))
    ]

encodeReserved :: ReservedSlot -> PJson
encodeReserved r =
  PObj
    [ ("cat", PInt (toInteger (rCat r)))
    , ("role", PStr (rRole r))
    , ("slot", PInt (toInteger (rSlot r)))
    , ("type", encodeSlotType (rType r))
    ]

encodeSlot :: SlotDecl -> PJson
encodeSlot s =
  PObj
    [ ("cat", PInt (toInteger (sCat s)))
    , ("start", PInt (toInteger (sStart s)))
    , ("type", encodeSlotType (sType s))
    ]

encodeOp :: Op -> PJson
encodeOp (OALoad s) = PObj [("op", PStr "aload"), ("slot", PInt (toInteger s))]
encodeOp (OLLoad s) = PObj [("op", PStr "lload"), ("slot", PInt (toInteger s))]
encodeOp (OILoad s) = PObj [("op", PStr "iload"), ("slot", PInt (toInteger s))]
encodeOp (OLStore s) = PObj [("op", PStr "lstore"), ("slot", PInt (toInteger s))]
encodeOp (OIStore s) = PObj [("op", PStr "istore"), ("slot", PInt (toInteger s))]
encodeOp (OLdcLong n) = PObj [("op", PStr "ldc_long"), ("value", PStr (show n))]
encodeOp (OLdcInt n) = PObj [("op", PStr "ldc_int"), ("value", PInt n)]
encodeOp OGetField =
  PObj
    [ ("descriptor", PStr "[J")
    , ("name", PStr "w")
    , ("op", PStr "getfield")
    , ("owner", PStr "ghcjvm/rts/Fiber")
    ]
encodeOp OLALoad = PObj [("op", PStr "laload")]
encodeOp OLAStore = PObj [("op", PStr "lastore")]
encodeOp OLAdd = PObj [("op", PStr "ladd")]
encodeOp OLSub = PObj [("op", PStr "lsub")]
encodeOp OLMul = PObj [("op", PStr "lmul")]
encodeOp OLCmp = PObj [("op", PStr "lcmp")]
encodeOp OLAnd = PObj [("op", PStr "land")]
encodeOp OLOr = PObj [("op", PStr "lor")]
encodeOp OLXor = PObj [("op", PStr "lxor")]
encodeOp OLShl = PObj [("op", PStr "lshl")]
encodeOp OLShr = PObj [("op", PStr "lshr")]
encodeOp OLUShr = PObj [("op", PStr "lushr")]
encodeOp OLReverse = PObj [("op", PStr "lreverse")]
encodeOp OLUDiv = PObj [("op", PStr "ludiv")]
encodeOp OLURem = PObj [("op", PStr "lurem")]
encodeOp OL2I = PObj [("op", PStr "l2i")]
encodeOp OIntBitsToFloat = PObj [("op", PStr "int_bits_to_float")]
encodeOp OFloatToRawIntBits = PObj [("op", PStr "float_to_raw_int_bits")]
encodeOp OLongBitsToDouble = PObj [("op", PStr "long_bits_to_double")]
encodeOp ODoubleToRawLongBits = PObj [("op", PStr "double_to_raw_long_bits")]
encodeOp OFAdd = PObj [("op", PStr "fadd")]
encodeOp ODAdd = PObj [("op", PStr "dadd")]
encodeOp OFMul = PObj [("op", PStr "fmul")]
encodeOp ODMul = PObj [("op", PStr "dmul")]
encodeOp OFDiv = PObj [("op", PStr "fdiv")]
encodeOp ODDiv = PObj [("op", PStr "ddiv")]
encodeOp OFF2d = PObj [("op", PStr "f2d")]
encodeOp OD2f = PObj [("op", PStr "d2f")]
encodeOp ODSqrt = PObj [("op", PStr "dsqrt")]
encodeOp OI2L = PObj [("op", PStr "i2l")]
encodeOp OFCmpG = PObj [("op", PStr "fcmpg")]
encodeOp OFCmpL = PObj [("op", PStr "fcmpl")]
encodeOp ODCmpG = PObj [("op", PStr "dcmpg")]
encodeOp ODCmpL = PObj [("op", PStr "dcmpl")]
encodeOp (OIfeq t) = PObj [("op", PStr "ifeq"), ("target", PStr t)]
encodeOp (OIflt t) = PObj [("op", PStr "iflt"), ("target", PStr t)]
encodeOp (OGoto t) = PObj [("op", PStr "goto"), ("target", PStr t)]
encodeOp (OLabel name inited) =
  PObj
    [ ("initialized", PArr (map (PInt . toInteger) inited))
    , ("name", PStr name)
    , ("op", PStr "label")
    ]
encodeOp OIReturn = PObj [("op", PStr "ireturn")]
encodeOp (OGetOwnInfo tb) =
  PObj [("op", PStr "get_own_info"), ("target", encodeTarget tb)]
encodeOp OPutNext = PObj [("op", PStr "put_next")]
encodeOp (OReserve w r) =
  PObj
    [ ("op", PStr "reserve")
    , ("refs", PInt (toInteger r))
    , ("words", PInt (toInteger w))
    ]
encodeOp OReserveFailed = PObj [("op", PStr "reserve_failed")]
encodeOp OPushW = PObj [("op", PStr "push_w")]
encodeOp OPushInfo = PObj [("op", PStr "push_info")]
encodeOp OPopInfo = PObj [("op", PStr "pop_info")]
encodeOp OPopW = PObj [("op", PStr "pop_w")]
encodeOp (OGetCalleeInfo tb) =
  PObj [("op", PStr "get_callee_info"), ("target", encodeTarget tb)]
encodeOp (OResumeInfo name) =
  PObj [("label", PStr name), ("op", PStr "resume_info")]

encodeTarget :: TargetBinding -> PJson
encodeTarget tb =
  PObj
    [ ("class_entry", PStr (tbClassEntry tb))
    , ("identity", encodeTargetIdent tb)
    , ("method", encodeTargetMethod (tbMethod tb))
    ]

encodeTargetIdent :: TargetBinding -> PJson
encodeTargetIdent tb =
  PObj $
    [ ("entity", PStr (tbEntity tb))
    , ("module", PStr (tbModule tb))
    , ("name", PStr (tbName tb))
    , ("ns", PStr (tbNs tb))
    ]
    ++ [("ord", PInt o) | Just o <- [tbOrd tb]]
    ++ [("parent", PStr p) | Just p <- [tbParent tb]]
    ++ [("unit", PStr (tbUnit tb))]

encodeTargetMethod :: MethodRef -> PJson
encodeTargetMethod m =
  PObj [("name", PStr (mName m)), ("owner", PStr (mOwner m))]

encodeAdmission :: Admission -> PJson
encodeAdmission a =
  PObj
    [ ("doc_sha256", PStr (aDocHash a))
    , ("gate", PStr (aGate a))
    , ("source_sha256", PStr (aSrcHash a))
    , ("worker", encodeWorker (aWorker a))
    ]

encodeLimits :: PJson
encodeLimits =
  PObj
    [ ("max_instructions", PInt (toInteger limitMaxInstructions))
    , ("max_labels", PInt (toInteger limitMaxLabels))
    , ("max_slots", PInt (toInteger limitMaxSlots))
    ]

-- | Canonical V1.1 JSON text of the whole plan. Key order is
-- sorted at every level by construction.
encodePlan :: Plan -> String
encodePlan = renderJson . encodePlanValue

-- | The whole plan as a JSON value, for embedding in larger
-- canonical documents (the finished-module request). Rendering and
-- key order are exactly 'encodePlan'.
encodePlanValue :: Plan -> PJson
encodePlanValue p =
  PObj
    [ ("admission", encodeAdmission (pAdmission p))
    , ("code", PArr (map encodeOp (pCode p)))
    , ("descriptor", PStr planDescriptor)
    , ("doc_sha256", PStr (pDocHash p))
    , ("limits", encodeLimits)
    , ("method", encodeMethod (pMethod p))
    , ("plan_schema", PInt planSchema)
    , ("profile", PStr planProfile)
    , ("regions", PArr [])
    , ("reserved", PArr (map encodeReserved (pReserved p)))
    , ("slots", PArr (map encodeSlot (pSlots p)))
    , ("source_meta", PObj [])
    , ("source_sha256", PStr (pSrcHash p))
    , ("worker", encodeWorker (pWorker p))
    ]

-- ------------------------------------------------------------------
-- Strict decoding: exact keys everywhere, no extras
-- ------------------------------------------------------------------

asObj :: String -> JVal -> Either String [(String, JVal)]
asObj _ (JObj kvs) = Right kvs
asObj ctx _ = Left ("expected object at " ++ ctx)

asArr :: String -> JVal -> Either String [JVal]
asArr _ (JArr vs) = Right vs
asArr ctx _ = Left ("expected array at " ++ ctx)

asStr :: String -> JVal -> Either String String
asStr _ (JStr t) = Right t
asStr ctx _ = Left ("expected string at " ++ ctx)

-- | Plain JSON integer syntax (no fraction, exponent, or leading
-- zeros): @-?(0|[1-9][0-9]*)@.
asInt :: String -> JVal -> Either String Integer
asInt _ (JNum raw)
  | validIntText raw = Right (parseDecimal raw)
asInt ctx (JNum raw) = Left ("malformed integer at " ++ ctx ++ ": " ++ raw)
asInt ctx _ = Left ("expected integer at " ++ ctx)

-- | Total decimal parse for 'validIntText'-checked syntax: an
-- optional leading '-', then canonical digits. Strict
-- explicit recursion ('decimalValue'), never partial ('read').
parseDecimal :: String -> Integer
parseDecimal ('-' : digs) = negate (decimalValue digs)
parseDecimal digs = decimalValue digs

decimalValue :: String -> Integer
decimalValue = go 0
  where
    go acc [] = acc
    go acc (c : rest) =
      let acc' = acc * 10 + toInteger (ord c - ord '0')
      in acc' `seq` go acc' rest

validIntText :: String -> Bool
validIntText [] = False
validIntText ('-' : rest) = validDigits rest
validIntText text = validDigits text

validDigits :: String -> Bool
validDigits [] = False
validDigits "0" = True
validDigits (c : rest) = c >= '1' && c <= '9' && all isDigit rest

-- | Require exactly the named keys: missing, extra, and duplicated
-- keys all refuse.
exactKeys :: String -> [String] -> [(String, JVal)] -> Either String [(String, JVal)]
exactKeys ctx want kvs = do
  exactKeysSet ctx want kvs

-- | Duplicate/mismatch probe over a 'Set': @O(N log N)@, same
-- verdicts as the old @nub@\/@sort@ scan
-- (See Note [B3 Native Plan Core Perf]).
exactKeysSet :: String -> [String] -> [(String, JVal)] -> Either String [(String, JVal)]
exactKeysSet ctx want kvs = do
  let names = map fst kvs
      nameSet = Set.fromList names
  if Set.size nameSet /= length names
    then Left ("duplicated key at " ++ ctx)
    else Right ()
  if nameSet /= Set.fromList want
    then Left ("key mismatch at " ++ ctx)
    else Right kvs

planField :: String -> [(String, JVal)] -> Either String JVal
planField name kvs =
  case lookup name kvs of
    Just v -> Right v
    Nothing -> Left ("missing field: " ++ name)

decodeWorker :: String -> JVal -> Either String WorkerIdent
decodeWorker ctx val = do
  kvs <- asObj ctx val
  exact <- exactKeys ctx ["module", "name", "ns", "unit"] kvs
  u <- planField "unit" exact >>= asStr (ctx ++ ".unit")
  m <- planField "module" exact >>= asStr (ctx ++ ".module")
  n <- planField "name" exact >>= asStr (ctx ++ ".name")
  s <- planField "ns" exact >>= asStr (ctx ++ ".ns")
  Right (WorkerIdent u m n s)

decodeMethod :: JVal -> Either String MethodRef
decodeMethod val = do
  kvs <- asObj "method" val
  exact <- exactKeys "method" ["name", "owner"] kvs
  n <- planField "name" exact >>= asStr "method.name"
  o <- planField "owner" exact >>= asStr "method.owner"
  Right (MethodRef o n)

decodeSlotType :: String -> JVal -> Either String SlotType
decodeSlotType ctx val = do
  t <- asStr ctx val
  case t of
    "long" -> Right TyLong
    "int" -> Right TyInt
    "ref" -> Right TyRef
    _ -> Left ("unknown slot type at " ++ ctx ++ ": " ++ t)

decodeSlot :: JVal -> Either String SlotDecl
decodeSlot val = do
  kvs <- asObj "slots[]" val
  exact <- exactKeys "slots[]" ["cat", "start", "type"] kvs
  c <- planField "cat" exact >>= asInt "slots[].cat"
  s <- planField "start" exact >>= asInt "slots[].start"
  t <- planField "type" exact >>= decodeSlotType "slots[].type"
  Right (SlotDecl (fromInteger s) (fromInteger c) t)

decodeReserved :: JVal -> Either String ReservedSlot
decodeReserved val = do
  kvs <- asObj "reserved[]" val
  exact <- exactKeys "reserved[]" ["cat", "role", "slot", "type"] kvs
  c <- planField "cat" exact >>= asInt "reserved[].cat"
  r <- planField "role" exact >>= asStr "reserved[].role"
  s <- planField "slot" exact >>= asInt "reserved[].slot"
  t <- planField "type" exact >>= decodeSlotType "reserved[].type"
  Right (ReservedSlot (fromInteger s) (fromInteger c) t r)

decodeOp :: JVal -> Either String Op
decodeOp val = do
  kvs <- asObj "code[]" val
  opName <- planField "op" kvs >>= asStr "code[].op"
  decodeOpBody opName kvs

decodeOpBody :: String -> [(String, JVal)] -> Either String Op
decodeOpBody "aload" kvs = OALoad <$> slotField kvs
decodeOpBody "lload" kvs = OLLoad <$> slotField kvs
decodeOpBody "iload" kvs = OILoad <$> slotField kvs
decodeOpBody "lstore" kvs = OLStore <$> slotField kvs
decodeOpBody "istore" kvs = OIStore <$> slotField kvs
decodeOpBody "ldc_long" kvs = do
  exact <- exactKeys "code[]" ["op", "value"] kvs
  t <- planField "value" exact >>= asStr "code[].value"
  case checkCanonicalInt64 t of
    Left why -> Left ("ldc_long: " ++ why)
    Right n -> Right (OLdcLong n)
decodeOpBody "ldc_int" kvs = do
  exact <- exactKeys "code[]" ["op", "value"] kvs
  n <- planField "value" exact >>= asInt "code[].value"
  Right (OLdcInt n)
decodeOpBody "getfield" kvs = do
  exact <- exactKeys "code[]" ["descriptor", "name", "op", "owner"] kvs
  o <- planField "owner" exact >>= asStr "code[].owner"
  n <- planField "name" exact >>= asStr "code[].name"
  d <- planField "descriptor" exact >>= asStr "code[].descriptor"
  if o == "ghcjvm/rts/Fiber" && n == "w" && d == "[J"
    then Right OGetField
    else Left "getfield is not the sole v1 Fiber.w:[J field"
decodeOpBody "laload" kvs = noOperands kvs >> Right OLALoad
decodeOpBody "lastore" kvs = noOperands kvs >> Right OLAStore
decodeOpBody "ladd" kvs = noOperands kvs >> Right OLAdd
decodeOpBody "lsub" kvs = noOperands kvs >> Right OLSub
decodeOpBody "lmul" kvs = noOperands kvs >> Right OLMul
decodeOpBody "lcmp" kvs = noOperands kvs >> Right OLCmp
decodeOpBody "land" kvs = noOperands kvs >> Right OLAnd
decodeOpBody "lor" kvs = noOperands kvs >> Right OLOr
decodeOpBody "lxor" kvs = noOperands kvs >> Right OLXor
decodeOpBody "lshl" kvs = noOperands kvs >> Right OLShl
decodeOpBody "lshr" kvs = noOperands kvs >> Right OLShr
decodeOpBody "lushr" kvs = noOperands kvs >> Right OLUShr
decodeOpBody "lreverse" kvs = noOperands kvs >> Right OLReverse
decodeOpBody "ludiv" kvs = noOperands kvs >> Right OLUDiv
decodeOpBody "lurem" kvs = noOperands kvs >> Right OLURem
decodeOpBody "l2i" kvs = noOperands kvs >> Right OL2I
decodeOpBody "int_bits_to_float" kvs = noOperands kvs >> Right OIntBitsToFloat
decodeOpBody "float_to_raw_int_bits" kvs = noOperands kvs >> Right OFloatToRawIntBits
decodeOpBody "long_bits_to_double" kvs = noOperands kvs >> Right OLongBitsToDouble
decodeOpBody "double_to_raw_long_bits" kvs = noOperands kvs >> Right ODoubleToRawLongBits
decodeOpBody "fadd" kvs = noOperands kvs >> Right OFAdd
decodeOpBody "dadd" kvs = noOperands kvs >> Right ODAdd
decodeOpBody "fmul" kvs = noOperands kvs >> Right OFMul
decodeOpBody "dmul" kvs = noOperands kvs >> Right ODMul
decodeOpBody "fdiv" kvs = noOperands kvs >> Right OFDiv
decodeOpBody "ddiv" kvs = noOperands kvs >> Right ODDiv
decodeOpBody "f2d" kvs = noOperands kvs >> Right OFF2d
decodeOpBody "d2f" kvs = noOperands kvs >> Right OD2f
decodeOpBody "dsqrt" kvs = noOperands kvs >> Right ODSqrt
decodeOpBody "i2l" kvs = noOperands kvs >> Right OI2L
decodeOpBody "fcmpg" kvs = noOperands kvs >> Right OFCmpG
decodeOpBody "fcmpl" kvs = noOperands kvs >> Right OFCmpL
decodeOpBody "dcmpg" kvs = noOperands kvs >> Right ODCmpG
decodeOpBody "dcmpl" kvs = noOperands kvs >> Right ODCmpL
decodeOpBody "ifeq" kvs = OIfeq <$> targetField kvs
decodeOpBody "iflt" kvs = OIflt <$> targetField kvs
decodeOpBody "goto" kvs = OGoto <$> targetField kvs
decodeOpBody "label" kvs = do
  exact <- exactKeys "code[]" ["initialized", "name", "op"] kvs
  n <- planField "name" exact >>= asStr "code[].name"
  raw <- planField "initialized" exact >>= asArr "code[].initialized"
  inited <- mapM (asInt "code[].initialized[]") raw
  Right (OLabel n (map fromInteger inited))
decodeOpBody "ireturn" kvs = noOperands kvs >> Right OIReturn
decodeOpBody "get_own_info" kvs = do
  exact <- exactKeys "code[]" ["op", "target"] kvs
  tval <- planField "target" exact
  OGetOwnInfo <$> decodeTarget tval
decodeOpBody "put_next" kvs = noOperands kvs >> Right OPutNext
decodeOpBody "reserve" kvs = do
  exact <- exactKeys "code[]" ["op", "refs", "words"] kvs
  r <- planField "refs" exact >>= asInt "code[].refs"
  w <- planField "words" exact >>= asInt "code[].words"
  -- The exact frozen (1,1) request, checked on @Integer@ BEFORE
  -- narrowing: negative and oversized counts in either field refuse
  -- here instead of wrapping through 'fromInteger'.
  if w == 1 && r == 1
    then Right (OReserve 1 1)
    else Left "reserve is not exactly the frozen (1,1) request"
decodeOpBody "reserve_failed" kvs = noOperands kvs >> Right OReserveFailed
decodeOpBody "push_w" kvs = noOperands kvs >> Right OPushW
decodeOpBody "push_info" kvs = noOperands kvs >> Right OPushInfo
decodeOpBody "pop_info" kvs = noOperands kvs >> Right OPopInfo
decodeOpBody "pop_w" kvs = noOperands kvs >> Right OPopW
decodeOpBody "get_callee_info" kvs = do
  exact <- exactKeys "code[]" ["op", "target"] kvs
  tval <- planField "target" exact
  OGetCalleeInfo <$> decodeTarget tval
decodeOpBody "resume_info" kvs = do
  exact <- exactKeys "code[]" ["label", "op"] kvs
  name <- planField "label" exact >>= asStr "code[].label"
  if null name
    then Left "resume_info has an empty label"
    else Right (OResumeInfo name)
decodeOpBody unknown _ = Left ("unknown op: " ++ unknown)

decodeTarget :: JVal -> Either String TargetBinding
decodeTarget val = do
  kvs <- asObj "code[].target" val
  exact <- exactKeys "code[].target" ["class_entry", "identity", "method"] kvs
  (entity, unit, modName, name, ns, mord) <-
    planField "identity" exact >>= decodeTargetIdent
  meth <- planField "method" exact >>= decodeTargetMethod
  cls <- planField "class_entry" exact >>= asStr "code[].target.class_entry"
  if null cls
    then Left "empty class_entry at code[].target.class_entry"
    else Right ()
  Right
    (TargetBinding entity unit modName name ns Nothing mord meth cls)

decodeTargetIdent
  :: JVal -> Either String (String, String, String, String, String, Maybe Integer)
decodeTargetIdent val = do
  kvs <- asObj "code[].target.identity" val
  let names = map fst kvs
  if "parent" `elem` names
    then Left "parent present on ns=v tail target identity"
    else Right ()
  let want = ["entity", "module", "name", "ns", "unit"]
  exact <-
    if "ord" `elem` names
      then exactKeys "code[].target.identity" (want ++ ["ord"]) kvs
      else exactKeys "code[].target.identity" want kvs
  entity <- planField "entity" exact >>= asStr "code[].target.identity.entity"
  unit <- planField "unit" exact >>= asStr "code[].target.identity.unit"
  modName <- planField "module" exact >>= asStr "code[].target.identity.module"
  name <- planField "name" exact >>= asStr "code[].target.identity.name"
  ns <- planField "ns" exact >>= asStr "code[].target.identity.ns"
  mapM_ (nonEmpty "code[].target.identity") [entity, unit, modName, name, ns]
  if entity /= "binding"
    then Left "tail target identity entity is not binding"
    else Right ()
  if ns /= "v"
    then Left "tail target identity ns is not v"
    else Right ()
  mord <- case lookup "ord" exact of
    Nothing -> Right Nothing
    Just oval ->
      case oval of
        JNum raw -> do
          n <- checkCanonicalBoundedInt "code[].target.identity.ord" raw
          Right (Just n)
        _ -> Left "expected integer at code[].target.identity.ord"
  Right (entity, unit, modName, name, ns, mord)

decodeTargetMethod :: JVal -> Either String MethodRef
decodeTargetMethod val = do
  kvs <- asObj "code[].target.method" val
  exact <- exactKeys "code[].target.method" ["name", "owner"] kvs
  n <- planField "name" exact >>= asStr "code[].target.method.name"
  o <- planField "owner" exact >>= asStr "code[].target.method.owner"
  mapM_ (nonEmpty "code[].target.method") [n, o]
  Right (MethodRef o n)

nonEmpty :: String -> String -> Either String ()
nonEmpty ctx t =
  if null t
    then Left ("empty string at " ++ ctx)
    else Right ()

slotField :: [(String, JVal)] -> Either String Int
slotField kvs = do
  exact <- exactKeys "code[]" ["op", "slot"] kvs
  n <- planField "slot" exact >>= asInt "code[].slot"
  Right (fromInteger n)

targetField :: [(String, JVal)] -> Either String String
targetField kvs = do
  exact <- exactKeys "code[]" ["op", "target"] kvs
  planField "target" exact >>= asStr "code[].target"

noOperands :: [(String, JVal)] -> Either String ()
noOperands kvs = do
  exact <- exactKeys "code[]" ["op"] kvs
  _ <- planField "op" exact
  Right ()

-- | Per-gate raw opcode vocabulary (accepted ADR26 amendment plus
-- the frozen v1.2 shift seam and the frozen v1.3 dynamic-count seam):
-- the bitwise, shift and @l2i@ ops retain their older gates and also
-- decode under v1.4. The seven FP ops decode ONLY under exact v1.4.
-- Older or unknown
-- gates carrying a newer op refuse in the historical unknown-op
-- class; unknown gates with old ops still decode structurally (their
-- refusal stays at validation, preserving existing fixtures). Typed
-- validators independently reject older gates carrying newer ops for
-- manually-built plans that bypass decode.
checkGateOp :: String -> Op -> Either String ()
checkGateOp gate op
  -- Frame ops are refused on every gate except exact v1.11 before any
  -- broader family branch below can admit them.
  | Just name <- frameOpName op, gate /= planGateV111 =
      Left ("unknown op: " ++ name)
  -- Multiply ops are refused on every gate below v1.7 before any
  -- broader family branch below can admit them. fpOpName keeps its
  -- fmul/dmul entries so the v1-v1.3 fallthrough still reports the
  -- historical FP refusal for manually-built plans.
  | Just name <- mulOpName op, gate /= planGateV17 && gate /= planGateV18 && gate /= planGateV19 && gate /= planGateV110 =
      Left ("unknown op: " ++ name)
  -- Division ops are refused on every gate below v1.8 the same way;
  -- fpOpName keeps its fdiv/ddiv entries for the historical v1-v1.3
  -- FP refusal.
  | Just name <- divOpName op, gate /= planGateV18 && gate /= planGateV19 && gate /= planGateV110 =
      Left ("unknown op: " ++ name)
  -- Conversion ops are refused on every gate below v1.9 the same way;
  -- fpOpName keeps its f2d/d2f entries for the historical v1-v1.3
  -- FP refusal.
  | Just name <- f2dOpName op, gate /= planGateV19 && gate /= planGateV110 =
      Left ("unknown op: " ++ name)
  -- Sqrt is refused on every gate below v1.10 the same way;
  -- fpOpName keeps its dsqrt entry for the historical v1-v1.3
  -- FP refusal.
  | Just name <- sqrtOpName op, gate /= planGateV110 =
      Left ("unknown op: " ++ name)
  -- Reversal is refused on every gate except exact v1.12 the same
  -- way, before any broader family branch below can admit it. No
  -- other vocabulary claims @lreverse@, so this guard is complete.
  | Just name <- reverseOpName op, gate /= planGateV112 =
      Left ("unknown op: " ++ name)
  -- Unsigned quot/rem is refused on every gate except exact v1.13
  -- the same way, before any broader family branch below can admit
  -- it. No other vocabulary claims @ludiv@/@lurem@, so this guard is
  -- complete.
  | Just name <- quotRemOpName op, gate /= planGateV113 =
      Left ("unknown op: " ++ name)
  | otherwise =
      -- v1.7 admits the full v1.6 vocabulary plus multiply, v1.8
      -- adds division, v1.9 adds conversions, and v1.10 adds sqrt;
      -- every legacy family branch below therefore lists v1.7, v1.8,
      -- v1.9, and v1.10. Refusals for legacy gates are unchanged.
      -- Tail-transfer stays v1.5-only, except the single @put_next@
      -- of the frozen v1.11 entry body, whose position is locked by
      -- the frame template check.
      case tailOpName op of
        -- Frozen v1.11 entry transfer: the single @put_next@ of the
        -- frozen entry body decodes successfully here. Without this
        -- arm it falls through to the generic v1.5-only gate below
        -- and refuses a valid produced entry.
        Just "put_next" | gate == planGateV111 -> Right ()
        Just "put_next" | gate /= planGateV15 && gate /= planGateV111 ->
          Left "unknown op: put_next"
        Just name | gate /= planGateV15 -> Left ("unknown op: " ++ name)
        _ ->
          case fpOpName op of
            Just name | gate /= planGateV14 && gate /= planGateV15 && gate /= planGateV16 && gate /= planGateV17 && gate /= planGateV18 && gate /= planGateV19 && gate /= planGateV110 -> Left ("unknown op: " ++ name)
            _ ->
              case bitOpName op of
                Just name | gate /= planGateV11 && gate /= planGateV12 && gate /= planGateV13 && gate /= planGateV14 && gate /= planGateV15 && gate /= planGateV16 && gate /= planGateV17 && gate /= planGateV18 && gate /= planGateV19 && gate /= planGateV110 && gate /= planGateV112 && gate /= planGateV113 -> Left ("unknown op: " ++ name)
                _ ->
                  case shiftOpName op of
                    Just name | gate /= planGateV12 && gate /= planGateV13 && gate /= planGateV14 && gate /= planGateV15 && gate /= planGateV16 && gate /= planGateV17 && gate /= planGateV18 && gate /= planGateV19 && gate /= planGateV110 && gate /= planGateV112 && gate /= planGateV113 -> Left ("unknown op: " ++ name)
                    _ ->
                      case convOpName op of
                        Just name | gate /= planGateV13 && gate /= planGateV14 && gate /= planGateV15 && gate /= planGateV16 && gate /= planGateV17 && gate /= planGateV18 && gate /= planGateV19 && gate /= planGateV110 -> Left ("unknown op: " ++ name)
                        _ ->
                          case cmpOpName op of
                            Just name | gate /= planGateV16 && gate /= planGateV17 && gate /= planGateV18 && gate /= planGateV19 && gate /= planGateV110 -> Left ("unknown op: " ++ name)
                            _ -> Right ()

-- | Multiply vocabulary: the two fixed typed multiply ops, admitted
-- ONLY under gates v1.7 and v1.8. Kept separate from 'fpOpName' so
-- legacy family branches cannot admit them.
mulOpName :: Op -> Maybe String
mulOpName OFMul = Just "fmul"
mulOpName ODMul = Just "dmul"
mulOpName _ = Nothing

-- | Division vocabulary: the two fixed typed division ops, admitted
-- ONLY under gate v1.8. Kept separate from 'fpOpName' so legacy and
-- v1.7 family branches cannot admit them.
divOpName :: Op -> Maybe String
divOpName OFDiv = Just "fdiv"
divOpName ODDiv = Just "ddiv"
divOpName _ = Nothing

-- | Conversion vocabulary: the two fixed typed conversion ops, admitted
-- ONLY under gate v1.9. Kept separate from 'fpOpName' so legacy, v1.7,
-- and v1.8 family branches cannot admit them.
f2dOpName :: Op -> Maybe String
f2dOpName OFF2d = Just "f2d"
f2dOpName OD2f = Just "d2f"
f2dOpName _ = Nothing

-- | Sqrt vocabulary: the single fixed typed sqrt op, admitted ONLY
-- under gate v1.10. Kept separate from 'fpOpName' so legacy and all
-- older family branches cannot admit it.
sqrtOpName :: Op -> Maybe String
sqrtOpName ODSqrt = Just "dsqrt"
sqrtOpName _ = Nothing

-- | Reversal vocabulary: the single fixed word-reversal op, admitted
-- ONLY under gate v1.12. Kept separate from every other family so all
-- older branches keep refusing it, exactly like the sqrt precedent.
reverseOpName :: Op -> Maybe String
reverseOpName OLReverse = Just "lreverse"
reverseOpName _ = Nothing

-- | Unsigned quot/rem vocabulary: the two fixed LONG division ops,
-- admitted ONLY under gate v1.13. Kept separate from every other
-- family so all older branches keep refusing them, exactly like the
-- reversal precedent.
quotRemOpName :: Op -> Maybe String
quotRemOpName OLUDiv = Just "ludiv"
quotRemOpName OLURem = Just "lurem"
quotRemOpName _ = Nothing

tailOpName :: Op -> Maybe String
tailOpName (OGetOwnInfo _) = Just "get_own_info"
tailOpName OPutNext = Just "put_next"
tailOpName _ = Nothing

-- | Frame vocabulary: the eight fixed non-tail frame ops, admitted
-- ONLY under gate v1.11. Kept separate so every older family branch
-- keeps refusing them.
frameOpName :: Op -> Maybe String
frameOpName (OReserve _ _) = Just "reserve"
frameOpName OReserveFailed = Just "reserve_failed"
frameOpName OPushW = Just "push_w"
frameOpName OPushInfo = Just "push_info"
frameOpName OPopInfo = Just "pop_info"
frameOpName OPopW = Just "pop_w"
frameOpName (OGetCalleeInfo _) = Just "get_callee_info"
frameOpName (OResumeInfo _) = Just "resume_info"
frameOpName _ = Nothing

fpOpName :: Op -> Maybe String
fpOpName OIntBitsToFloat = Just "int_bits_to_float"
fpOpName OFloatToRawIntBits = Just "float_to_raw_int_bits"
fpOpName OLongBitsToDouble = Just "long_bits_to_double"
fpOpName ODoubleToRawLongBits = Just "double_to_raw_long_bits"
fpOpName OFAdd = Just "fadd"
fpOpName ODAdd = Just "dadd"
fpOpName OFMul = Just "fmul"
fpOpName ODMul = Just "dmul"
fpOpName OFDiv = Just "fdiv"
fpOpName ODDiv = Just "ddiv"
fpOpName OFF2d = Just "f2d"
fpOpName OD2f = Just "d2f"
fpOpName ODSqrt = Just "dsqrt"
fpOpName OI2L = Just "i2l"
fpOpName _ = Nothing

bitOpName :: Op -> Maybe String
bitOpName OLAnd = Just "land"
bitOpName OLOr = Just "lor"
bitOpName OLXor = Just "lxor"
bitOpName _ = Nothing

shiftOpName :: Op -> Maybe String
shiftOpName OLShl = Just "lshl"
shiftOpName OLShr = Just "lshr"
shiftOpName OLUShr = Just "lushr"
shiftOpName _ = Nothing

convOpName :: Op -> Maybe String
convOpName OL2I = Just "l2i"
convOpName _ = Nothing

cmpOpName :: Op -> Maybe String
cmpOpName OFCmpG = Just "fcmpg"
cmpOpName OFCmpL = Just "fcmpl"
cmpOpName ODCmpG = Just "dcmpg"
cmpOpName ODCmpL = Just "dcmpl"
cmpOpName _ = Nothing

decodeAdmission :: JVal -> Either String Admission
decodeAdmission val = do
  kvs <- asObj "admission" val
  exact <- exactKeys "admission" ["doc_sha256", "gate", "source_sha256", "worker"] kvs
  d <- planField "doc_sha256" exact >>= asStr "admission.doc_sha256"
  g <- planField "gate" exact >>= asStr "admission.gate"
  s <- planField "source_sha256" exact >>= asStr "admission.source_sha256"
  w <- planField "worker" exact >>= decodeWorker "admission.worker"
  Right (Admission w d s g)

decodeLimits :: JVal -> Either String ()
decodeLimits val = do
  kvs <- asObj "limits" val
  exact <- exactKeys "limits" ["max_instructions", "max_labels", "max_slots"] kvs
  i <- planField "max_instructions" exact >>= asInt "limits.max_instructions"
  l <- planField "max_labels" exact >>= asInt "limits.max_labels"
  s <- planField "max_slots" exact >>= asInt "limits.max_slots"
  if i == toInteger limitMaxInstructions
     && l == toInteger limitMaxLabels
     && s == toInteger limitMaxSlots
    then Right ()
    else Left "limits do not match the frozen v1 caps"

-- | Strictly decode plan JSON: exact keys at every level, exact
-- wire values, frozen limits, empty regions\/meta.
decodePlan :: JVal -> Either String Plan
decodePlan val = do
  kvs <- asObj "plan" val
  let want =
        [ "admission", "code", "descriptor", "doc_sha256"
        , "limits", "method", "plan_schema", "profile"
        , "regions", "reserved", "source_meta", "source_sha256"
        , "slots", "worker"
        ]
  exact <- exactKeys "plan" want kvs
  schema <- planField "plan_schema" exact >>= asInt "plan_schema"
  if schema /= planSchema
    then Left "plan_schema is not 1"
    else Right ()
  worker <- planField "worker" exact >>= decodeWorker "worker"
  method <- planField "method" exact >>= decodeMethod
  docH <- planField "doc_sha256" exact >>= asStr "doc_sha256"
  srcH <- planField "source_sha256" exact >>= asStr "source_sha256"
  prof <- planField "profile" exact >>= asStr "profile"
  if prof /= planProfile
    then Left "profile is not mplan-blockInt-v1"
    else Right ()
  desc <- planField "descriptor" exact >>= asStr "descriptor"
  if desc /= planDescriptor
    then Left "descriptor mismatch"
    else Right ()
  _ <- planField "limits" exact >>= decodeLimits
  reservedRaw <- planField "reserved" exact >>= asArr "reserved"
  reserved <- mapM decodeReserved reservedRaw
  slotsRaw <- planField "slots" exact >>= asArr "slots"
  slotDecls <- mapM decodeSlot slotsRaw
  codeRaw <- planField "code" exact >>= asArr "code"
  ops <- mapM decodeOp codeRaw
  admission <- planField "admission" exact >>= decodeAdmission
  mapM_ (checkGateOp (aGate admission)) ops
  regions <- planField "regions" exact >>= asArr "regions"
  if null regions
    then Right ()
    else Left "regions must be []"
  meta <- planField "source_meta" exact >>= asObj "source_meta"
  if null meta
    then Right ()
    else Left "source_meta must be {}"
  Right (Plan worker method docH srcH reserved slotDecls ops admission)

-- ------------------------------------------------------------------
-- Structural validation (fail-closed)
-- ------------------------------------------------------------------

isHexChar :: Char -> Bool
isHexChar c = isDigit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

checkHex64 :: String -> String -> Either String ()
checkHex64 ctx text =
  if length text == 64 && all isHexChar text
    then Right ()
    else Left (ctx ++ " is not 64-hex")

checkWorkerIdent :: String -> WorkerIdent -> Either String ()
checkWorkerIdent ctx w =
  if all (not . null) [wUnit w, wModule w, wName w, wNs w]
    then Right ()
    else Left (ctx ++ " has an empty identity string")

checkTop :: Plan -> Either String ()
checkTop p = do
  checkWorkerIdent "worker" (pWorker p)
  let m = pMethod p
  if take 3 (mOwner m) == "hs/" && '.' `notElem` mOwner m && length (mOwner m) > 3
    then Right ()
    else Left "method.owner is not hs/<unit>/<module slash>"
  if take 1 (mName m) == "b" && length (mName m) > 1
    then Right ()
    else Left "method.name is not b<label>"
  checkHex64 "doc_sha256" (pDocHash p)
  checkHex64 "source_sha256" (pSrcHash p)
  if pReserved p /= exactReserved
    then Left "reserved is not exactly [receiver 0, fiber 1]"
    else Right ()
  let a = pAdmission p
  -- v1.7, v1.8, v1.9, v1.10, v1.11, v1.12, and v1.13 are admitted
  -- below; the message text stays byte-identical because four
  -- protected checks assert it exactly.
  if aGate a /= planGate && aGate a /= planGateV11 && aGate a /= planGateV12 && aGate a /= planGateV13 && aGate a /= planGateV14 && aGate a /= planGateV15 && aGate a /= planGateV16 && aGate a /= planGateV17 && aGate a /= planGateV18 && aGate a /= planGateV19 && aGate a /= planGateV110 && aGate a /= planGateV111 && aGate a /= planGateV112 && aGate a /= planGateV113
    then Left "admission.gate is not native-plan-v1, native-plan-v1.1, native-plan-v1.2, native-plan-v1.3, native-plan-v1.4, native-plan-v1.5, or native-plan-v1.6"
    else Right ()
  gateVocabulary (aGate a) (pCode p)
  if aWorker a /= pWorker p
    then Left "admission.worker differs from plan worker"
    else Right ()
  if aDocHash a /= pDocHash p || aSrcHash a /= pSrcHash p
    then Left "admission hashes differ from plan hashes"
    else Right ()

-- | Per-gate opcode vocabulary (accepted ADR26 amendment plus the
-- frozen v1.2 shift seam and the frozen v1.3 dynamic-count seam):
-- v1 admits exactly the frozen v1 opcodes; v1.1 additionally admits
-- land/lor/lxor; v1.2 additionally admits lshl/lshr/lushr; v1.3
-- additionally admits l2i (only inside the adjacent template, which
-- the shift/count guard enforces separately). Raw decode is
-- structural and retains any gate, so every validated-use path
-- refuses here: an older gate carrying a newer op, and any unknown
-- gate carrying any code, are both hard refusals.
-- v1.4 adds the seven fixed typed FP ops. Reject those explicitly on
-- every earlier gate before its historical otherwise branch can admit them.
-- v1.6 adds the four fixed typed FP comparison ops. Reject those
-- explicitly on every earlier gate the same way.
-- v1.9 adds the two fixed typed FP conversion ops. Reject those
-- explicitly on every earlier gate the same way.
-- v1.10 adds the single fixed typed FP sqrt op and otherwise keeps
-- the v1.9 return-only profile. Reject it explicitly on every
-- earlier gate the same way.
-- v1.12 adds the single fixed LONG reversal op on top of the v1.2
-- WORD vocabulary. Reject it explicitly on every other gate the
-- same way; decode refuses it everywhere except exact v1.12 before
-- any early-Right vocabulary branch below can admit it.
-- v1.13 adds the two fixed LONG unsigned quot/rem ops on top of the
-- v1.2 WORD vocabulary. Reject them explicitly on every other gate
-- the same way; FP, tail, frame, and @lreverse@ stay refused here
-- through the existing guards and the v1.2 admission chain.
gateVocabulary :: String -> [Op] -> Either String ()
gateVocabulary gate ops
  | any isFrameOp ops && gate /= planGateV111 = Left "frame op requires gate native-plan-v1.11"
  | any isReverseOp ops && gate /= planGateV112 = Left "reverse op requires gate native-plan-v1.12"
  | any isQuotRemOp ops && gate /= planGateV113 = Left "quot/rem op requires gate native-plan-v1.13"
  | gate == planGateV111 && any isOwnInfoOp ops = Left "tail ops require gate native-plan-v1.5"
  | gate == planGateV111 && any isSqrtOp ops = Left "sqrt op requires gate native-plan-v1.10"
  | gate == planGateV111 && any isF2dOp ops = Left "conversion op requires gate native-plan-v1.9"
  | gate == planGateV111 && any isDivOp ops = Left "division op requires gate native-plan-v1.8"
  | gate == planGateV111 && any isMulOp ops = Left "multiply op requires gate native-plan-v1.7"
  | gate == planGateV111 && any isCmpOp ops = Left "comparison op requires gate native-plan-v1.6"
  | gate == planGateV111 && any isFpOp ops = Left "FP op requires gate native-plan-v1.4"
  | gate == planGateV111 = Right ()
  | gate == planGateV110 && any isTailOp ops = Left "tail ops require gate native-plan-v1.5"
  | gate == planGateV110 = Right ()
  | gate == planGateV19 && any isSqrtOp ops = Left "sqrt op requires gate native-plan-v1.10"
  | gate == planGateV19 && any isTailOp ops = Left "tail ops require gate native-plan-v1.5"
  | gate == planGateV19 = Right ()
  | gate == planGateV18 && any isSqrtOp ops = Left "sqrt op requires gate native-plan-v1.10"
  | gate == planGateV18 && any isF2dOp ops = Left "conversion op requires gate native-plan-v1.9"
  | gate == planGateV18 && any isTailOp ops = Left "tail ops require gate native-plan-v1.5"
  | gate == planGateV18 = Right ()
  | gate == planGateV17 && any isSqrtOp ops = Left "sqrt op requires gate native-plan-v1.10"
  | gate == planGateV17 && any isF2dOp ops = Left "conversion op requires gate native-plan-v1.9"
  | gate == planGateV17 && any isDivOp ops = Left "division op requires gate native-plan-v1.8"
  | gate == planGateV17 && any isTailOp ops = Left "tail ops require gate native-plan-v1.5"
  | gate == planGateV17 = Right ()
  | gate == planGateV16 && any isSqrtOp ops = Left "sqrt op requires gate native-plan-v1.10"
  | gate == planGateV16 && any isF2dOp ops = Left "conversion op requires gate native-plan-v1.9"
  | gate == planGateV16 && any isDivOp ops = Left "division op requires gate native-plan-v1.8"
  | gate == planGateV16 && any isMulOp ops = Left "multiply op requires gate native-plan-v1.7"
  | gate == planGateV16 && any isTailOp ops = Left "tail ops require gate native-plan-v1.5"
  | gate == planGateV16 = Right ()
  | gate == planGateV15 && any isSqrtOp ops = Left "sqrt op requires gate native-plan-v1.10"
  | gate == planGateV15 && any isF2dOp ops = Left "conversion op requires gate native-plan-v1.9"
  | gate == planGateV15 && any isDivOp ops = Left "division op requires gate native-plan-v1.8"
  | gate == planGateV15 && any isMulOp ops = Left "multiply op requires gate native-plan-v1.7"
  | gate == planGateV15 = mapM_ admitV15 ops
  | gate == planGateV14 && any isSqrtOp ops = Left "sqrt op requires gate native-plan-v1.10"
  | gate == planGateV14 && any isF2dOp ops = Left "conversion op requires gate native-plan-v1.9"
  | gate == planGateV14 && any isDivOp ops = Left "division op requires gate native-plan-v1.8"
  | gate == planGateV14 && any isMulOp ops = Left "multiply op requires gate native-plan-v1.7"
  | gate == planGateV14 && any isCmpOp ops = Left "comparison op requires gate native-plan-v1.6"
  | gate == planGateV14 = Right ()
  | any isFpOp ops = Left "FP op requires gate native-plan-v1.4"
  | any isCmpOp ops = Left "comparison op requires gate native-plan-v1.6"
  | gate == planGateV13 = mapM_ admitV13 ops
  | gate == planGateV12 = mapM_ admitV12 ops
  | gate == planGateV112 = mapM_ admitV112 ops
  | gate == planGateV113 = mapM_ admitV113 ops
  | gate == planGateV11 = mapM_ admitV11 ops
  | gate == planGate = mapM_ admitV1 ops
  | otherwise = Left "admission.gate is not native-plan-v1, native-plan-v1.1, native-plan-v1.2, native-plan-v1.3, or native-plan-v1.4"
  where
    isMulOp op = case mulOpName op of
      Just _ -> True
      Nothing -> False
    isDivOp op = case divOpName op of
      Just _ -> True
      Nothing -> False
    isF2dOp op = case f2dOpName op of
      Just _ -> True
      Nothing -> False
    isSqrtOp op = case sqrtOpName op of
      Just _ -> True
      Nothing -> False
    isFpOp op = case fpOpName op of
      Just _ -> True
      Nothing -> False
    isCmpOp op = case cmpOpName op of
      Just _ -> True
      Nothing -> False
    isTailOp op = case tailOpName op of
      Just _ -> True
      Nothing -> False
    isFrameOp op = case frameOpName op of
      Just _ -> True
      Nothing -> False
    isReverseOp op = case reverseOpName op of
      Just _ -> True
      Nothing -> False
    isQuotRemOp op = case quotRemOpName op of
      Just _ -> True
      Nothing -> False
    isOwnInfoOp (OGetOwnInfo _) = True
    isOwnInfoOp _ = False
    admitV15 op
      | isCmpOp op =
          Left "comparison op requires gate native-plan-v1.6"
      | otherwise = Right ()
    admitV1 op
      | isTailOp op =
          Left "tail op requires gate native-plan-v1.5"
      | op `elem` [OLAnd, OLOr, OLXor] =
          Left "bitwise op requires gate native-plan-v1.1, native-plan-v1.2, or native-plan-v1.3"
      | op `elem` [OLShl, OLShr, OLUShr] =
          Left "shift op requires gate native-plan-v1.2 or native-plan-v1.3"
      | op == OL2I =
          Left "l2i requires gate native-plan-v1.3"
      | otherwise = Right ()
    admitV11 op
      | isTailOp op =
          Left "tail op requires gate native-plan-v1.5"
      | op `elem` [OLShl, OLShr, OLUShr] =
          Left "shift op requires gate native-plan-v1.2 or native-plan-v1.3"
      | op == OL2I =
          Left "l2i requires gate native-plan-v1.3"
      | otherwise = Right ()
    admitV12 op
      | isTailOp op =
          Left "tail op requires gate native-plan-v1.5"
      | op == OL2I =
          Left "l2i requires gate native-plan-v1.3"
      | otherwise = Right ()
    admitV13 op
      | isTailOp op =
          Left "tail op requires gate native-plan-v1.5"
      | op == OL2I = Right ()
      | otherwise = admitV12 op
    admitV112 op
      | op == OLReverse = Right ()
      | otherwise = admitV12 op
    admitV113 op
      | op == OLUDiv = Right ()
      | op == OLURem = Right ()
      | otherwise = admitV12 op

-- | Total strict maximum over occupied slot indices plus one
-- (INV-QUAL-004: no partial 'maximum'): identical to 'maximum' on the
-- always-non-empty occupied list (every entry is positive, so the 0
-- seed never wins); the accumulator is forced at each step so no
-- thunks accumulate.
strictMaxUsage :: [Int] -> Int
strictMaxUsage = go 0
  where
    go acc [] = acc
    go acc (x : xs) =
      let acc2 = if x > acc then x else acc
       in acc2 `seq` go acc2 xs

-- | Slot table: starts at 2, matching cat, disjoint intervals.
-- Returns the lookup table and the full occupied index list.
checkSlots :: [SlotDecl] -> Either String ([(Int, (Int, SlotType))], [Int])
checkSlots decls = do
  mapM_ checkOne decls
  let ordered = sort [(sStart d, (sCat d, sType d)) | d <- decls]
  checkDisjoint ordered
  let occupied = [0, 1] ++ concatMap expand decls
      usage = strictMaxUsage (map (+ 1) occupied)
  if usage > limitMaxSlots
    then Left "slot usage exceeds max_slots"
    else Right (ordered, occupied)
  where
    checkOne d = do
      if sStart d < 2
        then Left "slot start below 2"
        else Right ()
      case sType d of
        TyLong ->
          if sCat d == 2
            then Right ()
            else Left "long slot with cat /= 2"
        _ ->
          if sCat d == 1
            then Right ()
            else Left "int/ref slot with cat /= 1"
    expand d = [sStart d .. sStart d + sCat d - 1]
    checkDisjoint [] = Right ()
    checkDisjoint [_] = Right ()
    checkDisjoint ((s1, (c1, _)) : rest@((s2, _) : _)) =
      if s2 >= s1 + c1
        then checkDisjoint rest
        else Left "overlapping slot intervals"

slotInfo :: [(Int, (Int, SlotType))] -> Int -> Maybe (Int, SlotType)
slotInfo table s = lookup s table

-- | Operand-stack computational types, one entry per value. Float is
-- category 1 and double category 2, distinct from int and long respectively.
-- Neither has a local-slot type or carrier; no swap/spill operation exists.
data Stk = StkLong | StkInt | StkRef | StkFloat | StkDouble
  deriving (Eq, Show)

data FlowSt = FlowSt
  { fInit :: [Int]
  , fStack :: [Stk]
  , fIncoming :: Map.Map String [[Int]]
  }

-- | Single-pass @Map@ accumulation of join-path init sets: @O(log N)@
-- per edge, no per-label association scan
-- (See Note [B3 Native Plan Core Perf]).
addIncoming :: String -> [Int] -> Map.Map String [[Int]] -> Map.Map String [[Int]]
addIncoming name set table = Map.insertWith (++) name [set] table

getIncoming :: String -> Map.Map String [[Int]] -> [[Int]]
getIncoming name table = Map.findWithDefault [] name table

intersectAll :: [[Int]] -> [Int]
intersectAll sets = intersectAllSet sets

-- | Set-intersection over all join paths: @O(N log N)@ ascending
-- output identical to the old sorted filter scan
-- (See Note [B3 Native Plan Core Perf]).
intersectAllSet :: [[Int]] -> [Int]
intersectAllSet [] = []
intersectAllSet (first : rest) =
  Set.toAscList (foldr Set.intersection (Set.fromList first) (map Set.fromList rest))

isSortedUnique :: [Int] -> Bool
isSortedUnique xs = isSortedUniqueSet xs

-- | Ordered insert into a sorted-unique init list: @O(N)@ per
-- store, no @sort@+@nub@ re-scan of the whole list
-- (See Note [B3 Native Plan Core Perf]).
insertSortedUnique :: Int -> [Int] -> [Int]
insertSortedUnique n [] = [n]
insertSortedUnique n xs@(y : ys)
  | n == y = xs
  | n < y = n : xs
  | otherwise = y : insertSortedUnique n ys

-- | Sorted-unique probe without the quadratic @nub@ tail
-- (See Note [B3 Native Plan Core Perf]).
isSortedUniqueSet :: [Int] -> Bool
isSortedUniqueSet xs = sort xs == xs && Set.size (Set.fromList xs) == length xs

fallsThrough :: Op -> Bool
fallsThrough (OGoto _) = False
fallsThrough OIReturn = False
fallsThrough _ = True

-- | Emitted-instruction expansion of one body under the Java replay:
-- every op emits exactly one instruction, except @get_callee_info@
-- and @resume_info@ (three each: @getfield@, @ldc@, @aaload@) and
-- @pop_info@ (two: @popR@, @pop@). @reserve@ emits only the
-- consuming @invokevirtual@: its @Fiber@, word, and reference
-- operands are the explicit plan ops before it. Older gates carry
-- no frame ops, so their count is the raw length. The frozen entry
-- (40 ops) expands to 44 and the frozen resume (20 ops) to 21.
expandedEmissions :: [Op] -> Int
expandedEmissions code =
  length code
    + 2 * length [() | OGetCalleeInfo _ <- code]
    + 2 * length [() | OResumeInfo _ <- code]
    + length [() | OPopInfo <- code]

-- | Full control\/data-flow validation: entry-first, single
-- terminal @ireturn@, forward-only branches, canonical bank
-- templates, @lcmp@-then-branch pairing, empty stack at every
-- label and branch, definite-initialization joins, typed loads,
-- and occupied-slot accounting.
checkFlow :: String -> [(Int, (Int, SlotType))] -> [Op] -> Either String ()
checkFlow gate table code = do
  if null code
    then Left "empty code"
    else Right ()
  if length code > limitMaxInstructions
    then Left "code exceeds max_instructions"
    else Right ()
  let expanded = expandedEmissions code + 2 * length [() | OGetOwnInfo _ <- code]
  if expanded > limitMaxInstructions
    then Left "code exceeds max_instructions with expanded tail ops"
    else Right ()
  case code of
    (OLabel _ _ : _) -> Right ()
    _ -> Left "first instruction is not the entry label"
  labels <- collectLabels code
  if length labels > limitMaxLabels
    then Left "too many labels"
    else Right ()
  let labelAt = [(name, idx) | (idx, name, _) <- labels]
  checkBranches labelAt code
  checkReturns gate code
  checkCmpNext code
  checkTailTerminal gate code
  checkFrameBody gate code
  checkTemplates gate code
  checkShifts gate code
  walk labelAt table code (FlowSt [] [] Map.empty)
  checkReachable labelAt code
  where
    collectLabels ops = go 0 ops []
      where
        go _ [] acc = Right (reverse acc)
        go idx (OLabel name decl : rest) acc = do
          if null name
            then Left "empty label name"
            else Right ()
          if name `elem` map (\(_, n, _) -> n) acc
            then Left ("duplicate label: " ++ name)
            else Right ()
          go (idx + 1) rest ((idx, name, decl) : acc)
        go idx (_ : rest) acc = go (idx + 1) rest acc

checkBranches :: [(String, Int)] -> [Op] -> Either String ()
checkBranches labelAt code = go 0 code
  where
    go _ [] = Right ()
    go idx (OIfeq t : rest) = checkTarget idx t >> go (idx + 1) rest
    go idx (OIflt t : rest) = checkTarget idx t >> go (idx + 1) rest
    go idx (OGoto t : rest) = checkTarget idx t >> go (idx + 1) rest
    go idx (_ : rest) = go (idx + 1) rest
    checkTarget idx t =
      case lookup t labelAt of
        Nothing -> Left ("undefined branch target: " ++ t)
        Just tidx ->
          if tidx > idx
            then Right ()
            else Left ("backward branch to: " ++ t)

checkReturns :: String -> [Op] -> Either String ()
checkReturns gate code = do
  let count = length (filter (== OIReturn) code)
  if gate == planGateV111
    then
      if count == 1 || count == 2
        then Right ()
        else Left "v1.11 code has not one or two ireturns"
    else
      if count /= 1
        then Left "code has not exactly one ireturn"
        else Right ()
  case reverse code of
    (OIReturn : _) -> Right ()
    _ -> Left "ireturn is not terminal last"

checkCmpNext :: [Op] -> Either String ()
checkCmpNext [] = Right ()
checkCmpNext [_] = Right ()
checkCmpNext (OLCmp : next : rest) =
  case next of
    OIfeq _ -> checkCmpNext (next : rest)
    OIflt _ -> checkCmpNext (next : rest)
    _ -> Left "lcmp not consumed by the next branch"
checkCmpNext (_ : rest) = checkCmpNext rest

-- | Every shift op is immediately preceded by its bounded count
-- literal (@ldc_int@ 0..63 directly before lshl/lshr/lushr, with the
-- shifted LONG below it), or — under v1.3 and retained by v1.4 — by
-- the adjacent @lload@\/@l2i@ conversion pair. v1.4 also permits
-- @lload,l2i,int_bits_to_float@ and restricts @i2l@ to the exact
-- zero-extending float return template. Older gate diagnostics and
-- the original shift-count rules remain unchanged.
-- The linear predecessor check is sound because branches are
-- label-only and every label requires an empty operand stack: no
-- control path can arrive at a shift with stack values pushed
-- elsewhere, so the count on top must come from the op directly
-- above. Out-of-range counts, missing counts, template breaks, and
-- label/branch splits between the count and the shift all refuse
-- here. Slot initialization and LONG\/INT typing of the triple ride
-- the typed dataflow, which independently refuses uninitialized
-- loads and stack mismatches.
-- | v1.5 terminal template (accepted ADR 0029 amendment). Under the
-- v1.5 gate the code ends with exactly the complete canonical w0
-- bank write (@aload 1, getfield w, ldc_int 0, lload of an initialized
-- LONG, lastore@) followed by @aload 1, aload 0, get_own_info,
-- put_next, ldc_int 0, ireturn@, with a single get_own_info/put_next
-- pair whose target admits no parent. Matching the whole write (not
-- lastore alone) stops a canonical write to another slot from
-- smuggling the transfer. Slot initialization and types are enforced
-- by walk; any other gate carrying tail ops refuses, so in-memory
-- plans cannot bypass decode. Budgets count expanded emitted
-- instructions (the single get_own_info emits three physical
-- instructions) against the unchanged 64 cap, enforced Haskell-side
-- as serialized length + 2 per get_own_info and again at emission;
-- the plan-level op count cap is unchanged.
checkTailTerminal :: String -> [Op] -> Either String ()
checkTailTerminal gate code = do
  let infos = [tb | OGetOwnInfo tb <- code]
      puts = length [() | OPutNext <- code]
  if gate == planGateV15
    then do
      case infos of
        [tb] ->
          if tbParent tb == Nothing
            then Right ()
            else Left "parent admitted on ns=v tail target"
        _ -> Left "v1.5 code has not exactly one get_own_info"
      if puts /= 1
        then Left "v1.5 code has not exactly one put_next"
        else Right ()
      case reverse code of
        (OIReturn : OLdcInt 0 : OPutNext : OGetOwnInfo _ : OALoad 0 : OALoad 1 : OLAStore : OLLoad _ : OLdcInt 0 : OGetField : OALoad 1 : _) ->
          Right ()
        _ -> Left "v1.5 terminal template mismatch"
    else if gate == planGateV111
      then
        if null infos
          then Right ()
          else Left "tail ops without v1.5 gate"
      else
        if null infos && puts == 0
          then Right ()
          else Left "tail ops without v1.5 gate"

-- | v1.11 frozen body templates (Goal29 single-word non-tail seam).
-- Under v1.11 every body leads with the frozen @entry@ or
-- @return_point@ label and matches its exact op sequence verbatim;
-- anything else refuses here. Other gates carry no frame check (their
-- vocabularies already refuse frame ops). The cross-body linkage
-- (shared headers plus the @return_point@ reference) is owned by
-- pair validation in @IntNonTailCallFrame@, which runs after per-body
-- 'validatePlan'.
checkFrameBody :: String -> [Op] -> Either String ()
checkFrameBody gate code
  | gate /= planGateV111 = Right ()
  | otherwise =
      case code of
        (OLabel "entry" _ : _) -> checkFrameEntry code
        (OLabel "return_point" _ : _) -> checkFrameResume code
        _ -> Left "v1.11 code must lead with the frozen entry or return_point label"

-- | Exact frozen entry sequence: read x\/y from the word bank,
-- reserve (1,1) before any push\/bank\/next mutation with immediate
-- reserve-failed return, then pushW(saved x), pushInfo(bound
-- resume), bank w0 = y, next = exact callee, CONTINUE 0.
checkFrameEntry :: [Op] -> Either String ()
checkFrameEntry code =
  case code of
    [ OLabel "entry" [0, 1]
      , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
      , OALoad 1, OGetField, OLdcInt 1, OLALoad, OLStore 4
      , OALoad 1, OLdcInt 1, OLdcInt 1, OReserve 1 1
      , OIfeq "reserve_failed"
      , OGoto "entry_ok"
      , OLabel "reserve_failed" [0, 1, 2, 4]
      , OALoad 1, OReserveFailed, OIReturn
      , OLabel "entry_ok" [0, 1, 2, 4]
      , OALoad 1, OLLoad 2, OPushW
      , OALoad 1, OALoad 0, OResumeInfo "return_point", OPushInfo
      , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore
      , OALoad 1, OALoad 0, OGetCalleeInfo _, OPutNext
      , OLdcInt 0, OIReturn ] -> Right ()
    _ -> Left "v1.11 entry body differs from the frozen reserve/push/transfer template"

-- | Exact frozen resume sequence: pop the return Info, pop saved x,
-- read bank w0 (the call result), add, write bank w0, RETURN 2.
checkFrameResume :: [Op] -> Either String ()
checkFrameResume code =
  case code of
    [ OLabel "return_point" [0, 1]
      , OALoad 1, OPopInfo
      , OALoad 1, OPopW, OLStore 2
      , OALoad 1, OGetField, OLdcInt 0, OLALoad
      , OLLoad 2, OLAdd
      , OLStore 6
      , OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore
      , OLdcInt 2, OIReturn ] -> Right ()
    _ -> Left "v1.11 resume body differs from the frozen pop/compute/return template"

checkShifts :: String -> [Op] -> Either String ()
checkShifts gate code = go (zip ([0 ..] :: [Int]) code)
  where
    go [] = Right ()
    go ((idx, op) : rest) = do
      case op of
        OLShl -> requireCount idx
        OLShr -> requireCount idx
        OLUShr -> requireCount idx
        OL2I -> requireTemplate idx
        OI2L -> requireFloatReturn idx
        _ -> Right ()
      go rest
    requireCount idx =
      case drop (idx - 1) code of
        (OLdcInt n : _) | n >= 0 && n <= 63 -> Right ()
        (OL2I : _) ->
          case drop (idx - 2) code of
            (OLLoad _ : _) -> Right ()
            _ -> Left "shift without an immediately-preceding ldc_int 0..63 count or lload/l2i conversion"
        _ -> Left "shift without an immediately-preceding ldc_int 0..63 count"
    requireTemplate idx =
      case (drop (idx - 1) code, drop (idx + 1) code) of
        (OLLoad _ : _, shift : _)
          | shift == OLShl || shift == OLShr || shift == OLUShr -> Right ()
        (OLLoad _ : _, OIntBitsToFloat : _)
          | gate == planGateV14 || gate == planGateV15 || gate == planGateV16 || gate == planGateV17 || gate == planGateV18 || gate == planGateV19 || gate == planGateV110 -> Right ()
        _ | gate == planGateV14 || gate == planGateV15 || gate == planGateV16 || gate == planGateV17 || gate == planGateV18 || gate == planGateV19 || gate == planGateV110 ->
          Left "l2i outside the adjacent lload/l2i/shift or lload/l2i/int_bits_to_float template"
        _ -> Left "l2i outside the adjacent lload/l2i/shift template"
    requireFloatReturn idx =
      case drop (idx - 1) code of
        (OFloatToRawIntBits : OI2L : OLdcLong 4294967295 : OLAnd : OLStore _ : _)
          | gate == planGateV14 || gate == planGateV15 || gate == planGateV16 || gate == planGateV17 || gate == planGateV18 || gate == planGateV19 || gate == planGateV110 -> Right ()
        _ -> Left "i2l outside the adjacent float_to_raw_int_bits/i2l/ldc_long 4294967295/land/lstore template"

-- | Every @getfield@ sits in a canonical bank template and every
-- @laload@\/@lastore@ belongs to one; the single @ireturn@ is
-- preceded by @ldc_int 2@. Under v1.5 only the non-terminal prefix is
-- covered here: the last 6 transfer ops are excluded while the leading
-- @lastore@ of the 7-op terminal suffix stays in the prefix, keeping
-- the complete canonical w0 bank write under template coverage. The
-- exact suffix (with its @ldc_int 0@ return) is owned by
-- checkTailTerminal, which runs first.
checkTemplates :: String -> [Op] -> Either String ()
checkTemplates gate code = do
  let indexed = zip ([0 ..] :: [Int]) body
  covered <- fmap concat (mapM coverGet indexed)
  mapM_ (checkStray covered) indexed
  if gate == planGateV15 || gate == planGateV111
    then Right ()
    else case reverse code of
      (OIReturn : OLdcInt 2 : _) -> Right ()
      _ -> Left "ireturn is not preceded by ldc_int 2"
  where
    body =
      if gate == planGateV15
        then take (length code - 6) code
        else code
    at i
      | i < 0 = Nothing
      | otherwise =
          case drop i body of
            (op : _) -> Just op
            [] -> Nothing
    coverGet (i, OGetField) = do
      if at (i - 1) /= Just (OALoad 1)
        then Left "getfield without preceding aload 1"
        else Right ()
      case (at (i + 1), at (i + 2), at (i + 3)) of
        (Just (OLdcInt _), Just OLALoad, _) ->
          Right [i - 1, i, i + 1, i + 2]
        (Just (OLdcInt _), Just (OLLoad _), Just OLAStore) ->
          Right [i - 1, i, i + 1, i + 2, i + 3]
        _ -> Left "getfield outside a canonical bank template"
    coverGet _ = Right []
    checkStray covered (i, OLALoad)
      | i `elem` covered = Right ()
      | otherwise = Left "laload outside a bank read template"
    checkStray covered (i, OLAStore)
      | i `elem` covered = Right ()
      | otherwise = Left "lastore outside a bank write template"
    checkStray _ _ = Right ()

-- | Every non-entry label has a branch or fall-through source.
checkReachable :: [(String, Int)] -> [Op] -> Either String ()
checkReachable labelAt code =
  mapM_ requireSource [n | (n, _) <- labelAt, n /= entryName]
  where
    targets =
      [t | OIfeq t <- code] ++ [t | OIflt t <- code] ++ [t | OGoto t <- code]
    requireSource n =
      let fromBranch = n `elem` targets
          fromFall = case lookup n labelAt of
            Just i -> i > 0 && fallsThrough (indexOp (i - 1))
            Nothing -> False
      in if fromBranch || fromFall
           then Right ()
           else Left ("unreachable label: " ++ n)
    indexOp i = case drop i code of
      (op : _) -> op
      [] -> OIReturn
    entryName = case code of
      (OLabel n _ : _) -> n
      _ -> ""

walk :: [(String, Int)] -> [(Int, (Int, SlotType))] -> [Op] -> FlowSt -> Either String ()
walk _ table code st = go (zip ([0 ..] :: [Int]) code) st
  where
    go [] _ = Right ()
    go ((_, op) : rest) s = do
      s1 <- step op s
      let s2 = recordFall op rest s1
      go rest s2
    recordFall op rest s1 =
      case rest of
        ((_, OLabel next _) : _) ->
          if fallsThrough op
            then s1 {fIncoming = addIncoming next (fInit s1) (fIncoming s1)}
            else s1
        _ -> s1

    step (OLabel name decl) s = do
      if null (fStack s)
        then Right ()
        else Left ("nonempty stack at label: " ++ name)
      if isSortedUnique decl
        then Right ()
        else Left ("label initialized not sorted unique: " ++ name)
      let expected =
            case getIncoming name (fIncoming s) of
              [] -> [0, 1]
              sets -> intersectAll sets
      if decl == expected
        then Right (s {fInit = decl})
        else Left ("initialized mismatch at label: " ++ name)
    step (OALoad n) s = loadOp n TyRef StkRef s
    step (OLLoad n) s = loadOp n TyLong StkLong s
    step (OILoad n) s = loadOp n TyInt StkInt s
    step (OLStore n) s = storeOp n TyLong StkLong s
    step (OIStore n) s = storeOp n TyInt StkInt s
    step (OLdcLong _) s = Right (s {fStack = StkLong : fStack s})
    step (OLdcInt n) s = do
      if n >= -2147483648 && n <= 2147483647
        then Right ()
        else Left "ldc_int out of int32 range"
      Right (s {fStack = StkInt : fStack s})
    step OGetField s =
      case fStack s of
        (StkRef : rest) -> Right (s {fStack = StkRef : rest})
        _ -> Left "getfield stack mismatch"
    step OLALoad s =
      case fStack s of
        (StkInt : StkRef : rest) -> Right (s {fStack = StkLong : rest})
        _ -> Left "laload stack mismatch"
    step OLAStore s =
      case fStack s of
        (StkLong : StkInt : StkRef : rest) -> Right (s {fStack = rest})
        _ -> Left "lastore stack mismatch"
    step OLAdd s = arithOp s
    step OLSub s = arithOp s
    step OLMul s = arithOp s
    step OLAnd s = arithOp s
    step OLOr s = arithOp s
    step OLXor s = arithOp s
    step OLShl s = shiftOp s
    step OLShr s = shiftOp s
    step OLUShr s = shiftOp s
    step OLReverse s = convertOp "lreverse" StkLong StkLong s
    step OLUDiv s = arithOp s
    step OLURem s = arithOp s
    step OL2I s =
      case fStack s of
        (StkLong : rest) -> Right (s {fStack = StkInt : rest})
        _ -> Left "l2i stack mismatch"
    step OIntBitsToFloat s = convertOp "int_bits_to_float" StkInt StkFloat s
    step OFloatToRawIntBits s = convertOp "float_to_raw_int_bits" StkFloat StkInt s
    step OLongBitsToDouble s = convertOp "long_bits_to_double" StkLong StkDouble s
    step ODoubleToRawLongBits s = convertOp "double_to_raw_long_bits" StkDouble StkLong s
    step OFAdd s = fpAdd "fadd" StkFloat s
    step ODAdd s = fpAdd "dadd" StkDouble s
    step OFMul s = fpAdd "fmul" StkFloat s
    step ODMul s = fpAdd "dmul" StkDouble s
    step OFDiv s = fpAdd "fdiv" StkFloat s
    step ODDiv s = fpAdd "ddiv" StkDouble s
    step OFF2d s = convertOp "f2d" StkFloat StkDouble s
    step OD2f s = convertOp "d2f" StkDouble StkFloat s
    step ODSqrt s = convertOp "dsqrt" StkDouble StkDouble s
    step OI2L s = convertOp "i2l" StkInt StkLong s
    step OFCmpG s = fpCmp "fcmpg" StkFloat s
    step OFCmpL s = fpCmp "fcmpl" StkFloat s
    step ODCmpG s = fpCmp "dcmpg" StkDouble s
    step ODCmpL s = fpCmp "dcmpl" StkDouble s
    step OLCmp s =
      case fStack s of
        (StkLong : StkLong : rest) -> Right (s {fStack = StkInt : rest})
        _ -> Left "lcmp stack mismatch"
    step (OIfeq t) s = branchOp t s
    step (OIflt t) s = branchOp t s
    step (OGoto t) s = do
      if null (fStack s)
        then Right ()
        else Left ("nonempty stack at goto to: " ++ t)
      Right s {fIncoming = addIncoming t (fInit s) (fIncoming s)}
    step OIReturn s =
      case fStack s of
        -- The returned strand is consumed and the path terminates:
        -- no successor may observe it. Older gates carry exactly one
        -- terminal @ireturn@, so their behaviour is unchanged; the
        -- v1.11 reserve-failed arm can now precede its join label,
        -- which requires the empty stack.
        [StkInt] -> Right (s {fStack = []})
        _ -> Left "ireturn stack mismatch"
    step (OGetOwnInfo _) s =
      case fStack s of
        (StkRef : StkRef : _) -> Right s
        _ -> Left "get_own_info stack mismatch"
    step OPutNext s =
      case fStack s of
        (StkRef : StkRef : rest) -> Right (s {fStack = rest})
        _ -> Left "put_next stack mismatch"
    step (OReserve _ _) s =
      case fStack s of
        (StkInt : StkInt : StkRef : rest) -> Right (s {fStack = StkInt : rest})
        _ -> Left "reserve stack mismatch"
    step OReserveFailed s =
      case fStack s of
        (StkRef : rest) -> Right (s {fStack = StkInt : rest})
        _ -> Left "reserve_failed stack mismatch"
    step OPushW s =
      case fStack s of
        (StkLong : StkRef : rest) -> Right (s {fStack = rest})
        _ -> Left "push_w stack mismatch"
    step OPushInfo s =
      case fStack s of
        (StkRef : StkRef : rest) -> Right (s {fStack = rest})
        _ -> Left "push_info stack mismatch"
    step OPopInfo s =
      case fStack s of
        (StkRef : rest) -> Right (s {fStack = rest})
        _ -> Left "pop_info stack mismatch"
    step OPopW s =
      case fStack s of
        (StkRef : rest) -> Right (s {fStack = StkLong : rest})
        _ -> Left "pop_w stack mismatch"
    step (OGetCalleeInfo _) s =
      case fStack s of
        (StkRef : rest) -> Right (s {fStack = StkRef : rest})
        _ -> Left "get_callee_info stack mismatch"
    step (OResumeInfo name) s = do
      if null name
        then Left "resume_info has an empty label"
        else Right ()
      case fStack s of
        (StkRef : rest) -> Right (s {fStack = StkRef : rest})
        _ -> Left "resume_info stack mismatch"

    loadOp n want push s =
      case slotInfo table n of
        Just (_, have)
          | have == want ->
              if n `elem` fInit s
                then Right (s {fStack = push : fStack s})
                else Left ("uninitialized load of slot " ++ show n)
        _ -> Left ("load type/interval mismatch at slot " ++ show n)
    storeOp n want need s =
      case slotInfo table n of
        Just (_, have)
          | have == want ->
              case fStack s of
                (top : rest)
                  | top == need ->
                      Right (s {fStack = rest, fInit = insertSortedUnique n (fInit s)})
                _ -> Left ("store stack mismatch at slot " ++ show n)
        _ -> Left ("store type/interval mismatch at slot " ++ show n)
    arithOp s =
      case fStack s of
        (StkLong : StkLong : rest) -> Right (s {fStack = StkLong : rest})
        _ -> Left "arithmetic stack mismatch"
    convertOp name from to s =
      case fStack s of
        (top : rest) | top == from -> Right (s {fStack = to : rest})
        _ -> Left (name ++ " stack mismatch")
    fpAdd name want s =
      case fStack s of
        (right : left : rest) | right == want && left == want ->
          Right (s {fStack = want : rest})
        _ -> Left (name ++ " stack mismatch")
    fpCmp name want s =
      case fStack s of
        (right : left : rest) | right == want && left == want ->
          Right (s {fStack = StkInt : rest})
        _ -> Left (name ++ " stack mismatch")
    shiftOp s =
      case fStack s of
        (StkInt : StkLong : rest) -> Right (s {fStack = StkLong : rest})
        _ -> Left "shift stack mismatch"
    branchOp t s =
      case fStack s of
        (StkInt : rest) ->
          Right (s {fStack = rest, fIncoming = addIncoming t (fInit s) (fIncoming s)})
        _ -> Left ("branch stack mismatch to: " ++ t)

-- | Top-level structural validation of an in-memory plan.
validatePlan :: Plan -> Either String ()
validatePlan p = do
  checkTop p
  (table, _) <- checkSlots (pSlots p)
  let full = [(rSlot r, (rCat r, rType r)) | r <- pReserved p] ++ table
  checkFlow (aGate (pAdmission p)) full (pCode p)
  checkTargetBindings p

-- | v1.5 resolved-target validation (accepted ADR 0029 amendment).
-- Applies equally to raw decoded and manually constructed bindings:
-- required strings, entity binding, ns v, no parent, bounded ord,
-- exact bounded canonical bank method, owner equality with the caller
-- method, class_entry owner.class, caller unit/module agreement, and a
-- non-self target method. Final Codegen resolution is additional
-- required defense, not a replacement.
checkTargetBindings :: Plan -> Either String ()
checkTargetBindings p = do
  mapM_ (checkOne (pWorker p) (pMethod p)) tbs
  mapM_ (checkFrameCallee (pWorker p) (pMethod p)) ctbs
  where
    tbs = [tb | OGetOwnInfo tb <- pCode p]
    ctbs = [tb | OGetCalleeInfo tb <- pCode p]
    checkFrameCallee w m tb = do
      mapM_
        (nonEmpty "frame callee")
        [tbEntity tb, tbUnit tb, tbModule tb, tbName tb, tbNs tb]
      if tbEntity tb /= "binding"
        then Left "frame callee entity is not binding"
        else Right ()
      if tbNs tb /= "v"
        then Left "frame callee ns is not v"
        else Right ()
      if tbParent tb /= Nothing
        then Left "parent admitted on ns=v frame callee"
        else Right ()
      case tbOrd tb of
        Nothing -> Right ()
        Just n ->
          if n < 0 || n > 2147483647
            then Left "frame callee ord out of int range"
            else Right ()
      checkBankLabel "frame callee method" (mName (tbMethod tb))
      if mOwner (tbMethod tb) /= mOwner m
        then Left "frame callee owner differs from caller method owner"
        else Right ()
      if tbClassEntry tb /= mOwner (tbMethod tb) ++ ".class"
        then Left "frame callee class_entry is not owner.class"
        else Right ()
      if tbUnit tb /= wUnit w || tbModule tb /= wModule w
        then Left "frame callee unit/module differs from caller worker"
        else Right ()
      if mName (tbMethod tb) == mName m
        then Left "frame callee method is the caller method"
        else Right ()
      if (tbUnit tb, tbModule tb, tbName tb) == (wUnit w, wModule w, wName w)
        then Left "frame callee is the caller worker"
        else Right ()
    checkOne w m tb = do
      mapM_
        (nonEmpty "tail target")
        [tbEntity tb, tbUnit tb, tbModule tb, tbName tb, tbNs tb]
      if tbEntity tb /= "binding"
        then Left "tail target entity is not binding"
        else Right ()
      if tbNs tb /= "v"
        then Left "tail target ns is not v"
        else Right ()
      if tbParent tb /= Nothing
        then Left "parent admitted on ns=v tail target"
        else Right ()
      case tbOrd tb of
        Nothing -> Right ()
        Just n ->
          if n < 0 || n > 2147483647
            then Left "tail target ord out of int range"
            else Right ()
      checkBankLabel "tail target method" (mName (tbMethod tb))
      if mOwner (tbMethod tb) /= mOwner m
        then Left "tail target owner differs from caller method owner"
        else Right ()
      if tbClassEntry tb /= mOwner (tbMethod tb) ++ ".class"
        then Left "tail target class_entry is not owner.class"
        else Right ()
      if tbUnit tb /= wUnit w || tbModule tb /= wModule w
        then Left "tail target unit/module differs from caller worker"
        else Right ()
      if mName (tbMethod tb) == mName m
        then Left "tail target method is the caller method"
        else Right ()

-- | Exact bounded canonical bank label: @b@ followed by canonical
-- ASCII digits (no leading zeros) with an int-range number.
checkBankLabel :: String -> String -> Either String ()
checkBankLabel ctx name =
  case name of
    'b' : digits -> do
      _ <- checkCanonicalBoundedInt ctx digits
      Right ()
    _ -> Left (ctx ++ " is not a canonical b<label>")

-- | Canonical ASCII bounded int text: 1..10 ASCII digits, no leading
-- zeros unless exactly @0@, value @<= 2147483647@. Guards @reads@ and
-- numeric parsing against huge or non-ASCII input, including synthetic
-- @JVal@ bypass. Existing @asInt@ behavior is unchanged.
checkCanonicalBoundedInt :: String -> String -> Either String Integer
checkCanonicalBoundedInt ctx text = do
  if null text || length text > 10 || any (not . isAsciiDigit) text
    then Left (ctx ++ " is not canonical ASCII int text")
    else Right ()
  if length text > 1 && take 1 text == "0"
    then Left (ctx ++ " has leading zeros")
    else Right ()
  case reads text :: [(Integer, String)] of
    [(n, "")] | n <= 2147483647 -> Right n
    _ -> Left (ctx ++ " out of int range")
  where
    isAsciiDigit c = c >= '0' && c <= '9'
