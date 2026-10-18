-- SPDX-License-Identifier: Apache-2.0
-- | Production lane router: pair each projector strictly with its
-- lowering, selected by the document's ACTUAL operator -- never by a
-- CLI flag, never by fallback.
--
-- FROZEN shared-owner seam (parent-owned; declared to the Eq author
-- before capture\/consumer layers depend on it, extended for the
-- arithmetic author under the same fail-closed rule):
--
-- * an actual @<#@\/@>#@ worker routes @projectMvpWorker@ ONLY into
--   @lowerMvpWorker@ (the @<#@ lane; @>#@ arrives operand-swapped);
-- * an actual @==#@ worker routes @projectEqualWorker@ ONLY into
--   @lowerEqualWorker@ (the @==#@ lane);
-- * an actual direct @+#@/@-#@/@*#@ worker routes @projectArithmeticPlan@
--   ONLY into its own already-physical plan (the Arithmetic lane; no
--   lowerer, the projector spells the full method);
-- * an actual direct comparison worker (@<#@/@<=#@/@>#@/@>=#@/@==#@/@/=#@,
--   @Int#@ 0/1 result) routes @projectPredicatePlan@ ONLY into its own
--   already-physical plan (the Predicate lane; @lcmp@ plus branch and
--   join labels from existing IR only, no lowerer). The arithmetic
--   gate stays exact: comparison ops never enter the Arithmetic lane;
-- * one strict unboxed DEFAULT-case binder with a direct arithmetic
--   tail routes @projectChainPlan@ ONLY into its own already-physical
--   plan (the Chain lane; scrutinee plus tail from existing arithmetic
--   IR only, no lowerer). Single-DEFAULT cases never enter the LT/Eq
--   lanes (both demand a @1#@ arm), and case bodies never enter the
--   Arithmetic/Predicate lanes (both demand @e == "op" bodies);
-- * one strict direct @negateInt#@ worker with exactly one formal
--   routes @projectNegatePlan@ ONLY into its own already-physical
--   plan (the Negate lane; no lowerer). The unary lane takes a
--   bankless 'MethodRef', so the route enforces bank 0 and derives
--   the ref; two-formal and case lanes refuse one formal and op
--   bodies respectively, and Negate refuses everything else;
-- * exactly two nested strict unboxed DEFAULT-case binders with a
--   direct arithmetic tail routes @projectChainThreePlan@ ONLY into
--   its own already-physical plan (the ChainThree lane; two
--   scrutinees plus tail from existing arithmetic IR only, no
--   lowerer). One-case bodies never enter ChainThree (it demands
--   two), and two-case bodies never enter Chain (it demands one);
-- * a @case@ on @<=#@/@>=#@ with exactly one @1#@ arm plus
--   @__DEFAULT@ routes @projectOrderCasePlan@ ONLY into
--   @lowerMvpWorker@ (the OrderCase lane; operand-swap plus
--   then/else exchange into the existing @iflt@ lowering, no
--   lowerer change), and a @case@ on @/=#@ with the same arm
--   shape routes @projectNeqCasePlan@ ONLY into
--   @lowerEqualWorker@ (the NeqCase lane; then/else exchange
--   into the existing @ifeq@ lowering). @<#@/@>#@ cases never
--   enter OrderCase/NeqCase (wrong op), @==#@ cases never enter
--   them (wrong lane), and direct bodies never enter either;
-- * an actual direct @plusWord#@/@minusWord#@/@timesWord#@ worker
--   routes @projectWordPlan@ ONLY into its own already-physical
--   plan (the Word lane; no lowerer, the projector spells the full
--   method). The Word gate stays exact: word-typed formals with
--   @["word"]@ reps only, no literals, no boxed shapes; Int-typed
--   workers never enter Word (wrong rep) and Word workers never
--   enter the Int lanes (wrong op\/rep);
-- * an actual direct @not#@ worker with exactly one formal routes
--   @projectWordComplementPlan@ ONLY into its own already-physical
--   plan (the Complement lane; no lowerer, the projector spells the
--   @-x-1@ method with existing ops only). The unary lane takes a
--   bankless 'MethodRef', so the route enforces bank 0 and derives
--   the ref (mirroring Negate); one-formal Int workers never enter
--   Complement (wrong op) and @not#@ workers never enter the Int
--   lanes (wrong op\/rep);
-- * an actual direct @plusWord#@/@minusWord#@/@timesWord#@ worker with
--   exactly one formal, one formal-var operand and one unsigned
--   literal operand routes @projectWordLiteralPlan@ ONLY into its own
--   already-physical plan (the Literal lane; no lowerer, the projector
--   spells the full method). The unary lane takes a bankless
--   'MethodRef', so the route enforces bank 0 and derives the ref;
--   var-only Word workers never enter Literal (no literal) and
--   literal workers never enter Word (literal operand);
-- * an actual direct @word2Int#@ worker with exactly one @Word#@ formal
--   routes @projectWord2IntPlan@ ONLY into its own already-physical
--   plan (the Word2Int lane; no lowerer, bank-0 traffic only, identity
--   bits). The unary lane takes a bankless 'MethodRef', so the route
--   enforces bank 0 and derives the ref; @Int#@ workers never enter
--   Word2Int (wrong rep) and @word2Int#@ workers never enter the Int
--   lanes (wrong op\/rep);
-- * an actual direct @int2Word#@ worker with exactly one @Int#@ formal
--   routes @projectInt2WordPlan@ ONLY into its own already-physical
--   plan (the Int2Word lane; no lowerer, bank-0 traffic only, identity
--   bits). The unary lane takes a bankless 'MethodRef', so the route
--   enforces bank 0 and derives the ref; @Word#@ workers never enter
--   Int2Word (wrong rep) and @int2Word#@ workers never enter the Word
--   lanes (wrong op\/rep);
-- * an actual direct @and#@/@or#@/@xor#@ worker with exactly two
--   ordered distinct @Word#@ formals routes @projectWordBitPlan@ ONLY
--   into its own already-physical plan (the WordBit lane; no lowerer,
--   the projector spells the full method under the explicit
--   @native-plan-v1.1@ gate). Binary @MethodSpec@ banks like Word;
--   @plusWord#@ workers never enter Bit (wrong op) and @and#@ workers
--   never enter Word (wrong op);
-- * an actual direct @and#@ worker with exactly one formal-var and one
--   unsigned literal operand routes @projectWordBitLiteralPlan@ ONLY
--   into its own already-physical plan (the BitLiteral lane; no
--   lowerer, the projector spells the full method under the explicit
--   @native-plan-v1.1@ gate). The unary lane takes a bankless
--   'MethodRef', so the route enforces bank 0 and derives the ref;
--   two-formal Bit workers never enter BitLiteral (wrong shape) and
--   bit-literal workers never enter Bit (literal operand);
-- * an actual direct @andI#@/@orI#@/@xorI#@ worker with exactly two
--   ordered distinct @Int#@ formals routes @projectIntBitPlan@ ONLY
--   into its own already-physical plan (the IntBit lane; no lowerer,
--   the projector spells the full method under the explicit
--   @native-plan-v1.1@ gate). Binary @MethodSpec@ banks like Int
--   arithmetic; @+#@ workers never enter IntBit (wrong op) and
--   @andI#@ workers never enter Arithmetic (wrong op);
-- * an actual direct @andI#@ worker with exactly one formal-var and
--   one signed literal operand routes @projectIntBitLiteralPlan@
--   ONLY into its own already-physical plan (the IntBitLiteral lane;
--   no lowerer, the projector spells the full method under the
--   explicit @native-plan-v1.1@ gate). The unary lane takes a
--   bankless 'MethodRef', so the route enforces bank 0 and derives
--   the ref; two-formal IntBit workers never enter IntBitLiteral
--   (wrong shape) and int-bit-literal workers never enter IntBit
--   (literal operand);
-- * an actual direct @int64ToInt#@ worker with exactly one @Int64#@
--   formal routes @projectInt64ToIntPlan@ ONLY into its own
--   already-physical plan (the Int64ToInt lane; no lowerer, the
--   projector spells the full method under the exact @native-plan-v1@
--   gate). The unary lane takes a bankless 'MethodRef', so the route
--   enforces bank 0 and derives the ref; @word2Int#@ workers never
--   enter Int64ToInt (wrong op\/rep) and @int64ToInt#@ workers never
--   enter the Word casts (wrong rep);
-- * an actual direct @uncheckedIShiftL#@/@uncheckedIShiftRA#@/
--   @uncheckedIShiftRL#@ worker with exactly one formal-var and one
--   @number@\/@int@ count literal 0..63 routes
--   @projectIntShiftLiteralPlan@ ONLY into its own already-physical
--   plan (the IntShiftLiteral lane; no lowerer, the projector spells
--   the full method under the explicit @native-plan-v1.2@ gate). The
--   unary lane takes a bankless 'MethodRef', so the route enforces
--   bank 0 and derives the ref; two-operand-var shift workers never
--   enter IntShiftLiteral (wrong shape) and shift-literal workers
--   never enter IntBit (literal operand);
-- * an actual direct @uncheckedShiftL#@/@uncheckedShiftRL#@ worker
--   with exactly one formal-var and one @number@\/@int@ count literal
--   0..63 routes @projectWordShiftLiteralPlan@ ONLY into its own
--   already-physical plan (the WordShiftLiteral lane; no lowerer, the
--   projector spells the full method under the explicit
--   @native-plan-v1.2@ gate). The unary lane takes a bankless
--   'MethodRef', so the route enforces bank 0 and derives the ref;
--   two-operand-var shift workers never enter WordShiftLiteral
--   (wrong shape) and word-shift-literal workers never enter WordBit
--   (literal operand);
-- * an actual direct @eqWord#@/@neWord#@ worker with exactly two
--   ordered distinct @Word#@ formals routes @projectWordEqualityPlan@
--   ONLY into its own already-physical plan (the WordEquality lane;
--   no lowerer, the projector spells the full method under the exact
--   @native-plan-v1@ gate). Binary @MethodSpec@ banks (0,1) like the
--   Int equality lane; @==#@ workers never enter WordEquality (wrong
--   op\/rep) and @eqWord#@ workers never enter Equal (wrong rep);
-- * an actual direct @ltWord#@/@leWord#@/@gtWord#@/@geWord#@ worker
--   with exactly two ordered distinct @Word#@ formals routes
--   @projectWordOrderPlan@ ONLY into its own already-physical plan
--   (the WordOrder lane; no lowerer, the projector spells the full
--   method under the exact @native-plan-v1@ gate). Binary @MethodSpec@
--   banks (0,1) like the Int order lane; @<#@ workers never enter
--   WordOrder (wrong op\/rep) and @ltWord#@ workers never enter
--   OrderCase (wrong rep);
-- * an actual direct @+#@/@-#@/@*#@ worker with exactly one formal-var
--   and one @number@\/@int@ literal routes
--   @projectIntArithmeticLiteralPlan@ ONLY into its own already-physical
--   plan (the IntArithmeticLiteral lane; no lowerer, the projector
--   spells the full method under the exact @native-plan-v1@ gate). The
--   unary lane takes a bankless 'MethodRef', so the route enforces
--   bank 0 and derives the ref; two-formal arithmetic workers never
--   enter IntArithmeticLiteral (wrong shape) and arithmetic-literal
--   workers never enter IntBitLiteral (wrong op);
-- * an actual direct @notI#@ worker with exactly one formal-var routes
--   @projectIntComplementPlan@ ONLY into its own already-physical
--   plan (the IntComplement lane; no lowerer, the projector spells
--   the full method under the exact @native-plan-v1@ gate). The unary
--   lane takes a bankless 'MethodRef', so the route enforces bank 0
--   and derives the ref; negate workers never enter IntComplement
--   (wrong op) and complement workers never enter Negate (wrong op);
-- * an actual direct @<#@/@<=#@/@>#@/@>=#@/@==#@/@/=#@ worker with
--   exactly one formal-var and one @number@\/@int@ literal routes
--   @projectIntPredicateLiteralPlan@ ONLY into its own already-physical
--   plan (the IntPredicateLiteral lane; no lowerer, the projector
--   spells the full method under the exact @native-plan-v1@ gate). The
--   unary lane takes a bankless 'MethodRef', so the route enforces
--   bank 0 and derives the ref; two-formal predicate workers never
--   enter IntPredicateLiteral (wrong shape) and predicate-literal
--   workers never enter IntPredicate (wrong shape);
-- * an actual direct @eqWord#@/@neWord#@/@ltWord#@/@leWord#@/@gtWord#@/
--   @geWord#@ worker with exactly one formal-var and one @number@\/
--   @word@ literal routes @projectWordPredicateLiteralPlan@ ONLY into
--   its own already-physical plan (the WordPredicateLiteral lane; no
--   lowerer, the projector spells the full method under the exact
--   @native-plan-v1@ gate). The unary lane takes a bankless
--   'MethodRef', so the route enforces bank 0 and derives the ref;
--   two-formal Word order/equality workers never enter
--   WordPredicateLiteral (wrong shape) and predicate-literal workers
--   never enter WordOrder\/WordEquality (wrong shape);
-- * an actual direct @intToInt64#@ worker with exactly one @Int#@
--   formal-var routes @projectIntToInt64Plan@ ONLY into its own
--   already-physical plan (the IntToInt64 lane; no lowerer, the
--   projector spells the full method under the exact @native-plan-v1@
--   gate). The unary lane takes a bankless 'MethodRef', so the route
--   enforces bank 0 and derives the ref; @int64ToInt#@ workers never
--   enter IntToInt64 (wrong op\/rep) and @intToInt64#@ workers never
--   enter Int64ToInt (wrong op\/rep);
-- * an actual direct @word64ToWord#@ worker with exactly one @Word64#@
--   formal-var routes @projectWord64ToWordPlan@ ONLY into its own
--   already-physical plan (the Word64ToWord lane; no lowerer, the
--   projector spells the full method under the exact @native-plan-v1@
--   gate). The unary lane takes a bankless 'MethodRef', so the route
--   enforces bank 0 and derives the ref; @wordToWord64#@ workers never
--   enter Word64ToWord (wrong op\/rep) and @word64ToWord#@ workers
--   never enter WordToWord64 (wrong op\/rep);
-- * an actual direct @wordToWord64#@ worker with exactly one @Word#@
--   formal-var routes @projectWordToWord64Plan@ ONLY into its own
--   already-physical plan (the WordToWord64 lane; same bankless bank-0
--   rule). @word64ToWord#@ workers never enter WordToWord64 (wrong
--   op\/rep) and @wordToWord64#@ workers never enter Word64ToWord
--   (wrong op\/rep);
-- * an actual direct @narrow8Int#@/@narrow16Int#@/@narrow32Int#@
--   worker with exactly one @Int#@ formal-var routes its own
--   projector ONLY into its own already-physical plan (the
--   IntNarrow8/16/32 lanes; same bankless bank-0 rule). Other widths
--   never enter (wrong op);
-- * an actual direct @narrow8Word#@/@narrow16Word#@/@narrow32Word#@
--   worker with exactly one @Word#@ formal-var routes its own
--   projector ONLY into its own already-physical plan (the
--   WordNarrow8/16/32 lanes; same bankless bank-0 rule). Other widths
--   never enter (wrong op);
-- * an actual strict two-Word# chain (arithmetic scrutinee plus one
--   direct arithmetic tail over plusWord#/minusWord#/timesWord#) routes
--   @projectChainWordPlan@ ONLY into its own already-physical plan (the
--   WordChain lane; banks exactly (0,1)). Other shapes never enter;
-- * an actual direct @plusInt64#@/@subInt64#@/@timesInt64#@ worker with
--   exactly two @Int64#@ formal-vars routes its own projector ONLY into
--   its own already-physical plan (the Int64Arithmetic lane; banks
--   exactly (0,1)). Other widths never enter (wrong op);
-- * an actual direct @plusInt8#@/@subInt8#@/@timesInt8#@ worker with
--   exactly two @Int8#@ formal-vars routes its own projector ONLY into
--   its own already-physical plan (the Int8Arithmetic lane; banks
--   exactly (0,1)). Other widths never enter (wrong op);
-- * an actual direct @plusWord8#@/@subWord8#@/@timesWord8#@ worker with
--   exactly two @Word8#@ formal-vars routes its own projector ONLY into
--   its own already-physical plan (the Word8Arithmetic lane; banks
--   exactly (0,1)). Other widths never enter (wrong op);
-- * an actual direct @plusInt16#@/@subInt16#@/@timesInt16#@ or
--   @plusInt32#@/@subInt32#@/@timesInt32#@ worker with exactly two
--   @Int16#@/@Int32#@ formal-vars routes its own projector ONLY into
--   its own already-physical plan (the Int1632Arithmetic lane; banks
--   exactly (0,1)). Other widths never enter (wrong op);
-- * an actual direct @plusWord16#@/@subWord16#@/@timesWord16#@ or
--   @plusWord32#@/@subWord32#@/@timesWord32#@ worker with exactly two
--   @Word16#@/@Word32#@ formal-vars routes its own projector ONLY into
--   its own already-physical plan (the Word1632Arithmetic lane; banks
--   exactly (0,1)). Other widths never enter (wrong op);
-- * an actual direct @plusFloat#@ worker with exactly two @Float#@
--   formal-vars routes its own projector ONLY into its own
--   already-physical plan (the FloatAdd lane; banks exactly (0,1)).
--   Other widths never enter (wrong op);
-- * an actual direct @+##@ worker with exactly two @Double#@
--   formal-vars routes its own projector ONLY into its own
--   already-physical plan (the DoubleAdd lane; banks exactly (0,1)).
--   Other widths never enter (wrong op);
-- * an actual direct @ltWord8#@ worker with exactly two @Word8#@
--   formal-vars and an @Int#@ result routes its own projector ONLY into
--   its own already-physical plan (the Word8Predicate lane; banks
--   exactly (0,1)). Other widths never enter (wrong op);
-- * an actual direct @ltInt8#@ worker with exactly two @Int8#@
--   formal-vars and an @Int#@ result routes its own projector ONLY into
--   its own already-physical plan (the Int8Predicate lane; banks
--   exactly (0,1)). Other widths never enter (wrong op);
-- * an actual direct @ltWord16#@ worker with exactly two @Word16#@
--   formal-vars and an @Int#@ result routes its own projector ONLY into
--   its own already-physical plan (the Word1632Predicate lane; banks
--   exactly (0,1)). Other widths never enter (wrong op);
-- * an actual direct @ltInt16#@ worker with exactly two @Int16#@
--   formal-vars and an @Int#@ result routes its own projector ONLY into
--   its own already-physical plan (the Int1632Predicate lane; banks
--   exactly (0,1)). Other widths never enter (wrong op);
-- * an actual direct @plusWord64#@/@subWord64#@/@timesWord64#@ worker with
--   exactly two @Word64#@ formal-vars routes its own projector ONLY into
--   its own already-physical plan (the Word64Arithmetic lane; banks
--   exactly (0,1)). Other widths never enter (wrong op);
-- * an actual unsigned @ltWord#@/@leWord#@/@gtWord#@/@geWord#@ case with a
--   primitive-@Int#@ binder and two direct Word# arithmetic arms routes
--   @projectWordOrderCasePlan@ ONLY into its own already-physical plan
--   (the WordOrderCase lane; banks exactly (0,1)). Predicate shapes and
--   rep relabeling never enter;
-- * an actual direct @and64#@/@or64#@/@xor64#@ worker with exactly two
--   @Word64#@ formal-vars routes its own projector ONLY into its own
--   already-physical plan (the Word64Bit lane under the @native-plan-v1.1@
--   gate; banks exactly (0,1)). Other widths never enter (wrong op);
-- * an actual direct signed Int64# comparison (all six @eq/ne/lt/le/gt/ge
--   Int64#@) with @Int#@ result routes its own projector ONLY into its
--   own already-physical plan (the Int64Predicate lane; banks exactly
--   (0,1)). Rep relabeling never enters;
-- * an actual direct unsigned Word64# comparison (all six @eq/ne/lt/le/gt/ge
--   Word64#@, bias+lcmp) with @Int#@ result routes its own projector ONLY
--   into its own already-physical plan (the Word64Predicate lane; banks
--   exactly (0,1)). Rep relabeling never enters;
-- * an actual direct @negateInt64#@ worker with exactly one @Int64#@
--   formal-var routes its own projector ONLY into its own
--   already-physical plan (the Int64Negate lane; bank 0). Other widths
--   never enter (wrong op);
-- * an actual direct @not64#@ worker with exactly one @Word64#@
--   formal-var routes its own projector ONLY into its own
--   already-physical plan (the Word64Not lane under the @native-plan-v1.1@
--   gate; bank 0). Other widths never enter (wrong op);
-- * a document no projector admits refuses outright -- a malformed Eq
--   worker is never reinterpreted as any other lane (and vice versa
--   for every pair), and there is no Java-side fallback;
-- * a document MORE THAN ONE projector admits refuses as ambiguous
--   rather than guessing (unreachable for single-operator worker
--   bodies -- @case@ on @<#@/@==#@ versus direct @op@ @+#@/@-#@/@*#@
--   are mutually exclusive tags -- kept fail-closed);
-- * the 'PlanModel' ABI and receipt shape are unchanged: routing only
--   chooses which whole-method lowering proves the plan.
--
-- Status: SOURCE ONLY, UNRUN. Strict pinned-GHC-9.14 @-Wall -Werror@
-- typecheck is owed to a Root strict window; no GHC\/java\/build
-- launch happened here.
module PlanRoute (routeWorker, LaneVerdict (..), classifyWorker, negateLaneFor) where

import Data.Either (isRight)
import EqualProject (projectEqualWorker)
import Int64ToInt (projectInt64ToIntPlan)
import IntToInt64 (projectIntToInt64Plan)
import Word64Cast (projectWord64ToWordPlan, projectWordToWord64Plan)
import IntNarrow (projectNarrow8IntPlan, projectNarrow16IntPlan, projectNarrow32IntPlan)
import WordNarrow (projectNarrow8WordPlan, projectNarrow16WordPlan, projectNarrow32WordPlan)
import IntArithmetic (projectArithmeticPlan)
import IntArithmeticLiteral (projectIntArithmeticLiteralPlan)
import IntBit (projectIntBitPlan)
import IntBitLiteral (projectIntBitLiteralPlan)
import IntChain (projectChainPlan)
import IntChainThree (projectChainThreePlan)
import IntComplement (projectIntComplementPlan)
import IntNegate (projectNegatePlan)
import IntShiftLiteral (projectIntShiftLiteralPlan)
import IntOrderCase (projectNeqCasePlan, projectOrderCasePlan)
import IntPredicate (projectPredicatePlan)
import IntPredicateLiteral (projectIntPredicateLiteralPlan)
import Jstg.Json (JVal)
import PlanAdmission (MethodSpec (..), WantedWorker, projectMvpWorker)
import PlanLower (lowerEqualWorker, lowerMvpWorker)
import PlanModel (MethodRef (..), Plan)
import WordBit (projectWordBitPlan)
import WordBitLiteral (projectWordBitLiteralPlan)
import WordCast (projectInt2WordPlan, projectWord2IntPlan)
import WordShiftLiteral (projectWordShiftLiteralPlan)
import WordComplement (projectWordComplementPlan)
import WordEquality (projectWordEqualityPlan)
import WordOrder (projectWordOrderPlan)
import WordPredicateLiteral (projectWordPredicateLiteralPlan)
import WordLiteral (projectWordLiteralPlan)
import WordProject (projectWordPlan)
import WordChain (projectChainWordPlan)
import Int64Arithmetic (projectInt64ArithmeticPlan)
import DoubleAdd (projectDoubleAddPlan)
import FloatAdd (projectFloatAddPlan)
import Int1632Predicate (projectInt1632PredicatePlan)
import Int8Predicate (projectInt8PredicatePlan)
import Int1632Arithmetic (projectInt1632ArithmeticPlan)
import Int8Arithmetic (projectInt8ArithmeticPlan)
import Word1632Arithmetic (projectWord1632ArithmeticPlan)
import Word1632Predicate (projectWord1632PredicatePlan)
import Word8Arithmetic (projectWord8ArithmeticPlan)
import Word8Predicate (projectWord8PredicatePlan)
import Word64Arithmetic (projectWord64ArithmeticPlan)
import WordOrderCase (projectWordOrderCasePlan)
import Word64Bit (projectWord64BitPlan)
import Int64Predicate (projectInt64PredicatePlan)
import Word64Predicate (projectWord64PredicatePlan)
import Int64Negate (projectInt64NegatePlan)
import Word64Not (projectWord64NotPlan)

-- | Route one worker document to exactly one lane's plan. Pure: every
-- refusal is a value, so malformed input can never escape as a
-- wrong-lane plan.
routeWorker :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
routeWorker want method docHash srcHash doc =
  case ( projectMvpWorker want method docHash srcHash doc
       , projectEqualWorker want method docHash srcHash doc
       , projectArithmeticPlan want method docHash srcHash doc
       , projectPredicatePlan want method docHash srcHash doc
       , projectChainPlan want method docHash srcHash doc
       , projectChainThreePlan want method docHash srcHash doc
       , projectOrderCasePlan want method docHash srcHash doc
       , projectNeqCasePlan want method docHash srcHash doc
       , negateLane
       , projectWordPlan want method docHash srcHash doc
       , complementLane
       , literalLane
       , castWordLane
       , castIntLane
       , projectWordBitPlan want method docHash srcHash doc
       , bitLitLane
       , projectIntBitPlan want method docHash srcHash doc
       , intBitLitLane
       , int64ToIntLane
       , intShiftLitLane
       , wordShiftLitLane
       , projectWordEqualityPlan want method docHash srcHash doc
       , projectWordOrderPlan want method docHash srcHash doc
       , intArithLitLane
       , intCmplLane
       , predLitLane
       , wordPredLitLane
       , intTo64Lane
       , word64ToWordLane
       , wordToWord64Lane
       , intNarrow8Lane
       , intNarrow16Lane
       , intNarrow32Lane
       , wordNarrow8Lane
       , wordNarrow16Lane
       , wordNarrow32Lane
       , wordChainLane
       , int64ArithLane
       , word64ArithLane
       , wordOrderCaseLane
       , word64BitLane
       , int64PredLane
       , word64PredLane
       , int64NegLane
       , word64NotLane
       , int8ArithLane
       , word8ArithLane
       , int1632ArithLane
       , word1632ArithLane
       , floatAddLane
       , doubleAddLane
       , word8PredLane
       , int8PredLane
       , word1632PredLane
       , int1632PredLane) of
    (Right ltSpec, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> lowerMvpWorker ltSpec
    (Left _, Right eqSpec, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> lowerEqualWorker eqSpec
    (Left _, Left _, Right arithPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right arithPlan
    (Left _, Left _, Left _, Right predPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right predPlan
    (Left _, Left _, Left _, Left _, Right chainPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right chainPlan
    (Left _, Left _, Left _, Left _, Left _, Right chainThreePlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right chainThreePlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Right orderSpec, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> lowerMvpWorker orderSpec
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right neqSpec, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> lowerEqualWorker neqSpec
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right negPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right negPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right wordPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right wordPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right cmplPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right cmplPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right litPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right litPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right w2iPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right w2iPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right i2wPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right i2wPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right bitPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right bitPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right bitLitPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right bitLitPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right intBitPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right intBitPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right intBitLitPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right intBitLitPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right int64Plan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right int64Plan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right intShiftPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right intShiftPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right wordShiftPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right wordShiftPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right wordEqualityPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right wordEqualityPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right wordOrderPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right wordOrderPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right arithLitPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right arithLitPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right intCmplPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right intCmplPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right predLitPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right predLitPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right wordPredLitPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right wordPredLitPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right intTo64Plan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right intTo64Plan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right w64ToWPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right w64ToWPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right wToW64Plan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right wToW64Plan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right narrow8IntPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right narrow8IntPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right narrow16IntPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right narrow16IntPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right narrow32IntPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right narrow32IntPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right narrow8WordPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right narrow8WordPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right narrow16WordPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right narrow16WordPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right narrow32WordPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right narrow32WordPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right wordChainPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right wordChainPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right int64ArithPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right int64ArithPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right word64ArithPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right word64ArithPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right wordOrderCasePlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right wordOrderCasePlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right word64BitPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right word64BitPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right int64PredPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right int64PredPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right word64PredPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right word64PredPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right int64NegPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right int64NegPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right word64NotPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right word64NotPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right int8ArithPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right int8ArithPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right word8ArithPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right word8ArithPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right int1632ArithPlan, Left _, Left _, Left _, Left _, Left _, Left _, Left _) -> Right int1632ArithPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right word1632ArithPlan, Left _, Left _, Left _, Left _, Left _, Left _) -> Right word1632ArithPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right floatAddPlan, Left _, Left _, Left _, Left _, Left _) -> Right floatAddPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right doubleAddPlan, Left _, Left _, Left _, Left _) -> Right doubleAddPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right word8PredPlan, Left _, Left _, Left _) -> Right word8PredPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right int8PredPlan, Left _, Left _) -> Right int8PredPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right word1632PredPlan, Left _) -> Right word1632PredPlan
    (Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Left _, Right int1632PredPlan) -> Right int1632PredPlan
    (Left ltWhy, Left eqWhy, Left arithWhy, Left predWhy, Left chainWhy, Left chainThreeWhy, Left orderWhy, Left neqWhy, Left negWhy, Left wordWhy, Left cmplWhy, Left litWhy, Left w2iWhy, Left i2wWhy, Left bitWhy, Left bitLitWhy, Left intBitWhy, Left intBitLitWhy, Left int64Why, Left intShiftWhy, Left wordShiftWhy, Left wordEqualityWhy, Left wordOrderWhy, Left intArithLitWhy, Left intCmplWhy, Left predLitWhy, Left wordPredLitWhy, Left intTo64Why, Left w64ToWWhy, Left wToW64Why, Left narrow8IntWhy, Left narrow16IntWhy, Left narrow32IntWhy, Left narrow8WordWhy, Left narrow16WordWhy, Left narrow32WordWhy, Left wordChainWhy, Left int64ArithWhy, Left word64ArithWhy, Left wordOrderCaseWhy, Left word64BitWhy, Left int64PredWhy, Left word64PredWhy, Left int64NegWhy, Left word64NotWhy, Left int8ArithWhy, Left word8ArithWhy, Left int1632ArithWhy, Left word1632ArithWhy, Left floatAddWhy, Left doubleAddWhy, Left word8PredWhy, Left int8PredWhy, Left word1632PredWhy, Left int1632PredWhy) ->
      Left ("no lane admitted (LT refused: " ++ ltWhy ++ "; Eq refused: " ++ eqWhy
        ++ "; Arithmetic refused: " ++ arithWhy ++ "; Predicate refused: " ++ predWhy
        ++ "; Chain refused: " ++ chainWhy ++ "; ChainThree refused: " ++ chainThreeWhy
        ++ "; OrderCase refused: " ++ orderWhy ++ "; NeqCase refused: " ++ neqWhy
        ++ "; Negate refused: " ++ negWhy ++ "; Word refused: " ++ wordWhy
        ++ "; Complement refused: " ++ cmplWhy ++ "; Literal refused: " ++ litWhy
        ++ "; Word2Int refused: " ++ w2iWhy ++ "; Int2Word refused: " ++ i2wWhy ++ "; Bit refused: " ++ bitWhy ++ "; BitLiteral refused: " ++ bitLitWhy
        ++ "; IntBit refused: " ++ intBitWhy ++ "; IntBitLiteral refused: " ++ intBitLitWhy
        ++ "; Int64ToInt refused: " ++ int64Why ++ "; IntShiftLiteral refused: " ++ intShiftWhy
        ++ "; WordShiftLiteral refused: " ++ wordShiftWhy
        ++ "; WordEquality refused: " ++ wordEqualityWhy ++ "; WordOrder refused: " ++ wordOrderWhy
        ++ "; IntArithmeticLiteral refused: " ++ intArithLitWhy
        ++ "; IntComplement refused: " ++ intCmplWhy ++ "; IntPredicateLiteral refused: " ++ predLitWhy
        ++ "; WordPredicateLiteral refused: " ++ wordPredLitWhy ++ "; IntToInt64 refused: " ++ intTo64Why
        ++ "; Word64ToWord refused: " ++ w64ToWWhy ++ "; WordToWord64 refused: " ++ wToW64Why
        ++ "; IntNarrow8 refused: " ++ narrow8IntWhy ++ "; IntNarrow16 refused: " ++ narrow16IntWhy ++ "; IntNarrow32 refused: " ++ narrow32IntWhy
        ++ "; WordNarrow8 refused: " ++ narrow8WordWhy ++ "; WordNarrow16 refused: " ++ narrow16WordWhy ++ "; WordNarrow32 refused: " ++ narrow32WordWhy ++ "; WordChain refused: " ++ wordChainWhy ++ "; Int64Arithmetic refused: " ++ int64ArithWhy ++ "; Word64Arithmetic refused: " ++ word64ArithWhy ++ "; WordOrderCase refused: " ++ wordOrderCaseWhy ++ "; Word64Bit refused: " ++ word64BitWhy ++ "; Int64Predicate refused: " ++ int64PredWhy ++ "; Word64Predicate refused: " ++ word64PredWhy ++ "; Int64Negate refused: " ++ int64NegWhy ++ "; Word64Not refused: " ++ word64NotWhy ++ "; Int8Arithmetic refused: " ++ int8ArithWhy ++ "; Word8Arithmetic refused: " ++ word8ArithWhy ++ "; Int1632Arithmetic refused: " ++ int1632ArithWhy ++ "; Word1632Arithmetic refused: " ++ word1632ArithWhy ++ "; FloatAdd refused: " ++ floatAddWhy ++ "; DoubleAdd refused: " ++ doubleAddWhy ++ "; Word8Predicate refused: " ++ word8PredWhy ++ "; Int8Predicate refused: " ++ int8PredWhy ++ "; Word1632Predicate refused: " ++ word1632PredWhy ++ "; Int1632Predicate refused: " ++ int1632PredWhy ++ ")")
    _ ->
      Left "ambiguous: more than one lane admitted; refusing rather than guessing"
  where
    negateLane = negateLaneFor want method docHash srcHash doc
    complementLane = complementLaneFor want method docHash srcHash doc
    literalLane = literalLaneFor want method docHash srcHash doc
    castWordLane = castWordLaneFor want method docHash srcHash doc
    castIntLane = castIntLaneFor want method docHash srcHash doc
    bitLitLane = bitLitLaneFor want method docHash srcHash doc
    intBitLitLane = intBitLitLaneFor want method docHash srcHash doc
    int64ToIntLane = int64ToIntLaneFor want method docHash srcHash doc
    intShiftLitLane = intShiftLitLaneFor want method docHash srcHash doc
    wordShiftLitLane = wordShiftLitLaneFor want method docHash srcHash doc
    intArithLitLane = intArithLitLaneFor want method docHash srcHash doc
    intCmplLane = intCmplLaneFor want method docHash srcHash doc
    predLitLane = predLitLaneFor want method docHash srcHash doc
    wordPredLitLane = wordPredLitLaneFor want method docHash srcHash doc
    intTo64Lane = intTo64LaneFor want method docHash srcHash doc
    word64ToWordLane = word64ToWordLaneFor want method docHash srcHash doc
    wordToWord64Lane = wordToWord64LaneFor want method docHash srcHash doc
    intNarrow8Lane = intNarrow8LaneFor want method docHash srcHash doc
    intNarrow16Lane = intNarrow16LaneFor want method docHash srcHash doc
    intNarrow32Lane = intNarrow32LaneFor want method docHash srcHash doc
    wordNarrow8Lane = wordNarrow8LaneFor want method docHash srcHash doc
    wordNarrow16Lane = wordNarrow16LaneFor want method docHash srcHash doc
    wordNarrow32Lane = wordNarrow32LaneFor want method docHash srcHash doc
    wordChainLane = projectChainWordPlan want method docHash srcHash doc
    int64ArithLane = projectInt64ArithmeticPlan want method docHash srcHash doc
    word64ArithLane = projectWord64ArithmeticPlan want method docHash srcHash doc
    wordOrderCaseLane = projectWordOrderCasePlan want method docHash srcHash doc
    word64BitLane = projectWord64BitPlan want method docHash srcHash doc
    int64PredLane = projectInt64PredicatePlan want method docHash srcHash doc
    word64PredLane = projectWord64PredicatePlan want method docHash srcHash doc
    int64NegLane = projectInt64NegatePlan want method docHash srcHash doc
    word64NotLane = projectWord64NotPlan want method docHash srcHash doc
    int8ArithLane = projectInt8ArithmeticPlan want method docHash srcHash doc
    word8ArithLane = projectWord8ArithmeticPlan want method docHash srcHash doc
    int1632ArithLane = projectInt1632ArithmeticPlan want method docHash srcHash doc
    word1632ArithLane = projectWord1632ArithmeticPlan want method docHash srcHash doc
    floatAddLane = projectFloatAddPlan want method docHash srcHash doc
    doubleAddLane = projectDoubleAddPlan want method docHash srcHash doc
    word8PredLane = projectWord8PredicatePlan want method docHash srcHash doc
    int8PredLane = projectInt8PredicatePlan want method docHash srcHash doc
    word1632PredLane = projectWord1632PredicatePlan want method docHash srcHash doc
    int1632PredLane = projectInt1632PredicatePlan want method docHash srcHash doc

-- | The unary lane takes a bankless 'MethodRef': one fixed bank
-- admits no remap, so the route enforces bank 0 here and derives
-- the ref. Bank Y is vestigial under the single production
-- caller, which always supplies banks 0 and 1.
negateLaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
negateLaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "negate lane needs bank 0"
    else projectNegatePlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the Negate bank rule: the complement lane takes a bankless
-- 'MethodRef', so the route enforces bank 0 here and derives the ref.
complementLaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
complementLaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "complement lane needs bank 0"
    else projectWordComplementPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the unary bank rule: the literal lane takes a bankless
-- 'MethodRef', so the route enforces bank 0 here and derives the ref.
literalLaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
literalLaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "literal lane needs bank 0"
    else projectWordLiteralPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the unary bank rule for the word-to-int cast lane.
castWordLaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
castWordLaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "word2int lane needs bank 0"
    else projectWord2IntPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the unary bank rule for the int-to-word cast lane.
castIntLaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
castIntLaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "int2word lane needs bank 0"
    else projectInt2WordPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the unary bank rule for the bit-literal lane: it takes a
-- bankless 'MethodRef', so the route enforces bank 0 and derives the
-- ref. Two-formal Bit workers never enter BitLiteral (wrong shape).
bitLitLaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
bitLitLaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "bitliteral lane needs bank 0"
    else projectWordBitLiteralPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the unary bank rule for the int-bit-literal lane: it
-- takes a bankless 'MethodRef', so the route enforces bank 0 and
-- derives the ref. Two-formal IntBit workers never enter
-- IntBitLiteral (wrong shape).
intBitLitLaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
intBitLitLaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "intbitliteral lane needs bank 0"
    else projectIntBitLiteralPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the unary bank rule for the int64-to-int lane: it takes
-- a bankless 'MethodRef', so the route enforces bank 0 and derives
-- the ref.
int64ToIntLaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
int64ToIntLaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "int64toint lane needs bank 0"
    else projectInt64ToIntPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the unary bank rule for the int-shift-literal lane: it
-- takes a bankless 'MethodRef', so the route enforces bank 0 and
-- derives the ref. Two-operand-var shift workers never enter
-- IntShiftLiteral (wrong shape).
intShiftLitLaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
intShiftLitLaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "intshiftliteral lane needs bank 0"
    else projectIntShiftLiteralPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the unary bank rule for the word-shift-literal lane: it
-- takes a bankless 'MethodRef', so the route enforces bank 0 and
-- derives the ref. Two-operand-var shift workers never enter
-- WordShiftLiteral (wrong shape).
wordShiftLitLaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
wordShiftLitLaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "wordshiftliteral lane needs bank 0"
    else projectWordShiftLiteralPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the unary bank rule for the int-arithmetic-literal lane:
-- it takes a bankless 'MethodRef', so the route enforces bank 0 and
-- derives the ref. Two-formal arithmetic workers never enter
-- IntArithmeticLiteral (wrong shape).
intArithLitLaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
intArithLitLaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "intarithmeticliteral lane needs bank 0"
    else projectIntArithmeticLiteralPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the unary bank rule for the int-complement lane: it
-- takes a bankless 'MethodRef', so the route enforces bank 0 and
-- derives the ref. Negate workers never enter IntComplement
-- (wrong op).
intCmplLaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
intCmplLaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "intcomplement lane needs bank 0"
    else projectIntComplementPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the unary bank rule for the int-predicate-literal lane:
-- it takes a bankless 'MethodRef', so the route enforces bank 0 and
-- derives the ref. Two-formal predicate workers never enter
-- IntPredicateLiteral (wrong shape).
predLitLaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
predLitLaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "intpredicateliteral lane needs bank 0"
    else projectIntPredicateLiteralPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the unary bank rule for the int-to-int64 lane: it takes
-- a bankless 'MethodRef', so the route enforces bank 0 and derives
-- the ref. int64ToInt workers never enter IntToInt64 (wrong op/rep).
intTo64LaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
intTo64LaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "inttoint64 lane needs bank 0"
    else projectIntToInt64Plan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the unary bank rule for the word-predicate-literal
-- lane: it takes a bankless 'MethodRef', so the route enforces bank 0
-- and derives the ref. Two-formal Word order/equality workers never
-- enter WordPredicateLiteral (wrong shape).
wordPredLitLaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
wordPredLitLaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "wordpredicateliteral lane needs bank 0"
    else projectWordPredicateLiteralPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the unary bank rule for the word64-to-word lane: it
-- takes a bankless 'MethodRef', so the route enforces bank 0 and
-- derives the ref. wordToWord64 workers never enter Word64ToWord
-- (wrong op/rep).
word64ToWordLaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
word64ToWordLaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "word64toword lane needs bank 0"
    else projectWord64ToWordPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the unary bank rule for the word-to-word64 lane: it
-- takes a bankless 'MethodRef', so the route enforces bank 0 and
-- derives the ref. word64ToWord workers never enter WordToWord64
-- (wrong op/rep).
wordToWord64LaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
wordToWord64LaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "wordtoword64 lane needs bank 0"
    else projectWordToWord64Plan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the unary bank rule for the int-narrow lanes: each
-- takes a bankless 'MethodRef', so the route enforces bank 0 and
-- derives the ref. Other widths never enter (wrong op).
intNarrow8LaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
intNarrow8LaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "intnarrow8 lane needs bank 0"
    else projectNarrow8IntPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

intNarrow16LaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
intNarrow16LaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "intnarrow16 lane needs bank 0"
    else projectNarrow16IntPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

intNarrow32LaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
intNarrow32LaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "intnarrow32 lane needs bank 0"
    else projectNarrow32IntPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the unary bank rule for the word-narrow lanes: each
-- takes a bankless 'MethodRef', so the route enforces bank 0 and
-- derives the ref. Other widths never enter (wrong op).
wordNarrow8LaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
wordNarrow8LaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "wordnarrow8 lane needs bank 0"
    else projectNarrow8WordPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

wordNarrow16LaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
wordNarrow16LaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "wordnarrow16 lane needs bank 0"
    else projectNarrow16WordPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

wordNarrow32LaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
wordNarrow32LaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "wordnarrow32 lane needs bank 0"
    else projectNarrow32WordPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Typed per-worker lane classification for the plan-auto
-- consumer. Counts are over typed projector outcomes only;
-- diagnostic strings are logs, never control flow.
-- 'LaneLowerRefused' is exactly one projector admission whose
-- lowering refuses, distinct from multi-lane ambiguity.
data LaneVerdict
  = OutsideNativeIR
  | UniqueAdmitted Plan
  | AmbiguousLanes
  | LaneLowerRefused

classifyWorker :: WantedWorker -> MethodSpec -> String -> String -> JVal -> LaneVerdict
classifyWorker want method docHash srcHash doc =
  case (length (filter id admissions), routeWorker want method docHash srcHash doc) of
    (0, _) -> OutsideNativeIR
    (1, Right plan) -> UniqueAdmitted plan
    (1, Left _) -> LaneLowerRefused
    _ -> AmbiguousLanes
  where
    admissions =
      [ isRight (projectMvpWorker want method docHash srcHash doc)
      , isRight (projectEqualWorker want method docHash srcHash doc)
      , isRight (projectArithmeticPlan want method docHash srcHash doc)
      , isRight (projectPredicatePlan want method docHash srcHash doc)
      , isRight (projectChainPlan want method docHash srcHash doc)
      , isRight (projectChainThreePlan want method docHash srcHash doc)
      , isRight (projectOrderCasePlan want method docHash srcHash doc)
      , isRight (projectNeqCasePlan want method docHash srcHash doc)
      , isRight (negateLaneFor want method docHash srcHash doc)
      , isRight (projectWordPlan want method docHash srcHash doc)
      , isRight (complementLaneFor want method docHash srcHash doc)
      , isRight (literalLaneFor want method docHash srcHash doc)
      , isRight (castWordLaneFor want method docHash srcHash doc)
      , isRight (castIntLaneFor want method docHash srcHash doc)
      , isRight (projectWordBitPlan want method docHash srcHash doc)
      , isRight (bitLitLaneFor want method docHash srcHash doc)
      , isRight (projectIntBitPlan want method docHash srcHash doc)
      , isRight (intBitLitLaneFor want method docHash srcHash doc)
      , isRight (int64ToIntLaneFor want method docHash srcHash doc)
      , isRight (intShiftLitLaneFor want method docHash srcHash doc)
      , isRight (wordShiftLitLaneFor want method docHash srcHash doc)
      , isRight (projectWordEqualityPlan want method docHash srcHash doc)
      , isRight (projectWordOrderPlan want method docHash srcHash doc)
      , isRight (intArithLitLaneFor want method docHash srcHash doc)
      , isRight (intCmplLaneFor want method docHash srcHash doc)
      , isRight (predLitLaneFor want method docHash srcHash doc)
      , isRight (wordPredLitLaneFor want method docHash srcHash doc)
      , isRight (intTo64LaneFor want method docHash srcHash doc)
      , isRight (word64ToWordLaneFor want method docHash srcHash doc)
      , isRight (wordToWord64LaneFor want method docHash srcHash doc)
      , isRight (intNarrow8LaneFor want method docHash srcHash doc)
      , isRight (intNarrow16LaneFor want method docHash srcHash doc)
      , isRight (intNarrow32LaneFor want method docHash srcHash doc)
      , isRight (wordNarrow8LaneFor want method docHash srcHash doc)
      , isRight (wordNarrow16LaneFor want method docHash srcHash doc)
      , isRight (wordNarrow32LaneFor want method docHash srcHash doc)
      , isRight (projectChainWordPlan want method docHash srcHash doc)
      , isRight (projectInt64ArithmeticPlan want method docHash srcHash doc)
      , isRight (projectWord64ArithmeticPlan want method docHash srcHash doc)
      , isRight (projectWordOrderCasePlan want method docHash srcHash doc)
      , isRight (projectWord64BitPlan want method docHash srcHash doc)
      , isRight (projectInt64PredicatePlan want method docHash srcHash doc)
      , isRight (projectWord64PredicatePlan want method docHash srcHash doc)
      , isRight (projectInt64NegatePlan want method docHash srcHash doc)
      , isRight (projectWord64NotPlan want method docHash srcHash doc)
      , isRight (projectInt8ArithmeticPlan want method docHash srcHash doc)
      , isRight (projectWord8ArithmeticPlan want method docHash srcHash doc)
      , isRight (projectInt1632ArithmeticPlan want method docHash srcHash doc)
      , isRight (projectWord1632ArithmeticPlan want method docHash srcHash doc)
      , isRight (projectFloatAddPlan want method docHash srcHash doc)
      , isRight (projectDoubleAddPlan want method docHash srcHash doc)
      , isRight (projectWord8PredicatePlan want method docHash srcHash doc)
      , isRight (projectInt8PredicatePlan want method docHash srcHash doc)
      , isRight (projectWord1632PredicatePlan want method docHash srcHash doc)
      , isRight (projectInt1632PredicatePlan want method docHash srcHash doc)
      ]
