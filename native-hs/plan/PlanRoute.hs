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
-- * an actual direct @ltFloat#@/@leFloat#@/@eqFloat#@/@neFloat#@/
--   @geFloat#@/@gtFloat#@ or @<##@/@<=##@/@==##@/@/=##@/@>=##@/@>##@
--   worker with exactly two @Float#@/@Double#@ formal-vars and an @Int#@
--   result routes the admitted comparison spec through the emitter ONLY
--   into its own already-physical plan (the FpCompare lane; banks
--   exactly (0,1); the spec carries no provenance, so projection and
--   emission share the one original document). Other widths, invented
--   compare names, and literals never enter (wrong op);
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
module PlanRoute (routeWorker, LaneVerdict (..), LaneResult (..), classifyWorker, classifyWorkerDoc, classifyWorkerDocWithTargets, classifyFrameWorker, negateLaneFor, partitionOutcomes) where

import Data.List (intercalate)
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
import Jstg.Ast (AstDoc, AstIdent)
import Jstg.Json (JVal)
import PlanAdmission (MethodSpec (..), WantedWorker, projectMvpWorker)
import PlanLower (lowerEqualWorker, lowerMvpWorker)
import PlanModel (MethodRef (..), Plan, TargetBinding (..))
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
import DoubleMul (projectDoubleMulPlan)
import FloatMul (projectFloatMulPlan)
import DoubleDiv (projectDoubleDivPlan)
import FloatDiv (projectFloatDivPlan)
import FpConvert (projectDoubleConvertPlan, projectFloatConvertPlan)
import FpSqrt (projectDoubleSqrtPlan, projectFloatSqrtPlan)
import FpCompare (projectFpCompareSpec)
import FpCompareEmit (emitFpComparePlan)
import FpCompareCase (projectFpCompareCasePlan)
import FpNegate (projectFpNegatePlan)
import FpBitcast (projectFpBitcastPlan)
import FpAbs (projectFpAbsPlan)
import FpSubtract (projectFpSubtractPlan)
import WordByteSwap (projectWordByteSwapPlan)
import WordBitReverse (projectWordBitReversePlan)
import WordPopCount (projectWordPopCountPlan)
import WordCtz (projectWordCtzPlan)
import WordClz8 (projectWordClz8Plan)
import WordClz16 (projectWordClz16Plan)
import WordClz32 (projectWordClz32Plan)
import WordClz64 (projectWordClz64Plan)
import WordClz (projectWordClzPlan)
import WordBitReverseWide (projectWordBitReverseWidePlan)
import WordBitReverseNative (projectWordBitReverseNativePlan)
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
import Int64ArithmeticLiteral (projectInt64ArithmeticLiteralPlan)
import Int64Chain (projectChainInt64Plan)
import Int64EqualityCase (projectInt64EqualityCasePlan)
import Int64PredicateLiteral (projectInt64PredicateLiteralPlan)
import Int64Shift (projectInt64ShiftPlan)
import Int64ShiftLiteral (projectInt64ShiftLiteralPlan)
import Word64ArithmeticLiteral (projectWord64ArithmeticLiteralPlan)
import Word64BitLiteral (projectWord64BitLiteralPlan)
import Word64EqualityCase (projectWord64EqualityCasePlan)
import Word64PredicateLiteral (projectWord64PredicateLiteralPlan)
import Word64Shift (projectWord64ShiftPlan)
import Word64ShiftLiteral (projectWord64ShiftLiteralPlan)
import Int64Word64Cast (projectInt64ToWord64Plan, projectWord64ToInt64Plan)
import Int64OrderCase (projectInt64OrderCasePlan)
import Word64OrderCase (projectWord64OrderCasePlan)
import SizedWordCast (projectSizedWordCastPlan)
import SizedIntCast (projectSizedIntCastPlan)
import SizedWordComplement (projectSizedWordComplementPlan)
import SizedIntNegate (projectSizedIntNegatePlan)
import SizedWordBit (projectSizedWordBitPlan)
import SizedWordShift (projectSizedWordShiftPlan)
import SizedIntShift (projectSizedIntShiftPlan)
import WordCaseTree (projectWordCaseTreePlan)
import IntShift (projectDynShiftLIntPlan, projectDynShiftRAIntPlan, projectDynShiftRLIntPlan)
import WordShift (projectDynShiftLWordPlan, projectDynShiftRLWordPlan)
import IntCaseTree (projectIntCaseTreePlan)
import IntPrimitiveCase (projectIntPrimitiveCasePlan)
import WordPrimitiveCase (projectWordPrimitiveCasePlan)
import IntJoin (projectIntJoinPlan)
import WordJoin (projectWordJoinPlan)
import Int64CaseTree (projectInt64CaseTreePlan)
import Word64CaseTree (projectWord64CaseTreePlan)
import SizedIntCaseTree (projectSizedIntCaseTreePlan)
import IntBitCaseTree (projectIntBitCaseTreePlan)
import WordBitCaseTree (projectWordBitCaseTreePlan)
import Word64BitCaseTree (projectWord64BitCaseTreePlan)
import SizedWordCaseTree (projectSizedWordCaseTreePlan)
import SizedWordBitCaseTree (projectSizedWordBitCaseTreePlan)
import IntNonTailCallFrame (NonTailCallPlan, projectIntNonTailCallFrame)
import IntTailCall (projectIntTailCallPlan)
import CharPredicate (projectCharPredicatePlan)
import CharOrd (projectCharOrdPlan)
import SizedWordArithmeticLiteral (projectSizedWordArithmeticLiteralPlan)
import CharPredicateLiteral (projectCharPredicateLiteralPlan)
import SizedIntArithmeticLiteral (projectSizedIntArithmeticLiteral)
import CharChr (projectChrPlan)
import FloatAddLiteral (projectFloatAddLiteralPlan)
import DoubleAddLiteral (projectDoubleAddLiteralPlan)
import FloatMulLiteral (projectFloatMulLiteralPlan)
import DoubleMulLiteral (projectDoubleMulLiteralPlan)
import FloatDivLiteral (projectFloatDivLiteralPlan)
import DoubleDivLiteral (projectDoubleDivLiteralPlan)
import FloatSubLiteral (projectFloatSubLiteralPlan)
import DoubleSubLiteral (projectDoubleSubLiteralPlan)
import WordQuotRem (projectWordQuotRemPlan)
import IntQuotRem (projectIntQuotRemPlan)
import Int64QuotRem (projectInt64QuotRemPlan)
import Word64QuotRem (projectWord64QuotRemPlan)
import SizedIntQuotRem (projectSizedIntQuotRemPlan)
import SizedWordQuotRem (projectSizedWordQuotRemPlan)

-- | Route one worker document to exactly one lane's plan. Pure: every
-- refusal is a value, so malformed input can never escape as a
-- wrong-lane plan.
routeWorker :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
routeWorker want method docHash srcHash doc =
  case partitionOutcomes (laneOutcomes want method docHash srcHash doc) of
    ([], refused) -> Left ("no lane admitted (" ++ intercalate "; " [label ++ " refused: " ++ why | (label, why) <- refused] ++ ")")
    ([(_, lowered)], _) -> lowered
    _ -> Left "ambiguous: more than one lane admitted; refusing rather than guessing"

-- Note [B3 Route Single-Pass Partition]
-- Routing used to traverse the lane outcome list twice (one pass
-- for admissions, one for refusals). 'partitionOutcomes' folds the
-- list once, strictly, preserving diagnostic order and the exact
-- ambiguity verdicts (See Note [B3 Native Plan Core Perf] in
-- PlanModel).

-- | Single-pass strict partition of lane outcomes into admissions
-- and refusals, both in lane order.
partitionOutcomes :: [(String, LaneResult)] -> ([(String, Either String Plan)], [(String, String)])
partitionOutcomes = foldr step ([], [])
  where
    step (label, LaneAdmitted lowered) (admitted, refused) = ((label, lowered) : admitted, refused)
    step (label, LaneRefused why) (admitted, refused) = (admitted, (label, why) : refused)

-- | One named lane outcome. The label feeds the all-refusal diagnostic in
-- lane order. 'LaneAdmitted' carries the lowered plan, so an admission
-- whose lowering refuses still counts for ambiguity exactly as before.
data LaneResult = LaneRefused String | LaneAdmitted (Either String Plan)

-- | Apply a lane lowering after admission; refusals pass through unchanged.
admitWith :: (a -> Either String Plan) -> Either String a -> LaneResult
admitWith _ (Left why) = LaneRefused why
admitWith lower (Right spec) = LaneAdmitted (lower spec)

-- | All lane outcomes in diagnostic order. Append-only: new lanes join at
-- the end so existing diagnostic prefixes never shift.
laneOutcomes :: WantedWorker -> MethodSpec -> String -> String -> JVal -> [(String, LaneResult)]
laneOutcomes want method docHash srcHash doc =
  [ ("LT", admitWith lowerMvpWorker (projectMvpWorker want method docHash srcHash doc))
  , ("Eq", admitWith lowerEqualWorker (projectEqualWorker want method docHash srcHash doc))
  , ("Arithmetic", admitWith Right (projectArithmeticPlan want method docHash srcHash doc))
  , ("Predicate", admitWith Right (projectPredicatePlan want method docHash srcHash doc))
  , ("Chain", admitWith Right (projectChainPlan want method docHash srcHash doc))
  , ("ChainThree", admitWith Right (projectChainThreePlan want method docHash srcHash doc))
  , ("OrderCase", admitWith lowerMvpWorker (projectOrderCasePlan want method docHash srcHash doc))
  , ("NeqCase", admitWith lowerEqualWorker (projectNeqCasePlan want method docHash srcHash doc))
  , ("Negate", admitWith Right (negateLane))
  , ("Word", admitWith Right (projectWordPlan want method docHash srcHash doc))
  , ("Complement", admitWith Right (complementLane))
  , ("Literal", admitWith Right (literalLane))
  , ("Word2Int", admitWith Right (castWordLane))
  , ("Int2Word", admitWith Right (castIntLane))
  , ("Bit", admitWith Right (projectWordBitPlan want method docHash srcHash doc))
  , ("BitLiteral", admitWith Right (bitLitLane))
  , ("IntBit", admitWith Right (projectIntBitPlan want method docHash srcHash doc))
  , ("IntBitLiteral", admitWith Right (intBitLitLane))
  , ("Int64ToInt", admitWith Right (int64ToIntLane))
  , ("IntShiftLiteral", admitWith Right (intShiftLitLane))
  , ("WordShiftLiteral", admitWith Right (wordShiftLitLane))
  , ("WordEquality", admitWith Right (projectWordEqualityPlan want method docHash srcHash doc))
  , ("WordOrder", admitWith Right (projectWordOrderPlan want method docHash srcHash doc))
  , ("IntArithmeticLiteral", admitWith Right (intArithLitLane))
  , ("IntComplement", admitWith Right (intCmplLane))
  , ("IntPredicateLiteral", admitWith Right (predLitLane))
  , ("WordPredicateLiteral", admitWith Right (wordPredLitLane))
  , ("IntToInt64", admitWith Right (intTo64Lane))
  , ("Word64ToWord", admitWith Right (word64ToWordLane))
  , ("WordToWord64", admitWith Right (wordToWord64Lane))
  , ("IntNarrow8", admitWith Right (intNarrow8Lane))
  , ("IntNarrow16", admitWith Right (intNarrow16Lane))
  , ("IntNarrow32", admitWith Right (intNarrow32Lane))
  , ("WordNarrow8", admitWith Right (wordNarrow8Lane))
  , ("WordNarrow16", admitWith Right (wordNarrow16Lane))
  , ("WordNarrow32", admitWith Right (wordNarrow32Lane))
  , ("WordChain", admitWith Right (wordChainLane))
  , ("Int64Arithmetic", admitWith Right (int64ArithLane))
  , ("Word64Arithmetic", admitWith Right (word64ArithLane))
  , ("WordOrderCase", admitWith Right (wordOrderCaseLane))
  , ("Word64Bit", admitWith Right (word64BitLane))
  , ("Int64Predicate", admitWith Right (int64PredLane))
  , ("Word64Predicate", admitWith Right (word64PredLane))
  , ("Int64Negate", admitWith Right (int64NegLane))
  , ("Word64Not", admitWith Right (word64NotLane))
  , ("Int8Arithmetic", admitWith Right (int8ArithLane))
  , ("Word8Arithmetic", admitWith Right (word8ArithLane))
  , ("Int1632Arithmetic", admitWith Right (int1632ArithLane))
  , ("Word1632Arithmetic", admitWith Right (word1632ArithLane))
  , ("FloatAdd", admitWith Right (floatAddLane))
  , ("DoubleAdd", admitWith Right (doubleAddLane))
  , ("FloatMul", admitWith Right (floatMulLane))
  , ("DoubleMul", admitWith Right (doubleMulLane))
  , ("FloatDiv", admitWith Right (floatDivLane))
  , ("DoubleDiv", admitWith Right (doubleDivLane))
  , ("FpCompare", fpCompareLane)
  , ("Word8Predicate", admitWith Right (word8PredLane))
  , ("Int8Predicate", admitWith Right (int8PredLane))
  , ("Word1632Predicate", admitWith Right (word1632PredLane))
  , ("Int1632Predicate", admitWith Right (int1632PredLane))
  , ("Int64ArithmeticLiteral", admitWith Right (int64ArithLitLane))
  , ("Int64Chain", admitWith Right (int64ChainLane))
  , ("Int64EqualityCase", admitWith Right (int64EqualityCaseLane))
  , ("Int64PredicateLiteral", admitWith Right (int64PredLitLane))
  , ("Int64Shift", admitWith Right (int64ShiftLane))
  , ("Int64ShiftLiteral", admitWith Right (int64ShiftLitLane))
  , ("Word64ArithmeticLiteral", admitWith Right (word64ArithLitLane))
  , ("Word64BitLiteral", admitWith Right (word64BitLitLane))
  , ("Word64EqualityCase", admitWith Right (word64EqualityCaseLane))
  , ("Word64PredicateLiteral", admitWith Right (word64PredLitLane))
  , ("Word64Shift", admitWith Right (word64ShiftLane))
  , ("Word64ShiftLiteral", admitWith Right (word64ShiftLitLane))
  , ("Int64ToWord64", admitWith Right (int64ToWord64Lane))
  , ("Word64ToInt64", admitWith Right (word64ToInt64Lane))
  , ("Int64OrderCase", admitWith Right (int64OrderCaseLane))
  , ("Word64OrderCase", admitWith Right (word64OrderCaseLane))
  , ("SizedWordCast", admitWith Right (sizedWordCastLane))
  , ("SizedIntCast", admitWith Right (sizedIntCastLane))
  , ("SizedWordComplement", admitWith Right (sizedWordCmplLane))
  , ("SizedWordShift", admitWith Right (sizedWordShiftLane))
  , ("SizedIntShift", admitWith Right (sizedIntShiftLane))
  , ("DynShiftLInt", admitWith Right (dynShiftLIntLane))
  , ("DynShiftRAInt", admitWith Right (dynShiftRAIntLane))
  , ("DynShiftRLInt", admitWith Right (dynShiftRLIntLane))
  , ("DynShiftLWord", admitWith Right (dynShiftLWordLane))
  , ("DynShiftRLWord", admitWith Right (dynShiftRLWordLane))
  , ("SizedIntNegate", admitWith Right (sizedIntNegateLane))
  , ("SizedWordBit", admitWith Right (sizedWordBitLane))
  , ("CharPredicate", admitWith Right (projectCharPredicatePlan want method docHash srcHash doc))
  , ("CharOrd", admitWith Right (charOrdLane))
  , ("SizedWordArithmeticLiteral", admitWith Right (projectSizedWordArithmeticLiteralPlan want method docHash srcHash doc))
  , ("CharPredicateLiteral", admitWith Right (projectCharPredicateLiteralPlan want method docHash srcHash doc))
  , ("SizedIntArithmeticLiteral", admitWith Right (projectSizedIntArithmeticLiteral want method docHash srcHash doc))
  , ("CharChr", admitWith Right (projectChrPlan want method docHash srcHash doc))
  , ("FloatAddLiteral", admitWith Right (projectFloatAddLiteralPlan want method docHash srcHash doc))
  , ("DoubleAddLiteral", admitWith Right (projectDoubleAddLiteralPlan want method docHash srcHash doc))
  , ("FloatMulLiteral", admitWith Right (projectFloatMulLiteralPlan want method docHash srcHash doc))
  , ("DoubleMulLiteral", admitWith Right (projectDoubleMulLiteralPlan want method docHash srcHash doc))
  , ("FloatDivLiteral", admitWith Right (projectFloatDivLiteralPlan want method docHash srcHash doc))
  , ("DoubleDivLiteral", admitWith Right (projectDoubleDivLiteralPlan want method docHash srcHash doc))
  , ("FloatSubLiteral", admitWith Right (projectFloatSubLiteralPlan want method docHash srcHash doc))
  , ("DoubleSubLiteral", admitWith Right (projectDoubleSubLiteralPlan want method docHash srcHash doc))]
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
    floatMulLane = projectFloatMulPlan want method docHash srcHash doc
    doubleMulLane = projectDoubleMulPlan want method docHash srcHash doc
    floatDivLane = projectFloatDivPlan want method docHash srcHash doc
    doubleDivLane = projectDoubleDivPlan want method docHash srcHash doc
    fpCompareLane = admitWith (emitFpComparePlan want method docHash srcHash)
      (projectFpCompareSpec want method docHash srcHash doc)
    word8PredLane = projectWord8PredicatePlan want method docHash srcHash doc
    int8PredLane = projectInt8PredicatePlan want method docHash srcHash doc
    word1632PredLane = projectWord1632PredicatePlan want method docHash srcHash doc
    int1632PredLane = projectInt1632PredicatePlan want method docHash srcHash doc
    int64ArithLitLane = int64ArithLitLaneFor want method docHash srcHash doc
    int64ChainLane = projectChainInt64Plan want method docHash srcHash doc
    int64EqualityCaseLane = projectInt64EqualityCasePlan want method docHash srcHash doc
    int64PredLitLane = int64PredLitLaneFor want method docHash srcHash doc
    int64ShiftLane = projectInt64ShiftPlan want method docHash srcHash doc
    int64ShiftLitLane = int64ShiftLitLaneFor want method docHash srcHash doc
    word64ArithLitLane = word64ArithLitLaneFor want method docHash srcHash doc
    word64BitLitLane = word64BitLitLaneFor want method docHash srcHash doc
    word64EqualityCaseLane = projectWord64EqualityCasePlan want method docHash srcHash doc
    word64PredLitLane = word64PredLitLaneFor want method docHash srcHash doc
    word64ShiftLane = projectWord64ShiftPlan want method docHash srcHash doc
    word64ShiftLitLane = word64ShiftLitLaneFor want method docHash srcHash doc
    int64ToWord64Lane = int64ToWord64LaneFor want method docHash srcHash doc
    word64ToInt64Lane = word64ToInt64LaneFor want method docHash srcHash doc
    int64OrderCaseLane = projectInt64OrderCasePlan want method docHash srcHash doc
    word64OrderCaseLane = projectWord64OrderCasePlan want method docHash srcHash doc
    sizedWordCastLane = sizedWordCastLaneFor want method docHash srcHash doc
    sizedIntCastLane = sizedIntCastLaneFor want method docHash srcHash doc
    sizedWordCmplLane = projectSizedWordComplementPlan want method docHash srcHash doc
    sizedWordShiftLane = projectSizedWordShiftPlan want method docHash srcHash doc
    sizedIntShiftLane = projectSizedIntShiftPlan want method docHash srcHash doc
    sizedIntNegateLane = projectSizedIntNegatePlan want method docHash srcHash doc
    sizedWordBitLane = projectSizedWordBitPlan want method docHash srcHash doc
    charOrdLane = charOrdLaneFor want method docHash srcHash doc
    dynShiftLIntLane = dynShiftLaneFor projectDynShiftLIntPlan want method docHash srcHash doc
    dynShiftRAIntLane = dynShiftLaneFor projectDynShiftRAIntPlan want method docHash srcHash doc
    dynShiftRLIntLane = dynShiftLaneFor projectDynShiftRLIntPlan want method docHash srcHash doc
    dynShiftLWordLane = dynShiftLaneFor projectDynShiftLWordPlan want method docHash srcHash doc
    dynShiftRLWordLane = dynShiftLaneFor projectDynShiftRLWordPlan want method docHash srcHash doc

-- | The unary lane takes a bankless 'MethodRef': one fixed bank
-- admits no remap, so the route enforces bank 0 here and derives
-- the ref. Bank Y is vestigial under the single production
-- caller, which always supplies banks 0 and 1.
negateLaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
negateLaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "negate lane needs bank 0"
    else projectNegatePlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the unary bank rule: the Char ord lane takes a bankless
-- 'MethodRef', so the route enforces bank 0 here and derives the ref.
charOrdLaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
charOrdLaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "char ord lane needs bank 0"
    else projectCharOrdPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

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

-- | Mirror of the unary bank rule for the int64-arithmetic-literal lane:
-- two-formal Int64 arithmetic workers never enter Int64ArithmeticLiteral.
int64ArithLitLaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
int64ArithLitLaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "int64arithmeticliteral lane needs bank 0"
    else projectInt64ArithmeticLiteralPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the unary bank rule for the int64-predicate-literal lane:
-- two-formal Int64 predicate workers never enter Int64PredicateLiteral.
int64PredLitLaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
int64PredLitLaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "int64predicateliteral lane needs bank 0"
    else projectInt64PredicateLiteralPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the unary bank rule for the int64-shift-literal lane:
-- two-operand-var Int64 shift workers never enter Int64ShiftLiteral.
int64ShiftLitLaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
int64ShiftLitLaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "int64shiftliteral lane needs bank 0"
    else projectInt64ShiftLiteralPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the unary bank rule for the word64-arithmetic-literal lane:
-- two-formal Word64 arithmetic workers never enter Word64ArithmeticLiteral.
word64ArithLitLaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
word64ArithLitLaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "word64arithmeticliteral lane needs bank 0"
    else projectWord64ArithmeticLiteralPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the unary bank rule for the word64-bit-literal lane:
-- two-formal Word64 bit workers never enter Word64BitLiteral.
word64BitLitLaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
word64BitLitLaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "word64bitliteral lane needs bank 0"
    else projectWord64BitLiteralPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the unary bank rule for the word64-predicate-literal lane:
-- two-formal Word64 predicate workers never enter Word64PredicateLiteral.
word64PredLitLaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
word64PredLitLaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "word64predicateliteral lane needs bank 0"
    else projectWord64PredicateLiteralPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the unary bank rule for the word64-shift-literal lane:
-- two-operand-var Word64 shift workers never enter Word64ShiftLiteral.
word64ShiftLitLaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
word64ShiftLitLaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "word64shiftliteral lane needs bank 0"
    else projectWord64ShiftLiteralPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the unary bank rule for the int64-to-word64 lane.
int64ToWord64LaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
int64ToWord64LaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "int64toword64 lane needs bank 0"
    else projectInt64ToWord64Plan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the unary bank rule for the word64-to-int64 lane.
word64ToInt64LaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
word64ToInt64LaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "word64toint64 lane needs bank 0"
    else projectWord64ToInt64Plan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the unary bank rule for the sized-word-cast lane.
sizedWordCastLaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
sizedWordCastLaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "sizedwordcast lane needs bank 0"
    else projectSizedWordCastPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Mirror of the unary bank rule for the sized-int-cast lane.
sizedIntCastLaneFor :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
sizedIntCastLaneFor want method docHash srcHash doc =
  if msBankX method /= 0
    then Left "sizedintcast lane needs bank 0"
    else projectSizedIntCastPlan want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

-- | Fixed (0,1) bank rule for the dynamic machine-shift lanes: value
-- w[0], count w[1]. The MethodRef projector API carries no bank
-- mapping, so the lane proves both banks before conversion.
dynShiftLaneFor :: (WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan) -> WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
dynShiftLaneFor project want method docHash srcHash doc =
  if msBankX method /= 0 || msBankY method /= 1
    then Left "dynshift lane needs banks (0,1)"
    else project want (MethodRef (msOwner method) (msName method)) docHash srcHash doc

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
    outcomes = laneOutcomes want method docHash srcHash doc
    admissions = [isAdmitted outcome | outcome <- outcomes]
    isAdmitted (_, LaneAdmitted _) = True
    isAdmitted _ = False

-- | Additive typed classifier: the Int, Word, Int64, Word64,
-- sized-Int, Int-bit, Word-bit, Word64-bit, sized-Word and sized-Word-bit
-- case-tree projectors, unary primitive Int/Word cases, direct unary FP negation,
-- raw FP bitcasts, the captured Int/Word local joins, the Float/Double
-- conversions, the Word16 leading-zero normalization, the
-- Float/Double square roots and the Float#/Double# comparison-case
-- projector, run over the already-decoded 'AstDoc'
-- while every legacy lane classifies the raw document value. A single
-- typed admission with no other admission selects; two typed
-- admissions, or one typed admission alongside any legacy admission,
-- is ambiguous; joint typed refusal defers to the legacy verdict.
-- When every projector except Int refuses, the entry reduces exactly
-- to the prior Int-only combination. Decoder failure never reaches
-- this entry (the caller refuses first); there is no fallback.
classifyWorkerDoc :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> JVal -> LaneVerdict
classifyWorkerDoc want method docHash srcHash ast doc =
  case (typedAdmissions, classifyWorker want method docHash srcHash doc) of
    ([plan], OutsideNativeIR) -> UniqueAdmitted plan
    ([], legacy) -> legacy
    _ -> AmbiguousLanes
  where
    typedAdmissions = [plan | Right plan <- typedOutcomes]
    typedOutcomes =
      [ projectIntCaseTreePlan want method docHash srcHash ast
      , projectIntPrimitiveCasePlan want method docHash srcHash ast
      , projectWordPrimitiveCasePlan want method docHash srcHash ast
      , projectWordCaseTreePlan want method docHash srcHash ast
      , projectInt64CaseTreePlan want method docHash srcHash ast
      , projectWord64CaseTreePlan want method docHash srcHash ast
      , projectSizedIntCaseTreePlan want method docHash srcHash ast
      , projectIntBitCaseTreePlan want method docHash srcHash ast
      , projectWordBitCaseTreePlan want method docHash srcHash ast
      , projectWord64BitCaseTreePlan want method docHash srcHash ast
      , projectSizedWordCaseTreePlan want method docHash srcHash ast
      , projectSizedWordBitCaseTreePlan want method docHash srcHash ast
      , projectFpNegatePlan want method docHash srcHash ast
      , projectFpBitcastPlan want method docHash srcHash ast
      , projectFpAbsPlan want method docHash srcHash ast
      , projectFpSubtractPlan want method docHash srcHash ast
      , projectWordByteSwapPlan want method docHash srcHash ast
      , projectWordBitReversePlan want method docHash srcHash ast
      , projectWordPopCountPlan want method docHash srcHash ast
      , projectWordCtzPlan want method docHash srcHash ast
      , projectWordClz8Plan want method docHash srcHash ast
      , projectWordClz16Plan want method docHash srcHash ast
      , projectWordClz32Plan want method docHash srcHash ast
      , projectWordClz64Plan want method docHash srcHash ast
      , projectWordClzPlan want method docHash srcHash ast
      , projectWordBitReverseWidePlan want method docHash srcHash ast
      , projectWordBitReverseNativePlan want method docHash srcHash ast
      , projectIntJoinPlan want method docHash srcHash ast
      , projectWordJoinPlan want method docHash srcHash ast
      , projectFloatConvertPlan want method docHash srcHash ast
      , projectDoubleConvertPlan want method docHash srcHash ast
      , projectFloatSqrtPlan want method docHash srcHash ast
      , projectDoubleSqrtPlan want method docHash srcHash ast
      , projectFpCompareCasePlan want method docHash srcHash ast
      , projectWordQuotRemPlan want method docHash srcHash ast
      , projectIntQuotRemPlan want method docHash srcHash ast
      , projectInt64QuotRemPlan want method docHash srcHash ast
      , projectWord64QuotRemPlan want method docHash srcHash ast
      , projectSizedIntQuotRemPlan want method docHash srcHash ast
      , projectSizedWordQuotRemPlan want method docHash srcHash ast
      ]
  -- NOTE: the scrutinee above replaces the original two-projector tuple
  -- match. Arm-for-arm equivalence on the old inputs: two typed admissions
  -- were and remain AmbiguousLanes; exactly one typed admission with a
  -- silent legacy (OutsideNativeIR) was and remains UniqueAdmitted; one
  -- typed admission against an admitted legacy was and remains
  -- AmbiguousLanes; no typed admission defers to the legacy verdict.

-- | Additive typed tail-call classifier (accepted ADR 0029 amendment):
-- the tail projector runs over the already-decoded 'AstDoc' with the
-- acyclic 'AstIdent' target callback, while the legacy-plus-case-tree
-- entry classifies as before. A typed tail admission with no other
-- admission selects; alongside any other admission it is ambiguous; a
-- typed refusal defers to the existing verdict. Decoder failure never
-- reaches this entry (the caller refuses first); there is no fallback.
classifyWorkerDocWithTargets :: WantedWorker -> MethodSpec -> String -> String -> (AstIdent -> Either String TargetBinding) -> AstDoc -> JVal -> LaneVerdict
classifyWorkerDocWithTargets want method docHash srcHash resolve ast doc =
  case (projectIntTailCallPlan want method docHash srcHash resolve ast, classifyWorkerDoc want method docHash srcHash ast doc) of
    (Right plan, OutsideNativeIR) -> UniqueAdmitted plan
    (Right _, _) -> AmbiguousLanes
    (Left _, legacy) -> legacy

-- | Additive v1.11 frame path: run the frozen single-word non-tail
-- frame projector over the already-decoded 'AstDoc' with the acyclic
-- 'AstIdent' target callback. Success carries the admitted pair (the
-- entry plus the symbolic resume body, sharing worker, method,
-- hashes and the v1.11 admission); any projector refusal propagates
-- with the v1.11 seam named. This path returns the pair itself, never
-- a 'LaneVerdict': the legacy and typed verdicts above stay
-- untouched, so the plan-auto frame decision keeps keying on the
-- silent lane, and no RTS ABI changes here.
classifyFrameWorker :: WantedWorker -> MethodSpec -> String -> String -> (AstIdent -> Either String TargetBinding) -> AstDoc -> Either String NonTailCallPlan
classifyFrameWorker want method docHash srcHash resolve ast =
  projectIntNonTailCallFrame want method docHash srcHash resolve ast
