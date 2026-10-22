-- SPDX-License-Identifier: Apache-2.0
-- | Focused lane-pairing regression for 'PlanRoute'
-- (LT/Eq/Arithmetic/Predicate/Chain/ChainThree/OrderCase/NeqCase/Negate/Word/Complement/Literal/Word2Int/Int2Word/WordBit/WordBitLiteral/IntBit/IntBitLiteral/Int64ToInt/IntShiftLiteral/WordShiftLiteral/WordEquality/WordOrder/IntArithmeticLiteral/IntComplement/IntPredicateLiteral/IntToInt64/WordPredicateLiteral/Word64ToWord/WordToWord64/IntNarrow8/IntNarrow16/IntNarrow32/WordNarrow8/WordNarrow16/WordNarrow32/WordChain/Int64Arithmetic/Word64Arithmetic/WordOrderCase/Word64Bit/Int64Predicate/Word64Predicate/Int64Negate/Word64Not/Int8Arithmetic/Word8Arithmetic/Int1632Arithmetic/Word1632Arithmetic/FloatAdd/DoubleAdd/Word8Predicate/Int8Predicate/Word1632Predicate/Int1632Predicate).
--
-- Run from @native-hs/plan-model@ (fixtures resolve relatively):
--
-- > ghc --make PlanRouteCheck.hs -o /tmp/planroutecheck -i. -i../jstg-reader -i../jstg-lowerer -i../worker-encoder -i../plan-equality -i../plan-int-arithmetic -i../plan-int-predicate -i../plan-int-chain -i../plan-int-chain-three -i../plan-int-negate -i../plan-word -i../plan-word-complement -i../plan-word-literal -i../plan-word-cast -i../plan-word-bit -i../plan-word-bit-literal -i../plan-int-bit -i../plan-int-bit-literal -i../plan-int64-to-int -i../plan-int-shift-literal -i../plan-word-shift-literal -i../plan-word-equality -i../plan-word-order -i../plan-int-arithmetic-literal -i../plan-int-complement -i../plan-int-predicate-literal -i../plan-int-to-int64 -i../plan-word-predicate-literal
-- > /tmp/planroutecheck
--
-- What this proves, using the committed Eq synthetic fixture plus a
-- single-operator text swap (@==#@ to @<#@; the alt shapes are
-- identical in both projectors):
--
-- * the LT projector refuses the actual @==#@ document (Eq-on-LT
--   refusal: the LT lane can never admit an equality worker);
-- * the Eq projector admits it, and 'routeWorker' lowers it to a plan
--   containing @ifeq@ and no @iflt@;
-- * the Eq projector refuses the swapped @<#@ document (LT-on-Eq
--   refusal);
-- * the LT projector admits the swapped document, and 'routeWorker'
--   lowers it to a plan containing @iflt@ and no @ifeq@ (so a
--   swapped-lane plan is never silently rewritten);
-- * an unknown comparison operator refuses on both lanes (malformed
--   Eq never falls back anywhere);
-- * the Arithmetic projector admits a direct @-#@ worker document
--   while LT and Eq refuse it (and vice versa for the @==#@\/@<#@
--   documents), and 'routeWorker' lowers it to a physical plan
--   containing @sub@ and no branch;
-- * a triple refusal names the Arithmetic lane alongside LT and Eq;
-- * the Predicate projector admits a direct @==#@ worker document
--   while LT, Eq, and Arithmetic refuse it (and it refuses the @==#@
--   and @<#@ case documents and the direct @-#@ document), and
--   'routeWorker' lowers it to a plan holding compare-branch and no
--   arithmetic op; a quad refusal names the Predicate lane;
-- * the Chain projector admits one strict single-DEFAULT chain document
--   while all four other lanes refuse it (and it refuses the case and
--   direct-op documents), and 'routeWorker' lowers it to a plan
--   holding the mul-sub chain and no branch; a quint refusal names
--   the Chain lane;
-- * the Negate projector admits one strict direct @negateInt#@
--   document while all five other lanes refuse it (and it refuses the
--   case and direct-op documents), the route additionally refuses on
--   nonzero bank, and 'routeWorker' lowers it to a plan holding sub
--   and no branch; a sext refusal names the Negate lane.
-- * the Word projector admits one strict direct @plusWord#@ document
--   while the int lanes refuse it (and it refuses the int case and
--   direct-op documents), and 'routeWorker' lowers it to a plan
--   holding ladd and no branch; the ten-lane refusal names the Word
--   lane.
-- * the Complement projector admits one strict direct @not#@ document
--   while all ten other lanes refuse it (and it refuses the int and
--   word case and direct-op documents), the route additionally refuses
--   on nonzero bank, and 'routeWorker' lowers it to a plan holding
--   exactly two subs and no branch; the eleven-lane refusal names the
--   Complement lane.
-- * the Literal projector admits one strict direct @minusWord#@ document
--   with one formal-var and one literal operand while all eleven other
--   lanes refuse it (and it refuses the int and word case, var-only,
--   and direct-op documents), the route additionally refuses on
--   nonzero bank, and 'routeWorker' lowers it to a plan holding sub
--   and ldc with no branch; the twelve-lane refusal names the Literal
--   lane.
-- * the Word2Int projector admits one strict direct @word2Int#@ document
--   while all thirteen other lanes refuse it (and it refuses the int
--   and word case and direct-op documents, including the reverse cast),
--   the route additionally refuses on nonzero bank, and 'routeWorker'
--   lowers it to a traffic-only plan with no arithmetic and no branch;
--   the fourteen-lane refusal names both cast lanes.
-- * the Int2Word projector admits one strict direct @int2Word#@ document
--   with the mirror image of the Word2Int legs.
-- * the WordBit projector admits one strict direct @and#@ document with
--   exactly two ordered distinct @Word#@ formals while all fourteen
--   other lanes refuse it (and it refuses the int and word case and
--   direct-op documents, including the bit-literal document), and
--   'routeWorker' lowers it to a plan holding land and no branch; the
--   fifteen-lane refusal names the WordBit lane.
-- * the WordBitLiteral projector admits one strict direct @and#@ document
--   with one formal-var and one literal operand while all fifteen other
--   lanes refuse it (and it refuses the int and word case, two-formal,
--   and direct-op documents), the route additionally refuses on nonzero
--   bank, and 'routeWorker' lowers it to a plan holding land and ldc
--   with no branch; the sixteen-lane refusal names the BitLiteral lane.
-- * the IntBit projector admits one strict direct @andI#@ document with
--   exactly two ordered distinct @Int#@ formals while all nineteen
--   other lanes refuse it (and it refuses the int-literal, cast, and
--   shift documents, including the direct @+#@ document), and
--   'routeWorker' lowers it to a plan holding land and no branch; the
--   twenty-lane refusal names the IntBit lane.
-- * the IntBitLiteral projector admits one strict direct @andI#@ document
--   with one formal-var and one literal operand while all nineteen
--   other lanes refuse it (and it refuses the int case, two-formal,
--   cast, shift, and direct-op documents), the route additionally
--   refuses on nonzero bank, and 'routeWorker' lowers it to a plan
--   holding land and ldc with no branch; the twenty-lane refusal names
--   the IntBitLiteral lane.
-- * the Int64ToInt projector admits one strict direct @int64ToInt#@
--   document with one @Int64#@ formal while all nineteen other lanes
--   refuse it (and it refuses the word-cast, int-bit, and shift
--   documents), the route additionally refuses on nonzero bank, and
--   'routeWorker' lowers it to a traffic-only plan with no arithmetic
--   and no branch; the twenty-lane refusal names the Int64ToInt lane.
-- * the IntShiftLiteral projector admits one strict direct
--   @uncheckedIShiftL#@ document with one formal-var and one 0..63
--   count literal while all nineteen other lanes refuse it (and it
--   refuses the int case, two-formal, cast, and direct-op documents),
--   the route additionally refuses on nonzero bank, and 'routeWorker'
--   lowers it to a plan holding lshl and @ldc_int 3@ with no branch;
--   the twenty-lane refusal names the IntShiftLiteral lane.
-- * the WordShiftLiteral projector admits one strict direct
--   @uncheckedShiftL#@ document with one formal-var and one 0..63
--   count literal while all twenty other lanes refuse it (and it
--   refuses the word case, two-formal, cast, and direct-op documents),
--   the route additionally refuses on nonzero bank, and 'routeWorker'
--   lowers it to a plan holding lshl and @ldc_int 3@ with no branch;
--   the twenty-one-lane refusal names the WordShiftLiteral lane.
--   (Lane-21 legs below are UNRUN in this shell: added source-only
--   under the Demo-heavy window for the Root batch; no count is
--   claimed from them.)
-- * the WordEquality projector admits one strict direct @eqWord#@
--   document with exactly two ordered distinct @Word#@ formals while
--   all twenty-two other lanes refuse it (and it refuses the int
--   equality, word order, word arithmetic, and direct-op documents),
--   the route additionally refuses on off-pair banks, and
--   'routeWorker' lowers it to a plan holding lcmp and ifeq with no
--   other branch; the twenty-two-lane refusal names the WordEquality
--   lane. (Lane-22 legs below are likewise UNRUN source-only.)
-- * the WordOrder projector admits one strict direct @ltWord#@
--   document with exactly two ordered distinct @Word#@ formals while
--   all twenty-two other lanes refuse it (and it refuses the int
--   order, word equality, word arithmetic, and direct-op documents),
--   the route additionally refuses on off-pair banks, and
--   'routeWorker' lowers it to a plan holding lcmp and iflt with no
--   other branch; the twenty-three-lane refusal names the WordOrder
--   lane. (Lane-23 legs below are likewise UNRUN source-only.)
-- * the IntArithmeticLiteral projector admits one strict direct @+#@
--   document with one formal-var and one literal while all twenty-three
--   other lanes refuse it (and it refuses the two-formal arithmetic,
--   int-bit-literal, and direct-op documents), the route additionally
--   refuses on nonzero bank, and 'routeWorker' lowers it to a plan
--   holding OLAdd and @OLdcLong 3@ with no branch; the twenty-four-lane
--   refusal names the IntArithmeticLiteral lane. (Lane-24 legs below
--   are likewise UNRUN source-only.)
-- * the IntComplement projector admits one strict direct @notI#@
--   document with one formal-var while all twenty-four other lanes
--   refuse it (and it refuses the negate, two-formal arithmetic, and
--   direct-op documents), the route additionally refuses on nonzero
--   bank, and 'routeWorker' lowers it to a plan holding two @OLSub@
--   with @OLdcLong 0@/@OLdcLong 1@ and no branch; the twenty-five-lane
--   refusal names the IntComplement lane. (Lane-25 legs below are
--   likewise UNRUN source-only.)
-- * the IntPredicateLiteral projector admits one strict direct @<#@
--   document with one formal-var and one literal while all twenty-five
--   other lanes refuse it (and it refuses the two-formal predicate,
--   int-bit-literal, and direct-op documents), the route additionally
--   refuses on nonzero bank, and 'routeWorker' lowers it to a plan
--   holding OLCmp with @OLdcLong 1@ and a less-than branch; the
--   twenty-six-lane refusal names the IntPredicateLiteral lane.
--   (Lane-26 legs below are likewise UNRUN source-only.)
-- * the WordPredicateLiteral projector admits one strict direct
--   @geWord#@ document with one formal-var and one literal while all
--   twenty-seven other lanes refuse it (and it refuses the two-formal
--   Word order/equality, int-bit-literal, and direct-op documents),
--   the route additionally refuses on nonzero bank, and 'routeWorker'
--   lowers it to a plan holding OLCmp with @OLdcLong 1@ and a biased
--   greater-or-equal branch; the twenty-eight-lane refusal names the
--   WordPredicateLiteral lane. (Lane-27 legs below are likewise UNRUN
--   source-only.)
-- * the IntToInt64 projector admits one strict direct @intToInt64#@
--   document with one @Int#@ formal-var while all twenty-six other
--   lanes refuse it (and it refuses the inverse cast, two-formal, and
--   direct-op documents), the route additionally refuses on nonzero
--   bank, and 'routeWorker' lowers it to a plan with no arithmetic
--   and no branch; the twenty-seven-lane refusal names the IntToInt64
--   lane. (Lane-28 legs below are likewise UNRUN source-only.)
-- * the Word64ToWord projector admits one strict direct
--   @word64ToWord#@ document with one @Word64#@ formal-var while all
--   twenty-nine other lanes refuse it (and it refuses the inverse
--   cast and direct-op documents), the route additionally refuses on
--   nonzero bank, and 'routeWorker' lowers it to a plan with no
--   arithmetic and no branch; the thirty-lane refusal names the
--   Word64ToWord lane. (Legs below are UNRUN source-only.)
-- * the WordToWord64 projector admits one strict direct
--   @wordToWord64#@ document with one @Word#@ formal-var while all
--   twenty-nine other lanes refuse it (and it refuses the inverse
--   cast and direct-op documents), the route additionally refuses on
--   nonzero bank, and 'routeWorker' lowers it to a plan with no
--   arithmetic and no branch; the thirty-lane refusal names the
--   WordToWord64 lane. (Legs below are UNRUN source-only.)
--
-- * the IntNarrow8/16/32 projectors each admit one strict direct
--   narrow worker document with one @Int#@ formal-var while the other
--   widths refuse it, the route additionally refuses on nonzero bank,
--   and 'routeWorker' lowers each to a plan holding @lshl@ with no
--   branch; the thirty-six-lane refusal names the lane. (Legs below
--   are UNRUN source-only.)
-- * the WordNarrow8/16/32 projectors each admit one strict direct
--   narrow worker document with one @Word#@ formal-var while the
--   other widths refuse it, the route additionally refuses on nonzero
--   bank, and 'routeWorker' lowers each to a plan holding @lshl@ with
--   no branch; the thirty-six-lane refusal names the lane. (Legs below
--   are UNRUN source-only.)

-- * the nine 64-bit/chain/order families each admit exactly their own
--   strict direct worker document (WordChain arithmetic chain;
--   Int64Arithmetic/Word64Arithmetic direct binary ops; WordOrderCase
--   unsigned comparison case; Word64Bit v1.1 bitwise ops;
--   Int64Predicate signed and Word64Predicate unsigned comparisons with
--   @Int#@ result; Int64Negate; Word64Not v1.1 complement) while the
--   other widths/reps refuse it, the route additionally refuses on
--   nonzero bank, and 'routeWorker' lowers each to its own
--   already-physical plan; the fifty-five-lane refusal names the lane.
--   (Legs below are UNRUN source-only.)
--
-- The swap legs guard their own single-occurrence assumption: if the
-- fixture ever gains another @==#@, setup fails loudly asking for an
-- update instead of testing a half-swapped document. Exit non-zero on
-- any unexpected verdict.
--
-- Status: integrator focused run GREEN for the twenty-lane state
-- (pinned GHC 9.14 @-Wall -Werror@ strict build of all 28
-- route-closure modules plus full execution, scratch @/tmp@ only,
-- no shared @.build@ writes); the lane-21 legs below are added
-- UNRUN for the Root batch, and the leased qualification batch is
-- still owed to a Root strict window.
module Main where

import Data.List (isInfixOf, isPrefixOf)
import EqualProject (projectEqualWorker)
import IntArithmetic (projectArithmeticPlan)
import IntArithmeticLiteral (projectIntArithmeticLiteralPlan)
import IntChain (projectChainPlan)
import IntChainThree (projectChainThreePlan)
import IntComplement (projectIntComplementPlan)
import IntNegate (projectNegatePlan)
import IntOrderCase (projectOrderCasePlan, projectNeqCasePlan)
import IntPredicate (projectPredicatePlan)
import IntPredicateLiteral (projectIntPredicateLiteralPlan)
import Jstg.Ast
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..), projectMvpWorker)
import PlanModel (Admission (..), MethodRef (..), Op (..), Plan (..), planGateV16, planGateV113, validatePlan)
import PlanRoute (LaneVerdict (..), classifyWorker, classifyWorkerDoc, classifyWorkerDocWithTargets, routeWorker)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Int64ToInt (projectInt64ToIntPlan)
import IntToInt64 (projectIntToInt64Plan)
import IntBit (projectIntBitPlan)
import IntBitLiteral (projectIntBitLiteralPlan)
import IntShiftLiteral (projectIntShiftLiteralPlan)
import WordBit (projectWordBitPlan)
import WordBitLiteral (projectWordBitLiteralPlan)
import WordCast (projectInt2WordPlan, projectWord2IntPlan)
import WordEquality (projectWordEqualityPlan)
import WordOrder (projectWordOrderPlan)
import WordPredicateLiteral (projectWordPredicateLiteralPlan)
import WordShiftLiteral (projectWordShiftLiteralPlan)
import WordComplement (projectWordComplementPlan)
import WordLiteral (projectWordLiteralPlan)
import WordProject (projectWordPlan)
import Word64Cast (projectWord64ToWordPlan, projectWordToWord64Plan)
import IntNarrow (projectNarrow8IntPlan, projectNarrow16IntPlan, projectNarrow32IntPlan)
import WordNarrow (projectNarrow8WordPlan, projectNarrow16WordPlan, projectNarrow32WordPlan)
import WordChain (projectChainWordPlan)
import Int64Arithmetic (projectInt64ArithmeticPlan)
import Word64Arithmetic (projectWord64ArithmeticPlan)
import WordOrderCase (projectWordOrderCasePlan)
import Word64Bit (projectWord64BitPlan)
import Int64Predicate (projectInt64PredicatePlan)
import Word64Predicate (projectWord64PredicatePlan)
import Int64Negate (projectInt64NegatePlan)
import Word64Not (projectWord64NotPlan)
import DoubleAdd (projectDoubleAddPlan)
import FloatAdd (projectFloatAddPlan)
import FpCompare (projectFpCompareSpec)
import Int1632Arithmetic (projectInt1632ArithmeticPlan)
import Int8Arithmetic (projectInt8ArithmeticPlan)
import Word1632Arithmetic (projectWord1632ArithmeticPlan)
import Word1632Predicate (projectWord1632PredicatePlan)
import Int1632Predicate (projectInt1632PredicatePlan)
import Int8Predicate (projectInt8PredicatePlan)
import Word8Arithmetic (projectWord8ArithmeticPlan)
import Word8Predicate (projectWord8PredicatePlan)

-- | Bankless ref for the unary lane (route enforces bank 0).
toRef :: MethodSpec -> MethodRef
toRef spec = MethodRef (msOwner spec) (msName spec)

-- | The committed Eq synthetic worker identity.
wantEq :: WantedWorker
wantEq = WantedWorker "main" "Main" "$wequalWorker" "v"

-- | Carried method binding (production bank shape; op routing does not
-- depend on it).
methodEq :: MethodSpec
methodEq = MethodSpec "hs/main/Equal" "b0" 0 1

-- | Strict negate worker identity (mirrors the IntNegateCheck rawNegate shape).
wantNeg :: WantedWorker
wantNeg = WantedWorker "main" "Main" "rawNegate" "v"

-- | Carried method binding: bank 0 fixed by the unary lane (route
-- enforces, projector takes a bankless ref).
methodNeg :: MethodSpec
methodNeg = MethodSpec "hs/main/Main" "b7" 0 1

negGlobal :: JVal
negGlobal = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawNegate"), ("ns", JStr "v"), ("unit", JStr "main")]

-- | Minimal direct negateInt# worker document: one formal, direct op
-- body. Not a frontend export.
docNeg :: JVal
docNeg =
  let only = arithLocal "x"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", negGlobal), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [arithArg only]), ("body", JObj
            [("args", JArr [arithVar only]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "negateInt#")])
            ,("result_reps", JArr [JStr "int"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Strict chain worker identity (mirrors the IntChainCheck rawChain shape).
wantChain :: WantedWorker
wantChain = WantedWorker "main" "Main" "rawChain" "v"

-- | Carried method binding (production bank shape; op routing does not
-- depend on it).
methodChain :: MethodSpec
methodChain = MethodSpec "hs/main/Main" "b9" 0 1

chainGlobal :: JVal
chainGlobal = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawChain"), ("ns", JStr "v"), ("unit", JStr "main")]

chainBinary :: String -> [JVal] -> JVal
chainBinary name operands = JObj [("e", JStr "op"), ("args", JArr operands),
  ("op", JObj [("k", JStr "primop"), ("name", JStr name)]),
  ("result_reps", JArr [JStr "int"])]

chainSat :: JVal
chainSat = JObj
  [("entity", JStr "binding"), ("name", JStr "$wplanWorker_sat"), ("ns", JStr "v"), ("ord", JNum "1")]

-- | Minimal strict chain document: scrutinee @*#@ over a formal and a
-- literal, fresh case binder, single DEFAULT alternative with a @-#@
-- tail over the case binder and a formal. Not a frontend export.
docChain :: JVal
docChain =
  let first = arithLocal "x"
      second = arithLocal "y"
      sat = chainSat
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", chainGlobal), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [arithArg first, arithArg second]), ("body", JObj
            [("e", JStr "case"), ("scrut", chainBinary "*#" [arithVar first, chainLit "3"]),
             ("binder", arithArg sat),
             ("alt_type", JObj [("t", JStr "prim"), ("rep", JStr "int")]),
             ("alts", JArr [JObj [("con", JObj [("c", JStr "default")]), ("binders", JArr []),
               ("rhs", chainBinary "-#" [arithVar sat, arithVar second])]])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]
  where
    chainLit digits = JObj [("lit", JObj
      [("l", JStr "number"), ("type", JStr "int"), ("value", JStr digits)])]

-- | Direct ==# worker identity (mirrors the IntPredicateCheck shape).
wantPred :: WantedWorker
wantPred = WantedWorker "main" "Main" "rawEq" "v"

-- | Carried method binding (production bank shape; op routing does not
-- depend on it).
methodPred :: MethodSpec
methodPred = MethodSpec "hs/main/Main" "b8" 0 1

predGlobal :: JVal
predGlobal = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawEq"), ("ns", JStr "v"), ("unit", JStr "main")]

-- | Minimal direct ==# worker document: the binder/closure/op/operand
-- shapes the Predicate projector admits. Not a frontend export.
docPred :: JVal
docPred =
  let first = arithLocal "x"
      second = arithLocal "y"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", predGlobal), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [arithArg first, arithArg second]), ("body", JObj
            [("args", JArr [arithVar first, arithVar second]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "==#")])
            ,("result_reps", JArr [JStr "int"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct -# worker identity (mirrors the IntArithmeticCheck rawSub shape).
wantArith :: WantedWorker
wantArith = WantedWorker "main" "Main" "rawSub" "v"

-- | Carried method binding (production bank shape; op routing does not
-- depend on it).
methodArith :: MethodSpec
methodArith = MethodSpec "hs/main/Main" "b7" 0 1

arithLocal :: String -> JVal
arithLocal name = JObj
  [("entity", JStr "binding"), ("name", JStr name), ("ns", JStr "v"), ("ord", JNum "0")]

arithGlobal :: JVal
arithGlobal = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawSub"), ("ns", JStr "v"), ("unit", JStr "main")]

arithVar :: JVal -> JVal
arithVar ident = JObj [("var", ident)]

arithArg :: JVal -> JVal
arithArg ident = JObj [("id", ident), ("reps", JArr [JStr "int"])]

-- | Minimal direct -# worker document: the binder/closure/op/operand
-- shapes the Arithmetic projector admits. Not a frontend export.
docArith :: JVal
docArith =
  let first = arithLocal "x"
      second = arithLocal "y"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", arithGlobal), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [arithArg first, arithArg second]), ("body", JObj
            [("args", JArr [arithVar first, arithVar second]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "-#")])
            ,("result_reps", JArr [JStr "int"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct plusWord# worker identity (mirrors the WordProjectCheck rawAddW shape).
wantWord :: WantedWorker
wantWord = WantedWorker "main" "Main" "rawAddW" "v"

-- | Carried method binding (production bank shape; op routing does not
-- depend on it).
methodWord :: MethodSpec
methodWord = MethodSpec "hs/main/Main" "b7" 0 1

wordLocal :: String -> JVal
wordLocal name = JObj
  [("entity", JStr "binding"), ("name", JStr name), ("ns", JStr "v"), ("ord", JNum "0")]

wordGlobal :: JVal
wordGlobal = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawAddW"), ("ns", JStr "v"), ("unit", JStr "main")]

wordVar :: JVal -> JVal
wordVar ident = JObj [("var", ident)]

wordArg :: JVal -> JVal
wordArg ident = JObj [("id", ident), ("reps", JArr [JStr "word"])]

word64Local :: String -> JVal
word64Local name = JObj
  [("entity", JStr "binding"), ("name", JStr name), ("ns", JStr "v"), ("ord", JNum "0")]

word64Global :: String -> JVal
word64Global worker = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr worker), ("ns", JStr "v"), ("unit", JStr "main")]

word64Var :: JVal -> JVal
word64Var ident = JObj [("var", ident)]

word64Arg :: String -> JVal -> JVal
word64Arg rep ident = JObj [("id", ident), ("reps", JArr [JStr rep])]

-- | The same raw quot/rem document feeds both ingress paths; no sentinel.
wordQuotRemRoute :: String -> Op -> Bool -> Bool
wordQuotRemRoute primitive operation reversed =
  let first = wordLocal "x"
      second = JObj [("entity", JStr "binding"), ("name", JStr "y"),
        ("ns", JStr "v"), ("ord", JNum "1")]
      operands = if reversed then [wordVar second, wordVar first]
        else [wordVar first, wordVar second]
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", wordGlobal), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [wordArg first, wordArg second])
          ,("body", JObj [("args", JArr operands), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr primitive)])
            ,("result_reps", JArr [JStr "word"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "word"]), ("update", JStr "reentrant")])]
      raw = JObj [("version", JStr "2.2-draft"), ("format", JStr "jstg")
        ,("interface", JObj [("hash", JStr (replicate 32 '0')), ("imports", JArr [])])
        ,("opt", JStr "-O1"), ("opt_flags", JArr []), ("requires", JArr [])
        ,("producer", JObj [("frontend", JStr "synthetic route check; NOT capture"), ("ghc", JStr "9.14")])
        ,("profile", JObj [("jstg_abi", JStr "jstg-2.2-draft"), ("machine_model", JStr "jvm64")
          ,("profile_id", JStr "stable-ghc-9.14"), ("source_profile", JStr "stable-ghc-9.14"), ("word_bits", JNum "64")])
        ,("module", JObj [("name", JStr "Main"), ("unit", JStr "main")])
        ,("bindings", JArr [JObj [("kind", JStr "bind"), ("rec", JBool False), ("binds", JArr [entry])]])
        ,("constructors", JArr []), ("tycons", JArr []), ("externals", JArr [])]
      bankA = if reversed then 1 else 0
      bankB = if reversed then 0 else 1
      expectedCode = [OLabel "entry" [0,1], OALoad 1, OGetField, OLdcInt bankA, OLALoad, OLStore 2
        ,OALoad 1, OGetField, OLdcInt bankB, OLALoad, OLStore 4
        ,OLLoad 2, OLLoad 4, operation, OLStore 6
        ,OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]
      accepted verdict = case verdict of
        UniqueAdmitted plan -> aGate (pAdmission plan) == planGateV113
          && pCode plan == expectedCode && validatePlan plan == Right ()
        _ -> False
      outside verdict = case verdict of OutsideNativeIR -> True; _ -> False
      unusedResolver _ = error "quot/rem must not resolve a tail target"
      badBanks = methodWord {msBankY = 2}
  in case readAstDoc raw of
    Left _ -> False
    Right ast -> accepted (classifyWorkerDoc wantWord methodWord docHashA docHashB ast raw)
      && accepted (classifyWorkerDocWithTargets wantWord methodWord docHashA docHashB unusedResolver ast raw)
      && outside (classifyWorker wantWord methodWord docHashA docHashB raw)
      && outside (classifyWorkerDoc wantWord badBanks docHashA docHashB ast raw)
      && outside (classifyWorkerDocWithTargets wantWord badBanks docHashA docHashB unusedResolver ast raw)

-- | Minimal direct plusWord# worker document: the binder/closure/op/operand
-- shapes the Word projector admits. Not a frontend export.
docWord :: JVal
docWord =
  let first = wordLocal "x"
      second = wordLocal "y"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", wordGlobal), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [wordArg first, wordArg second]), ("body", JObj
            [("args", JArr [wordVar first, wordVar second]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "plusWord#")])
            ,("result_reps", JArr [JStr "word"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "word"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct not# worker identity (mirrors the WordComplementCheck rawComplement shape).
wantCmpl :: WantedWorker
wantCmpl = WantedWorker "main" "Main" "rawComplement" "v"

-- | Carried method binding: bank 0 fixed by the unary lane (route
-- enforces, projector takes a bankless ref).
methodCmpl :: MethodSpec
methodCmpl = MethodSpec "hs/main/Main" "b6" 0 1

cmplLocal :: String -> JVal
cmplLocal name = JObj
  [("entity", JStr "binding"), ("name", JStr name), ("ns", JStr "v"), ("ord", JNum "0")]

cmplGlobal :: JVal
cmplGlobal = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawComplement"), ("ns", JStr "v"), ("unit", JStr "main")]

cmplVar :: JVal -> JVal
cmplVar ident = JObj [("var", ident)]

cmplArg :: JVal -> JVal
cmplArg ident = JObj [("id", ident), ("reps", JArr [JStr "word"])]

-- | Minimal direct not# worker document: the binder/closure/op/operand
-- shapes the Complement projector admits. Not a frontend export.
docCmpl :: JVal
docCmpl =
  let only = cmplLocal "x"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", cmplGlobal), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [cmplArg only]), ("body", JObj
            [("args", JArr [cmplVar only]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "not#")])
            ,("result_reps", JArr [JStr "word"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "word"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct minusWord#-with-literal worker identity (mirrors the
-- WordLiteralCheck rawLitSub shape: one formal, var plus literal).
wantLit :: WantedWorker
wantLit = WantedWorker "main" "Main" "rawLitSub" "v"

-- | Carried method binding: bank 0 fixed by the unary lane (route
-- enforces, projector takes a bankless ref).
methodLit :: MethodSpec
methodLit = MethodSpec "hs/main/Main" "b5" 0 1

litLocal :: String -> JVal
litLocal name = JObj
  [("entity", JStr "binding"), ("name", JStr name), ("ns", JStr "v"), ("ord", JNum "0")]

litGlobal :: JVal
litGlobal = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawLitSub"), ("ns", JStr "v"), ("unit", JStr "main")]

litVar :: JVal -> JVal
litVar ident = JObj [("var", ident)]

litLit :: String -> JVal
litLit digits = JObj [("lit", JObj
  [("l", JStr "number"), ("type", JStr "word"), ("value", JStr digits)])]

litArg :: JVal -> JVal
litArg ident = JObj [("id", ident), ("reps", JArr [JStr "word"])]

-- | Minimal direct minusWord# worker document with one formal-var and
-- one literal operand: the shapes the Literal projector admits. Not a
-- frontend export.
docLit :: JVal
docLit =
  let only = litLocal "x"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", litGlobal), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [litArg only]), ("body", JObj
            [("args", JArr [litVar only, litLit "1"]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "minusWord#")])
            ,("result_reps", JArr [JStr "word"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "word"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct word2Int# worker identity (mirrors the WordCastCheck rawWord2Int shape).
wantW2I :: WantedWorker
wantW2I = WantedWorker "main" "Main" "rawWord2Int" "v"

-- | Direct int2Word# worker identity (mirrors the WordCastCheck rawInt2Word shape).
wantI2W :: WantedWorker
wantI2W = WantedWorker "main" "Main" "rawInt2Word" "v"

-- | Carried method bindings: bank 0 fixed by the unary lanes (route
-- enforces, projectors take bankless refs).
methodW2I, methodI2W :: MethodSpec
methodW2I = MethodSpec "hs/main/Main" "b4" 0 1
methodI2W = MethodSpec "hs/main/Main" "b3" 0 1

castLocal :: String -> JVal
castLocal name = JObj
  [("entity", JStr "binding"), ("name", JStr name), ("ns", JStr "v"), ("ord", JNum "0")]

castGlobal :: String -> JVal
castGlobal name = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr name), ("ns", JStr "v"), ("unit", JStr "main")]

castVar :: JVal -> JVal
castVar ident = JObj [("var", ident)]

castArg :: String -> JVal -> JVal
castArg rep ident = JObj [("id", ident), ("reps", JArr [JStr rep])]

-- | Minimal direct cast worker documents: the binder/closure/op/operand
-- shapes the cast projectors admit. Not frontend exports.
castDoc :: String -> String -> String -> String -> JVal
castDoc worker fromRep opName toRep =
  let only = castLocal "x"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", castGlobal worker), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [castArg fromRep only]), ("body", JObj
            [("args", JArr [castVar only]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr opName)])
            ,("result_reps", JArr [JStr toRep])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr toRep]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

docW2I, docI2W :: JVal
docW2I = castDoc "rawWord2Int" "word" "word2Int#" "int"
docI2W = castDoc "rawInt2Word" "int" "int2Word#" "word"

-- | Direct and# worker identity (mirrors the WordBitCheck rawAndW shape).
wantBit :: WantedWorker
wantBit = WantedWorker "main" "Main" "rawAndW" "v"

-- | Carried method binding (production bank shape; op routing does not
-- depend on it).
methodBit :: MethodSpec
methodBit = MethodSpec "hs/main/Main" "b2" 0 1

bitLocal :: String -> JVal
bitLocal name = JObj
  [("entity", JStr "binding"), ("name", JStr name), ("ns", JStr "v"), ("ord", JNum "0")]

bitGlobal :: JVal
bitGlobal = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawAndW"), ("ns", JStr "v"), ("unit", JStr "main")]

bitVar :: JVal -> JVal
bitVar ident = JObj [("var", ident)]

bitArg :: JVal -> JVal
bitArg ident = JObj [("id", ident), ("reps", JArr [JStr "word"])]

-- | Minimal direct and# worker document: the binder/closure/op/operand
-- shapes the WordBit projector admits. Not a frontend export.
docBit :: JVal
docBit =
  let first = bitLocal "x"
      second = bitLocal "y"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", bitGlobal), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [bitArg first, bitArg second]), ("body", JObj
            [("args", JArr [bitVar first, bitVar second]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "and#")])
            ,("result_reps", JArr [JStr "word"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "word"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct and#-with-literal worker identity (mirrors the
-- WordBitLiteralCheck rawAndLitW shape).
wantBitLit :: WantedWorker
wantBitLit = WantedWorker "main" "Main" "rawAndLitW" "v"

-- | Carried method binding: bank 0 fixed by the unary lane (route
-- enforces, projector takes a bankless ref).
methodBitLit :: MethodSpec
methodBitLit = MethodSpec "hs/main/Main" "b1" 0 1

bitLitLocal :: String -> JVal
bitLitLocal name = JObj
  [("entity", JStr "binding"), ("name", JStr name), ("ns", JStr "v"), ("ord", JNum "0")]

bitLitGlobal :: JVal
bitLitGlobal = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawAndLitW"), ("ns", JStr "v"), ("unit", JStr "main")]

bitLitVar :: JVal -> JVal
bitLitVar ident = JObj [("var", ident)]

bitLitLit :: String -> JVal
bitLitLit digits = JObj [("lit", JObj
  [("l", JStr "number"), ("type", JStr "word"), ("value", JStr digits)])]

bitLitArg :: JVal -> JVal
bitLitArg ident = JObj [("id", ident), ("reps", JArr [JStr "word"])]

-- | Minimal direct and# worker document with one formal-var and one
-- literal operand: the shapes the WordBitLiteral projector admits. Not
-- a frontend export.
docBitLit :: JVal
docBitLit =
  let only = bitLitLocal "x"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", bitLitGlobal), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [bitLitArg only]), ("body", JObj
            [("args", JArr [bitLitVar only, bitLitLit "3"]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "and#")])
            ,("result_reps", JArr [JStr "word"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "word"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct andI# worker identity (mirrors the IntBitCheck rawAndI shape).
wantIntBit :: WantedWorker
wantIntBit = WantedWorker "main" "Main" "rawAndI" "v"

-- | Carried method binding (production bank shape; op routing does not
-- depend on it).
methodIntBit :: MethodSpec
methodIntBit = MethodSpec "hs/main/Main" "b10" 0 1

-- | Direct andI#-with-literal worker identity (mirrors the
-- IntBitLiteralCheck rawAndLitI shape).
wantIntBitLit :: WantedWorker
wantIntBitLit = WantedWorker "main" "Main" "rawAndLitI" "v"

-- | Carried method binding: bank 0 fixed by the unary lane (route
-- enforces, projector takes a bankless ref).
methodIntBitLit :: MethodSpec
methodIntBitLit = MethodSpec "hs/main/Main" "b11" 0 1

-- | Direct int64ToInt# worker identity (mirrors the Int64ToIntCheck
-- rawInt64ToInt shape).
wantInt64 :: WantedWorker
wantInt64 = WantedWorker "main" "Main" "rawInt64ToInt" "v"

-- | Carried method binding: bank 0 fixed by the unary lane (route
-- enforces, projector takes a bankless ref).
methodInt64 :: MethodSpec
methodInt64 = MethodSpec "hs/main/Main" "b12" 0 1

-- | Direct uncheckedIShiftL# worker identity (mirrors the
-- IntShiftLiteralCheck rawShiftL3 shape).
wantIntShift :: WantedWorker
wantIntShift = WantedWorker "main" "Main" "rawShiftL3" "v"

-- | Carried method binding: bank 0 fixed by the unary lane (route
-- enforces, projector takes a bankless ref).
methodIntShift :: MethodSpec
methodIntShift = MethodSpec "hs/main/Main" "b13" 0 1

intLocal :: String -> JVal
intLocal name = JObj
  [("entity", JStr "binding"), ("name", JStr name), ("ns", JStr "v"), ("ord", JNum "0")]

intGlobal :: String -> JVal
intGlobal worker = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr worker), ("ns", JStr "v"), ("unit", JStr "main")]

intVar :: JVal -> JVal
intVar ident = JObj [("var", ident)]

intArg :: String -> JVal -> JVal
intArg rep ident = JObj [("id", ident), ("reps", JArr [JStr rep])]

intLit :: JVal
intLit = JObj [("lit", JObj
  [("l", JStr "number"), ("type", JStr "int"), ("value", JStr "3")])]

-- | Minimal direct andI# worker document: the binder/closure/op/operand
-- shapes the IntBit projector admits. Not a frontend export.
docIntBit :: JVal
docIntBit =
  let first = intLocal "x"
      second = intLocal "y"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", intGlobal "rawAndI"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [intArg "int" first, intArg "int" second]), ("body", JObj
            [("args", JArr [intVar first, intVar second]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "andI#")])
            ,("result_reps", JArr [JStr "int"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Minimal direct andI# worker document with one formal-var and one
-- literal operand: the shapes the IntBitLiteral projector admits. Not
-- a frontend export.
docIntBitLit :: JVal
docIntBitLit =
  let only = intLocal "x"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", intGlobal "rawAndLitI"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [intArg "int" only]), ("body", JObj
            [("args", JArr [intVar only, intLit]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "andI#")])
            ,("result_reps", JArr [JStr "int"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Minimal direct int64ToInt# worker document: the binder/closure/op
-- shapes the Int64ToInt projector admits. Not a frontend export.
docInt64 :: JVal
docInt64 =
  let only = intLocal "x"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", intGlobal "rawInt64ToInt"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [intArg "int64" only]), ("body", JObj
            [("args", JArr [intVar only]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "int64ToInt#")])
            ,("result_reps", JArr [JStr "int"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Minimal direct uncheckedIShiftL# worker document with one
-- formal-var and one 0..63 count literal: the shapes the
-- IntShiftLiteral projector admits. Not a frontend export.
docIntShift :: JVal
docIntShift =
  let only = intLocal "x"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", intGlobal "rawShiftL3"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [intArg "int" only]), ("body", JObj
            [("args", JArr [intVar only, intLit]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "uncheckedIShiftL#")])
            ,("result_reps", JArr [JStr "int"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct uncheckedShiftL# worker identity (mirrors the
-- WordShiftLiteralCheck rawWordShiftL3 shape).
wantWordShift :: WantedWorker
wantWordShift = WantedWorker "main" "Main" "rawWordShiftL3" "v"

-- | Carried method binding: bank 0 fixed by the unary lane (route
-- enforces, projector takes a bankless ref).
methodWordShift :: MethodSpec
methodWordShift = MethodSpec "hs/main/Main" "b14" 0 1

wordShiftGlobal :: JVal
wordShiftGlobal = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawWordShiftL3"), ("ns", JStr "v"), ("unit", JStr "main")]

-- | Minimal direct uncheckedShiftL# worker document with one
-- formal-var and one 0..63 count literal: the shapes the
-- WordShiftLiteral projector admits. Not a frontend export.
docWordShift :: JVal
docWordShift =
  let only = wordLocal "x"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", wordShiftGlobal), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [wordArg only]), ("body", JObj
            [("args", JArr [wordVar only, intLit]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "uncheckedShiftL#")])
            ,("result_reps", JArr [JStr "word"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "word"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct eqWord# worker identity (mirrors the WordEqualityCheck rawEqW shape).
wantWordEq :: WantedWorker
wantWordEq = WantedWorker "main" "Main" "rawEqW" "v"

-- | Carried method binding (production bank shape; op routing does not
-- depend on it).
methodWordEq :: MethodSpec
methodWordEq = MethodSpec "hs/main/Main" "b15" 0 1

-- | Direct ltWord# worker identity (mirrors the WordOrderCheck rawLtW shape).
wantWordOrd :: WantedWorker
wantWordOrd = WantedWorker "main" "Main" "rawLtW" "v"

-- | Carried method binding (production bank shape; op routing does not
-- depend on it).
methodWordOrd :: MethodSpec
methodWordOrd = MethodSpec "hs/main/Main" "b16" 0 1

wordEqGlobal :: JVal
wordEqGlobal = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawEqW"), ("ns", JStr "v"), ("unit", JStr "main")]

wordOrdGlobal :: JVal
wordOrdGlobal = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawLtW"), ("ns", JStr "v"), ("unit", JStr "main")]

-- | Minimal direct eqWord# worker document: the binder/closure/op/operand
-- shapes the WordEquality projector admits. Not a frontend export.
docWordEq :: JVal
docWordEq =
  let first = wordLocal "x"
      second = wordLocal "y"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", wordEqGlobal), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [wordArg first, wordArg second]), ("body", JObj
            [("args", JArr [wordVar first, wordVar second]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "eqWord#")])
            ,("result_reps", JArr [JStr "int"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Minimal direct ltWord# worker document: the binder/closure/op/operand
-- shapes the WordOrder projector admits. Not a frontend export.
docWordOrd :: JVal
docWordOrd =
  let first = wordLocal "x"
      second = wordLocal "y"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", wordOrdGlobal), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [wordArg first, wordArg second]), ("body", JObj
            [("args", JArr [wordVar first, wordVar second]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "ltWord#")])
            ,("result_reps", JArr [JStr "int"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct +# worker identity (mirrors the
-- IntArithmeticLiteralCheck rawLitAddI shape).
wantArithLit :: WantedWorker
wantArithLit = WantedWorker "main" "Main" "rawLitAddI" "v"

-- | Carried method binding: bank 0 fixed by the unary lane (route
-- enforces, projector takes a bankless ref).
methodArithLit :: MethodSpec
methodArithLit = MethodSpec "hs/main/Main" "b17" 0 1

-- | Minimal direct +# worker document with one formal-var and one
-- literal: the shapes the IntArithmeticLiteral projector admits. Not
-- a frontend export.
docArithLit :: JVal
docArithLit =
  let only = intLocal "x"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", intGlobal "rawLitAddI"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [intArg "int" only]), ("body", JObj
            [("args", JArr [intVar only, intLit]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "+#")])
            ,("result_reps", JArr [JStr "int"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct notI# worker identity (mirrors the
-- IntComplementCheck rawComplementI shape).
wantIntCmpl :: WantedWorker
wantIntCmpl = WantedWorker "main" "Main" "rawComplementI" "v"

-- | Carried method binding: bank 0 fixed by the unary lane (route
-- enforces, projector takes a bankless ref).
methodIntCmpl :: MethodSpec
methodIntCmpl = MethodSpec "hs/main/Main" "b18" 0 1

-- | Minimal direct notI# worker document with one formal-var: the
-- shapes the IntComplement projector admits. Not a frontend export.
docIntCmpl :: JVal
docIntCmpl =
  let only = intLocal "x"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", intGlobal "rawComplementI"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [intArg "int" only]), ("body", JObj
            [("args", JArr [intVar only]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "notI#")])
            ,("result_reps", JArr [JStr "int"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct <# worker identity (mirrors the
-- IntPredicateLiteralCheck rawLtLitI shape).
wantPredLit :: WantedWorker
wantPredLit = WantedWorker "main" "Main" "rawLtLitI" "v"

-- | Carried method binding: bank 0 fixed by the unary lane (route
-- enforces, projector takes a bankless ref).
methodPredLit :: MethodSpec
methodPredLit = MethodSpec "hs/main/Main" "b19" 0 1

-- | Minimal direct <# worker document with one formal-var and one
-- literal: the shapes the IntPredicateLiteral projector admits. Not
-- a frontend export.
docPredLit :: JVal
docPredLit =
  let only = intLocal "x"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", intGlobal "rawLtLitI"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [intArg "int" only]), ("body", JObj
            [("args", JArr [intVar only, intLit]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "<#")])
            ,("result_reps", JArr [JStr "int"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct intToInt64# worker identity (mirrors the
-- IntToInt64Check rawIntToInt64 shape).
wantIntTo64 :: WantedWorker
wantIntTo64 = WantedWorker "main" "Main" "rawIntToInt64" "v"

-- | Carried method binding: bank 0 fixed by the unary lane (route
-- enforces, projector takes a bankless ref).
methodIntTo64 :: MethodSpec
methodIntTo64 = MethodSpec "hs/main/Main" "b20" 0 1

-- | Minimal direct intToInt64# worker document with one @Int#@
-- formal-var: the shapes the IntToInt64 projector admits. Not a
-- frontend export.
docIntTo64 :: JVal
docIntTo64 =
  let only = intLocal "x"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", intGlobal "rawIntToInt64"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [intArg "int" only]), ("body", JObj
            [("args", JArr [intVar only]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "intToInt64#")])
            ,("result_reps", JArr [JStr "int64"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "int64"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct geWord# worker identity (mirrors the
-- WordPredicateLiteralCheck rawGeLitW fixture shape).
wantWordPredLit :: WantedWorker
wantWordPredLit = WantedWorker "main" "Main" "rawGeLitW" "v"

-- | Carried method binding: bank 0 fixed by the unary lane (route
-- enforces, projector takes a bankless ref).
methodWordPredLit :: MethodSpec
methodWordPredLit = MethodSpec "hs/main/Main" "b21" 0 1

wordPredLitGlobal :: String -> JVal
wordPredLitGlobal name = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr name), ("ns", JStr "v"), ("unit", JStr "main")]

wordLit :: JVal
wordLit = JObj [("lit", JObj
  [("l", JStr "number"), ("type", JStr "word"), ("value", JStr "1")])]

-- | Minimal direct geWord# worker document with one formal-var and
-- one literal: the shapes the WordPredicateLiteral projector
-- admits. Not a frontend export.
docWordPredLit :: JVal
docWordPredLit =
  let only = wordLocal "x"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", wordPredLitGlobal "rawGeLitW"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [wordArg only]), ("body", JObj
            [("args", JArr [wordVar only, wordLit]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "geWord#")])
            ,("result_reps", JArr [JStr "int"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct word64ToWord# worker identity (mirrors the
-- Word64CastCheck rawWord64ToWord shape).
wantWord64ToWord :: WantedWorker
wantWord64ToWord = WantedWorker "main" "Main" "rawWord64ToWord" "v"

-- | Direct wordToWord64# worker identity (mirrors the
-- Word64CastCheck rawWordToWord64 shape).
wantWordToWord64 :: WantedWorker
wantWordToWord64 = WantedWorker "main" "Main" "rawWordToWord64" "v"

-- | Carried method bindings: bank 0 fixed by the unary lanes (route
-- enforces, projectors take a bankless ref).
methodWord64ToWord :: MethodSpec
methodWord64ToWord = MethodSpec "hs/main/Main" "b22" 0 1

methodWordToWord64 :: MethodSpec
methodWordToWord64 = MethodSpec "hs/main/Main" "b23" 0 1

-- | Minimal direct word64ToWord# worker document with one @Word64#@
-- formal-var: the shapes the Word64ToWord projector admits. Not a
-- frontend export.
docWord64ToWord :: JVal
docWord64ToWord =
  let only = word64Local "x"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", word64Global "rawWord64ToWord"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [word64Arg "word64" only]), ("body", JObj
            [("args", JArr [word64Var only]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "word64ToWord#")])
            ,("result_reps", JArr [JStr "word"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "word"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Minimal direct wordToWord64# worker document with one @Word#@
-- formal-var: the shapes the WordToWord64 projector admits. Not a
-- frontend export.
docWordToWord64 :: JVal
docWordToWord64 =
  let only = wordLocal "x"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", word64Global "rawWordToWord64"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [wordArg only]), ("body", JObj
            [("args", JArr [wordVar only]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "wordToWord64#")])
            ,("result_reps", JArr [JStr "word64"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "word64"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct narrow worker identities (mirror the IntNarrowCheck
-- rawNarrow8/16/32Int and WordNarrowCheck rawNarrow8/16/32Word
-- shapes).
wantNarrow8Int :: WantedWorker
wantNarrow8Int = WantedWorker "main" "Main" "rawNarrow8Int" "v"

wantNarrow16Int :: WantedWorker
wantNarrow16Int = WantedWorker "main" "Main" "rawNarrow16Int" "v"

wantNarrow32Int :: WantedWorker
wantNarrow32Int = WantedWorker "main" "Main" "rawNarrow32Int" "v"

wantNarrow8Word :: WantedWorker
wantNarrow8Word = WantedWorker "main" "Main" "rawNarrow8Word" "v"

wantNarrow16Word :: WantedWorker
wantNarrow16Word = WantedWorker "main" "Main" "rawNarrow16Word" "v"

wantNarrow32Word :: WantedWorker
wantNarrow32Word = WantedWorker "main" "Main" "rawNarrow32Word" "v"

-- | Carried method bindings: bank 0 fixed by the unary lanes (route
-- enforces, projectors take a bankless ref).
methodNarrow8Int :: MethodSpec
methodNarrow8Int = MethodSpec "hs/main/Main" "b24" 0 1

methodNarrow16Int :: MethodSpec
methodNarrow16Int = MethodSpec "hs/main/Main" "b25" 0 1

methodNarrow32Int :: MethodSpec
methodNarrow32Int = MethodSpec "hs/main/Main" "b26" 0 1

methodNarrow8Word :: MethodSpec
methodNarrow8Word = MethodSpec "hs/main/Main" "b27" 0 1

methodNarrow16Word :: MethodSpec
methodNarrow16Word = MethodSpec "hs/main/Main" "b28" 0 1

methodNarrow32Word :: MethodSpec
methodNarrow32Word = MethodSpec "hs/main/Main" "b29" 0 1

-- | Minimal direct narrow worker document with one formal-var: the
-- shapes the narrow projectors admit. Not a frontend export.
docNarrow :: String -> String -> String -> JVal
docNarrow op worker rep =
  let only = intLocal "x"
      arg = if rep == "int" then intArg rep only else wordArg only
      var = if rep == "int" then intVar only else wordVar only
      glob = if rep == "int" then intGlobal worker else word64Global worker
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", glob), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [arg]), ("body", JObj
            [("args", JArr [var]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr op)])
            ,("result_reps", JArr [JStr rep])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr rep]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

docNarrow8Int :: JVal
docNarrow8Int = docNarrow "narrow8Int#" "rawNarrow8Int" "int"

docNarrow16Int :: JVal
docNarrow16Int = docNarrow "narrow16Int#" "rawNarrow16Int" "int"

docNarrow32Int :: JVal
docNarrow32Int = docNarrow "narrow32Int#" "rawNarrow32Int" "int"

docNarrow8Word :: JVal
docNarrow8Word = docNarrow "narrow8Word#" "rawNarrow8Word" "word"

docNarrow16Word :: JVal
docNarrow16Word = docNarrow "narrow16Word#" "rawNarrow16Word" "word"

docNarrow32Word :: JVal
docNarrow32Word = docNarrow "narrow32Word#" "rawNarrow32Word" "word"

-- | Direct arithmetic-chain worker identity (mirrors the WordChainCheck
-- rawChainWord shape).
wantWordChain :: WantedWorker
wantWordChain = WantedWorker "main" "Main" "rawChainWord" "v"

-- | Carried method binding: banks exactly (0,1) enforced by the lane.
methodWordChain :: MethodSpec
methodWordChain = MethodSpec "hs/main/Main" "b30" 0 1

-- | Minimal strict arithmetic-chain document: timesWord# scrutinee plus one
-- direct minusWord# tail. Not a frontend export.
docWordChain :: JVal
docWordChain =
  let first = wordLocal "x"
      second = wordLocal "y"
      sat = JObj [("entity", JStr "binding"), ("name", JStr "$wplanWorker_sat"),
        ("ns", JStr "v"), ("ord", JNum "1")]
      binary name operands = JObj [("e", JStr "op"), ("args", JArr operands),
        ("op", JObj [("k", JStr "primop"), ("name", JStr name)]), ("result_reps", JArr [JStr "word"])]
      lit3 = JObj [("lit", JObj [("l", JStr "number"), ("type", JStr "word"), ("value", JStr "3")])]
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", word64Global "rawChainWord"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [wordArg first, wordArg second]), ("body", JObj
            [("e", JStr "case"), ("scrut", binary "timesWord#" [JObj [("var", first)], lit3])
            ,("binder", JObj [("id", sat), ("reps", JArr [JStr "word"])])
            ,("alt_type", JObj [("t", JStr "prim"), ("rep", JStr "word")])
            ,("alts", JArr [JObj [("con", JObj [("c", JStr "default")]), ("binders", JArr [])
              ,("rhs", binary "minusWord#" [JObj [("var", sat)], JObj [("var", second)]])]])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "word"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct Int64 arithmetic worker identity (mirrors the
-- Int64ArithmeticCheck rawPlusInt64 shape).
wantInt64Arith :: WantedWorker
wantInt64Arith = WantedWorker "main" "Main" "rawPlusInt64" "v"

-- | Carried method binding: banks exactly (0,1) enforced by the lane.
methodInt64Arith :: MethodSpec
methodInt64Arith = MethodSpec "hs/main/Main" "b31" 0 1

-- | Minimal direct plusInt64# worker document. Not a frontend export.
docInt64Arith :: JVal
docInt64Arith =
  let first = intLocal "x"
      second = intLocal "y"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", intGlobal "rawPlusInt64"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [intArg "int64" first, intArg "int64" second]), ("body", JObj
            [("args", JArr [intVar first, intVar second]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "plusInt64#")])
            ,("result_reps", JArr [JStr "int64"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "int64"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct Int8 arithmetic worker identity (mirrors the
-- Int8ArithmeticCheck rawPlusInt8 shape).
wantInt8Arith :: WantedWorker
wantInt8Arith = WantedWorker "main" "Main" "rawPlusInt8" "v"

-- | Carried method binding: banks exactly (0,1) enforced by the lane.
methodInt8Arith :: MethodSpec
methodInt8Arith = MethodSpec "hs/main/Main" "b39" 0 1

-- | Minimal direct plusInt8# worker document. Not a frontend export.
docInt8Arith :: JVal
docInt8Arith =
  let first = intLocal "x"
      second = intLocal "y"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", intGlobal "rawPlusInt8"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [intArg "int8" first, intArg "int8" second]), ("body", JObj
            [("args", JArr [intVar first, intVar second]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "plusInt8#")])
            ,("result_reps", JArr [JStr "int8"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "int8"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct Word8 arithmetic worker identity.
wantWord8Arith :: WantedWorker
wantWord8Arith = WantedWorker "main" "Main" "rawPlusWord8" "v"

-- | Carried method binding: banks exactly (0,1) enforced by the lane.
methodWord8Arith :: MethodSpec
methodWord8Arith = MethodSpec "hs/main/Main" "b40" 0 1

-- | Minimal direct plusWord8# worker document. Not a frontend export.
docWord8Arith :: JVal
docWord8Arith =
  let first = intLocal "x"
      second = intLocal "y"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", intGlobal "rawPlusWord8"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [intArg "word8" first, intArg "word8" second]), ("body", JObj
            [("args", JArr [intVar first, intVar second]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "plusWord8#")])
            ,("result_reps", JArr [JStr "word8"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "word8"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct Int16 arithmetic worker identity (first Int1632 lane case).
wantInt1632Arith :: WantedWorker
wantInt1632Arith = WantedWorker "main" "Main" "rawPlusInt16" "v"

-- | Carried method binding: banks exactly (0,1) enforced by the lane.
methodInt1632Arith :: MethodSpec
methodInt1632Arith = MethodSpec "hs/main/Main" "b41" 0 1

-- | Minimal direct plusInt16# worker document. Not a frontend export.
docInt1632Arith :: JVal
docInt1632Arith =
  let first = intLocal "x"
      second = intLocal "y"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", intGlobal "rawPlusInt16"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [intArg "int16" first, intArg "int16" second]), ("body", JObj
            [("args", JArr [intVar first, intVar second]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "plusInt16#")])
            ,("result_reps", JArr [JStr "int16"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "int16"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct Word16 arithmetic worker identity (first Word1632 lane case).
wantWord1632Arith :: WantedWorker
wantWord1632Arith = WantedWorker "main" "Main" "rawPlusWord16" "v"

-- | Carried method binding: banks exactly (0,1) enforced by the lane.
methodWord1632Arith :: MethodSpec
methodWord1632Arith = MethodSpec "hs/main/Main" "b42" 0 1

-- | Minimal direct plusWord16# worker document. Not a frontend export.
docWord1632Arith :: JVal
docWord1632Arith =
  let first = intLocal "x"
      second = intLocal "y"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", intGlobal "rawPlusWord16"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [intArg "word16" first, intArg "word16" second]), ("body", JObj
            [("args", JArr [intVar first, intVar second]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "plusWord16#")])
            ,("result_reps", JArr [JStr "word16"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "word16"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct Float addition worker identity.
wantFloatAdd :: WantedWorker
wantFloatAdd = WantedWorker "main" "Main" "addF" "v"

-- | Carried method binding: banks exactly (0,1) enforced by the lane.
methodFloatAdd :: MethodSpec
methodFloatAdd = MethodSpec "hs/main/Main" "b43" 0 1

-- | Minimal direct plusFloat# worker document. Not a frontend export.
docFloatAdd :: JVal
docFloatAdd =
  let first = intLocal "x"
      second = intLocal "y"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", intGlobal "addF"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [intArg "float" first, intArg "float" second]), ("body", JObj
            [("args", JArr [intVar first, intVar second]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "plusFloat#")])
            ,("result_reps", JArr [JStr "float"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "float"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct Word8 predicate worker identity.
wantWord8Pred :: WantedWorker
wantWord8Pred = WantedWorker "main" "Main" "rawLtWord8" "v"

-- | Carried method binding: banks exactly (0,1) enforced by the lane.
methodWord8Pred :: MethodSpec
methodWord8Pred = MethodSpec "hs/main/Main" "b45" 0 1

-- | Minimal direct ltWord8# worker document. Not a frontend export.
docWord8Pred :: JVal
docWord8Pred =
  let first = intLocal "x"
      second = intLocal "y"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", intGlobal "rawLtWord8"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [intArg "word8" first, intArg "word8" second]), ("body", JObj
            [("args", JArr [intVar first, intVar second]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "ltWord8#")])
            ,("result_reps", JArr [JStr "int"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct Int8 predicate worker identity.
wantInt8Pred :: WantedWorker
wantInt8Pred = WantedWorker "main" "Main" "rawLtInt8" "v"

-- | Carried method binding: banks exactly (0,1) enforced by the lane.
methodInt8Pred :: MethodSpec
methodInt8Pred = MethodSpec "hs/main/Main" "b46" 0 1

-- | Minimal direct ltInt8# worker document. Not a frontend export.
docInt8Pred :: JVal
docInt8Pred =
  let first = intLocal "x"
      second = intLocal "y"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", intGlobal "rawLtInt8"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [intArg "int8" first, intArg "int8" second]), ("body", JObj
            [("args", JArr [intVar first, intVar second]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "ltInt8#")])
            ,("result_reps", JArr [JStr "int"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct Word16 predicate worker identity (first Word1632Predicate case).
wantWord1632Pred :: WantedWorker
wantWord1632Pred = WantedWorker "main" "Main" "rawLtWord16" "v"

-- | Carried method binding: banks exactly (0,1) enforced by the lane.
methodWord1632Pred :: MethodSpec
methodWord1632Pred = MethodSpec "hs/main/Main" "b47" 0 1

-- | Minimal direct ltWord16# worker document. Not a frontend export.
docWord1632Pred :: JVal
docWord1632Pred =
  let first = intLocal "x"
      second = intLocal "y"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", intGlobal "rawLtWord16"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [intArg "word16" first, intArg "word16" second]), ("body", JObj
            [("args", JArr [intVar first, intVar second]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "ltWord16#")])
            ,("result_reps", JArr [JStr "int"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct Int16 predicate worker identity (first Int1632Predicate case).
wantInt1632Pred :: WantedWorker
wantInt1632Pred = WantedWorker "main" "Main" "rawLtInt16" "v"

-- | Carried method binding: banks exactly (0,1) enforced by the lane.
methodInt1632Pred :: MethodSpec
methodInt1632Pred = MethodSpec "hs/main/Main" "b48" 0 1

-- | Minimal direct ltInt16# worker document. Not a frontend export.
docInt1632Pred :: JVal
docInt1632Pred =
  let first = intLocal "x"
      second = intLocal "y"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", intGlobal "rawLtInt16"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [intArg "int16" first, intArg "int16" second]), ("body", JObj
            [("args", JArr [intVar first, intVar second]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "ltInt16#")])
            ,("result_reps", JArr [JStr "int"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct Double addition worker identity (pinned op +##).
wantDoubleAdd :: WantedWorker
wantDoubleAdd = WantedWorker "main" "Main" "addD" "v"

-- | Carried method binding: banks exactly (0,1) enforced by the lane.
methodDoubleAdd :: MethodSpec
methodDoubleAdd = MethodSpec "hs/main/Main" "b44" 0 1

-- | Minimal direct +## worker document. Not a frontend export.
docDoubleAdd :: JVal
docDoubleAdd =
  let first = intLocal "x"
      second = intLocal "y"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", intGlobal "addD"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [intArg "double" first, intArg "double" second]), ("body", JObj
            [("args", JArr [intVar first, intVar second]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "+##")])
            ,("result_reps", JArr [JStr "double"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "double"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct Float comparison worker identity (pinned op ltFloat#).
wantFpCompare :: WantedWorker
wantFpCompare = WantedWorker "main" "Main" "fltLt" "v"

-- | Carried method binding: banks exactly (0,1) enforced by the lane.
methodFpCompare :: MethodSpec
methodFpCompare = MethodSpec "hs/main/Main" "b69" 0 1

-- | Minimal direct ltFloat# worker document. Not a frontend export.
docFpCompare :: JVal
docFpCompare =
  let first = intLocal "x"
      second = intLocal "y"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", intGlobal "fltLt"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [intArg "float" first, intArg "float" second]), ("body", JObj
            [("args", JArr [intVar first, intVar second]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "ltFloat#")])
            ,("result_reps", JArr [JStr "int"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct Double comparison worker identity (pinned op >##).
wantFpCompareD :: WantedWorker
wantFpCompareD = WantedWorker "main" "Main" "dblGt" "v"

-- | Carried method binding: banks exactly (0,1) enforced by the lane.
methodFpCompareD :: MethodSpec
methodFpCompareD = MethodSpec "hs/main/Main" "b70" 0 1

-- | Minimal direct >## worker document. Not a frontend export.
docFpCompareD :: JVal
docFpCompareD =
  let first = intLocal "x"
      second = intLocal "y"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", intGlobal "dblGt"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [intArg "double" first, intArg "double" second]), ("body", JObj
            [("args", JArr [intVar first, intVar second]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr ">##")])
            ,("result_reps", JArr [JStr "int"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct Word64 arithmetic worker identity (mirrors the
-- Word64ArithmeticCheck rawPlusWord64 shape).
wantWord64Arith :: WantedWorker
wantWord64Arith = WantedWorker "main" "Main" "rawPlusWord64" "v"

-- | Carried method binding: banks exactly (0,1) enforced by the lane.
methodWord64Arith :: MethodSpec
methodWord64Arith = MethodSpec "hs/main/Main" "b32" 0 1

-- | Minimal direct plusWord64# worker document. Not a frontend export.
docWord64Arith :: JVal
docWord64Arith =
  let first = word64Local "x"
      second = word64Local "y"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", word64Global "rawPlusWord64"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [word64Arg "word64" first, word64Arg "word64" second]), ("body", JObj
            [("args", JArr [word64Var first, word64Var second]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "plusWord64#")])
            ,("result_reps", JArr [JStr "word64"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "word64"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct Word order-case worker identity (mirrors the WordOrderCaseCheck
-- rawOrderCaseLT shape).
wantOrderCase :: WantedWorker
wantOrderCase = WantedWorker "main" "Main" "rawOrderCaseLT" "v"

-- | Carried method binding: banks exactly (0,1) enforced by the lane.
methodOrderCase :: MethodSpec
methodOrderCase = MethodSpec "hs/main/Main" "b33" 0 1

-- | Minimal unsigned ltWord# case document with two direct Word#
-- arithmetic arms. Not a frontend export.
docOrderCase :: JVal
docOrderCase =
  let first = wordLocal "x"
      second = wordLocal "y"
      binderId = wordLocal "c"
      var ident = JObj [("var", ident)]
      formal ident = JObj [("id", ident), ("reps", JArr [JStr "word"])]
      scrut name left right = JObj [("e", JStr "op"), ("op", JObj
        [("k", JStr "primop"), ("name", JStr name)]), ("args", JArr [left, right]),
        ("result_reps", JArr [JStr "int"])]
      arm name left right = JObj [("e", JStr "op"), ("op", JObj
        [("k", JStr "primop"), ("name", JStr name)]), ("args", JArr [left, right]),
        ("result_reps", JArr [JStr "word"])]
      alt truth armBody = JObj [("con", if truth then JObj
        [("c", JStr "lit"), ("lit", JObj [("l", JStr "number"),
          ("type", JStr "int"), ("value", JStr "1")])]
        else JObj [("c", JStr "default")]), ("binders", JArr []), ("rhs", armBody)]
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", word64Global "rawOrderCaseLT"),
          ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [formal first, formal second]), ("body", JObj
            [("e", JStr "case"), ("scrut", scrut "ltWord#" (var first) (var second)),
             ("binder", JObj [("id", binderId), ("reps", JArr [JStr "int"])]),
             ("alt_type", JObj [("t", JStr "prim"), ("rep", JStr "int")]),
             ("alts", JArr [alt True (arm "plusWord#" (var first) (var second)),
                             alt False (arm "minusWord#" (var first) (var second))])]),
          ("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure"),
          ("type_reps", JArr [JStr "word"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct Word64 bit worker identity (mirrors the Word64BitCheck
-- rawAndWord64 shape).
wantWord64Bit :: WantedWorker
wantWord64Bit = WantedWorker "main" "Main" "rawAndWord64" "v"

-- | Carried method binding: banks exactly (0,1) enforced by the lane.
methodWord64Bit :: MethodSpec
methodWord64Bit = MethodSpec "hs/main/Main" "b34" 0 1

-- | Minimal direct and64# worker document. Not a frontend export.
docWord64Bit :: JVal
docWord64Bit =
  let first = word64Local "x"
      second = word64Local "y"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", word64Global "rawAndWord64"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [word64Arg "word64" first, word64Arg "word64" second]), ("body", JObj
            [("args", JArr [word64Var first, word64Var second]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "and64#")])
            ,("result_reps", JArr [JStr "word64"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "word64"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct Int64 predicate worker identity (mirrors the
-- Int64PredicateCheck rawLtInt64 shape).
wantInt64Pred :: WantedWorker
wantInt64Pred = WantedWorker "main" "Main" "rawLtInt64" "v"

-- | Carried method binding: banks exactly (0,1) enforced by the lane.
methodInt64Pred :: MethodSpec
methodInt64Pred = MethodSpec "hs/main/Main" "b35" 0 1

-- | Minimal direct ltInt64# worker document. Not a frontend export.
docInt64Pred :: JVal
docInt64Pred = docInt64PredWithClosureRep "int"

-- ltInt64# returns Int#: closure type_reps describes that result,
-- while both original formals retain their distinct int64 representation.
docInt64PredWithClosureRep :: String -> JVal
docInt64PredWithClosureRep closureRep =
  let first = intLocal "x"
      second = intLocal "y"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", intGlobal "rawLtInt64"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [intArg "int64" first, intArg "int64" second]), ("body", JObj
            [("args", JArr [intVar first, intVar second]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "ltInt64#")])
            ,("result_reps", JArr [JStr "int"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr closureRep]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct Word64 predicate worker identity (mirrors the
-- Word64PredicateCheck rawLtWord64 shape).
wantWord64Pred :: WantedWorker
wantWord64Pred = WantedWorker "main" "Main" "rawLtWord64" "v"

-- | Carried method binding: banks exactly (0,1) enforced by the lane.
methodWord64Pred :: MethodSpec
methodWord64Pred = MethodSpec "hs/main/Main" "b36" 0 1

-- | Minimal direct ltWord64# worker document. Not a frontend export.
docWord64Pred :: JVal
docWord64Pred =
  let first = word64Local "x"
      second = word64Local "y"
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", word64Global "rawLtWord64"), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [word64Arg "word64" first, word64Arg "word64" second]), ("body", JObj
            [("args", JArr [word64Var first, word64Var second]), ("e", JStr "op")
            ,("op", JObj [("k", JStr "primop"), ("name", JStr "ltWord64#")])
            ,("result_reps", JArr [JStr "int"])])
          ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
          ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Direct Int64 negate worker identity (mirrors the Int64NegateCheck
-- rawNegateInt64 shape).
wantInt64Neg :: WantedWorker
wantInt64Neg = WantedWorker "main" "Main" "rawNegateInt64" "v"

-- | Carried method binding: bank 0 fixed by the unary lane.
methodInt64Neg :: MethodSpec
methodInt64Neg = MethodSpec "hs/main/Main" "b37" 0 1

-- | Minimal direct negateInt64# worker document. Not a frontend export.
docInt64Neg :: JVal
docInt64Neg =
  let local = JObj [("entity", JStr "binding"), ("name", JStr "x"),
        ("ns", JStr "v"), ("ord", JNum "0")]
      global = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
        ("name", JStr "rawNegateInt64"), ("ns", JStr "v"), ("unit", JStr "main")]
      argument = JObj [("id", local), ("reps", JArr [JStr "int64"])]
      operation = JObj [("e", JStr "op"), ("args", JArr [JObj [("var", local)]]),
        ("op", JObj [("k", JStr "primop"), ("name", JStr "negateInt64#")]),
        ("result_reps", JArr [JStr "int64"])]
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("kind", JStr "closure"), ("update", JStr "reentrant"),
            ("ccs", JStr "dont-care"), ("free", JArr []), ("args", JArr [argument]),
            ("body", operation), ("type_reps", JArr [JStr "int64"])])]
  in JObj [("bindings", JArr [entry])]

-- | Direct Word64 complement worker identity (mirrors the Word64NotCheck
-- rawNotWord64 shape).
wantWord64Not :: WantedWorker
wantWord64Not = WantedWorker "main" "Main" "rawNotWord64" "v"

-- | Carried method binding: bank 0 fixed by the unary lane.
methodWord64Not :: MethodSpec
methodWord64Not = MethodSpec "hs/main/Main" "b38" 0 1

-- | Minimal direct not64# worker document. Not a frontend export.
docWord64Not :: JVal
docWord64Not =
  let local = JObj [("entity", JStr "binding"), ("name", JStr "x"),
        ("ns", JStr "v"), ("ord", JNum "0")]
      global = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
        ("name", JStr "rawNotWord64"), ("ns", JStr "v"), ("unit", JStr "main")]
      argument = JObj [("id", local), ("reps", JArr [JStr "word64"])]
      operation = JObj [("e", JStr "op"), ("args", JArr [JObj [("var", local)]]),
        ("op", JObj [("k", JStr "primop"), ("name", JStr "not64#")]),
        ("result_reps", JArr [JStr "word64"])]
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("kind", JStr "closure"), ("update", JStr "reentrant"),
            ("ccs", JStr "dont-care"), ("free", JArr []), ("args", JArr [argument]),
            ("body", operation), ("type_reps", JArr [JStr "word64"])])]
  in JObj [("bindings", JArr [entry])]

-- | Sized-word-complement worker identity (mirrors
-- SizedWordComplementCheck entryFor with rep word8).
wantSizedWordCmpl :: WantedWorker
wantSizedWordCmpl = WantedWorker "main" "Main" "rawNotWord8" "v"

methodSizedWordCmpl :: MethodSpec
methodSizedWordCmpl = MethodSpec "hs/main/Main" "b60" 0 1

docSizedWordCmpl :: JVal
docSizedWordCmpl =
  let local = JObj [("entity", JStr "binding"), ("name", JStr "x"), ("ns", JStr "v"), ("ord", JNum "0")]
      global = JObj [("entity", JStr "binding"), ("module", JStr "Main"), ("name", JStr "rawNotWord8"), ("ns", JStr "v"), ("unit", JStr "main")]
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("kind", JStr "closure"), ("update", JStr "reentrant"), ("ccs", JStr "dont-care"), ("free", JArr []),
            ("args", JArr [JObj [("id", local), ("reps", JArr [JStr "word8"])]]),
            ("body", JObj [("e", JStr "op"), ("args", JArr [JObj [("var", local)]]),
              ("op", JObj [("k", JStr "primop"), ("name", JStr "notWord8#")]),
              ("result_reps", JArr [JStr "word8"])]),
            ("type_reps", JArr [JStr "word8"])])]
  in JObj [("bindings", JArr [entry])]

-- | Sized-word-shift worker identity (mirrors SizedWordShiftCheck
-- documentFor with rep word8 and an int count).
wantSizedWordShift :: WantedWorker
wantSizedWordShift = WantedWorker "main" "Main" "rawShiftWord8" "v"

methodSizedWordShift :: MethodSpec
methodSizedWordShift = MethodSpec "hs/main/Main" "b61" 0 1

docSizedWordShift :: JVal
docSizedWordShift =
  let first = JObj [("entity", JStr "binding"), ("name", JStr "x"), ("ns", JStr "v"), ("ord", JNum "0")]
      second = JObj [("entity", JStr "binding"), ("name", JStr "n"), ("ns", JStr "v"), ("ord", JNum "1")]
      global = JObj [("entity", JStr "binding"), ("module", JStr "Main"), ("name", JStr "rawShiftWord8"), ("ns", JStr "v"), ("unit", JStr "main")]
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [JObj [("id", first), ("reps", JArr [JStr "word8"])], JObj [("id", second), ("reps", JArr [JStr "int"])]]),
            ("body", JObj [("args", JArr [JObj [("var", first)], JObj [("var", second)]]), ("e", JStr "op"),
              ("op", JObj [("k", JStr "primop"), ("name", JStr "uncheckedShiftLWord8#")]),
              ("result_reps", JArr [JStr "word8"])]),
            ("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure"),
            ("type_reps", JArr [JStr "word8"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Sized-int-shift worker identity (mirrors SizedIntShiftCheck
-- entryFor with rep int8 and an int count).
wantSizedIntShift :: WantedWorker
wantSizedIntShift = WantedWorker "main" "Main" "rawShiftInt8" "v"

methodSizedIntShift :: MethodSpec
methodSizedIntShift = MethodSpec "hs/main/Main" "b62" 0 1

docSizedIntShift :: JVal
docSizedIntShift =
  let first = JObj [("entity", JStr "binding"), ("name", JStr "x"), ("ns", JStr "v"), ("ord", JNum "0")]
      second = JObj [("entity", JStr "binding"), ("name", JStr "n"), ("ns", JStr "v"), ("ord", JNum "1")]
      global = JObj [("entity", JStr "binding"), ("module", JStr "Main"), ("name", JStr "rawShiftInt8"), ("ns", JStr "v"), ("unit", JStr "main")]
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [JObj [("id", first), ("reps", JArr [JStr "int8"])], JObj [("id", second), ("reps", JArr [JStr "int"])]]),
            ("body", JObj [("args", JArr [JObj [("var", first)], JObj [("var", second)]]), ("e", JStr "op"),
              ("op", JObj [("k", JStr "primop"), ("name", JStr "uncheckedShiftLInt8#")]),
              ("result_reps", JArr [JStr "int8"])]),
            ("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure"),
            ("type_reps", JArr [JStr "int8"]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

-- | Dynamic machine-shift documents (mirror IntShiftCheck/WordShiftCheck
-- entry shapes with banks (0,1): value w[0], count w[1]).
dynShiftDoc :: String -> String -> String -> JVal
dynShiftDoc worker operation valueRep =
  let first = JObj [("entity", JStr "binding"), ("name", JStr "x"), ("ns", JStr "v"), ("ord", JNum "0")]
      second = JObj [("entity", JStr "binding"), ("name", JStr "n"), ("ns", JStr "v"), ("ord", JNum "1")]
      global = JObj [("entity", JStr "binding"), ("module", JStr "Main"), ("name", JStr worker), ("ns", JStr "v"), ("unit", JStr "main")]
      entry = JObj
        [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
        ,("rhs", JObj [("args", JArr [JObj [("id", first), ("reps", JArr [JStr valueRep])], JObj [("id", second), ("reps", JArr [JStr "int"])]]),
            ("body", JObj [("args", JArr [JObj [("var", first)], JObj [("var", second)]]), ("e", JStr "op"),
              ("op", JObj [("k", JStr "primop"), ("name", JStr operation)]),
              ("result_reps", JArr [JStr valueRep])]),
            ("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure"),
            ("type_reps", JArr [JStr valueRep]), ("update", JStr "reentrant")])]
  in JObj [("bindings", JArr [entry])]

wantDynShiftLInt, wantDynShiftRAInt, wantDynShiftRLInt, wantDynShiftLWord, wantDynShiftRLWord :: WantedWorker
wantDynShiftLInt = WantedWorker "main" "Main" "rawDynShiftL" "v"
wantDynShiftRAInt = WantedWorker "main" "Main" "rawDynShiftRA" "v"
wantDynShiftRLInt = WantedWorker "main" "Main" "rawDynShiftRL" "v"
wantDynShiftLWord = WantedWorker "main" "Main" "rawDynShiftLWord" "v"
wantDynShiftRLWord = WantedWorker "main" "Main" "rawDynShiftRLWord" "v"

methodDynShiftLInt, methodDynShiftRAInt, methodDynShiftRLInt, methodDynShiftLWord, methodDynShiftRLWord :: MethodSpec
methodDynShiftLInt = MethodSpec "hs/main/Main" "b63" 0 1
methodDynShiftRAInt = MethodSpec "hs/main/Main" "b64" 0 1
methodDynShiftRLInt = MethodSpec "hs/main/Main" "b65" 0 1
methodDynShiftLWord = MethodSpec "hs/main/Main" "b66" 0 1
methodDynShiftRLWord = MethodSpec "hs/main/Main" "b67" 0 1

docDynShiftLInt, docDynShiftRAInt, docDynShiftRLInt, docDynShiftLWord, docDynShiftRLWord :: JVal
docDynShiftLInt = dynShiftDoc "rawDynShiftL" "uncheckedIShiftL#" "int"
docDynShiftRAInt = dynShiftDoc "rawDynShiftRA" "uncheckedIShiftRA#" "int"
docDynShiftRLInt = dynShiftDoc "rawDynShiftRL" "uncheckedIShiftRL#" "int"
docDynShiftLWord = dynShiftDoc "rawDynShiftLWord" "uncheckedShiftL#" "word"
docDynShiftRLWord = dynShiftDoc "rawDynShiftRLWord" "uncheckedShiftRL#" "word"

-- | Word case-tree typed document (mirrors WordCaseTreeCheck base:
-- nested ltWord#/eqWord# over two Word# formals with direct
-- plusWord#/minusWord#/timesWord# leaves).
wantWordCaseTree :: WantedWorker
wantWordCaseTree = WantedWorker "main" "Main" "rawNestedWord" "v"

methodWordCaseTree :: MethodSpec
methodWordCaseTree = MethodSpec "hs/main/Main" "b68" 0 1

wordCaseTopId :: AstIdent
wordCaseTopId = AstIdent BindingEntity (Just "main") (Just "Main") "v" "rawNestedWord" Nothing Nothing

wordCaseFirst, wordCaseSecond, wordCaseOuter, wordCaseInnerId :: AstIdent
wordCaseFirst = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)
wordCaseSecond = AstIdent BindingEntity Nothing Nothing "v" "y" Nothing (Just 1)
wordCaseOuter = AstIdent BindingEntity Nothing Nothing "v" "outer" Nothing (Just 2)
wordCaseInnerId = AstIdent BindingEntity Nothing Nothing "v" "inner" Nothing (Just 3)

wordCaseCompare :: String -> AstExpr
wordCaseCompare name =
  AstOp (PrimOp name) [AstVar wordCaseFirst, AstVar wordCaseSecond] [AstRep "int"] Nothing

wordCaseLeaf :: String -> AstExpr
wordCaseLeaf name =
  AstOp (PrimOp name) [AstVar wordCaseFirst, AstVar wordCaseSecond] [AstRep "word"] Nothing

wordCaseInner :: AstExpr
wordCaseInner =
  AstCase (wordCaseCompare "eqWord#")
    (AstBinder wordCaseInnerId [AstRep "int"] Nothing)
    (PrimAlt (AstRep "int"))
    [ AstAlt (LitAlt (NumberLiteral "int" "1")) [] (wordCaseLeaf "minusWord#")
    , AstAlt DefaultAlt [] (wordCaseLeaf "timesWord#")
    ]

wordCaseTree :: AstExpr
wordCaseTree =
  AstCase (wordCaseCompare "ltWord#")
    (AstBinder wordCaseOuter [AstRep "int"] Nothing)
    (PrimAlt (AstRep "int"))
    [ AstAlt (LitAlt (NumberLiteral "int" "1")) [] (wordCaseLeaf "plusWord#")
    , AstAlt DefaultAlt [] wordCaseInner
    ]

astWordCaseTree :: AstDoc
astWordCaseTree = astWordCaseTreeWithBody wordCaseTree

astWordCaseTreeWithBody :: AstExpr -> AstDoc
astWordCaseTreeWithBody body = AstDoc "2.2-draft" "main" "Main" [] [AstBindGroup False [AstBind topBinder topClosure]] [] [] []
  where
    topBinder = AstBinder wordCaseTopId [AstRep "lifted"] (Just True)
    topClosure = AstClosure "reentrant" "dont-care" []
      [AstBinder wordCaseFirst [AstRep "word"] Nothing, AstBinder wordCaseSecond [AstRep "word"] Nothing]
      body
      (Just [AstRep "word"])
      Nothing

astWordCaseBad :: AstDoc
astWordCaseBad = AstDoc "2.2-draft" "main" "Main" [] [AstBindGroup False [AstBind topBinder badClosure]] [] [] []
  where
    topBinder = AstBinder wordCaseTopId [AstRep "lifted"] (Just True)
    badClosure = AstClosure "reentrant" "dont-care" []
      [AstBinder wordCaseFirst [AstRep "word"] Nothing]
      wordCaseTree
      (Just [AstRep "word"])
      Nothing

docHashA, docHashB :: String
docHashA = replicate 64 'a'
docHashB = replicate 64 'b'

eqFixture :: FilePath
eqFixture = "../plan-equality/fixtures/eq/synthetic-equal.jstg.json"

-- | First-occurrence substring replacement; Nothing when absent.
-- Mirrors 'PlanModelCheck.replaceOnce'.
replaceOnce :: String -> String -> String -> Maybe String
replaceOnce _ _ [] = Nothing
replaceOnce needle repl hay@(c : cs)
  | needle `isPrefixOf` hay = Just (repl ++ drop (length needle) hay)
  | otherwise = fmap (c :) (replaceOnce needle repl cs)

-- | Branch-op presence probe over a lowered plan.
hasOp :: (Op -> Bool) -> Plan -> Bool
hasOp p plan = any p (pCode plan)

isIfeq, isIflt, isOLSub, isOLCmp, isOLMul, isOLAdd, isOLAnd, isOLShl, isOLShr, isOLUShr, isOLdcLong, isOLXor :: Op -> Bool
isIfeq (OIfeq _) = True
isIfeq _ = False
isIflt (OIflt _) = True
isIflt _ = False
isOLSub OLSub = True
isOLSub _ = False
isOLCmp OLCmp = True
isOLCmp _ = False
isOLMul OLMul = True
isOLMul _ = False
isOLAdd OLAdd = True
isOLAdd _ = False
isOFAdd, isODAdd :: Op -> Bool
isOFAdd OFAdd = True
isOFAdd _ = False
isODAdd ODAdd = True
isODAdd _ = False
isOLAnd OLAnd = True
isOLAnd _ = False
isOLShl OLShl = True
isOLShl _ = False
isOLShr OLShr = True
isOLShr _ = False
isOLUShr OLUShr = True
isOLUShr _ = False
isOLdcLong (OLdcLong _) = True
isOLdcLong _ = False
isOLXor OLXor = True
isOLXor _ = False

check :: String -> Bool -> IO Int
check name True = putStrLn ("PASS " ++ name) >> return 0
check name False = hPutStrLn stderr ("FAIL " ++ name) >> return 1

-- | A routed plan must additionally validate.
routedPlan :: String -> Either String Plan -> IO (Maybe Plan)
routedPlan name result =
  case result of
    Left why -> do
      hPutStrLn stderr ("FAIL " ++ name ++ " refused: " ++ why)
      return Nothing
    Right plan ->
      case validatePlan plan of
        Left why -> do
          hPutStrLn stderr ("FAIL " ++ name ++ " invalid: " ++ why)
          return Nothing
        Right () -> return (Just plan)

loadDoc :: String -> IO JVal
loadDoc text =
  case parseJson text of
    Left err -> do
      hPutStrLn stderr ("FAIL fixture unparsable: " ++ err)
      exitFailure
    Right val -> return val

-- | The swapped @<#@ document (fatal setup failure, never a leg).
loadSwapped :: String -> IO JVal
loadSwapped eqText =
  case replaceOnce "==#" "<#" eqText of
    Nothing -> do
      hPutStrLn stderr "FAIL swap assumption broken: no ==# in fixture"
      exitFailure
    Just swapped
      | "==#" `isInfixOf` swapped -> do
          hPutStrLn stderr "FAIL swap assumption broken: fixture gained ==# occurrences; leg needs updating"
          exitFailure
      | otherwise -> loadDoc swapped

main :: IO ()
main = do
  eqText <- readFile eqFixture
  docEq <- loadDoc eqText
  docLt <- loadSwapped eqText
  badText <-
    case replaceOnce "==#" "===#" eqText of
      Nothing -> do
        hPutStrLn stderr "FAIL malformed-doc setup broken: no ==# in fixture"
        exitFailure
      Just malformed -> return malformed
  docBad <- loadDoc badText
  eqPlan <- routedPlan "Eq document routes" (routeWorker wantEq methodEq docHashA docHashB docEq)
  ltPlan <- routedPlan "swapped document routes" (routeWorker wantEq methodEq docHashA docHashB docLt)
  arithPlan <- routedPlan "Arithmetic document routes" (routeWorker wantArith methodArith docHashA docHashB docArith)
  predPlan <- routedPlan "Predicate document routes" (routeWorker wantPred methodPred docHashA docHashB docPred)
  chainPlan <- routedPlan "Chain document routes" (routeWorker wantChain methodChain docHashA docHashB docChain)
  negPlan <- routedPlan "Negate document routes" (routeWorker wantNeg methodNeg docHashA docHashB docNeg)
  wordPlan <- routedPlan "Word document routes" (routeWorker wantWord methodWord docHashA docHashB docWord)
  cmplPlan <- routedPlan "Complement document routes" (routeWorker wantCmpl methodCmpl docHashA docHashB docCmpl)
  litPlan <- routedPlan "Literal document routes" (routeWorker wantLit methodLit docHashA docHashB docLit)
  w2iPlan <- routedPlan "Word2Int document routes" (routeWorker wantW2I methodW2I docHashA docHashB docW2I)
  i2wPlan <- routedPlan "Int2Word document routes" (routeWorker wantI2W methodI2W docHashA docHashB docI2W)
  bitPlan <- routedPlan "WordBit document routes" (routeWorker wantBit methodBit docHashA docHashB docBit)
  bitLitPlan <- routedPlan "WordBitLiteral document routes" (routeWorker wantBitLit methodBitLit docHashA docHashB docBitLit)
  intBitPlan <- routedPlan "IntBit document routes" (routeWorker wantIntBit methodIntBit docHashA docHashB docIntBit)
  intBitLitPlan <- routedPlan "IntBitLiteral document routes" (routeWorker wantIntBitLit methodIntBitLit docHashA docHashB docIntBitLit)
  int64Plan <- routedPlan "Int64ToInt document routes" (routeWorker wantInt64 methodInt64 docHashA docHashB docInt64)
  intShiftPlan <- routedPlan "IntShiftLiteral document routes" (routeWorker wantIntShift methodIntShift docHashA docHashB docIntShift)
  wordShiftPlan <- routedPlan "WordShiftLiteral document routes" (routeWorker wantWordShift methodWordShift docHashA docHashB docWordShift)
  wordEqPlan <- routedPlan "WordEquality document routes" (routeWorker wantWordEq methodWordEq docHashA docHashB docWordEq)
  wordOrdPlan <- routedPlan "WordOrder document routes" (routeWorker wantWordOrd methodWordOrd docHashA docHashB docWordOrd)
  arithLitPlan <- routedPlan "IntArithmeticLiteral document routes" (routeWorker wantArithLit methodArithLit docHashA docHashB docArithLit)
  intCmplPlan <- routedPlan "IntComplement document routes" (routeWorker wantIntCmpl methodIntCmpl docHashA docHashB docIntCmpl)
  predLitPlan <- routedPlan "IntPredicateLiteral document routes" (routeWorker wantPredLit methodPredLit docHashA docHashB docPredLit)
  intTo64Plan <- routedPlan "IntToInt64 document routes" (routeWorker wantIntTo64 methodIntTo64 docHashA docHashB docIntTo64)
  wordPredLitPlan <- routedPlan "WordPredicateLiteral document routes" (routeWorker wantWordPredLit methodWordPredLit docHashA docHashB docWordPredLit)
  word64ToWordPlan <- routedPlan "Word64ToWord document routes" (routeWorker wantWord64ToWord methodWord64ToWord docHashA docHashB docWord64ToWord)
  wordToWord64Plan <- routedPlan "WordToWord64 document routes" (routeWorker wantWordToWord64 methodWordToWord64 docHashA docHashB docWordToWord64)
  narrow8IntPlan <- routedPlan "IntNarrow8 document routes" (routeWorker wantNarrow8Int methodNarrow8Int docHashA docHashB docNarrow8Int)
  narrow16IntPlan <- routedPlan "IntNarrow16 document routes" (routeWorker wantNarrow16Int methodNarrow16Int docHashA docHashB docNarrow16Int)
  narrow32IntPlan <- routedPlan "IntNarrow32 document routes" (routeWorker wantNarrow32Int methodNarrow32Int docHashA docHashB docNarrow32Int)
  narrow8WordPlan <- routedPlan "WordNarrow8 document routes" (routeWorker wantNarrow8Word methodNarrow8Word docHashA docHashB docNarrow8Word)
  narrow16WordPlan <- routedPlan "WordNarrow16 document routes" (routeWorker wantNarrow16Word methodNarrow16Word docHashA docHashB docNarrow16Word)
  narrow32WordPlan <- routedPlan "WordNarrow32 document routes" (routeWorker wantNarrow32Word methodNarrow32Word docHashA docHashB docNarrow32Word)
  wordChainPlan <- routedPlan "WordChain document routes" (routeWorker wantWordChain methodWordChain docHashA docHashB docWordChain)
  int64ArithPlan <- routedPlan "Int64Arithmetic document routes" (routeWorker wantInt64Arith methodInt64Arith docHashA docHashB docInt64Arith)
  word64ArithPlan <- routedPlan "Word64Arithmetic document routes" (routeWorker wantWord64Arith methodWord64Arith docHashA docHashB docWord64Arith)
  orderCasePlan <- routedPlan "WordOrderCase document routes" (routeWorker wantOrderCase methodOrderCase docHashA docHashB docOrderCase)
  word64BitPlan <- routedPlan "Word64Bit document routes" (routeWorker wantWord64Bit methodWord64Bit docHashA docHashB docWord64Bit)
  int64PredPlan <- routedPlan "Int64Predicate document routes" (routeWorker wantInt64Pred methodInt64Pred docHashA docHashB docInt64Pred)
  word64PredPlan <- routedPlan "Word64Predicate document routes" (routeWorker wantWord64Pred methodWord64Pred docHashA docHashB docWord64Pred)
  int64NegPlan <- routedPlan "Int64Negate document routes" (routeWorker wantInt64Neg methodInt64Neg docHashA docHashB docInt64Neg)
  word64NotPlan <- routedPlan "Word64Not document routes" (routeWorker wantWord64Not methodWord64Not docHashA docHashB docWord64Not)
  int8ArithPlan <- routedPlan "Int8Arithmetic document routes" (routeWorker wantInt8Arith methodInt8Arith docHashA docHashB docInt8Arith)
  word8ArithPlan <- routedPlan "Word8Arithmetic document routes" (routeWorker wantWord8Arith methodWord8Arith docHashA docHashB docWord8Arith)
  int1632ArithPlan <- routedPlan "Int1632Arithmetic document routes" (routeWorker wantInt1632Arith methodInt1632Arith docHashA docHashB docInt1632Arith)
  word1632ArithPlan <- routedPlan "Word1632Arithmetic document routes" (routeWorker wantWord1632Arith methodWord1632Arith docHashA docHashB docWord1632Arith)
  floatAddPlan <- routedPlan "FloatAdd document routes" (routeWorker wantFloatAdd methodFloatAdd docHashA docHashB docFloatAdd)
  doubleAddPlan <- routedPlan "DoubleAdd document routes" (routeWorker wantDoubleAdd methodDoubleAdd docHashA docHashB docDoubleAdd)
  fpComparePlan <- routedPlan "FpCompare document routes" (routeWorker wantFpCompare methodFpCompare docHashA docHashB docFpCompare)
  fpCompareDPlan <- routedPlan "FpCompareD document routes" (routeWorker wantFpCompareD methodFpCompareD docHashA docHashB docFpCompareD)
  word8PredPlan <- routedPlan "Word8Predicate document routes" (routeWorker wantWord8Pred methodWord8Pred docHashA docHashB docWord8Pred)
  int8PredPlan <- routedPlan "Int8Predicate document routes" (routeWorker wantInt8Pred methodInt8Pred docHashA docHashB docInt8Pred)
  word1632PredPlan <- routedPlan "Word1632Predicate document routes" (routeWorker wantWord1632Pred methodWord1632Pred docHashA docHashB docWord1632Pred)
  int1632PredPlan <- routedPlan "Int1632Predicate document routes" (routeWorker wantInt1632Pred methodInt1632Pred docHashA docHashB docInt1632Pred)
  sizedWordCmplPlan <- routedPlan "SizedWordComplement document routes" (routeWorker wantSizedWordCmpl methodSizedWordCmpl docHashA docHashB docSizedWordCmpl)
  sizedWordShiftPlan <- routedPlan "SizedWordShift document routes" (routeWorker wantSizedWordShift methodSizedWordShift docHashA docHashB docSizedWordShift)
  sizedIntShiftPlan <- routedPlan "SizedIntShift document routes" (routeWorker wantSizedIntShift methodSizedIntShift docHashA docHashB docSizedIntShift)
  dynShiftLIntPlan <- routedPlan "DynShiftLInt document routes" (routeWorker wantDynShiftLInt methodDynShiftLInt docHashA docHashB docDynShiftLInt)
  dynShiftRAIntPlan <- routedPlan "DynShiftRAInt document routes" (routeWorker wantDynShiftRAInt methodDynShiftRAInt docHashA docHashB docDynShiftRAInt)
  dynShiftRLIntPlan <- routedPlan "DynShiftRLInt document routes" (routeWorker wantDynShiftRLInt methodDynShiftRLInt docHashA docHashB docDynShiftRLInt)
  dynShiftLWordPlan <- routedPlan "DynShiftLWord document routes" (routeWorker wantDynShiftLWord methodDynShiftLWord docHashA docHashB docDynShiftLWord)
  dynShiftRLWordPlan <- routedPlan "DynShiftRLWord document routes" (routeWorker wantDynShiftRLWord methodDynShiftRLWord docHashA docHashB docDynShiftRLWord)
  fails <-
    fmap sum
      (sequence
        [ check "WordQuot typed route preserves forward operand order"
            (wordQuotRemRoute "quotWord#" OLUDiv False)
        , check "WordRem typed route preserves forward operand order"
            (wordQuotRemRoute "remWord#" OLURem False)
        , check "WordQuot typed route preserves reversed operand order"
            (wordQuotRemRoute "quotWord#" OLUDiv True)
        , check "WordRem typed route preserves reversed operand order"
            (wordQuotRemRoute "remWord#" OLURem True)
        , check
            "LT projector refuses actual ==# document"
            (case projectMvpWorker wantEq methodEq docHashA docHashB docEq of
              Left _ -> True
              Right _ -> False)
        , check
            "Eq projector admits actual ==# document"
            (case projectEqualWorker wantEq methodEq docHashA docHashB docEq of
              Left _ -> False
              Right _ -> True)
        , check
            "routed Eq plan holds ifeq and no iflt"
            (maybe False (\p -> hasOp isIfeq p && not (hasOp isIflt p)) eqPlan)
        , check
            "Eq projector refuses swapped <# document"
            (case projectEqualWorker wantEq methodEq docHashA docHashB docLt of
              Left _ -> True
              Right _ -> False)
        , check
            "LT projector admits swapped <# document"
            (case projectMvpWorker wantEq methodEq docHashA docHashB docLt of
              Left _ -> False
              Right _ -> True)
        , check
            "routed LT plan holds iflt and no ifeq"
            (maybe False (\p -> hasOp isIflt p && not (hasOp isIfeq p)) ltPlan)
        , check
            "unknown comparison operator refuses on both lanes"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left _ -> True
              Right _ -> False)
        , check
            "Arithmetic projector refuses actual ==# document"
            (case projectArithmeticPlan wantEq methodEq docHashA docHashB docEq of
              Left _ -> True
              Right _ -> False)
        , check
            "Arithmetic projector refuses swapped <# document"
            (case projectArithmeticPlan wantEq methodEq docHashA docHashB docLt of
              Left _ -> True
              Right _ -> False)
        , check
            "Arithmetic projector admits direct -# document"
            (case projectArithmeticPlan wantArith methodArith docHashA docHashB docArith of
              Left _ -> False
              Right _ -> True)
        , check
            "LT projector refuses direct -# document"
            (case projectMvpWorker wantArith methodArith docHashA docHashB docArith of
              Left _ -> True
              Right _ -> False)
        , check
            "Eq projector refuses direct -# document"
            (case projectEqualWorker wantArith methodArith docHashA docHashB docArith of
              Left _ -> True
              Right _ -> False)
        , check
            "routed Arithmetic plan holds sub and no branch"
            (maybe False (\p -> hasOp isOLSub p && not (hasOp isIfeq p) && not (hasOp isIflt p)) arithPlan)
        , check
            "triple refusal names the Arithmetic lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "Arithmetic refused" `isInfixOf` why
              Right _ -> False)
        , check
            "Predicate projector admits direct ==# document"
            (case projectPredicatePlan wantPred methodPred docHashA docHashB docPred of
              Left _ -> False
              Right _ -> True)
        , check
            "LT projector refuses direct ==# document"
            (case projectMvpWorker wantPred methodPred docHashA docHashB docPred of
              Left _ -> True
              Right _ -> False)
        , check
            "Eq projector refuses direct ==# document"
            (case projectEqualWorker wantPred methodPred docHashA docHashB docPred of
              Left _ -> True
              Right _ -> False)
        , check
            "Arithmetic projector refuses direct ==# document"
            (case projectArithmeticPlan wantPred methodPred docHashA docHashB docPred of
              Left _ -> True
              Right _ -> False)
        , check
            "Predicate projector refuses actual ==# case document"
            (case projectPredicatePlan wantEq methodEq docHashA docHashB docEq of
              Left _ -> True
              Right _ -> False)
        , check
            "Predicate projector refuses swapped <# case document"
            (case projectPredicatePlan wantEq methodEq docHashA docHashB docLt of
              Left _ -> True
              Right _ -> False)
        , check
            "Predicate projector refuses direct -# document"
            (case projectPredicatePlan wantArith methodArith docHashA docHashB docArith of
              Left _ -> True
              Right _ -> False)
        , check
            "routed Predicate plan holds compare-branch and no arithmetic"
            (maybe False (\p -> hasOp isOLCmp p && hasOp isIfeq p && not (hasOp isIflt p)
              && not (hasOp isOLSub p)) predPlan)
        , check
            "quad refusal names the Predicate lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "Predicate refused" `isInfixOf` why
              Right _ -> False)
        , check
            "Chain projector admits strict chain document"
            (case projectChainPlan wantChain methodChain docHashA docHashB docChain of
              Left _ -> False
              Right _ -> True)
        , check
            "LT projector refuses strict chain document"
            (case projectMvpWorker wantChain methodChain docHashA docHashB docChain of
              Left _ -> True
              Right _ -> False)
        , check
            "Eq projector refuses strict chain document"
            (case projectEqualWorker wantChain methodChain docHashA docHashB docChain of
              Left _ -> True
              Right _ -> False)
        , check
            "Arithmetic projector refuses strict chain document"
            (case projectArithmeticPlan wantChain methodChain docHashA docHashB docChain of
              Left _ -> True
              Right _ -> False)
        , check
            "Predicate projector refuses strict chain document"
            (case projectPredicatePlan wantChain methodChain docHashA docHashB docChain of
              Left _ -> True
              Right _ -> False)
        , check
            "Chain projector refuses actual ==# case document"
            (case projectChainPlan wantEq methodEq docHashA docHashB docEq of
              Left _ -> True
              Right _ -> False)
        , check
            "Chain projector refuses direct -# document"
            (case projectChainPlan wantArith methodArith docHashA docHashB docArith of
              Left _ -> True
              Right _ -> False)
        , check
            "Chain projector refuses direct ==# document"
            (case projectChainPlan wantPred methodPred docHashA docHashB docPred of
              Left _ -> True
              Right _ -> False)
        , check
            "routed Chain plan holds mul-sub chain and no branch"
            (maybe False (\p -> hasOp isOLMul p && hasOp isOLSub p
              && not (hasOp isIfeq p) && not (hasOp isIflt p)) chainPlan)
        , check
            "quint refusal names the Chain lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "Chain refused" `isInfixOf` why
              Right _ -> False)
        , check
            "Negate projector admits direct negate document"
            (case projectNegatePlan wantNeg (toRef methodNeg) docHashA docHashB docNeg of
              Left _ -> False
              Right _ -> True)
        , check
            "LT projector refuses direct negate document"
            (case projectMvpWorker wantNeg methodNeg docHashA docHashB docNeg of
              Left _ -> True
              Right _ -> False)
        , check
            "Eq projector refuses direct negate document"
            (case projectEqualWorker wantNeg methodNeg docHashA docHashB docNeg of
              Left _ -> True
              Right _ -> False)
        , check
            "Arithmetic projector refuses direct negate document"
            (case projectArithmeticPlan wantNeg methodNeg docHashA docHashB docNeg of
              Left _ -> True
              Right _ -> False)
        , check
            "Predicate projector refuses direct negate document"
            (case projectPredicatePlan wantNeg methodNeg docHashA docHashB docNeg of
              Left _ -> True
              Right _ -> False)
        , check
            "Chain projector refuses direct negate document"
            (case projectChainPlan wantNeg methodNeg docHashA docHashB docNeg of
              Left _ -> True
              Right _ -> False)
        , check
            "Negate projector refuses actual ==# case document"
            (case projectNegatePlan wantEq (toRef methodEq) docHashA docHashB docEq of
              Left _ -> True
              Right _ -> False)
        , check
            "Negate projector refuses direct -# document"
            (case projectNegatePlan wantArith (toRef methodArith) docHashA docHashB docArith of
              Left _ -> True
              Right _ -> False)
        , check
            "route refuses negate document on nonzero bank"
            (case routeWorker wantNeg (methodNeg { msBankX = 5 }) docHashA docHashB docNeg of
              Left _ -> True
              Right _ -> False)
        , check
            "routed Negate plan holds sub and no branch"
            (maybe False (\p -> hasOp isOLSub p && not (hasOp isIfeq p) && not (hasOp isIflt p)) negPlan)
        , check
            "sext refusal names the Negate lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "Negate refused" `isInfixOf` why
              Right _ -> False)
        , check
            "Word projector admits direct plusWord# document"
            (case projectWordPlan wantWord methodWord docHashA docHashB docWord of
              Left _ -> False
              Right _ -> True)
        , check
            "LT projector refuses direct plusWord# document"
            (case projectMvpWorker wantWord methodWord docHashA docHashB docWord of
              Left _ -> True
              Right _ -> False)
        , check
            "Eq projector refuses direct plusWord# document"
            (case projectEqualWorker wantWord methodWord docHashA docHashB docWord of
              Left _ -> True
              Right _ -> False)
        , check
            "Arithmetic projector refuses direct plusWord# document"
            (case projectArithmeticPlan wantWord methodWord docHashA docHashB docWord of
              Left _ -> True
              Right _ -> False)
        , check
            "Word projector refuses actual ==# case document"
            (case projectWordPlan wantEq methodEq docHashA docHashB docEq of
              Left _ -> True
              Right _ -> False)
        , check
            "Word projector refuses direct -# document"
            (case projectWordPlan wantArith methodArith docHashA docHashB docArith of
              Left _ -> True
              Right _ -> False)
        , check
            "routed Word plan holds ladd and no branch"
            (maybe False (\p -> hasOp isOLAdd p && not (hasOp isIfeq p) && not (hasOp isIflt p)) wordPlan)
        , check
            "ten-lane refusal names the Word lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "Word refused" `isInfixOf` why
              Right _ -> False)
        , check
            "Complement projector admits direct not# document"
            (case projectWordComplementPlan wantCmpl (toRef methodCmpl) docHashA docHashB docCmpl of
              Left _ -> False
              Right _ -> True)
        , check
            "LT projector refuses direct not# document"
            (case projectMvpWorker wantCmpl methodCmpl docHashA docHashB docCmpl of
              Left _ -> True
              Right _ -> False)
        , check
            "Eq projector refuses direct not# document"
            (case projectEqualWorker wantCmpl methodCmpl docHashA docHashB docCmpl of
              Left _ -> True
              Right _ -> False)
        , check
            "Arithmetic projector refuses direct not# document"
            (case projectArithmeticPlan wantCmpl methodCmpl docHashA docHashB docCmpl of
              Left _ -> True
              Right _ -> False)
        , check
            "Predicate projector refuses direct not# document"
            (case projectPredicatePlan wantCmpl methodCmpl docHashA docHashB docCmpl of
              Left _ -> True
              Right _ -> False)
        , check
            "Chain projector refuses direct not# document"
            (case projectChainPlan wantCmpl methodCmpl docHashA docHashB docCmpl of
              Left _ -> True
              Right _ -> False)
        , check
            "ChainThree projector refuses direct not# document"
            (case projectChainThreePlan wantCmpl methodCmpl docHashA docHashB docCmpl of
              Left _ -> True
              Right _ -> False)
        , check
            "OrderCase projector refuses direct not# document"
            (case projectOrderCasePlan wantCmpl methodCmpl docHashA docHashB docCmpl of
              Left _ -> True
              Right _ -> False)
        , check
            "NeqCase projector refuses direct not# document"
            (case projectNeqCasePlan wantCmpl methodCmpl docHashA docHashB docCmpl of
              Left _ -> True
              Right _ -> False)
        , check
            "Negate projector refuses direct not# document"
            (case projectNegatePlan wantCmpl (toRef methodCmpl) docHashA docHashB docCmpl of
              Left _ -> True
              Right _ -> False)
        , check
            "Word projector refuses direct not# document"
            (case projectWordPlan wantCmpl methodCmpl docHashA docHashB docCmpl of
              Left _ -> True
              Right _ -> False)
        , check
            "Complement projector refuses actual ==# case document"
            (case projectWordComplementPlan wantEq (toRef methodEq) docHashA docHashB docEq of
              Left _ -> True
              Right _ -> False)
        , check
            "Complement projector refuses direct -# document"
            (case projectWordComplementPlan wantArith (toRef methodArith) docHashA docHashB docArith of
              Left _ -> True
              Right _ -> False)
        , check
            "Complement projector refuses direct plusWord# document"
            (case projectWordComplementPlan wantWord (toRef methodWord) docHashA docHashB docWord of
              Left _ -> True
              Right _ -> False)
        , check
            "Complement projector refuses direct negate document"
            (case projectWordComplementPlan wantNeg (toRef methodNeg) docHashA docHashB docNeg of
              Left _ -> True
              Right _ -> False)
        , check
            "route refuses complement document on nonzero bank"
            (case routeWorker wantCmpl (methodCmpl { msBankX = 5 }) docHashA docHashB docCmpl of
              Left _ -> True
              Right _ -> False)
        , check
            "routed Complement plan holds two subs and no branch"
            (maybe False (\p -> length (filter isOLSub (pCode p)) == 2
              && not (hasOp isIfeq p) && not (hasOp isIflt p)) cmplPlan)
        , check
            "eleven-lane refusal names the Complement lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "Complement refused" `isInfixOf` why
              Right _ -> False)
        , check
            "Literal projector admits direct minusWord# literal document"
            (case projectWordLiteralPlan wantLit (toRef methodLit) docHashA docHashB docLit of
              Left _ -> False
              Right _ -> True)
        , check
            "LT projector refuses direct literal document"
            (case projectMvpWorker wantLit methodLit docHashA docHashB docLit of
              Left _ -> True
              Right _ -> False)
        , check
            "Eq projector refuses direct literal document"
            (case projectEqualWorker wantLit methodLit docHashA docHashB docLit of
              Left _ -> True
              Right _ -> False)
        , check
            "Arithmetic projector refuses direct literal document"
            (case projectArithmeticPlan wantLit methodLit docHashA docHashB docLit of
              Left _ -> True
              Right _ -> False)
        , check
            "Predicate projector refuses direct literal document"
            (case projectPredicatePlan wantLit methodLit docHashA docHashB docLit of
              Left _ -> True
              Right _ -> False)
        , check
            "Chain projector refuses direct literal document"
            (case projectChainPlan wantLit methodLit docHashA docHashB docLit of
              Left _ -> True
              Right _ -> False)
        , check
            "ChainThree projector refuses direct literal document"
            (case projectChainThreePlan wantLit methodLit docHashA docHashB docLit of
              Left _ -> True
              Right _ -> False)
        , check
            "OrderCase projector refuses direct literal document"
            (case projectOrderCasePlan wantLit methodLit docHashA docHashB docLit of
              Left _ -> True
              Right _ -> False)
        , check
            "NeqCase projector refuses direct literal document"
            (case projectNeqCasePlan wantLit methodLit docHashA docHashB docLit of
              Left _ -> True
              Right _ -> False)
        , check
            "Negate projector refuses direct literal document"
            (case projectNegatePlan wantLit (toRef methodLit) docHashA docHashB docLit of
              Left _ -> True
              Right _ -> False)
        , check
            "Word projector refuses direct literal document"
            (case projectWordPlan wantLit methodLit docHashA docHashB docLit of
              Left _ -> True
              Right _ -> False)
        , check
            "Complement projector refuses direct literal document"
            (case projectWordComplementPlan wantLit (toRef methodLit) docHashA docHashB docLit of
              Left _ -> True
              Right _ -> False)
        , check
            "Literal projector refuses actual ==# case document"
            (case projectWordLiteralPlan wantEq (toRef methodEq) docHashA docHashB docEq of
              Left _ -> True
              Right _ -> False)
        , check
            "Literal projector refuses direct -# document"
            (case projectWordLiteralPlan wantArith (toRef methodArith) docHashA docHashB docArith of
              Left _ -> True
              Right _ -> False)
        , check
            "Literal projector refuses var-only plusWord# document"
            (case projectWordLiteralPlan wantWord (toRef methodWord) docHashA docHashB docWord of
              Left _ -> True
              Right _ -> False)
        , check
            "Literal projector refuses direct negate document"
            (case projectWordLiteralPlan wantNeg (toRef methodNeg) docHashA docHashB docNeg of
              Left _ -> True
              Right _ -> False)
        , check
            "Literal projector refuses direct not# document"
            (case projectWordLiteralPlan wantCmpl (toRef methodCmpl) docHashA docHashB docCmpl of
              Left _ -> True
              Right _ -> False)
        , check
            "route refuses literal document on nonzero bank"
            (case routeWorker wantLit (methodLit { msBankX = 5 }) docHashA docHashB docLit of
              Left _ -> True
              Right _ -> False)
        , check
            "routed Literal plan holds sub and ldc with no branch"
            (maybe False (\p -> hasOp isOLSub p && hasOp isOLdcLong p
              && not (hasOp isIfeq p) && not (hasOp isIflt p)) litPlan)
        , check
            "twelve-lane refusal names the Literal lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "Literal refused" `isInfixOf` why
              Right _ -> False)
        , check
            "Word2Int projector admits direct word2Int# document"
            (case projectWord2IntPlan wantW2I (toRef methodW2I) docHashA docHashB docW2I of
              Left _ -> False
              Right _ -> True)
        , check
            "LT projector refuses direct word2Int# document"
            (case projectMvpWorker wantW2I methodW2I docHashA docHashB docW2I of
              Left _ -> True
              Right _ -> False)
        , check
            "Eq projector refuses direct word2Int# document"
            (case projectEqualWorker wantW2I methodW2I docHashA docHashB docW2I of
              Left _ -> True
              Right _ -> False)
        , check
            "Arithmetic projector refuses direct word2Int# document"
            (case projectArithmeticPlan wantW2I methodW2I docHashA docHashB docW2I of
              Left _ -> True
              Right _ -> False)
        , check
            "Predicate projector refuses direct word2Int# document"
            (case projectPredicatePlan wantW2I methodW2I docHashA docHashB docW2I of
              Left _ -> True
              Right _ -> False)
        , check
            "Chain projector refuses direct word2Int# document"
            (case projectChainPlan wantW2I methodW2I docHashA docHashB docW2I of
              Left _ -> True
              Right _ -> False)
        , check
            "ChainThree projector refuses direct word2Int# document"
            (case projectChainThreePlan wantW2I methodW2I docHashA docHashB docW2I of
              Left _ -> True
              Right _ -> False)
        , check
            "OrderCase projector refuses direct word2Int# document"
            (case projectOrderCasePlan wantW2I methodW2I docHashA docHashB docW2I of
              Left _ -> True
              Right _ -> False)
        , check
            "NeqCase projector refuses direct word2Int# document"
            (case projectNeqCasePlan wantW2I methodW2I docHashA docHashB docW2I of
              Left _ -> True
              Right _ -> False)
        , check
            "Negate projector refuses direct word2Int# document"
            (case projectNegatePlan wantW2I (toRef methodW2I) docHashA docHashB docW2I of
              Left _ -> True
              Right _ -> False)
        , check
            "Word projector refuses direct word2Int# document"
            (case projectWordPlan wantW2I methodW2I docHashA docHashB docW2I of
              Left _ -> True
              Right _ -> False)
        , check
            "Complement projector refuses direct word2Int# document"
            (case projectWordComplementPlan wantW2I (toRef methodW2I) docHashA docHashB docW2I of
              Left _ -> True
              Right _ -> False)
        , check
            "Literal projector refuses direct word2Int# document"
            (case projectWordLiteralPlan wantW2I (toRef methodW2I) docHashA docHashB docW2I of
              Left _ -> True
              Right _ -> False)
        , check
            "Word2Int projector refuses actual ==# case document"
            (case projectWord2IntPlan wantEq (toRef methodEq) docHashA docHashB docEq of
              Left _ -> True
              Right _ -> False)
        , check
            "Word2Int projector refuses direct -# document"
            (case projectWord2IntPlan wantArith (toRef methodArith) docHashA docHashB docArith of
              Left _ -> True
              Right _ -> False)
        , check
            "Word2Int projector refuses direct plusWord# document"
            (case projectWord2IntPlan wantWord (toRef methodWord) docHashA docHashB docWord of
              Left _ -> True
              Right _ -> False)
        , check
            "Word2Int projector refuses direct negate document"
            (case projectWord2IntPlan wantNeg (toRef methodNeg) docHashA docHashB docNeg of
              Left _ -> True
              Right _ -> False)
        , check
            "Word2Int projector refuses direct not# document"
            (case projectWord2IntPlan wantCmpl (toRef methodCmpl) docHashA docHashB docCmpl of
              Left _ -> True
              Right _ -> False)
        , check
            "Word2Int projector refuses literal document"
            (case projectWord2IntPlan wantLit (toRef methodLit) docHashA docHashB docLit of
              Left _ -> True
              Right _ -> False)
        , check
            "Word2Int projector refuses reverse int2Word# document"
            (case projectWord2IntPlan wantI2W (toRef methodI2W) docHashA docHashB docI2W of
              Left _ -> True
              Right _ -> False)
        , check
            "route refuses word2Int document on nonzero bank"
            (case routeWorker wantW2I (methodW2I { msBankX = 5 }) docHashA docHashB docW2I of
              Left _ -> True
              Right _ -> False)
        , check
            "routed Word2Int plan is traffic-only with no branch"
            (maybe False (\p -> not (hasOp isOLAdd p) && not (hasOp isOLSub p)
              && not (hasOp isOLMul p) && not (hasOp isOLCmp p)
              && not (hasOp isOLdcLong p) && not (hasOp isIfeq p)
              && not (hasOp isIflt p)) w2iPlan)
        , check
            "Int2Word projector admits direct int2Word# document"
            (case projectInt2WordPlan wantI2W (toRef methodI2W) docHashA docHashB docI2W of
              Left _ -> False
              Right _ -> True)
        , check
            "LT projector refuses direct int2Word# document"
            (case projectMvpWorker wantI2W methodI2W docHashA docHashB docI2W of
              Left _ -> True
              Right _ -> False)
        , check
            "Eq projector refuses direct int2Word# document"
            (case projectEqualWorker wantI2W methodI2W docHashA docHashB docI2W of
              Left _ -> True
              Right _ -> False)
        , check
            "Arithmetic projector refuses direct int2Word# document"
            (case projectArithmeticPlan wantI2W methodI2W docHashA docHashB docI2W of
              Left _ -> True
              Right _ -> False)
        , check
            "Predicate projector refuses direct int2Word# document"
            (case projectPredicatePlan wantI2W methodI2W docHashA docHashB docI2W of
              Left _ -> True
              Right _ -> False)
        , check
            "Chain projector refuses direct int2Word# document"
            (case projectChainPlan wantI2W methodI2W docHashA docHashB docI2W of
              Left _ -> True
              Right _ -> False)
        , check
            "ChainThree projector refuses direct int2Word# document"
            (case projectChainThreePlan wantI2W methodI2W docHashA docHashB docI2W of
              Left _ -> True
              Right _ -> False)
        , check
            "OrderCase projector refuses direct int2Word# document"
            (case projectOrderCasePlan wantI2W methodI2W docHashA docHashB docI2W of
              Left _ -> True
              Right _ -> False)
        , check
            "NeqCase projector refuses direct int2Word# document"
            (case projectNeqCasePlan wantI2W methodI2W docHashA docHashB docI2W of
              Left _ -> True
              Right _ -> False)
        , check
            "Negate projector refuses direct int2Word# document"
            (case projectNegatePlan wantI2W (toRef methodI2W) docHashA docHashB docI2W of
              Left _ -> True
              Right _ -> False)
        , check
            "Word projector refuses direct int2Word# document"
            (case projectWordPlan wantI2W methodI2W docHashA docHashB docI2W of
              Left _ -> True
              Right _ -> False)
        , check
            "Complement projector refuses direct int2Word# document"
            (case projectWordComplementPlan wantI2W (toRef methodI2W) docHashA docHashB docI2W of
              Left _ -> True
              Right _ -> False)
        , check
            "Literal projector refuses direct int2Word# document"
            (case projectWordLiteralPlan wantI2W (toRef methodI2W) docHashA docHashB docI2W of
              Left _ -> True
              Right _ -> False)
        , check
            "Int2Word projector refuses actual ==# case document"
            (case projectInt2WordPlan wantEq (toRef methodEq) docHashA docHashB docEq of
              Left _ -> True
              Right _ -> False)
        , check
            "Int2Word projector refuses direct -# document"
            (case projectInt2WordPlan wantArith (toRef methodArith) docHashA docHashB docArith of
              Left _ -> True
              Right _ -> False)
        , check
            "Int2Word projector refuses direct plusWord# document"
            (case projectInt2WordPlan wantWord (toRef methodWord) docHashA docHashB docWord of
              Left _ -> True
              Right _ -> False)
        , check
            "Int2Word projector refuses direct negate document"
            (case projectInt2WordPlan wantNeg (toRef methodNeg) docHashA docHashB docNeg of
              Left _ -> True
              Right _ -> False)
        , check
            "Int2Word projector refuses direct not# document"
            (case projectInt2WordPlan wantCmpl (toRef methodCmpl) docHashA docHashB docCmpl of
              Left _ -> True
              Right _ -> False)
        , check
            "Int2Word projector refuses literal document"
            (case projectInt2WordPlan wantLit (toRef methodLit) docHashA docHashB docLit of
              Left _ -> True
              Right _ -> False)
        , check
            "Int2Word projector refuses reverse word2Int# document"
            (case projectInt2WordPlan wantW2I (toRef methodW2I) docHashA docHashB docW2I of
              Left _ -> True
              Right _ -> False)
        , check
            "route refuses int2Word document on nonzero bank"
            (case routeWorker wantI2W (methodI2W { msBankX = 5 }) docHashA docHashB docI2W of
              Left _ -> True
              Right _ -> False)
        , check
            "routed Int2Word plan is traffic-only with no branch"
            (maybe False (\p -> not (hasOp isOLAdd p) && not (hasOp isOLSub p)
              && not (hasOp isOLMul p) && not (hasOp isOLCmp p)
              && not (hasOp isOLdcLong p) && not (hasOp isIfeq p)
              && not (hasOp isIflt p)) i2wPlan)
        , check
            "fourteen-lane refusal names the Word2Int lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "Word2Int refused" `isInfixOf` why
              Right _ -> False)
        , check
            "fourteen-lane refusal names the Int2Word lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "Int2Word refused" `isInfixOf` why
              Right _ -> False)
        , check
            "WordBit projector admits direct and# document"
            (case projectWordBitPlan wantBit methodBit docHashA docHashB docBit of
              Left _ -> False
              Right _ -> True)
        , check
            "LT projector refuses direct and# document"
            (case projectMvpWorker wantBit methodBit docHashA docHashB docBit of
              Left _ -> True
              Right _ -> False)
        , check
            "Eq projector refuses direct and# document"
            (case projectEqualWorker wantBit methodBit docHashA docHashB docBit of
              Left _ -> True
              Right _ -> False)
        , check
            "Arithmetic projector refuses direct and# document"
            (case projectArithmeticPlan wantBit methodBit docHashA docHashB docBit of
              Left _ -> True
              Right _ -> False)
        , check
            "Predicate projector refuses direct and# document"
            (case projectPredicatePlan wantBit methodBit docHashA docHashB docBit of
              Left _ -> True
              Right _ -> False)
        , check
            "Chain projector refuses direct and# document"
            (case projectChainPlan wantBit methodBit docHashA docHashB docBit of
              Left _ -> True
              Right _ -> False)
        , check
            "ChainThree projector refuses direct and# document"
            (case projectChainThreePlan wantBit methodBit docHashA docHashB docBit of
              Left _ -> True
              Right _ -> False)
        , check
            "OrderCase projector refuses direct and# document"
            (case projectOrderCasePlan wantBit methodBit docHashA docHashB docBit of
              Left _ -> True
              Right _ -> False)
        , check
            "NeqCase projector refuses direct and# document"
            (case projectNeqCasePlan wantBit methodBit docHashA docHashB docBit of
              Left _ -> True
              Right _ -> False)
        , check
            "Negate projector refuses direct and# document"
            (case projectNegatePlan wantBit (toRef methodBit) docHashA docHashB docBit of
              Left _ -> True
              Right _ -> False)
        , check
            "Word projector refuses direct and# document"
            (case projectWordPlan wantBit methodBit docHashA docHashB docBit of
              Left _ -> True
              Right _ -> False)
        , check
            "Complement projector refuses direct and# document"
            (case projectWordComplementPlan wantBit (toRef methodBit) docHashA docHashB docBit of
              Left _ -> True
              Right _ -> False)
        , check
            "Literal projector refuses direct and# document"
            (case projectWordLiteralPlan wantBit (toRef methodBit) docHashA docHashB docBit of
              Left _ -> True
              Right _ -> False)
        , check
            "Word2Int projector refuses direct and# document"
            (case projectWord2IntPlan wantBit (toRef methodBit) docHashA docHashB docBit of
              Left _ -> True
              Right _ -> False)
        , check
            "Int2Word projector refuses direct and# document"
            (case projectInt2WordPlan wantBit (toRef methodBit) docHashA docHashB docBit of
              Left _ -> True
              Right _ -> False)
        , check
            "WordBit projector refuses actual ==# case document"
            (case projectWordBitPlan wantEq methodEq docHashA docHashB docEq of
              Left _ -> True
              Right _ -> False)
        , check
            "WordBit projector refuses direct -# document"
            (case projectWordBitPlan wantArith methodArith docHashA docHashB docArith of
              Left _ -> True
              Right _ -> False)
        , check
            "WordBit projector refuses direct plusWord# document"
            (case projectWordBitPlan wantWord methodWord docHashA docHashB docWord of
              Left _ -> True
              Right _ -> False)
        , check
            "WordBit projector refuses direct negate document"
            (case projectWordBitPlan wantNeg methodNeg docHashA docHashB docNeg of
              Left _ -> True
              Right _ -> False)
        , check
            "WordBit projector refuses direct not# document"
            (case projectWordBitPlan wantCmpl methodCmpl docHashA docHashB docCmpl of
              Left _ -> True
              Right _ -> False)
        , check
            "WordBit projector refuses literal document"
            (case projectWordBitPlan wantLit methodLit docHashA docHashB docLit of
              Left _ -> True
              Right _ -> False)
        , check
            "WordBit projector refuses direct word2Int# document"
            (case projectWordBitPlan wantW2I methodW2I docHashA docHashB docW2I of
              Left _ -> True
              Right _ -> False)
        , check
            "WordBit projector refuses direct int2Word# document"
            (case projectWordBitPlan wantI2W methodI2W docHashA docHashB docI2W of
              Left _ -> True
              Right _ -> False)
        , check
            "WordBit projector refuses bit-literal document"
            (case projectWordBitPlan wantBitLit methodBitLit docHashA docHashB docBitLit of
              Left _ -> True
              Right _ -> False)
        , check
            "routed WordBit plan holds land and no branch"
            (maybe False (\p -> hasOp isOLAnd p && not (hasOp isIfeq p) && not (hasOp isIflt p)) bitPlan)
        , check
            "fifteen-lane refusal names the WordBit lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "Bit refused" `isInfixOf` why
              Right _ -> False)
        , check
            "WordBitLiteral projector admits direct and#-with-literal document"
            (case projectWordBitLiteralPlan wantBitLit (toRef methodBitLit) docHashA docHashB docBitLit of
              Left _ -> False
              Right _ -> True)
        , check
            "LT projector refuses direct and#-with-literal document"
            (case projectMvpWorker wantBitLit methodBitLit docHashA docHashB docBitLit of
              Left _ -> True
              Right _ -> False)
        , check
            "Eq projector refuses direct and#-with-literal document"
            (case projectEqualWorker wantBitLit methodBitLit docHashA docHashB docBitLit of
              Left _ -> True
              Right _ -> False)
        , check
            "Arithmetic projector refuses direct and#-with-literal document"
            (case projectArithmeticPlan wantBitLit methodBitLit docHashA docHashB docBitLit of
              Left _ -> True
              Right _ -> False)
        , check
            "Predicate projector refuses direct and#-with-literal document"
            (case projectPredicatePlan wantBitLit methodBitLit docHashA docHashB docBitLit of
              Left _ -> True
              Right _ -> False)
        , check
            "Chain projector refuses direct and#-with-literal document"
            (case projectChainPlan wantBitLit methodBitLit docHashA docHashB docBitLit of
              Left _ -> True
              Right _ -> False)
        , check
            "ChainThree projector refuses direct and#-with-literal document"
            (case projectChainThreePlan wantBitLit methodBitLit docHashA docHashB docBitLit of
              Left _ -> True
              Right _ -> False)
        , check
            "OrderCase projector refuses direct and#-with-literal document"
            (case projectOrderCasePlan wantBitLit methodBitLit docHashA docHashB docBitLit of
              Left _ -> True
              Right _ -> False)
        , check
            "NeqCase projector refuses direct and#-with-literal document"
            (case projectNeqCasePlan wantBitLit methodBitLit docHashA docHashB docBitLit of
              Left _ -> True
              Right _ -> False)
        , check
            "Negate projector refuses direct and#-with-literal document"
            (case projectNegatePlan wantBitLit (toRef methodBitLit) docHashA docHashB docBitLit of
              Left _ -> True
              Right _ -> False)
        , check
            "Word projector refuses direct and#-with-literal document"
            (case projectWordPlan wantBitLit methodBitLit docHashA docHashB docBitLit of
              Left _ -> True
              Right _ -> False)
        , check
            "Complement projector refuses direct and#-with-literal document"
            (case projectWordComplementPlan wantBitLit (toRef methodBitLit) docHashA docHashB docBitLit of
              Left _ -> True
              Right _ -> False)
        , check
            "Literal projector refuses direct and#-with-literal document"
            (case projectWordLiteralPlan wantBitLit (toRef methodBitLit) docHashA docHashB docBitLit of
              Left _ -> True
              Right _ -> False)
        , check
            "Word2Int projector refuses direct and#-with-literal document"
            (case projectWord2IntPlan wantBitLit (toRef methodBitLit) docHashA docHashB docBitLit of
              Left _ -> True
              Right _ -> False)
        , check
            "Int2Word projector refuses direct and#-with-literal document"
            (case projectInt2WordPlan wantBitLit (toRef methodBitLit) docHashA docHashB docBitLit of
              Left _ -> True
              Right _ -> False)
        , check
            "WordBit projector refuses direct and#-with-literal document"
            (case projectWordBitPlan wantBitLit methodBitLit docHashA docHashB docBitLit of
              Left _ -> True
              Right _ -> False)
        , check
            "WordBitLiteral projector refuses actual ==# case document"
            (case projectWordBitLiteralPlan wantEq (toRef methodEq) docHashA docHashB docEq of
              Left _ -> True
              Right _ -> False)
        , check
            "WordBitLiteral projector refuses direct -# document"
            (case projectWordBitLiteralPlan wantArith (toRef methodArith) docHashA docHashB docArith of
              Left _ -> True
              Right _ -> False)
        , check
            "WordBitLiteral projector refuses direct plusWord# document"
            (case projectWordBitLiteralPlan wantWord (toRef methodWord) docHashA docHashB docWord of
              Left _ -> True
              Right _ -> False)
        , check
            "WordBitLiteral projector refuses direct negate document"
            (case projectWordBitLiteralPlan wantNeg (toRef methodNeg) docHashA docHashB docNeg of
              Left _ -> True
              Right _ -> False)
        , check
            "WordBitLiteral projector refuses direct not# document"
            (case projectWordBitLiteralPlan wantCmpl (toRef methodCmpl) docHashA docHashB docCmpl of
              Left _ -> True
              Right _ -> False)
        , check
            "WordBitLiteral projector refuses literal document"
            (case projectWordBitLiteralPlan wantLit (toRef methodLit) docHashA docHashB docLit of
              Left _ -> True
              Right _ -> False)
        , check
            "WordBitLiteral projector refuses direct word2Int# document"
            (case projectWordBitLiteralPlan wantW2I (toRef methodW2I) docHashA docHashB docW2I of
              Left _ -> True
              Right _ -> False)
        , check
            "WordBitLiteral projector refuses direct int2Word# document"
            (case projectWordBitLiteralPlan wantI2W (toRef methodI2W) docHashA docHashB docI2W of
              Left _ -> True
              Right _ -> False)
        , check
            "WordBitLiteral projector refuses two-formal bit document"
            (case projectWordBitLiteralPlan wantBit (toRef methodBit) docHashA docHashB docBit of
              Left _ -> True
              Right _ -> False)
        , check
            "routed WordBitLiteral plan holds land and ldc with no branch"
            (maybe False (\p -> hasOp isOLAnd p && hasOp isOLdcLong p
              && not (hasOp isIfeq p) && not (hasOp isIflt p)) bitLitPlan)
        , check
            "route refuses bitliteral document on nonzero bank"
            (case routeWorker wantBitLit (methodBitLit { msBankX = 5 }) docHashA docHashB docBitLit of
              Left _ -> True
              Right _ -> False)
        , check
            "sixteen-lane refusal names the BitLiteral lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "BitLiteral refused" `isInfixOf` why
              Right _ -> False)
        , check
            "IntBit projector admits direct andI# document"
            (case projectIntBitPlan wantIntBit methodIntBit docHashA docHashB docIntBit of
              Left _ -> False
              Right _ -> True)
        , check
            "IntBitLiteral projector refuses direct andI# document"
            (case projectIntBitLiteralPlan wantIntBit (toRef methodIntBit) docHashA docHashB docIntBit of
              Left _ -> True
              Right _ -> False)
        , check
            "Int64ToInt projector refuses direct andI# document"
            (case projectInt64ToIntPlan wantIntBit (toRef methodIntBit) docHashA docHashB docIntBit of
              Left _ -> True
              Right _ -> False)
        , check
            "IntShiftLiteral projector refuses direct andI# document"
            (case projectIntShiftLiteralPlan wantIntBit (toRef methodIntBit) docHashA docHashB docIntBit of
              Left _ -> True
              Right _ -> False)
        , check
            "Arithmetic projector refuses direct andI# document"
            (case projectArithmeticPlan wantIntBit methodIntBit docHashA docHashB docIntBit of
              Left _ -> True
              Right _ -> False)
        , check
            "WordBit projector refuses direct andI# document"
            (case projectWordBitPlan wantIntBit methodIntBit docHashA docHashB docIntBit of
              Left _ -> True
              Right _ -> False)
        , check
            "routed IntBit plan holds land and no branch"
            (maybe False (\p -> hasOp isOLAnd p && not (hasOp isIfeq p) && not (hasOp isIflt p)) intBitPlan)
        , check
            "route refuses IntBit document on off-pair banks"
            (case routeWorker wantIntBit (methodIntBit { msBankX = 5 }) docHashA docHashB docIntBit of
              Left _ -> True
              Right _ -> False)
        , check
            "IntBitLiteral projector admits direct andI#-with-literal document"
            (case projectIntBitLiteralPlan wantIntBitLit (toRef methodIntBitLit) docHashA docHashB docIntBitLit of
              Left _ -> False
              Right _ -> True)
        , check
            "IntBit projector refuses direct andI#-with-literal document"
            (case projectIntBitPlan wantIntBitLit methodIntBitLit docHashA docHashB docIntBitLit of
              Left _ -> True
              Right _ -> False)
        , check
            "Int64ToInt projector refuses direct andI#-with-literal document"
            (case projectInt64ToIntPlan wantIntBitLit (toRef methodIntBitLit) docHashA docHashB docIntBitLit of
              Left _ -> True
              Right _ -> False)
        , check
            "IntShiftLiteral projector refuses direct andI#-with-literal document"
            (case projectIntShiftLiteralPlan wantIntBitLit (toRef methodIntBitLit) docHashA docHashB docIntBitLit of
              Left _ -> True
              Right _ -> False)
        , check
            "Arithmetic projector refuses direct andI#-with-literal document"
            (case projectArithmeticPlan wantIntBitLit methodIntBitLit docHashA docHashB docIntBitLit of
              Left _ -> True
              Right _ -> False)
        , check
            "WordBitLiteral projector refuses direct andI#-with-literal document"
            (case projectWordBitLiteralPlan wantIntBitLit (toRef methodIntBitLit) docHashA docHashB docIntBitLit of
              Left _ -> True
              Right _ -> False)
        , check
            "routed IntBitLiteral plan holds land and ldc with no branch"
            (maybe False (\p -> hasOp isOLAnd p && hasOp isOLdcLong p
              && not (hasOp isIfeq p) && not (hasOp isIflt p)) intBitLitPlan)
        , check
            "route refuses intbitliteral document on nonzero bank"
            (case routeWorker wantIntBitLit (methodIntBitLit { msBankX = 5 }) docHashA docHashB docIntBitLit of
              Left _ -> True
              Right _ -> False)
        , check
            "Int64ToInt projector admits direct int64ToInt# document"
            (case projectInt64ToIntPlan wantInt64 (toRef methodInt64) docHashA docHashB docInt64 of
              Left _ -> False
              Right _ -> True)
        , check
            "IntBit projector refuses direct int64ToInt# document"
            (case projectIntBitPlan wantInt64 methodInt64 docHashA docHashB docInt64 of
              Left _ -> True
              Right _ -> False)
        , check
            "IntBitLiteral projector refuses direct int64ToInt# document"
            (case projectIntBitLiteralPlan wantInt64 (toRef methodInt64) docHashA docHashB docInt64 of
              Left _ -> True
              Right _ -> False)
        , check
            "IntShiftLiteral projector refuses direct int64ToInt# document"
            (case projectIntShiftLiteralPlan wantInt64 (toRef methodInt64) docHashA docHashB docInt64 of
              Left _ -> True
              Right _ -> False)
        , check
            "Word2Int projector refuses direct int64ToInt# document"
            (case projectWord2IntPlan wantInt64 (toRef methodInt64) docHashA docHashB docInt64 of
              Left _ -> True
              Right _ -> False)
        , check
            "Int2Word projector refuses direct int64ToInt# document"
            (case projectInt2WordPlan wantInt64 (toRef methodInt64) docHashA docHashB docInt64 of
              Left _ -> True
              Right _ -> False)
        , check
            "routed Int64ToInt plan holds no arithmetic and no branch"
            (maybe False (\p -> not (hasOp isOLAdd p) && not (hasOp isOLSub p) && not (hasOp isOLMul p)
              && not (hasOp isIfeq p) && not (hasOp isIflt p)) int64Plan)
        , check
            "route refuses int64toint document on nonzero bank"
            (case routeWorker wantInt64 (methodInt64 { msBankX = 5 }) docHashA docHashB docInt64 of
              Left _ -> True
              Right _ -> False)
        , check
            "IntShiftLiteral projector admits direct uncheckedIShiftL# document"
            (case projectIntShiftLiteralPlan wantIntShift (toRef methodIntShift) docHashA docHashB docIntShift of
              Left _ -> False
              Right _ -> True)
        , check
            "IntBit projector refuses direct uncheckedIShiftL# document"
            (case projectIntBitPlan wantIntShift methodIntShift docHashA docHashB docIntShift of
              Left _ -> True
              Right _ -> False)
        , check
            "IntBitLiteral projector refuses direct uncheckedIShiftL# document"
            (case projectIntBitLiteralPlan wantIntShift (toRef methodIntShift) docHashA docHashB docIntShift of
              Left _ -> True
              Right _ -> False)
        , check
            "Int64ToInt projector refuses direct uncheckedIShiftL# document"
            (case projectInt64ToIntPlan wantIntShift (toRef methodIntShift) docHashA docHashB docIntShift of
              Left _ -> True
              Right _ -> False)
        , check
            "Arithmetic projector refuses direct uncheckedIShiftL# document"
            (case projectArithmeticPlan wantIntShift methodIntShift docHashA docHashB docIntShift of
              Left _ -> True
              Right _ -> False)
        , check
            "routed IntShiftLiteral plan holds lshl and count with no branch"
            (maybe False (\p -> hasOp isOLShl p && OLdcInt 3 `elem` pCode p
              && not (hasOp isIfeq p) && not (hasOp isIflt p)) intShiftPlan)
        , check
            "route refuses intshiftliteral document on nonzero bank"
            (case routeWorker wantIntShift (methodIntShift { msBankX = 5 }) docHashA docHashB docIntShift of
              Left _ -> True
              Right _ -> False)
        , check
            "twenty-lane refusal names the IntBit lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "IntBit refused" `isInfixOf` why
              Right _ -> False)
        , check
            "twenty-lane refusal names the IntBitLiteral lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "IntBitLiteral refused" `isInfixOf` why
              Right _ -> False)
        , check
            "twenty-lane refusal names the Int64ToInt lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "Int64ToInt refused" `isInfixOf` why
              Right _ -> False)
        , check
            "twenty-lane refusal names the IntShiftLiteral lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "IntShiftLiteral refused" `isInfixOf` why
              Right _ -> False)
        , check
            "WordShiftLiteral projector admits direct uncheckedShiftL# document"
            (case projectWordShiftLiteralPlan wantWordShift (toRef methodWordShift) docHashA docHashB docWordShift of
              Left _ -> False
              Right _ -> True)
        , check
            "IntBit projector refuses direct uncheckedShiftL# document"
            (case projectIntBitPlan wantWordShift methodWordShift docHashA docHashB docWordShift of
              Left _ -> True
              Right _ -> False)
        , check
            "IntBitLiteral projector refuses direct uncheckedShiftL# document"
            (case projectIntBitLiteralPlan wantWordShift (toRef methodWordShift) docHashA docHashB docWordShift of
              Left _ -> True
              Right _ -> False)
        , check
            "IntShiftLiteral projector refuses direct uncheckedShiftL# document"
            (case projectIntShiftLiteralPlan wantWordShift (toRef methodWordShift) docHashA docHashB docWordShift of
              Left _ -> True
              Right _ -> False)
        , check
            "WordBit projector refuses direct uncheckedShiftL# document"
            (case projectWordBitPlan wantWordShift methodWordShift docHashA docHashB docWordShift of
              Left _ -> True
              Right _ -> False)
        , check
            "Arithmetic projector refuses direct uncheckedShiftL# document"
            (case projectArithmeticPlan wantWordShift methodWordShift docHashA docHashB docWordShift of
              Left _ -> True
              Right _ -> False)
        , check
            "routed WordShiftLiteral plan holds lshl and count with no branch"
            (maybe False (\p -> hasOp isOLShl p && OLdcInt 3 `elem` pCode p
              && not (hasOp isIfeq p) && not (hasOp isIflt p)) wordShiftPlan)
        , check
            "route refuses wordshiftliteral document on nonzero bank"
            (case routeWorker wantWordShift (methodWordShift { msBankX = 5 }) docHashA docHashB docWordShift of
              Left _ -> True
              Right _ -> False)
        , check
            "twenty-one-lane refusal names the WordShiftLiteral lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "WordShiftLiteral refused" `isInfixOf` why
              Right _ -> False)
        , check
            "WordEquality projector admits direct eqWord# document"
            (case projectWordEqualityPlan wantWordEq methodWordEq docHashA docHashB docWordEq of
              Left _ -> False
              Right _ -> True)
        , check
            "WordOrder projector refuses direct eqWord# document"
            (case projectWordOrderPlan wantWordEq methodWordEq docHashA docHashB docWordEq of
              Left _ -> True
              Right _ -> False)
        , check
            "IntBit projector refuses direct eqWord# document"
            (case projectIntBitPlan wantWordEq methodWordEq docHashA docHashB docWordEq of
              Left _ -> True
              Right _ -> False)
        , check
            "WordProject projector refuses direct eqWord# document"
            (case projectWordPlan wantWordEq methodWordEq docHashA docHashB docWordEq of
              Left _ -> True
              Right _ -> False)
        , check
            "EqualProject projector refuses direct eqWord# document"
            (case projectEqualWorker wantWordEq methodWordEq docHashA docHashB docWordEq of
              Left _ -> True
              Right _ -> False)
        , check
            "routed WordEquality plan holds lcmp and ifeq"
            (maybe False (\p -> hasOp isOLCmp p && hasOp isIfeq p
              && not (hasOp isIflt p)) wordEqPlan)
        , check
            "route refuses WordEquality document on off-pair banks"
            (case routeWorker wantWordEq (methodWordEq { msBankX = 5 }) docHashA docHashB docWordEq of
              Left _ -> True
              Right _ -> False)
        , check
            "WordOrder projector admits direct ltWord# document"
            (case projectWordOrderPlan wantWordOrd methodWordOrd docHashA docHashB docWordOrd of
              Left _ -> False
              Right _ -> True)
        , check
            "WordEquality projector refuses direct ltWord# document"
            (case projectWordEqualityPlan wantWordOrd methodWordOrd docHashA docHashB docWordOrd of
              Left _ -> True
              Right _ -> False)
        , check
            "IntBit projector refuses direct ltWord# document"
            (case projectIntBitPlan wantWordOrd methodWordOrd docHashA docHashB docWordOrd of
              Left _ -> True
              Right _ -> False)
        , check
            "WordProject projector refuses direct ltWord# document"
            (case projectWordPlan wantWordOrd methodWordOrd docHashA docHashB docWordOrd of
              Left _ -> True
              Right _ -> False)
        , check
            "OrderCase projector refuses direct ltWord# document"
            (case projectOrderCasePlan wantWordOrd methodWordOrd docHashA docHashB docWordOrd of
              Left _ -> True
              Right _ -> False)
        , check
            "routed WordOrder plan holds lcmp and iflt"
            (maybe False (\p -> hasOp isOLCmp p && hasOp isIflt p
              && not (hasOp isIfeq p)) wordOrdPlan)
        , check
            "route refuses WordOrder document on off-pair banks"
            (case routeWorker wantWordOrd (methodWordOrd { msBankX = 5 }) docHashA docHashB docWordOrd of
              Left _ -> True
              Right _ -> False)
        , check
            "twenty-two-lane refusal names the WordEquality lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "WordEquality refused" `isInfixOf` why
              Right _ -> False)
        , check
            "twenty-three-lane refusal names the WordOrder lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "WordOrder refused" `isInfixOf` why
              Right _ -> False)
        , check
            "IntArithmeticLiteral projector admits direct +# document"
            (case projectIntArithmeticLiteralPlan wantArithLit (toRef methodArithLit) docHashA docHashB docArithLit of
              Left _ -> False
              Right _ -> True)
        , check
            "Arithmetic projector refuses direct +#-with-literal document"
            (case projectArithmeticPlan wantArithLit methodArithLit docHashA docHashB docArithLit of
              Left _ -> True
              Right _ -> False)
        , check
            "IntBit projector refuses direct +#-with-literal document"
            (case projectIntBitPlan wantArithLit methodArithLit docHashA docHashB docArithLit of
              Left _ -> True
              Right _ -> False)
        , check
            "IntBitLiteral projector refuses direct +# document"
            (case projectIntBitLiteralPlan wantArithLit (toRef methodArithLit) docHashA docHashB docArithLit of
              Left _ -> True
              Right _ -> False)
        , check
            "IntArithmeticLiteral projector refuses direct two-formal -# document"
            (case projectIntArithmeticLiteralPlan wantArith (toRef methodArith) docHashA docHashB docArith of
              Left _ -> True
              Right _ -> False)
        , check
            "IntArithmeticLiteral projector refuses direct andI#-with-literal document"
            (case projectIntArithmeticLiteralPlan wantIntBitLit (toRef methodIntBitLit) docHashA docHashB docIntBitLit of
              Left _ -> True
              Right _ -> False)
        , check
            "routed IntArithmeticLiteral plan holds ladd and literal with no branch"
            (maybe False (\p -> hasOp isOLAdd p && OLdcLong 3 `elem` pCode p
              && not (hasOp isIfeq p) && not (hasOp isIflt p)) arithLitPlan)
        , check
            "route refuses intarithmeticliteral document on nonzero bank"
            (case routeWorker wantArithLit (methodArithLit { msBankX = 5 }) docHashA docHashB docArithLit of
              Left _ -> True
              Right _ -> False)
        , check
            "twenty-four-lane refusal names the IntArithmeticLiteral lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "IntArithmeticLiteral refused" `isInfixOf` why
              Right _ -> False)
        , check
            "IntComplement projector admits direct notI# document"
            (case projectIntComplementPlan wantIntCmpl (toRef methodIntCmpl) docHashA docHashB docIntCmpl of
              Left _ -> False
              Right _ -> True)
        , check
            "Negate projector refuses direct notI# document"
            (case projectNegatePlan wantIntCmpl (toRef methodIntCmpl) docHashA docHashB docIntCmpl of
              Left _ -> True
              Right _ -> False)
        , check
            "IntComplement projector refuses direct negateInt# document"
            (case projectIntComplementPlan wantNeg (toRef methodNeg) docHashA docHashB docNeg of
              Left _ -> True
              Right _ -> False)
        , check
            "IntComplement projector refuses direct two-formal -# document"
            (case projectIntComplementPlan wantArith (toRef methodArith) docHashA docHashB docArith of
              Left _ -> True
              Right _ -> False)
        , check
            "routed IntComplement plan holds two subl with constants and no branch"
            (maybe False (\p -> length (filter isOLSub (pCode p)) == 2
              && OLdcLong 0 `elem` pCode p && OLdcLong 1 `elem` pCode p
              && not (hasOp isIfeq p) && not (hasOp isIflt p)) intCmplPlan)
        , check
            "route refuses intcomplement document on nonzero bank"
            (case routeWorker wantIntCmpl (methodIntCmpl { msBankX = 5 }) docHashA docHashB docIntCmpl of
              Left _ -> True
              Right _ -> False)
        , check
            "twenty-five-lane refusal names the IntComplement lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "IntComplement refused" `isInfixOf` why
              Right _ -> False)
        , check
            "IntPredicateLiteral projector admits direct <# document"
            (case projectIntPredicateLiteralPlan wantPredLit (toRef methodPredLit) docHashA docHashB docPredLit of
              Left _ -> False
              Right _ -> True)
        , check
            "Predicate projector refuses direct <#-with-literal document"
            (case projectPredicatePlan wantPredLit methodPredLit docHashA docHashB docPredLit of
              Left _ -> True
              Right _ -> False)
        , check
            "IntBitLiteral projector refuses direct <# document"
            (case projectIntBitLiteralPlan wantPredLit (toRef methodPredLit) docHashA docHashB docPredLit of
              Left _ -> True
              Right _ -> False)
        , check
            "IntPredicateLiteral projector refuses direct two-formal -# document"
            (case projectIntPredicateLiteralPlan wantArith (toRef methodArith) docHashA docHashB docArith of
              Left _ -> True
              Right _ -> False)
        , check
            "IntPredicateLiteral projector refuses direct andI#-with-literal document"
            (case projectIntPredicateLiteralPlan wantIntBitLit (toRef methodIntBitLit) docHashA docHashB docIntBitLit of
              Left _ -> True
              Right _ -> False)
        , check
            "routed IntPredicateLiteral plan holds lcmp with literal and a branch"
            (maybe False (\p -> hasOp isOLCmp p && OLdcLong 1 `elem` pCode p
              && hasOp isIflt p && not (hasOp isIfeq p)) predLitPlan)
        , check
            "route refuses intpredicateliteral document on nonzero bank"
            (case routeWorker wantPredLit (methodPredLit { msBankX = 5 }) docHashA docHashB docPredLit of
              Left _ -> True
              Right _ -> False)
        , check
            "twenty-six-lane refusal names the IntPredicateLiteral lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "IntPredicateLiteral refused" `isInfixOf` why
              Right _ -> False)
        , check
            "WordPredicateLiteral projector admits direct geWord# document"
            (case projectWordPredicateLiteralPlan wantWordPredLit (toRef methodWordPredLit) docHashA docHashB docWordPredLit of
              Left _ -> False
              Right _ -> True)
        , check
            "WordEquality projector refuses direct geWord#-with-literal document"
            (case projectWordEqualityPlan wantWordPredLit methodWordPredLit docHashA docHashB docWordPredLit of
              Left _ -> True
              Right _ -> False)
        , check
            "WordOrder projector refuses direct geWord#-with-literal document"
            (case projectWordOrderPlan wantWordPredLit methodWordPredLit docHashA docHashB docWordPredLit of
              Left _ -> True
              Right _ -> False)
        , check
            "WordPredicateLiteral projector refuses direct two-formal eqWord# document"
            (case projectWordPredicateLiteralPlan wantWordEq (toRef methodWordEq) docHashA docHashB docWordEq of
              Left _ -> True
              Right _ -> False)
        , check
            "WordPredicateLiteral projector refuses direct andI#-with-literal document"
            (case projectWordPredicateLiteralPlan wantIntBitLit (toRef methodIntBitLit) docHashA docHashB docIntBitLit of
              Left _ -> True
              Right _ -> False)
        , check
            "routed WordPredicateLiteral plan holds lcmp with literal and a biased branch"
            (maybe False (\p -> hasOp isOLCmp p && OLdcLong 1 `elem` pCode p
              && hasOp isIflt p && not (hasOp isIfeq p)) wordPredLitPlan)
        , check
            "route refuses wordpredicateliteral document on nonzero bank"
            (case routeWorker wantWordPredLit (methodWordPredLit { msBankX = 5 }) docHashA docHashB docWordPredLit of
              Left _ -> True
              Right _ -> False)
        , check
            "twenty-eight-lane refusal names the WordPredicateLiteral lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "WordPredicateLiteral refused" `isInfixOf` why
              Right _ -> False)
        , check
            "IntToInt64 projector admits direct intToInt64# document"
            (case projectIntToInt64Plan wantIntTo64 (toRef methodIntTo64) docHashA docHashB docIntTo64 of
              Left _ -> False
              Right _ -> True)
        , check
            "Int64ToInt projector refuses direct intToInt64# document"
            (case projectInt64ToIntPlan wantIntTo64 (toRef methodIntTo64) docHashA docHashB docIntTo64 of
              Left _ -> True
              Right _ -> False)
        , check
            "IntToInt64 projector refuses direct int64ToInt# document"
            (case projectIntToInt64Plan wantInt64 (toRef methodInt64) docHashA docHashB docInt64 of
              Left _ -> True
              Right _ -> False)
        , check
            "IntToInt64 projector refuses direct two-formal -# document"
            (case projectIntToInt64Plan wantArith (toRef methodArith) docHashA docHashB docArith of
              Left _ -> True
              Right _ -> False)
        , check
            "routed IntToInt64 plan holds no arithmetic and no branch"
            (maybe False (\p -> not (hasOp isOLAdd p) && not (hasOp isOLSub p) && not (hasOp isOLMul p)
              && not (hasOp isIfeq p) && not (hasOp isIflt p)) intTo64Plan)
        , check
            "route refuses inttoint64 document on nonzero bank"
            (case routeWorker wantIntTo64 (methodIntTo64 { msBankX = 5 }) docHashA docHashB docIntTo64 of
              Left _ -> True
              Right _ -> False)
        , check
            "twenty-seven-lane refusal names the IntToInt64 lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "IntToInt64 refused" `isInfixOf` why
              Right _ -> False)
        , check
            "Word64ToWord projector admits direct word64ToWord# document"
            (case projectWord64ToWordPlan wantWord64ToWord (toRef methodWord64ToWord) docHashA docHashB docWord64ToWord of
              Left _ -> False
              Right _ -> True)
        , check
            "WordToWord64 projector refuses direct word64ToWord# document"
            (case projectWordToWord64Plan wantWord64ToWord (toRef methodWordToWord64) docHashA docHashB docWord64ToWord of
              Left _ -> True
              Right _ -> False)
        , check
            "WordToWord64 projector admits direct wordToWord64# document"
            (case projectWordToWord64Plan wantWordToWord64 (toRef methodWordToWord64) docHashA docHashB docWordToWord64 of
              Left _ -> False
              Right _ -> True)
        , check
            "Word64ToWord projector refuses direct wordToWord64# document"
            (case projectWord64ToWordPlan wantWordToWord64 (toRef methodWord64ToWord) docHashA docHashB docWordToWord64 of
              Left _ -> True
              Right _ -> False)
        , check
            "routed Word64ToWord plan holds no arithmetic and no branch"
            (maybe False (\p -> not (hasOp isOLAdd p) && not (hasOp isOLSub p) && not (hasOp isOLMul p)
              && not (hasOp isIfeq p) && not (hasOp isIflt p)) word64ToWordPlan)
        , check
            "routed WordToWord64 plan holds no arithmetic and no branch"
            (maybe False (\p -> not (hasOp isOLAdd p) && not (hasOp isOLSub p) && not (hasOp isOLMul p)
              && not (hasOp isIfeq p) && not (hasOp isIflt p)) wordToWord64Plan)
        , check
            "route refuses word64toword document on nonzero bank"
            (case routeWorker wantWord64ToWord (methodWord64ToWord { msBankX = 5 }) docHashA docHashB docWord64ToWord of
              Left _ -> True
              Right _ -> False)
        , check
            "route refuses wordtoword64 document on nonzero bank"
            (case routeWorker wantWordToWord64 (methodWordToWord64 { msBankX = 5 }) docHashA docHashB docWordToWord64 of
              Left _ -> True
              Right _ -> False)
        , check
            "thirty-lane refusal names the Word64ToWord lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "Word64ToWord refused" `isInfixOf` why
              Right _ -> False)
        , check
            "thirty-lane refusal names the WordToWord64 lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "WordToWord64 refused" `isInfixOf` why
              Right _ -> False)
        , check
            "IntNarrow8 projector admits direct narrow8Int# document"
            (case projectNarrow8IntPlan wantNarrow8Int (toRef methodNarrow8Int) docHashA docHashB docNarrow8Int of
              Left _ -> False
              Right _ -> True)
        , check
            "IntNarrow16 projector refuses direct narrow8Int# document"
            (case projectNarrow16IntPlan wantNarrow8Int (toRef methodNarrow16Int) docHashA docHashB docNarrow8Int of
              Left _ -> True
              Right _ -> False)
        , check
            "IntNarrow32 projector refuses direct narrow8Int# document"
            (case projectNarrow32IntPlan wantNarrow8Int (toRef methodNarrow32Int) docHashA docHashB docNarrow8Int of
              Left _ -> True
              Right _ -> False)
        , check
            "IntNarrow16 projector admits direct narrow16Int# document"
            (case projectNarrow16IntPlan wantNarrow16Int (toRef methodNarrow16Int) docHashA docHashB docNarrow16Int of
              Left _ -> False
              Right _ -> True)
        , check
            "IntNarrow32 projector admits direct narrow32Int# document"
            (case projectNarrow32IntPlan wantNarrow32Int (toRef methodNarrow32Int) docHashA docHashB docNarrow32Int of
              Left _ -> False
              Right _ -> True)
        , check
            "routed IntNarrow8 plan holds lshl and no branch"
            (maybe False (\p -> hasOp isOLShl p
              && not (hasOp isIfeq p) && not (hasOp isIflt p)) narrow8IntPlan)
        , check
            "routed IntNarrow16 plan holds lshl and no branch"
            (maybe False (\p -> hasOp isOLShl p
              && not (hasOp isIfeq p) && not (hasOp isIflt p)) narrow16IntPlan)
        , check
            "routed IntNarrow32 plan holds lshl and no branch"
            (maybe False (\p -> hasOp isOLShl p
              && not (hasOp isIfeq p) && not (hasOp isIflt p)) narrow32IntPlan)
        , check
            "route refuses intnarrow8 document on nonzero bank"
            (case routeWorker wantNarrow8Int (methodNarrow8Int { msBankX = 5 }) docHashA docHashB docNarrow8Int of
              Left _ -> True
              Right _ -> False)
        , check
            "WordNarrow8 projector admits direct narrow8Word# document"
            (case projectNarrow8WordPlan wantNarrow8Word (toRef methodNarrow8Word) docHashA docHashB docNarrow8Word of
              Left _ -> False
              Right _ -> True)
        , check
            "WordNarrow16 projector refuses direct narrow8Word# document"
            (case projectNarrow16WordPlan wantNarrow8Word (toRef methodNarrow16Word) docHashA docHashB docNarrow8Word of
              Left _ -> True
              Right _ -> False)
        , check
            "WordNarrow32 projector refuses direct narrow8Word# document"
            (case projectNarrow32WordPlan wantNarrow8Word (toRef methodNarrow32Word) docHashA docHashB docNarrow8Word of
              Left _ -> True
              Right _ -> False)
        , check
            "WordNarrow16 projector admits direct narrow16Word# document"
            (case projectNarrow16WordPlan wantNarrow16Word (toRef methodNarrow16Word) docHashA docHashB docNarrow16Word of
              Left _ -> False
              Right _ -> True)
        , check
            "WordNarrow32 projector admits direct narrow32Word# document"
            (case projectNarrow32WordPlan wantNarrow32Word (toRef methodNarrow32Word) docHashA docHashB docNarrow32Word of
              Left _ -> False
              Right _ -> True)
        , check
            "routed WordNarrow8 plan holds lshl and no branch"
            (maybe False (\p -> hasOp isOLShl p
              && not (hasOp isIfeq p) && not (hasOp isIflt p)) narrow8WordPlan)
        , check
            "routed WordNarrow16 plan holds lshl and no branch"
            (maybe False (\p -> hasOp isOLShl p
              && not (hasOp isIfeq p) && not (hasOp isIflt p)) narrow16WordPlan)
        , check
            "routed WordNarrow32 plan holds lshl and no branch"
            (maybe False (\p -> hasOp isOLShl p
              && not (hasOp isIfeq p) && not (hasOp isIflt p)) narrow32WordPlan)
        , check
            "route refuses wordnarrow8 document on nonzero bank"
            (case routeWorker wantNarrow8Word (methodNarrow8Word { msBankX = 5 }) docHashA docHashB docNarrow8Word of
              Left _ -> True
              Right _ -> False)
        , check
            "thirty-six-lane refusal names the IntNarrow8 lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "IntNarrow8 refused" `isInfixOf` why
              Right _ -> False)
        , check
            "thirty-six-lane refusal names the WordNarrow8 lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "WordNarrow8 refused" `isInfixOf` why
              Right _ -> False)
        , check
            "WordChain projector admits direct arithmetic-chain document"
            (case projectChainWordPlan wantWordChain methodWordChain docHashA docHashB docWordChain of
              Left _ -> False
              Right _ -> True)
        , check
            "routed WordChain plan holds arithmetic-chain"
            (maybe False (\p -> hasOp isOLMul p && not (hasOp isIfeq p) && not (hasOp isIflt p)) wordChainPlan)
        , check
            "route refuses WordChain document on nonzero bank"
            (case routeWorker wantWordChain (methodWordChain { msBankX = 5 }) docHashA docHashB docWordChain of
              Left _ -> True
              Right _ -> False)
        , check
            "fifty-five-lane refusal names the WordChain lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "WordChain refused" `isInfixOf` why
              Right _ -> False)
        , check
            "Int64Arithmetic projector admits direct plusInt64# document"
            (case projectInt64ArithmeticPlan wantInt64Arith methodInt64Arith docHashA docHashB docInt64Arith of
              Left _ -> False
              Right _ -> True)
        , check
            "routed Int64Arithmetic plan holds plusInt64#"
            (maybe False (\p -> hasOp isOLAdd p && not (hasOp isIfeq p) && not (hasOp isIflt p)) int64ArithPlan)
        , check
            "route refuses Int64Arithmetic document on nonzero bank"
            (case routeWorker wantInt64Arith (methodInt64Arith { msBankX = 5 }) docHashA docHashB docInt64Arith of
              Left _ -> True
              Right _ -> False)
        , check
            "fifty-five-lane refusal names the Int64Arithmetic lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "Int64Arithmetic refused" `isInfixOf` why
              Right _ -> False)
        , check
            "Word64Arithmetic projector admits direct plusWord64# document"
            (case projectWord64ArithmeticPlan wantWord64Arith methodWord64Arith docHashA docHashB docWord64Arith of
              Left _ -> False
              Right _ -> True)
        , check
            "routed Word64Arithmetic plan holds plusWord64#"
            (maybe False (\p -> hasOp isOLAdd p && not (hasOp isIfeq p) && not (hasOp isIflt p)) word64ArithPlan)
        , check
            "route refuses Word64Arithmetic document on nonzero bank"
            (case routeWorker wantWord64Arith (methodWord64Arith { msBankX = 5 }) docHashA docHashB docWord64Arith of
              Left _ -> True
              Right _ -> False)
        , check
            "fifty-five-lane refusal names the Word64Arithmetic lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "Word64Arithmetic refused" `isInfixOf` why
              Right _ -> False)
        , check
            "WordOrderCase projector admits direct ltWord# case document"
            (case projectWordOrderCasePlan wantOrderCase methodOrderCase docHashA docHashB docOrderCase of
              Left _ -> False
              Right _ -> True)
        , check
            "routed WordOrderCase plan holds ltWord# case"
            (maybe False (\p -> hasOp isOLCmp p) orderCasePlan)
        , check
            "route refuses WordOrderCase document on nonzero bank"
            (case routeWorker wantOrderCase (methodOrderCase { msBankX = 5 }) docHashA docHashB docOrderCase of
              Left _ -> True
              Right _ -> False)
        , check
            "fifty-five-lane refusal names the WordOrderCase lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "WordOrderCase refused" `isInfixOf` why
              Right _ -> False)
        , check
            "Word64Bit projector admits direct and64# document"
            (case projectWord64BitPlan wantWord64Bit methodWord64Bit docHashA docHashB docWord64Bit of
              Left _ -> False
              Right _ -> True)
        , check
            "routed Word64Bit plan holds and64#"
            (maybe False (\p -> hasOp isOLAnd p && not (hasOp isIfeq p) && not (hasOp isIflt p)) word64BitPlan)
        , check
            "route refuses Word64Bit document on nonzero bank"
            (case routeWorker wantWord64Bit (methodWord64Bit { msBankX = 5 }) docHashA docHashB docWord64Bit of
              Left _ -> True
              Right _ -> False)
        , check
            "fifty-five-lane refusal names the Word64Bit lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "Word64Bit refused" `isInfixOf` why
              Right _ -> False)
        , check
            "Int64Predicate projector admits direct ltInt64# document"
            (case projectInt64PredicatePlan wantInt64Pred methodInt64Pred docHashA docHashB docInt64Pred of
              Left _ -> False
              Right _ -> True)
        , check
            "Int64Predicate projector refuses int64 closure result rep"
            (case projectInt64PredicatePlan wantInt64Pred methodInt64Pred docHashA docHashB
                (docInt64PredWithClosureRep "int64") of
              Left why -> "type_reps" `isInfixOf` why
              Right _ -> False)
        , check
            "routed Int64Predicate plan holds ltInt64#"
            (maybe False (\p -> hasOp isOLCmp p) int64PredPlan)
        , check
            "route refuses Int64Predicate document on nonzero bank"
            (case routeWorker wantInt64Pred (methodInt64Pred { msBankX = 5 }) docHashA docHashB docInt64Pred of
              Left _ -> True
              Right _ -> False)
        , check
            "fifty-five-lane refusal names the Int64Predicate lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "Int64Predicate refused" `isInfixOf` why
              Right _ -> False)
        , check
            "Word64Predicate projector admits direct ltWord64# document"
            (case projectWord64PredicatePlan wantWord64Pred methodWord64Pred docHashA docHashB docWord64Pred of
              Left _ -> False
              Right _ -> True)
        , check
            "routed Word64Predicate plan holds ltWord64#"
            (maybe False (\p -> hasOp isOLCmp p) word64PredPlan)
        , check
            "route refuses Word64Predicate document on nonzero bank"
            (case routeWorker wantWord64Pred (methodWord64Pred { msBankX = 5 }) docHashA docHashB docWord64Pred of
              Left _ -> True
              Right _ -> False)
        , check
            "fifty-five-lane refusal names the Word64Predicate lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "Word64Predicate refused" `isInfixOf` why
              Right _ -> False)
        , check
            "Int64Negate projector admits direct negateInt64# document"
            (case projectInt64NegatePlan wantInt64Neg methodInt64Neg docHashA docHashB docInt64Neg of
              Left _ -> False
              Right _ -> True)
        , check
            "routed Int64Negate plan holds negateInt64#"
            (maybe False (\p -> hasOp isOLSub p && not (hasOp isIfeq p) && not (hasOp isIflt p)) int64NegPlan)
        , check
            "route refuses Int64Negate document on nonzero bank"
            (case routeWorker wantInt64Neg (methodInt64Neg { msBankX = 5 }) docHashA docHashB docInt64Neg of
              Left _ -> True
              Right _ -> False)
        , check
            "fifty-five-lane refusal names the Int64Negate lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "Int64Negate refused" `isInfixOf` why
              Right _ -> False)
        , check
            "Word64Not projector admits direct not64# document"
            (case projectWord64NotPlan wantWord64Not methodWord64Not docHashA docHashB docWord64Not of
              Left _ -> False
              Right _ -> True)
        , check
            "routed Word64Not plan holds not64#"
            (maybe False (\p -> hasOp isOLXor p && not (hasOp isIfeq p) && not (hasOp isIflt p)) word64NotPlan)
        , check
            "route refuses Word64Not document on nonzero bank"
            (case routeWorker wantWord64Not (methodWord64Not { msBankX = 5 }) docHashA docHashB docWord64Not of
              Left _ -> True
              Right _ -> False)
        , check
            "fifty-five-lane refusal names the Word64Not lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "Word64Not refused" `isInfixOf` why
              Right _ -> False)
        , check
            "Int8Arithmetic projector admits direct plusInt8# document"
            (case projectInt8ArithmeticPlan wantInt8Arith methodInt8Arith docHashA docHashB docInt8Arith of
              Left _ -> False
              Right _ -> True)
        , check
            "routed Int8Arithmetic plan holds plusInt8#"
            (maybe False (\p -> hasOp isOLAdd p && not (hasOp isIfeq p) && not (hasOp isIflt p)) int8ArithPlan)
        , check
            "route refuses Int8Arithmetic document on nonzero bank"
            (case routeWorker wantInt8Arith (methodInt8Arith { msBankX = 5 }) docHashA docHashB docInt8Arith of
              Left _ -> True
              Right _ -> False)
        , check
            "fifty-five-lane refusal names the Int8Arithmetic lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "Int8Arithmetic refused" `isInfixOf` why
              Right _ -> False)
        , check
            "Int8Arithmetic projector refuses plusInt64# document"
            (case projectInt8ArithmeticPlan wantInt8Arith methodInt8Arith docHashA docHashB docInt64Arith of
              Left _ -> True
              Right _ -> False)
        , check
            "Int64Arithmetic projector refuses plusInt8# document"
            (case projectInt64ArithmeticPlan wantInt64Arith methodInt64Arith docHashA docHashB docInt8Arith of
              Left _ -> True
              Right _ -> False)
        , check
            "Word8Arithmetic projector admits direct plusWord8# document"
            (case projectWord8ArithmeticPlan wantWord8Arith methodWord8Arith docHashA docHashB docWord8Arith of
              Left _ -> False
              Right _ -> True)
        , check
            "routed Word8Arithmetic plan holds plusWord8#"
            (maybe False (\p -> hasOp isOLAdd p && not (hasOp isIfeq p) && not (hasOp isIflt p)) word8ArithPlan)
        , check
            "route refuses Word8Arithmetic document on nonzero bank"
            (case routeWorker wantWord8Arith (methodWord8Arith { msBankX = 5 }) docHashA docHashB docWord8Arith of
              Left _ -> True
              Right _ -> False)
        , check
            "fifty-five-lane refusal names the Word8Arithmetic lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "Word8Arithmetic refused" `isInfixOf` why
              Right _ -> False)
        , check
            "Int1632Arithmetic projector admits direct plusInt16# document"
            (case projectInt1632ArithmeticPlan wantInt1632Arith methodInt1632Arith docHashA docHashB docInt1632Arith of
              Left _ -> False
              Right _ -> True)
        , check
            "routed Int1632Arithmetic plan holds plusInt16#"
            (maybe False (\p -> hasOp isOLAdd p && not (hasOp isIfeq p) && not (hasOp isIflt p)) int1632ArithPlan)
        , check
            "route refuses Int1632Arithmetic document on nonzero bank"
            (case routeWorker wantInt1632Arith (methodInt1632Arith { msBankX = 5 }) docHashA docHashB docInt1632Arith of
              Left _ -> True
              Right _ -> False)
        , check
            "fifty-five-lane refusal names the Int1632Arithmetic lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "Int1632Arithmetic refused" `isInfixOf` why
              Right _ -> False)
        , check
            "Word1632Arithmetic projector admits direct plusWord16# document"
            (case projectWord1632ArithmeticPlan wantWord1632Arith methodWord1632Arith docHashA docHashB docWord1632Arith of
              Left _ -> False
              Right _ -> True)
        , check
            "routed Word1632Arithmetic plan holds plusWord16#"
            (maybe False (\p -> hasOp isOLAdd p && not (hasOp isIfeq p) && not (hasOp isIflt p)) word1632ArithPlan)
        , check
            "route refuses Word1632Arithmetic document on nonzero bank"
            (case routeWorker wantWord1632Arith (methodWord1632Arith { msBankX = 5 }) docHashA docHashB docWord1632Arith of
              Left _ -> True
              Right _ -> False)
        , check
            "fifty-five-lane refusal names the Word1632Arithmetic lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "Word1632Arithmetic refused" `isInfixOf` why
              Right _ -> False)
        , check
            "FloatAdd projector admits direct plusFloat# document"
            (case projectFloatAddPlan wantFloatAdd methodFloatAdd docHashA docHashB docFloatAdd of
              Left _ -> False
              Right _ -> True)
        , check
            "routed FloatAdd plan holds plusFloat#"
            (maybe False (\p -> hasOp isOFAdd p && not (hasOp isIfeq p) && not (hasOp isIflt p)) floatAddPlan)
        , check
            "route refuses FloatAdd document on nonzero bank"
            (case routeWorker wantFloatAdd (methodFloatAdd { msBankX = 5 }) docHashA docHashB docFloatAdd of
              Left _ -> True
              Right _ -> False)
        , check
            "fifty-five-lane refusal names the FloatAdd lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "FloatAdd refused" `isInfixOf` why
              Right _ -> False)
        , check
            "DoubleAdd projector admits direct +## document"
            (case projectDoubleAddPlan wantDoubleAdd methodDoubleAdd docHashA docHashB docDoubleAdd of
              Left _ -> False
              Right _ -> True)
        , check
            "routed DoubleAdd plan holds +##"
            (maybe False (\p -> hasOp isODAdd p && not (hasOp isIfeq p) && not (hasOp isIflt p)) doubleAddPlan)
        , check
            "route refuses DoubleAdd document on nonzero bank"
            (case routeWorker wantDoubleAdd (methodDoubleAdd { msBankX = 5 }) docHashA docHashB docDoubleAdd of
              Left _ -> True
              Right _ -> False)
        , check
            "fifty-five-lane refusal names the DoubleAdd lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "DoubleAdd refused" `isInfixOf` why
              Right _ -> False)
        , check
            "FpCompare projector admits direct ltFloat# document"
            (case projectFpCompareSpec wantFpCompare methodFpCompare docHashA docHashB docFpCompare of
              Left _ -> False
              Right _ -> True)
        , check
            "routed FpCompare plan holds fcmpg under v16"
            (maybe False (\p -> hasOp (== OFCmpG) p && aGate (pAdmission p) == planGateV16) fpComparePlan)
        , check
            "routed FpCompareD plan holds dcmpl under v16"
            (maybe False (\p -> hasOp (== ODCmpL) p && aGate (pAdmission p) == planGateV16) fpCompareDPlan)
        , check
            "route refuses FpCompare document on nonzero bank"
            (case routeWorker wantFpCompare (methodFpCompare { msBankX = 5 }) docHashA docHashB docFpCompare of
              Left _ -> True
              Right _ -> False)
        , check
            "fifty-five-lane refusal names the FpCompare lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "FpCompare refused" `isInfixOf` why
              Right _ -> False)
        , check
            "Word8Arithmetic projector refuses plusInt8# document"
            (case projectWord8ArithmeticPlan wantWord8Arith methodWord8Arith docHashA docHashB docInt8Arith of
              Left _ -> True
              Right _ -> False)
        , check
            "Int8Arithmetic projector refuses plusWord8# document"
            (case projectInt8ArithmeticPlan wantInt8Arith methodInt8Arith docHashA docHashB docWord8Arith of
              Left _ -> True
              Right _ -> False)
        , check
            "Int1632Arithmetic projector refuses plusWord8# document"
            (case projectInt1632ArithmeticPlan wantInt1632Arith methodInt1632Arith docHashA docHashB docWord8Arith of
              Left _ -> True
              Right _ -> False)
        , check
            "Word8Arithmetic projector refuses plusInt16# document"
            (case projectWord8ArithmeticPlan wantWord8Arith methodWord8Arith docHashA docHashB docInt1632Arith of
              Left _ -> True
              Right _ -> False)
        , check
            "Word1632Arithmetic projector refuses plusInt16# document"
            (case projectWord1632ArithmeticPlan wantWord1632Arith methodWord1632Arith docHashA docHashB docInt1632Arith of
              Left _ -> True
              Right _ -> False)
        , check
            "Int1632Arithmetic projector refuses plusWord16# document"
            (case projectInt1632ArithmeticPlan wantInt1632Arith methodInt1632Arith docHashA docHashB docWord1632Arith of
              Left _ -> True
              Right _ -> False)
        , check
            "FloatAdd projector refuses plusWord16# document"
            (case projectFloatAddPlan wantFloatAdd methodFloatAdd docHashA docHashB docWord1632Arith of
              Left _ -> True
              Right _ -> False)
        , check
            "Word1632Arithmetic projector refuses plusFloat# document"
            (case projectWord1632ArithmeticPlan wantWord1632Arith methodWord1632Arith docHashA docHashB docFloatAdd of
              Left _ -> True
              Right _ -> False)
        , check
            "DoubleAdd projector refuses plusFloat# document"
            (case projectDoubleAddPlan wantDoubleAdd methodDoubleAdd docHashA docHashB docFloatAdd of
              Left _ -> True
              Right _ -> False)
        , check
            "FloatAdd projector refuses +## document"
            (case projectFloatAddPlan wantFloatAdd methodFloatAdd docHashA docHashB docDoubleAdd of
              Left _ -> True
              Right _ -> False)
        , check
            "Word8Predicate projector admits direct ltWord8# document"
            (case projectWord8PredicatePlan wantWord8Pred methodWord8Pred docHashA docHashB docWord8Pred of
              Left _ -> False
              Right _ -> True)
        , check
            "routed Word8Predicate plan holds ltWord8#"
            (maybe False (\p -> hasOp isIflt p) word8PredPlan)
        , check
            "route refuses Word8Predicate document on nonzero bank"
            (case routeWorker wantWord8Pred (methodWord8Pred { msBankX = 5 }) docHashA docHashB docWord8Pred of
              Left _ -> True
              Right _ -> False)
        , check
            "fifty-five-lane refusal names the Word8Predicate lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "Word8Predicate refused" `isInfixOf` why
              Right _ -> False)
        , check
            "Int8Predicate projector admits direct ltInt8# document"
            (case projectInt8PredicatePlan wantInt8Pred methodInt8Pred docHashA docHashB docInt8Pred of
              Left _ -> False
              Right _ -> True)
        , check
            "routed Int8Predicate plan holds ltInt8#"
            (maybe False (\p -> hasOp isIflt p) int8PredPlan)
        , check
            "route refuses Int8Predicate document on nonzero bank"
            (case routeWorker wantInt8Pred (methodInt8Pred { msBankX = 5 }) docHashA docHashB docInt8Pred of
              Left _ -> True
              Right _ -> False)
        , check
            "fifty-five-lane refusal names the Int8Predicate lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "Int8Predicate refused" `isInfixOf` why
              Right _ -> False)
        , check
            "Word1632Predicate projector admits direct ltWord16# document"
            (case projectWord1632PredicatePlan wantWord1632Pred methodWord1632Pred docHashA docHashB docWord1632Pred of
              Left _ -> False
              Right _ -> True)
        , check
            "routed Word1632Predicate plan holds ltWord16#"
            (maybe False (\p -> hasOp isIflt p) word1632PredPlan)
        , check
            "route refuses Word1632Predicate document on nonzero bank"
            (case routeWorker wantWord1632Pred (methodWord1632Pred { msBankX = 5 }) docHashA docHashB docWord1632Pred of
              Left _ -> True
              Right _ -> False)
        , check
            "fifty-five-lane refusal names the Word1632Predicate lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "Word1632Predicate refused" `isInfixOf` why
              Right _ -> False)
        , check
            "Int1632Predicate projector admits direct ltInt16# document"
            (case projectInt1632PredicatePlan wantInt1632Pred methodInt1632Pred docHashA docHashB docInt1632Pred of
              Left _ -> False
              Right _ -> True)
        , check
            "routed Int1632Predicate plan holds ltInt16#"
            (maybe False (\p -> hasOp isIflt p) int1632PredPlan)
        , check
            "route refuses Int1632Predicate document on nonzero bank"
            (case routeWorker wantInt1632Pred (methodInt1632Pred { msBankX = 5 }) docHashA docHashB docInt1632Pred of
              Left _ -> True
              Right _ -> False)
        , check
            "fifty-five-lane refusal names the Int1632Predicate lane"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left why -> "Int1632Predicate refused" `isInfixOf` why
              Right _ -> False)
        , check
            "Word8Predicate projector refuses +## document"
            (case projectWord8PredicatePlan wantWord8Pred methodWord8Pred docHashA docHashB docDoubleAdd of
              Left _ -> True
              Right _ -> False)
        , check
            "DoubleAdd projector refuses ltWord8# document"
            (case projectDoubleAddPlan wantDoubleAdd methodDoubleAdd docHashA docHashB docWord8Pred of
              Left _ -> True
              Right _ -> False)
        , check
            "Int8Predicate projector refuses ltWord8# document"
            (case projectInt8PredicatePlan wantInt8Pred methodInt8Pred docHashA docHashB docWord8Pred of
              Left _ -> True
              Right _ -> False)
        , check
            "Word8Predicate projector refuses ltInt8# document"
            (case projectWord8PredicatePlan wantWord8Pred methodWord8Pred docHashA docHashB docInt8Pred of
              Left _ -> True
              Right _ -> False)
        , check
            "Word1632Predicate projector refuses ltInt8# document"
            (case projectWord1632PredicatePlan wantWord1632Pred methodWord1632Pred docHashA docHashB docInt8Pred of
              Left _ -> True
              Right _ -> False)
        , check
            "Int8Predicate projector refuses ltWord16# document"
            (case projectInt8PredicatePlan wantInt8Pred methodInt8Pred docHashA docHashB docWord1632Pred of
              Left _ -> True
              Right _ -> False)
        , check
            "Int1632Predicate projector refuses ltWord16# document"
            (case projectInt1632PredicatePlan wantInt1632Pred methodInt1632Pred docHashA docHashB docWord1632Pred of
              Left _ -> True
              Right _ -> False)
        , check
            "Word1632Predicate projector refuses ltInt16# document"
            (case projectWord1632PredicatePlan wantWord1632Pred methodWord1632Pred docHashA docHashB docInt1632Pred of
              Left _ -> True
              Right _ -> False)
        , check
            "Int64Arithmetic projector refuses plusWord64# document"
            (case projectInt64ArithmeticPlan wantInt64Arith methodInt64Arith docHashA docHashB docWord64Arith of
              Left _ -> True
              Right _ -> False)
        , check
            "Word64Arithmetic projector refuses plusInt64# document"
            (case projectWord64ArithmeticPlan wantWord64Arith methodWord64Arith docHashA docHashB docInt64Arith of
              Left _ -> True
              Right _ -> False)
        , check
            "Int64Predicate projector refuses ltWord64# document"
            (case projectInt64PredicatePlan wantInt64Pred methodInt64Pred docHashA docHashB docWord64Pred of
              Left _ -> True
              Right _ -> False)
        , check
            "Word64Predicate projector refuses ltInt64# document"
            (case projectWord64PredicatePlan wantWord64Pred methodWord64Pred docHashA docHashB docInt64Pred of
              Left _ -> True
              Right _ -> False)
        , check
            "routed SizedWordComplement plan holds notWord8#"
            (maybe False (\p -> hasOp isOLXor p && not (hasOp isIfeq p) && not (hasOp isIflt p)) sizedWordCmplPlan)
        , check
            "routed SizedWordShift plan holds uncheckedShiftLWord8#"
            (maybe False (\p -> hasOp isOLShl p && not (hasOp isOLUShr p)) sizedWordShiftPlan)
        , check
            "routed SizedIntShift plan holds uncheckedShiftLInt8#"
            (maybe False (\p -> hasOp isOLShl p && not (hasOp isOLUShr p)) sizedIntShiftPlan)
        , check
            "routed DynShiftLInt plan holds dynamic shift-left"
            (maybe False (\p -> hasOp isOLShl p && not (hasOp isOLShr p) && not (hasOp isOLUShr p)) dynShiftLIntPlan)
        , check
            "routed DynShiftRAInt plan holds dynamic shift-right-arithmetic"
            (maybe False (\p -> hasOp isOLShr p && not (hasOp isOLShl p) && not (hasOp isOLUShr p)) dynShiftRAIntPlan)
        , check
            "routed DynShiftRLInt plan holds dynamic shift-right-logical"
            (maybe False (\p -> hasOp isOLUShr p && not (hasOp isOLShl p) && not (hasOp isOLShr p)) dynShiftRLIntPlan)
        , check
            "routed DynShiftLWord plan holds dynamic word shift-left"
            (maybe False (\p -> hasOp isOLShl p && not (hasOp isOLUShr p)) dynShiftLWordPlan)
        , check
            "routed DynShiftRLWord plan holds dynamic word shift-right-logical"
            (maybe False (\p -> hasOp isOLUShr p && not (hasOp isOLShl p)) dynShiftRLWordPlan)
        , check
            "route refuses DynShiftLInt document on wrong count bank"
            (case routeWorker wantDynShiftLInt (methodDynShiftLInt { msBankY = 2 }) docHashA docHashB docDynShiftLInt of
              Left _ -> True
              Right _ -> False)
        , check
            "WordCaseTree typed admits nested document with silent legacy"
            (case classifyWorkerDoc wantWordCaseTree methodWordCaseTree docHashA docHashB astWordCaseTree docBad of
              UniqueAdmitted plan ->
                case validatePlan plan of
                  Right () -> True
                  Left _ -> False
              _ -> False)
        , check
            "WordCaseTree typed refuses word comparison result rep"
            (case wordCaseTree of
              AstCase (AstOp operation args _ tycon) binder alt alternatives ->
                let wrongComparison = AstOp operation args [AstRep "word"] tycon
                    malformed = astWordCaseTreeWithBody
                      (AstCase wrongComparison binder alt alternatives)
                in case classifyWorkerDoc wantWordCaseTree methodWordCaseTree docHashA docHashB malformed docBad of
                  OutsideNativeIR -> True
                  _ -> False
              _ -> False)
        , check
            "WordCaseTree typed refuses qualified empty-rep case binder"
            (case wordCaseTree of
              AstCase scrut _ alt alternatives ->
                let malformed = astWordCaseTreeWithBody
                      (AstCase scrut (AstBinder wordCaseTopId [] Nothing) alt alternatives)
                in case classifyWorkerDoc wantWordCaseTree methodWordCaseTree docHashA docHashB malformed docBad of
                  OutsideNativeIR -> True
                  _ -> False
              _ -> False)
        , check
            "WordCaseTree typed refuses single-formal document"
            (case classifyWorkerDoc wantWordCaseTree methodWordCaseTree docHashA docHashB astWordCaseBad docBad of
              OutsideNativeIR -> True
              _ -> False)
        ])
  if fails /= 0
    then do
      hPutStrLn stderr (show fails ++ " plan-route check(s) failed")
      exitFailure
    else putStrLn "PlanRouteCheck: all checks passed"
