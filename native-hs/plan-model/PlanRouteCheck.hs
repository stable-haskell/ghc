-- SPDX-License-Identifier: Apache-2.0
-- | Focused lane-pairing regression for 'PlanRoute'
-- (LT/Eq/Arithmetic/Predicate/Chain/ChainThree/OrderCase/NeqCase/Negate/Word/Complement/Literal/Word2Int/Int2Word/WordBit/WordBitLiteral/IntBit/IntBitLiteral/Int64ToInt/IntShiftLiteral/WordShiftLiteral/WordEquality/WordOrder/IntArithmeticLiteral/IntComplement/IntPredicateLiteral/IntToInt64/WordPredicateLiteral/Word64ToWord/WordToWord64).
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
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..), projectMvpWorker)
import PlanModel (MethodRef (..), Op (..), Plan (..), validatePlan)
import PlanRoute (routeWorker)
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

isIfeq, isIflt, isOLSub, isOLCmp, isOLMul, isOLAdd, isOLAnd, isOLShl, isOLdcLong :: Op -> Bool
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
isOLAnd OLAnd = True
isOLAnd _ = False
isOLShl OLShl = True
isOLShl _ = False
isOLdcLong (OLdcLong _) = True
isOLdcLong _ = False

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
  fails <-
    fmap sum
      (sequence
        [ check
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
        ])
  if fails /= 0
    then do
      hPutStrLn stderr (show fails ++ " plan-route check(s) failed")
      exitFailure
    else putStrLn "PlanRouteCheck: all checks passed"
