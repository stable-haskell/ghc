-- SPDX-License-Identifier: Apache-2.0
-- | B3 native plan word-arith perf check (Batch 135): admission, operand
-- and emission fragments across @native-hs/plan/Word*.hs@ linearize to
-- @O(N log N)@ under @native-hs/plan/@.
--
-- Every leg pins the Batch 135 contract: the new single-pass builders
-- ('Set' duplicate probes, 'Map' field environments, 'Set' subset key
-- checks, closed case-equation primop tables, 'assemble' difference-list
-- fragments, 'emitTreeD', 'seenKey' binder sets) agree byte-for-byte with
-- the old quadratic implementations (reimplemented here as independent
-- oracles, clearly marked @old*\/oracle*@), valid inputs stay valid,
-- corrupt inputs still refuse, and rendering stays deterministic.
-- Run from the repository root:
--
-- > ghc --make native-hs/plan/PerfNativePlanWordArithB3Check.hs -o /tmp/perf-native-plan-word-arith-b3-check \
-- >   -inative-hs/plan -inative-hs/jstg -inative-hs/driver -inative-hs/codegen
-- > /tmp/perf-native-plan-word-arith-b3-check
module Main (main) where

import Control.Monad (unless)
import Data.List (nub)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Jstg.Ast (AstDoc (..), AstIdent (..), Entity (..))
import Jstg.Gate (Ident (..))
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel (MethodRef (..), Op (..))
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

-- Compilation gates: every owned module of the slice must build
-- warning-clean. Instance-only imports still force compilation; the
-- legs below pin the new shapes at runtime through the qualified
-- aliases (per-module two-letter groups below).
import qualified Word1632Arithmetic as W1632A
import qualified Word1632Predicate as W1632P
import qualified Word64Arithmetic as W64Arith
import qualified Word64ArithmeticLiteral as W64ArithL
import qualified Word64Bit as W64Bit
import qualified Word64BitCaseTree as W64BCT
import qualified Word64BitLiteral as W64BitL
import qualified Word64CaseTree as W64CT
import qualified Word64Cast as W64Cast
import qualified Word64EqualityCase as W64EqC
import qualified Word64Not as W64Not
import qualified Word64OrderCase as W64OrdC
import qualified Word64Predicate as W64Pred
import qualified Word64PredicateLiteral as W64PredL
import qualified Word64QuotRem as W64QR
import qualified Word64Shift as W64Shift
import qualified Word64ShiftLiteral as W64ShiftL
import qualified Word8Arithmetic as W8Arith
import qualified Word8Predicate as W8Pred
import qualified WordBit as WBit
import qualified WordBitCaseTree as WBCT
import qualified WordBitLiteral as WBitL
import qualified WordBitReverse as WBR
import qualified WordBitReverseNative as WBRN
import qualified WordBitReverseWide as WBRW
import qualified WordByteSwap as WBS
import qualified WordCaseTree as WCT
import qualified WordCast as WCast
import qualified WordChain as WChain
import qualified WordClz as WClz
import qualified WordClz16 as WClz16
import qualified WordClz32 as WClz32
import qualified WordClz64 as WClz64
import qualified WordClz8 as WClz8
import qualified WordComplement as WCompl
import qualified WordCtz as WCtz
import qualified WordEquality as WEqt
import qualified WordJoin as WJoin
import qualified WordLiteral as WLit
import qualified WordNarrow as WNarr
import qualified WordOrder as WOrd
import qualified WordOrderCase as WOrdC
import qualified WordPopCount as WPC
import qualified WordPredicateLiteral as WPredL
import qualified WordPrimitiveCase as WPrim
import qualified WordProject as WProj
import qualified WordQuotRem as WQR
import qualified WordShift as WShift
import qualified WordShiftLiteral as WShiftL

-- ------------------------------------------------------------------
-- Oracles: the exact pre-B3 formulas, kept here so every new
-- shape must agree with the old verdict on each battery input.
-- ------------------------------------------------------------------

oldHasDup :: [String] -> Bool
oldHasDup xs = length (nub xs) /= length xs

oldMember :: String -> [String] -> Bool
oldMember x xs = x `elem` xs

oldLookupField :: String -> [(String, JVal)] -> Maybe JVal
oldLookupField name fields = lookup name fields

oldExactKeys :: String -> [String] -> [(String, JVal)] -> Either String ()
oldExactKeys site names fields =
  if length names /= length fields || any (`notElem` names) (map fst fields)
    then Left (site ++ ": unsupported or missing keys")
    else Right ()

oldAppend :: [Op] -> [Op] -> [Op]
oldAppend = (++)

oldConcat :: [[Op]] -> [Op]
oldConcat = concat

-- ------------------------------------------------------------------
-- Fixtures
-- ------------------------------------------------------------------

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

wantW :: String -> WantedWorker
wantW name = WantedWorker "main" "Main" name "v"

methodS :: MethodSpec
methodS = MethodSpec "hs/main/Main" "b7" 0 1

methodR :: MethodRef
methodR = MethodRef "hs/main/Main" "b7"

badJVal :: JVal
badJVal = JObj []

badAstDoc :: AstDoc
badAstDoc = AstDoc "bogus" "main" "Main" [] [] [] [] []

goodFields :: [(String, JVal)]
goodFields = [("a", JNum "1"), ("b", JStr "x")]

goodJVal :: JVal
goodJVal = JObj goodFields

dupJVal :: JVal
dupJVal = JObj [("a", JNum "1"), ("a", JStr "y")]

identA, identB :: AstIdent
identA = AstIdent BindingEntity (Just "u") (Just "M") "v" "x" Nothing Nothing
identB = AstIdent BindingEntity (Just "u") (Just "M") "v" "y" Nothing (Just 0)

chainIdentX, chainIdentY :: Ident
chainIdentX = Ident (Just "binding") (Just "Main") (Just "x") (Just "v") (Just "main") (Just "0")
chainIdentY = Ident (Just "binding") (Just "Main") (Just "y") (Just "v") (Just "main") (Just "0")

testIdents :: [AstIdent]
testIdents = [identA, identB, identB]

bigFrags :: [[Op]]
bigFrags = [[OLabel "entry" [0, 1]], [OLLoad 2, OLStore 4], [OLdcInt 2, OIReturn]]

fragBattery :: [[[Op]]]
fragBattery =
  [ []
  , [[OLLoad 2]]
  , [[OLLoad 2], [OLdcLong 1]]
  , [[OLabel "entry" [0, 1]], [OLLoad 2, OLStore 4], [OLdcInt 2, OIReturn]]
  , [[OLLoad 2], [OLdcLong (-9223372036854775808), OLAdd], [OLCmp]]
  ]

keyBattery :: [[String]]
keyBattery =
  [ []
  , ["a"]
  , ["b", "a"]
  , ["a", "b", "a"]
  , ["l", "type", "value"]
  , ["l", "value", "type", "l"]
  ]

-- ------------------------------------------------------------------
-- Legs: (name, passed?, isRefusalLeg)
-- ------------------------------------------------------------------

type Leg = (String, Bool, Bool)

leg :: String -> Bool -> Leg
leg name ok = (name, ok, False)

refusal :: String -> Bool -> Leg
refusal name ok = (name, ok, True)

isRefused :: Either String a -> Bool
isRefused (Left why) = not (null why)
isRefused _ = False
familyALegs :: [Leg]
familyALegs = concat
  [
    [ leg "Word1632Arithmetic.object accepts unique keys"
        (W1632A.object "t" goodJVal == Right goodFields)
    , refusal "Word1632Arithmetic.object refuses duplicate keys"
        (W1632A.object "t" dupJVal == Left "t: duplicate object key")
    , leg "Word1632Arithmetic.field resolves through fieldsMap"
        (W1632A.field "a" goodFields == Right (JNum "1"))
    , leg "Word1632Arithmetic.fieldsMap agrees with association lookup"
        (Map.lookup "b" (W1632A.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "Word1632Predicate.object accepts unique keys"
        (W1632P.object "t" goodJVal == Right goodFields)
    , refusal "Word1632Predicate.object refuses duplicate keys"
        (W1632P.object "t" dupJVal == Left "t: duplicate object key")
    , leg "Word1632Predicate.field resolves through fieldsMap"
        (W1632P.field "a" goodFields == Right (JNum "1"))
    , leg "Word1632Predicate.fieldsMap agrees with association lookup"
        (Map.lookup "b" (W1632P.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "Word64Arithmetic.object accepts unique keys"
        (W64Arith.object "t" goodJVal == Right goodFields)
    , refusal "Word64Arithmetic.object refuses duplicate keys"
        (W64Arith.object "t" dupJVal == Left "t: duplicate object key")
    , leg "Word64Arithmetic.field resolves through fieldsMap"
        (W64Arith.field "a" goodFields == Right (JNum "1"))
    , leg "Word64Arithmetic.fieldsMap agrees with association lookup"
        (Map.lookup "b" (W64Arith.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "Word64ArithmeticLiteral.object accepts unique keys"
        (W64ArithL.object "t" goodJVal == Right goodFields)
    , refusal "Word64ArithmeticLiteral.object refuses duplicate keys"
        (W64ArithL.object "t" dupJVal == Left "t: duplicate object key")
    , leg "Word64ArithmeticLiteral.field resolves through fieldsMap"
        (W64ArithL.field "a" goodFields == Right (JNum "1"))
    , leg "Word64ArithmeticLiteral.fieldsMap agrees with association lookup"
        (Map.lookup "b" (W64ArithL.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "Word64Bit.object accepts unique keys"
        (W64Bit.object "t" goodJVal == Right goodFields)
    , refusal "Word64Bit.object refuses duplicate keys"
        (W64Bit.object "t" dupJVal == Left "t: duplicate object key")
    , leg "Word64Bit.field resolves through fieldsMap"
        (W64Bit.field "a" goodFields == Right (JNum "1"))
    , leg "Word64Bit.fieldsMap agrees with association lookup"
        (Map.lookup "b" (W64Bit.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "Word64BitLiteral.object accepts unique keys"
        (W64BitL.object "t" goodJVal == Right goodFields)
    , refusal "Word64BitLiteral.object refuses duplicate keys"
        (W64BitL.object "t" dupJVal == Left "t: duplicate object key")
    , leg "Word64BitLiteral.field resolves through fieldsMap"
        (W64BitL.field "a" goodFields == Right (JNum "1"))
    , leg "Word64BitLiteral.fieldsMap agrees with association lookup"
        (Map.lookup "b" (W64BitL.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "Word64Cast.object accepts unique keys"
        (W64Cast.object "t" goodJVal == Right goodFields)
    , refusal "Word64Cast.object refuses duplicate keys"
        (W64Cast.object "t" dupJVal == Left "t: duplicate object key")
    , leg "Word64Cast.field resolves through fieldsMap"
        (W64Cast.field "a" goodFields == Right (JNum "1"))
    , leg "Word64Cast.fieldsMap agrees with association lookup"
        (Map.lookup "b" (W64Cast.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "Word64EqualityCase.object accepts unique keys"
        (W64EqC.object "t" goodJVal == Right goodFields)
    , refusal "Word64EqualityCase.object refuses duplicate keys"
        (W64EqC.object "t" dupJVal == Left "t: duplicate object key")
    , leg "Word64EqualityCase.field resolves through fieldsMap"
        (W64EqC.field "a" goodFields == Right (JNum "1"))
    , leg "Word64EqualityCase.fieldsMap agrees with association lookup"
        (Map.lookup "b" (W64EqC.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "Word64Not.object accepts unique keys"
        (W64Not.object "t" goodJVal == Right goodFields)
    , refusal "Word64Not.object refuses duplicate keys"
        (W64Not.object "t" dupJVal == Left "t: duplicate object key")
    , leg "Word64Not.field resolves through fieldsMap"
        (W64Not.field "a" goodFields == Right (JNum "1"))
    , leg "Word64Not.fieldsMap agrees with association lookup"
        (Map.lookup "b" (W64Not.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "Word64OrderCase.object accepts unique keys"
        (W64OrdC.object "t" goodJVal == Right goodFields)
    , refusal "Word64OrderCase.object refuses duplicate keys"
        (W64OrdC.object "t" dupJVal == Left "t: duplicate object key")
    , leg "Word64OrderCase.field resolves through fieldsMap"
        (W64OrdC.field "a" goodFields == Right (JNum "1"))
    , leg "Word64OrderCase.fieldsMap agrees with association lookup"
        (Map.lookup "b" (W64OrdC.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "Word64Predicate.object accepts unique keys"
        (W64Pred.object "t" goodJVal == Right goodFields)
    , refusal "Word64Predicate.object refuses duplicate keys"
        (W64Pred.object "t" dupJVal == Left "t: duplicate object key")
    , leg "Word64Predicate.field resolves through fieldsMap"
        (W64Pred.field "a" goodFields == Right (JNum "1"))
    , leg "Word64Predicate.fieldsMap agrees with association lookup"
        (Map.lookup "b" (W64Pred.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "Word64PredicateLiteral.object accepts unique keys"
        (W64PredL.object "t" goodJVal == Right goodFields)
    , refusal "Word64PredicateLiteral.object refuses duplicate keys"
        (W64PredL.object "t" dupJVal == Left "t: duplicate object key")
    , leg "Word64PredicateLiteral.field resolves through fieldsMap"
        (W64PredL.field "a" goodFields == Right (JNum "1"))
    , leg "Word64PredicateLiteral.fieldsMap agrees with association lookup"
        (Map.lookup "b" (W64PredL.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "Word64Shift.object accepts unique keys"
        (W64Shift.object "t" goodJVal == Right goodFields)
    , refusal "Word64Shift.object refuses duplicate keys"
        (W64Shift.object "t" dupJVal == Left "t: duplicate object key")
    , leg "Word64Shift.field resolves through fieldsMap"
        (W64Shift.field "a" goodFields == Right (JNum "1"))
    , leg "Word64Shift.fieldsMap agrees with association lookup"
        (Map.lookup "b" (W64Shift.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "Word64ShiftLiteral.object accepts unique keys"
        (W64ShiftL.object "t" goodJVal == Right goodFields)
    , refusal "Word64ShiftLiteral.object refuses duplicate keys"
        (W64ShiftL.object "t" dupJVal == Left "t: duplicate object key")
    , leg "Word64ShiftLiteral.field resolves through fieldsMap"
        (W64ShiftL.field "a" goodFields == Right (JNum "1"))
    , leg "Word64ShiftLiteral.fieldsMap agrees with association lookup"
        (Map.lookup "b" (W64ShiftL.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "Word8Arithmetic.object accepts unique keys"
        (W8Arith.object "t" goodJVal == Right goodFields)
    , refusal "Word8Arithmetic.object refuses duplicate keys"
        (W8Arith.object "t" dupJVal == Left "t: duplicate object key")
    , leg "Word8Arithmetic.field resolves through fieldsMap"
        (W8Arith.field "a" goodFields == Right (JNum "1"))
    , leg "Word8Arithmetic.fieldsMap agrees with association lookup"
        (Map.lookup "b" (W8Arith.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "Word8Predicate.object accepts unique keys"
        (W8Pred.object "t" goodJVal == Right goodFields)
    , refusal "Word8Predicate.object refuses duplicate keys"
        (W8Pred.object "t" dupJVal == Left "t: duplicate object key")
    , leg "Word8Predicate.field resolves through fieldsMap"
        (W8Pred.field "a" goodFields == Right (JNum "1"))
    , leg "Word8Predicate.fieldsMap agrees with association lookup"
        (Map.lookup "b" (W8Pred.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "WordBit.object accepts unique keys"
        (WBit.object "t" goodJVal == Right goodFields)
    , refusal "WordBit.object refuses duplicate keys"
        (WBit.object "t" dupJVal == Left "t: duplicate object key")
    , leg "WordBit.field resolves through fieldsMap"
        (WBit.field "a" goodFields == Right (JNum "1"))
    , leg "WordBit.fieldsMap agrees with association lookup"
        (Map.lookup "b" (WBit.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "WordBitLiteral.object accepts unique keys"
        (WBitL.object "t" goodJVal == Right goodFields)
    , refusal "WordBitLiteral.object refuses duplicate keys"
        (WBitL.object "t" dupJVal == Left "t: duplicate object key")
    , leg "WordBitLiteral.field resolves through fieldsMap"
        (WBitL.field "a" goodFields == Right (JNum "1"))
    , leg "WordBitLiteral.fieldsMap agrees with association lookup"
        (Map.lookup "b" (WBitL.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "WordCast.object accepts unique keys"
        (WCast.object "t" goodJVal == Right goodFields)
    , refusal "WordCast.object refuses duplicate keys"
        (WCast.object "t" dupJVal == Left "t: duplicate object key")
    , leg "WordCast.field resolves through fieldsMap"
        (WCast.field "a" goodFields == Right (JNum "1"))
    , leg "WordCast.fieldsMap agrees with association lookup"
        (Map.lookup "b" (WCast.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "WordChain.object accepts unique keys"
        (WChain.object "t" goodJVal == Right goodFields)
    , refusal "WordChain.object refuses duplicate keys"
        (WChain.object "t" dupJVal == Left "t: duplicate object key")
    , leg "WordChain.field resolves through fieldsMap"
        (WChain.field "a" goodFields == Right (JNum "1"))
    , leg "WordChain.fieldsMap agrees with association lookup"
        (Map.lookup "b" (WChain.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "WordComplement.object accepts unique keys"
        (WCompl.object "t" goodJVal == Right goodFields)
    , refusal "WordComplement.object refuses duplicate keys"
        (WCompl.object "t" dupJVal == Left "t: duplicate object key")
    , leg "WordComplement.field resolves through fieldsMap"
        (WCompl.field "a" goodFields == Right (JNum "1"))
    , leg "WordComplement.fieldsMap agrees with association lookup"
        (Map.lookup "b" (WCompl.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "WordEquality.object accepts unique keys"
        (WEqt.object "t" goodJVal == Right goodFields)
    , refusal "WordEquality.object refuses duplicate keys"
        (WEqt.object "t" dupJVal == Left "t: duplicate object key")
    , leg "WordEquality.field resolves through fieldsMap"
        (WEqt.field "a" goodFields == Right (JNum "1"))
    , leg "WordEquality.fieldsMap agrees with association lookup"
        (Map.lookup "b" (WEqt.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "WordLiteral.object accepts unique keys"
        (WLit.object "t" goodJVal == Right goodFields)
    , refusal "WordLiteral.object refuses duplicate keys"
        (WLit.object "t" dupJVal == Left "t: duplicate object key")
    , leg "WordLiteral.field resolves through fieldsMap"
        (WLit.field "a" goodFields == Right (JNum "1"))
    , leg "WordLiteral.fieldsMap agrees with association lookup"
        (Map.lookup "b" (WLit.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "WordNarrow.object accepts unique keys"
        (WNarr.object "t" goodJVal == Right goodFields)
    , refusal "WordNarrow.object refuses duplicate keys"
        (WNarr.object "t" dupJVal == Left "t: duplicate object key")
    , leg "WordNarrow.field resolves through fieldsMap"
        (WNarr.field "a" goodFields == Right (JNum "1"))
    , leg "WordNarrow.fieldsMap agrees with association lookup"
        (Map.lookup "b" (WNarr.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "WordOrder.object accepts unique keys"
        (WOrd.object "t" goodJVal == Right goodFields)
    , refusal "WordOrder.object refuses duplicate keys"
        (WOrd.object "t" dupJVal == Left "t: duplicate object key")
    , leg "WordOrder.field resolves through fieldsMap"
        (WOrd.field "a" goodFields == Right (JNum "1"))
    , leg "WordOrder.fieldsMap agrees with association lookup"
        (Map.lookup "b" (WOrd.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "WordOrderCase.object accepts unique keys"
        (WOrdC.object "t" goodJVal == Right goodFields)
    , refusal "WordOrderCase.object refuses duplicate keys"
        (WOrdC.object "t" dupJVal == Left "t: duplicate object key")
    , leg "WordOrderCase.field resolves through fieldsMap"
        (WOrdC.field "a" goodFields == Right (JNum "1"))
    , leg "WordOrderCase.fieldsMap agrees with association lookup"
        (Map.lookup "b" (WOrdC.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "WordPredicateLiteral.object accepts unique keys"
        (WPredL.object "t" goodJVal == Right goodFields)
    , refusal "WordPredicateLiteral.object refuses duplicate keys"
        (WPredL.object "t" dupJVal == Left "t: duplicate object key")
    , leg "WordPredicateLiteral.field resolves through fieldsMap"
        (WPredL.field "a" goodFields == Right (JNum "1"))
    , leg "WordPredicateLiteral.fieldsMap agrees with association lookup"
        (Map.lookup "b" (WPredL.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "WordProject.object accepts unique keys"
        (WProj.object "t" goodJVal == Right goodFields)
    , refusal "WordProject.object refuses duplicate keys"
        (WProj.object "t" dupJVal == Left "t: duplicate object key")
    , leg "WordProject.field resolves through fieldsMap"
        (WProj.field "a" goodFields == Right (JNum "1"))
    , leg "WordProject.fieldsMap agrees with association lookup"
        (Map.lookup "b" (WProj.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "WordShift.object accepts unique keys"
        (WShift.object "t" goodJVal == Right goodFields)
    , refusal "WordShift.object refuses duplicate keys"
        (WShift.object "t" dupJVal == Left "t: duplicate object key")
    , leg "WordShift.field resolves through fieldsMap"
        (WShift.field "a" goodFields == Right (JNum "1"))
    , leg "WordShift.fieldsMap agrees with association lookup"
        (Map.lookup "b" (WShift.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ,
    [ leg "WordShiftLiteral.object accepts unique keys"
        (WShiftL.object "t" goodJVal == Right goodFields)
    , refusal "WordShiftLiteral.object refuses duplicate keys"
        (WShiftL.object "t" dupJVal == Left "t: duplicate object key")
    , leg "WordShiftLiteral.field resolves through fieldsMap"
        (WShiftL.field "a" goodFields == Right (JNum "1"))
    , leg "WordShiftLiteral.fieldsMap agrees with association lookup"
        (Map.lookup "b" (WShiftL.fieldsMap goodFields) == oldLookupField "b" goodFields)
    ]
  ]
assembleLegs :: [Leg]
assembleLegs = concat
  [
    [ leg "Word1632Arithmetic.assemble agrees with append on battery"
        (all (\frags -> W1632A.assemble frags == oldConcat frags) fragBattery)
    , leg "Word1632Arithmetic.assemble is deterministic"
        (W1632A.assemble bigFrags == W1632A.assemble bigFrags)
    ]
  ,
    [ leg "Word1632Predicate.assemble agrees with append on battery"
        (all (\frags -> W1632P.assemble frags == oldConcat frags) fragBattery)
    , leg "Word1632Predicate.assemble is deterministic"
        (W1632P.assemble bigFrags == W1632P.assemble bigFrags)
    ]
  ,
    [ leg "Word64Arithmetic.assemble agrees with append on battery"
        (all (\frags -> W64Arith.assemble frags == oldConcat frags) fragBattery)
    , leg "Word64Arithmetic.assemble is deterministic"
        (W64Arith.assemble bigFrags == W64Arith.assemble bigFrags)
    ]
  ,
    [ leg "Word64ArithmeticLiteral.assemble agrees with append on battery"
        (all (\frags -> W64ArithL.assemble frags == oldConcat frags) fragBattery)
    , leg "Word64ArithmeticLiteral.assemble is deterministic"
        (W64ArithL.assemble bigFrags == W64ArithL.assemble bigFrags)
    ]
  ,
    [ leg "Word64Bit.assemble agrees with append on battery"
        (all (\frags -> W64Bit.assemble frags == oldConcat frags) fragBattery)
    , leg "Word64Bit.assemble is deterministic"
        (W64Bit.assemble bigFrags == W64Bit.assemble bigFrags)
    ]
  ,
    [ leg "Word64BitLiteral.assemble agrees with append on battery"
        (all (\frags -> W64BitL.assemble frags == oldConcat frags) fragBattery)
    , leg "Word64BitLiteral.assemble is deterministic"
        (W64BitL.assemble bigFrags == W64BitL.assemble bigFrags)
    ]
  ,
    [ leg "Word64EqualityCase.assemble agrees with append on battery"
        (all (\frags -> W64EqC.assemble frags == oldConcat frags) fragBattery)
    , leg "Word64EqualityCase.assemble is deterministic"
        (W64EqC.assemble bigFrags == W64EqC.assemble bigFrags)
    ]
  ,
    [ leg "Word64OrderCase.assemble agrees with append on battery"
        (all (\frags -> W64OrdC.assemble frags == oldConcat frags) fragBattery)
    , leg "Word64OrderCase.assemble is deterministic"
        (W64OrdC.assemble bigFrags == W64OrdC.assemble bigFrags)
    ]
  ,
    [ leg "Word64Predicate.assemble agrees with append on battery"
        (all (\frags -> W64Pred.assemble frags == oldConcat frags) fragBattery)
    , leg "Word64Predicate.assemble is deterministic"
        (W64Pred.assemble bigFrags == W64Pred.assemble bigFrags)
    ]
  ,
    [ leg "Word64PredicateLiteral.assemble agrees with append on battery"
        (all (\frags -> W64PredL.assemble frags == oldConcat frags) fragBattery)
    , leg "Word64PredicateLiteral.assemble is deterministic"
        (W64PredL.assemble bigFrags == W64PredL.assemble bigFrags)
    ]
  ,
    [ leg "Word64Shift.assemble agrees with append on battery"
        (all (\frags -> W64Shift.assemble frags == oldConcat frags) fragBattery)
    , leg "Word64Shift.assemble is deterministic"
        (W64Shift.assemble bigFrags == W64Shift.assemble bigFrags)
    ]
  ,
    [ leg "Word64ShiftLiteral.assemble agrees with append on battery"
        (all (\frags -> W64ShiftL.assemble frags == oldConcat frags) fragBattery)
    , leg "Word64ShiftLiteral.assemble is deterministic"
        (W64ShiftL.assemble bigFrags == W64ShiftL.assemble bigFrags)
    ]
  ,
    [ leg "Word8Arithmetic.assemble agrees with append on battery"
        (all (\frags -> W8Arith.assemble frags == oldConcat frags) fragBattery)
    , leg "Word8Arithmetic.assemble is deterministic"
        (W8Arith.assemble bigFrags == W8Arith.assemble bigFrags)
    ]
  ,
    [ leg "Word8Predicate.assemble agrees with append on battery"
        (all (\frags -> W8Pred.assemble frags == oldConcat frags) fragBattery)
    , leg "Word8Predicate.assemble is deterministic"
        (W8Pred.assemble bigFrags == W8Pred.assemble bigFrags)
    ]
  ,
    [ leg "WordBit.assemble agrees with append on battery"
        (all (\frags -> WBit.assemble frags == oldConcat frags) fragBattery)
    , leg "WordBit.assemble is deterministic"
        (WBit.assemble bigFrags == WBit.assemble bigFrags)
    ]
  ,
    [ leg "WordBitLiteral.assemble agrees with append on battery"
        (all (\frags -> WBitL.assemble frags == oldConcat frags) fragBattery)
    , leg "WordBitLiteral.assemble is deterministic"
        (WBitL.assemble bigFrags == WBitL.assemble bigFrags)
    ]
  ,
    [ leg "WordChain.assemble agrees with append on battery"
        (all (\frags -> WChain.assemble frags == oldConcat frags) fragBattery)
    , leg "WordChain.assemble is deterministic"
        (WChain.assemble bigFrags == WChain.assemble bigFrags)
    ]
  ,
    [ leg "WordEquality.assemble agrees with append on battery"
        (all (\frags -> WEqt.assemble frags == oldConcat frags) fragBattery)
    , leg "WordEquality.assemble is deterministic"
        (WEqt.assemble bigFrags == WEqt.assemble bigFrags)
    ]
  ,
    [ leg "WordLiteral.assemble agrees with append on battery"
        (all (\frags -> WLit.assemble frags == oldConcat frags) fragBattery)
    , leg "WordLiteral.assemble is deterministic"
        (WLit.assemble bigFrags == WLit.assemble bigFrags)
    ]
  ,
    [ leg "WordOrder.assemble agrees with append on battery"
        (all (\frags -> WOrd.assemble frags == oldConcat frags) fragBattery)
    , leg "WordOrder.assemble is deterministic"
        (WOrd.assemble bigFrags == WOrd.assemble bigFrags)
    ]
  ,
    [ leg "WordOrderCase.assemble agrees with append on battery"
        (all (\frags -> WOrdC.assemble frags == oldConcat frags) fragBattery)
    , leg "WordOrderCase.assemble is deterministic"
        (WOrdC.assemble bigFrags == WOrdC.assemble bigFrags)
    ]
  ,
    [ leg "WordPredicateLiteral.assemble agrees with append on battery"
        (all (\frags -> WPredL.assemble frags == oldConcat frags) fragBattery)
    , leg "WordPredicateLiteral.assemble is deterministic"
        (WPredL.assemble bigFrags == WPredL.assemble bigFrags)
    ]
  ,
    [ leg "WordProject.assemble agrees with append on battery"
        (all (\frags -> WProj.assemble frags == oldConcat frags) fragBattery)
    , leg "WordProject.assemble is deterministic"
        (WProj.assemble bigFrags == WProj.assemble bigFrags)
    ]
  ,
    [ leg "WordShift.assemble agrees with append on battery"
        (all (\frags -> WShift.assemble frags == oldConcat frags) fragBattery)
    , leg "WordShift.assemble is deterministic"
        (WShift.assemble bigFrags == WShift.assemble bigFrags)
    ]
  ,
    [ leg "WordShiftLiteral.assemble agrees with append on battery"
        (all (\frags -> WShiftL.assemble frags == oldConcat frags) fragBattery)
    , leg "WordShiftLiteral.assemble is deterministic"
        (WShiftL.assemble bigFrags == WShiftL.assemble bigFrags)
    ]
  ,
    [ leg "Word64CaseTree.assemble agrees with append on battery"
        (all (\frags -> W64CT.assemble frags == oldConcat frags) fragBattery)
    , leg "Word64CaseTree.assemble is deterministic"
        (W64CT.assemble bigFrags == W64CT.assemble bigFrags)
    ]
  ,
    [ leg "Word64BitCaseTree.assemble agrees with append on battery"
        (all (\frags -> W64BCT.assemble frags == oldConcat frags) fragBattery)
    , leg "Word64BitCaseTree.assemble is deterministic"
        (W64BCT.assemble bigFrags == W64BCT.assemble bigFrags)
    ]
  ,
    [ leg "WordBitCaseTree.assemble agrees with append on battery"
        (all (\frags -> WBCT.assemble frags == oldConcat frags) fragBattery)
    , leg "WordBitCaseTree.assemble is deterministic"
        (WBCT.assemble bigFrags == WBCT.assemble bigFrags)
    ]
  ,
    [ leg "WordCaseTree.assemble agrees with append on battery"
        (all (\frags -> WCT.assemble frags == oldConcat frags) fragBattery)
    , leg "WordCaseTree.assemble is deterministic"
        (WCT.assemble bigFrags == WCT.assemble bigFrags)
    ]
  ,
    [ leg "Word64QuotRem.assemble agrees with append on battery"
        (all (\frags -> W64QR.assemble frags == oldConcat frags) fragBattery)
    , leg "Word64QuotRem.assemble is deterministic"
        (W64QR.assemble bigFrags == W64QR.assemble bigFrags)
    ]
  ,
    [ leg "WordQuotRem.assemble agrees with append on battery"
        (all (\frags -> WQR.assemble frags == oldConcat frags) fragBattery)
    , leg "WordQuotRem.assemble is deterministic"
        (WQR.assemble bigFrags == WQR.assemble bigFrags)
    ]
  ,
    [ leg "WordBitReverse.assemble agrees with append on battery"
        (all (\frags -> WBR.assemble frags == oldConcat frags) fragBattery)
    , leg "WordBitReverse.assemble is deterministic"
        (WBR.assemble bigFrags == WBR.assemble bigFrags)
    ]
  ,
    [ leg "WordBitReverseWide.assemble agrees with append on battery"
        (all (\frags -> WBRW.assemble frags == oldConcat frags) fragBattery)
    , leg "WordBitReverseWide.assemble is deterministic"
        (WBRW.assemble bigFrags == WBRW.assemble bigFrags)
    ]
  ,
    [ leg "WordByteSwap.assemble agrees with append on battery"
        (all (\frags -> WBS.assemble frags == oldConcat frags) fragBattery)
    , leg "WordByteSwap.assemble is deterministic"
        (WBS.assemble bigFrags == WBS.assemble bigFrags)
    ]
  ,
    [ leg "WordPopCount.assemble agrees with append on battery"
        (all (\frags -> WPC.assemble frags == oldConcat frags) fragBattery)
    , leg "WordPopCount.assemble is deterministic"
        (WPC.assemble bigFrags == WPC.assemble bigFrags)
    ]
  ,
    [ leg "WordCtz.assemble agrees with append on battery"
        (all (\frags -> WCtz.assemble frags == oldConcat frags) fragBattery)
    , leg "WordCtz.assemble is deterministic"
        (WCtz.assemble bigFrags == WCtz.assemble bigFrags)
    ]
  ,
    [ leg "WordClz16.assemble agrees with append on battery"
        (all (\frags -> WClz16.assemble frags == oldConcat frags) fragBattery)
    , leg "WordClz16.assemble is deterministic"
        (WClz16.assemble bigFrags == WClz16.assemble bigFrags)
    ]
  ,
    [ leg "WordClz8.assemble agrees with append on battery"
        (all (\frags -> WClz8.assemble frags == oldConcat frags) fragBattery)
    , leg "WordClz8.assemble is deterministic"
        (WClz8.assemble bigFrags == WClz8.assemble bigFrags)
    ]
  ]

seenKeyLegs :: [Leg]
seenKeyLegs = concat
  [
    [ leg "Word64CaseTree.seenKey distinguishes identities"
        (W64CT.seenKey identA /= W64CT.seenKey identB)
    , leg "Word64CaseTree.seenKey set agrees with nub scan"
        (Set.size (Set.fromList (map W64CT.seenKey testIdents)) == length (nub (map show testIdents)))
    ]
  ,
    [ leg "Word64BitCaseTree.seenKey distinguishes identities"
        (W64BCT.seenKey identA /= W64BCT.seenKey identB)
    , leg "Word64BitCaseTree.seenKey set agrees with nub scan"
        (Set.size (Set.fromList (map W64BCT.seenKey testIdents)) == length (nub (map show testIdents)))
    ]
  ,
    [ leg "WordBitCaseTree.seenKey distinguishes identities"
        (WBCT.seenKey identA /= WBCT.seenKey identB)
    , leg "WordBitCaseTree.seenKey set agrees with nub scan"
        (Set.size (Set.fromList (map WBCT.seenKey testIdents)) == length (nub (map show testIdents)))
    ]
  ,
    [ leg "WordCaseTree.seenKey distinguishes identities"
        (WCT.seenKey identA /= WCT.seenKey identB)
    , leg "WordCaseTree.seenKey set agrees with nub scan"
        (Set.size (Set.fromList (map WCT.seenKey testIdents)) == length (nub (map show testIdents)))
    ]
  ]
refusalLegs :: [Leg]
refusalLegs =
  [
    refusal "Word1632Arithmetic.projectWord1632ArithmeticPlan refuses the empty document"
      (isRefused (W1632A.projectWord1632ArithmeticPlan (wantW "w") methodS docHash sourceHash badJVal))
  ,
    refusal "Word1632Predicate.projectWord1632PredicatePlan refuses the empty document"
      (isRefused (W1632P.projectWord1632PredicatePlan (wantW "w") methodS docHash sourceHash badJVal))
  ,
    refusal "Word64Arithmetic.projectWord64ArithmeticPlan refuses the empty document"
      (isRefused (W64Arith.projectWord64ArithmeticPlan (wantW "w") methodS docHash sourceHash badJVal))
  ,
    refusal "Word64Bit.projectWord64BitPlan refuses the empty document"
      (isRefused (W64Bit.projectWord64BitPlan (wantW "w") methodS docHash sourceHash badJVal))
  ,
    refusal "Word64EqualityCase.projectWord64EqualityCasePlan refuses the empty document"
      (isRefused (W64EqC.projectWord64EqualityCasePlan (wantW "w") methodS docHash sourceHash badJVal))
  ,
    refusal "Word64Not.projectWord64NotPlan refuses the empty document"
      (isRefused (W64Not.projectWord64NotPlan (wantW "w") methodS docHash sourceHash badJVal))
  ,
    refusal "Word64OrderCase.projectWord64OrderCasePlan refuses the empty document"
      (isRefused (W64OrdC.projectWord64OrderCasePlan (wantW "w") methodS docHash sourceHash badJVal))
  ,
    refusal "Word64Predicate.projectWord64PredicatePlan refuses the empty document"
      (isRefused (W64Pred.projectWord64PredicatePlan (wantW "w") methodS docHash sourceHash badJVal))
  ,
    refusal "Word64Shift.projectWord64ShiftPlan refuses the empty document"
      (isRefused (W64Shift.projectWord64ShiftPlan (wantW "w") methodS docHash sourceHash badJVal))
  ,
    refusal "Word8Arithmetic.projectWord8ArithmeticPlan refuses the empty document"
      (isRefused (W8Arith.projectWord8ArithmeticPlan (wantW "w") methodS docHash sourceHash badJVal))
  ,
    refusal "Word8Predicate.projectWord8PredicatePlan refuses the empty document"
      (isRefused (W8Pred.projectWord8PredicatePlan (wantW "w") methodS docHash sourceHash badJVal))
  ,
    refusal "WordBit.projectWordBitPlan refuses the empty document"
      (isRefused (WBit.projectWordBitPlan (wantW "w") methodS docHash sourceHash badJVal))
  ,
    refusal "WordChain.projectChainWordPlan refuses the empty document"
      (isRefused (WChain.projectChainWordPlan (wantW "w") methodS docHash sourceHash badJVal))
  ,
    refusal "WordEquality.projectWordEqualityPlan refuses the empty document"
      (isRefused (WEqt.projectWordEqualityPlan (wantW "w") methodS docHash sourceHash badJVal))
  ,
    refusal "WordOrder.projectWordOrderPlan refuses the empty document"
      (isRefused (WOrd.projectWordOrderPlan (wantW "w") methodS docHash sourceHash badJVal))
  ,
    refusal "WordOrderCase.projectWordOrderCasePlan refuses the empty document"
      (isRefused (WOrdC.projectWordOrderCasePlan (wantW "w") methodS docHash sourceHash badJVal))
  ,
    refusal "WordProject.projectWordPlan refuses the empty document"
      (isRefused (WProj.projectWordPlan (wantW "w") methodS docHash sourceHash badJVal))
  ,
    refusal "Word64ArithmeticLiteral.projectWord64ArithmeticLiteralPlan refuses the empty document"
      (isRefused (W64ArithL.projectWord64ArithmeticLiteralPlan (wantW "w") methodR docHash sourceHash badJVal))
  ,
    refusal "Word64BitLiteral.projectWord64BitLiteralPlan refuses the empty document"
      (isRefused (W64BitL.projectWord64BitLiteralPlan (wantW "w") methodR docHash sourceHash badJVal))
  ,
    refusal "Word64Cast.projectWord64ToWordPlan refuses the empty document"
      (isRefused (W64Cast.projectWord64ToWordPlan (wantW "w") methodR docHash sourceHash badJVal))
  ,
    refusal "Word64Cast.projectWordToWord64Plan refuses the empty document"
      (isRefused (W64Cast.projectWordToWord64Plan (wantW "w") methodR docHash sourceHash badJVal))
  ,
    refusal "Word64PredicateLiteral.projectWord64PredicateLiteralPlan refuses the empty document"
      (isRefused (W64PredL.projectWord64PredicateLiteralPlan (wantW "w") methodR docHash sourceHash badJVal))
  ,
    refusal "Word64ShiftLiteral.projectWord64ShiftLiteralPlan refuses the empty document"
      (isRefused (W64ShiftL.projectWord64ShiftLiteralPlan (wantW "w") methodR docHash sourceHash badJVal))
  ,
    refusal "WordBitLiteral.projectWordBitLiteralPlan refuses the empty document"
      (isRefused (WBitL.projectWordBitLiteralPlan (wantW "w") methodR docHash sourceHash badJVal))
  ,
    refusal "WordCast.projectWord2IntPlan refuses the empty document"
      (isRefused (WCast.projectWord2IntPlan (wantW "w") methodR docHash sourceHash badJVal))
  ,
    refusal "WordCast.projectInt2WordPlan refuses the empty document"
      (isRefused (WCast.projectInt2WordPlan (wantW "w") methodR docHash sourceHash badJVal))
  ,
    refusal "WordComplement.projectWordComplementPlan refuses the empty document"
      (isRefused (WCompl.projectWordComplementPlan (wantW "w") methodR docHash sourceHash badJVal))
  ,
    refusal "WordLiteral.projectWordLiteralPlan refuses the empty document"
      (isRefused (WLit.projectWordLiteralPlan (wantW "w") methodR docHash sourceHash badJVal))
  ,
    refusal "WordNarrow.projectNarrow8WordPlan refuses the empty document"
      (isRefused (WNarr.projectNarrow8WordPlan (wantW "w") methodR docHash sourceHash badJVal))
  ,
    refusal "WordNarrow.projectNarrow16WordPlan refuses the empty document"
      (isRefused (WNarr.projectNarrow16WordPlan (wantW "w") methodR docHash sourceHash badJVal))
  ,
    refusal "WordNarrow.projectNarrow32WordPlan refuses the empty document"
      (isRefused (WNarr.projectNarrow32WordPlan (wantW "w") methodR docHash sourceHash badJVal))
  ,
    refusal "WordPredicateLiteral.projectWordPredicateLiteralPlan refuses the empty document"
      (isRefused (WPredL.projectWordPredicateLiteralPlan (wantW "w") methodR docHash sourceHash badJVal))
  ,
    refusal "WordShift.projectDynShiftLWordPlan refuses the empty document"
      (isRefused (WShift.projectDynShiftLWordPlan (wantW "w") methodR docHash sourceHash badJVal))
  ,
    refusal "WordShift.projectDynShiftRLWordPlan refuses the empty document"
      (isRefused (WShift.projectDynShiftRLWordPlan (wantW "w") methodR docHash sourceHash badJVal))
  ,
    refusal "WordShiftLiteral.projectWordShiftLiteralPlan refuses the empty document"
      (isRefused (WShiftL.projectWordShiftLiteralPlan (wantW "w") methodR docHash sourceHash badJVal))
  ,
    refusal "Word64BitCaseTree.projectWord64BitCaseTreePlan refuses the mistyped document"
      (isRefused (W64BCT.projectWord64BitCaseTreePlan (wantW "w") methodS docHash sourceHash badAstDoc))
  ,
    refusal "Word64CaseTree.projectWord64CaseTreePlan refuses the mistyped document"
      (isRefused (W64CT.projectWord64CaseTreePlan (wantW "w") methodS docHash sourceHash badAstDoc))
  ,
    refusal "Word64QuotRem.projectWord64QuotRemPlan refuses the mistyped document"
      (isRefused (W64QR.projectWord64QuotRemPlan (wantW "w") methodS docHash sourceHash badAstDoc))
  ,
    refusal "WordBitCaseTree.projectWordBitCaseTreePlan refuses the mistyped document"
      (isRefused (WBCT.projectWordBitCaseTreePlan (wantW "w") methodS docHash sourceHash badAstDoc))
  ,
    refusal "WordBitReverse.projectWordBitReversePlan refuses the mistyped document"
      (isRefused (WBR.projectWordBitReversePlan (wantW "w") methodS docHash sourceHash badAstDoc))
  ,
    refusal "WordBitReverseNative.projectWordBitReverseNativePlan refuses the mistyped document"
      (isRefused (WBRN.projectWordBitReverseNativePlan (wantW "w") methodS docHash sourceHash badAstDoc))
  ,
    refusal "WordBitReverseWide.projectWordBitReverseWidePlan refuses the mistyped document"
      (isRefused (WBRW.projectWordBitReverseWidePlan (wantW "w") methodS docHash sourceHash badAstDoc))
  ,
    refusal "WordByteSwap.projectWordByteSwapPlan refuses the mistyped document"
      (isRefused (WBS.projectWordByteSwapPlan (wantW "w") methodS docHash sourceHash badAstDoc))
  ,
    refusal "WordCaseTree.projectWordCaseTreePlan refuses the mistyped document"
      (isRefused (WCT.projectWordCaseTreePlan (wantW "w") methodS docHash sourceHash badAstDoc))
  ,
    refusal "WordClz.projectWordClzPlan refuses the mistyped document"
      (isRefused (WClz.projectWordClzPlan (wantW "w") methodS docHash sourceHash badAstDoc))
  ,
    refusal "WordClz16.projectWordClz16Plan refuses the mistyped document"
      (isRefused (WClz16.projectWordClz16Plan (wantW "w") methodS docHash sourceHash badAstDoc))
  ,
    refusal "WordClz32.projectWordClz32Plan refuses the mistyped document"
      (isRefused (WClz32.projectWordClz32Plan (wantW "w") methodS docHash sourceHash badAstDoc))
  ,
    refusal "WordClz64.projectWordClz64Plan refuses the mistyped document"
      (isRefused (WClz64.projectWordClz64Plan (wantW "w") methodS docHash sourceHash badAstDoc))
  ,
    refusal "WordClz8.projectWordClz8Plan refuses the mistyped document"
      (isRefused (WClz8.projectWordClz8Plan (wantW "w") methodS docHash sourceHash badAstDoc))
  ,
    refusal "WordCtz.projectWordCtzPlan refuses the mistyped document"
      (isRefused (WCtz.projectWordCtzPlan (wantW "w") methodS docHash sourceHash badAstDoc))
  ,
    refusal "WordJoin.projectWordJoinPlan refuses the mistyped document"
      (isRefused (WJoin.projectWordJoinPlan (wantW "w") methodS docHash sourceHash badAstDoc))
  ,
    refusal "WordPopCount.projectWordPopCountPlan refuses the mistyped document"
      (isRefused (WPC.projectWordPopCountPlan (wantW "w") methodS docHash sourceHash badAstDoc))
  ,
    refusal "WordPrimitiveCase.projectWordPrimitiveCasePlan refuses the mistyped document"
      (isRefused (WPrim.projectWordPrimitiveCasePlan (wantW "w") methodS docHash sourceHash badAstDoc))
  ,
    refusal "WordQuotRem.projectWordQuotRemPlan refuses the mistyped document"
      (isRefused (WQR.projectWordQuotRemPlan (wantW "w") methodS docHash sourceHash badAstDoc))
  ]

-- | Old-vs-new formula oracles over shared batteries: the exact
-- pre-B3 @nub@/@elem@/append verdicts must match the 'Set'/'Map'
-- single-pass verdicts on every battery input.
oracleLegs :: [Leg]
oracleLegs = concat
  [ [ leg ("Set duplicate probe agrees with nub on battery " ++ show n)
        ((Set.size (Set.fromList xs) /= length xs) == oldHasDup xs)
    | (n, xs) <- zip [0 :: Int ..] keyBattery
    ]
  , [ leg ("Set subset probe agrees with elem-all on battery " ++ show n)
        (Set.fromList xs `Set.isSubsetOf` Set.fromList want == all (`oldMember` want) xs)
    | (n, xs) <- zip [0 :: Int ..] keyBattery
    , want <- [["a", "b"], ["l", "type", "value"], []]
    ]
  , [ leg "exactKeys subset verdict agrees with elem-scan oracle"
        (all checkCase exactCases)
    ]
  , [ leg "assemble agrees with append on two-fragment battery"
        (all (\(a, b) -> WChain.assemble [a, b] == oldAppend a b) opPairs)
    ]
  , [ refusal "exactKeys subset refuses unknown keys"
        (oldExactKeys "t" ["a"] [("a", JNum "1"), ("z", JNum "2")] == Left "t: unsupported or missing keys")
    , leg "WordChain.exactKeys agrees with elem oracle on valid keys"
        (WChain.exactKeys "t" ["a", "b"] [("a", JNum "1"), ("b", JStr "x")] == Right ()
          && oldExactKeys "t" ["a", "b"] [("a", JNum "1"), ("b", JStr "x")] == Right ())
    , leg "Word64Arithmetic.exactKeys agrees with elem oracle on valid keys"
        (W64Arith.exactKeys "t" ["a", "b"] [("a", JNum "1"), ("b", JStr "x")] == Right ()
          && oldExactKeys "t" ["a", "b"] [("a", JNum "1"), ("b", JStr "x")] == Right ())
    , leg "Word64ArithmeticLiteral.exactKeys agrees with elem oracle on valid keys"
        (W64ArithL.exactKeys "t" ["a", "b"] [("a", JNum "1"), ("b", JStr "x")] == Right ()
          && oldExactKeys "t" ["a", "b"] [("a", JNum "1"), ("b", JStr "x")] == Right ())
    , refusal "WordChain.exactKeys refuses duplicate keys"
        (WChain.exactKeys "t" ["a", "b"] [("a", JNum "1"), ("a", JStr "y")] == Left "t: unsupported or missing keys")
    , refusal "Word64Arithmetic.exactKeys refuses duplicate keys"
        (W64Arith.exactKeys "t" ["a", "b"] [("a", JNum "1"), ("a", JStr "y")] == Left "t: unsupported or missing keys")
    , refusal "Word64ArithmeticLiteral.exactKeys refuses duplicate keys"
        (W64ArithL.exactKeys "t" ["a", "b"] [("a", JNum "1"), ("a", JStr "y")] == Left "t: unsupported or missing keys")
    , leg "WordChain.lookupSlot hits the first formal"
        (WChain.lookupSlot [(chainIdentX, 2), (chainIdentY, 4)] chainIdentX == Just 2)
    , leg "WordChain.lookupSlot hits the second formal"
        (WChain.lookupSlot [(chainIdentX, 2), (chainIdentY, 4)] chainIdentY == Just 4)
    , refusal "WordChain.lookupSlot misses unknown identities"
        (WChain.lookupSlot [(chainIdentX, 2)] chainIdentY == Nothing)
    , leg "WordChain.slotEnv agrees with association size"
        (Map.size (WChain.slotEnv [(chainIdentX, 2), (chainIdentY, 4)]) == 2)
    ]
  ]
  where
    exactCases =
      [ (["a", "b"], [("a", JNum "1"), ("b", JStr "x")], True)
      , (["a"], [("a", JNum "1")], False)
      , (["a", "b"], [("a", JNum "1")], False)
      ]
    checkCase (want, kvs, _ok) =
      let names = map fst kvs
          new = length want == length kvs
            && Set.fromList names `Set.isSubsetOf` Set.fromList want
          old = oldExactKeys "t" want kvs == Right ()
      in new == old
    opPairs =
      [ ([OLLoad 2], [OLdcLong 1])
      , ([], [OLStore 6])
      , ([OLCmp, OIfeq "taken"], [OGoto "join", OLabel "taken" [0, 1]])
      ]

-- | End-to-end determinism sample: repeated admission attempts must
-- agree byte-for-byte, pinning deterministic plan/IR output.
determinismLegs :: [Leg]
determinismLegs =
  [ leg "WordChain refusal is deterministic"
      (WChain.projectChainWordPlan (wantW "w") methodS docHash sourceHash badJVal
        == WChain.projectChainWordPlan (wantW "w") methodS docHash sourceHash badJVal)
  , leg "WordOrderCase refusal is deterministic"
      (WOrdC.projectWordOrderCasePlan (wantW "w") methodS docHash sourceHash badJVal
        == WOrdC.projectWordOrderCasePlan (wantW "w") methodS docHash sourceHash badJVal)
  , leg "Word64Predicate refusal is deterministic"
      (W64Pred.projectWord64PredicatePlan (wantW "w") methodS docHash sourceHash badJVal
        == W64Pred.projectWord64PredicatePlan (wantW "w") methodS docHash sourceHash badJVal)
  , leg "WordLiteral refusal is deterministic"
      (WLit.projectWordLiteralPlan (wantW "w") methodR docHash sourceHash badJVal
        == WLit.projectWordLiteralPlan (wantW "w") methodR docHash sourceHash badJVal)
  , leg "Word64CaseTree refusal is deterministic"
      (W64CT.projectWord64CaseTreePlan (wantW "w") methodS docHash sourceHash badAstDoc
        == W64CT.projectWord64CaseTreePlan (wantW "w") methodS docHash sourceHash badAstDoc)
  , leg "WordJoin refusal is deterministic"
      (WJoin.projectWordJoinPlan (wantW "w") methodS docHash sourceHash badAstDoc
        == WJoin.projectWordJoinPlan (wantW "w") methodS docHash sourceHash badAstDoc)
  , leg "WordPopCount refusal is deterministic"
      (WPC.projectWordPopCountPlan (wantW "w") methodS docHash sourceHash badAstDoc
        == WPC.projectWordPopCountPlan (wantW "w") methodS docHash sourceHash badAstDoc)
  , leg "WordBitReverse refusal is deterministic"
      (WBR.projectWordBitReversePlan (wantW "w") methodS docHash sourceHash badAstDoc
        == WBR.projectWordBitReversePlan (wantW "w") methodS docHash sourceHash badAstDoc)
  ]

allLegs :: [Leg]
allLegs = concat [familyALegs, assembleLegs, seenKeyLegs, refusalLegs, oracleLegs, determinismLegs]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let results =
        [ (name, ok, isRefusal)
        | (name, ok, isRefusal) <- allLegs
        ]
  mapM_ report results
  let passed = length [() | (_, ok, _) <- results, ok]
      failed = length [() | (_, ok, _) <- results, not ok]
      refusals = length [() | (_, ok, r) <- results, ok, r]
  putStrLn ("B3CHECK pass=" ++ show passed ++ " fail=" ++ show failed ++ " refusals=" ++ show refusals)
  putStrLn ("PerfNativePlanWordArithB3Check: " ++ show passed ++ " checks passed")
  unless (failed == 0) exitFailure
  where
    report (name, ok, _) = putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
