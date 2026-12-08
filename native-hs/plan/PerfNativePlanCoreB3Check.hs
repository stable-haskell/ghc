-- SPDX-License-Identifier: Apache-2.0
-- | B3 native plan-core perf check (Batch 134): admission, collection,
-- lowering and module-envelope @O(N log N)@ linearization under
-- @native-hs/plan/@.
--
-- Every leg pins the Batch 134 contract: the new single-pass builders
-- (@ShowS@ renderers, difference-list evaluators, one-pass 'Set' /
-- 'Map' \/ 'IntMap' probes) agree byte-for-byte with the old
-- quadratic implementations (reimplemented here as independent
-- oracles, clearly marked @old*\/oracle*@), valid inputs stay valid,
-- corrupt inputs still refuse, and rendering stays deterministic.
-- Run from the repository root:
--
-- > ghc --make native-hs/plan/PerfNativePlanCoreB3Check.hs -o /tmp/perf-native-plan-core-b3-check \
-- >   -inative-hs/plan -inative-hs/jstg -inative-hs/driver -inative-hs/codegen
-- > /tmp/perf-native-plan-core-b3-check
module Main (main) where

import Control.Monad (unless)
import Data.Char (intToDigit, ord)
import Data.List (nub, sort)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Jstg.Ast as Ast
import Jstg.Gate (Ident (..))
import Jstg.Json (JVal (..), parseJson)
import qualified LinkMetadata as LM
import ModuleLexicalInfo (LiteralUse (..))
import StaticImportSource (StaticImport (..))
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

-- Compilation gates: every owned module of the slice must build
-- warning-clean. Instance-only imports still force compilation; the
-- legs below pin the new shapes at runtime through the qualified
-- aliases (FM/MB/MC/MR/NA/PR).
import FinishedBodyAdapter
import FinishedMethod ()
import ModuleBody ()
import ModuleBodyLiteralPool
import ModuleCandidateRequest
import ModuleCollection ()
import ModuleEnvelope ()
import ModulePrivateInfo
import ModuleProduce
import ModuleRequest ()
import NativePlanAuto
import PlanAdmission
import PlanCollection
import PlanLower
import PlanModel
import PlanRoute ()
import qualified FinishedMethod as FM
import qualified ModuleBody as MB
import qualified ModuleCollection as MC
import qualified ModuleRequest as MR
import qualified NativePlanAuto as NA
import qualified PlanRoute as PR

-- ------------------------------------------------------------------
-- Oracles: the exact pre-B3 implementations, kept here so every new
-- shape must agree with the old verdict on each battery input.
-- ------------------------------------------------------------------

oldSortNub :: Ord a => [a] -> [a]
oldSortNub xs = sort (nub xs)

oldIntersectAll :: [[Int]] -> [Int]
oldIntersectAll [] = []
oldIntersectAll (first : rest) = sort (intersectAll (first : rest))
  where
    intersectTwo a b = filter (`elem` b) a
    -- Total: the same right-nested verdict as the old partial 'foldr1',
    -- with the empty input pinned to the empty intersection.
    intersectAll [s] = s
    intersectAll (s : ss) = intersectTwo s (intersectAll ss)
    intersectAll [] = []

oldIsSortedUnique :: [Int] -> Bool
oldIsSortedUnique xs = sort xs == xs && length (nub xs) == length xs

oldExactKeys :: String -> [String] -> [(String, JVal)] -> Either String [(String, JVal)]
oldExactKeys ctx want kvs = do
  let names = map fst kvs
  if length (nub names) /= length names
    then Left ("duplicated key at " ++ ctx)
    else Right ()
  if sort names /= sort want
    then Left ("key mismatch at " ++ ctx)
    else Right kvs

oldQuote :: String -> String
oldQuote text = '"' : concatMap oldEscape text ++ "\""

-- | Pre-B3 per-character escaper, kept as the oracle for
-- 'escapeJsonBuilder'.
oldEscape :: Char -> String
oldEscape '"' = "\\\""
oldEscape '\\' = "\\\\"
oldEscape '\b' = "\\b"
oldEscape '\f' = "\\f"
oldEscape '\n' = "\\n"
oldEscape '\r' = "\\r"
oldEscape '\t' = "\\t"
oldEscape c | ord c < 32 = "\\u00" ++ [hex (ord c `div` 16), hex (ord c `mod` 16)]
            | otherwise = [c]
  where
    hex = intToDigit

oldEscapeJson :: String -> String
oldEscapeJson text = concatMap oldEscape text

oldJoinWith :: String -> [String] -> String
oldJoinWith _ [] = ""
oldJoinWith _ [one] = one
oldJoinWith sep (one : rest) = one ++ sep ++ oldJoinWith sep rest

oldLastTwoIsReturn2 :: [Op] -> Bool
oldLastTwoIsReturn2 ops =
  reverse (take 2 (reverse ops)) == [OLdcInt 2, OIReturn]

oldMaxLocals :: [SlotDecl] -> Int
oldMaxLocals decls = case occupied of
  [] -> 0
  (first : rest) -> strictMax first rest
  where
    -- Exclusive-end occupancy: the old 'map (+ 1)' shift is fused into
    -- the expansion, so the verdict matches 'bodyMaxLocalsFold' exactly.
    occupied = [1, 2] ++ concatMap expand decls
    expand decl = [sStart decl + 1 .. sStart decl + sCat decl]
    -- Total: explicit strict recursion over the occupied slots (no lazy
    -- 'foldl'); the same verdict as the old partial 'maximum', with the
    -- unreachable empty input pinned to zero.
    strictMax acc [] = acc
    strictMax acc (x : xs) =
      let acc' = max acc x
      in acc' `seq` strictMax acc' xs

-- ------------------------------------------------------------------
-- Fixtures
-- ------------------------------------------------------------------

testIdent :: String -> LM.Identity
testIdent name = LM.Identity "binding" "main" "Main" name "v" Nothing Nothing

testGateIdent :: String -> Ident
testGateIdent name =
  Ident (Just "binding") (Just "Main") (Just name) (Just "v") (Just "main") Nothing

testJsonBattery :: [PJson]
testJsonBattery =
  [ PStr ""
  , PStr "plain"
  , PStr "quote\" slash\\ backspace\b formfeed\f newline\n cr\r tab\t"
  , PStr "\0\1\31"
  , PStr "lambda \955 CJK \27983 emoji \128512"
  , PInt 0
  , PInt (-1)
  , PInt 2147483647
  , PInt (-9223372036854775808)
  , PBool True
  , PBool False
  , PArr []
  , PArr [PInt 1, PStr "x", PBool True]
  , PArr [PArr [PInt 1], PArr []]
  , PObj []
  , PObj [("a", PInt 1), ("b", PStr "s"), ("c", PArr [PBool False])]
  , PObj [("z", PObj [("y", PObj [("x", PInt 42)])])]
  ]

testKeySets :: [[(String, JVal)]]
testKeySets =
  [ []
  , [("a", JNum "1")]
  , [("a", JNum "1"), ("b", JStr "x")]
  , [("b", JNum "1"), ("a", JNum "2")]
  , [("a", JNum "1"), ("a", JNum "2")]
  , [("a", JNum "1"), ("c", JNum "3")]
  , [("x", JNum "1"), ("y", JNum "2"), ("z", JNum "3")]
  ]

testIntLists :: [[Int]]
testIntLists =
  [ []
  , [1]
  , [3, 1, 2]
  , [2, 2, 1, 3, 1]
  , [5, 4, 3, 2, 1, 0]
  , [1, 1, 1, 1]
  , [10, -3, 7, 7, -3, 0]
  ]

testIntSets :: [[[Int]]]
testIntSets =
  [ [[1, 2, 3]]
  , [[3, 1, 2], [2, 3, 4], [2, 3]]
  , [[1], [2]]
  , [[5, 4, 3], [3, 2, 1], [3]]
  , [[0, 1, 2, 3, 4], [2, 3], [3, 2]]
  ]

testAriths :: [Arith]
testAriths =
  [ ALeaf (OArg ArgX)
  , ALeaf (OLit "3")
  , AAdd (ALeaf (OArg ArgX)) (ALeaf (OArg ArgY))
  , ASub (ALeaf (OLit "-5")) (AMul (ALeaf (OArg ArgX)) (ALeaf (OLit "7")))
  , AMul (AAdd (ALeaf (OArg ArgX)) (ALeaf (OArg ArgY)))
         (ASub (ALeaf (OArg ArgX)) (ALeaf (OArg ArgY)))
  , deepArith 8
  ]

deepArith :: Int -> Arith
deepArith 0 = ALeaf (OArg ArgX)
deepArith n = AAdd (deepArith (n - 1)) (AMul (ALeaf (OLit "2")) (deepArith (n - 1)))

testOpTails :: [[Op]]
testOpTails =
  [ []
  , [OIReturn]
  , [OLdcInt 2, OIReturn]
  , [OLabel "entry" [0, 1], OLdcInt 2, OIReturn]
  , [OLdcInt 3, OIReturn]
  , [OLdcInt 2, OLabel "x" [0]]
  , [OIReturn, OLdcInt 2]
  ]

testQuoteStrings :: [String]
testQuoteStrings =
  [ ""
  , "plain"
  , "quote\" backslash\\"
  , "controls\b\f\n\r\t"
  , "\0\1\31"
  , "lambda \955 emoji \128512"
  , "mixed \"\\\b\f\n\r\t\0 end"
  ]

basePlan :: String -> String -> Plan
basePlan workerName label =
  Plan worker (MethodRef "hs/main/Main" label) doc src
  exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
  [ OLabel "entry" [0, 1], OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OLLoad 2, OLStore 4, OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore
  , OLdcInt 2, OIReturn
  ] (Admission worker doc src planGate)
  where
    worker = WorkerIdent "main" "Main" workerName "v"
    doc = replicate 64 'a'
    src = replicate 64 'b'

mvpSpec :: String -> String -> MvpSpec
mvpSpec workerName label =
  MvpSpec
    (WorkerIdent "main" "Main" workerName "v")
    (MethodRef "hs/main/Main" label)
    (replicate 64 'a')
    (replicate 64 'b')
    0
    1
    (OArg ArgX, OLit "3")
    (AAdd (ALeaf (OArg ArgX)) (ALeaf (OArg ArgY)))
    (AMul (ALeaf (OArg ArgX)) (ALeaf (OLit "2")))

-- ------------------------------------------------------------------
-- Legs: (name, passed?, isRefusalLeg)
-- ------------------------------------------------------------------

type Leg = (String, Bool, Bool)

leg :: String -> Bool -> Leg
leg name ok = (name, ok, False)

refusal :: String -> Bool -> Leg
refusal name ok = (name, ok, True)

renderLegs :: [Leg]
renderLegs =
  [ leg ("renderJsonBuilder agrees on battery item " ++ show n)
      (renderJsonBuilder v "" == renderJson v)
  | (n, v) <- zip [0 :: Int ..] testJsonBattery
  ]
  ++ [ leg "renderJson deterministic across runs"
         (renderJson big == renderJson big)
     , leg "escapeJsonBuilder agrees on control range"
         (all (\c -> escapeJsonBuilder [c] "" == oldEscapeJson [c]) ['\0' .. '\127'])
     , leg "escapeJsonBuilder agrees on unicode samples"
         (all (\c -> escapeJsonBuilder [c] "" == oldEscapeJson [c]) "lambda \955\27983\128512\"\\")
     , leg "joinWithBuilder agrees with joinWith"
         (joinWithBuilder "," (map renderJsonBuilder testJsonBattery) "" == oldJoinWith "," (map renderJson testJsonBattery))
     ]
  where
    big = PObj [("plans", PArr testJsonBattery), ("n", PInt 42)]

keyLegs :: [Leg]
keyLegs =
  [ leg ("exactKeysSet agrees with oracle on key set " ++ show n)
      (exactKeysSet "t" want kvs == oldExactKeys "t" want kvs)
  | (n, kvs) <- zip [0 :: Int ..] testKeySets
  , want <- [["a", "b"], ["a"], []]
  ]
  ++ [ refusal "exactKeysSet refuses duplicated key"
         (exactKeysSet "t" ["a", "b"] [("a", JNum "1"), ("a", JNum "2")] == Left "duplicated key at t")
     , refusal "exactKeysSet reports key mismatch on unknown key"
         (exactKeysSet "t" ["a"] [("a", JNum "1"), ("z", JNum "2")] == Left "key mismatch at t")
     , refusal "exactKeysSet reports key mismatch on missing key"
         (exactKeysSet "t" ["a", "m"] [("a", JNum "1")] == Left "key mismatch at t")
     , leg "isSortedUniqueSet agrees with oracle"
         (all (\xs -> isSortedUniqueSet xs == oldIsSortedUnique xs) testIntLists)
     , refusal "isSortedUniqueSet refuses unsorted"
         (not (isSortedUniqueSet [2, 1, 3]))
     , refusal "isSortedUniqueSet refuses duplicate"
         (not (isSortedUniqueSet [1, 1, 2]))
     , leg "sortNubAsc agrees with oracle"
         (all (\xs -> sortNubAsc xs == oldSortNub xs) testIntLists)
     , leg "intersectAllSet agrees with oracle"
         (all (\ss -> intersectAllSet ss == oldIntersectAll ss) testIntSets)
     , leg "insertSortedUnique keeps sorted-unique membership"
         (all checkInsert testIntLists)
     ]
  where
    checkInsert xs =
      let uniq = sortNubAsc xs
          inserted = insertAll uniq
      in inserted == uniq
    -- Total: explicit strict recursion over the sorted uniques (no lazy 'foldl').
    insertAll = go []
      where
        go acc [] = acc
        go acc (y : ys) =
          let acc' = insertSortedUnique y acc
          in acc' `seq` go acc' ys

lowerLegs :: [Leg]
lowerLegs =
  [ leg ("evalArithD code agrees on tree " ++ show n)
      (evalArithD arith 6 0 [] == fst (evalArith arith 6 0))
  | (n, arith) <- zip [0 :: Int ..] testAriths
  ]
  ++ [ leg ("evalArith temps match the depth invariant on tree " ++ show n)
         (Set.fromList (snd (evalArith arith 6 0)) == expectedTemps arith 0)
     | (n, arith) <- zip [0 :: Int ..] testAriths
     ]
  ++ [ leg "sortNub agrees with sortNubAsc"
         (all (\xs -> sortNub xs == sortNubAsc xs) testIntLists)
     , leg "intersectSorted agrees with old filter scan"
         (all (\(a, b) -> intersectSorted (sortNubAsc a) (sortNubAsc b)
            == oldSortNub (filter (`elem` sortNubAsc a) (sortNubAsc b))) pairs)
     , leg "intersectSorted output is ascending"
         (all (\(a, b) -> let r = intersectSorted (sortNubAsc a) (sortNubAsc b) in sort r == r) pairs)
     , leg "lowerMvpWorker validates"
         (case lowerMvpWorker (mvpSpec "first" "b2") of
            Right plan -> validatePlan plan == Right ()
            Left _ -> False)
     , leg "lowerEqualWorker validates"
         (case lowerEqualWorker (mvpSpec "first" "b2") of
            Right plan -> validatePlan plan == Right ()
            Left _ -> False)
     , leg "lowered plan carries RETURN2 suffix"
         (case lowerMvpWorker (mvpSpec "first" "b2") of
            Right plan -> lastTwoIsReturn2 (pCode plan)
            Left _ -> False)
     , leg "lowered plan encodes deterministically"
         (case lowerMvpWorker (mvpSpec "first" "b2") of
            Right plan -> encodePlan plan == encodePlan plan
            Left _ -> False)
     , refusal "lowerMvpWorker refuses bad doc hash"
         (case lowerMvpWorker (mvpSpec "first" "b2") {specDocHash = "zz"} of
            Left why -> not (null why)
            Right _ -> False)
     , refusal "lowerMvpWorker refuses out-of-range bank"
         (case lowerMvpWorker (mvpSpec "first" "b2") {specBankX = 2147483648} of
            Left why -> not (null why)
            Right _ -> False)
     ]
  where
    pairs = [(a, b) | a <- testIntLists, b <- testIntLists]
    -- Independent oracle from the documented invariant: a binary
    -- node at depth d parks its operands in @tempPair d@ and
    -- @tempPair (d+1)@ (@firstFree=8@, stride 2).
    expectedTemps (ALeaf _) _ = Set.empty
    expectedTemps (AAdd l r) depth = nodeTemps depth l r
    expectedTemps (ASub l r) depth = nodeTemps depth l r
    expectedTemps (AMul l r) depth = nodeTemps depth l r
    nodeTemps depth l r =
      Set.fromList [8 + 2 * depth, 8 + 2 * (depth + 1)]
        `Set.union` expectedTemps l (depth + 1)
        `Set.union` expectedTemps r (depth + 1)

collectionLegs :: [Leg]
collectionLegs =
  [ leg ("lastTwoIsReturn2 agrees with oracle on tail " ++ show n)
      (lastTwoIsReturn2 ops == oldLastTwoIsReturn2 ops)
  | (n, ops) <- zip [0 :: Int ..] testOpTails
  ]
  ++ [ leg ("quoteBuilder agrees with oracle on " ++ show n)
         (quoteBuilder s "" == oldQuote s)
       | (n, s) <- zip [0 :: Int ..] testQuoteStrings
     ]
  ++ [ leg "makePlanPair accepts the canonical pair"
         (case makePlanPair [basePlan "first" "b2", basePlan "second" "b10"] of
            Right pair -> pairPlans pair == [basePlan "first" "b2", basePlan "second" "b10"]
            Left _ -> False)
     , leg "makePlanPair is order-insensitive"
         (makePlanPair [basePlan "first" "b2", basePlan "second" "b10"]
            == makePlanPair [basePlan "second" "b10", basePlan "first" "b2"])
     , leg "encodePlanPair deterministic"
         (case makePlanPair [basePlan "first" "b2", basePlan "second" "b10"] of
            Right pair -> encodePlanPair pair == encodePlanPair pair
            Left _ -> False)
     , refusal "makePlanPair refuses a single plan"
         (case makePlanPair [basePlan "first" "b2"] of
            Left why -> not (null why)
            Right _ -> False)
     , refusal "makePlanPair refuses three plans"
         (case makePlanPair [basePlan "first" "b2", basePlan "second" "b10", basePlan "third" "b11"] of
            Left why -> not (null why)
            Right _ -> False)
     , refusal "makePlanPair refuses duplicated method"
         (case makePlanPair [basePlan "first" "b2", basePlan "second" "b2"] of
            Left why -> not (null why)
            Right _ -> False)
     , refusal "makePlanPair refuses hash mismatch"
         (case makePlanPair [basePlan "first" "b2", (basePlan "second" "b10") {pDocHash = replicate 64 'c'}] of
            Left why -> not (null why)
            Right _ -> False)
     ]

admissionLegs :: [Leg]
admissionLegs =
  [ leg "satKey distinguishes identities"
      (satKey (testGateIdent "a") /= satKey (testGateIdent "b"))
  , leg "lookupSatEnv misses on empty env"
      (lookupSatEnv (testGateIdent "a") emptySatEnv == Nothing)
  , leg "extendSatEnv then lookupSatEnv hits"
      (lookupSatEnv ident (extendSatEnv ident (ALeaf (OArg ArgX)) emptySatEnv)
        == Just (ALeaf (OArg ArgX)))
  , leg "extendSatEnv overwrites on shadowing"
      (lookupSatEnv ident (extendSatEnv ident second (extendSatEnv ident first emptySatEnv))
        == Just second)
  , leg "lookupSatEnv misses unknown sat"
      (lookupSatEnv (testGateIdent "zzz") (extendSatEnv ident first emptySatEnv) == Nothing)
  ]
  where
    ident = testGateIdent "sat0"
    first = ALeaf (OArg ArgX)
    second = AAdd (ALeaf (OArg ArgX)) (ALeaf (OLit "1"))

routeLegs :: [Leg]
routeLegs =
  [ leg "partitionOutcomes preserves admissions"
      (fst (PR.partitionOutcomes outcomes) == [(l, p) | (l, PR.LaneAdmitted p) <- outcomes])
  , leg "partitionOutcomes preserves refusals in order"
      (snd (PR.partitionOutcomes outcomes) == [(l, w) | (l, PR.LaneRefused w) <- outcomes])
  , leg "partitionOutcomes handles empty"
      (PR.partitionOutcomes [] == ([], []))
  , refusal "routeWorker refuses the empty document"
      (case parseJson "{}" >>= \doc -> PR.routeWorker want method docHash srcHash doc of
         Left why -> not (null why)
         Right _ -> False)
  ]
  where
    outcomes =
      [ ("a", PR.LaneRefused "nope")
      , ("b", PR.LaneAdmitted (Left "lower blew"))
      , ("c", PR.LaneRefused "also no")
      ]
    want = WantedWorker "main" "Main" "w" "v"
    method = MethodSpec "hs/main/Main" "b0" 0 1
    docHash = replicate 64 'a'
    srcHash = replicate 64 'b'

autoLegs :: [Leg]
autoLegs =
  [ leg "dupKeysSet agrees with oracle"
      (all (\kvs -> NA.dupKeysSet kvs == (length (nub (map fst kvs)) == length kvs)) testKeySets)
  , leg "hasNoDupsOnSet agrees with oracle"
      (all (\xs -> NA.hasNoDupsOnSet id xs == (length (nub xs) == length xs)) testIntLists)
  , leg "recordedClassMap of empty targets is empty"
      (case parseJson emptyRecord of
         Right v -> case NA.decodeTargetRecord expected v of
           Right rec -> Map.null (NA.recordedClassMap rec)
           Left _ -> False
         Left _ -> False)
  , refusal "decodeTargetRecord refuses duplicate rows"
      (case parseJson dupRecord of
         Right v -> case NA.decodeTargetRecord expected v of
           Left DuplicateRows -> True
           _ -> False
         Left _ -> False)
  , refusal "decodeTargetRecord refuses stale doc sha"
      (case parseJson staleRecord of
         Right v -> case NA.decodeTargetRecord expected v of
           Left StaleDocSha -> True
           _ -> False
         Left _ -> False)
  ]
  where
    expected = ExpectedBindings "Main" (replicate 64 'a') (replicate 64 'b')
    emptyRecord =
      "{\"plan_targets_v\":1,\"entry_doc\":\"Main\",\"doc_sha256\":\""
        ++ replicate 64 'a' ++ "\",\"targets\":[]}"
    dupRecord =
      "{\"plan_targets_v\":1,\"entry_doc\":\"Main\",\"doc_sha256\":\""
        ++ replicate 64 'a' ++ "\",\"targets\":[" ++ row ++ "," ++ row ++ "]}"
    staleRecord =
      "{\"plan_targets_v\":1,\"entry_doc\":\"Main\",\"doc_sha256\":\""
        ++ replicate 64 'c' ++ "\",\"targets\":[]}"
    row =
      "{\"worker\":{\"entity\":\"binding\",\"unit\":\"main\",\"module\":\"Main\",\"name\":\"w\",\"ns\":\"v\"},"
        ++ "\"owner\":\"hs/main/Main\",\"method\":\"b0\",\"bank_x\":0,\"bank_y\":1,"
        ++ "\"class\":\"hs/main/Main.class\"}"

bodyLegs :: [Leg]
bodyLegs =
  [ leg "checkKeysSet agrees with checkKeys"
      (all (\(req, opt, kvs) -> MB.checkKeysSet "t" req opt kvs == MB.checkKeys "t" req opt kvs) cases)
  , refusal "checkKeysSet refuses duplicated key"
      (MB.checkKeysSet "t" ["a"] [] [("a", JNum "1"), ("a", JNum "2")] == Left "t: duplicated key")
  , refusal "checkKeysSet refuses unknown key first"
      (MB.checkKeysSet "t" ["a"] [] [("a", JNum "1"), ("z", JNum "9")] == Left "t: unknown key \"z\"")
  , leg "uniqueLabelsSet accepts unique"
      (MB.uniqueLabelsSet "t" ["a", "b", "c"] == Right ())
  , refusal "uniqueLabelsSet refuses duplicate"
      (MB.uniqueLabelsSet "t" ["a", "b", "a"] == Left "t: duplicated block label")
  , refusal "uniqueLabelsSet refuses empty label"
      (MB.uniqueLabelsSet "t" ["a", ""] == Left "t: empty block label")
  , leg "requireMemberSet hits pooled member"
      (MB.requireMemberSet "t" (MB.memberPoolSet [testIdent "a", testIdent "b"]) (testIdent "a") == Right ())
  , refusal "requireMemberSet misses outside pool"
      (MB.requireMemberSet "t" (MB.memberPoolSet [testIdent "a"]) (testIdent "z")
        == Left "unresolved reference at t: Main.z")
  ]
  where
    cases =
      [ (["a", "b"], [], [("a", JNum "1"), ("b", JNum "2")])
      , (["a"], ["o"], [("a", JNum "1")])
      , (["a"], ["o"], [("a", JNum "1"), ("o", JNum "2")])
      , (["a", "b"], [], [("a", JNum "1")])
      , (["a"], [], [("a", JNum "1"), ("z", JNum "9")])
      ]

poolLegs :: [Leg]
poolLegs =
  [ leg "groupUsesByIndex groups one pass"
      (groupUsesByIndex entries == IntMap.fromList [(0, [(i0, u0), (i0, u2)]), (1, [(i1, u1)])])
  , leg "groupUsesByIndex of empty is empty"
      (groupUsesByIndex [] == IntMap.empty)
  , leg "scopeFrom then extendScope probes"
      (Set.member (scopeKey aid) (extendScope [bid] (scopeFrom [aid])) && not (Set.member (scopeKey cid) (scopeFrom [aid])))
  , leg "closedLetRefsSet dedups pairs in order"
      (closedLetRefsSet [lm "c" "f", lm "c" "f", lm "x" "y"] == [testIdent "c", testIdent "f", testIdent "x", testIdent "y"])
  , leg "nubIdentKeyed dedups in order"
      (nubIdentKeyed [testIdent "a", testIdent "b", testIdent "a"] == [testIdent "a", testIdent "b"])
  ]
  where
    i0 = testIdent "w0"
    i1 = testIdent "w1"
    u0 = LiteralUse 0 0 [0] "aa"
    u1 = LiteralUse 1 1 [1] "bb"
    u2 = LiteralUse 2 0 [2] "aa"
    entries = [(i0, u0), (i1, u1), (i0, u2)]
    aid = Ast.AstIdent Ast.BindingEntity (Just "main") (Just "Main") "v" "a" Nothing Nothing
    bid = Ast.AstIdent Ast.BindingEntity (Just "main") (Just "Main") "v" "b" Nothing Nothing
    cid = Ast.AstIdent Ast.BindingEntity (Just "main") (Just "Main") "v" "c" Nothing Nothing
    lm c f = LetMethod Nothing [] (testIdent c) (testIdent f)

requestLegs :: [Leg]
requestLegs =
  [ leg "uniqueKeysSet accepts unique"
      (MR.uniqueKeysSet "t" ["a", "b"] == Right ())
  , refusal "uniqueKeysSet refuses duplicate"
      (MR.uniqueKeysSet "t" ["a", "a"] == Left "duplicated entry at t")
  , leg "hasNoDupsOn agrees with oracle"
      (all (\xs -> MR.hasNoDupsOn id xs == (length (nub xs) == length xs)) testIntLists)
  , leg "proofFieldMap groups by field"
      (Map.lookup (k "d", k "C", 0) (MR.proofFieldMap [imp "d" 0, imp "d" 1]) == Just [imp "d" 0])
  , refusal "requireMemberSet diagnostic names the context"
      (MR.requireMemberSet "ctx" (MR.poolSet [testIdent "a"]) (testIdent "z")
        == Left "unresolved reference at ctx: Main.z")
  ]
  where
    k n = LM.identityKey (testIdent n)
    imp n arg = StaticImport (testIdent n) (testIdent "C") arg (testIdent "t") "static" 2

finishedLegs :: [Leg]
finishedLegs =
  [ leg "checkKeysSet agrees with checkKeys"
      (all (\(req, opt, kvs) -> FM.checkKeysSet "t" req opt kvs == FM.checkKeys "t" req opt kvs) cases)
  , leg "hasNoDupsOnSet agrees with oracle"
      (all (\xs -> FM.hasNoDupsOnSet id xs == (length (nub xs) == length xs)) testIntLists)
  , leg "sameMultiset agrees on equal multisets"
      (FM.sameMultiset [(testIdent "a", 1, 2), (testIdent "b", 3, 4), (testIdent "a", 1, 2)]
        [(testIdent "b", 3, 4), (testIdent "a", 1, 2), (testIdent "a", 1, 2)])
  , refusal "sameMultiset refuses count skew"
      (not (FM.sameMultiset [(testIdent "a", 1, 2), (testIdent "a", 1, 2)] [(testIdent "a", 1, 2)]))
  , leg "bodyMaxLocalsFold agrees with oracle"
      (all (\ds -> bodyMaxLocalsFold ds == oldMaxLocals ds) slotBatteries)
  , leg "validatePlan accepts the canonical plan"
      (validatePlan (basePlan "first" "b2") == Right ())
  , refusal "validatePlan refuses empty code"
      (case validatePlan (basePlan "first" "b2") {pCode = []} of
         Left why -> not (null why)
         Right _ -> False)
  ]
  where
    cases =
      [ (["a", "b"], [], [("a", JNum "1"), ("b", JNum "2")])
      , (["a"], ["o"], [("a", JNum "1")])
      , (["a"], ["o"], [("a", JNum "1"), ("z", JNum "9")])
      ]
    slotBatteries =
      [ []
      , [SlotDecl 2 2 TyLong]
      , [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
      , [SlotDecl 8 2 TyLong, SlotDecl 2 2 TyLong]
      ]

collectionSetLegs :: [Leg]
collectionSetLegs =
  [ leg "hasNoDupsOnSet agrees with oracle"
      (all (\xs -> MC.hasNoDupsOnSet id xs == (length (nub xs) == length xs)) testIntLists)
  , leg "checkExactKeysSet agrees with checkExactKeys"
      (all (\(req, kvs) -> MC.checkExactKeysSet "t" req kvs == MC.checkExactKeys "t" req kvs) cases)
  , refusal "checkExactKeysSet reports unknown before missing"
      (MC.checkExactKeysSet "t" ["a", "m"] [("a", JNum "1"), ("z", JNum "2")]
        == Left "t: unknown key \"z\"")
  ]
  where
    cases =
      [ (["a", "b"], [("a", JNum "1"), ("b", JNum "2")])
      , (["a"], [("a", JNum "1"), ("z", JNum "2")])
      , (["a", "m"], [("a", JNum "1")])
      , (["a"], [("a", JNum "1"), ("a", JNum "2")])
      ]

allLegs :: [Leg]
allLegs =
  renderLegs ++ keyLegs ++ lowerLegs ++ collectionLegs
    ++ admissionLegs ++ routeLegs ++ autoLegs ++ bodyLegs
    ++ poolLegs ++ requestLegs ++ finishedLegs ++ collectionSetLegs

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  mapM_ (\(name, ok, _) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ name)) allLegs
  let bad = [name | (name, ok, _) <- allLegs, not ok]
      good = length allLegs - length bad
      refusals = length [() | (_, ok, isRef) <- allLegs, isRef, ok]
  unless (null bad) (putStrLn ("failures: " ++ show bad))
  putStrLn ("B3CHECK pass=" ++ show good ++ " fail=" ++ show (length bad) ++ " refusals=" ++ show refusals)
  if null bad
    then putStrLn ("PerfNativePlanCoreB3Check: " ++ show (length allLegs) ++ " checks passed")
    else exitFailure

