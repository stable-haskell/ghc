-- SPDX-License-Identifier: Apache-2.0
-- | MVP lowering to whole-method plan v1: slot-interval
-- allocation, physical-op lowering, admission emission.
--
-- The admitted worker is one actual closed reentrant two-raw-int
-- worker with a real surviving signed @<#@ branch and @+#@/@-#@/
-- @*#@ arms: the FIRST plan instance of the general literal, not a
-- family-selector flag. Inputs are described by 'MvpSpec' (the
-- projection from exported JSTG case JSON to 'MvpSpec' is owned by
-- 'PlanAdmission'; anything outside the shape below refuses here).
--
-- Literal text reuses the @LowerAddLiteral@ canonical-int64 form
-- read-only: 'LowerAddLiteral.checkLitInt64' decides acceptance
-- over a wrapped @JVal@, so this module cannot drift from the
-- frozen T1 literal vocabulary. That module is only imported,
-- never modified.
module PlanLower
  ( Arg (..)
  , Operand (..)
  , Arith (..)
  , MvpSpec (..)
  , Resolved (..)
  , lowerMvpWorker
  , lowerEqualWorker
  , emitAdmission
  , emitAdmissionV11
  , emitAdmissionV12
  , emitAdmissionV13
  , emitAdmissionV14
  , emitAdmissionV17
  , emitAdmissionV18
  , emitAdmissionV19
  , emitAdmissionV110
  , emitAdmissionV111
  , resolveOperand
  , evalArithD, evalBinD, intersectSorted, codeBuilder, sortNub
  , evalArith, evalBin
  ) where

import Jstg.Json (JVal (..))
import qualified LowerAddLiteral as Lal (checkLitInt64)
import PlanModel

-- Note [B3 Lower Single-Pass Code Builder]
-- Arithmetic lowering used to concatenate per-node @(++)@ spines and
-- re-scan init lists with @sort (nub xs)@: @O(N^2)@ on deep
-- arithmetic nests. 'evalArithD' threads a @[Op] -> [Op]@
-- difference list (each op emitted once) and 'sortNubAsc' funnels
-- every init/decl/temps list through one @Set@ construction, so the
-- whole lowering is @O(N log N)@ with byte-identical plans
-- (See Note [B3 Native Plan Core Perf] in PlanModel).

-- | The two raw-int formals: @x@ (first) and @y@ (second).
data Arg = ArgX | ArgY
  deriving (Eq, Show)

-- | A comparison\/arithmetic leaf: either formal or a canonical
-- int64 literal text (validated by the LowerAddLiteral form).
data Operand = OArg Arg | OLit String
  deriving (Eq, Show)

-- | Arithmetic arms over @+#@, @-#@, @*#@ with two's-complement
-- long wrap (== GHC wrap).
data Arith
  = ALeaf Operand
  | AAdd Arith Arith
  | ASub Arith Arith
  | AMul Arith Arith
  deriving (Eq, Show)

-- | The MVP worker description. @specCond@ is the signed @<@
-- comparison (lowered to @lcmp@ + @iflt@); @specThen@ runs when it
-- holds, @specElse@ otherwise. Bank indices are Haskell-chosen
-- immediates; the result word always lands in @w[0]@.
data MvpSpec = MvpSpec
  { specWorker :: WorkerIdent
  , specMethod :: MethodRef
  , specDocHash :: String
  , specSrcHash :: String
  , specBankX :: Integer
  , specBankY :: Integer
  , specCond :: (Operand, Operand)
  , specThen :: Arith
  , specElse :: Arith
  } deriving (Eq, Show)

-- | An operand with its literal text resolved to a value.
data Resolved = RArg Arg | RLit Integer
  deriving (Eq, Show)

-- | Fixed long slots: @x@ at 2, @y@ at 4, arm result at 6.
slotX, slotY, slotRes :: Int
slotX = 2
slotY = 4
slotRes = 6

-- | First free Haskell slot (reserved 0\/1 are immutable).
-- Scratch temps are cat-2 pairs at @8 + 2*d@ reused by nesting
-- depth: a pending left value at depth @d@ always lives in
-- @tempPair d@, so siblings never alias and usage stays within
-- the 16-slot cap for MVP shapes.
firstFree :: Int
firstFree = 8

tempPair :: Int -> Int
tempPair depth = firstFree + 2 * depth

-- | Resolve an operand: formals are positional, literals go
-- through the frozen LowerAddLiteral canonical-int64 gate.
resolveOperand :: Operand -> Either String Resolved
resolveOperand (OArg a) = Right (RArg a)
resolveOperand (OLit text) =
  case Lal.checkLitInt64 (JObj [("lit", litObj)]) of
    Left why -> Left ("condition/armliteral refused: " ++ why)
    Right n -> Right (RLit n)
  where
    litObj = JObj [("l", JStr "number"), ("type", JStr "int"), ("value", JStr text)]

resolveArith :: Arith -> Either String Arith
resolveArith (ALeaf o) = do
  _ <- resolveOperand o
  Right (ALeaf o)
resolveArith (AAdd l r) = AAdd <$> resolveArith l <*> resolveArith r
resolveArith (ASub l r) = ASub <$> resolveArith l <*> resolveArith r
resolveArith (AMul l r) = AMul <$> resolveArith l <*> resolveArith r

-- | Load a resolved leaf value onto the stack.
loadLeaf :: Resolved -> [Op]
loadLeaf (RArg ArgX) = [OLLoad slotX]
loadLeaf (RArg ArgY) = [OLLoad slotY]
loadLeaf (RLit n) = [OLdcLong n]

leafOf :: Operand -> [Op]
leafOf o =
  case resolveOperand o of
    Right r -> loadLeaf r
    Left _ -> []

-- | Evaluate an arithmetic arm at nesting @depth@, leaving
-- nothing on the stack and storing the word to @target@. Each
-- binary node parks its left value in @tempPair depth@ and
-- evaluates both children at @depth+1@: the right child's result
-- lands in @tempPair (depth+1)@ only after its own scratch use of
-- that pair has completed, so no live values alias. Returns the
-- exact used-temp starts (definite-init tracking input: the join
-- label declares the INTERSECTION over incoming paths, which
-- includes exactly the scratch pairs each arm stored).
evalArith :: Arith -> Int -> Int -> ([Op], [Int])
evalArith (ALeaf o) target _ = (leafOf o ++ [OLStore target], [])
evalArith (AAdd l r) target depth = evalBin OLAdd l r target depth
evalArith (ASub l r) target depth = evalBin OLSub l r target depth
evalArith (AMul l r) target depth = evalBin OLMul l r target depth

evalBin :: Op -> Arith -> Arith -> Int -> Int -> ([Op], [Int])
evalBin op l r target depth =
  (evalBinD op l r target depth [], collectBinTemps l r depth
  )
  where
    collectBinTemps el er d =
      tempPair d : tempPair (d + 1)
        : (collectTemps el (d + 1) ++ collectTemps er (d + 1))
    collectTemps (ALeaf _) _ = []
    collectTemps sub dd =
      tempPair dd : tempPair (dd + 1)
        : (collectTemps sl (dd + 1) ++ collectTemps sr (dd + 1))
      where
        (sl, sr) = subChildren sub
    subChildren (AAdd a b) = (a, b)
    subChildren (ASub a b) = (a, b)
    subChildren (AMul a b) = (a, b)
    subChildren (ALeaf _) = error "evalBin.collectTemps: leaf has no children"

-- | Single-pass difference-list evaluator: each op is consed once,
-- no per-node @(++)@ spine
-- (See Note [B3 Lower Single-Pass Code Builder]).
evalArithD :: Arith -> Int -> Int -> ([Op] -> [Op])
evalArithD (ALeaf o) target _ = (leafOf o ++) . (OLStore target :)
evalArithD (AAdd l r) target depth = evalBinD OLAdd l r target depth
evalArithD (ASub l r) target depth = evalBinD OLSub l r target depth
evalArithD (AMul l r) target depth = evalBinD OLMul l r target depth

evalBinD :: Op -> Arith -> Arith -> Int -> Int -> ([Op] -> [Op])
evalBinD op l r target depth =
  evalArithD l (tempPair depth) (depth + 1)
    . evalArithD r (tempPair (depth + 1)) (depth + 1)
    . ([OLLoad (tempPair depth), OLLoad (tempPair (depth + 1)), op, OLStore target] ++)

-- | Canonical bank read: @aload 1; getfield Fiber.w:[J; ldc_int
-- index; laload; lstore dst@.
bankRead :: Integer -> Int -> [Op]
bankRead idx dst = [OALoad 1, OGetField, OLdcInt idx, OLALoad, OLStore dst]

-- | Canonical bank write of @w[0]@: @aload 1; getfield Fiber.w;
-- ldc_int 0; lload src; lastore@.
bankWrite :: Int -> [Op]
bankWrite src = [OALoad 1, OGetField, OLdcInt 0, OLLoad src, OLAStore]

entryLabel, thenLabel, joinLabel :: String
entryLabel = "entry"
thenLabel = "l_then"
joinLabel = "l_join"

-- | Emit the admission assertion: exact 4 keys, hex bindings, the
-- @native-plan-v1@ gate literal. Assertion plus bindings, NOT a
-- semantic proof.
emitAdmission :: WorkerIdent -> String -> String -> Either String Admission
emitAdmission w docH srcH = do
  if all (not . null) [wUnit w, wModule w, wName w, wNs w]
    then Right ()
    else Left "admission worker has an empty identity string"
  checkHash "doc_sha256" docH
  checkHash "source_sha256" srcH
  Right (Admission w docH srcH planGate)
  where
    checkHash ctx text =
      if length text == 64 && all isHexCharLocal text
        then Right ()
        else Left (ctx ++ " is not 64-hex")
    isHexCharLocal c =
      (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

-- | Emit the v1.1 admission assertion (accepted ADR26 amendment): the
-- same exact 4 keys and hex bindings as 'emitAdmission', but the
-- @native-plan-v1.1@ gate literal. The v1 emitter is byte-unchanged.
emitAdmissionV11 :: WorkerIdent -> String -> String -> Either String Admission
emitAdmissionV11 w docH srcH = do
  a <- emitAdmission w docH srcH
  Right (a {aGate = planGateV11})

-- | Emit the v1.2 admission assertion (frozen shift seam): the same
-- exact 4 keys and hex bindings as 'emitAdmission', but the
-- @native-plan-v1.2@ gate literal. The v1 and v1.1 emitters are
-- byte-unchanged.
emitAdmissionV12 :: WorkerIdent -> String -> String -> Either String Admission
emitAdmissionV12 w docH srcH = do
  a <- emitAdmission w docH srcH
  Right (a {aGate = planGateV12})

-- | Emit the v1.3 admission assertion (frozen dynamic-count shift
-- seam): the same exact 4 keys and hex bindings as 'emitAdmission',
-- but the @native-plan-v1.3@ gate literal. The v1, v1.1, and v1.2
-- emitters are byte-unchanged.
emitAdmissionV13 :: WorkerIdent -> String -> String -> Either String Admission
emitAdmissionV13 w docH srcH = do
  a <- emitAdmission w docH srcH
  Right (a {aGate = planGateV13})

-- | ADR 0028's typed FP gate with the same exact keys, identity and hash
-- checks as the original admission. This is an assertion, not a source proof.
emitAdmissionV14 :: WorkerIdent -> String -> String -> Either String Admission
emitAdmissionV14 w docH srcH = do
  a <- emitAdmission w docH srcH
  Right (a {aGate = planGateV14})

-- | Goal29 step5's multiply gate with the same exact keys, identity
-- and hash checks as the original admission: the @native-plan-v1.7@
-- gate literal. Earlier emitters are byte-unchanged. This is an
-- assertion, not a source proof.
emitAdmissionV17 :: WorkerIdent -> String -> String -> Either String Admission
emitAdmissionV17 w docH srcH = do
  a <- emitAdmission w docH srcH
  Right (a {aGate = planGateV17})

-- | Goal29 step5's division gate with the same exact keys, identity
-- and hash checks as the original admission: the @native-plan-v1.8@
-- gate literal. Earlier emitters are byte-unchanged. This is an
-- assertion, not a source proof.
emitAdmissionV18 :: WorkerIdent -> String -> String -> Either String Admission
emitAdmissionV18 w docH srcH = do
  a <- emitAdmission w docH srcH
  Right (a {aGate = planGateV18})

-- | Goal29 step5's conversion gate with the same exact keys, identity
-- and hash checks as the original admission: the @native-plan-v1.9@
-- gate literal. Earlier emitters are byte-unchanged. This is an
-- assertion, not a source proof.
emitAdmissionV19 :: WorkerIdent -> String -> String -> Either String Admission
emitAdmissionV19 w docH srcH = do
  a <- emitAdmission w docH srcH
  Right (a {aGate = planGateV19})

-- | Goal29 step5's sqrt gate with the same exact keys, identity
-- and hash checks as the original admission: the @native-plan-v1.10@
-- gate literal. Earlier emitters are byte-unchanged. This is an
-- assertion, not a source proof.
emitAdmissionV110 :: WorkerIdent -> String -> String -> Either String Admission
emitAdmissionV110 w docH srcH = do
  a <- emitAdmission w docH srcH
  Right (a {aGate = planGateV110})

-- | Goal29's single-word non-tail frame gate with the same exact
-- keys, identity and hash checks as the original admission: the
-- @native-plan-v1.11@ gate literal. Earlier emitters are
-- byte-unchanged. This is an assertion, not a source proof.
emitAdmissionV111 :: WorkerIdent -> String -> String -> Either String Admission
emitAdmissionV111 w docH srcH = do
  a <- emitAdmission w docH srcH
  Right (a {aGate = planGateV111})

checkBank :: String -> Integer -> Either String ()
checkBank ctx idx =
  if idx >= 0 && idx <= 2147483647
    then Right ()
    else Left (ctx ++ " bank index out of int32 range")

-- | Lower the MVP worker to a whole-method plan. Refuses
-- malformed specs (bad hashes, bank indices, literals, empty
-- worker strings) with no emission, and re-validates the built
-- plan before returning it.
-- | The signed-@<@ lane: @specCond@ lowered to @lcmp@ + @iflt@.
-- Output is byte-identical to the pre-sibling implementation;
-- the pinned structure/golden checks guard it.
lowerMvpWorker :: MvpSpec -> Either String Plan
lowerMvpWorker = lowerCond OIflt

-- | The @==#@ sibling: identical admission, slot, bank, and tail
-- discipline, but the surviving condition lowers to @lcmp@ +
-- @ifeq@. 'MvpSpec' carries no operator tag, so nothing here
-- rewrites one condition into the other: an 'MvpSpec' reaching
-- this function must come from a projector that admitted an
-- actual @==#@ JSTG document (doc/source hashes bind it, and the
-- equality projector refuses non-@==#@ shapes loudly).
lowerEqualWorker :: MvpSpec -> Either String Plan
lowerEqualWorker = lowerCond OIfeq

lowerCond :: (String -> Op) -> MvpSpec -> Either String Plan
lowerCond branch spec = do
  let w = specWorker spec
  if all (not . null) [wUnit w, wModule w, wName w, wNs w]
    then Right ()
    else Left "worker has an empty identity string"
  checkBank "x" (specBankX spec)
  checkBank "y" (specBankY spec)
  let (condL, condR) = specCond spec
  _ <- resolveOperand condL
  _ <- resolveOperand condR
  _ <- resolveArith (specThen spec)
  _ <- resolveArith (specElse spec)
  admission <- emitAdmission w (specDocHash spec) (specSrcHash spec)
  let (thenOps, thenUsed) = evalArith (specThen spec) slotRes 0
      (elseOps, elseUsed) = evalArith (specElse spec) slotRes 0
      base = [0, 1, slotX, slotY]
      thenPathInits = sortNubAsc (base ++ thenUsed ++ [slotRes])
      elsePathInits = sortNubAsc (base ++ elseUsed ++ [slotRes])
      joinDecl = intersectSorted thenPathInits elsePathInits
      temps = sortNubAsc (thenUsed ++ elseUsed)
      code = codeBuilder (branch thenLabel) (bankRead (specBankX spec) slotX)
        (bankRead (specBankY spec) slotY) (leafOf condL) (leafOf condR)
        elseOps thenOps joinDecl (bankWrite slotRes)
      slots =
        [SlotDecl slotX 2 TyLong, SlotDecl slotY 2 TyLong, SlotDecl slotRes 2 TyLong]
        ++ [SlotDecl t 2 TyLong | t <- temps]
      plan =
        Plan
          w
          (specMethod spec)
          (specDocHash spec)
          (specSrcHash spec)
          exactReserved
          slots
          code
          admission
  case validatePlan plan of
    Left why -> Left ("lowered plan failed validation: " ++ why)
    Right () -> Right plan

-- | Sorted dedup through one 'Set' construction: @O(N log N)@
-- (See Note [B3 Native Plan Core Perf] in PlanModel).
sortNub :: [Int] -> [Int]
sortNub = sortNubAsc

-- | Intersection of two ascending unique lists in one linear pass:
-- the same result as @sortNub (filter (`elem` a) b)@ without the
-- quadratic membership scan
-- (See Note [B3 Lower Single-Pass Code Builder]).
intersectSorted :: [Int] -> [Int] -> [Int]
intersectSorted [] _ = []
intersectSorted _ [] = []
intersectSorted a@(x : xs) b@(y : ys)
  | x == y = x : intersectSorted xs ys
  | x < y = intersectSorted xs b
  | otherwise = intersectSorted a ys

-- | Single-pass method assembly: one 'concat' over the fixed block
-- skeleton instead of a left-nested @(++)@ spine
-- (See Note [B3 Lower Single-Pass Code Builder]).
codeBuilder :: Op -> [Op] -> [Op] -> [Op] -> [Op] -> [Op] -> [Op] -> [Int] -> [Op] -> [Op]
codeBuilder branchOp bankX bankY condL condR elseOps thenOps joinDecl bankW =
  concat
    [ [OLabel entryLabel [0, 1]]
    , bankX
    , bankY
    , condL
    , condR
    , [OLCmp, branchOp]
    , elseOps
    , [OGoto joinLabel]
    , [OLabel thenLabel [0, 1, slotX, slotY]]
    , thenOps
    , [OLabel joinLabel joinDecl]
    , bankW
    , [OLdcInt 2, OIReturn]
    ]
