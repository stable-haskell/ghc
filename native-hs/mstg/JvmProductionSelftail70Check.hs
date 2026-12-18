-- SPDX-License-Identifier: Apache-2.0
-- | Triad for same-block tail backedges (slot 70), Note
-- [Same-block tail backedges] in 'JvmProductionLower': a
-- saturated exact tail transfer to the very block being lowered
-- used to emit fiber-bank stores + a fuel-checked @CIReturn@
-- bounce on every iteration, paying the dispatcher loop, the
-- @run@ wrapper's bank loads, and a fresh @$direct@ call for a
-- transfer that never leaves the method.  It now snapshots
-- every actual into fresh temporaries (parallel assignment:
-- a swap @go b a@ cannot observe a half-committed parameter
-- vector), commits the temporaries to the @$direct@
-- parameter slots, and branches to the block entry only on
-- a @Fiber.tryEnterBoundedTail()Z@ grant, asked for only
-- when @fuel > 1@ and every direct dispatcher leg is clear
-- (@checking@ off, @pollFlags@ zero, @raised@ null,
-- @deliveringAsync@ clear, @allocLimitEnabled@ clear,
-- @debugStepping@ clear; the mounted capability's
-- @inboxPending@ leg is re-read inside
-- @tryEnterBoundedTail@ itself).  A grant consumes one fuel
-- and one @cap.tailBudget@ unit (rearmed by the dispatcher;
-- no @leaveBoundedTail@ release, since no Java callee frame
-- exists for an in-place backedge).  Every decline -- fuel
-- spent, a guard leg set, budget spent, or inbox pending --
-- branches to the ordinary bounce, whose single
-- 'fuelChecked' debit is the only debit on that path: the
-- declined grant never double-debits.  The observable
-- contract is the emitted class bytes of this minimal
-- module: the loop arm is the only emitter of the
-- @checking@ \/ @pollFlags@ \/ @raised@ \/ @deliveringAsync@
-- \/ @allocLimitEnabled@ \/ @debugStepping@ field references
-- and the @tryEnterBoundedTail@ method reference here, so
-- their presence\/absence discriminates the arm.
--
-- (R) regression: the swap-shaped self backedge @go b a@ is a
-- word-only module top; the retained loop arm took it in place,
-- but that shape is the scalar lane's and must keep the bounce
-- (no loop-arm field reference at all).  This check fails
-- on the retained parent and passes once tops are gated.
-- (+) a word+ref identity backedge at a top (reference lane
-- present) lowers with the loop arm (fuel plus every guard
-- field reference present -- the direct legs @raised@,
-- @deliveringAsync@, @allocLimitEnabled@ and @debugStepping@
-- are absent on the pre-guard parent, so this check is also
-- that parent's regression); the looped backedge also
-- re-zeroes the body's locals before branching, matching a
-- fresh @$direct@ entry.
-- (+) a local recursive let-no-escape worker with mixed
-- word+ref formals is accepted (the recursive Pap arm,
-- @unsafeSharingEnv@, lowers it end to end).
-- (R)/(+) bounded-tail grant in actual bytecode: in the
-- loop method's code array, a @getfield Fiber.fuel:J@
-- (the read-only @fuel > 1@ precheck) precedes an
-- @invokevirtual Fiber.tryEnterBoundedTail()Z@ (both
-- resolved through the constant pool), which precedes a
-- backward @goto@ to the block entry -- the grant gate
-- precedes the loop branch, and is absent on the parent
-- (which debited fuel inline instead).
-- (-) declined grant, single debit: the loop method holds
-- exactly one @getfield fuel@ \/ @lsub@ \/ @putfield fuel@
-- debit, located after the backward @goto@ in the bail, so
-- a declined grant is charged once by the ordinary bounce
-- and never double-debited.
-- (-) a transfer to a different top and an underapplied
-- self-call (the Pap\/Apply path) lower without the loop arm,
-- and a self-call in a mismatched result shape refuses with
-- the existing result-shape refusal.
-- (R) encoder backedge gate: the word+ref loop above lowers
-- at all (pre-fix the encoder refused every backward branch,
-- loop head included, so the archive is a @Left@), and the
-- emitted method carries a backward @goto@\/@goto_w@.
-- (+) exhausted budget, exact fallback: the same loop method
-- holds exactly one fuel debit, after the backedge in the
-- bail, so a declined bounded-tail grant is charged once by
-- the ordinary bounce.
-- (-) word-only swap top: no loop arm and no backward branch
-- anywhere (the bounce keeps only forward branches).
-- (R) evaluated-Con decline rollback: the decline\/control pair
-- below is one eligible word+ref top whose body is a proper
-- single-word @Con@ case on its reference formal, returning the
-- word field in both.  The decline form is admitted by
-- 'evaluatedConShape' (the positive twin proves the same shape
-- is admitted and kept as a guarded hit), speculatively lowers
-- its arm cleanly, but contains no backedge, so
-- 'evaluatedConHit' must return @st0@ exactly.  Returning the
-- post-allocation state leaks @tagSlot@\/@cSlot@ (2 locals) into
-- the fallback: the decline top's @b0$direct@ @max_locals@
-- then exceeds the control top's @b0$direct@ -- identical
-- except for a default arm, which the shape gate rejects
-- before any allocation, so both run the identical fallback
-- -- by exactly those 2.  Only the entry worker is compared,
-- by exact name @b0$direct@: the one-top class also carries
-- continuation workers @b\<N\>$direct@ (@N@ >= 1), which are
-- different methods.  The control's default body is a literal
-- (no bound variable, no allocated local), so its fallback
-- allocates identically in 'analyzeRefInline'.  The pre-fix
-- parent leaked the same way (its no-backedge branch kept
-- the allocation state, preserving only labels).
-- (+) the same case whose arm tail-applies its own top saturated
-- keeps the scheduler gate (@unwrapIfCon@ present) and loops.
-- (-) the default-arm control never attempts the gated hit (no
-- @unwrapIfCon@), yet lowers through the same fallback.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionSelftail70Check.hs
module Main (main) where

import Control.Monad (guard, unless)
import Data.List (isInfixOf)
import qualified Data.Map as Map
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  (ProductionProgram (..), lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName :: String
unitName = "ghc-internal"; modName = "Selftail70Check"
top :: String -> String -> MstgIdent
top ns n = MstgIdent (Just unitName) (Just modName) ns n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
binder :: MstgIdent -> [String] -> MstgBinder
binder i reps = MstgBinder i (map MstgRep reps) Nothing
funBind :: String -> [MstgBinder] -> [String] -> MstgExpr -> MstgBind
funBind n args res body = MstgBind (binder (top "v" n) [])
  (MClosure "reentrant" "dont-care" [] args body (Just (map MstgRep res)) Nothing)
intP, refP :: MstgIdent -> MstgBinder
intP i = binder i ["int"]
refP i = binder i ["lifted"]
aId, bId, rId, xId :: MstgIdent
aId = loc "a" 6; bId = loc "b" 7; rId = loc "r" 8; xId = loc "x" 9
goId, go2Id :: MstgIdent
goId = top "v" "go"; go2Id = top "v" "go2"
lit3 :: MstgArg
lit3 = MLitArg (NumberLit "int" "3")
-- (R) the swap backedge: both actuals are the block's own
-- word formals, in crossed order (word-only top: gated out).
goBind :: [String] -> MstgExpr -> MstgBind
goBind res body = funBind "go" [intP aId, intP bId] res body
goSwap :: MstgBind
goSwap = goBind ["int"] (MApp goId [MVarArg bId, MVarArg aId])
goUnder :: MstgBind
goUnder = goBind ["lifted"] (MApp goId [MVarArg aId])
-- (+) word+ref identity backedge.
go2Bind :: MstgBind
go2Bind = funBind "go2" [intP aId, refP rId] ["lifted"]
  (MApp go2Id [MVarArg aId, MVarArg rId])
-- (+) local recursive let-no-escape worker, mixed lanes:
-- its body tail-applies itself saturated (word+ref actuals).
goLocalId :: MstgIdent
goLocalId = loc "goL" 20
goLocalBind :: MstgBind
goLocalBind = MstgBind (binder goLocalId ["lifted"])
  (MClosure "jumped-to" "dont-care" [] [intP aId, refP rId]
    (MApp goLocalId [MVarArg aId, MVarArg rId])
    (Just [MstgRep "lifted"]) Nothing)
entryLocal :: MstgBind
entryLocal = funBind "entryL" [intP xId, refP rId] ["lifted"]
  (MLetNoEscape True [goLocalBind]
    (MApp goLocalId [MVarArg xId, MVarArg rId]))
entryBind :: MstgExpr -> MstgBind
entryBind body = funBind "entry" [intP xId] ["int"] body
calleeId :: MstgIdent
calleeId = top "v" "callee"
-- (-) a plain two-formal callee with no self-call anywhere.
calleeBind :: MstgBind
calleeBind = funBind "callee" [intP aId, intP bId] ["int"]
  (MLit (NumberLit "int" "0"))
-- Evaluated-Con rollback fixtures: one eligible word+ref top
-- taking a case on its reference formal over a proper
-- single-word Con.
-- Decline returns the word field (arm valid, no backedge);
-- control adds only a default arm (shape gate rejects before
-- allocation, fallback thereafter identical); positive
-- tail-applies its own top saturated from the same case.
sId, wId :: MstgIdent
sId = loc "s" 11; wId = loc "w" 12
conWId, tyWId :: MstgIdent
conWId = top "d" "MkW"; tyWId = top "t" "W"
mkWCon :: MstgDataCon
mkWCon = MstgDataCon conWId tyWId 1 1 (FieldReps [MstgRep "int"])
loopPId :: MstgIdent
loopPId = top "v" "loopP"
conCase :: Bool -> MstgExpr -> MstgExpr
conCase withDef arm = MCase (MVar rId) (binder sId ["lifted"])
  (MAlgAlt tyWId)
  ([MstgAlt (MDataAlt conWId) [intP wId] arm]
   ++ [MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0")) | withDef])
loopDecline, loopControl, loopPositive :: MstgBind
loopDecline = funBind "loopD" [intP aId, refP rId] ["int"]
  (conCase False (MVar wId))
loopControl = funBind "loopD" [intP aId, refP rId] ["int"]
  (conCase True (MVar wId))
loopPositive = funBind "loopP" [intP aId, refP rId] ["int"]
  (conCase False (MApp loopPId [MVarArg wId, MVarArg sId]))
-- A computed word passed back with the original reference
-- should have the same local footprint as returning that word.
-- The scrutinee arithmetic uses the admitted \"+#\" spelling
-- ('primopArity'\/'primopOps' in 'JvmProductionLower'): the
-- case binder is a stable computed unboxed local (its slot is
-- neither a parameter slot nor stored by any actual), so the
-- backedge commits it directly with no snapshot temporary,
-- exactly the one load the returning control performs.
-- Keep a mixed-lane swap as the parallel-assignment control.
computedActual :: Bool -> MstgBind
computedActual recur = funBind "step" [intP aId, refP rId] ["int"]
  (MCase (MOp (MPrimOp "+#") [MVarArg aId, lit3] [MstgRep "int"] Nothing)
    (intP wId) (MPrimAlt (MstgRep "int"))
    [MstgAlt MDefaultAlt []
       (if recur then MApp (top "v" "step") [MVarArg wId, MVarArg rId]
        else MVar wId)])
go2Twin :: MstgBind
go2Twin = funBind "go2" [intP aId, refP rId] ["lifted"] (MVar rId)
swapMixedId :: MstgIdent
swapMixedId = top "v" "loopSW"
swapMixedBind, swapMixedControl :: MstgBind
swapMixedBind = funBind "loopSW" [intP aId, intP bId, refP rId] ["int"]
  (MApp swapMixedId [MVarArg bId, MVarArg aId, MVarArg rId])
swapMixedControl = funBind "loopSW" [intP aId, intP bId, refP rId] ["int"]
  (MVar aId)
-- After lambda lifting the exit join is an ordinary sibling top.
-- Its saturated exit call must coexist with the loop backedge, but
-- it cannot by itself be evidence for an in-place loop.
liftedExit :: MstgBind
liftedExit = funBind "exit" [intP xId] ["int"] (MVar xId)

withExit :: Bool -> MstgBind
withExit recur = funBind "loopP" [intP aId, refP rId] ["int"]
  (conCase False (MCase (MVar wId) (intP bId) (MPrimAlt (MstgRep "int"))
    [ MstgAlt MDefaultAlt [] step
    , MstgAlt (MLitAlt (NumberLit "int" "1")) [] exitCall ]))
  where
    exitCall = MApp (top "v" "exit") [MVarArg aId]
    step
      | recur = MApp loopPId [MVarArg wId, MVarArg sId]
      | otherwise = exitCall

runTops :: [MstgBind] -> Either String ProductionProgram
runTops = runTopsC []
runTopsC :: [MstgDataCon] -> [MstgBind] -> Either String ProductionProgram
runTopsC cons binds = case lowerProductionArchive [mkMod] of
    Left why -> Left why
    Right (classes, _) -> Right (ProductionProgram modName classes)
  where
    mkMod = MstgModule
      { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
      , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
      , mstgDataCons = cons, mstgTyCons = [], mstgExternals = []
      , mstgItems = [MBindGroup False binds] }
bytesOf :: ProductionProgram -> String
bytesOf prog = map (toEnum . fromIntegral)
  (concatMap (BS.unpack . snd) (prodClasses prog))
has :: String -> Either String ProductionProgram -> Bool
has needle (Right prog) = needle `isInfixOf` bytesOf prog
has _ (Left _) = False
lacks :: String -> Either String ProductionProgram -> Bool
lacks needle r = case r of
  Right prog -> not (needle `isInfixOf` bytesOf prog)
  Left _ -> False
both :: (Either String ProductionProgram -> Bool)
     -> (Either String ProductionProgram -> Bool)
     -> Either String ProductionProgram -> Bool
both p q r = p r && q r
leftWith :: String -> Either String ProductionProgram -> Bool
leftWith needle (Left why) = needle `isInfixOf` why
leftWith _ (Right _) = False
rightB :: Either String ProductionProgram -> Bool
rightB (Right _) = True
rightB (Left _) = False
loopArm :: Either String ProductionProgram -> Bool
loopArm r = all (\n -> has n r)
  ["pollFlags", "checking", "raised", "deliveringAsync"
  , "allocLimitEnabled", "debugStepping", "fuel"
  , "tryEnterBoundedTail"]
noLoop :: Either String ProductionProgram -> Bool
noLoop r = all (\n -> lacks n r)
  ["pollFlags", "checking", "raised", "deliveringAsync"
  , "allocLimitEnabled", "debugStepping", "tryEnterBoundedTail"]
entryCall :: MstgBind
entryCall = entryBind (MApp goId [MVarArg xId, lit3])
-- Minimal class-file reader for the bounded-tail checks:
-- constant pool (utf8\/class\/name-and-type\/fieldref) plus
-- method Code arrays.  Returns the @Fiber.fuel:J@ fieldref
-- indexes and every method code array of one class.
type Bytes = [Int]
data Cp = CpUtf String | CpClass Int | CpNT Int Int | CpField Int Int
  | CpMeth Int Int | CpOther deriving (Eq, Show)
rdU2 :: Bytes -> Maybe (Int, Bytes)
rdU2 (a : b : r) = Just (a * 256 + b, r)
rdU2 _ = Nothing
rdU4 :: Bytes -> Maybe (Int, Bytes)
rdU4 (a : b : c : d : r) = Just (((a * 256 + b) * 256 + c) * 256 + d, r)
rdU4 _ = Nothing
skipB :: Int -> Bytes -> Maybe Bytes
skipB n bs = if length bs >= n then Just (drop n bs) else Nothing
cpEntry :: Bytes -> Maybe (Cp, Int, Bytes)
cpEntry (tag : r) = case tag of
  1 -> do
    (n, r1) <- rdU2 r
    _ <- skipB n r1
    pure (CpUtf (map toEnum (take n r1)), 1, drop n r1)
  3 -> (\bs -> k bs 1) <$> skipB 4 r
  4 -> (\bs -> k bs 1) <$> skipB 4 r
  5 -> (\bs -> k bs 2) <$> skipB 8 r
  6 -> (\bs -> k bs 2) <$> skipB 8 r
  7 -> do
    (i, r1) <- rdU2 r
    pure (CpClass i, 1, r1)
  9 -> do
    (c, r1) <- rdU2 r
    (nt, r2) <- rdU2 r1
    pure (CpField c nt, 1, r2)
  12 -> do
    (nm, r1) <- rdU2 r
    (d, r2) <- rdU2 r1
    pure (CpNT nm d, 1, r2)
  15 -> (\bs -> k bs 1) <$> skipB 3 r
  10 -> do
    (c, r1) <- rdU2 r
    (nt, r2) <- rdU2 r1
    pure (CpMeth c nt, 1, r2)
  _ | tag `elem` [8, 16, 19, 20] -> (\bs -> k bs 1) <$> skipB 2 r
    | tag `elem` [11, 17, 18] -> (\bs -> k bs 1) <$> skipB 4 r
    | otherwise -> Nothing
  where
    k bs n = (CpOther, n, bs)
cpEntry [] = Nothing
parseCp :: Int -> Bytes -> Maybe (Map.Map Int Cp, Bytes)
parseCp count = go 1 Map.empty
  where
    go i acc bs
      | i >= count = Just (acc, bs)
      | otherwise = do
          (e, slots, r) <- cpEntry bs
          go (i + slots) (Map.insert i e acc) r
cpUtf :: Map.Map Int Cp -> Int -> String
cpUtf cp i = case Map.lookup i cp of
  Just (CpUtf s) -> s
  _ -> ""
cpUtfM :: Map.Map Int Cp -> Int -> Maybe String
cpUtfM cp i = case Map.lookup i cp of
  Just (CpUtf s) -> Just s
  _ -> Nothing
skipAttrs :: Map.Map Int Cp -> Bytes -> Maybe Bytes
skipAttrs _cp bs = do
  (n, r) <- rdU2 bs
  go n r
  where
    go 0 r = Just r
    go k r = do
      (_, r1) <- rdU2 r
      (len, r2) <- rdU4 r1
      r3 <- skipB len r2
      go (k - 1) r3
skipMembers :: Map.Map Int Cp -> Bytes -> Maybe Bytes
skipMembers _cp bs = do
  (n, r) <- rdU2 bs
  go n r
  where
    go 0 r = Just r
    go k r = do
      r1 <- skipB 6 r
      r2 <- skipAttrs _cp r1
      go (k - 1) r2
-- The one class decoder: constant pool plus every decoded
-- method.  @cp_count@ is read bounds-checked at offset 8 and
-- every later offset goes through 'rdU2'\/'rdU4'\/'skipB', so
-- a truncated class decodes to 'Nothing' instead of yielding
-- a silently shortened code array.
data Decoded = Decoded (Map.Map Int Cp) [(String, Int, Bytes)]
decodeClass :: Bytes -> Maybe Decoded
decodeClass bs = do
  guard (take 4 bs == [0xCA, 0xFE, 0xBA, 0xBE])
  (cpCount, _) <- rdU2 (drop 8 bs)
  guard (cpCount >= 1)
  (cp, r1) <- parseCp cpCount (drop 10 bs)
  r2 <- skipB 6 r1
  (ic, r3) <- rdU2 r2
  r4 <- skipB (2 * ic) r3
  r5 <- skipMembers cp r4
  (infos, _) <- methodInfos cp r5
  pure (Decoded cp infos)
parseClass :: Bytes -> Maybe ([Int], [Int], [Bytes])
parseClass bs = do
  Decoded cp infos <- decodeClass bs
  let classOf i = case Map.lookup i cp of
        Just (CpClass ni) -> cpUtf cp ni
        _ -> ""
      ntOf i = case Map.lookup i cp of
        Just (CpNT nm d) -> (cpUtf cp nm, cpUtf cp d)
        _ -> ("", "")
      fuels = [ i | (i, CpField c nt) <- Map.toList cp
                  , classOf c == "ghcjvm/rts/Fiber"
                  , ntOf nt == ("fuel", "J") ]
      tails = [ i | (i, CpMeth c nt) <- Map.toList cp
                  , classOf c == "ghcjvm/rts/Fiber"
                  , ntOf nt == ("tryEnterBoundedTail", "()Z") ]
      codes = [code | (_, _, code) <- infos]
  pure (fuels, tails, codes)
-- Method infos (name, max_locals, code) of one class: the
-- Code attribute body is max_stack\/max_locals u2s, a u4
-- code_length, the code, then the exception-table length.
-- A Code body shorter than that header, or whose code_length
-- overruns the attribute body, fails the whole decode
-- instead of being silently dropped or shortened; method
-- and attribute names must resolve to utf8 entries.
methodInfos :: Map.Map Int Cp -> Bytes -> Maybe ([(String, Int, Bytes)], Bytes)
methodInfos cp bs = do
  (n, r) <- rdU2 bs
  (infos, r') <- go n r []
  pure (infos, r')
  where
    go 0 r acc = Just (acc, r)
    go k r acc = do
      (_, r1) <- rdU2 r
      (ni, r2) <- rdU2 r1
      nm <- cpUtfM cp ni
      (_, r3) <- rdU2 r2
      (got, r4) <- goAttrs r3 nm
      go (k - 1) r4 (got ++ acc)
    goAttrs bs2 nm = do
      (n, r) <- rdU2 bs2
      goA n r
      where
        goA 0 r = Just ([], r)
        goA m r = do
          (ai, r1) <- rdU2 r
          anm <- cpUtfM cp ai
          (len, r2) <- rdU4 r1
          rest <- skipB len r2
          got <- if anm == "Code"
                   then codeInfo len (take len r2)
                   else pure []
          (more, r3) <- goA (m - 1) rest
          pure (got ++ more, r3)
        codeInfo alen abody = do
          guard (alen >= 10)
          (_, r1) <- rdU2 abody
          (maxLocals, r2) <- rdU2 r1
          (clen, r3) <- rdU4 r2
          guard (clen + 10 <= alen)
          pure [(nm, maxLocals, take clen r3)]
-- @max_locals@ of the entry worker @b0$direct@ of a one-top
-- module, matched by exact equality: continuation workers
-- @b\<N\>$direct@ (@N@ >= 1) in the same class are different
-- methods and must not be conflated with the entry.  Nothing
-- unless exactly one such method exists in exactly one
-- decodable class entry.
directLocals :: Either String ProductionProgram -> Maybe Int
directLocals (Right prog) = case found of
    [ls] -> Just ls
    _ -> Nothing
  where
    found = [ ls | (_, raw) <- prodClasses prog
                 , Just (Decoded _cp infos) <-
                     [decodeClass (map fromIntegral (BS.unpack raw))]
                 , (nm, ls, _) <- infos, nm == "b0$direct" ]
directLocals (Left _) = Nothing
sameDirectLocals :: Either String ProductionProgram
                 -> Either String ProductionProgram -> Bool
sameDirectLocals a b = case (directLocals a, directLocals b) of
  (Just x, Just y) -> x == y
  _ -> False
moreDirectLocals :: Either String ProductionProgram
                 -> Either String ProductionProgram -> Bool
moreDirectLocals a b = case (directLocals a, directLocals b) of
  (Just x, Just y) -> x > y
  _ -> False
-- Grant order in one code array: a getfield of Fiber.fuel
-- (the read-only fuel>1 precheck) precedes an invokevirtual
-- of Fiber.tryEnterBoundedTail()Z, which precedes a backward
-- goto landing before the invoke (the block entry label).
-- Single debit: exactly one getfield-fuel\/lsub\/putfield-fuel
-- debit in the method, located after that backward goto in
-- the bail, with the spent-fuel iconst_4\/ireturn after it.
-- Bounds-checked byte reads: an out-of-range offset is
-- 'Nothing' (no match), never a crash, so truncated code
-- arrays fail closed in every predicate below.
byteAt :: Bytes -> Int -> Maybe Int
byteAt bs i
  | i < 0 = Nothing
  | otherwise = go i bs
  where
    go _ [] = Nothing
    go 0 (x : _) = Just x
    go k (_ : xs) = go (k - 1) xs
isByte :: Bytes -> Int -> Int -> Bool
isByte bs i v = byteAt bs i == Just v
u2AtM :: Bytes -> Int -> Maybe Int
u2AtM bs i = do
  a <- byteAt bs i
  b <- byteAt bs (i + 1)
  pure (a * 256 + b)
u2IsIn :: Bytes -> Int -> [Int] -> Bool
u2IsIn bs i xs = case u2AtM bs i of
  Just v -> v `elem` xs
  Nothing -> False
s16AtM :: Bytes -> Int -> Maybe Int
s16AtM bs i = do
  v <- u2AtM bs i
  pure (if v >= 32768 then v - 65536 else v)
s32AtM :: Bytes -> Int -> Maybe Int
s32AtM bs i = do
  a <- byteAt bs i
  b <- byteAt bs (i + 1)
  c <- byteAt bs (i + 2)
  d <- byteAt bs (i + 3)
  let v = ((a * 256 + b) * 256 + c) * 256 + d
  pure (if v >= 2147483648 then v - 4294967296 else v)
backAt :: Bytes -> Int -> Int -> Bool
backAt code bound k
  | isByte code k 167 = case s16AtM code (k + 1) of
      Just off -> off < 0 && k + off < bound
      Nothing -> False
  | isByte code k 200 && k + 4 < length code = case s32AtM code (k + 1) of
      Just off -> off < 0 && k + off < bound
      Nothing -> False
  | otherwise = False
decAt :: [Int] -> Bytes -> Int -> Bool
decAt fuels code i = isByte code i 0xB4
  && u2IsIn code (i + 1) fuels
  && any (\j -> isByte code j 0x65 && isByte code (j + 1) 0xB5
                && u2IsIn code (j + 2) fuels)
         [i + 3 .. min (i + 9) (length code - 3)]
decIdxs :: [Int] -> Bytes -> [Int]
decIdxs fuels code = [i | i <- [0 .. length code - 3], decAt fuels code i]
invokeIdxs :: [Int] -> Bytes -> [Int]
invokeIdxs tails code =
  [ i | i <- [0 .. length code - 3]
      , isByte code i 0xB6, u2IsIn code (i + 1) tails ]
methodGrant :: [Int] -> [Int] -> Bytes -> Bool
methodGrant fuels tails code =
  any (\v -> any (\f -> f < v)
                 [ i | i <- [0 .. v - 1]
                     , isByte code i 0xB4
                     , u2IsIn code (i + 1) fuels ]
          && any (\k -> v < k) backsOf)
      invokes
  where
    invokes = invokeIdxs tails code
    backsOf = [ k | k <- [0 .. length code - 2]
                  , backAt code (maybe 0 id (listMin invokes)) k ]
    listMin [] = Nothing
    listMin (x : xs) = Just (foldl min x xs)
methodSingleDebit :: [Int] -> [Int] -> Bytes -> Bool
methodSingleDebit fuels tails code =
  case (invokeIdxs tails code, decIdxs fuels code) of
    (v : _, [d]) ->
      any (\k -> v < k && k < d && any (d <) spents)
          [ k | k <- [v + 1 .. length code - 2], backAt code v k ]
      where
        spents = [ j | j <- [d + 1 .. length code - 2]
                     , isByte code j 7, isByte code (j + 1) 172 ]
    _ -> False
-- Count grants in the entry method only. The fallback continuation
-- can still link a sibling independently of this settled arm.
entryGrants :: String -> Either String ProductionProgram -> Maybe Int
entryGrants name (Right prog) =
  case [ length [i | i <- [0 .. length code - 3], isByte code i 182
                   , u2IsIn code (i + 1) targets]
       | (_, raw) <- prodClasses prog
       , let bytes = map fromIntegral (BS.unpack raw)
       , Just (_, targets, _) <- [parseClass bytes]
       , Just (Decoded _ methods) <- [decodeClass bytes]
       , (method, _, code) <- methods, method == name ] of
    [n] -> Just n
    _ -> Nothing
entryGrants _ (Left _) = Nothing

grantInProg :: Either String ProductionProgram -> Bool
grantInProg (Right prog) = any ok
  [ (fuels, tails, code) | (_, raw) <- prodClasses prog
                  , Just (fuels, tails, codes) <-
                      [parseClass (map fromIntegral (BS.unpack raw))]
                  , code <- codes ]
  where
    ok (fuels, tails, code) = methodGrant fuels tails code
grantInProg (Left _) = False
singleDebitInProg :: Either String ProductionProgram -> Bool
singleDebitInProg (Right prog) = any ok
  [ (fuels, tails, code) | (_, raw) <- prodClasses prog
                  , Just (fuels, tails, codes) <-
                      [parseClass (map fromIntegral (BS.unpack raw))]
                  , code <- codes ]
  where
    ok (fuels, tails, code) = methodSingleDebit fuels tails code
singleDebitInProg (Left _) = False
-- A backward goto\/goto_w (opcode 167\/200, negative signed
-- offset, landing at a non-negative offset before @bound@) in
-- one code array.  Operand bytes equal to 167\/200 that do not
-- land in range do not count.
backGotoAt :: Bytes -> Int -> Int -> Bool
backGotoAt code bound k
  | isByte code k 167 = case s16AtM code (k + 1) of
      Just o -> o < 0 && k + o >= 0 && k + o < bound
      Nothing -> False
  | isByte code k 200 && k + 4 < length code = case s32AtM code (k + 1) of
      Just o -> o < 0 && k + o >= 0 && k + o < bound
      Nothing -> False
  | otherwise = False
-- Some method asks for the bounded-tail grant and branches
-- backward to before that ask (the loop head).
backedgeInProg :: Either String ProductionProgram -> Bool
backedgeInProg (Right prog) = any ok
  [ (tails, code) | (_, raw) <- prodClasses prog
                  , Just (_, tails, codes) <-
                      [parseClass (map fromIntegral (BS.unpack raw))]
                  , code <- codes ]
  where
    ok (tails, code) = case invokeIdxs tails code of
      [] -> False
      (v : _) -> any (\k -> backGotoAt code v k)
                     [v + 1 .. length code - 3]
backedgeInProg (Left _) = False
noBackedgeInProg :: Either String ProductionProgram -> Bool
noBackedgeInProg r = case r of
  Right _ -> not (backedgeInProg r)
  Left _ -> False
checks :: [(String, Bool)]
checks =
  [ ("R-top-wordonly-swap-keeps-bounce",
      both rightB noLoop (runTops [goSwap, entryCall]))
  , ("+word-ref-identity-backedge-loops",
      both rightB loopArm (runTops [go2Bind]))
  , ("+local-rec-letnoescape-mixed-accepted",
      both rightB (has "unsafeSharingEnv") (runTops [entryLocal]))
  , ("R-bounded-tail-grant-precedes-backedge",
      both rightB grantInProg (runTops [go2Bind]))
  , ("-declined-grant-single-debit-after-backedge",
      both rightB singleDebitInProg (runTops [go2Bind]))
  , ("-other-label-keeps-bounce",
      both rightB noLoop
        (runTops [calleeBind, entryBind (MApp calleeId [MVarArg xId, lit3])]))
  , ("-underapplied-self-keeps-pap",
      both rightB (both (has "ofFunction") noLoop) (runTops [goUnder]))
  , ("-mismatched-result-shape-refuses",
      leftWith "result shape mismatch"
        (runTops [goBind ["lifted"] (MApp goId [MVarArg bId, MVarArg aId])
                 , entryCall]))
  , ("R-bent-backedge-mixed-word-ref-lowers",
      both rightB backedgeInProg (runTops [go2Bind]))
  , ("+mixed-word-ref-exhausted-budget-exact-fallback",
      both rightB (both loopArm singleDebitInProg) (runTops [go2Bind]))
  , ("-wordonly-swap-no-backedge",
      both rightB (both noLoop noBackedgeInProg)
        (runTops [goSwap, entryCall]))
  , ("R-settled-loop-grants-only-the-backedge",
      entryGrants "b0$direct" (runTopsC [mkWCon] [withExit True, liftedExit])
        == Just 1)
  , ("+sibling-declared-first-keeps-one-grant",
      entryGrants "b1$direct" (runTopsC [mkWCon] [liftedExit, withExit True])
        == Just 1)
  , ("-declined-settled-arm-emits-no-entry-grant",
      entryGrants "b0$direct" (runTopsC [mkWCon] [withExit False, liftedExit])
        == Just 0)
  , ("R-self-arm-with-lifted-exit",
      both rightB (both (has "unwrapIfCon") backedgeInProg)
        (runTopsC [mkWCon] [withExit True, liftedExit]))
  , ("+lifted-exit-before-loop",
      both rightB (both (has "unwrapIfCon") backedgeInProg)
        (runTopsC [mkWCon] [liftedExit, withExit True]))
  , ("-lifted-exits-alone-keep-the-force",
      both rightB (both (lacks "unwrapIfCon") noBackedgeInProg)
        (runTopsC [mkWCon] [withExit False, liftedExit]))
  , ("R-con-decline-rollback-no-slot-leak",
      both rightB (both (lacks "unwrapIfCon")
        (\r -> sameDirectLocals r (runTopsC [mkWCon] [loopControl])))
        (runTopsC [mkWCon] [loopDecline]))
  , ("+con-guarded-hit-keeps-gate-and-loops",
      both rightB (both (has "unwrapIfCon") backedgeInProg)
        (runTopsC [mkWCon] [loopPositive]))
  , ("-con-default-case-no-gated-hit",
      both rightB (lacks "unwrapIfCon")
        (runTopsC [mkWCon] [loopControl]))
  , ("R-computed-word-backedge-no-extra-locals",
      both rightB (\r -> loopArm r && backedgeInProg r
        && sameDirectLocals r (runTops [computedActual False]))
        (runTops [computedActual True]))
  , ("-field-projection-is-not-a-stable-local",
      both rightB (\r -> loopArm r && backedgeInProg r
        && moreDirectLocals r (runTopsC [mkWCon] [loopDecline]))
        (runTopsC [mkWCon] [loopPositive]))
  , ("+identity-word-ref-no-extra-locals",
      both rightB (\r -> loopArm r
        && sameDirectLocals r (runTops [go2Twin]))
        (runTops [go2Bind]))
  , ("-swap-mixed-ref-snapshots",
      both rightB (\r -> loopArm r
        && moreDirectLocals r (runTops [swapMixedControl]))
        (runTops [swapMixedBind]))
  ]
main :: IO ()
main = do
  let fails = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionSelftail70Check ok=" ++ show (length checks))
