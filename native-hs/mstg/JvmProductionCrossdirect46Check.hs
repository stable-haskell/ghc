-- SPDX-License-Identifier: Apache-2.0
-- | Triad for cross-block direct tail links (slot 46), Note
-- [Cross-block direct tail links] in 'JvmProductionLower': a
-- saturated exact tail transfer to a DIFFERENT same-module block
-- (the @tak@ continuation shape @b10 -> b0@, @b11 -> b0@) used to
-- emit fiber-bank stores, @f.next@, and a fuel-checked bounce
-- through @Dispatcher.runInner@ plus the callee's @run@ wrapper on
-- every transfer.  It now snapshots the actuals, asks the same
-- bounded-tail guards as the same-block backedge, and on a
-- @Fiber.tryEnterBoundedTail()Z@ grant invokes the callee's
-- @$direct@ worker in-process, refunds the budget with
-- @Fiber.leaveBoundedTail()V@ unless the fiber parked, and returns the callee status
-- verbatim.  Every decline branches to the ordinary bounce whose
-- single fuel debit is the only debit on that path.  Java nesting
-- is bounded by the capability tail budget (re-armed by the
-- dispatcher per excursion), so the explicit Haskell stack stays
-- load-bearing (INV-STACK-001/004).
--
-- (R) regression/positive: a word+ref top tail-calling a sibling
-- top saturated lowers with the cross-direct arm
-- (@tryEnterBoundedTail@ before a @$direct@ invokevirtual before
-- @leaveBoundedTail@ in the caller method, exactly one fuel
-- debit in that method).  Pre-fix this shape bounced: no
-- @leaveBoundedTail@ reference anywhere.
-- (+) a word-only local no-escape worker tail-calling a sibling
-- top also links directly (local workers are mark-eligible).
-- (-) a word-only module top (mark-ineligible) keeps the bounce.
-- (-) an underapplied cross call keeps the Pap\/Apply path.
-- (-) a cross call in a mismatched result shape refuses with the
-- existing result-shape refusal.
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionCrossdirect46Check.hs
module Main (main) where

import Control.Monad (guard, unless)
import Data.List (isInfixOf, isSuffixOf)
import qualified Data.Map as Map
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  (ProductionProgram (..), lowerProductionArchive)
import System.Exit (exitFailure)

unitName, modName :: String
unitName = "ghc-internal"; modName = "Crossdirect46Check"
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
calleeId, calleeWId :: MstgIdent
calleeId = top "v" "callee"
calleeWId = top "v" "calleeW"
-- Sibling callee (word+ref -> lifted) and its word+ref caller.
calleeBind :: MstgBind
calleeBind = funBind "callee" [intP aId, refP rId] ["lifted"] (MVar rId)
callerBind :: MstgBind
callerBind = funBind "caller" [intP aId, refP rId] ["lifted"]
  (MApp calleeId [MVarArg aId, MVarArg rId])
callerUnderBind :: MstgBind
callerUnderBind = funBind "caller" [intP aId, refP rId] ["lifted"]
  (MApp calleeId [MVarArg aId])
callerBadShapeBind :: MstgBind
callerBadShapeBind = funBind "caller" [intP aId, refP rId] ["int"]
  (MApp calleeId [MVarArg aId, MVarArg rId])
-- Word-only sibling pair.
calleeWBind :: MstgBind
calleeWBind = funBind "calleeW" [intP aId, intP bId] ["int"] (MVar aId)
callerWBind :: MstgBind
callerWBind = funBind "callerW" [intP aId, intP bId] ["int"]
  (MApp calleeWId [MVarArg aId, MVarArg bId])
-- Word-only local worker tail-calling the word-only top.
contId :: MstgIdent
contId = loc "cont" 30
contBind :: MstgBind
contBind = MstgBind (binder contId ["int"])
  (MClosure "jumped-to" "dont-care" [] [intP aId, intP bId]
    (MApp calleeWId [MVarArg bId, MVarArg aId])
    (Just [MstgRep "int"]) Nothing)
entryLocalBind :: MstgBind
entryLocalBind = funBind "entryL" [intP xId] ["int"]
  (MLetNoEscape True [contBind] (MApp contId [MVarArg xId, MVarArg xId]))

runTops :: [MstgBind] -> Either String ProductionProgram
runTops binds = case lowerProductionArchive [mkMod] of
    Left why -> Left why
    Right (classes, _) -> Right (ProductionProgram modName classes)
  where
    mkMod = MstgModule
      { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
      , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
      , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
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
noLink :: Either String ProductionProgram -> Bool
noLink r = lacks "leaveBoundedTail" r && lacks "tryEnterBoundedTail" r
hasLink :: Either String ProductionProgram -> Bool
hasLink = both (has "leaveBoundedTail") (has "tryEnterBoundedTail")

-- Minimal class decoder (mirrors JvmProductionSelftail70Check):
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
skipAttrs :: Bytes -> Maybe Bytes
skipAttrs bs = do
  (n, r) <- rdU2 bs
  go n r
  where
    go 0 r = Just r
    go k r = do
      (_, r1) <- rdU2 r
      (len, r2) <- rdU4 r1
      r3 <- skipB len r2
      go (k - 1) r3
-- A field_info (like a method_info) is access_flags, name_index and
-- descriptor_index (6 bytes), then attributes_count and the
-- attributes.
skipMembers :: Bytes -> Maybe Bytes
skipMembers bs = do
  (n, r) <- rdU2 bs
  go n r
  where
    go 0 r = Just r
    go k r = do
      r1 <- skipB 6 r
      r2 <- skipAttrs r1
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
  r5 <- skipMembers r4
  (infos, _) <- methodInfos cp r5
  pure (Decoded cp infos)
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
-- (name, descriptor) of a constant-pool methodref.
methOf :: Map.Map Int Cp -> Int -> Maybe (String, String)
methOf cp i = case Map.lookup i cp of
  Just (CpMeth c nt) -> case (Map.lookup c cp, Map.lookup nt cp) of
    (Just (CpClass _), Just (CpNT nmI dI)) ->
      Just (cpUtf cp nmI, cpUtf cp dI)
    _ -> Nothing
  _ -> Nothing
fieldOf :: Map.Map Int Cp -> Int -> Maybe (String, String)
fieldOf cp i = case Map.lookup i cp of
  Just (CpField c nt) -> case (Map.lookup c cp, Map.lookup nt cp) of
    (Just (CpClass ni), Just (CpNT nmI dI)) ->
      Just (cpUtf cp ni ++ "." ++ cpUtf cp nmI, cpUtf cp dI)
    _ -> Nothing
  _ -> Nothing
byteAt :: Bytes -> Int -> Maybe Int
byteAt bs i = if i < 0 then Nothing else go i bs
  where go _ [] = Nothing
        go 0 (x : _) = Just x
        go k (_ : xs) = go (k - 1) xs
u2At :: Bytes -> Int -> Maybe Int
u2At bs i = do a <- byteAt bs i; b <- byteAt bs (i + 1); pure (a * 256 + b)
invokePos :: Bytes -> [Int] -> Int -> [Int]
invokePos code idxs opcode =
  [ i | i <- [0 .. length code - 3]
      , byteAt code i == Just opcode, maybe False (`elem` idxs) (u2At code (i + 1)) ]
-- Check the status local and both branch targets in the emitted
-- caller. The BLOCK branch must jump over the receiver load as well
-- as the refund, and both exits must return the original status.
-- See Note [Bounded-tail return on BLOCK].
blockSafe :: Bytes -> Int -> Int -> Bool
blockSafe code direct leave = case local 0x36 0x3B (direct + 3) of
  Nothing -> False
  Just (slot, p) -> case local 0x15 0x1A p of
    Just (loaded, q)
      | loaded == slot, byteAt code q == Just 0x06
      , byteAt code (q + 1) == Just 0x9F
      , Just delta <- u2At code (q + 2)
      , byteAt code (q + 4) == Just 0x2B
      , q + 5 == leave
      , Just end <- returns slot (leave + 3)
      , end == q + 1 + delta
      , Just _ <- returns slot end -> True
    _ -> False
  where
    local op short pos = case byteAt code pos of
      Just b | b == op, Just n <- byteAt code (pos + 1) -> Just (n, pos + 2)
             | b >= short && b < short + 4 -> Just (b - short, pos + 1)
             | b == 0xC4, byteAt code (pos + 1) == Just op
             , Just n <- u2At code (pos + 2) -> Just (n, pos + 4)
      _ -> Nothing
    returns slot pos = case local 0x15 0x1A pos of
      Just (loaded, end) | loaded == slot && byteAt code end == Just 0xAC ->
        Just (end + 1)
      _ -> Nothing

-- Caller-link shape in one method code array: a $direct worker
-- invokevirtual strictly between the bounded-tail grant and the
-- leave release, and exactly one fuel debit (getfield/dup..
-- lsub/putfield pattern counted as one getfield-fuel followed
-- within 12 bytes by lsub/putfield-fuel is approximated by
-- counting lsub-preceded putfield-fuel sites).
linkedMethod :: Either String ProductionProgram -> Bool
linkedMethod (Right prog) = any okClass (prodClasses prog)
  where
    okClass (_, raw) = case decodeClass (map fromIntegral (BS.unpack raw)) of
      Nothing -> False
      Just (Decoded cp infos) -> any (methodOk cp) infos
    methodOk cp (nm, _, code) =
      let methIdx namePred = [ i | (i, _) <- Map.toList cp
                             , Just (mn, _) <- [methOf cp i], namePred mn ]
          grantIdx = methIdx (== "tryEnterBoundedTail")
          leaveIdx = methIdx (== "leaveBoundedTail")
          directIdx = methIdx (\mn -> "$direct" `isSuffixOf` mn && mn /= nm)
          g = invokePos code grantIdx 0xB6
          l = invokePos code leaveIdx 0xB6
          d = invokePos code directIdx 0xB6
          fuels = [ i | (i, _) <- Map.toList cp
                      , fieldOf cp i == Just ("ghcjvm/rts/Fiber.fuel", "J") ]
          -- One fuel debit: exactly one putfield of Fiber.fuel
          -- (the bail bounce's fuelChecked); the guard legs only
          -- read the field.
          debits = [ i | i <- [0 .. length code - 3]
                       , byteAt code i == Just 0xB5
                       , maybe False (`elem` fuels) (u2At code (i + 1)) ]
      in case (g, d, l) of
           (gi : _, di : _, li : _) -> gi < di && di < li && length debits == 1
             && blockSafe code di li
           _ -> False
linkedMethod (Left _) = False

check :: String -> Bool -> IO ()
check name ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  unless ok exitFailure

main :: IO ()
main = do
  let crossMod = runTops [calleeBind, callerBind]
      localMod = runTops [calleeWBind, entryLocalBind]
      wordTopMod = runTops [calleeWBind, callerWBind]
      underMod = runTops [calleeBind, callerUnderBind]
      badShapeMod = runTops [calleeBind, callerBadShapeBind]
  -- A release with no guard, an inverted branch, a branch into the
  -- release, and a return of another slot must all fail the check.
  let arm op off reg = blockSafe
        [0xB6, 0, 1, 0x3D, 0x1C, 0x06, op, 0, off, 0x2B,
         0xB6, 0, 2, 0x1C, 0xAC, reg, 0xAC] 0 10
  check "+block-return-same-slot" (arm 0x9F 9 0x1C)
  check "-bad-block-return" (not (or [arm 0xA0 9 0x1C, arm 0x9F 3 0x1C, arm 0x9F 9 0x1D]))
  check "R-cross-top-direct-link" (hasLink crossMod && linkedMethod crossMod)
  check "+local-worker-direct-link" (hasLink localMod && linkedMethod localMod)
  check "-word-only-top-keeps-bounce" (noLink wordTopMod)
  check "-underapplied-keeps-pap" (noLink underMod)
  check "-bad-shape-refuses"
    (leftWith "result shape mismatch" badShapeMod)
  putStrLn "all cross-direct checks passed"
