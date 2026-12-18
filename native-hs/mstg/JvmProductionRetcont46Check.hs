-- SPDX-License-Identifier: Apache-2.0
-- | Triad for continuation direct tail links (slot 46), Note
-- [Continuation direct tail links] in 'JvmProductionLower': a
-- return-continuation body (lowered by 'fillRet' through
-- 'withBody', which clears the 'emitBody' current-block mark) whose
-- remainder tail-calls a same-module saturated word-only sibling
-- used to bounce through the dispatcher and the callee's @run@
-- wrapper on every transfer (the measured continuation shape: the
-- continuation pushes its successor, then transfers).  It now
-- snapshots the actuals after its frame has been popped, asks the
-- shared bounded-tail guards, and on a @Fiber.tryEnterBoundedTail@
-- grant invokes the callee @$direct@ worker in-process, refunds
-- with @Fiber.leaveBoundedTail@, and returns its status verbatim;
-- every decline takes the ordinary bounce.  Eligibility is marked
-- only on the post-pop remainder, narrowed to word-only callees
-- (bank state identical to the bounce), and an over-limit widened
-- continuation method re-lowers once without the link.
--
-- (R) regression/positive: a word-only top whose word-case
-- scrutinee is a non-tail call to a sibling word top, and whose
-- default arm tail-calls another saturated word-only sibling top,
-- lowers with the link inside the return-continuation method
-- (grant before @$direct@ invoke before leave, exactly one fuel
-- debit in that method).  Pre-fix the continuation carried no
-- mark, so no link existed anywhere in the module (every top here
-- is word-only and mark-ineligible, so the scrutinee transfer in
-- the worker body cannot link either).
-- (+) the same shape nested one continuation deep also links.
-- (-) a continuation arm calling a saturated word+ref sibling
-- keeps the bounce (word-only narrowing).
-- (-) a continuation arm underapplying the word sibling keeps
-- the Pap\/Apply path.
-- (-) a continuation arm calling the word sibling in a lifted
-- result position refuses with the result-shape refusal.
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionRetcont46Check.hs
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
unitName = "ghc-internal"; modName = "Retcont46Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just modName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
binder :: MstgIdent -> [String] -> MstgBinder
binder i reps = MstgBinder i (map MstgRep reps) Nothing
funBind :: String -> [MstgBinder] -> [String] -> MstgExpr -> MstgBind
funBind n args res body = MstgBind (binder (top n) [])
  (MClosure "reentrant" "dont-care" [] args body (Just (map MstgRep res)) Nothing)
intP, refP :: MstgIdent -> MstgBinder
intP i = binder i ["int"]
refP i = binder i ["lifted"]
aId, bId, rId, sId, s2Id, xId :: MstgIdent
aId = loc "a" 6; bId = loc "b" 7; rId = loc "r" 8
sId = loc "s" 11; s2Id = loc "s" 12; xId = loc "x" 9
calleeWId, scrutWId, calleeWRId :: MstgIdent
calleeWId = top "calleeW"; scrutWId = top "scrutW"; calleeWRId = top "calleeWR"
-- Word-only sibling callee and the non-tail scrutinee sibling.
calleeWBind :: MstgBind
calleeWBind = funBind "calleeW" [intP aId, intP bId] ["int"] (MVar aId)
scrutWBind :: MstgBind
scrutWBind = funBind "scrutW" [intP xId] ["int"] (MVar xId)
-- Word+ref sibling callee (continuation narrowing negative).
calleeWRBind :: MstgBind
calleeWRBind = funBind "calleeWR" [intP aId, refP rId] ["lifted"] (MVar rId)
-- Word case over a non-tail application scrutinee: installs a
-- return continuation ("wcase") whose default arm is the tail call
-- under test.
wcaseApp :: MstgIdent -> MstgExpr -> MstgExpr
wcaseApp sb arm = MCase (MApp scrutWId [MVarArg aId]) (intP sb)
  (MPrimAlt (MstgRep "int")) [MstgAlt MDefaultAlt [] arm]
callW :: MstgExpr
callW = MApp calleeWId [MVarArg aId, MVarArg bId]
workerBind :: MstgBind
workerBind = funBind "worker" [intP aId, intP bId] ["int"] (wcaseApp sId callW)
nestedWorkerBind :: MstgBind
nestedWorkerBind = funBind "workerN" [intP aId, intP bId] ["int"]
  (wcaseApp sId (wcaseApp s2Id callW))
-- The top caller has only word arguments so its scrutinee must bounce.
-- Pass a lifted sibling function to the reference-taking callee inside
-- the continuation. A link anywhere in this module is a failure.
workerRefBind :: MstgBind
workerRefBind = funBind "workerR" [intP aId] ["lifted"]
  (wcaseApp sId (MApp calleeWRId [MVarArg aId, MVarArg calleeWId]))
workerUnderBind :: MstgBind
workerUnderBind = funBind "workerU" [intP aId, intP bId] ["lifted"]
  (wcaseApp sId (MApp calleeWId [MVarArg aId]))
workerBadShapeBind :: MstgBind
workerBadShapeBind = funBind "workerB" [intP aId, intP bId] ["lifted"]
  (wcaseApp sId callW)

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

-- Minimal class decoder (mirrors JvmProductionCrossdirect46Check):
-- constant pool plus every decoded method's Code array, bounds
-- checked so a truncated class decodes to 'Nothing'.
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
      (got, r4) <- goAttrsCp cp r3 nm
      go (k - 1) r4 (got ++ acc)
goAttrsCp :: Map.Map Int Cp -> Bytes -> String -> Maybe ([(String, Int, Bytes)], Bytes)
goAttrsCp cp bs2 nm = do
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
-- attributes.  Skipping the header as a unit keeps the descriptor
-- index from being mistaken for the attribute count.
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
-- Link shape in one method: a $direct invokevirtual strictly
-- between the bounded-tail grant and the leave release, and
-- exactly one fuel debit (putfield of Fiber.fuel; the guard legs
-- only read it).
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
          debits = [ i | i <- [0 .. length code - 3]
                       , byteAt code i == Just 0xB5
                       , maybe False (`elem` fuels) (u2At code (i + 1)) ]
      in case (g, d, l) of
           (gi : _, di : _, li : _) -> gi < di && di < li && length debits == 1
           _ -> False
linkedMethod (Left _) = False

check :: String -> Bool -> IO ()
check name ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  unless ok exitFailure

main :: IO ()
main = do
  let contMod = runTops [calleeWBind, scrutWBind, workerBind]
      nestedMod = runTops [calleeWBind, scrutWBind, nestedWorkerBind]
      refMod = runTops [calleeWBind, calleeWRBind, scrutWBind, workerRefBind]
      underMod = runTops [calleeWBind, scrutWBind, workerUnderBind]
      badShapeMod = runTops [calleeWBind, scrutWBind, workerBadShapeBind]
  check "R-continuation-word-direct-link" (hasLink contMod && linkedMethod contMod)
  check "+nested-continuation-direct-link" (hasLink nestedMod && linkedMethod nestedMod)
  check "-ref-callee-keeps-bounce" (noLink refMod)
  check "-underapplied-keeps-pap" (noLink underMod)
  check "-bad-shape-refuses"
    (leftWith "result shape mismatch" badShapeMod)
  putStrLn "all continuation-direct checks passed"
