-- SPDX-License-Identifier: Apache-2.0
-- | Triad for repeated word-field caching in 'analyzeRefInline'
-- (see Note [Cache repeated word fields in one straight-line
-- prefix] in 'JvmProductionLower'): a word field binder re-read
-- its immutable @Con@ through @Con.word@ on every use, so an arm
-- body using one field twice paid the cast plus virtual call
-- twice.  The first projection in a straight-line prefix is now
-- kept and followed by @dup2@\/@lstore@ into a fresh long slot;
-- later projections before any label, branch or base store
-- become one @lload@.
--
-- (R) regression: @case MkW x of MkW w -> w +# w@ emitted two
-- @Con.word@ invokes; it now emits one, with @dup2@\/@lstore@
-- immediately after that invoke and an @lload@ of the stored
-- slot after it.
-- (+) the second field of a two-field constructor used twice
-- caches the same way (the index is part of the match, not a
-- first-field special case).
-- (-) a field used once (@w +# x@) and two distinct fields used
-- once each (@w0 +# w1@) keep every invoke and gain no cache
-- store after any invoke.
-- (-) uses separated by a nested word case's branches are past
-- the first block end: no cache store after any invoke, even
-- though the field is read again inside the nested arms.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionWordcacheCheck.hs
module Main (main) where

import Control.Monad (guard, unless)
import qualified Data.Map as Map
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  (ProductionProgram (..), lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName :: String
unitName = "ghc-internal"; modName = "WordcacheCheck"
top :: String -> String -> MstgIdent
top ns n = MstgIdent (Just unitName) (Just modName) ns n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
binder :: MstgIdent -> [String] -> MstgBinder
binder i reps = MstgBinder i (map MstgRep reps) Nothing
funBind :: String -> [MstgBinder] -> [String] -> MstgExpr -> MstgBind
funBind n args res body = MstgBind (binder (top "v" n) [])
  (MClosure "reentrant" "dont-care" [] args body (Just (map MstgRep res)) Nothing)
intP :: MstgIdent -> MstgBinder
intP i = binder i ["int"]
xId, wId, w0Id, w1Id, sId, bId :: MstgIdent
xId = loc "x" 1; wId = loc "w" 2; w0Id = loc "w0" 3; w1Id = loc "w1" 4
sId = loc "s" 5; bId = loc "b" 6
mkW1Con, mkW2Con, tyWId :: MstgIdent
mkW1Con = top "d" "MkW1"; mkW2Con = top "d" "MkW2"; tyWId = top "t" "W"
mkW1 :: MstgDataCon
mkW1 = MstgDataCon mkW1Con tyWId 1 1 (FieldReps [MstgRep "int"])
mkW2 :: MstgDataCon
mkW2 = MstgDataCon mkW2Con tyWId 1 2 (FieldReps [MstgRep "int", MstgRep "int"])
plus :: MstgIdent -> MstgIdent -> MstgExpr
plus a b = MOp (MPrimOp "+#") [MVarArg a, MVarArg b] [] Nothing
-- | @case MkW1 x of MkW1 w -> arm@ at the entry top.
caseW1 :: MstgExpr -> MstgBind
caseW1 arm = entryOf (MCase (MCon mkW1Con [MVarArg xId])
  (binder sId ["lifted"]) MPolyAlt
  [MstgAlt (MDataAlt mkW1Con) [intP wId] arm])
-- | @case MkW2 x x of MkW2 w0 w1 -> arm@ at the entry top.
caseW2 :: MstgExpr -> MstgBind
caseW2 arm = entryOf (MCase (MCon mkW2Con [MVarArg xId, MVarArg xId])
  (binder sId ["lifted"]) MPolyAlt
  [MstgAlt (MDataAlt mkW2Con) [intP w0Id, intP w1Id] arm])
entryOf :: MstgExpr -> MstgBind
entryOf = funBind "entry" [intP xId] ["int"]
run :: [MstgDataCon] -> MstgBind -> Either String ProductionProgram
run cons bind = case lowerProductionArchive [mkMod] of
    Left why -> Left why
    Right (classes, _) -> Right (ProductionProgram modName classes)
  where
    mkMod = MstgModule
      { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
      , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
      , mstgDataCons = cons, mstgTyCons = [], mstgExternals = []
      , mstgItems = [MBindGroup False [bind]] }
-- The repeated field (R), the second-field twin (+), single use
-- (-), distinct fields (-), and uses across nested-case
-- branches (-).
twiceProg, twiceSecondProg, onceProg, distinctProg, acrossProg
  :: Either String ProductionProgram
twiceProg = run [mkW1] (caseW1 (plus wId wId))
twiceSecondProg = run [mkW2] (caseW2 (plus w1Id w1Id))
onceProg = run [mkW1] (caseW1 (plus wId xId))
distinctProg = run [mkW2] (caseW2 (plus w0Id w1Id))
acrossProg = run [mkW1] (caseW1 (MCase (MVar wId) (binder bId ["int"])
  (MPrimAlt (MstgRep "int"))
  [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (plus wId wId)
  , MstgAlt MDefaultAlt [] (plus wId wId) ]))
-- Minimal class-file reader (adapted from
-- 'JvmProductionSelftail70Check'): constant pool plus method
-- Code arrays, bounds-checked throughout so a truncated class
-- decodes to 'Nothing' instead of a shortened code array.
type Bytes = [Int]
data Cp = CpUtf String | CpClass Int | CpNT Int Int | CpMeth Int Int
  | CpOther deriving (Eq, Show)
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
    (_, r1) <- rdU2 r
    (_, r2) <- rdU2 r1
    pure (CpOther, 1, r2)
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
-- Every decoded method Code array of one class as
-- (word-methodref indexes, code).  A Code body shorter than
-- its header, or whose code_length overruns the attribute
-- body, fails the whole decode.
wordCodes :: Bytes -> Maybe ([Int], [Bytes])
wordCodes bs = do
  guard (take 4 bs == [0xCA, 0xFE, 0xBA, 0xBE])
  (cpCount, _) <- rdU2 (drop 8 bs)
  guard (cpCount >= 1)
  (cp, r1) <- parseCp cpCount (drop 10 bs)
  r2 <- skipB 6 r1
  (ic, r3) <- rdU2 r2
  r4 <- skipB (2 * ic) r3
  r5 <- skipMembers r4
  let classOf i = case Map.lookup i cp of
        Just (CpClass ni) -> cpUtfM cp ni
        _ -> Nothing
      ntOf i = case Map.lookup i cp of
        Just (CpNT nm d) -> (,) <$> cpUtfM cp nm <*> cpUtfM cp d
        _ -> Nothing
      wordRefs = [ i | (i, CpMeth c nt) <- Map.toList cp
                     , classOf c == Just "ghcjvm/rts/Con"
                     , ntOf nt == Just ("word", "(I)J") ]
  codes <- methodCodes cp r5
  pure (wordRefs, codes)
methodCodes :: Map.Map Int Cp -> Bytes -> Maybe [Bytes]
methodCodes cp bs = do
  (n, r) <- rdU2 bs
  go n r []
  where
    go 0 _ acc = pure acc
    go k r acc = do
      (_, r1) <- rdU2 r
      (ni, r2) <- rdU2 r1
      _ <- cpUtfM cp ni
      (_, r3) <- rdU2 r2
      (found, r4) <- goAttrs r3
      go (k - 1) r4 (found ++ acc)
    goAttrs bs2 = do
      (n, r) <- rdU2 bs2
      goA n r
    goA 0 r = Just ([], r)
    goA m r = do
      (ai, r1) <- rdU2 r
      anm <- cpUtfM cp ai
      (len, r2) <- rdU4 r1
      rest <- skipB len r2
      got <- if anm == "Code" then codeInfo len (take len r2) else pure []
      (more, r3) <- goA (m - 1) rest
      pure (got ++ more, r3)
    codeInfo alen abody = do
      guard (alen >= 10)
      (_, r1) <- rdU2 abody
      (_, r2) <- rdU2 r1
      (clen, r3) <- rdU4 r2
      guard (clen + 10 <= alen)
      pure [take clen r3]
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
u2IsIn :: Bytes -> Int -> [Int] -> Bool
u2IsIn bs i xs = case byteAt bs i of
  Just a -> case byteAt bs (i + 1) of
    Just b -> (a * 256 + b) `elem` xs
    Nothing -> False
  Nothing -> False
-- Positions of @invokevirtual@ used to call @Con.word@.
wordInvokes :: [Int] -> Bytes -> [Int]
wordInvokes wordRefs code =
  [ i | i <- [0 .. length code - 3]
      , isByte code i 0xB6, u2IsIn code (i + 1) wordRefs ]
-- The cache slot stored to immediately after a @dup2@ at @k@:
-- plain @lstore@ (0x37, slot) or the short @lstore_n@ forms
-- (0x3F..0x42) the encoder emits for slots 0..3.
storeSlotAfter :: Bytes -> Int -> Maybe Int
storeSlotAfter code k = case byteAt code k of
  Just 0x37 -> byteAt code (k + 1)
  Just b | b >= 0x3F && b <= 0x42 -> Just (b - 0x3F)
  _ -> Nothing
-- A @lload@ of slot @s@ at or after position @from@ (plain
-- 0x16 with operand, or the short 0x1E+s form).
loadsSlot :: Bytes -> Int -> Int -> Bool
loadsSlot code s from = any hit [from .. length code - 1]
  where
    hit j = (isByte code j 0x16 && byteAt code (j + 1) == Just s)
      || (s <= 3 && isByte code j (0x1E + s))
-- Decoded (indexes, codes) of every class of a program;
-- 'Nothing' when any class fails to decode.
decoded :: Either String ProductionProgram -> Maybe [([Int], [Bytes])]
decoded (Right prog) = mapM (wordCodes . map fromIntegral . BS.unpack . snd)
  (prodClasses prog)
decoded (Left _) = Nothing
wordInvokeCount :: Either String ProductionProgram -> Maybe Int
wordInvokeCount r = do
  cs <- decoded r
  pure (sum [length (wordInvokes ws code) | (ws, codes) <- cs, code <- codes])
-- Is a cache store present right after some @Con.word@ invoke,
-- with a matching @lload@ of the same slot afterwards?
cachedAfterInvoke :: Either String ProductionProgram -> Bool
cachedAfterInvoke r = case decoded r of
  Just cs -> any hit [ (ws, code, k)
                     | (ws, codes) <- cs, code <- codes
                     , k <- wordInvokes ws code ]
  Nothing -> False
  where
    hit (_, code, k) = isByte code (k + 3) 0x5C
      && maybe False (\s -> loadsSlot code s (k + 4))
           (storeSlotAfter code (k + 4))
rightB :: Either String ProductionProgram -> Bool
rightB (Right _) = True
rightB (Left _) = False
checks :: [(String, Bool)]
checks =
  [ ("R-twice-one-invoke-cached", rightB twiceProg
      && wordInvokeCount twiceProg == Just 1
      && cachedAfterInvoke twiceProg)
  , ("+second-field-twice-cached", rightB twiceSecondProg
      && wordInvokeCount twiceSecondProg == Just 1
      && cachedAfterInvoke twiceSecondProg)
  , ("-single-use-uncached", rightB onceProg
      && wordInvokeCount onceProg == Just 1
      && not (cachedAfterInvoke onceProg))
  , ("-distinct-fields-uncached", rightB distinctProg
      && wordInvokeCount distinctProg == Just 2
      && not (cachedAfterInvoke distinctProg))
  , ("-across-branches-uncached", rightB acrossProg
      && maybe False (>= 3) (wordInvokeCount acrossProg)
      && not (cachedAfterInvoke acrossProg))
  ]
main :: IO ()
main = do
  let fails = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionWordcacheCheck ok=" ++ show (length checks))
