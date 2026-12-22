-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the fused wide mul-add (Note [Fused wide mul-add
-- with one shared return continuation] in 'JvmProductionLower'):
-- a strict @integerMul@ case whose result feeds one pinned
-- @integerAdd@ case (either order) as its only use, with the
-- intermediate dead in the escape, must emit exactly one
-- @ghcjvm\/rts\/BigNatOps.evalPositiveWideMulAddOrNull@ trial per
-- pair (the fused hit leg), the escape lowered once inside the
-- shared return continuation, and at most the two ordinary
-- per-case binary trials on the miss leg -- through the public
-- emitter only ('lowerProductionArchive' \/
-- 'lowerProductionArchiveWith').
--
-- * Regression: a 16-operation dependency chain (8 mul-add pairs)
--   emits exactly 8 fused trials, at most 16 ordinary binary
--   trials, and bounded total class bytes (< 24x the 1-pair
--   client), where the triplicating emitter blew up.
-- * Positive: canonical order, commuted add actuals, commuted mul
--   actuals, an escape still naming a first actual, and an escape
--   naming only a same-named shadow of the intermediate.
-- * Negative (no fused trial; ordinary lowering or refusal): the
--   intermediate live in the escape (directly, nested, or only as
--   its callee), add-then-mul, mul-then-mul,
--   mul-then-sub, a spoofed add worker, a literal first actual,
--   the add other operand aliasing a first actual, the
--   intermediate used twice by the add, an unlifted binder on
--   either case, the second callee shadowed by the intermediate,
--   a non-application second scrutinee, a data alternative in
--   the second case, and a single lone mul case.
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionIntegerChainCheck.hs
module Main (main) where

import Control.Monad (unless)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionBootIndex (readProductionBootIndex)
import JvmProductionLower
  ( lowerProductionArchive, lowerProductionArchiveWith )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

intMod :: String
intMod = "GHC.Internal.Bignum.Integer"

intId :: String -> String -> MstgIdent
intId ns n = MstgIdent (Just "ghc-internal") (Just intMod) ns n Nothing Nothing
worker :: String -> MstgIdent
worker = intId "v"
isCon, ipCon, inCon, integerTy :: MstgIdent
isCon = intId "d" "IS"; ipCon = intId "d" "IP"; inCon = intId "d" "IN"
integerTy = intId "t" "Integer"

intCtors :: [MstgDataCon]
intCtors =
  [ MstgDataCon isCon integerTy 1 1 (FieldReps [MstgRep "int"])
  , MstgDataCon ipCon integerTy 2 1 (FieldReps [MstgRep "unlifted"])
  , MstgDataCon inCon integerTy 3 1 (FieldReps [MstgRep "unlifted"]) ]

binder :: MstgIdent -> [String] -> MstgBinder
binder ident reps = MstgBinder ident (map MstgRep reps) Nothing

localId :: String -> Integer -> MstgIdent
localId n k = MstgIdent Nothing Nothing "v" n Nothing (Just k)

aId, bId, uId, r1Id, r2Id, xId, yId, shadowR1Id :: MstgIdent
aId = localId "a" 0; bId = localId "b" 1; uId = localId "u" 2
r1Id = localId "r1" 3; r2Id = localId "r2" 4
xId = localId "x" 20; yId = localId "y" 21
shadowR1Id = localId "r1" 30

mulF, addF, subF :: MstgIdent
mulF = worker "integerMul"; addF = worker "integerAdd"
subF = worker "integerSub"

-- | One pinned worker definition: @name x y = x@ over lifted reps.
workerBind :: String -> MstgBind
workerBind name = MstgBind (binder (worker name) ["lifted"])
  (MClosure "reentrant" "dont-care" []
    [binder xId ["lifted"], binder yId ["lifted"]]
    (MVar xId) (Just [MstgRep "lifted"]) Nothing)

provider :: MstgModule
provider = MstgModule
  { mstgUnit = "ghc-internal", mstgName = intMod, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = intCtors
  , mstgTyCons = [MstgTyCon integerTy [(isCon, 1), (ipCon, 2), (inCon, 3)]]
  , mstgExternals = []
  , mstgItems = [MBindGroup False
      (map workerBind ["integerMul", "integerAdd", "integerSub"])] }

clientId :: MstgIdent
clientId = MstgIdent (Just "main") (Just "IntChainClient") "v" "entry" Nothing Nothing

clientWithParams :: [MstgIdent] -> MstgExpr -> MstgModule
clientWithParams params body = MstgModule
  { mstgUnit = "main", mstgName = "IntChainClient", mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = intCtors
  , mstgTyCons = [MstgTyCon integerTy [(isCon, 1), (ipCon, 2), (inCon, 3)]]
  , mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]] }
  where
    entryBind = MstgBind (binder clientId ["lifted"])
      (MClosure "reentrant" "dont-care" []
        (map (\v -> binder v ["lifted"]) params)
        body (Just [MstgRep "lifted"]) Nothing)

-- | Count @invokestatic@ sites to @IntegerFastOps.evalBinaryOrNull@
-- in one class file: resolve the methodref constant-pool indexes
-- naming the entry, then scan for the opcode followed by either
-- index.  (Sites inside operand bytes of unrelated instructions
-- can only inflate both arms of the comparison alike.)
binaryTrialSites :: BS.ByteString -> Int
binaryTrialSites = trialSites "evalBinaryOrNull"

fusedTrialSites :: BS.ByteString -> Int
fusedTrialSites = trialSites "evalPositiveWideMulAddOrNull"

trialSites :: String -> BS.ByteString -> Int
trialSites name bs
  | BS.length bs < 10 = 0
  | otherwise = length
      [ () | i <- BS.elemIndices 0xB8 bs
           , i + 2 < BS.length bs
           , u2At (i + 1) `elem` refs ]
  where
    u2At i = fromIntegral (BS.index bs i) * 256
               + fromIntegral (BS.index bs (i + 1)) :: Int
    refs = methodRefs bs name

-- | Constant-pool indexes of methodrefs (tag 10) whose name entry
-- is @evalBinaryOrNull@.
methodRefs :: BS.ByteString -> String -> [Int]
methodRefs bs meth = [idx | (idx, 10, _, nameIdx) <- entries
                         , lookup nameIdx nats == Just meth]
  where
    (entries, utf8s) = walk 1 (cpCount bs) (BS.unpack (BS.drop 10 bs))
    nats = [(idx, txt) | (idx, 12, nameIdx, _) <- entries
                        , Just txt <- [lookup nameIdx utf8s]]
    cpCount b = fromIntegral (BS.index b 8) * 256
                  + fromIntegral (BS.index b 9)
    u2AtList n xs = case drop n xs of
      (hi : lo : _) -> fromIntegral hi * 256 + fromIntegral lo
      _ -> 0
    -- Walk entries @(index, tag, field1, field2)@ and the utf8
    -- table @(index, text)@; long/double entries take two slots.
    walk _ _ [] = ([], [])
    walk idx count (tag : more)
      | idx >= count = ([], [])
      | otherwise =
          let (f1, f2, mtext, used, extra) = entryBody tag more
              (es, us) = walk (idx + 1 + extra) count (drop used more)
          in ((idx, tag, f1, f2) : es
             , maybe us (: us) (fmap (\t -> (idx, t)) mtext))
    entryBody 1 xs =
      let len = u2AtList 0 xs
          txt = map (toEnum . fromIntegral)
                  (take len (drop 2 xs)) :: String
      in (len, 0, Just txt, 2 + len, 0)
    entryBody tag xs
      | tag == 3 || tag == 4 = (0, 0, Nothing, 4, 0)
      | tag == 5 || tag == 6 = (0, 0, Nothing, 8, 1)
      | tag == 15 = (intAt 0 xs, u2AtList 1 xs, Nothing, 3, 0)
      | tag `elem` [7, 8, 16, 19, 20] =
          (u2AtList 0 xs, 0, Nothing, 2, 0)
      | tag `elem` [9, 10, 11, 12, 17, 18] =
          (u2AtList 0 xs, u2AtList 2 xs, Nothing, 4, 0)
      | otherwise = (0, 0, Nothing, length xs, 0)
    intAt n xs = case drop n xs of
      (v : _) -> fromIntegral v
      [] -> 0

-- | @(fusedSites, binarySites, totalClassBytes)@ in one emitted
-- | client archive, or the refusal.
archiveCounts :: MstgExpr -> Either String (Int, Int, Int)
archiveCounts = archiveCountsWith [aId, bId, uId]

archiveCountsWith :: [MstgIdent] -> MstgExpr -> Either String (Int, Int, Int)
archiveCountsWith params body = do
  let intBox n k = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") n k Nothing Nothing
      intTy = intBox "t" "Int"
      intCon = intBox "d" "I#"
      charTy = intBox "t" "Char"
      charCon = intBox "d" "C#"
      types = provider
        { mstgName = "GHC.Internal.Types"
        , mstgDataCons = [MstgDataCon intCon intTy 1 1 (FieldReps [MstgRep "int"]), MstgDataCon charCon charTy 1 1 (FieldReps [MstgRep "word"])]
        , mstgTyCons = [MstgTyCon intTy [(intCon, 1)], MstgTyCon charTy [(charCon, 1)]]
        , mstgItems = [] }
  (_, jar) <- lowerProductionArchive [provider, types]
  boot <- readProductionBootIndex jar
  (classes, _) <- lowerProductionArchiveWith boot [clientWithParams params body]
  Right (sum (map (fusedTrialSites . snd) classes)
        , sum (map (binaryTrialSites . snd) classes)
        , sum (map (BS.length . snd) classes))

-- | Exactly one fused trial and at most the two ordinary miss-leg
-- | binary trials.
hasFused :: Either String (Int, Int, Int) -> Bool
hasFused (Right (f, b, _)) = f == 1 && b <= 2
hasFused (Left _) = False

hasShadow :: Either String (Int, Int, Int) -> Bool
hasShadow (Right (1, 3, _)) = True
hasShadow _ = False

-- | No fused trial (ordinary lowering, or a refusal).
noFused :: Either String (Int, Int, Int) -> Bool
noFused (Right (f, _, _)) = f == 0
noFused (Left _) = True

paramId :: Int -> MstgIdent
paramId k = localId ("p" ++ show k) (fromIntegral k)

mulOtherId, addOtherId, r1At, r2At :: Int -> MstgIdent
mulOtherId i = paramId (2 + 2 * i)
addOtherId i = paramId (3 + 2 * i)
r1At i = localId ("mr" ++ show i) (fromIntegral (100 + 2 * i))
r2At i = localId ("ar" ++ show i) (fromIntegral (101 + 2 * i))

-- | @n@ mul-add pairs in dependency chain: each pair's add result
-- | is the next pair's first mul actual; intermediates are dead.
chainExpr :: Int -> MstgExpr
chainExpr n = go 0 aId
  where
    go i prev
      | i >= n = MVar prev
      | otherwise =
          caseApp mulF prev (mulOtherId i) (r1At i)
            (caseApp addF (r1At i) (addOtherId i) (r2At i)
               (go (i + 1) (r2At i)))

chainParams :: Int -> [MstgIdent]
chainParams n = [aId, bId]
  ++ concatMap (\i -> [mulOtherId i, addOtherId i]) [0 .. n - 1]

-- | Linear-growth regression: one fused trial per pair, at most
-- | two ordinary binary trials per pair, and class bytes bounded
-- | by a generous linear factor of the one-pair client.
chainOk :: Int -> Bool
chainOk n = case (archiveCountsWith (chainParams 1) (chainExpr 1)
                 , archiveCountsWith (chainParams n) (chainExpr n)) of
  (Right (_, _, s1), Right (f, b, sn)) ->
    f == n && b <= 2 * n && s1 > 0 && sn < 24 * s1
  _ -> False

varA :: MstgIdent -> MstgArg
varA = MVarArg

litI :: String -> MstgArg
litI n = MLitArg (NumberLit "int" n)

caseApp :: MstgIdent -> MstgIdent -> MstgIdent -> MstgIdent -> MstgExpr
        -> MstgExpr
caseApp fun a b res inner = MCase (MApp fun [varA a, varA b])
  (binder res ["lifted"]) (MAlgAlt integerTy)
  [MstgAlt MDefaultAlt [] inner]

-- | From the second case onward, canonical order.
tailStage :: MstgExpr
tailStage = caseApp addF r1Id uId r2Id (MVar r2Id)

bodyCanonical :: MstgExpr
bodyCanonical = caseApp mulF aId bId r1Id tailStage

checks :: [(String, Bool)]
checks =
  -- (R) the 16-operation chain stays linear: 8 fused trials, at
  -- most 16 ordinary binary trials, bounded class bytes.
  [ ("R16-chain-linear", chainOk 8)
  , ("+chain1", hasFused (archiveCountsWith (chainParams 1)
                          (chainExpr 1)))
  ]
  -- (+) one fused trial, escape (with the dead intermediate)
  -- lowered once in the shared continuation.
  ++ [ ("+canonical", hasFused (archiveCounts bodyCanonical))
     , ("+commuted-add", hasFused (archiveCounts
        (caseApp mulF aId bId r1Id
          (caseApp addF uId r1Id r2Id (MVar r2Id)))))
     , ("+commuted-mul", hasFused (archiveCounts
        (caseApp mulF bId aId r1Id tailStage)))
     , ("+escape-names-first-actual", hasFused (archiveCounts
        (caseApp mulF aId bId r1Id
          (caseApp addF r1Id uId r2Id (MVar aId)))))
     -- The shadowing escape has an independent multiplication in
     -- addition to the two ordinary trials on the decline path.
     , ("+escape-names-shadow-intermediate", hasShadow (archiveCounts
        (caseApp mulF aId bId r1Id
          (caseApp addF r1Id uId r2Id
            (caseApp mulF aId bId shadowR1Id (MVar shadowR1Id))))))
     ]
  -- (-): declined shapes emit no fused trial.
  ++ [ ("-intermediate-live-in-escape", noFused (archiveCounts
        (caseApp mulF aId bId r1Id
          (caseApp addF r1Id uId r2Id (MVar r1Id)))))
     , ("-intermediate-live-nested-in-escape", noFused (archiveCounts
        (caseApp mulF aId bId r1Id
          (caseApp addF r1Id uId r2Id
            (caseApp mulF r1Id uId xId (MVar xId))))))
     , ("-intermediate-only-callee-in-escape", noFused (archiveCounts
        (caseApp mulF aId bId r1Id
          (caseApp addF r1Id uId r2Id
            (MApp r1Id [varA aId, varA bId])))))
     , ("-add-then-mul", noFused (archiveCounts
        (caseApp addF aId bId r1Id
          (caseApp mulF r1Id uId r2Id (MVar r2Id)))))
     , ("-mul-then-mul", noFused (archiveCounts
        (caseApp mulF aId bId r1Id
          (caseApp mulF r1Id uId r2Id (MVar r2Id)))))
     , ("-mul-then-sub", noFused (archiveCounts
        (caseApp mulF aId bId r1Id
          (caseApp subF r1Id uId r2Id (MVar r2Id)))))
     , ("-spoofed-add-worker", noFused (archiveCounts
        (caseApp mulF aId bId r1Id
          (caseApp (worker "integerAddx") r1Id uId r2Id (MVar r2Id)))))
     , ("-spoofed-mul-worker", noFused (archiveCounts
        (caseApp (worker "integerMulx") aId bId r1Id tailStage)))
     , ("-literal-first-actual", noFused (archiveCounts
        (MCase (MApp mulF [varA aId, litI "3"])
          (binder r1Id ["lifted"]) (MAlgAlt integerTy)
          [MstgAlt MDefaultAlt [] tailStage])))
     , ("-other-aliases-first-actual", noFused (archiveCounts
        (caseApp mulF aId bId r1Id
          (caseApp addF r1Id aId r2Id (MVar r2Id)))))
     , ("-intermediate-twice-in-add", noFused (archiveCounts
        (caseApp mulF aId bId r1Id
          (caseApp addF r1Id r1Id r2Id (MVar r2Id)))))
     , ("-unlifted-first-binder", noFused (archiveCounts
        (MCase (MApp mulF [varA aId, varA bId])
          (binder r1Id ["unlifted"]) (MAlgAlt integerTy)
          [MstgAlt MDefaultAlt [] tailStage])))
     , ("-unlifted-second-binder", noFused (archiveCounts
        (caseApp mulF aId bId r1Id
          (MCase (MApp addF [varA r1Id, varA uId])
            (binder r2Id ["unlifted"]) (MAlgAlt integerTy)
            [MstgAlt MDefaultAlt [] (MVar r2Id)]))))
     , ("-callee-shadowed-by-intermediate", noFused (archiveCounts
        (caseApp mulF aId bId r1Id
          (caseApp r1Id r1Id uId r2Id (MVar r2Id)))))
     , ("-second-scrutinee-var", noFused (archiveCounts
        (caseApp mulF aId bId r1Id (MVar uId))))
     , ("-data-alt-second-case", noFused (archiveCounts
        (caseApp mulF aId bId r1Id
          (MCase (MApp addF [varA r1Id, varA uId])
            (binder r2Id ["lifted"]) (MAlgAlt integerTy)
            [MstgAlt (MDataAlt isCon) [binder xId ["int"]]
               (MVar r2Id)]))))
     , ("-lone-mul-case", noFused (archiveCounts
        (caseApp mulF aId bId r1Id (MVar r1Id))))
     , ("-repeated-second-binder", noFused (archiveCounts
        (caseApp mulF aId bId r1Id
          (caseApp addF r1Id uId r1Id (MVar r1Id)))))
    ]

main :: IO ()
main = do
  let fails = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) fails
  case archiveCounts bodyCanonical of
    Left why -> hPutStrLn stderr why
    Right _ -> pure ()
  unless (null fails) exitFailure
  putStrLn ("JvmProductionIntegerChainCheck ok=" ++ show (length checks))
