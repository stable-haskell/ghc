-- SPDX-License-Identifier: Apache-2.0
--
-- Behavioral check: evaluated-Con hits in return continuations.
--
-- Every fixture is one top of the form: case on a reference formal
-- (forcing a DemandWHNF continuation), whose single arm is a
-- second case on the outer binder.  The second case therefore
-- lowers inside the continuation remainder, where the pre-existing
-- loop-only admission in 'evaluatedConHit' always declined.
--
-- (R) regression: the second case is a proper single-word-Con case
-- whose arm returns the word field.  Pre-fix the continuation
-- method contains no "unwrapIfCon" (the site pays pushContinuation
-- + enterForCaseReturn + pop/take on every activation); post-fix
-- the guarded hit is present and the untouched fallback
-- ("enterForCaseReturn") is still emitted after it.
-- (+) the same continuation remainder with a default-only second
-- case (binder bound as-is) keeps the guarded hit and fallback.
-- (-) a two-alternative second case (shape gate rejects), a
-- let-bodied arm (bounded-body gate rejects), and both shapes at
-- entry-worker level (no continuation remainder, no backedge)
-- never emit "unwrapIfCon", yet still lower through the fallback.
-- Size retry: the inner case replicated in every arm of a padding
-- constructor dispatch inside the continuation remainder.  At
-- fitting sizes the guarded hit is kept; past code_length the
-- kept hit must mark the continuation body fired so 'withBody'
-- replays it with direct links cleared and the hit declines to
-- the exact fallback (pre-fix the oversized method fails assembly
-- instead of lowering).  Far past the limit even the fallback
-- method refuses with the assembler's code_length refusal.
--
-- Oracle: the generated class bytes.  "unwrapIfCon" appears in a
-- program only when a guarded evaluated hit was kept.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionContEvalCheck.hs
module Main (main) where

import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  (ProductionProgram (..), lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName :: String
unitName = "ghc-internal"; modName = "ContEvalCheck"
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
aId, rId, sId, s2Id, wId, w2Id :: MstgIdent
aId = loc "a" 6; rId = loc "r" 8; sId = loc "s" 11; s2Id = loc "s2" 13
wId = loc "w" 12; w2Id = loc "w2" 14
conWId, tyWId :: MstgIdent
conWId = top "d" "MkW"; tyWId = top "t" "W"
mkWCon :: MstgDataCon
mkWCon = MstgDataCon conWId tyWId 1 1 (FieldReps [MstgRep "int"])
lit0 :: MstgExpr
lit0 = MLit (NumberLit "int" "0")
-- Inner cases on the outer binder (a restored LRJava slot inside
-- the continuation remainder).
innerData :: [MstgAlt]
innerData = [MstgAlt (MDataAlt conWId) [intP w2Id] (MVar w2Id)]
innerTwo :: [MstgAlt]
innerTwo = innerData ++ [MstgAlt (MDataAlt conWId) [intP w2Id] lit0]
goLId :: MstgIdent
goLId = loc "goL" 20
innerLet :: MstgExpr
innerLet = MLetNoEscape True
  [MstgBind (binder goLId ["lifted"])
     (MClosure "jumped-to" "dont-care" [] [intP w2Id] (MVar w2Id)
       (Just [MstgRep "int"]) Nothing)]
  (MApp goLId [MVarArg wId])
innerDataLet :: [MstgAlt]
innerDataLet = [MstgAlt (MDataAlt conWId) [intP w2Id] innerLet]
-- One top: outer Con case on the ref formal, arm = inner case.
contTop :: String -> [String] -> [MstgAlt] -> MstgBind
contTop n res inner =
  funBind n [intP aId, refP rId] res
    (MCase (MVar rId) (binder sId ["lifted"]) (MAlgAlt tyWId)
      [MstgAlt (MDataAlt conWId) [intP wId] innerCase])
  where
    innerCase = MCase (MVar sId) (binder s2Id ["lifted"])
      (MAlgAlt tyWId) inner
-- (R) guarded data-case hit inside the continuation remainder.
contHit :: MstgBind
contHit = contTop "contHit" ["int"] innerData
-- (-) shape gate: two data alternatives.
contTwo :: MstgBind
contTwo = contTop "contTwo" ["int"] innerTwo
-- (-) bounded-body gate: let-bodied arm.
contLet :: MstgBind
contLet = contTop "contLet" ["int"] innerDataLet
-- (+) default-only hit inside the continuation remainder.
contDef :: MstgBind
contDef = contTop "contDef" ["lifted"]
  [MstgAlt MDefaultAlt [] (MVar s2Id)]
-- (-) entry level, no continuation remainder and no backedge:
-- the data shape keeps the old decline.
workData :: MstgBind
workData = funBind "workData" [intP aId, refP rId] ["int"]
  (MCase (MVar rId) (binder sId ["lifted"]) (MAlgAlt tyWId)
    [MstgAlt (MDataAlt conWId) [intP wId] (MVar wId)])
-- (-) entry level default-only case: never attempted.
workDef :: MstgBind
workDef = funBind "workDef" [refP rId] ["lifted"]
  (MCase (MVar rId) (binder sId ["lifted"]) (MAlgAlt tyWId)
    [MstgAlt MDefaultAlt [] (MVar sId)])
-- Size fixtures: padding constructor dispatch (nullary-con
-- scrutinee stays in the same method, fixed bytes per arm) nested
-- in the continuation remainder, the inner case in every arm.
padTyId :: MstgIdent
padTyId = top "t" "PadT"
padConId :: Integer -> MstgIdent
padConId i = top "d" ("P" ++ show i)
padCons :: Integer -> [MstgDataCon]
padCons n = [MstgDataCon (padConId i) padTyId i 0 (FieldReps [])
            | i <- [1 .. n]]
pcIds :: [MstgIdent]
pcIds = [loc ("pc" ++ show i) (300 + i) | i <- [1 .. 6]]
chainFrom :: MstgIdent -> [MstgIdent] -> MstgExpr
chainFrom prev [] = MVar prev
chainFrom prev (nxt : rest) =
  MCase (MOp (MPrimOp "+#")
          [MVarArg prev, MLitArg (NumberLit "int" "1")]
          [MstgRep "int"] Nothing)
    (binder nxt ["int"]) (MPrimAlt (MstgRep "int"))
    [MstgAlt MDefaultAlt [] (chainFrom nxt rest)]
bigArmBody :: MstgExpr
bigArmBody = chainFrom w2Id pcIds
innerBigData :: [MstgAlt]
innerBigData = [MstgAlt (MDataAlt conWId) [intP w2Id] bigArmBody]
innerBigDef :: [MstgAlt]
innerBigDef = [MstgAlt MDefaultAlt [] (MVar s2Id)]
psId :: MstgIdent
psId = loc "ps" 400
contTopPad :: String -> [String] -> [MstgAlt] -> Integer -> MstgBind
contTopPad n res inner pads =
  funBind n [intP aId, refP rId] res
    (MCase (MVar rId) (binder sId ["lifted"]) (MAlgAlt tyWId)
      [MstgAlt (MDataAlt conWId) [intP wId] padCase])
  where
    padCase = MCase (MCon (padConId 1) []) (binder psId ["lifted"])
      (MAlgAlt padTyId)
      ([MstgAlt (MDataAlt (padConId i)) [] innerCase | i <- [1 .. pads]]
       ++ [MstgAlt MDefaultAlt [] innerCase])
    innerCase = MCase (MVar sId) (binder s2Id ["lifted"])
      (MAlgAlt tyWId) inner
contBigData :: Integer -> MstgBind
contBigData pads = contTopPad "contBigData" ["int"] innerBigData pads
contBigDef :: Integer -> MstgBind
contBigDef pads = contTopPad "contBigDef" ["lifted"] innerBigDef pads

runTop :: MstgBind -> Either String ProductionProgram
runTop bd = case lowerProductionArchive [mkMod] of
    Left why -> Left why
    Right (classes, _) -> Right (ProductionProgram modName classes)
  where
    mkMod = MstgModule
      { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
      , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
      , mstgDataCons = [mkWCon], mstgTyCons = [], mstgExternals = []
      , mstgItems = [MBindGroup False [bd]] }
runTopPad :: Integer -> MstgBind -> Either String ProductionProgram
runTopPad pads bd = case lowerProductionArchive [mkMod] of
    Left why -> Left why
    Right (classes, _) -> Right (ProductionProgram modName classes)
  where
    mkMod = MstgModule
      { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
      , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
      , mstgDataCons = mkWCon : padCons pads, mstgTyCons = []
      , mstgExternals = [], mstgItems = [MBindGroup False [bd]] }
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
rightB :: Either String ProductionProgram -> Bool
rightB (Right _) = True
rightB (Left _) = False
both :: (Either String ProductionProgram -> Bool)
     -> (Either String ProductionProgram -> Bool)
     -> Either String ProductionProgram -> Bool
both p q r = p r && q r

checks :: [(String, Bool)]
checks =
  [ -- (R) regression: fails pre-fix (no unwrapIfCon anywhere).
    ("R continuation data hit kept", both (has "unwrapIfCon")
       (both (has "enterForCaseReturn") (has "directForceGateClosed"))
       (runTop contHit))
    -- (+) default-only continuation hit, fallback retained.
  , ("+ continuation default hit kept", both (has "unwrapIfCon")
       (both (has "enterForCaseReturn") (has "directForceGateClosed"))
       (runTop contDef))
    -- (-) shape-gated two-alternative inner case.
  , ("- continuation two-alt declines", both (lacks "unwrapIfCon")
       (both (has "enterForCaseReturn") rightB) (runTop contTwo))
    -- (-) bounded-body-gated let arm.
  , ("- continuation let arm declines", both (lacks "unwrapIfCon")
       (both (has "enterForCaseReturn") rightB) (runTop contLet))
    -- (-) no widening to entry workers without a backedge.
  , ("- worker data case declines", both (lacks "unwrapIfCon")
       rightB (runTop workData))
  , ("- worker default case declines", both (lacks "unwrapIfCon")
       rightB (runTop workDef))
    -- (R) size regression: kept data hit crosses code_length in
    -- the continuation method; the retry declines it and the
    -- exact fallback lowers (pre-fix: assembly refusal).
  , ("R continuation data hit oversized retry declines",
      both rightB (both (lacks "unwrapIfCon")
        (has "enterForCaseReturn")) (runTopPad 400 (contBigData 400)))
    -- (+) same retry for the default-only continuation hit.
  , ("+ continuation default hit oversized retry declines",
      both rightB (both (lacks "unwrapIfCon")
        (has "enterForCaseReturn")) (runTopPad 600 (contBigDef 600)))
    -- (+) the padded shape at a fitting size keeps the hit.
  , ("+ small padding continuation hit kept",
      has "unwrapIfCon" (runTopPad 3 (contBigData 3)))
    -- (-) far past the limit even the fallback method refuses.
  , ("- oversized beyond fallback still refused",
      either (isInfixOf "code_length: u2 limit exceeded")
        (const False) (runTopPad 3000 (contBigData 3000)))
  ]

main :: IO ()
main = mapM_ report checks >> finish (filter (not . snd) checks)
  where
    report (n, ok) = hPutStrLn stderr
      ((if ok then "ok   " else "FAIL ") ++ n)
    finish [] = pure ()
    finish bad = hPutStrLn stderr
      ("JvmProductionContEvalCheck: " ++ show (length bad)
       ++ " failing check(s)") >> exitFailure
