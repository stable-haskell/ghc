-- SPDX-License-Identifier: Apache-2.0
--
-- Behavioral check: terminal nested-case hits in return
-- continuations (see Note [Terminal nested case in a continuation
-- arm] in JvmProductionLower).
--
-- Every fixture is one top of the form: case on a reference formal
-- (forcing a DemandWHNF continuation), whose single MkW arm cases
-- on the outer binder.  That second case lowers inside the
-- continuation remainder.  Its arm is chosen per fixture:
--
-- (R) regression: the arm is one reference case on another ref
-- formal, whose own arm is let-bodied (the measured sieve shape:
-- a guarded remainder behind an exit join / captured thunk).  The
-- bounded walker declines the second case pre-fix (no
-- "unwrapIfCon" anywhere); post-fix the terminal admission keeps
-- the guarded hit, with the nested case's ordinary prelude +
-- "enterForCaseReturn" fallback still emitted after it.
-- (+) the nested case on the outer binder itself, and a
-- default-only nested case, keep the same guarded hit.
-- (-) cascade head (nested arm heads a further variable ref
-- case), the same cascade hidden behind a let body, non-variable
-- nested scrutinee, two-alternative outer case, reference-lane
-- outer row, and the same shape at entry level all decline: no
-- "unwrapIfCon" anywhere, exact fallback lowers.  The cascade
-- tail is deliberately non-eligible at its own site (five
-- alternatives, over the nested-header bound of four): a global
-- constant-pool scan cannot attribute a hit to a site, so a
-- legitimate terminal hit in the fallback continuation of the
-- cascade tail would mask the outer refusal this leg asserts.
-- The outer decline itself is unchanged: the cascade arm heads
-- a variable reference case, which the arm-head guard rejects.
-- (R) growth: a cascade chain at depths 0..7 whose every level
-- is a qualifying adjacent pair (case on t, arm case on u)
-- recursing behind a non-variable case, which the arm-head
-- guard cannot see through.  On the unbounded terminal code
-- (e3cd54b7c) the hit at each pair fires in both its inline
-- copy and its fallback continuation copy, and the next pair
-- fires again in each, so total class bytes double per level.
-- On the bounded code the one inherited terminal credit per
-- root lineage (spent on the first hit, restored on decline,
-- inherited by every nested body) leaves at most one extra
-- linear copy.  Checked on total generated class bytes: every
-- per-level increment stays within 3x the first increment.
-- (R) oversized nested payload: the nested alternative is a
-- 40-deep default prim-case chain (173 counted nodes: 5 header,
-- 4 per level, 8 for the let tail) whose head passes the
-- arm-head guard, so the unbounded terminal code fires it and
-- duplicates the whole chain; the 128-node preflight declines
-- before firing and the exact fallback lowers once.  (+)
-- A 25-deep chain (113 counted nodes) is within the budget and
-- keeps the hit, so the bound is a size budget, not a blanket
-- decline of long arms.
-- The actual size vector and per-check diagnostics (Left
-- reason, or class names with byte lengths) print to stderr.
--
-- Oracle: generated class bytes.  Standalone:
-- ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionContEvalNestedCheck.hs
module Main (main) where

import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  (ProductionProgram (..), lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName :: String
unitName = "ghc-internal"; modName = "ContEvalNestedCheck"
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
aId, rId, tId, uId, sId, s3Id, wId, w3Id, w4Id, wRId, goLId :: MstgIdent
aId = loc "a" 6; rId = loc "r" 8; tId = loc "t" 21; uId = loc "u" 22
sId = loc "s" 11; s3Id = loc "s3" 23; wId = loc "w" 12
w3Id = loc "w3" 24; w4Id = loc "w4" 25; wRId = loc "wr" 27
goLId = loc "goL" 26
conWId, conWRId, tyWId :: MstgIdent
conWId = top "d" "MkW"; conWRId = top "d" "MkWR"; tyWId = top "t" "W"
mkWCon, mkWRCon :: MstgDataCon
mkWCon = MstgDataCon conWId tyWId 1 1 (FieldReps [MstgRep "int"])
mkWRCon = MstgDataCon conWRId tyWId 2 1 (FieldReps [MstgRep "lifted"])
letBody :: MstgIdent -> MstgExpr
letBody wv = MLetNoEscape True
  [MstgBind (binder goLId ["lifted"])
     (MClosure "jumped-to" "dont-care" [] [intP wv] (MVar wv)
       (Just [MstgRep "int"]) Nothing)]
  (MApp goLId [MVarArg wv])
mkCase :: MstgIdent -> MstgIdent -> [MstgAlt] -> MstgExpr
mkCase scrut bnd alts =
  MCase (MVar scrut) (binder bnd ["lifted"]) (MAlgAlt tyWId) alts
nestedOnT :: MstgExpr
nestedOnT = mkCase tId s3Id [MstgAlt (MDataAlt conWId) [intP w3Id] (letBody w3Id)]
-- The cascade tail: five alternatives exceed the nested-header
-- bound (at most four) at its own site, so its fallback
-- continuation cannot take a legitimate terminal hit that a
-- global "unwrapIfCon" scan would misattribute to the outer
-- cascade site.  Sibling alternatives each bind their own w4
-- (no nesting, hence no shadowing between them).
cascadeBody :: MstgExpr
cascadeBody = mkCase uId s3Id
  (replicate 5 (MstgAlt (MDataAlt conWId) [intP w4Id] (letBody w4Id)))
nestedCascade :: MstgExpr
nestedCascade = mkCase tId s3Id [MstgAlt (MDataAlt conWId) [intP w3Id] cascadeBody]
nestedOnS :: MstgExpr
nestedOnS = mkCase sId s3Id [MstgAlt (MDataAlt conWId) [intP w3Id] (letBody w3Id)]
nestedDef :: MstgExpr
nestedDef = mkCase tId s3Id [MstgAlt MDefaultAlt [] (letBody aId)]
nestedCon :: MstgExpr
nestedCon = MCase (MCon conWId [MVarArg aId]) (binder s3Id ["lifted"])
  (MAlgAlt tyWId) [MstgAlt (MDataAlt conWId) [intP w3Id] (letBody w3Id)]
outerCase :: [MstgAlt] -> MstgExpr
outerCase alts = MCase (MVar rId) (binder sId ["lifted"]) (MAlgAlt tyWId) alts
contTermTop :: String -> [MstgAlt] -> MstgBind
contTermTop n alts = funBind n [intP aId, refP rId, refP tId, refP uId]
  ["int"] (outerCase alts)
armW :: MstgExpr -> MstgAlt
armW body = MstgAlt (MDataAlt conWId) [intP wId] body
w2Id :: MstgIdent
w2Id = loc "w2" 28
-- The mid case on the outer binder s (restored slot in the
-- continuation remainder): its arm is the nested-case body.
caseS :: MstgExpr -> MstgExpr
caseS body = mkCase sId s3Id [MstgAlt (MDataAlt conWId) [intP w2Id] body]
termHit, termOnS, termDef, termCascade, termCon, termTwo, termRL :: MstgBind
termHit = contTermTop "termHit" [armW (caseS nestedOnT)]
termOnS = contTermTop "termOnS" [armW (caseS nestedOnS)]
termDef = contTermTop "termDef" [armW (caseS nestedDef)]
termCascade = contTermTop "termCascade" [armW (caseS nestedCascade)]
termCon = contTermTop "termCon" [armW (caseS nestedCon)]
termTwo = contTermTop "termTwo" [armW (mkCase sId s3Id
  [ MstgAlt (MDataAlt conWId) [intP w2Id] nestedOnT
  , MstgAlt (MDataAlt conWId) [intP w2Id] nestedOnT ])]
termRL = contTermTop "termRL" [armW (mkCase sId s3Id
  [MstgAlt (MDataAlt conWRId) [refP wRId] nestedOnT])]
workTerm :: MstgBind
workTerm = funBind "workTerm" [intP aId, refP rId, refP tId] ["int"]
  (mkCase rId s3Id [MstgAlt (MDataAlt conWId) [intP wId] nestedOnT])
-- (-) cascade hidden behind a let body: the nested arm is a
-- let whose body heads a further variable ref case.  Peeling
-- let bodies in the arm-head guard declines it (on the
-- unbounded terminal code the let passed as a terminal arm
-- and the hit fired; before the terminal admission existed
-- this shape also declined, via the walker).  The let binding
-- is a valid jumped-to word closure (as in 'letBody'): the
-- previous MThunk-of-a-word fixture was ill-formed and lowered
-- to a Left refusal, masking the guard behaviour entirely.
wrapLetCascade :: MstgIdent -> MstgExpr -> MstgExpr
wrapLetCascade wv next = MLetNoEscape True
  [MstgBind (binder goLId ["lifted"])
     (MClosure "jumped-to" "dont-care" [] [intP wv] (MVar wv)
       (Just [MstgRep "int"]) Nothing)]
  next
termCascadeLet :: MstgBind
termCascadeLet = contTermTop "termCascadeLet"
  [armW (caseS (mkCase tId s3Id
     [MstgAlt (MDataAlt conWId) [intP w3Id]
        (wrapLetCascade w3Id cascadeBody)]))]
-- (R) cascade growth chain.  Each level is a qualifying
-- adjacent pair: a case on t whose arm is a case on u (the
-- nested-head shape the terminal admission accepts), with the
-- next level behind a case on a non-variable scrutinee.  The
-- arm-head guard cannot see through that non-variable case, so
-- on the unbounded code the pair's hit fires in its inline
-- copy and again in its fallback continuation copy, and the
-- next pair fires in each: exponential in depth.  (A single
-- case per level behind a let/application, the previous
-- fixture, dead-ended at the application because the next
-- case sat in a fresh closure body outside any continuation
-- remainder.)  Binders along one path are pairwise distinct
-- except the deliberately shadowed case binder s3 (the
-- enclosing fixture convention): a-binders w3, wb, wn are
-- distinct, and neither scrutinee formal t nor u is shadowed.
wBId, wNId :: MstgIdent
wBId = loc "wb" 30; wNId = loc "wn" 29
mkCaseE :: MstgExpr -> MstgIdent -> [MstgAlt] -> MstgExpr
mkCaseE scrutE bnd alts =
  MCase scrutE (binder bnd ["lifted"]) (MAlgAlt tyWId) alts
pairCase :: Int -> MstgExpr
pairCase 0 = mkCase tId s3Id
  [MstgAlt (MDataAlt conWId) [intP w3Id]
     (mkCase uId s3Id [MstgAlt (MDataAlt conWId) [intP wBId]
        (letBody wBId)])]
pairCase n = mkCase tId s3Id
  [MstgAlt (MDataAlt conWId) [intP w3Id]
     (mkCase uId s3Id [MstgAlt (MDataAlt conWId) [intP wBId]
        (mkCaseE (MCon conWId [MVarArg aId]) s3Id
           [MstgAlt (MDataAlt conWId) [intP wNId]
              (pairCase (n - 1))])])]
pairTop :: Int -> MstgBind
pairTop d = contTermTop "pairChain" [armW (caseS (pairCase d))]

-- (R)/(+) nested-payload size: a default-only prim-case chain
-- on the nested alternative's int binder, ending in the usual
-- let tail.  Each level counts 4 in 'terminalPayloadOk' (case,
-- scrutinee, binder, alternative).  The chain head is a prim
-- case, never a variable reference case, so the arm-head guard
-- passes at every depth and only the payload budget decides.
primChain :: Int -> MstgExpr
primChain 0 = letBody w3Id
primChain n = MCase (MVar w3Id) (binder wNId ["int"])
  (MPrimAlt (MstgRep "int"))
  [MstgAlt MDefaultAlt [] (primChain (n - 1))]
termBigPayload, termSmallPayload :: MstgBind
termBigPayload = contTermTop "termBigPayload"
  [armW (caseS (mkCase tId s3Id
     [MstgAlt (MDataAlt conWId) [intP w3Id] (primChain 40)]))]
termSmallPayload = contTermTop "termSmallPayload"
  [armW (caseS (mkCase tId s3Id
     [MstgAlt (MDataAlt conWId) [intP w3Id] (primChain 25)]))]

runTop :: MstgBind -> Either String ProductionProgram
runTop bd = case lowerProductionArchive [mkMod] of
    Left why -> Left why
    Right (classes, _) -> Right (ProductionProgram modName classes)
  where
    mkMod = MstgModule
      { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
      , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
      , mstgDataCons = [mkWCon, mkWRCon], mstgTyCons = [], mstgExternals = []
      , mstgItems = [MBindGroup False [bd]] }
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
kept :: Either String ProductionProgram -> Bool
kept = both (has "unwrapIfCon")
  (both (has "enterForCaseReturn") (has "directForceGateClosed"))
declined :: Either String ProductionProgram -> Bool
declined = both (lacks "unwrapIfCon")
  (both (has "enterForCaseReturn") rightB)
-- (R) total generated class bytes over cascade depths 0..7: each
-- added level may add at most 3x the first level's increment.
-- On the unbounded code increments double per level (hit copy
-- and fallback copy both re-fire), so depth 7 breaks the bound
-- by orders of magnitude; on the bounded code the single
-- inherited credit leaves at most one extra linear copy, and
-- increments stay level-sized.  Expected discrimination:
-- growth red on e3cd54b7c, green on 8ddd81fac (and green on
-- b42448dab, where no terminal admission exists at all).
growthResults :: [Either String ProductionProgram]
growthResults = map (runTop . pairTop) [0 .. 7]
growthSizes :: [Int]
growthSizes = map (either (const 0) (length . bytesOf)) growthResults
growthIncs :: [Int]
growthIncs = zipWith (-) (drop 1 growthSizes) growthSizes
growthOk :: Bool
growthOk = all rightB growthResults && firstInc > 0
  && all (<= 3 * firstInc) growthIncs
  where
    firstInc = case growthIncs of
      (x : _) -> x
      [] -> 0
-- Shared per-fixture results (each top lowered once) so a
-- failure can print its own diagnostic: the brief Left reason,
-- or the emitted class names with byte lengths.
termHitR, termOnSR, termDefR, termCascadeR, termCascadeLetR,
  termConR, termTwoR, termRLR, workTermR, termBigPayloadR,
  termSmallPayloadR :: Either String ProductionProgram
termHitR = runTop termHit
termOnSR = runTop termOnS
termDefR = runTop termDef
termCascadeR = runTop termCascade
termCascadeLetR = runTop termCascadeLet
termConR = runTop termCon
termTwoR = runTop termTwo
termRLR = runTop termRL
workTermR = runTop workTerm
termBigPayloadR = runTop termBigPayload
termSmallPayloadR = runTop termSmallPayload
showRes :: Either String ProductionProgram -> String
showRes (Left why) = "Left: " ++ take 240 why
showRes (Right p) = "Right "
  ++ show [(n, BS.length b) | (n, b) <- prodClasses p]
growthDiag :: String
growthDiag = "sizes=" ++ show growthSizes
  ++ " increments=" ++ show growthIncs
  ++ " lefts=" ++ show [take 160 w | Left w <- growthResults]

checks :: [(String, Bool, String)]
checks =
  [ -- (R) regression: pre-fix the walker declines (let remainder
    -- behind the nested case); no "unwrapIfCon" is emitted.
    ("R terminal nested hit kept", kept termHitR, showRes termHitR)
    -- (+) nested case on the outer binder itself.
  , ("+ terminal nested-on-binder hit kept", kept termOnSR
    , showRes termOnSR)
    -- (+) default-only nested case.
  , ("+ terminal nested default hit kept", kept termDefR
    , showRes termDefR)
    -- (-) cascade: nested arm heads a further variable ref case.
  , ("- cascade head declines", declined termCascadeR
    , showRes termCascadeR)
    -- (R) cascade hidden behind a let body: on the unbounded
    -- code the let passes the arm-head guard and the hit fires.
  , ("R let-hidden cascade declines", declined termCascadeLetR
    , showRes termCascadeLetR)
    -- (R) cascade depth growth is linear in total generated
    -- class bytes, not exponential (red on e3cd54b7c).
  , ("R cascade depth growth linear", growthOk, growthDiag)
    -- (-) non-variable nested scrutinee.
  , ("- non-variable nested scrutinee declines", declined termConR
    , showRes termConR)
    -- (-) two-alternative outer case.
  , ("- two-alt outer declines", declined termTwoR, showRes termTwoR)
    -- (-) reference-lane outer row.
  , ("- reference-lane outer declines", declined termRLR
    , showRes termRLR)
    -- (-) entry level: no continuation remainder, no backedge.
  , ("- worker terminal declines", declined workTermR
    , showRes workTermR)
    -- (R) oversized nested payload (173 counted nodes) declines
    -- before firing: on the unbounded terminal code the hit
    -- fired and duplicated the chain.
  , ("R large nested payload declines", declined termBigPayloadR
    , showRes termBigPayloadR)
    -- (+) nested payload within the 128-node budget (113
    -- counted nodes) keeps the terminal hit.
  , ("+ bounded nested payload kept", kept termSmallPayloadR
    , showRes termSmallPayloadR)
  ]

main :: IO ()
main = do
  hPutStrLn stderr ("growth: " ++ growthDiag)
  mapM_ report checks >> finish (filter (not . snd') checks)
  where
    snd' (_, b, _) = b
    report (n, ok, diag) = hPutStrLn stderr
      ((if ok then "ok   " else "FAIL ") ++ n
       ++ if ok then "" else "  [" ++ diag ++ "]")
    finish [] = pure ()
    finish bad = hPutStrLn stderr
      ("JvmProductionContEvalNestedCheck: " ++ show (length bad)
       ++ " failing check(s)") >> exitFailure
