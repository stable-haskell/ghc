-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for erased @proxy@# (slot proxy55, Goal 0037),
-- through the public emitter only ('lowerProductionArchive'):
--
-- * Regression: @containers-0.8:Data.Map.Internal.$wbogus@
--   (@Void# -> Proxy# k a@, body the nullary @proxy#@ application,
--   external arity 0 reps @[]@) refused as "unbound variable
--   proxy#" in the production kernel.
-- * Positive: the @$wbogus@/@bogus@ pair and the bare-@MVar@
--   adapter spelling lower to the empty-result return, with no
--   @proxy@# global materialized in the produced classes.
-- * Negative: applied to an argument, delivered in a non-void
--   result, missing/wrong-arity external evidence, wrong-unit
--   identity, and a lexically shadowed binder all refuse
--   fail-closed.
--
-- Standalone:
-- ghc --make -inative-hs/mstg -inative-hs/driver -inative-hs/jstg
-- JvmProductionProxy55Check.hs
module Main (main) where

import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  ( ProductionProgram (..), lowerProductionArchive )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

testUnit, testModule :: String
testUnit = "main"; testModule = "Proxy55Check"

top :: String -> MstgIdent
top n = MstgIdent (Just testUnit) (Just testModule) "v" n Nothing Nothing

loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)

proxyId, voidTokId :: MstgIdent
proxyId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim")
  "v" "proxy#" Nothing Nothing
voidTokId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "v" "(##)" Nothing Nothing

proxyExt :: MstgIdent -> Integer -> Maybe [MstgRep] -> MstgExternal
proxyExt i arity reps = MstgExternal i arity "absent" "other" reps Nothing

b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing

voidBinder, dsBinder :: MstgBinder
voidBinder = b "void" [] 0
dsBinder = b "ds" ["lifted"] 1

mkBind :: String -> [MstgBinder] -> MstgExpr -> [String] -> MstgBind
mkBind n args body resReps = MstgBind
  (MstgBinder (top n) [MstgRep "lifted"] (Just False))
  (MClosure "reentrant" "dont-care" [] args body
    (Just (map MstgRep resReps)) Nothing)

wbogusBind :: MstgBind
wbogusBind = mkBind "$wbogus" [voidBinder] (MApp proxyId []) []

bogusBind :: MstgBind
bogusBind = mkBind "bogus" [dsBinder]
  (MApp (top "$wbogus") [MVarArg voidTokId]) []

mkMod :: [MstgExternal] -> [MstgBind] -> MstgModule
mkMod exts binds = MstgModule
  { mstgUnit = testUnit, mstgName = testModule, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = exts
  , mstgItems = [MBindGroup False binds] }

stdExts :: [MstgExternal]
stdExts = [ proxyExt proxyId 0 (Just [])
          , MstgExternal voidTokId 0 "constructor" "con-worker"
              (Just []) Nothing ]

runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram testModule classes)

hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)

failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure

expectOk :: String -> MstgModule -> IO ()
expectOk label m = case runMod m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (not (hasUtf8 "proxy#" prog))
    (failCheck (label ++ " materialized a proxy# global"))

expectLeft :: String -> MstgModule -> IO ()
expectLeft label m = case runMod m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()

entry :: MstgExpr -> [String] -> MstgModule
entry body resReps = mkMod stdExts [mkBind "entry" [voidBinder] body resReps]

wrongUnitId :: MstgIdent
wrongUnitId = proxyId { miUnit = Just "other" }

shadowBinder :: MstgBinder
shadowBinder = MstgBinder proxyId [MstgRep "void"] Nothing

-- Higher-order surplus lane (ben-raytrace closure, 39-module capture
-- @System.Random.GFinite.$fGFinitekM1_$cgcardinality@: formals
-- @[$dGFinite lifted, void reps []]@, body @app gcardinality
-- [$dGFinite, proxy#]@ with @gcardinality@ of arity 1). The direct
-- argument saturates @gcardinality@; @proxy#@ is surplus, so only
-- 'hoLaneOfArg' may classify it (HoV via 'erasedProxyValue'). It is
-- not a state token: ordinary saturated/underapplied void formals
-- ('voidFormalArg') stay closed to it (checked below).
laneNeedle :: String
laneNeedle = "higher-order argument lane unknown"
dId, xhId, fhId, scrhId, fxhId :: MstgIdent
dId = loc "$dGFinite" 10; xhId = loc "x" 1; fhId = loc "f" 2
scrhId = loc "scr" 4; fxhId = loc "fx" 6
mkFh :: MstgIdent
mkFh = MstgIdent (Just testUnit) (Just testModule) "d" "MkF" Nothing Nothing
proxyA :: MstgArg
proxyA = MVarArg proxyId
fnHoBind :: MstgBind
fnHoBind = mkBind "fn" [b "fx" ["int"] 6, b "fr" ["lifted"] 7]
  (MVar fxhId) ["int"]
withFh :: MstgExpr -> MstgExpr
withFh body = MCase (MCon mkFh [MVarArg (top "fn")])
  (MstgBinder scrhId [MstgRep "lifted"] Nothing)
  MPolyAlt [MstgAlt (MDataAlt mkFh)
    [MstgBinder fhId [MstgRep "lifted"] Nothing] body]
hoMod :: [MstgExternal] -> [MstgBind] -> MstgModule
hoMod exts binds = MstgModule
  { mstgUnit = testUnit, mstgName = testModule, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon mkFh
      (MstgIdent (Just testUnit) (Just testModule) "t" "F" Nothing Nothing)
      1 1 (FieldReps [MstgRep "lifted"])]
  , mstgTyCons = [], mstgExternals = exts
  , mstgItems = [MBindGroup False binds] }
hoEntry :: [MstgBinder] -> MstgExpr -> [String] -> MstgBind
hoEntry args body res = mkBind "entry" args body res
xffA, ffA, lit1A :: MstgArg
xffA = MVarArg xhId; ffA = MVarArg fhId
lit1A = MLitArg (NumberLit "int" "1")
expectHoHas :: String -> String -> MstgModule -> IO ()
expectHoHas label needle m = case runMod m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasUtf8 needle prog)
    (failCheck (label ++ " missing " ++ needle))
expectHoLeft :: String -> String -> MstgModule -> IO ()
expectHoLeft label needle m = case runMod m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " wrong refusal: " ++ why))
goodExtsH :: [MstgExternal]
goodExtsH = [proxyExt proxyId 0 (Just [])]
hoChecks :: IO ()
hoChecks = do
  -- (R) exact capture shape: arity-1 lifted-result top applied to
  -- [dict, proxy#]; surplus proxy# rides a voidFrame.
  let gBind = mkBind "gcardinality" [b "$dGFinite" ["lifted"] 10]
        (MVar dId) ["lifted"]
      cgBind = mkBind "$cgcardinality" [b "$dGFinite" ["lifted"] 10, voidBinder]
        (MApp (top "gcardinality") [MVarArg dId, proxyA]) ["lifted"]
  expectHoHas "R-surplus-voidFrame" "voidFrame"
    (hoMod goodExtsH [gBind, cgBind])
  -- (+) HO-parameter route: sole/trailing void and void-mixed surplus.
  let entryF body = hoEntry [b "x" ["int"] 1] (withFh body) ["int"]
  expectHoHas "R-ho-applyVoid" "applyVoid"
    (hoMod goodExtsH [fnHoBind, entryF (MApp fhId [proxyA])])
  expectHoHas "+ho-applyWordVoid" "applyWordVoid"
    (hoMod goodExtsH [fnHoBind, entryF (MApp fhId [xffA, proxyA])])
  expectHoHas "+ho-applyRefVoid" "applyRefVoid"
    (hoMod goodExtsH [fnHoBind, entryF (MApp fhId [ffA, proxyA])])
  expectHoHas "+ho-void-mixed-frames" "voidFrame"
    (hoMod goodExtsH [fnHoBind, entryF (MApp fhId [xffA, proxyA, lit1A])])
  expectHoHas "+void-rep-external" "applyVoid"
    (hoMod [proxyExt proxyId 0 (Just [MstgRep "void"])]
      [fnHoBind, entryF (MApp fhId [proxyA])])
  -- (-) external evidence: absence, duplicate, nonempty rep, arity.
  expectHoLeft "-undeclared" laneNeedle
    (hoMod [] [fnHoBind, entryF (MApp fhId [proxyA])])
  expectHoLeft "-duplicate-external" laneNeedle
    (hoMod [proxyExt proxyId 0 (Just []), proxyExt proxyId 0 (Just [])]
      [fnHoBind, entryF (MApp fhId [proxyA])])
  expectHoLeft "-nonempty-rep" laneNeedle
    (hoMod [proxyExt proxyId 0 (Just [MstgRep "lifted"])]
      [fnHoBind, entryF (MApp fhId [proxyA])])
  expectHoLeft "-nonzero-arity" laneNeedle
    (hoMod [proxyExt proxyId 1 (Just [])]
      [fnHoBind, entryF (MApp fhId [proxyA])])
  -- (-) impostor identities, each with its own zero-width row.
  expectHoLeft "-wrong-unit" laneNeedle
    (hoMod [proxyExt wrongUnitId 0 (Just [])]
      [fnHoBind, entryF (MApp fhId [MVarArg wrongUnitId])])
  -- (-) lexical shadow keeps its meaning: an int formal named
  -- proxy# classifies HoW (apply1W), never the erased HoV lane.
  case runMod (hoMod goodExtsH [fnHoBind,
        hoEntry [MstgBinder proxyId [MstgRep "int"] Nothing]
          (withFh (MApp fhId [proxyA])) ["int"]]) of
    Left why -> failCheck ("-shadowed refused: " ++ why)
    Right prog -> unless (hasUtf8 "apply1W" prog
        && not (hasUtf8 "applyVoid" prog))
      (failCheck "-shadowed did not keep lexical word lane")
  -- (-) state-token distinction: proxy# at an ordinary saturated
  -- void formal is not admitted (no voidFormalArg broadening).
  let voidFnBind = mkBind "voidfn"
        [voidBinder, b "$dGFinite" ["lifted"] 10] (MVar dId) ["lifted"]
  expectHoLeft "-saturated-void-formal" "non-state-token"
    (hoMod goodExtsH [voidFnBind,
      hoEntry [b "$dGFinite" ["lifted"] 10]
        (MApp (top "voidfn") [proxyA, MVarArg dId]) ["lifted"]])

-- Nested local join (ben-raytrace closure:
-- @System.Random.GFinite.$fFiniteTuple4_$cfromFinite@ binds local
-- @$j@ (arg @n@) whose body binds @$j1@; every @proxy#@ in that
-- module is @args[1]@ of a two-argument @cardinality@\/
-- @gcardinality@ application, arity 1, so the direct surplus
-- lane of the previous slice applies -- but an enclosing open
-- local function first classifies its free variables, and
-- @proxy#@ there captured as unknown). Conditioned
-- 'globalKeys' must suppress exactly the erased-proxy capture
-- (unique zero-width external, shadow checked lexically first
-- by every capture classifier) while the worker body still
-- classifies the actual through the surplus lane; missing,
-- duplicate, wrong-arity, wrong-rep or wrong-unit evidence
-- and any state-token use keep refusing.
captureNeedle :: String
captureNeedle = "captures unknown"
jId, j1Id, nId :: MstgIdent
jId = loc "$j" 30; j1Id = loc "$j1" 31
nId = loc "n" 32
localFn :: MstgIdent -> [MstgBinder] -> MstgExpr -> [String] -> MstgBind
localFn i args body res = MstgBind
  (MstgBinder i [MstgRep "lifted"] Nothing)
  (MClosure "reentrant" "dont-care" [] args body
    (Just (map MstgRep res)) Nothing)
gcardBind :: MstgBind
gcardBind = mkBind "gcardinality" [b "$dGFinite" ["lifted"] 10]
  (MVar dId) ["lifted"]
nestedMod :: [MstgExternal] -> [MstgBind] -> MstgExpr -> [String]-> MstgModule
nestedMod exts extra inner res = hoMod exts
  (gcardBind : extra ++ [entryBind])
  where
    j1Bind = localFn j1Id [b "n2" ["lifted"] 33] inner res
    jBind = localFn jId [b "n" ["lifted"] 32]
      (MLetNoEscape False [j1Bind] (MApp j1Id [MVarArg nId])) res
    entryBind = mkBind "entry" [b "$dGFinite" ["lifted"] 10]
      (MLetNoEscape False [jBind] (MApp jId [MVarArg dId])) res
defaultInner :: MstgExpr
defaultInner = MApp (top "gcardinality") [MVarArg dId, proxyA]
nestedChecks :: IO ()
nestedChecks = do
  -- (R) exact nested shape: $j -> $j1 -> app arity-1 top
  -- [dict, proxy#]; refused pre-fix as
  -- "open local function $j captures unknown ... proxy#".
  expectHoHas "R-nested-local-join" "voidFrame"
    (nestedMod goodExtsH [] defaultInner ["lifted"])
  -- (+) void-rep evidence variant of the same nested shape.
  expectHoHas "+nested-void-rep" "voidFrame"
    (nestedMod [proxyExt proxyId 0 (Just [MstgRep "void"])] []
      defaultInner ["lifted"])
  -- (+) nested HO-parameter surplus route inside $j1.
  expectHoHas "+nested-ho-applyVoid" "applyVoid"
    (nestedMod goodExtsH [fnHoBind]
      (withFh (MApp fhId [proxyA])) ["int"])
  -- (-) capture evidence: missing, duplicate, arity, rep, unit.
  expectHoLeft "-nested-undeclared" captureNeedle
    (nestedMod [] [] defaultInner ["lifted"])
  expectHoLeft "-nested-duplicate" captureNeedle
    (nestedMod [proxyExt proxyId 0 (Just []), proxyExt proxyId 0 (Just [])]
      [] defaultInner ["lifted"])
  expectHoLeft "-nested-nonzero-arity" captureNeedle
    (nestedMod [proxyExt proxyId 1 (Just [])] [] defaultInner ["lifted"])
  expectHoLeft "-nested-nonempty-rep" captureNeedle
    (nestedMod [proxyExt proxyId 0 (Just [MstgRep "lifted"])] []
      defaultInner ["lifted"])
  expectHoLeft "-nested-wrong-unit" captureNeedle
    (nestedMod [proxyExt wrongUnitId 0 (Just [])] []
      (MApp (top "gcardinality") [MVarArg dId, MVarArg wrongUnitId])
      ["lifted"])
  -- (-) state-token distinction inside the nested local:
  -- the conditioned global gives proxy# no void-formal authority.
  let voidFnBind2 = mkBind "voidfn"
        [voidBinder, b "$dGFinite" ["lifted"] 10] (MVar dId) ["lifted"]
  expectHoLeft "-nested-saturated-void-formal" "non-state-token"
    (nestedMod goodExtsH [voidFnBind2]
      (MApp (top "voidfn") [proxyA, MVarArg dId]) ["lifted"])
  -- (-) lexical shadow inside the nested local keeps its word
  -- lane (apply1W), never the erased HoV lane.
  let shadowJ = localFn jId
        [MstgBinder proxyId [MstgRep "int"] Nothing, b "n" ["lifted"] 32]
        (withFh (MApp fhId [proxyA])) ["int"]
      shadowEntry = mkBind "entry" [b "x" ["int"] 1]
        (MLetNoEscape False [shadowJ] (MApp jId [lit1A, lit1A])) ["int"]
  case runMod (hoMod goodExtsH [fnHoBind, shadowEntry]) of
    Left why -> failCheck ("-nested-shadowed refused: " ++ why)
    Right prog -> unless (hasUtf8 "apply1W" prog
        && not (hasUtf8 "applyVoid" prog))
      (failCheck "-nested-shadowed did not keep lexical word lane")

main :: IO ()
main = do
  -- (+) regression: the exact $wbogus/$bogus pair from the pinned
  -- containers JSTG (void formal, nullary proxy# body, void-token
  -- actual at the bogus call site).
  expectOk "wbogus-pair"
    (mkMod stdExts [wbogusBind, bogusBind])
  -- (+) positive: bare-MVar adapter spelling in a worker with erased input.
  expectOk "bare-var"
    (mkMod stdExts [mkBind "entry" [voidBinder] (MVar proxyId) []])
  -- (-) applied to a genuine argument: arity is exactly zero.
  expectLeft "applied"
    (entry (MApp proxyId [MVarArg voidTokId]) [])
  -- (-) non-void result position.
  expectLeft "nonvoid-result"
    (entry (MApp proxyId []) ["lifted"])
  -- (-) no external evidence for the erased global.
  expectLeft "no-external"
    (mkMod [] [mkBind "entry" [voidBinder] (MApp proxyId []) []])
  -- (-) external row with wrong genuine arity.
  expectLeft "wrong-arity"
    (mkMod [proxyExt proxyId 1 (Just [])]
      [mkBind "entry" [voidBinder] (MApp proxyId []) []])
  -- (-) same name in the wrong unit, with its own external row.
  expectLeft "wrong-unit"
    (mkMod [proxyExt wrongUnitId 0 (Just [])]
      [mkBind "entry" [voidBinder] (MApp wrongUnitId []) []])
  -- (-) a lexical binder shadowing proxy# keeps its meaning.
  expectLeft "shadowed"
    (mkMod stdExts [mkBind "entry" [shadowBinder] (MApp proxyId []) []])
  hoChecks
  nestedChecks
  putStrLn "JvmProductionProxy55Check: ok"
