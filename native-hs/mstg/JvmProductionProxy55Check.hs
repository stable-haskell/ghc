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
  putStrLn "JvmProductionProxy55Check: ok"
