-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the unix @capi@ @sem_wait@ safe and interruptible
-- wrappers (slot semhs63): lowered through production lowering to
-- the separate @PosixSemaphoreOps.sem_waitSafe@ and
-- @sem_waitInterruptible@ @(Fiber,Addr)I@ legs.
--
-- Regression: the pinned safe (wrapper3) and interruptible
-- (wrapper2) rows were refused as unsupported foreign calls
-- (@semWait1@ \/ @$wsemWaitInterruptible@). Positive: each exact
-- label emits only its own leg. Negative: crossed safety
-- spellings, unsafe, ccall, non-function, wrong result rep, short
-- arity, non-token state, non-addr semaphore lane, and a literal
-- semaphore argument all refuse.
--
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
unitName, moduleName :: String
unitName = "main"; moduleName = "SemwaitSemhs63Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
semId :: MstgIdent
semId = loc "sem" 0
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
semB :: MstgBinder
semB = b "sem" ["addr"] 0
v :: MstgIdent -> MstgArg
v = MVarArg
semA, rwA :: MstgArg
semA = v semId; rwA = v rwId
wrap :: String -> String
wrap n = "ghczuwrapperZC" ++ n
  ++ "ZCunixzm2zi8zi8zi0ZCSystemziPosixziSemaphoreZCsemzuwait"
safeLabel, intLabel :: String
safeLabel = wrap "3"; intLabel = wrap "2"
desc :: String
desc = "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;)I"
-- | Entryless module whose sole bind body is the foreign op itself.
mkMod :: String -> String -> String -> Bool -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod conv safety label isFn args resReps formals = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    op = MOp (MForeignStatic conv safety label isFn) args
           (map MstgRep resReps) Nothing
    entryRes = case resReps of
      [] -> "lifted"
      (r:_) -> r
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] formals op
        (Just [MstgRep entryRes]) Nothing)
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> [String] -> [String] -> IO ()
expectCall label m needles absent = case run m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> do
    unless (all (`hasUtf8` prog) needles)
      (failCheck (label ++ " emitted no " ++ show needles))
    unless (all (not . (`hasUtf8` prog)) absent)
      (failCheck (label ++ " emitted forbidden " ++ show absent))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label m = case run m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
goodArgs :: [MstgArg]
goodArgs = [semA, rwA]
main :: IO ()
main = do
  -- (+) regression/positive: safe label emits only the safe leg.
  expectCall "sem-wait-safe"
    (mkMod "capi" "safe" safeLabel True goodArgs ["int32"] [semB])
    ["ghcjvm/rts/PosixSemaphoreOps", "sem_waitSafe", desc]
    ["sem_waitInterruptible"]
  -- (+) interruptible label emits only the interruptible leg.
  expectCall "sem-wait-interruptible"
    (mkMod "capi" "interruptible" intLabel True goodArgs ["int32"] [semB])
    ["ghcjvm/rts/PosixSemaphoreOps", "sem_waitInterruptible", desc]
    ["sem_waitSafe"]
  -- (-) crossed safety spellings (no leg substitution).
  expectLeft "safe-label-interruptible"
    (mkMod "capi" "interruptible" safeLabel True goodArgs ["int32"] [semB])
  expectLeft "interruptible-label-safe"
    (mkMod "capi" "safe" intLabel True goodArgs ["int32"] [semB])
  -- (-) unsafe and ccall twins, and a non-function shape.
  expectLeft "unsafe-twin"
    (mkMod "capi" "unsafe" safeLabel True goodArgs ["int32"] [semB])
  expectLeft "ccall-twin"
    (mkMod "ccall" "safe" safeLabel True goodArgs ["int32"] [semB])
  expectLeft "non-function"
    (mkMod "capi" "safe" safeLabel False goodArgs ["int32"] [semB])
  -- (-) wrong result rep.
  expectLeft "wrong-result-rep"
    (mkMod "capi" "interruptible" intLabel True goodArgs ["int64"] [semB])
  -- (-) short arity (missing state token) and non-token state.
  expectLeft "short-arity"
    (mkMod "capi" "safe" safeLabel True [semA] ["int32"] [semB])
  expectLeft "nontoken-state"
    (mkMod "capi" "safe" safeLabel True [semA, semA] ["int32"] [semB])
  -- (-) non-addr semaphore lane and a literal semaphore argument.
  expectLeft "lifted-sem-lane"
    (mkMod "capi" "safe" safeLabel True goodArgs ["int32"]
      [b "sem" ["lifted"] 0])
  expectLeft "literal-sem"
    (mkMod "capi" "interruptible" intLabel True
      [MLitArg NullAddrLit, rwA] ["int32"] [semB])
  putStrLn "JvmProductionSemwaitSemhs63Check: ok"
