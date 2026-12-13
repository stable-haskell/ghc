-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the six unix semaphore capi-safe wrappers (slot
-- semhs61) lowered to @PosixSemaphoreOps.*Safe(Fiber,...)I@;
-- @sem_wait@ stays deferred and refuses. Regression: the pinned
-- wrappers were refused. Positive: exact RTS legs, var+literal
-- numeric lanes. Negative: twin spellings, wrong reps, arity,
-- state token, lanes, and both @sem_wait@ spellings.
--
-- Regression: the pinned @capi safe static@ wrappers were refused.
-- Positive: each emits its exact RTS leg with variable and literal
-- numeric lanes. Negative: unsafe\\/ccall\\/interruptible twins,
-- wrong result reps, short arity, non-token state, wrong lanes,
-- and both @sem_wait@ spellings all refuse.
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
unitName = "main"; moduleName = "Semhs61Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId, stId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
stId = loc "st" 0
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
v :: MstgIdent -> MstgArg
v = MVarArg
rwA :: MstgArg
rwA = v rwId
lit :: String -> String -> MstgArg
lit t r = MLitArg (NumberLit t r)
nmB, flB, mdB, vlB, ptrB, valB :: MstgBinder
nmB = b "nm" ["addr"] 0; flB = b "fl" ["int32"] 1
mdB = b "md" ["word16"] 2; vlB = b "vl" ["word32"] 3
ptrB = b "ptr" ["addr"] 0; valB = b "val" ["addr"] 1
-- | Entryless module whose sole bind body is the foreign op itself.
mkMod :: String -> String -> String -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod conv safety label args resReps formals = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    op = MOp (MForeignStatic conv safety label True) args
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
expectCall :: String -> MstgModule -> [String] -> IO ()
expectCall label m needles = case run m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label m = case run m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
wrap :: String -> String -> String
wrap n m = "ghczuwrapperZC" ++ n
  ++ "ZCunixzm2zi8zi8zi0ZCSystemziPosixziSemaphoreZC" ++ m
openArgs, ptrArgs, getArgs :: [MstgArg]
openArgs = [v (loc "nm" 0), v (loc "fl" 1), v (loc "md" 2), v (loc "vl" 3), rwA]
ptrArgs = [v (loc "ptr" 0), rwA]
getArgs = [v (loc "ptr" 0), v (loc "val" 1), rwA]
main :: IO ()
main = do
  -- (+) regression/positive: sem_open variables and literals.
  expectCall "sem_open-vars"
    (mkMod "capi" "safe" (wrap "6" "semzuopen") openArgs ["addr"]
      [nmB, flB, mdB, vlB])
    ["ghcjvm/rts/PosixSemaphoreOps", "sem_openSafe"
    , "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;JJJ)I"]
  expectCall "sem_open-literals"
    (mkMod "capi" "safe" (wrap "6" "semzuopen")
      [v (loc "nm" 0), lit "int32" "65", lit "word16" "420"
      , lit "word32" "1", rwA] ["addr"] [nmB])
    ["PosixSemaphoreOps", "sem_openSafe"]
  -- (+) one-pointer int32 legs.
  mapM_ (\(n, mac, meth) -> expectCall meth
    (mkMod "capi" "safe" (wrap n mac) ptrArgs ["int32"] [ptrB])
    ["PosixSemaphoreOps", meth, "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;)I"])
    [("5", "semzuclose", "sem_closeSafe"), ("4", "semzuunlink", "sem_unlinkSafe")
    ,("1", "semzutrywait", "sem_trywaitSafe"), ("0", "semzupost", "sem_postSafe")]
  -- (+) sem_getvalue two-pointer leg, int result.
  expectCall "sem_getvalue"
    (mkMod "capi" "safe" (wrap "7" "semzugetvalue") getArgs ["int"] [ptrB, valB])
    ["PosixSemaphoreOps", "sem_getvalueSafe"
    ,"(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I"]
  expectLeft "sem_wait-safe"
    (mkMod "capi" "safe" (wrap "3" "semzuwait") ptrArgs ["int32"] [ptrB])
  expectLeft "sem_wait-interruptible"
    (mkMod "capi" "interruptible" (wrap "2" "semzuwait") ptrArgs ["int32"] [ptrB])
  -- (-) safety\\/convention twins.
  expectLeft "sem_post-unsafe"
    (mkMod "capi" "unsafe" (wrap "0" "semzupost") ptrArgs ["int32"] [ptrB])
  expectLeft "sem_post-ccall"
    (mkMod "ccall" "safe" (wrap "0" "semzupost") ptrArgs ["int32"] [ptrB])
  expectLeft "sem_close-interruptible"
    (mkMod "capi" "interruptible" (wrap "5" "semzuclose") ptrArgs ["int32"] [ptrB])
  expectLeft "sem_open-rep"
    (mkMod "capi" "safe" (wrap "6" "semzuopen") openArgs ["int32"]
      [nmB, flB, mdB, vlB])
  expectLeft "sem_post-rep"
    (mkMod "capi" "safe" (wrap "0" "semzupost") ptrArgs ["int64"] [ptrB])
  expectLeft "sem_getvalue-rep"
    (mkMod "capi" "safe" (wrap "7" "semzugetvalue") getArgs ["int32"] [ptrB, valB])
  expectLeft "sem_open-arity"
    (mkMod "capi" "safe" (wrap "6" "semzuopen") (init openArgs) ["addr"]
      [nmB, flB, mdB, vlB])
  expectLeft "sem_post-state"
    (mkMod "capi" "safe" (wrap "0" "semzupost") [v (loc "ptr" 0), v stId]
      ["int32"] [ptrB])
  expectLeft "sem_open-flags-lane"
    (mkMod "capi" "safe" (wrap "6" "semzuopen") openArgs ["addr"]
      [nmB, b "fl" ["word64"] 1, mdB, vlB])
  expectLeft "sem_open-mode-lane"
    (mkMod "capi" "safe" (wrap "6" "semzuopen") openArgs ["addr"]
      [nmB, flB, b "md" ["word32"] 2, vlB])
  expectLeft "sem_close-ptr-lane"
    (mkMod "capi" "safe" (wrap "5" "semzuclose") ptrArgs ["int32"]
      [b "ptr" ["lifted"] 0])
  expectLeft "sem_open-value-literal"
    (mkMod "capi" "safe" (wrap "6" "semzuopen")
      [v (loc "nm" 0), v (loc "fl" 1), v (loc "md" 2), lit "int32" "1", rwA]
      ["addr"] [nmB, flB, mdB])
  putStrLn "JvmProductionLowerSemhs61Check: ok"
