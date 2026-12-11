-- SPDX-License-Identifier: Apache-2.0
-- | INV-QUAL-007 triad for fused Prim/BrCond superinstructions,
-- compact dispatch, and compiler jump threading (w283-s5c).
-- Run: ghc --make -O1 -Wall -Werror -hide-all-packages -package base
--   -package bytestring -package containers -package array
--   -inative-hs/codegen -inative-hs/mstg -inative-hs/jstg
--   -main-is Main native-hs/codegen/PerfNativeBcoV2FusedCheck.hs
--   -outputdir <work>/obj -o <work>/fused-check && <work>/fused-check
module Main (main) where

import Data.Word (Word16, Word64)
import System.Exit (exitFailure, exitSuccess)
import qualified Data.Map.Strict as Map

import BcoV2Ast
import BcoV2Interp
import MstgToBcoV2 (BlockId (..), fusedPrimDesc, threadJump)

w :: Word16 -> RegW
w = RegW
desc :: PrimFamily -> String -> ScalarRep -> PrimDesc
desc f o s = PrimDesc f o s 1
fused :: PrimFamily -> String -> ScalarRep -> [Word64] -> Maybe (Either InterpError [Word64])
fused f o s = fusedPrimW (desc f o s) . map IW

-- | Sum loop: fused eq+BrCond exits, add/sub body, Return acc.
-- W0=n, W1=acc, W2=cmp. Pool: 0,1.
sumFun :: BcoV2Fun
sumFun = BcoV2Fun
  { funName = "main", funWidth = W32
  , funArity = ArityInfo 2 2 0
  , funResult = ResultShape [ResCompW SWord64]
  , funEnv = EnvLayout [] []
  , funCode = [ Prim 0, BrCond CondNonZero (w 2) 3, Prim 1, Prim 2
              , Jmp (-5), Return 0 ]
  , funPrimSites =
      [ PrimSite (desc PWord "eq" SWord64) [OpW (w 0), OpPool 0] [ResW (w 2)]
      , PrimSite (desc PWord "add" SWord64) [OpW (w 1), OpW (w 0)] [ResW (w 1)]
      , PrimSite (desc PWord "sub" SWord64) [OpW (w 0), OpPool 1] [ResW (w 0)] ]
  , funCallSites = [], funForeignSites = [], funConSites = []
  , funClosureSites = [], funRecGroups = [], funSwitches = []
  , funReturns = [ReturnSite [OpW (w 1)]] }

sumModule :: BcoV2Fun -> BcoV2Module
sumModule f = BcoV2Module
  { modUnit = "u", modModule = "M", modProfile = jvm64Profile
  , modFuns = [f]
  , modConsts = ConstPool [CWord SWord64 0, CWord SWord64 1]
  , modImports = [], modExports = [], modDebug = [], modLive = [] }

cfg :: Int -> BcoV2Fun -> Config
cfg fuel f = Config (Map.fromList [(("u", "M"), sumModule f)])
  (\_ -> Nothing) Map.empty fuel False

runSteps :: Machine -> Either InterpError InterpValue
runSteps m = case stepMachine m of
  OFinish v -> Right v
  OFail e -> Left e
  OCont m' -> runSteps m'

main :: IO ()
main = do
  let tests =
        [ -- Regression: fused runFunction == legacy stepMachine loop.
          ("regression sum5 fused==step", eqRun)
          -- Positive: fused arithmetic agrees with legacy wrap/compare.
        , ("pos narrow add wrap", fused PWord "add" SWord8 [200, 100] == Just (Right [44]))
        , ("pos sub underflow", fused PWord "sub" SWord64 [0, 1] == Just (Right [maxBound]))
        , ("pos unsigned lt", fused PWord "lt" SWord64 [3, 4] == Just (Right [1]))
        , ("pos neg", fused PInt "neg" SInt64 [5] == Just (Right [negate 5]))
        , ("pos shl huge", fused PWord "shl" SWord64 [1, 64] == Just (Right [0]))
        , ("pos char lt", fused PChar "lt" SChar [97, 98] == Just (Right [1]))
        , ("pos quotRem-by-zero fused err"
          , fused PWord "quot" SWord64 [7, 0] == Just (Left (PrimError "quot by zero")))
          -- Compiler/interpreter fusion contract agrees, incl. declines.
        , ("contract signed lt declines"
          , not (fusedPrimDesc (desc PInt "lt" SInt64))
            && fused PInt "lt" SInt64 [1, 2] == Nothing)
        , ("contract word lt fuses"
          , fusedPrimDesc (desc PWord "lt" SWord64)
            && fused PWord "lt" SWord64 [1, 2] /= Nothing)
        , ("contract double declines"
          , not (fusedPrimDesc (desc PDouble "add" SDouble))
            && fused PDouble "add" SDouble [1, 2] == Nothing)
          -- Compact branch bounds: underflow and overflow refuse.
        , ("neg relTarget underflow", relTarget 5 0 (-2) == Left (BadPC (-1)))
        , ("neg relTarget overflow", relTarget 5 0 99 == Left (BadPC 100))
        , ("pos relTarget in range", relTarget 5 0 3 == Right 4)
          -- Negative end-to-end: taken fused branch out of bounds.
        , ("neg e2e branch oob", isBadPc (runF oobFun 0))
          -- Negative end-to-end: branch scrutinee uninitialized.
        , ("neg e2e uninit scrut", isTypeErr (runF uninitFun 3))
          -- Negative end-to-end: fuel exhaustion unchanged by fusion.
        , ("neg e2e out of fuel", runF3 == Left OutOfFuel)
          -- Compiler jump threading: chain, self-loop, mutual cycle.
        , ("thread chain", threadJump chain (BlockId 1) == BlockId 3)
        , ("thread self-loop", threadJump chain (BlockId 9) == BlockId 9)
        , ("thread mutual cycle", threadJump chain (BlockId 6) == BlockId 7)
        ]
      chain = Map.fromList [(BlockId 1, BlockId 2), (BlockId 2, BlockId 3)
                           , (BlockId 9, BlockId 9), (BlockId 6, BlockId 7)
                           , (BlockId 7, BlockId 6)]
      eqRun = runF sumFun 5 == Right (IW 15)
              && runSteps' sumFun 5 == Right (IW 15)
      runSteps' f n = case initMachine (cfg 10000 f) ("u", "M") "main" [IW n, IW 0] of
                        Right m -> runSteps m
                        Left e -> Left e
      runF f n = runFunction (cfg 10000 f) ("u", "M") "main" [IW n, IW 0]
      runF3 = runFunction (cfg 3 sumFun) ("u", "M") "main" [IW 5, IW 0]
      oobFun = sumFun { funCode = [Prim 0, BrCond CondNonZero (w 2) 99, Prim 1, Prim 2, Jmp (-5), Return 0] }
      uninitFun = sumFun { funCode = [Prim 0, BrCond CondNonZero (w 9) 3, Prim 1, Prim 2, Jmp (-5), Return 0] }
      isBadPc (Left (BadPC _)) = True
      isBadPc _ = False
      isTypeErr (Left (TypeError _)) = True
      isTypeErr _ = False
      fails = [name | (name, ok) <- tests, not ok]
  mapM_ (\(n, ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ n)) tests
  if null fails then exitSuccess else exitFailure
