{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | INV-QUAL-007 triad for ill-typed GEP/PHI refusal (GOAL 0037):
-- (+) valid canonical GEP/PHI/ConstGep shapes encode deterministically
-- and verify under @llvm-bcanalyzer@ \/ @opt -passes=verify@ when
-- present; (-) malformed shapes fail closed at encode time;
-- (regression) shapes that encoded silently pre-fix (empty GEP
-- indices, non-integer later array GEP indices, @void@ GEP source \/
-- PHI types, float constant-GEP index) are now refused.
-- Build: ghc -O1 -Wall -Werror -inative-hs/llvm --make \
--   native-hs/llvm/MstgLlvmGepPhiCheck.hs -o /tmp/gepphi-check
module Main (main) where

import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import Control.Exception (ErrorCall, evaluate, try)
import Control.Monad (unless)
import qualified Data.ByteString as BS
import System.Directory (doesFileExist, findExecutable)
import System.Exit (ExitCode (..), exitFailure)
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)

i1, i8, i32, i64, ptr :: LlvmType
i1 = TyInt 1; i8 = TyInt 8; i32 = TyInt 32; i64 = TyInt 64; ptr = TyPtr
c1, c32, c64 :: Integer -> LlvmValue
c1 n = ValConst (ConstInt i1 n)
c32 n = ValConst (ConstInt i32 n)
c64 n = ValConst (ConstInt i64 n)
ci64 :: Integer -> LlvmConst
ci64 = ConstInt i64
fn :: LlvmType -> [LlvmBlock] -> LlvmFunc
fn ret body = LlvmFunc "f" LExternal VDefault CCC ret [] [] []
  Nothing Nothing UANone Nothing (Just body)
blk :: String -> [LlvmInst] -> LlvmBlock
blk = LlvmBlock
glob :: String -> LlvmType -> Maybe LlvmConst -> LlvmGlobal
glob n t i = LlvmGlobal n LExternal VDefault True t i Nothing Nothing UANone []
mod1 :: [LlvmGlobal] -> LlvmType -> [LlvmBlock] -> LlvmModule
mod1 gs ret body =
  LlvmModule "arm64-apple-darwin" "" "gepphi" gs [] [fn ret body] False
bufG, structG :: LlvmGlobal
bufG = glob "buf" (TyArray 4 i8)
  (Just (ConstArray (replicate 4 (ConstInt i8 0))))
structG = glob "s" (TyStruct False [i64, i64]) (Just (ConstStruct [ci64 0, ci64 0]))
retPtr :: LlvmValue -> LlvmInst
retPtr v = IRet (Just (ptr, v))
gep :: LlvmType -> LlvmValue -> [LlvmValue] -> LlvmInst
gep = IGetElementPtr False

-- (+) valid shapes
posCases :: [(String, LlvmModule)]
posCases =
  [ ("struct-gep", mod1 [structG] ptr
      [blk "entry" [gep (TyStruct False [i64, i64]) (ValGlobal "s") [c32 0, c32 1], retPtr (ValTmp 0)]])
  , ("array-ptr-gep", mod1 [bufG] ptr
      [blk "entry" [ gep (TyArray 4 i8) (ValGlobal "buf") [c64 0, c64 2]
                   , gep ptr (ValGlobal "buf") [c64 1], retPtr (ValTmp 1)]])
  , ("phi", mod1 [] i64
      [ blk "entry" [ICondBr (c1 1) "a" "b"]
      , blk "a" [IBr "merge"], blk "b" [IBr "merge"]
      , blk "merge" [IPhi i64 [(c64 1, "a"), (c64 2, "b")], IRet (Just (i64, ValTmp 0))] ])
  , ("const-gep", mod1 [bufG, glob "p" ptr
        (Just (ConstGep False i8 (ConstGlobalAddr "buf") [ci64 2]))] TyVoid
      [blk "entry" [IRet Nothing]])
  ]
-- (-) malformed shapes; first five are regressions (encoded pre-fix)
negCases :: [(String, LlvmModule)]
negCases =
  [ ("empty GEP indices refused", mod1 [bufG] ptr
      [blk "entry" [gep i8 (ValGlobal "buf") [], retPtr (ValTmp 0)]])
  , ("non-integer later GEP index refused", mod1 [bufG] ptr
      [blk "entry" [gep (TyArray 4 i8) (ValGlobal "buf") [c64 0, ValGlobal "buf"], retPtr (ValTmp 0)]])
  , ("void GEP source type refused", mod1 [bufG] ptr
      [blk "entry" [gep TyVoid (ValGlobal "buf") [c64 1], retPtr (ValTmp 0)]])
  , ("void PHI type refused", mod1 [] TyVoid
      [ blk "entry" [ICondBr (c1 1) "a" "b"]
      , blk "a" [IBr "merge"], blk "b" [IBr "merge"]
      , blk "merge" [IPhi TyVoid [(ValConstTy TyVoid ConstNull, "a"),
                                  (ValConstTy TyVoid ConstNull, "b")], IRet Nothing] ])
  , ("float constant-GEP index refused", mod1 [bufG, glob "p" ptr
        (Just (ConstGep False i8 (ConstGlobalAddr "buf") [ConstDouble 1.5]))] TyVoid
      [blk "entry" [IRet Nothing]])
  , ("PHI predecessor mismatch refused (control)", mod1 [] i64
      [ blk "entry" [ICondBr (c1 1) "a" "b"]
      , blk "a" [IBr "merge"], blk "b" [IBr "merge"]
      , blk "merge" [IPhi i64 [(c64 1, "a")], IRet (Just (i64, ValTmp 0))] ])
  ]

encodes :: LlvmModule -> IO Bool
encodes m = do r <- try (evaluate (BS.length (encodeModule m)))
               case r of Left (_ :: ErrorCall) -> pure False; Right _ -> pure True
findTool :: String -> IO (Maybe FilePath)
findTool n = do p <- findExecutable n
                case p of
                  Just x -> pure (Just x)
                  Nothing -> do let c = "/opt/homebrew/opt/llvm/bin/" ++ n
                                ex <- doesFileExist c
                                pure (if ex then Just c else Nothing)
oracle :: String -> LlvmModule -> IO Bool
oracle name m = do
  bin <- findTool "llvm-bcanalyzer"; opt <- findTool "opt"
  case (bin, opt) of
    (Nothing, Nothing) -> putStrLn ("SKIP external oracle absent: " ++ name) >> pure True
    _ -> do let path = "/tmp/gepphi-" ++ name ++ ".bc"
            BS.writeFile path (encodeModule m)
            oks <- mapM run ([(b, [path]) | Just b <- [bin]]
                 ++ [(o, ["-passes=verify", "-disable-output", path]) | Just o <- [opt]])
            pure (and oks)
  where run (b, args) = do (code, out, err) <- readProcessWithExitCode b args ""
                           case code of
                             ExitSuccess -> pure True
                             _ -> hPutStrLn stderr (b ++ ": " ++ out ++ err) >> pure False
main :: IO ()
main = do
  posOks <- mapM (\(n, m) -> do
    ok <- encodes m
    det <- if ok then pure (encodeModule m == encodeModule m) else pure False
    orc <- if ok then oracle n m else pure False
    putStrLn ((if ok && det && orc then "PASS " else "FAIL ") ++ "(+) " ++ n)
    pure (ok && det && orc)) posCases
  negOks <- mapM (\(n, m) -> do
    refused <- not <$> encodes m
    putStrLn ((if refused then "PASS " else "FAIL ") ++ "(-) " ++ n)
    pure refused) negCases
  unless (and (posOks ++ negOks)) $ hPutStrLn stderr "FAILURES" >> exitFailure
  putStrLn ("ALL PASS (" ++ show (length posCases) ++ " (+) / "
            ++ show (length negCases) ++ " (-) incl. regressions)")
