-- SPDX-License-Identifier: Apache-2.0
-- | G37 libllvm triad (INV-QUAL-007): pinned @-O0@ @Lib.answer@ shape
-- @op $fNumInt x (I# 1)@ (class op, not @$fNumInt_$c<op>$@) lowers to
-- boxed-@Int@ @i64@ arithmetic. Regression: pre-fix fails with
-- @unknown callee (external calls unsupported): ...Num.+@.
-- Build: ghc -O1 -Wall -Werror -inative-hs/llvm -inative-hs/jstg --make
--   native-hs/llvm/G37LibLlvmNumIntCheck.hs -o /tmp/g37libllvm-check
module Main (main) where

import Control.Monad (unless, when)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import Jstg.Ast
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import MstgToLlvmBitcode (lowerDocWith)
import System.Directory (getTemporaryDirectory, findExecutable)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)

rep :: String -> AstRep; rep = AstRep
bid :: String -> String -> String -> AstIdent
bid u m n = AstIdent BindingEntity (Just u) (Just m) "v" n Nothing Nothing
dictInt, dictBad, iCon, intTy, answerId, xId, satId :: AstIdent
dictInt = bid "ghc-internal" "GHC.Internal.Num" "$fNumInt"
dictBad = bid "ghc-internal" "GHC.Internal.Num" "$fNumInteger"
iCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "I#" Nothing Nothing
intTy = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Int" Nothing Nothing
answerId = bid "main" "Lib" "answer"
xId = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)
satId = AstIdent BindingEntity Nothing Nothing "v" "answer_sat" Nothing (Just 0)
bd :: AstIdent -> String -> AstBinder; bd i r = AstBinder i [rep r] Nothing

-- | Exact pinned -O0 Lib shape, parameterised over op/dict/operands.
answerDoc :: String -> AstIdent -> [AstArg] -> AstDoc
answerDoc = answerDocE True

-- | As 'answerDoc', optionally omitting the class-op external
-- prototype. The negative legs use the omission: with the prototype
-- present a wrong-dictionary application would lower as an external
-- call ('lowerAppPlain') and never reach the honest refusal.
answerDocE :: Bool -> String -> AstIdent -> [AstArg] -> AstDoc
answerDocE withOpExt op dict rest = AstDoc "2.2-draft" "main" "Lib" []
  [AstBindGroup False [AstBind (AstBinder answerId [rep "lifted"] (Just True)) rhs]]
  [AstConstructor iCon intTy 1 1 (FieldReps [rep "int"])]
  [AstTycon intTy [(iCon, 1)]]
  ([ AstExternal dict 0 "absent" "other" (Just [rep "lifted"]) Nothing ]
   ++ [ AstExternal (bid "ghc-internal" "GHC.Internal.Num" op) 1 "absent" "class-op" (Just [rep "lifted"]) Nothing | withOpExt ])
  where
    rhs = AstClosure "reentrant" "dont-care" [] [bd xId "lifted"] body (Just [rep "lifted"]) Nothing
    body = AstLet False
      [AstBind (bd satId "lifted") (AstConRhs "current" iCon [AstLitArg (NumberLiteral "int" "1")] Nothing)]
      (AstApp (bid "ghc-internal" "GHC.Internal.Num" op) (AstVar dict : rest))

libDoc :: AstDoc; libDoc = answerDoc "+" dictInt [AstVar xId, AstVar satId]

leg :: String -> Bool -> IO Bool
leg n ok = do unless ok $ hPutStrLn stderr ("FAIL " ++ n)
              when ok $ putStrLn ("PASS " ++ n); pure ok

optBoth :: LlvmModule -> IO Bool
optBoth m = do
  tmp <- getTemporaryDirectory
  let p = tmp </> "g37libllvm-check.bc"
  BS.writeFile p (encodeModule m)
  mo <- findExecutable "opt"; mb <- findExecutable "llvm-bcanalyzer"
  case (mo, mb) of
    (Just o, Just b) -> do
      (c1, _, _) <- readProcessWithExitCode o ["-passes=verify", "-disable-output", p] ""
      (c2, _, _) <- readProcessWithExitCode b [p] ""
      pure (c1 == ExitSuccess && c2 == ExitSuccess)
    _ -> pure False

hasBinop :: Binop -> LlvmModule -> Bool
hasBinop op m = any instHas [i | f <- modFuncs m, Just bs <- [funBody f], b <- bs, i <- blockInsts b]
  where instHas (IBinop o _ (TyInt 64) _ _) = o == op; instHas _ = False

hasSelect :: LlvmModule -> Bool
hasSelect m = any isSel [i | f <- modFuncs m, Just bs <- [funBody f], b <- bs, i <- blockInsts b]
  where isSel (ISelect (TyInt 64) _ _ _) = True; isSel _ = False

exported :: LlvmModule -> Bool
exported m = any (\f -> funName f == "mstg.main.Lib.answer" && funLinkage f == LExternal && funBody f /= Nothing) (modFuncs m)

noInvented :: LlvmModule -> Bool
noInvented m = all (\f -> not ("GHC.Internal.Num._x2b_" `isInfixOf` funName f)) (modFuncs m)

main :: IO ()
main = do
  let binOps = [("+", BAdd), ("-", BSub), ("*", BMul)]
      lower d = case lowerDocWith Nothing d of { Left e -> Left e; Right m -> Right m }
      isLeftWith s (Left e) = s `isInfixOf` e; isLeftWith _ (Right _) = False
  reg <- case lower libDoc of
    Left e -> do hPutStrLn stderr e; pure False
    Right m -> do v <- optBoth m
                  sequence [leg "R1 exact Lib + lowers, verified" v
                           , leg "P1 exported mstg.main.Lib.answer" (exported m)
                           , leg "P2 boxed i64 BAdd present" (hasBinop BAdd m)
                           , leg "P3 no invented + callee declaration" (noInvented m)] >>= pure . and
  pos <- mapM (\(op, bop) -> case lower (answerDoc op dictInt [AstVar xId, AstVar satId]) of
              Left e -> hPutStrLn stderr e >> pure False
              Right m -> leg ("P4 " ++ op ++ " lowers i64 " ++ show bop) (hasBinop bop m)) binOps
  posU <- mapM (\(op, chk) -> case lower (answerDoc op dictInt [AstVar xId]) of
              Left e -> hPutStrLn stderr e >> pure False
              Right m -> leg ("P5 unary " ++ op ++ " lowers boxed") (chk m))
        [("negate", hasBinop BSub), ("abs", hasSelect), ("signum", hasSelect)]
  let negs =
        [ ("N1 wrong dict $fNumInteger refused", isLeftWith "unknown callee" (lower (answerDocE False "+" dictBad [AstVar xId, AstVar satId])))
        , ("N2 missing operand refused", isLeftWith "Num Int" (lower (answerDoc "+" dictInt [AstVar xId])))
        , ("N3 fromInteger class op refused", isLeftWith "unknown callee" (lower (answerDocE False "fromInteger" dictInt [AstVar xId])))
        , ("N4 unary op with 2 operands refused", isLeftWith "Num Int" (lower (answerDoc "negate" dictInt [AstVar xId, AstVar satId])))
        ]
  negRs <- mapM (uncurry leg) negs
  let results = reg : pos ++ posU ++ negRs
  unless (and results) exitFailure
  exitSuccess
