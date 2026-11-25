-- SPDX-License-Identifier: Apache-2.0
-- | Captured-producer STM application check: diagnose the real admitted
-- helper document field-for-field. Takes exactly one argv: the path to
-- the admitted @CatchStmEntry.jstg.json@ capture. Proves the direct
-- @catchSTM#@ lane fires on production @bypassLeft@ (child @retryBody@,
-- handler @bomb@), the sat family proves on production
-- @successProtected@ (sat child, TVar capture, @bomb@ handler), and
-- the sat private row files @L+1@ with the capture-derived
-- name/arity/lanes. Synthetic edge cases stay in
-- 'ModuleStmAppLowerCheck'; this module only replays the admitted
-- bytes. Run through the @native-stm-app-captured-check@ wrapper,
-- never bare.
module Main (main) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod (InfoKind (Function), MethodInfo (MethodInfo))
import Jstg.Ast
  ( AstDoc
  , AstIdent (..)
  , Entity (BindingEntity)
  , readAstDoc
  )
import Jstg.Json (parseJson)
import ModuleStmApp (CatchStmAppShape (..), catchStmAppDiagnosis)
import ModuleStmAppLower
  ( CatchStmDirectShape (..)
  , catchStmDirectDiagnosis
  , catchStmDirectOperandRefs
  , catchStmSatOperandRefs
  , stmSatPrivateMethodInfos
  )
import System.Environment (getArgs)
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
  argv <- getArgs
  path <- case argv of
    [path] -> pure path
    _ -> fail "stm-app-captured-check takes exactly the admitted JSTG path"
  raw <- readFile path
  value <- either fail pure (parseJson raw)
  doc <- either fail pure (readAstDoc value)
  ok <- and <$> sequence
    [ assertDirect doc
    , assertSat doc
    , assertSatRow doc
    ]
  unless ok (ioError (userError "stm-app-captured checks failed"))
  putStrLn "ModuleStmAppCapturedCheck: captured checks passed"

assert :: String -> Bool -> IO Bool
assert label condition = do
  unless condition (hPutStrLn stderr ("FAIL " ++ label))
  pure condition

bypassLeftKey :: LM.Identity
bypassLeftKey = LM.Identity "binding" "main" "CatchStmEntry" "bypassLeft" "v" (Just 0) Nothing

successProtectedKey :: LM.Identity
successProtectedKey = LM.Identity "binding" "main" "CatchStmEntry" "successProtected" "v" (Just 0) Nothing

retryBodyIdent :: AstIdent
retryBodyIdent = AstIdent BindingEntity (Just "main") (Just "CatchStmEntry") "v" "retryBody" Nothing (Just 0)

bombIdent :: AstIdent
bombIdent = AstIdent BindingEntity (Just "main") (Just "CatchStmEntry") "v" "bomb" Nothing (Just 0)

retryBodyKey :: LM.Identity
retryBodyKey = LM.Identity "binding" "main" "CatchStmEntry" "retryBody" "v" (Just 0) Nothing

bombKey :: LM.Identity
bombKey = LM.Identity "binding" "main" "CatchStmEntry" "bomb" "v" (Just 0) Nothing

satChildIdent :: AstIdent
satChildIdent = AstIdent BindingEntity Nothing Nothing "v" "successProtected_sat" Nothing (Just 0)

tvIdent :: AstIdent
tvIdent = AstIdent BindingEntity Nothing Nothing "v" "tv" Nothing (Just 0)

assertDirect :: AstDoc -> IO Bool
assertDirect doc = case catchStmDirectDiagnosis doc bypassLeftKey of
  Left err -> assert ("captured bypassLeft refused: " ++ err) False
  Right shape -> and <$> sequence
    [ assert "captured bypassLeft proves the direct shape"
        (shape == CatchStmDirectShape bypassLeftKey retryBodyIdent bombIdent)
    , assert "captured bypassLeft operand refs resolve both owned globals"
        (catchStmDirectOperandRefs shape == Just [retryBodyKey, bombKey])
    ]

assertSat :: AstDoc -> IO Bool
assertSat doc = case catchStmAppDiagnosis doc successProtectedKey of
  Left err -> assert ("captured successProtected refused: " ++ err) False
  Right shape -> and <$> sequence
    [ assert "captured successProtected proves the sat family"
        (shape == CatchStmAppShape successProtectedKey [satChildIdent] [tvIdent] satChildIdent bombIdent)
    , assert "captured successProtected operand refs resolve the handler"
        (catchStmSatOperandRefs shape == Just [bombKey])
    ]

assertSatRow :: AstDoc -> IO Bool
assertSatRow doc =
  assert "captured successProtected private row files L+1"
    (stmSatPrivateMethodInfos doc successProtectedKey 21
      == Right [MethodInfo 22 Function "successProtected_sat" 1 0 1 0 0 False])
