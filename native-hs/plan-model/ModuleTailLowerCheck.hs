-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the Hello tail-call producer: the five fixture
-- closures lower to methods that validate against the fixture identities
-- and labels with canonical round-trips and byte-identity re-encoding,
-- while a non-tail body, an unknown callee, an arity mismatch and the
-- non-closure bindings refuse. Reads the retained Hello fixture (first
-- @argv@ entry, else the repo-root-relative default below); no JVM
-- execution.
module Main (main) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod
  , encodeFinishedMethod
  , fmBinding
  , fmName
  , parseFinishedMethod
  , validateFinishedMethod
  )
import Jstg.Ast
  ( AstBind (AstBind)
  , AstDoc
  , AstExpr (AstApp, AstLit)
  , AstIdent (AstIdent)
  , AstItem (AstBindGroup, AstString)
  , AstLiteral (NumberLiteral)
  , AstRhs (AstClosure, AstConRhs)
  , Entity (BindingEntity)
  , astItems
  , astUnit
  , binderIdent
  , readAstDoc
  )
import Jstg.Json (parseJson)
import ModuleTailLower
  ( lowerHelloTailCalls
  , lowerTailItem
  , tailTargets
  )
import System.Environment (getArgs)

main :: IO ()
main = do
  argv <- getArgs
  let fixturePath = case argv of
        (path : _) -> path
        _ -> "tests/e2e/fixtures-finished-method/hello-main.jstg.json"
  text <- readFile fixturePath
  doc <- case parseJson text >>= readAstDoc of
    Left why -> ioError (userError ("hello fixture refused: " ++ why))
    Right parsed -> pure parsed
  positiveFive doc
  refusalRows doc
  putStrLn "ModuleTailLowerCheck: focused checks passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

docHash :: String
docHash = replicate 64 'a'

srcHash :: String
srcHash = replicate 64 'b'

-- | The method names the producer assigns in document order.
expectedNames :: [String]
expectedNames = [method | (_, _, method) <- tailTargets]

-- | The fixture identities the producer mints methods for.
expectedBindings :: AstDoc -> [LM.Identity]
expectedBindings doc =
  [ LM.Identity "binding" (astUnit doc) modul name "v" Nothing Nothing
  | (modul, name, _) <- tailTargets
  ]

positiveFive :: AstDoc -> IO ()
positiveFive doc = do
  methods <- case lowerHelloTailCalls docHash srcHash doc of
    Left why -> ioError (userError ("hello tail lowering refused: " ++ why))
    Right lowered -> pure lowered
  assert "five tail methods" (length methods == 5)
  assert "methods are b0..b4 in document order" (map fmName methods == expectedNames)
  let provided = expectedBindings doc
  assert "bindings follow the fixture identities" (map fmBinding methods == provided)
  let labelMap = zip provided ([0, 1, 2, 3, 4] :: [Integer])
  mapM_ (checkMethod provided labelMap) methods

checkMethod :: [LM.Identity] -> [(LM.Identity, Integer)] -> FinishedMethod -> IO ()
checkMethod provided labelMap method = do
  let text = encodeFinishedMethod method
  back <- case parseFinishedMethod text of
    Left why -> ioError (userError ("tail method refused: " ++ why))
    Right decoded -> pure decoded
  assert ("tail method round-trips: " ++ fmName method) (back == method)
  assert ("tail method re-encodes byte-identically: " ++ fmName method)
    (encodeFinishedMethod back == text)
  case validateFinishedMethod provided labelMap method of
    Left why -> ioError (userError ("tail method invalid: " ++ why))
    Right () -> pure ()

-- | A non-application body for the mutation rows below.
litBody :: AstExpr
litBody = AstLit (NumberLiteral "int" "3")

-- | A callee no admitted spine knows.
unknownCallee :: AstIdent
unknownCallee =
  AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.TopHandler") "v" "noSuchHandler" Nothing Nothing

-- | Rewrite the body of one named closure, leaving every other item alone.
mapNamedRhs :: AstDoc -> String -> String -> (AstExpr -> AstExpr) -> AstDoc
mapNamedRhs doc modul name change = doc { astItems = map fix (astItems doc) }
  where
    fix item = case item of
      AstBindGroup False [AstBind binder (AstClosure u c f as body r d)]
        | named binder ->
            AstBindGroup False [AstBind binder (AstClosure u c f as (change body) r d)]
      _ -> item
    named binder = case binderIdent binder of
      AstIdent BindingEntity (Just unit) (Just modul_) "v" name_ Nothing Nothing ->
        unit == astUnit doc && modul_ == modul && name_ == name
      _ -> False

findItem :: (AstItem -> Bool) -> AstDoc -> Maybe AstItem
findItem wanted doc = case filter wanted (astItems doc) of
  (found : _) -> Just found
  _ -> Nothing

isStringItem :: AstItem -> Bool
isStringItem (AstString _ _) = True
isStringItem _ = False

isConItem :: AstItem -> Bool
isConItem (AstBindGroup False [AstBind _ (AstConRhs _ _ _ _)]) = True
isConItem _ = False

refusalRows :: AstDoc -> IO ()
refusalRows doc = do
  assert "non-tail body refuses"
    (isLeft (lowerHelloTailCalls docHash srcHash
      (mapNamedRhs doc "Main" "main1" (const litBody))))
  assert "unknown callee refuses"
    (isLeft (lowerHelloTailCalls docHash srcHash
      (mapNamedRhs doc "Main" "main4" swapCallee)))
  assert "arity mismatch refuses"
    (isLeft (lowerHelloTailCalls docHash srcHash
      (mapNamedRhs doc "Main" "main1" shorten)))
  case findItem isStringItem doc of
    Just str -> assert "string binding has no method"
      (isLeft (lowerTailItem docHash srcHash "b0" doc str))
    Nothing -> ioError (userError "fixture is missing its string items")
  case findItem isConItem doc of
    Just con -> assert "static binding has no method"
      (isLeft (lowerTailItem docHash srcHash "b0" doc con))
    Nothing -> ioError (userError "fixture is missing its con-static items")
  where
    swapCallee body = case body of
      AstApp _ args -> AstApp unknownCallee args
      _ -> body
    shorten body = case body of
      AstApp fun args -> AstApp fun (take 3 args)
      _ -> body
