-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused source and emitted-fragment checks for the local I# allocation.
module Main (main) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod (FinishedOp (..))
import Jstg.Ast
  ( AstArg (AstVar)
  , AstBind (AstBind)
  , AstBinder (..)
  , AstConstructor (AstConstructor)
  , AstDoc (..)
  , AstExpr (AstLet)
  , AstIdent (..)
  , AstItem (AstBindGroup, AstString)
  , AstRep (AstRep)
  , AstRhs (AstClosure, AstConRhs)
  , ConstructorLayout (FieldReps)
  , Entity (BindingEntity, ConstructorEntity)
  , astItems
  , binderIdent
  )
import Jstg.Json (parseJson)
import Jstg.Ast (readAstDoc)
import ModuleIntConstructorLetLower
  ( IntConstructorLet (..)
  , emitIntConstructorAllocation
  , lowerValueSensitiveIntConstructorLet
  )
import System.Environment (getArgs)

main :: IO ()
main = do
  argv <- getArgs
  let path = case argv of
        (candidate : _) -> candidate
        _ -> "tests/e2e/fixtures/native-boxed-int-cases/value-sensitive/Main.jstg.json"
  raw <- readFile path
  doc <- case parseJson raw >>= readAstDoc of
    Left why -> ioError (userError ("value-sensitive JSTG refused: " ++ why))
    Right parsed -> pure parsed
  let constructors = sourceConstructors doc
  positive doc constructors
  refusal doc constructors
  putStrLn "ModuleIntConstructorLetLowerCheck: focused checks passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

positive :: AstDoc -> [LM.Constructor] -> IO ()
positive doc constructors = do
  plan <- right "captured one-let source" (lowerValueSensitiveIntConstructorLet doc constructors)
  assert "entry and generated owner come from source document"
    (iclEntry plan == consumeIdentity && iclOwner plan == "hs/main/Main")
  assert "full I# descriptor resolves at source/request constructor index 0"
    ((case constructors of
        first : _ -> iclConstructor plan == LM.ctorId first
        [] -> False) && iclConstructorIndex plan == 0
      && iclConstructorTag plan == 1)
  assert "source formal order derives two category-2 word slots then one reference local"
    (iclField plan == local "x" 0 && iclWordLocal plan == 2
      && iclReferenceLocal plan == 6 && iclMaxLocals plan == 7)
  assert "boxed value is rooted in the first free Fiber reference slot"
    (iclReferenceRoot plan == 0)
  assert "tail identities retain dictionary and local boxed argument"
    (iclTailCallee plan == printIdentity && iclTailDictionary plan == globalAst "GHC.Internal.Show" "$fShowInt"
      && iclTailValue plan == local "consume_sat" 0)
  assert "physical allocation uses source cons index, raw word, fresh Con$W1, charge-after-success, and root store"
    (emitIntConstructorAllocation plan == expectedOps 0)
  shifted <- right "reordered request constructor table" $
    lowerValueSensitiveIntConstructorLet doc (otherConstructor : constructors)
  assert "constructor position follows exact request/manifest order"
    (iclConstructorIndex shifted == 1 && emitIntConstructorAllocation shifted == expectedOps 1)

refusal :: AstDoc -> [LM.Constructor] -> IO ()
refusal doc constructors = do
  assert "missing request I# refuses" $
    isLeft (lowerValueSensitiveIntConstructorLet doc (filter ((/= intConstructorId) . LM.ctorId) constructors))
  assert "duplicate request I# refuses" $
    isLeft (lowerValueSensitiveIntConstructorLet doc (constructors ++ [constructorRow]))
  assert "request field layout mismatch refuses" $
    isLeft (lowerValueSensitiveIntConstructorLet doc (map corruptConstructor constructors))
  assert "recursive local binding refuses" $
    isLeft (lowerValueSensitiveIntConstructorLet (mutateConsumeBody recursiveLet doc) constructors)
  assert "wrong payload local refuses" $
    isLeft (lowerValueSensitiveIntConstructorLet (mutateConsumeBody wrongPayload doc) constructors)
  assert "constructor CCS drift refuses" $
    isLeft (lowerValueSensitiveIntConstructorLet (mutateConsumeBody wrongCcs doc) constructors)

right :: String -> Either String a -> IO a
right _ (Right value) = pure value
right label (Left why) = ioError (userError (label ++ ": " ++ why))

expectedOps :: Int -> [FinishedOp]
expectedOps conIndex =
  [ FNew "ghcjvm.rts.Con$W1"
  , FDup
  , FLoadRef 0
  , FGetField "hs/main/Main" "cons" "[Lghcjvm/rts/Info;"
  , FLdcInt conIndex
  , FArrayLoad
  , FLoadWord 2
  , FInvokeSpecial "ghcjvm.rts.Con$W1" "<init>" "(Lghcjvm/rts/Info;J)V"
  , FLoadRef 1
  , FLdcLong 16
  , FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess"
      "(Lghcjvm/rts/Fiber;J)V"
  , FStoreRef 6
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FLoadRef 6
  , FArrayStore
  ]

sourceConstructors :: AstDoc -> [LM.Constructor]
sourceConstructors doc = map convert (astConstructors doc)
  where
    convert (AstConstructor ident_ _ tag _ (FieldReps reps)) =
      LM.Constructor (fromJustIdentity ident_) (fromInteger tag) (map spelling reps)
    convert (AstConstructor _ _ _ _ _) = error "fixture has unsupported constructor layout"
    spelling (AstRep value) = value
    fromJustIdentity ident_ = case fullIdentity ident_ of
      Just value -> value
      Nothing -> error "fixture constructor identity is not fully qualified"

corruptConstructor :: LM.Constructor -> LM.Constructor
corruptConstructor row
  | LM.ctorId row == intConstructorId = row { LM.ctorFieldReps = ["lifted"] }
  | otherwise = row

constructorRow :: LM.Constructor
constructorRow = LM.Constructor intConstructorId 1 ["int"]

otherConstructor :: LM.Constructor
otherConstructor = LM.Constructor
  (LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "ZZZ" "d" Nothing Nothing)
  1 ["addr"]

mutateConsumeBody :: (AstExpr -> AstExpr) -> AstDoc -> AstDoc
mutateConsumeBody transform doc = doc { astItems = map mutateItem (astItems doc) }
  where
    mutateItem item = case item of
      AstBindGroup recursive binds -> AstBindGroup recursive (map mutateBind binds)
      AstString binder value -> AstString binder value
    mutateBind (AstBind binder rhs) = AstBind binder $ case rhs of
      AstClosure update ccs free args body reps dead
        | binderIdent binder == consumeAstIdent ->
            AstClosure update ccs free args (transform body) reps dead
      _ -> rhs

recursiveLet :: AstExpr -> AstExpr
recursiveLet expression = case expression of
  AstLet False binds body -> AstLet True binds body
  other -> other

wrongPayload :: AstExpr -> AstExpr
wrongPayload expression = case expression of
  AstLet False [AstBind binder (AstConRhs ccs con [_] ticks)] body ->
    AstLet False [AstBind binder (AstConRhs ccs con [AstVar (local "ds" 0)] ticks)] body
  other -> other

wrongCcs :: AstExpr -> AstExpr
wrongCcs expression = case expression of
  AstLet False [AstBind binder (AstConRhs _ con args ticks)] body ->
    AstLet False [AstBind binder (AstConRhs "caf" con args ticks)] body
  other -> other

intConstructorId :: LM.Identity
intConstructorId = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "I#" "d" Nothing Nothing

consumeIdentity :: LM.Identity
consumeIdentity = LM.Identity "binding" "main" "Main" "consume" "v" (Just 0) Nothing

printIdentity :: LM.Identity
printIdentity = globalBinding "GHC.Internal.System.IO" "print"

globalBinding :: String -> String -> LM.Identity
globalBinding modul name = LM.Identity "binding" "ghc-internal" modul name "v" Nothing Nothing

globalAst :: String -> String -> AstIdent
globalAst modul name = AstIdent BindingEntity (Just "ghc-internal") (Just modul)
  "v" name Nothing Nothing

consumeAstIdent :: AstIdent
consumeAstIdent = AstIdent BindingEntity (Just "main") (Just "Main") "v" "consume" Nothing (Just 0)

local :: String -> Integer -> AstIdent
local name ordinal = AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)

fullIdentity :: AstIdent -> Maybe LM.Identity
fullIdentity ident_ = case ident_ of
  AstIdent ConstructorEntity (Just unit) (Just modul) "d" name parent ordinal ->
    Just (LM.Identity "constructor" unit modul name "d" (fmap fromInteger ordinal) parent)
  _ -> Nothing
