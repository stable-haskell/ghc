-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused CAF join-wrapper checks for source-derived local functions:
-- the actual008 shape hides exactly the two private FUNCTION methods
-- from CAF discovery while keeping every physical method emitted, and
-- each counterfeit declaration axis refuses. Synthetic-only; no fixtures,
-- no file IO, no JVM execution.
module Main (main) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (..)
  , FinishedOp (..)
  , InfoKind (..)
  , MethodInfo (..)
  )
import Jstg.Ast (AstIdent (..), AstRep (..), Entity (..))
import ModuleLexicalThunkPlan
  ( LexicalCapture (..)
  , LocalFunctionCapture (..)
  , LocalFunctionPathStep (..)
  )
import ModuleLocalFunctionInfo (LocalFunctionInfo (..), localFunctionMethodInfo)
import ModuleScaffold
  ( joinCafRegistrations
  , joinCafRegistrationsWithAlgebraic
  , joinCafRegistrationsWithLocalFunctions
  )

main :: IO ()
main = do
  positiveLocalFunctionsHidden
  negativeControls
  emptyRowsControl
  putStrLn "ModuleLocalFunctionCafCheck: focused checks passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

docHash :: String
docHash = replicate 64 'a'

srcHash :: String
srcHash = replicate 64 'b'

owner :: LM.Identity
owner = LM.Identity "binding" "main" "Main" "main_sat" "v" (Just 0) Nothing

foreignOwner :: LM.Identity
foreignOwner = LM.Identity "binding" "main" "Main" "other" "v" (Just 1) Nothing

localId :: String -> Integer -> AstIdent
localId name ordinal = AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)

publicMethod :: FinishedMethod
publicMethod = FinishedMethod
  owner "hs/main/Main" "b0" "(Lghcjvm/rts/Fiber;)I" docHash srcHash 4
  [MethodInfo 0 Thunk "b0" 0 0 0 0 0 False]
  [FLabel "e", FReturn]

rowA :: LocalFunctionInfo
rowA = LocalFunctionInfo
  { lfiOwner = owner
  , lfiIdentity = localId "ds" 0
  , lfiPath = [LocalFunctionLetBody]
  , lfiLabel = 1
  , lfiInfoIndex = 1
  , lfiFormalArity = 1
  , lfiFormalReps = ["lifted"]
  , lfiResultReps = ["lifted"]
  , lfiSourceCaptures = [localId "c1" 11]
  , lfiCaptureMap = [LocalFunctionCapture (localId "c1" 11) [localId "c1" 11]]
  , lfiPhysicalCaptures = [LexicalCapture (localId "c1" 11) [AstRep "lifted"]]
  , lfiIncomingW = 0
  , lfiIncomingR = 1
  }

rowB :: LocalFunctionInfo
rowB = LocalFunctionInfo
  { lfiOwner = owner
  , lfiIdentity = localId "ds5" 1
  , lfiPath = [LocalFunctionLetBody]
  , lfiLabel = 2
  , lfiInfoIndex = 2
  , lfiFormalArity = 1
  , lfiFormalReps = ["lifted"]
  , lfiResultReps = ["lifted"]
  , lfiSourceCaptures = [localId "c2" 12, localId "c3" 13, localId "c4" 14]
  , lfiCaptureMap =
      [ LocalFunctionCapture (localId "c2" 12) [localId "c2" 12]
      , LocalFunctionCapture (localId "c3" 13) [localId "c3" 13]
      , LocalFunctionCapture (localId "c4" 14) [localId "c4" 14]
      ]
  , lfiPhysicalCaptures =
      [ LexicalCapture (localId "c2" 12) [AstRep "lifted"]
      , LexicalCapture (localId "c3" 13) [AstRep "lifted"]
      , LexicalCapture (localId "c4" 14) [AstRep "lifted"]
      ]
  , lfiIncomingW = 0
  , lfiIncomingR = 3
  }

methodFor :: LocalFunctionInfo -> FinishedMethod
methodFor row = FinishedMethod
  (lfiOwner row) "hs/main/Main" ("b" ++ show (lfiLabel row))
  "(Lghcjvm/rts/Fiber;)I" docHash srcHash 4
  [localFunctionMethodInfo row]
  [FLabel "e", FReturn]

methods :: [FinishedMethod]
methods = [publicMethod, methodFor rowA, methodFor rowB]

wrapped :: [LocalFunctionInfo] -> [LM.Identity] -> [FinishedMethod]
  -> Either String [(LM.Identity, Int, Int)]
wrapped rows statics ms = joinCafRegistrationsWithLocalFunctions rows [] [] [] statics ms

-- | The actual008 shape: one public THUNK plus two exact local FUNCTION
-- methods joins to exactly the public CAF registration; the legacy
-- unfiltered view refuses on the same-owner resume-group geometry.
positiveLocalFunctionsHidden :: IO ()
positiveLocalFunctionsHidden = do
  let expected = Right [(owner, 0, 0)]
  assert "local FUNCTION rows keep exact owned physical methods"
    (map methodFor [rowA, rowB] == drop 1 methods)
  assert "wrapper joins exactly the public CAF registration"
    (wrapped [rowA, rowB] [owner] methods == expected)
  assert "public CAF count is unchanged by the local-function hiding"
    (wrapped [rowA, rowB] [owner] methods
      == joinCafRegistrations [owner] [publicMethod])
  assert "legacy unfiltered view refuses the same-owner method triple"
    (isLeft (joinCafRegistrations [owner] methods))

negativeControls :: IO ()
negativeControls = do
  assert "counterfeit local arity refuses"
    (isLeft (wrapped [rowA { lfiFormalArity = 2 }, rowB] [owner] methods))
  assert "duplicate local-function labels refuse"
    (isLeft (wrapped [rowA, rowA] [owner] methods))
  assert "foreign local-function owner refuses"
    (isLeft (wrapped [rowA { lfiOwner = foreignOwner }, rowB] [owner] methods))
  assert "THUNK-kind physical method at a local label refuses"
    (isLeft (wrapped [rowA, rowB] [owner]
      [publicMethod, thunkAt 1, methodFor rowB]))
  assert "declared row without its physical method refuses"
    (isLeft (wrapped [rowA, rowB, missingRow] [owner] methods))
  assert "mismatched incoming banks refuse"
    (isLeft (wrapped [rowA { lfiIncomingR = 2 }, rowB] [owner] methods))
  assert "mismatched info index refuses"
    (isLeft (wrapped [rowA { lfiInfoIndex = 9 }, rowB] [owner] methods))
  assert "missing static CAF cell refuses"
    (isLeft (wrapped [rowA, rowB] [] methods))
  where
    thunkAt label = FinishedMethod
      owner "hs/main/Main" ("b" ++ show (label :: Integer))
      "(Lghcjvm/rts/Fiber;)I" docHash srcHash 4
      [MethodInfo (fromInteger label) Thunk ("b" ++ show label) 0 0 0 0 0 False]
      [FLabel "e", FReturn]
    missingRow = rowB { lfiLabel = 3, lfiInfoIndex = 3 }

-- | With no local rows the wrapper behaves exactly like the legacy
-- algebraic join on the same inputs.
emptyRowsControl :: IO ()
emptyRowsControl = do
  assert "empty local rows match the algebraic join on the full triple"
    (wrapped [] [owner] methods
      == joinCafRegistrationsWithAlgebraic [] [] [] [owner] methods)
  assert "empty local rows match the algebraic join on the public method"
    (wrapped [] [owner] [publicMethod]
      == joinCafRegistrationsWithAlgebraic [] [] [] [owner] [publicMethod])
  assert "empty local rows keep the public CAF registration"
    (wrapped [] [owner] [publicMethod] == Right [(owner, 0, 0)])
