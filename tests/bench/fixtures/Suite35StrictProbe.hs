-- SPDX-License-Identifier: Apache-2.0
-- | Executable probe for Note [Scope-correct free variables] (MstgAst).
--
-- Prints @strict@/@set@ free-variable sets per fixture plus the
-- soundness property: the strict set is a subset of the shared set,
-- and every name the strict set drops is a binder of the fixture
-- (so quarantine can only miss pairs, never forge them). Exits
-- nonzero if any property fails.
module Main where

import Data.List (intercalate, sort)
import qualified Data.Set as Set
import MstgAst
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

top :: String -> MstgIdent
top name = MstgIdent (Just "probe-unit") (Just "Probe") "v" name Nothing Nothing

topF, topG :: MstgIdent
topF = top "topF"
topG = top "topG"

conI, tyCon :: MstgIdent
conI = MstgIdent (Just "ghc-prim") (Just "GHC.Types") "c" "I#" Nothing Nothing
tyCon = MstgIdent (Just "ghc-prim") (Just "GHC.Types") "t" "Int" Nothing Nothing

xI, jI, wI, sI, cbI, xbI :: MstgIdent
xI = localIdent "x" 1
jI = localIdent "j" 2
wI = localIdent "w" 3
sI = localIdent "s" 4
cbI = localIdent "cb" 5
xbI = localIdent "xb" 6

binder :: MstgIdent -> MstgBinder
binder ident = MstgBinder ident [MstgRep "int"] Nothing

xB, jB, wB, cbB, xbB :: MstgBinder
xB = binder xI
jB = binder jI
wB = binder wI
cbB = binder cbI
xbB = binder xbI

mkClosure :: [MstgIdent] -> [MstgBinder] -> MstgExpr -> MstgRhs
mkClosure free args body = MClosure "upd" "ccs" free args body Nothing Nothing

fixturesRhs :: [(String, MstgRhs, [MstgIdent])]
fixturesRhs =
  [ ("closure-rhs", mkClosure [topF] [xB] (MApp topF [MVarArg xI]), [xI])
  , ("thunk-kept", MThunk (MVar topF), [])
  ]

fixturesExpr :: [(String, MstgExpr, [MstgIdent])]
fixturesExpr =
  [ ( "nested-join"
    , MLet
        True
        [MstgBind wB (mkClosure [topF] [jB] (MApp topF [MVarArg jI, MVarArg sI]))]
        (MApp topG [MVarArg wI])
    , [wI, jI]
    )
  , ( "let-bound-deleted"
    , MLet True [MstgBind xB (MThunk (MVar topF))] (MVar xI)
    , [xI]
    )
  , ( "case-binders"
    , MCase
        (MVar topF)
        cbB
        (MAlgAlt tyCon)
        [MstgAlt (MDataAlt conI) [xbB] (MApp topG [MVarArg xbI, MVarArg cbI])]
    , [cbI, xbI]
    )
  , ("free-kept", MApp topF [MVarArg topG], [])
  ]

names :: Set.Set MstgIdent -> String
names = intercalate "," . sort . map miName . Set.toList

report :: String -> Set.Set MstgIdent -> Set.Set MstgIdent -> [MstgIdent] -> IO Bool
report label strictSet setSet binders = do
  putStrLn ("strict:" ++ label ++ ":" ++ names strictSet)
  putStrLn ("set:" ++ label ++ ":" ++ names setSet)
  let prop =
        strictSet `Set.isSubsetOf` setSet
          && (setSet `Set.difference` strictSet) `Set.isSubsetOf` Set.fromList binders
  putStrLn ("property:" ++ label ++ ":" ++ show prop)
  return prop

main :: IO ()
main = do
  okRhs <-
    mapM
      (\(label, rhs, binders) -> report label (freeVarsRhsStrict rhs) (freeVarsRhsSet rhs) binders)
      fixturesRhs
  okExpr <-
    mapM
      (\(label, expr, binders) -> report label (freeVarsExprStrict expr) (freeVarsExprSet expr) binders)
      fixturesExpr
  if and (okRhs ++ okExpr)
    then return ()
    else do
      hPutStrLn stderr "Suite35StrictProbe: soundness property FAILED"
      exitFailure
