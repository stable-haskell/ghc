-- SPDX-License-Identifier: Apache-2.0
-- | Behavioral triad for forwarded absent result reps in
-- 'JvmProductionLower' (slot probefwd), through the public
-- 'lowerProductionProgram' manifest only:
-- (R) @B(f,x) = A f x@ and @C(f,x) = let k = 41 in f x@ currently
-- refuse "uninferrable result reps": 'planBind' sees only the direct
-- lifted-formal tail of @A(f:lifted,x:int) = f x@, not a sibling
-- forwarder or a non-recursive let. (+) after the forwarding fix,
-- A\/B\/C keep @type_reps = Nothing@ and their manifest rows carry
-- @bindingResultReps = Nothing@ (the @result_reps@ field is omitted,
-- exactly as Java @Codegen@ writes a null @typeReps@ and the RTS
-- @Linker@ compares import\/target result reps), never the explicit
-- empty tuple @Just \[\]@. (-) a self-cycle, an unknown applied
-- global, an unapplied lifted formal, and a let-shadowed formal all
-- refuse "uninferrable result reps" fail-closed.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionForwardChainCheck.hs (not run this wave).
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import MstgAst
import JvmProductionLower (ProductionLink (..), lowerProductionProgram)
import qualified LinkMetadata as LM
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName :: String
unitName = "main"; modName = "ProbefwdChainCheck"
entryName :: String
entryName = modName ++ ".entry"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just modName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
fId, xId, kId :: MstgIdent
fId = loc "f" 1; xId = loc "x" 2; kId = loc "k" 3
ghostId :: MstgIdent
ghostId = MstgIdent (Just "ghost-unit") (Just "Ghost") "v" "g" Nothing Nothing
args :: [MstgBinder]
args = [MstgBinder fId [MstgRep "lifted"] Nothing
       , MstgBinder xId [MstgRep "int"] Nothing]
fx :: MstgExpr
fx = MApp fId [MVarArg xId]
-- | Absent @type_reps@ closure over the shared @(f:lifted, x:int)@ formals.
fwd :: String -> MstgExpr -> MstgBind
fwd n body = MstgBind (MstgBinder (top n) [] Nothing)
  (MClosure "reentrant" "current" [] args body Nothing Nothing)
letConst :: MstgExpr -> MstgExpr
letConst body = MLet False
  [MstgBind (MstgBinder kId [MstgRep "int"] Nothing)
     (MSingleEntry (MLit (NumberLit "int" "41")))]
  body
shadowLet :: MstgExpr
shadowLet = MLet False
  [MstgBind (MstgBinder fId [MstgRep "int"] Nothing)
     (MSingleEntry (MLit (NumberLit "int" "1")))]
  fx
entryBind :: MstgBind
entryBind = MstgBind (MstgBinder (top "entry") [] Nothing)
  (MClosure "reentrant" "current" []
     [MstgBinder xId [MstgRep "int"] Nothing]
     (MOp (MPrimOp "+#") [MVarArg xId, MLitArg (NumberLit "int" "1")]
        [MstgRep "int"] Nothing)
     (Just [MstgRep "int"]) Nothing)
mkMod :: [MstgBind] -> MstgModule
mkMod binds = MstgModule unitName modName "jvm25" "3.0" [] [] [] [] []
  [MBindGroup False (binds ++ [entryBind])]
run :: [MstgBind] -> Either String ProductionLink
run binds = lowerProductionProgram [mkMod binds] entryName
bindingsOf :: Either String ProductionLink -> Either String [LM.Binding]
bindingsOf (Left why) = Left why
bindingsOf (Right link) = do
  manifests <- mapM (LM.decodeManifest . snd) (plManifests link)
  Right (concatMap LM.manifestBindings manifests)
rowOf :: String -> Either String [LM.Binding] -> Maybe LM.Binding
rowOf _ (Left _) = Nothing
rowOf n (Right rows) = case filter ((== n) . LM.identName . LM.bindingId) rows of
  (r : _) -> Just r
  [] -> Nothing
absentRow :: String -> Either String [LM.Binding] -> Bool
absentRow n rows = case rowOf n rows of
  Just r -> LM.bindingKind r == LM.KindFunction
    && LM.bindingArity r == Just 2
    && LM.bindingArgReps r == Just ["lifted", "int"]
    && LM.bindingResultReps r == Nothing
  Nothing -> False
chainRows :: Either String [LM.Binding]
chainRows = bindingsOf (run
  [ fwd "a" fx
  , fwd "b" (MApp (top "a") [MVarArg fId, MVarArg xId])
  , fwd "c" (letConst fx) ])
explicitRows :: Either String [LM.Binding]
explicitRows = bindingsOf (run
  [ MstgBind (MstgBinder (top "e") [] Nothing)
      (MClosure "reentrant" "current" [] args fx (Just []) Nothing) ])
uninf :: [MstgBind] -> Bool
uninf binds = case run binds of
  Left why -> "uninferrable result reps" `isInfixOf` why
  Right _ -> False
checks :: [(String, Bool)]
checks =
  [ ("+a-direct-forward-absent", absentRow "a" chainRows)
  , ("R-b-sibling-forward-absent", absentRow "b" chainRows)
  , ("R-c-let-forward-absent", absentRow "c" chainRows)
  , ("+explicit-empty-tuple-kept",
      case rowOf "e" explicitRows of
        Just r -> LM.bindingResultReps r == Just []
        Nothing -> False)
  , ("-self-cycle", uninf [fwd "s" (MApp (top "s") [MVarArg fId, MVarArg xId])])
  , ("-unknown-global", uninf [fwd "u" (MApp ghostId [MVarArg xId])])
  , ("-unapplied-formal", uninf [fwd "v" (MApp fId [])])
  , ("-shadowed-formal", uninf [fwd "w" shadowLet])
  ]
main :: IO ()
main = do
  let failures = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionForwardChainCheck ok=" ++ show (length checks))
