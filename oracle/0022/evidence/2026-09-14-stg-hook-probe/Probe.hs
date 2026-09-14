-- SPDX-License-Identifier: Apache-2.0
-- Feasibility probe for ADR 0010: capture [CgStgTopBinding] through the GHC API
-- stgToCmmHook of the Goal 0020 oracle, then chain to the default codegen.
-- PROBE_HOOK=0 runs the same driver without the hook (control).
module Main (main) where

import Control.Monad.IO.Class (liftIO)
import Data.List (intercalate)
import qualified Data.Map.Strict as M
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode (..), exitWith)

import qualified GHC as G
import GHC.Driver.Env (hsc_hooks, hsc_logger, hsc_tmpfs)
import GHC.Driver.Hooks (Hooks (..))
import GHC.Driver.Monad (getSession, modifySession)
import GHC.Stg.Syntax
import GHC.StgToCmm (codeGen)
import GHC.StgToCmm.Config (stgToCmmThisModule)
import GHC.Types.Id (Id)
import GHC.Types.Name (getName, isExternalName, nameOccName)
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Types.SrcLoc (noLoc, unLoc)
import GHC.Types.Unique (getKey, getUnique)
import GHC.Unit.Module (moduleName, moduleNameString)

main :: IO ()
main = do
  libdir : args <- getArgs
  hook <- maybe True (/= "0") <$> lookupEnv "PROBE_HOOK"
  ok <- G.runGhc (Just libdir) $ do
    env0 <- getSession
    df0 <- G.getSessionDynFlags
    (df1, files, _) <- G.parseDynamicFlags (hsc_logger env0) df0 (map noLoc args)
    _ <- G.setSessionDynFlags df1
    if hook then installHook else pure ()
    targets <- mapM (\f -> G.guessTarget (unLoc f) Nothing Nothing) files
    G.setTargets targets
    G.load G.LoadAllTargets
  exitWith (if G.succeeded ok then ExitSuccess else ExitFailure 1)

installHook :: G.Ghc ()
installHook = do
  env <- getSession
  let logger = hsc_logger env
      tmpfs = hsc_tmpfs env
      h cfg ipm tycons ccs binds = do
        liftIO (putStr (summarise (moduleNameString (moduleName (stgToCmmThisModule cfg))) binds))
        fst <$> codeGen logger tmpfs cfg ipm tycons ccs binds
  modifySession $ \e -> e {hsc_hooks = (hsc_hooks e) {stgToCmmHook = Just h}}

summarise :: String -> [CgStgTopBinding] -> String
summarise modn binds =
  unlines $
    ( "MODULE " ++ modn
        ++ " top=" ++ show (length tops)
        ++ " external=" ++ show (length (filter (isExternalName . getName) tops))
        ++ " topOccNamesShared=" ++ show (sharedOcc tops)
        ++ " localBinders=" ++ show (length locals)
        ++ " localOccNamesShared=" ++ show (sharedOcc locals)
    )
      : map describe binds
  where
    tops = concatMap topIds binds
    locals = concatMap topLocals binds

-- Number of OccNames that name more than one distinct Id (by Unique).
sharedOcc :: [Id] -> Int
sharedOcc ids =
  M.size . M.filter ((> 1) . M.size) $
    M.fromListWith M.union [(occ i, M.singleton (getKey (getUnique i)) ()) | i <- ids]

occ :: Id -> String
occ = occNameString . nameOccName . getName

pairs :: CgStgBinding -> [(Id, CgStgRhs)]
pairs (StgNonRec i r) = [(i, r)]
pairs (StgRec ps) = ps

topIds :: CgStgTopBinding -> [Id]
topIds (StgTopStringLit i _) = [i]
topIds (StgTopLifted b) = map fst (pairs b)

topLocals :: CgStgTopBinding -> [Id]
topLocals (StgTopStringLit _ _) = []
topLocals (StgTopLifted b) = concatMap (rhsBinders . snd) (pairs b)

rhsBinders :: CgStgRhs -> [Id]
rhsBinders (StgRhsClosure _ _ _ args body _) = args ++ exprBinders body
rhsBinders StgRhsCon {} = []

exprBinders :: CgStgExpr -> [Id]
exprBinders e = case e of
  StgCase scrut b _ alts ->
    exprBinders scrut ++ [b] ++ concatMap (\a -> alt_bndrs a ++ exprBinders (alt_rhs a)) alts
  StgLet _ bind body -> letBinders bind ++ exprBinders body
  StgLetNoEscape _ bind body -> letBinders bind ++ exprBinders body
  StgTick _ x -> exprBinders x
  _ -> []
  where
    letBinders bind = concatMap (\(i, r) -> i : rhsBinders r) (pairs bind)

describe :: CgStgTopBinding -> String
describe (StgTopStringLit i _) = "  " ++ occ i ++ " string"
describe (StgTopLifted b) = intercalate "\n" ["  " ++ occ i ++ " " ++ rhsKind r | (i, r) <- pairs b]

rhsKind :: CgStgRhs -> String
rhsKind (StgRhsClosure _ _ upd args _ _) = "closure upd=" ++ updName upd ++ " arity=" ++ show (length args)
rhsKind StgRhsCon {} = "con"

updName :: UpdateFlag -> String
updName u = case u of
  ReEntrant -> "ReEntrant"
  Updatable -> "Updatable"
  SingleEntry -> "SingleEntry"
  JumpedTo -> "JumpedTo"
