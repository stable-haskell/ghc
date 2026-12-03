-- SPDX-License-Identifier: Apache-2.0
-- | @MstgLinkTyconCheck@: focused acceptance suite for the link-time
-- tycon keep-set repair in 'StgMultiTargetPipeline' (see Note [Prune
-- Keeps Referenced Tycons]).
--
-- Every group follows the mandatory @INV-QUAL-007@ @+@ \/ @-@ \/
-- regression triad in the same suite:
--
-- * regression leg: a reachable closure whose body cases over an
--   'MAlgAlt' class tycon with zero declared constructors (the
--   @Exception.fromException@ superclass-dictionary shape that GHC
--   emits, e.g. @t:Typeable@) and a @tagToEnum#@ site whose result
--   tycon's constructors are all unreferenced. Before the repair,
--   'pruneDeadFromEntry' dropped both tycon rows (kept only
--   constructor-parent tycons) and 'lintModule' failed with
--   @unknown tycon@ -- the @exception-catch-unwind@ link failure on
--   all three multibackends. After the repair the pruned module is
--   lint-clean.
-- * positive (@+@) leg: the pruned module keeps every referenced
--   tycon row, genuinely unreferenced constructor\/tycon rows are still
--   pruned, and the whole merge\/prune\/lint sequence is lint-clean.
-- * negative (@-@) leg: a reference to a tycon with no declaration row
--   -- via 'MAlgAlt' or via an 'MOp' result tycon -- still fails
--   'lintModule' loudly after pruning (fail-closed is preserved; the
--   repair keeps declared rows only, it never weakens the lint).
module Main (main) where

import Data.List (isInfixOf)
import MstgAst
import MstgLint (LintError (..), lintModule)
import StgMultiTargetPipeline (mergeMstgModules, pruneDeadFromEntry)
import System.Exit (exitFailure, exitSuccess)

-- Harness.
--
-- Each check prints @PASS@\/@FAIL@ with its name and contributes to the
-- process exit code, mirroring the 'MstgCheck' convention.

type Check = IO Bool

runCheck :: String -> Bool -> Check
runCheck name ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  return ok

-- Fixture vocabulary (global identities mirror 'globalId': the tycon
-- namespace is @t@, constructors @d@, values @v@).

gT :: String -> MstgIdent
gT name = MstgIdent (Just "test") (Just "LinkTycon") "t" name Nothing Nothing

gD :: String -> MstgIdent
gD name = MstgIdent (Just "test") (Just "LinkTycon") "d" name Nothing Nothing

gV :: String -> MstgIdent
gV name = MstgIdent (Just "test") (Just "LinkTycon") "v" name Nothing Nothing

liftedR :: MstgRep
liftedR = MstgRep "lifted"

-- | A lifted case binder.
caseB :: String -> Integer -> MstgBinder
caseB name ord = MstgBinder (localIdent name ord) [liftedR] Nothing

-- | A top-level nullary closure named @entry@ over @body@.
topClosure :: String -> MstgExpr -> MstgBind
topClosure name body =
  MstgBind
    (MstgBinder (gV name) [liftedR] Nothing)
    (MClosure "reentrant" "current" [] [] body (Just [liftedR]) Nothing)

-- | The exception-dictionary shape: @case dict of _ { __DEFAULT -> k }@
-- with an 'MAlgAlt' class tycon, wrapped in 'MChargeBytes' exactly as
-- the reported failure path (@.body.charge.alt0@).
dictCase :: MstgIdent -> MstgIdent -> MstgExpr -> MstgExpr
dictCase dict clsTy cont =
  MChargeBytes 1 (MCase (MVar dict) (caseB "sat" 0) (MAlgAlt clsTy) [MstgAlt MDefaultAlt [] cont])

mkModule :: [MstgDataCon] -> [MstgTyCon] -> [MstgBind] -> MstgModule
mkModule cons tys binds =
  MstgModule
    "test"
    "LinkTycon"
    "jvm25"
    "2.2-draft"
    []
    []
    cons
    tys
    []
    [MBindGroup False binds]

-- | Merge, prune to @entry@, and lint. @Right@ carries the pruned
-- module; @Left@ carries the stage that refused.
linkLint :: String -> [MstgModule] -> Either String MstgModule
linkLint entry mms = do
  merged <- mergeMstgModules mms
  pruned <- pruneDeadFromEntry entry merged
  case lintModule pruned of
    Left errs -> Left (unlines (map lintMessage errs))
    Right () -> Right pruned

hasTycon :: MstgIdent -> MstgModule -> Bool
hasTycon tc mm = any (\(MstgTyCon ident _) -> ident == tc) (mstgTyCons mm)

hasCon :: MstgIdent -> MstgModule -> Bool
hasCon con mm = any (\(MstgDataCon ident _ _ _ _) -> ident == con) (mstgDataCons mm)

-- Regression fixtures.
--
-- Class tycon (zero constructors, as emitted for classes) referenced
-- by a reachable 'MAlgAlt' case; enum tycon whose constructors are
-- declared but never referenced, named by a 'MOp' result tycon and a
-- default-only 'MAlgAlt' case; plus one genuinely dead constructor and
-- tycon pair that pruning must still drop.

classTy, enumTy, deadTy :: MstgIdent
classTy = gT "Typeable"
enumTy = gT "Bool"
deadTy = gT "Dead"

trueCon, deadCon :: MstgIdent
trueCon = gD "True"
deadCon = gD "DeadCon"

regressionModule :: MstgModule
regressionModule =
  mkModule
    [ MstgDataCon trueCon enumTy 2 0 (FieldReps [])
    , MstgDataCon deadCon deadTy 1 0 (FieldReps [])
    ]
    [ MstgTyCon classTy []
    , MstgTyCon enumTy [(trueCon, 2)]
    , MstgTyCon deadTy [(deadCon, 1)]
    ]
    [ topClosure "main" (dictCase (gV "dict") classTy tagCase)
    ]
  where
    tagCase =
      MCase
        (MOp (MPrimOp "tagToEnum#") [] [liftedR] (Just enumTy))
        (caseB "b" 1)
        (MAlgAlt enumTy)
        [MstgAlt MDefaultAlt [] (MVar (gV "dict"))]

-- Negative fixture: same shape, but the class tycon row is missing, so
-- the reference is genuinely dangling and must still fail loudly.
missingTyconModule :: MstgModule
missingTyconModule =
  mkModule
    []
    []
    [topClosure "main" (dictCase (gV "dict") classTy (MVar (gV "dict")))]

-- Negative fixture: 'MOp' result tycon with no declaration row.
missingOpTyconModule :: MstgModule
missingOpTyconModule =
  mkModule
    []
    []
    [ topClosure "main" (MOp (MPrimOp "tagToEnum#") [] [liftedR] (Just enumTy))
    ]

main :: IO ()
main = do
  results <- sequence
    [ -- Regression: the exception-dictionary module links lint-clean.
      runCheck "regression-class-tycon-kept" $ case linkLint "main" [regressionModule] of
        Right pruned -> hasTycon classTy pruned
        Left _ -> False
    , runCheck "regression-enum-tycon-kept" $ case linkLint "main" [regressionModule] of
        Right pruned -> hasTycon enumTy pruned
        Left _ -> False
    , -- Positive: dead rows still prune, live rows survive, lint is clean.
      runCheck "positive-dead-rows-pruned" $ case linkLint "main" [regressionModule] of
        Right pruned -> not (hasTycon deadTy pruned) && not (hasCon deadCon pruned)
        Left _ -> False
    , runCheck "positive-dead-con-pruned" $ case linkLint "main" [regressionModule] of
        Right pruned -> not (hasCon trueCon pruned)
        Left _ -> False
    , runCheck "positive-link-lint-clean" $ case linkLint "main" [regressionModule] of
        Right _ -> True
        Left _ -> False
    , -- Negative: dangling tycon references still fail closed loudly.
      runCheck "negative-missing-algalt-tycon-refused" $ case linkLint "main" [missingTyconModule] of
        Left msg -> "unknown tycon" `isInfixOf` msg
        Right _ -> False
    , runCheck "negative-missing-op-tycon-refused" $ case linkLint "main" [missingOpTyconModule] of
        Left msg -> "unknown tycon" `isInfixOf` msg
        Right _ -> False
    ]
  if and results then exitSuccess else exitFailure
