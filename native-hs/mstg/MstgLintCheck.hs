-- SPDX-License-Identifier: Apache-2.0
-- | Behavioural check for the @ghcjvm-local-ccall@ same-module
-- export-import validation in 'MstgLint' (lint260). Three
-- discriminating cases anchor the triad: the regression is the
-- pre-fix serialized replay whose stable-export binder was pruned
-- (the old plain-@ccall@ site carried no explicit edge, so nothing
-- retained the binder), the positive is the exact standard shape,
-- and the negatives are forged or malformed rewrites of it. Plain
-- static foreign imports keep the unchanged label-only rule.
module Main (main) where

import Data.List (isInfixOf)
import MstgAst
import MstgLint (LintError (..), lintErrors)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, moduleName :: String
unitName = "main"
moduleName = "Main"

topId :: String -> String -> String -> MstgIdent
topId u m n = MstgIdent (Just u) (Just m) "v" n Nothing Nothing

locId :: String -> Integer -> MstgIdent
locId n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)

entryId :: MstgIdent
entryId = topId unitName moduleName "entry"

-- The stable identifier @tcFExport@ mints for @fin@ in this module:
-- @$f@ (mkForeignExportOcc) over the z-encoded wrapper name.
stableId :: MstgIdent
stableId = topId unitName moduleName "$fstableZC0ZCmainZCMainZCfin"

otherStableId :: MstgIdent
otherStableId = topId "other" "Other" "$fstableZC0ZCmainZCMainZCfin"

voidId :: MstgIdent
voidId = topId "ghc-internal" "GHC.Internal.Prim" "void#"

intTyId :: MstgIdent
intTyId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Int" Nothing Nothing

a1Id, a2Id, stId :: MstgIdent
a1Id = locId "a1" 0
a2Id = locId "a2" 1
stId = locId "st" 2

lb :: String -> [String] -> Integer -> MstgBinder
lb n rs o = MstgBinder (locId n o) (map MstgRep rs) Nothing

stdArgs :: [MstgBinder]
stdArgs = [lb "a1" ["addr"] 0, lb "a2" ["addr"] 1, lb "st" [] 2]

stdOpArgs :: [MstgArg]
stdOpArgs = [MVarArg stableId, MVarArg a1Id, MVarArg a2Id, MVarArg stId]

localOp :: String -> String -> Bool -> MstgOp
localOp safety label isFn = MForeignStatic "ghcjvm-local-ccall" safety label isFn

stdLocalOp :: MstgOp
stdLocalOp = localOp "safe" "fin" True

-- | A stable-wrapper closure with the given formals and result reps.
fnRhs :: [MstgBinder] -> Maybe [MstgRep] -> MstgRhs
fnRhs args ty = MClosure "reentrant" "dont-care" [] args (MVar entryId) ty Nothing

-- | The real $fstableZC wrapper shape (pinned ffi016 demand fact:
-- arity 2): exactly two physical @lifted@ @Ptr@ formals plus an
-- erased state formal, with known empty physical result reps.
stableFnRhs :: MstgRhs
stableFnRhs = fnRhs [lb "sp1" ["lifted"] 7, lb "sp2" ["lifted"] 8, lb "sst" [] 9] (Just [])

stable2Id :: MstgIdent
stable2Id = topId unitName moduleName "$fstableZC0ZCmainZCMainZCother"

forgedVoidId, primVoidId, forgedUnitVoidId :: MstgIdent
forgedVoidId = topId "ghc-internal" "Fake.Prim" "void#"
primVoidId = topId "base" "GHC.Prim" "void#"
forgedUnitVoidId = topId "evil-unit" "GHC.Internal.Prim" "void#"

-- | Build a module whose entry closure body is the given operator
-- site, optionally defining the stable binder at top level and
-- optionally wrapping the body or adding a second site.
mkMod :: Maybe MstgIdent -> MstgOp -> [MstgArg] -> [String] -> Maybe MstgIdent
      -> [MstgBinder] -> (MstgExpr -> MstgExpr) -> [MstgBind] -> MstgModule
mkMod stableTop op args reps ty entryArgs wrap extraBinds =
  mkModS stableTop stableFnRhs op args reps ty entryArgs wrap extraBinds

mkModS :: Maybe MstgIdent -> MstgRhs -> MstgOp -> [MstgArg] -> [String] -> Maybe MstgIdent
       -> [MstgBinder] -> (MstgExpr -> MstgExpr) -> [MstgBind] -> MstgModule
mkModS stableTop stableRhs op args reps ty entryArgs wrap extraBinds = MstgModule
  { mstgUnit = unitName
  , mstgName = moduleName
  , mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0"
  , mstgHeader = []
  , mstgAdvisory = []
  , mstgDataCons = []
  , mstgTyCons = [MstgTyCon intTyId []]
  , mstgExternals = []
  , mstgItems = [MBindGroup True (entryBind : stableBinds ++ extraBinds)]
  }
  where
    site = MOp op args (map MstgRep reps) ty
    entryBind = MstgBind (MstgBinder entryId [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs (wrap site)
        (Just [MstgRep "lifted"]) Nothing)
    stableBinds = case stableTop of
      Nothing -> []
      Just sid ->
        [ MstgBind (MstgBinder sid [MstgRep "lifted"] (Just False)) stableRhs
        ]

validMod :: MstgModule
validMod = mkMod (Just stableId) stdLocalOp stdOpArgs [] Nothing stdArgs id []

validVoidExtMod :: MstgModule
validVoidExtMod = mkMod (Just stableId) stdLocalOp
  [MVarArg stableId, MVarArg a1Id, MVarArg a2Id, MVarArg voidId]
  [] Nothing stdArgs id []

plainImportMod :: MstgModule
plainImportMod = mkMod (Just stableId)
  (MForeignStatic "ccall" "safe" "fin" True)
  [MVarArg a1Id, MVarArg a2Id, MVarArg stId]
  [] Nothing stdArgs id []

dupMod :: MstgModule
dupMod = mkMod (Just stableId) stdLocalOp stdOpArgs [] Nothing stdArgs id
  [siteBind "again" stableId "fin"]

-- | A second top-level site binder reusing a label\/wrapper pair.
siteBind :: String -> MstgIdent -> String -> MstgBind
siteBind n sid label = MstgBind (MstgBinder (topId unitName moduleName n) [MstgRep "lifted"] (Just False))
  (MClosure "reentrant" "dont-care" [] stdArgs
    (MOp (localOp "safe" label True) [MVarArg sid, MVarArg a1Id, MVarArg a2Id, MVarArg stId] [] Nothing)
    (Just [MstgRep "lifted"]) Nothing)

stable2Bind :: MstgBind
stable2Bind = MstgBind (MstgBinder stable2Id [MstgRep "lifted"] (Just False)) stableFnRhs

conflictLabelMod :: MstgModule
conflictLabelMod = mkMod (Just stableId) stdLocalOp stdOpArgs [] Nothing stdArgs id
  [stable2Bind, siteBind "again" stable2Id "fin"]

conflictStableMod :: MstgModule
conflictStableMod = mkMod (Just stableId) stdLocalOp stdOpArgs [] Nothing stdArgs id
  [siteBind "again" stableId "finAlias"]

-- | The enclosing @a1@ binder carries @lifted@ reps while an earlier,
-- unrelated scope declares the same identity with @addr@ reps: the
-- site must resolve its own enclosing binder only and refuse.
collisionMod :: MstgModule
collisionMod = MstgModule
  { mstgUnit = unitName
  , mstgName = moduleName
  , mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0"
  , mstgHeader = []
  , mstgAdvisory = []
  , mstgDataCons = []
  , mstgTyCons = [MstgTyCon intTyId []]
  , mstgExternals = []
  , mstgItems = [MBindGroup True [earlyBind, entryBind2, stableBind2]]
  }
  where
    earlyBind = MstgBind (MstgBinder (topId unitName moduleName "early") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] [lb "a1" ["addr"] 0] (MVar entryId) (Just [MstgRep "lifted"]) Nothing)
    entryBind2 = MstgBind (MstgBinder entryId [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" []
        [lb "a1" ["lifted"] 0, lb "a2" ["addr"] 1, lb "st" [] 2]
        (MOp stdLocalOp stdOpArgs [] Nothing) (Just [MstgRep "lifted"]) Nothing)
    stableBind2 = MstgBind (MstgBinder stableId [MstgRep "lifted"] (Just False)) stableFnRhs

shadowMod :: MstgModule
shadowMod = mkMod (Just stableId) stdLocalOp stdOpArgs [] Nothing stdArgs wrap []
  where
    wrap body = MLet False
      [MstgBind (MstgBinder stableId [MstgRep "lifted"] Nothing)
        (MThunk (MVar entryId))]
      body

failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure

expectOk :: String -> MstgModule -> IO ()
expectOk label m = case lintErrors m of
  [] -> putStrLn ("ok " ++ label)
  errs -> failCheck (label ++ " refused: " ++ show errs)

expectRefuse :: String -> String -> MstgModule -> IO ()
expectRefuse label needle m
  | any (\err -> needle `isInfixOf` (lintScope err ++ ": " ++ lintMessage err)) (lintErrors m) =
      putStrLn ("ok " ++ label)
  | otherwise = failCheck (label ++ " accepted or wrong refusal: " ++ show (lintErrors m))

main :: IO ()
main = do
  -- Positive (+): exact standard shape, local and external void state.
  expectOk "valid-local-ccall" validMod
  expectOk "valid-void-external" validVoidExtMod
  -- Plain static import foreign rules unchanged.
  expectOk "plain-ccall-unchanged" plainImportMod
  expectRefuse "plain-ccall-empty-label" "static foreign needs label"
    (mkMod (Just stableId) (MForeignStatic "ccall" "safe" "" True)
      [MVarArg a1Id, MVarArg a2Id, MVarArg stId] [] Nothing stdArgs id [])
  -- Regression: pre-fix replay lost the stable binder to pruning;
  -- the rewrapped new-convention site without its top-level binder
  -- (and the original three-argument payload with no explicit edge)
  -- must fail closed.
  expectRefuse "regression-pruned-stable" "stable export binder is not defined"
    (mkMod Nothing stdLocalOp stdOpArgs [] Nothing stdArgs id [])
  expectRefuse "regression-old-payload" "needs stable, two addr and void state"
    (mkMod (Just stableId) stdLocalOp [MVarArg a1Id, MVarArg a2Id, MVarArg stId]
      [] Nothing stdArgs id [])
  -- Negative (-): forged and malformed rewrites of the valid shape.
  expectRefuse "forged-other-module" "top-level binder of this module"
    (mkMod (Just stableId) stdLocalOp
      [MVarArg otherStableId, MVarArg a1Id, MVarArg a2Id, MVarArg stId]
      [] Nothing stdArgs id [])
  expectRefuse "forged-name-shape" "lacks the $fstableZC wrapper prefix"
    (mkMod (Just (topId unitName moduleName "$fother")) stdLocalOp
      [MVarArg (topId unitName moduleName "$fother"), MVarArg a1Id, MVarArg a2Id, MVarArg stId]
      [] Nothing stdArgs id [])
  expectRefuse "forged-unsafe" "local ccall export import requires safe"
    (mkMod (Just stableId) (localOp "unsafe" "fin" True) stdOpArgs [] Nothing stdArgs id [])
  expectRefuse "forged-nonfunction" "requires a function"
    (mkMod (Just stableId) (localOp "safe" "fin" False) stdOpArgs [] Nothing stdArgs id [])
  expectRefuse "forged-physical-reps" "physical reps must be empty"
    (mkMod (Just stableId) stdLocalOp stdOpArgs ["lifted"] Nothing stdArgs id [])
  expectRefuse "forged-result-tycon" "needs no result tycon"
    (mkMod (Just stableId) stdLocalOp stdOpArgs [] (Just intTyId) stdArgs id [])
  expectRefuse "forged-literal-addr" "addr argument must be a variable"
    (mkMod (Just stableId) stdLocalOp
      [MVarArg stableId, MLitArg NullAddrLit, MVarArg a2Id, MVarArg stId]
      [] Nothing stdArgs id [])
  expectRefuse "forged-lifted-addr" "addr argument must carry addr reps"
    (mkMod (Just stableId) stdLocalOp stdOpArgs [] Nothing
      [lb "a1" ["lifted"] 0, lb "a2" ["addr"] 1, lb "st" [] 2] id [])
  expectRefuse "forged-nonvoid-state" "state argument must be void"
    (mkMod (Just stableId) stdLocalOp stdOpArgs [] Nothing
      [lb "a1" ["addr"] 0, lb "a2" ["addr"] 1, lb "st" ["int"] 2] id [])
  -- Positive (+): a C alias label is opaque (never derived from the
  -- wrapper suffix), an erased @[void]@ state formal is allowed on
  -- the wrapper, unknown (@Nothing@) result reps are not guessed,
  -- and repeating the identical (label, wrapper) pair is legal.
  expectOk "valid-c-alias-label"
    (mkMod (Just stableId) (localOp "safe" "fin_c_alias" True) stdOpArgs [] Nothing stdArgs id [])
  expectOk "valid-stable-void-formal"
    (mkModS (Just stableId) (fnRhs [lb "sp1" ["lifted"] 7, lb "sp2" ["lifted"] 8, lb "sst" ["void"] 9] (Just []))
      stdLocalOp stdOpArgs [] Nothing stdArgs id [])
  expectOk "valid-stable-result-unknown"
    (mkModS (Just stableId) (fnRhs [lb "sp1" ["lifted"] 7, lb "sp2" ["lifted"] 8] Nothing)
      stdLocalOp stdOpArgs [] Nothing stdArgs id [])
  -- Negative (-): the legacy base/GHC.Prim void# spelling and a
  -- forged-unit void# are not the exact pinned token the lowerer
  -- admits, and a void#-named local must not fall back as lexical.
  expectRefuse "forged-void-legacy" "state argument must be void"
    (mkMod (Just stableId) stdLocalOp [MVarArg stableId, MVarArg a1Id, MVarArg a2Id, MVarArg primVoidId]
      [] Nothing stdArgs id [])
  expectRefuse "forged-void-unit" "state argument must be void"
    (mkMod (Just stableId) stdLocalOp [MVarArg stableId, MVarArg a1Id, MVarArg a2Id, MVarArg forgedUnitVoidId]
      [] Nothing stdArgs id [])
  expectRefuse "forged-void-lexical" "state argument must be void"
    (mkMod (Just stableId) stdLocalOp [MVarArg stableId, MVarArg a1Id, MVarArg a2Id, MVarArg (locId "void#" 5)]
      [] Nothing [lb "a1" ["addr"] 0, lb "a2" ["addr"] 1, lb "void#" [] 5] id [])
  expectOk "legal-repeat-use" dupMod
  -- Negative (-): conflicting label\/wrapper mappings, a stable name
  -- bound to a constructor or thunk instead of a function, a void#
  -- from a forged module, and an addr resolution that would need an
  -- unrelated scope's binder all refuse.
  expectRefuse "conflicting-label" "conflicting local ccall export label mapping" conflictLabelMod
  expectRefuse "conflicting-stable" "conflicting local ccall stable export mapping" conflictStableMod
  expectRefuse "forged-stable-constructor" "not a top-level function"
    (mkModS (Just stableId) (MConRhs "reentrant" stableId [] Nothing) stdLocalOp stdOpArgs [] Nothing stdArgs id [])
  expectRefuse "forged-stable-thunk" "not a top-level function"
    (mkModS (Just stableId) (MThunk (MVar entryId)) stdLocalOp stdOpArgs [] Nothing stdArgs id [])
  -- Regression: the one-argument wrapper shape the old check
  -- fixture itself blessed must refuse, as must an addr formal, a
  -- third physical formal, a known non-unit result, and the bare
  -- $fstableZC prefix with no suffix.
  expectRefuse "regression-one-arg-stable" "exactly two lifted parameters"
    (mkModS (Just stableId) (fnRhs [lb "sp" ["lifted"] 7] (Just [])) stdLocalOp stdOpArgs [] Nothing stdArgs id [])
  expectRefuse "forged-stable-addr-arg" "exactly two lifted parameters"
    (mkModS (Just stableId) (fnRhs [lb "sp1" ["lifted"] 7, lb "sp2" ["addr"] 8, lb "sst" [] 9] (Just []))
      stdLocalOp stdOpArgs [] Nothing stdArgs id [])
  expectRefuse "forged-stable-three-physical" "exactly two lifted parameters"
    (mkModS (Just stableId) (fnRhs [lb "sp1" ["lifted"] 7, lb "sp2" ["lifted"] 8, lb "sp3" ["lifted"] 9] (Just []))
      stdLocalOp stdOpArgs [] Nothing stdArgs id [])
  expectRefuse "forged-stable-result" "result reps must be empty or unit-shaped"
    (mkModS (Just stableId) (fnRhs [lb "sp1" ["lifted"] 7, lb "sp2" ["lifted"] 8] (Just [MstgRep "int"]))
      stdLocalOp stdOpArgs [] Nothing stdArgs id [])
  expectRefuse "forged-stable-bare-prefix" "lacks the $fstableZC wrapper prefix"
    (mkMod (Just (topId unitName moduleName "$fstableZC")) stdLocalOp
      [MVarArg (topId unitName moduleName "$fstableZC"), MVarArg a1Id, MVarArg a2Id, MVarArg stId]
      [] Nothing stdArgs id [])
  expectRefuse "forged-void-module" "state argument must be void"
    (mkMod (Just stableId) stdLocalOp [MVarArg stableId, MVarArg a1Id, MVarArg a2Id, MVarArg forgedVoidId]
      [] Nothing stdArgs id [])
  expectRefuse "rep-collision-scope" "addr argument must carry addr reps" collisionMod
  expectRefuse "shadowed-stable" "shadowed by nested binder" shadowMod
  putStrLn "ok MstgLintCheck local-ccall triad"
