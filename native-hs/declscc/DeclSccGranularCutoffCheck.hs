-- SPDX-License-Identifier: Apache-2.0
-- | Acceptance check for fine-grained declaration-SCC incremental ABI
-- hashing with cutoff propagation across multi-module real GHC
-- 9.14-parsed units.
--
-- Coverage (INV-QUAL-007 triad in one suite):
--
-- * regression: a body-only edit of one leaf declaration used to
--   recompile every transitive dependent under coarse content-keyed
--   invalidation; the granular cutoff recompiles exactly the edited
--   SCC and keeps @main@ and the mutual SCC cached (strict-subset
--   differential against the coarse cone);
-- * positive (+): real GHC 9.14-parsed multi-module units (cyclic
--   @Even \<-\> Odd@ plus a @MainE@ dependent); signature edits and
--   export-list edits invalidate exactly their minimal transitive
--   cones and agree with the coarse cone; no-change plans recompile
--   nothing; file-split and declaration-order variants keep every
--   per-declaration ABI record and every SCC label identical; MSTG
--   lowering of the GHC-parsed unit succeeds;
-- * negative (-): a dangling cyclic import (missing cycle member),
--   malformed AST outside the surface subset (@do@-notation, record
--   syntax, top-level pattern bindings), and ABI-hash tampering
--   (flipped hex, truncated digest, tampered store key\/layer) all
--   fail closed loudly, never addressing or linking suspect bytes.
--
-- See Note [Granular Decl-SCC Cutoff] in 'DeclSccGranularCutoff'.
--
-- Run with the pinned GHC 9.14 (never on the local laptop), e.g.:
--
-- > PINNED_GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
-- > timeout -k 10 280 "$PINNED_GHC" --make -O1 -Wall -Werror -threaded -rtsopts \
-- >   -hide-all-packages -package base -package bytestring -package containers \
-- >   -package ghc -package ghc-boot \
-- >   -inative-hs/declscc -inative-hs/mstg -inative-hs/jstg \
-- >   -main-is Main native-hs/declscc/DeclSccGranularCutoffCheck.hs \
-- >   -outputdir "$BUILD_ROOT/native-cli/declscc-granular-obj" \
-- >   -o "$BUILD_ROOT/native-cli/bin/declscc-granular-cutoff-check"
-- > PINNED_LIBDIR="$("$PINNED_GHC" --print-libdir)"
-- > timeout -k 5 120 "$BUILD_ROOT/native-cli/bin/declscc-granular-cutoff-check" \
-- >   --ghc-libdir "$PINNED_LIBDIR" +RTS -N2 -M2048m -RTS
module Main (main) where

import Control.Exception (SomeException, try)
import Data.Either (isLeft)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.ByteString as B
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import qualified AbiReusePlanner as Planner
import qualified ArtifactAbi as ABI
import SurfaceSyntax (Decl (..), Module (..))
import GhcParserExtractor
  ( DeclAbiClass (..)
  , GhcParseError (..)
  , declAbiClassOf
  , moduleExportNames
  , parseHsUnitGhc
  , renderGhcParseError
  )
import UnitSymbolResolver
import DeclSccGraph
import DeclSccGranularCutoff
import DeclSccAbiCasStore
import DeclSccToMstg

-- ------------------------------------------------------------ harness

type Counter = IORef (Int, Int)

check :: Counter -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\(p, f) -> if ok then (p + 1, f) else (p, f + 1))
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)

checkEq :: (Eq a, Show a) => Counter -> String -> a -> a -> IO ()
checkEq ref name want got = do
  check ref name (want == got)
  if want == got
    then return ()
    else hPutStrLn stderr ("  want: " ++ show want ++ "\n  got:  " ++ show got)

-- | Parse one unit with the REAL GHC parser; records a check.
mustParseGhc :: Counter -> Maybe FilePath -> String -> [(String, String)] -> IO (Maybe [Module])
mustParseGhc ref mLib name files = do
  r <- try (parseHsUnitGhc mLib files) :: IO (Either SomeException (Either GhcParseError [Module]))
  case r of
    Left ex -> do
      check ref ("ghc-parse " ++ name) False
      hPutStrLn stderr ("  threw: " ++ show ex)
      return Nothing
    Right (Left err) -> do
      check ref ("ghc-parse " ++ name) False
      hPutStrLn stderr ("  " ++ renderGhcParseError err)
      return Nothing
    Right (Right mods) -> do
      check ref ("ghc-parse " ++ name) True
      return (Just mods)

-- | Expect a GHC-parse failure whose message satisfies the predicate.
mustFailGhc :: Counter -> Maybe FilePath -> String -> [(String, String)] -> (String -> Bool) -> IO ()
mustFailGhc ref mLib name files p = do
  r <- try (parseHsUnitGhc mLib files) :: IO (Either SomeException (Either GhcParseError [Module]))
  case r of
    Left ex -> do
      check ref name False
      hPutStrLn stderr ("  threw: " ++ show ex)
    Right (Left err) ->
      if p (gpeMsg err)
        then check ref name True
        else do
          check ref name False
          hPutStrLn stderr ("  wrong error: " ++ renderGhcParseError err)
    Right (Right mods) -> do
      check ref name False
      hPutStrLn stderr ("  unexpectedly parsed: " ++ show (map modName mods))

-- | Resolve a parsed unit; records a check.
mustResolve :: Counter -> String -> [Module] -> IO (Maybe ResolvedUnit)
mustResolve ref name mods = case resolveUnit mods of
  Left errs -> do
    check ref name False
    mapM_ (\e -> hPutStrLn stderr ("  " ++ reMod e ++ ": " ++ reMsg e)) errs
    return Nothing
  Right ru -> do
    check ref name True
    return (Just ru)

-- ------------------------------------------------------------ fixtures

fixtureEven :: String
fixtureEven = unlines
  [ "{-# LANGUAGE GHC2021 #-}"
  , "module Even (evenN, isZero, Parity(PEven, POdd)) where"
  , ""
  , "import Odd (oddN)"
  , ""
  , "data Parity = PEven | POdd"
  , ""
  , "evenN :: Int -> Bool"
  , "evenN 0 = True"
  , "evenN n = if isZero n then True else oddN (n - 1)"
  , ""
  , "isZero :: Int -> Bool"
  , "isZero 0 = True"
  , "isZero _ = False"
  ]

fixtureOdd :: String
fixtureOdd = unlines
  [ "{-# LANGUAGE GHC2021 #-}"
  , "module Odd (oddN) where"
  , ""
  , "import Even (evenN)"
  , ""
  , "oddN :: Int -> Bool"
  , "oddN 0 = False"
  , "oddN n = evenN (n - 1)"
  ]

fixtureMain :: String
fixtureMain = unlines
  [ "{-# LANGUAGE GHC2021 #-}"
  , "module MainE (main) where"
  , ""
  , "import Odd (oddN)"
  , ""
  , "main :: Int"
  , "main = if oddN 11 then 1 else 0"
  ]

-- | Body-only edit: only the @isZero@ fallback changes.
fixtureEvenLeaf :: String
fixtureEvenLeaf = unlines
  [ "{-# LANGUAGE GHC2021 #-}"
  , "module Even (evenN, isZero, Parity(PEven, POdd)) where"
  , ""
  , "import Odd (oddN)"
  , ""
  , "data Parity = PEven | POdd"
  , ""
  , "evenN :: Int -> Bool"
  , "evenN 0 = True"
  , "evenN n = if isZero n then True else oddN (n - 1)"
  , ""
  , "isZero :: Int -> Bool"
  , "isZero 0 = True"
  , "isZero _ = True"
  ]

-- | Signature edit: the @isZero@ interface changes, body identical.
fixtureEvenSig :: String
fixtureEvenSig = unlines
  [ "{-# LANGUAGE GHC2021 #-}"
  , "module Even (evenN, isZero, Parity(PEven, POdd)) where"
  , ""
  , "import Odd (oddN)"
  , ""
  , "data Parity = PEven | POdd"
  , ""
  , "evenN :: Int -> Bool"
  , "evenN 0 = True"
  , "evenN n = if isZero n then True else oddN (n - 1)"
  , ""
  , "isZero :: Int -> Int"
  , "isZero 0 = True"
  , "isZero _ = False"
  ]

-- | Export edit: @isZero@ leaves the export list, decls identical.
fixtureEvenNoExport :: String
fixtureEvenNoExport = unlines
  [ "{-# LANGUAGE GHC2021 #-}"
  , "module Even (evenN, Parity(PEven, POdd)) where"
  , ""
  , "import Odd (oddN)"
  , ""
  , "data Parity = PEven | POdd"
  , ""
  , "evenN :: Int -> Bool"
  , "evenN 0 = True"
  , "evenN n = if isZero n then True else oddN (n - 1)"
  , ""
  , "isZero :: Int -> Bool"
  , "isZero 0 = True"
  , "isZero _ = False"
  ]

-- | Declaration-order variant: @isZero@ binds before @evenN@.
fixtureEvenReordered :: String
fixtureEvenReordered = unlines
  [ "{-# LANGUAGE GHC2021 #-}"
  , "module Even (evenN, isZero, Parity(PEven, POdd)) where"
  , ""
  , "import Odd (oddN)"
  , ""
  , "data Parity = PEven | POdd"
  , ""
  , "isZero :: Int -> Bool"
  , "isZero 0 = True"
  , "isZero _ = False"
  , ""
  , "evenN :: Int -> Bool"
  , "evenN 0 = True"
  , "evenN n = if isZero n then True else oddN (n - 1)"
  ]

-- | File-split variant: the whole unit dissolved into one module.
fixtureMerged :: String
fixtureMerged = unlines
  [ "{-# LANGUAGE GHC2021 #-}"
  , "module All (evenN, isZero, oddN, main, Parity(PEven, POdd)) where"
  , ""
  , "data Parity = PEven | POdd"
  , ""
  , "evenN :: Int -> Bool"
  , "evenN 0 = True"
  , "evenN n = if isZero n then True else oddN (n - 1)"
  , ""
  , "oddN :: Int -> Bool"
  , "oddN 0 = False"
  , "oddN n = evenN (n - 1)"
  , ""
  , "isZero :: Int -> Bool"
  , "isZero 0 = True"
  , "isZero _ = False"
  , ""
  , "main :: Int"
  , "main = if oddN 11 then 1 else 0"
  ]

-- | Dangling cyclic import: @A@ imports @B@ but @B@ is absent, so the
-- cycle can never close and resolution must fail loudly.
fixtureDanglingA :: String
fixtureDanglingA = unlines
  [ "module A (f) where"
  , ""
  , "import B (g)"
  , ""
  , "f :: Int -> Int"
  , "f x = g x"
  ]

fixtureNegDo :: String
fixtureNegDo = unlines
  [ "module NegDo (f) where"
  , ""
  , "f :: Int -> Int"
  , "f x = do"
  , "  y <- x"
  , "  y"
  ]

fixtureNegRec :: String
fixtureNegRec = unlines
  [ "module NegRec (R(..)) where"
  , ""
  , "data R = R { x :: Int }"
  ]

fixtureNegPat :: String
fixtureNegPat = unlines
  [ "module NegPat (a, b) where"
  , ""
  , "(a, b) = (1, 2)"
  ]

-- ------------------------------------------------------------ helpers

-- | 'H_sem' per full-graph value SCC, keyed by deterministic label.
hsemMapOf :: ResolvedUnit -> Map String String
hsemMapOf ru =
  Map.fromList [(declSccLabelOf scc, sccHsem ru scc) | scc <- sccsOf (valueGraphFull ru)]

-- | Labels whose 'H_sem' differs between two snapshots.
changedKeys :: Map String String -> Map String String -> [String]
changedKeys m1 m2 =
  sort [k | k <- Map.keys m1, Map.lookup k m2 /= Just (m1 Map.! k)]

-- | Occurrence-projected ABI records (module names erased).
occAbiOf :: ResolvedUnit -> Map String DeclAbiRecord
occAbiOf ru = Map.mapKeys qnameOcc (unitDeclAbi ru)

-- | Members SCC holding an occurrence, if any.
sccHolding :: [[QName]] -> String -> Maybe [QName]
sccHolding sccs occ =
  case [scc | scc <- sccs, occ `elem` map qnameOcc scc] of
    (scc : _) -> Just scc
    [] -> Nothing

-- | Flip one hex digit (total: every input maps to a different digit).
flipHex :: Char -> Char
flipHex c = if c == '0' then '1' else '0'

-- | Test target identity and ABI stamp (mirrors the multitarget suite).
sampleTarget :: ABI.TargetProfileId
sampleTarget = ABI.TargetProfileId
  { ABI.tpGhcSource = "ghc-9.14"
  , ABI.tpBackend = ABI.TargetJvm25
  , ABI.tpBits = ABI.Bits64
  , ABI.tpPurity = ABI.ProfilePure
  }

sampleAbi :: ABI.ArtifactABI
sampleAbi = ABI.ArtifactABI
  { ABI.abiTarget = sampleTarget
  , ABI.abiWireSchemaHash = ABI.wireSchemaHash "declscc-mstg-3.0"
  , ABI.abiCallingAndClosureHash = ABI.callingClosureHash ["closure:layout=v1"]
  , ABI.abiRtsAndPrimopHash = ABI.rtsPrimopHash ["rts=declscc-0.1"]
  , ABI.abiExportedInterfaceHash = ABI.exportedInterfaceHash ["export:declscc:boot"]
  , ABI.abiBackendEpoch = ABI.epochZero
  }

-- ------------------------------------------------------------ groups

testParseResolve :: Counter -> Maybe FilePath -> IO (Maybe ([Module], ResolvedUnit))
testParseResolve ref mLib = do
  mbase <- mustParseGhc ref mLib "granular-base"
    [("Even.hs", fixtureEven), ("Odd.hs", fixtureOdd), ("MainE.hs", fixtureMain)]
  case mbase of
    Nothing -> return Nothing
    Just mods -> do
      checkEq ref "base module names" ["Even", "Odd", "MainE"] (map modName mods)
      mru <- mustResolve ref "base resolves" mods
      case mru of
        Nothing -> return Nothing
        Just ru -> do
          let full = sccsOf (valueGraphFull ru)
          checkEq ref "base value SCC count" 3 (length full)
          case sccHolding full "evenN" of
            Just scc -> checkEq ref "mutual SCC" ["evenN", "oddN"] (sort (map qnameOcc scc))
            Nothing -> check ref "mutual SCC" False
          case sccHolding full "isZero" of
            Just scc -> checkEq ref "leaf SCC" ["isZero"] (map qnameOcc scc)
            Nothing -> check ref "leaf SCC" False
          case sccHolding full "main" of
            Just scc -> checkEq ref "main SCC" ["main"] (map qnameOcc scc)
            Nothing -> check ref "main SCC" False
          -- Interface-vs-body classification of real GHC-parsed decls.
          let evenDecls = concatMap modDecls [m | m <- mods, modName m == "Even"]
              classes = [(declOccText d, declAbiClassOf d) | d <- evenDecls]
          check ref "DSig classifies interface"
            (("evenN", AbiInterface) `elem` classes)
          check ref "DVal classifies body"
            (("evenN", AbiBody) `elem` classes)
          check ref "DData classifies interface"
            (("Parity", AbiInterface) `elem` classes)
          checkEq ref "Even export names"
            ["evenN", "isZero", "Parity", "PEven", "POdd"]
            (concatMap moduleExportNames [m | m <- mods, modName m == "Even"])
          return (Just (mods, ru))
  where
    declOccText d = case d of
      DData n _ _ -> n
      DNewtype n _ _ -> n
      DTypeSyn n _ _ -> n
      DClass n _ _ -> n
      DInst _ _ _ -> "<inst>"
      DSig n _ -> n
      DVal n _ -> n
      DSplice n -> n

testSplitAbi :: Counter -> Maybe FilePath -> ([Module], ResolvedUnit) -> IO (Maybe (ResolvedUnit, ResolvedUnit, ResolvedUnit, [Module], [Module]))
testSplitAbi ref mLib (baseMods, r0) = do
  mleaf <- mustParseGhc ref mLib "granular-leaf"
    [("Even.hs", fixtureEvenLeaf), ("Odd.hs", fixtureOdd), ("MainE.hs", fixtureMain)]
  msig <- mustParseGhc ref mLib "granular-sig"
    [("Even.hs", fixtureEvenSig), ("Odd.hs", fixtureOdd), ("MainE.hs", fixtureMain)]
  mnoexp <- mustParseGhc ref mLib "granular-noexport"
    [("Even.hs", fixtureEvenNoExport), ("Odd.hs", fixtureOdd), ("MainE.hs", fixtureMain)]
  mmerged <- mustParseGhc ref mLib "granular-merged" [("All.hs", fixtureMerged)]
  mreo <- mustParseGhc ref mLib "granular-reordered"
    [("Even.hs", fixtureEvenReordered), ("Odd.hs", fixtureOdd), ("MainE.hs", fixtureMain)]
  case (mleaf, msig, mnoexp, mmerged, mreo) of
    (Just leafMods, Just sigMods, Just noexpMods, Just mergedMods, Just reoMods) -> do
      mleafRu <- mustResolve ref "leaf variant resolves" leafMods
      msigRu <- mustResolve ref "sig variant resolves" sigMods
      mnoexpRu <- mustResolve ref "export variant resolves" noexpMods
      mmergedRu <- mustResolve ref "merged variant resolves" mergedMods
      mreoRu <- mustResolve ref "reordered variant resolves" reoMods
      case (mleafRu, msigRu, mnoexpRu, mmergedRu, mreoRu) of
        (Just r1, Just r2, Just r3, Just rm, Just rr) -> do
          let a0 = unitDeclAbi r0
              a1 = unitDeclAbi r1
              a2 = unitDeclAbi r2
          -- Every record is well-formed with 64-hex digests.
          check ref "all base records verify"
            (all (== Right ()) (map verifyGranularRecord (Map.elems a0)))
          check ref "all leaf records verify"
            (all (== Right ()) (map verifyGranularRecord (Map.elems a1)))
          -- Edit classification at declaration granularity.
          checkEq ref "leaf body edit classifies EditBodyOnly"
            EditBodyOnly
            (classifyDeclEdit (Map.lookup ("Even", "isZero") a0) (Map.lookup ("Even", "isZero") a1))
          checkEq ref "leaf sig edit classifies EditInterface"
            EditInterface
            (classifyDeclEdit (Map.lookup ("Even", "isZero") a0) (Map.lookup ("Even", "isZero") a2))
          checkEq ref "untouched decl classifies EditUnchanged"
            EditUnchanged
            (classifyDeclEdit (Map.lookup ("Odd", "oddN") a0) (Map.lookup ("Odd", "oddN") a1))
          checkEq ref "absent old record classifies EditAdded"
            EditAdded
            (classifyDeclEdit Nothing (Map.lookup ("Odd", "oddN") a0))
          checkEq ref "absent new record classifies EditRemoved"
            EditRemoved
            (classifyDeclEdit (Map.lookup ("Odd", "oddN") a0) Nothing)
          -- File-split and declaration-order invariance.
          checkEq ref "occurrence ABI file-split-invariant"
            (occAbiOf r0) (occAbiOf rm)
          checkEq ref "occurrence ABI reorder-invariant"
            a0 (unitDeclAbi rr)
          checkEq ref "SCC call graph file-split-invariant"
            (sccCallGraph (valueGraphFull r0)) (sccCallGraph (valueGraphFull rm))
          return (Just (r1, r2, r3, baseMods, noexpMods))
        _ -> return Nothing
    _ -> return Nothing

testCutoffPlans :: Counter -> ([Module], ResolvedUnit) -> (ResolvedUnit, ResolvedUnit, ResolvedUnit, [Module], [Module]) -> IO ()
testCutoffPlans ref (baseMods, r0) (r1, r2, _r3, _baseMods, noexpMods) = do
  let graph = valueGraphFull r0
      labelGraph = Planner.DependencyGraph (sccCallGraph graph)
      a0 = unitDeclAbi r0
      h0 = hsemMapOf r0
  -- Body-only leaf edit: exactly the edited SCC recompiles.
  let planLeaf = planGranularCutoff graph a0 (unitDeclAbi r1)
      h1 = hsemMapOf r1
  checkEq ref "leaf content change touches exactly isZero"
    ["isZero"] (changedKeys h0 h1)
  checkEq ref "leaf cutoff recompiles exactly isZero"
    (Set.singleton "isZero") (granularRecompileSet planLeaf)
  check ref "leaf cutoff keeps main cached"
    (Set.member "main" (granularReuseSet planLeaf))
  check ref "leaf cutoff keeps mutual SCC cached"
    (Set.member "evenN+oddN" (granularReuseSet planLeaf))
  -- REGRESSION: coarse content-keyed invalidation recompiled the
  -- dependent; the granular cutoff is a strict subset of it.
  let coarseLeaf = downstreamCone labelGraph (Set.fromList (changedKeys h0 h1))
  checkEq ref "regression: coarse leaf cone recompiles dependents too"
    (Set.fromList ["isZero", "evenN+oddN", "main"]) coarseLeaf
  check ref "regression: granular cutoff is a strict subset of coarse"
    (Set.isProperSubsetOf (granularRecompileSet planLeaf) coarseLeaf)
  -- Signature edit: exact minimal transitive cone, agreeing with coarse.
  let planSig = planGranularCutoff graph a0 (unitDeclAbi r2)
      h2 = hsemMapOf r2
  checkEq ref "sig content change touches exactly isZero"
    ["isZero"] (changedKeys h0 h2)
  checkEq ref "sig edit invalidates exactly its minimal cone"
    (Set.fromList ["isZero", "evenN+oddN", "main"]) (granularRecompileSet planSig)
  check ref "sig edit recompiles the edited SCC itself"
    (Set.member "isZero" (granularRecompileSet planSig))
  let coarseSig = downstreamCone labelGraph (Set.fromList (changedKeys h0 h2))
  checkEq ref "cutoff/cascade agree on interface edits"
    coarseSig (granularRecompileSet planSig)
  -- Export edit: removal seeds the owner cone, nothing else.
  checkEq ref "export removal seeds exactly isZero"
    (Set.singleton "isZero") (exportRemovedSeeds baseMods noexpMods (sccMembersByKey graph))
  let planExp = planGranularCutoffExports graph a0 a0 baseMods noexpMods
  checkEq ref "export edit invalidates exactly owner cone"
    (Set.fromList ["isZero", "evenN+oddN", "main"]) (granularRecompileSet planExp)
  -- No-change plan recompiles nothing.
  let planSame = planGranularCutoff graph a0 a0
  checkEq ref "no-change plan recompiles nothing"
    Set.empty (granularRecompileSet planSame)
  checkEq ref "no-change plan reuses everything"
    (Map.keysSet (sccCallGraph graph)) (granularReuseSet planSame)

testNegatives :: Counter -> Maybe FilePath -> IO ()
testNegatives ref mLib = do
  -- Dangling cyclic import: the cycle can never close.
  mdang <- mustParseGhc ref mLib "dangling-cycle" [("A.hs", fixtureDanglingA)]
  case mdang of
    Nothing -> return ()
    Just mods -> case resolveUnit mods of
      Left _ -> check ref "negative dangling cyclic import refused" True
      Right _ -> check ref "negative dangling cyclic import refused" False
  -- Malformed AST outside the surface subset.
  mustFailGhc ref mLib "negative do-notation" [("NegDo.hs", fixtureNegDo)]
    ("do-notation" `isInfixOf`)
  mustFailGhc ref mLib "negative record syntax" [("NegRec.hs", fixtureNegRec)]
    ("record syntax" `isInfixOf`)
  mustFailGhc ref mLib "negative pattern binding" [("NegPat.hs", fixtureNegPat)]
    ("pattern bindings" `isInfixOf`)

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  args <- getArgs
  let mLib = case args of
        ("--ghc-libdir" : d : _) -> Just d
        (a : _)
          | "--ghc-libdir=" `isPrefixOf` a ->
              Just (drop (length "--ghc-libdir=") a)
        _ -> Nothing
  ref <- newIORef (0, 0)
  mbase <- testParseResolve ref mLib
  case mbase of
    Nothing -> return ()
    Just base@(baseMods, r0) -> do
      mvar <- testSplitAbi ref mLib base
      case mvar of
        Nothing -> return ()
        Just vars -> testCutoffPlans ref base vars
      testStoreTamperBase ref baseMods r0
  testNegatives ref mLib
  (p, f) <- readIORef ref
  putStrLn ("passed " ++ show p ++ "/" ++ show (p + f) ++ " checks")
  putStrLn ("DeclSccGranularCutoffCheck: " ++ show p ++ " checks green, " ++ show f ++ " failed")
  if f == 0 then exitSuccess else exitFailure

-- | Store leg over explicitly supplied base modules (resolution
-- products do not retain their inputs).
testStoreTamperBase :: Counter -> [Module] -> ResolvedUnit -> IO ()
testStoreTamperBase ref baseMods r0 = case compileModules baseMods of
  Left msg -> do
    check ref "GHC-unit MSTG lowering" False
    hPutStrLn stderr ("  " ++ msg)
  Right unit -> do
    check ref "GHC-unit MSTG lowering" True
    checkEq ref "lowered SCC keys"
      ["scc:evenN+oddN", "scc:isZero", "scc:main"]
      (sort (map swKey (duSccWork unit)))
    let entries = [insertFreshEntry w sampleTarget sampleAbi Map.empty | w <- duSccWork unit]
    check ref "fresh entries verify"
      (all (== Right ()) (map verifyEntryDigest entries))
    case entries of
      [] -> check ref "entries non-empty" False
      (e : _) -> do
        check ref "entries non-empty" True
        let tampered = e { sceKey = (sceKey e) { skHsem = flipFirst (skHsem (sceKey e)) } }
        case verifyEntryDigest tampered of
          Left msg -> check ref "flipped H_sem refused" ("digest mismatch" `isInfixOf` msg)
          Right _ -> check ref "flipped H_sem refused" False
        let tamperedAbi = e { sceKey = (sceKey e)
              { skAbi = (skAbi (sceKey e)) { ABI.abiExportedInterfaceHash = B.pack [9, 9, 9] } } }
        case verifyEntryDigest tamperedAbi of
          Left _ -> check ref "tampered ABI layer refused" True
          Right _ -> check ref "tampered ABI layer refused" False
        check ref "tampered ABI layer mismatches key"
          (not (entryMatchesKey (sceKey tamperedAbi) e))
        case thawEntry (freezeEntry e) of
          Left msg -> do
            check ref "freeze/thaw roundtrip" False
            hPutStrLn stderr ("  " ++ msg)
          Right back -> do
            check ref "freeze/thaw roundtrip" True
            checkEq ref "roundtrip preserves digest" (sceDigest e) (sceDigest back)
        check ref "truncated digest refused" (isLeft (checkSha256Hex "abc"))
        check ref "non-hex digest refused"
          (isLeft (checkSha256Hex (replicate 64 'z')))
        check ref "intact digest accepted"
          (checkSha256Hex (skHmstg (sceKey e)) == Right ())
        let badRec = case Map.elems (unitDeclAbi r0) of
              (r : _) -> r { darIface = replicate 64 'z' }
              [] -> DeclAbiRecord "" "" ""
        check ref "tampered ABI record refused" (isLeft (verifyGranularRecord badRec))
  where
    flipFirst s = case s of
      (c : cs) -> flipHex c : cs
      [] -> []
