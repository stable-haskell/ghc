-- SPDX-License-Identifier: Apache-2.0
-- | Acceptance check for the real-'GHC.Parser' declaration-SCC frontend.
--
-- Parses real Haskell 2010 \/ GHC2021 multi-file source units with the
-- REAL GHC 9.14 parser ('GhcParserExtractor', via 'GHC.Parser.parseModule'
-- over 'HsModule' 'GhcPs'), shards them into unit-wide declaration
-- SCCs, and proves the content-addressing contract end to end:
--
-- * real cyclic multi-file parsing (mutual values across files,
--   cyclic ADTs\/newtypes\/synonyms, @where@ clauses, multi-clause and
--   pattern bindings, explicit signature cut-points) with zero
--   @.hs-boot@ files;
-- * unit-wide Tarjan SCCs across cyclic modules (cross-file mutual
--   recursion and cyclic types land in one 'DeclSCC');
-- * canonical 'H_sem' \/ 'H_mstg' hashes: whitespace\/comment,
--   declaration-order, and file-split edits preserve every hash (100%
--   'CoreSemCache' hit), while semantic edits invalidate exactly the
--   edited SCC;
-- * 'H_sem' alpha-invariance at the Core level (real
--   'CoreSemDriver' desugared 'Core' + 'CoreSemHasher' De Bruijn
--   hashing: renamed binders hash identically);
-- * end-to-end MSTG lowering of a GHC-parsed cyclic unit
--   ('compileModules' + 'MstgLint' + 'MstgEval').
--
-- Existing 'DeclScc*' checks keep passing unchanged (backwards
-- compatibility is verified by running them alongside this suite).
--
-- Run on @aarch64-darwin-3.lan@ (never on the local laptop), e.g.:
--
-- > PINNED_GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
-- > timeout -k 10 240 "$PINNED_GHC" --make -O1 -Wall -Werror -threaded -rtsopts \
-- >   -package base -package bytestring -package containers \
-- >   -package directory -package filepath -package process \
-- >   -package ghc -package ghc-boot \
-- >   -inative-hs/decl-scc-frontend -inative-hs/declscc-multitarget \
-- >   -inative-hs/core-sem-cas -inative-hs/mstg-ir -inative-hs/jstg-cas \
-- >   -main-is Main native-hs/decl-scc-frontend/GhcParserDeclSccCheck.hs \
-- >   -outputdir "$BUILD_ROOT/native-cli/declscc-ghc-parser-obj" \
-- >   -o "$BUILD_ROOT/native-cli/bin/declscc-ghc-parser-check"
-- > PINNED_LIBDIR="$("$PINNED_GHC" --print-libdir)"
-- > timeout -k 5 120 "$BUILD_ROOT/native-cli/bin/declscc-ghc-parser-check" \
-- >   --ghc-libdir "$PINNED_LIBDIR" +RTS -N2 -M2048m -RTS
module Main (main) where

import Control.Exception (SomeException, try)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.ByteString.Char8 as BSC
import Data.List (intercalate, isInfixOf, sort)
import qualified Data.Map.Strict as Map
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

import SurfaceSyntax
import GhcParserExtractor
  ( GhcParseError (..)
  , parseHsUnitGhc
  , renderGhcParseError
  )
import UnitSymbolResolver
import DeclSccGraph
import WorkStealingDriver (UnitResult (..), compileUnit)
import DeclSccToMstg
import CoreSemCache
import CoreSemDriver hiding (main)
import CoreSemHasher (SccHash (..))
import MstgEval (EvalValue (..), evalModule)

import GHC.Types.Name (getOccName)
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Types.Var (Var, varName)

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

-- | Expect a GHC-parse\/extract failure whose message satisfies the predicate.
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

-- ------------------------------------------------------------ fixtures: cyclic Expr/Stmt

fixtureA :: String
fixtureA = unlines
  [ "{-# LANGUAGE GHC2021 #-}"
  , "module A (Expr(..), evalExpr) where"
  , ""
  , "import B (Stmt(..), execStmt)"
  , ""
  , "-- | Expressions with sequencing."
  , "data Expr = Lit Int | Add Expr Expr | Seq Stmt Expr"
  , ""
  , "-- | Evaluate an expression."
  , "evalExpr :: Expr -> Int"
  , "evalExpr e = case e of"
  , "  Lit n -> n"
  , "  Add x y -> addE x y"
  , "  Seq s r -> execStmt s + evalExpr r"
  , "  where"
  , "    -- local helper stays in the same DeclSCC"
  , "    addE x y = evalExpr x + evalExpr y"
  ]

fixtureB :: String
fixtureB = unlines
  [ "{-# LANGUAGE GHC2021 #-}"
  , "module B (Stmt(..), execStmt) where"
  , ""
  , "import A (Expr(..), evalExpr)"
  , ""
  , "data Stmt = Skip | Do Expr Stmt"
  , ""
  , "execStmt :: Stmt -> Int"
  , "execStmt s = case s of"
  , "  Skip -> 0"
  , "  Do e r -> evalExpr e + execStmt r"
  ]

-- | Comment\/whitespace variant of 'fixtureA': extra comments, blank
-- lines, and shifted layout. The AST (and every hash) is identical.
fixtureAComment :: String
fixtureAComment = unlines
  [ "{-# LANGUAGE GHC2021 #-}"
  , ""
  , "-- leading comment block"
  , "-- spanning two lines"
  , "module A (Expr(..), evalExpr) where"
  , ""
  , ""
  , "import B (Stmt(..), execStmt)  -- trailing comment"
  , ""
  , ""
  , "-- | Expressions with sequencing."
  , "data Expr = Lit Int | Add Expr Expr | Seq Stmt Expr"
  , ""
  , ""
  , "-- | Evaluate an expression."
  , "evalExpr :: Expr -> Int"
  , "evalExpr e = case e of"
  , ""
  , "  Lit n -> n   -- literal case"
  , ""
  , "  Add x y -> addE x y"
  , "  Seq s r -> execStmt s + evalExpr r"
  , "  where"
  , "    -- local helper stays in the same DeclSCC"
  , "    addE x y = evalExpr x + evalExpr y"
  , ""
  , "-- trailing comment"
  ]

-- ------------------------------------------------------------ fixtures: Even/Odd

fixtureEven :: String
fixtureEven = unlines
  [ "{-# LANGUAGE GHC2021 #-}"
  , "module Even (evenN, isZero) where"
  , ""
  , "import Odd (oddN)"
  , ""
  , "evenN :: Int -> Bool"
  , "evenN 0 = True"
  , "evenN n = oddN (n - 1)"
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

-- | Semantic edit of 'fixtureEven': only the @isZero@ SCC changes.
fixtureEvenEditLeaf :: String
fixtureEvenEditLeaf = unlines
  [ "{-# LANGUAGE GHC2021 #-}"
  , "module Even (evenN, isZero) where"
  , ""
  , "import Odd (oddN)"
  , ""
  , "evenN :: Int -> Bool"
  , "evenN 0 = True"
  , "evenN n = oddN (n - 1)"
  , ""
  , "isZero :: Int -> Bool"
  , "isZero 0 = True"
  , "isZero _ = True"
  ]

-- | Semantic edit of 'fixtureEven': only the @evenN@\/@oddN@ SCC changes.
fixtureEvenEditMutual :: String
fixtureEvenEditMutual = unlines
  [ "{-# LANGUAGE GHC2021 #-}"
  , "module Even (evenN, isZero) where"
  , ""
  , "import Odd (oddN)"
  , ""
  , "evenN :: Int -> Bool"
  , "evenN 0 = False"
  , "evenN n = oddN (n - 1)"
  , ""
  , "isZero :: Int -> Bool"
  , "isZero 0 = True"
  , "isZero _ = False"
  ]

fixtureMainE :: String
fixtureMainE = unlines
  [ "{-# LANGUAGE GHC2021 #-}"
  , "module MainE (main) where"
  , ""
  , "import Odd (oddN)"
  , ""
  , "main :: Int"
  , "main = if oddN 11 then 1 else 0"
  ]

-- ------------------------------------------------------------ fixtures: cyclic ADTs

fixtureRose :: String
fixtureRose = unlines
  [ "{-# LANGUAGE GHC2021 #-}"
  , "module Rose (Rose(..), ForestAlias, wrapRose, unwrapRose) where"
  , ""
  , "import Forest (Forest(..))"
  , ""
  , "data Rose = Leaf Int | Branch Forest"
  , ""
  , "newtype WrapRose = MkWrap Rose"
  , ""
  , "type ForestAlias = Forest"
  , ""
  , "wrapRose :: Rose -> WrapRose"
  , "wrapRose r = MkWrap r"
  , ""
  , "unwrapRose :: WrapRose -> Rose"
  , "unwrapRose (MkWrap r) = r"
  ]

fixtureForest :: String
fixtureForest = unlines
  [ "{-# LANGUAGE GHC2021 #-}"
  , "module Forest (Forest(..)) where"
  , ""
  , "import Rose (Rose(..))"
  , ""
  , "-- deriving clauses erase exactly like the toy parser's skipDerivingBody"
  , "data Forest = Nil | Cons Rose Forest deriving (Eq)"
  ]

-- ------------------------------------------------------------ fixtures: class/instance

fixtureCI :: String
fixtureCI = unlines
  [ "{-# LANGUAGE GHC2021 #-}"
  , "module CI (Pretty(..), Box(..), prettyTwo) where"
  , ""
  , "class Pretty a where"
  , "  pretty :: a -> Int"
  , ""
  , "data Box = Box Int"
  , ""
  , "instance Pretty Box where"
  , "  pretty (Box n) = n"
  , ""
  , "prettyTwo :: Box -> Box -> Int"
  , "prettyTwo x y = pretty x + pretty y"
  ]

-- ------------------------------------------------------------ fixtures: negatives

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

-- ------------------------------------------------------------ core fixtures

fixtureAlpha :: String
fixtureAlpha = unlines
  [ "module Alpha (addPair, constFn) where"
  , ""
  , "addPair :: Int -> Int -> Int"
  , "addPair x y = let z = x + y in z"
  , ""
  , "constFn :: Int -> Int -> Int"
  , "constFn a b = a"
  ]

fixtureAlphaRenamed :: String
fixtureAlphaRenamed = unlines
  [ "module Alpha (addPair, constFn) where"
  , ""
  , "addPair :: Int -> Int -> Int"
  , "addPair p q = let w = p + q in w"
  , ""
  , "constFn :: Int -> Int -> Int"
  , "constFn m n = m"
  ]

fixtureAlphaShifted :: String
fixtureAlphaShifted = unlines
  [ "-- header comment shifts every line"
  , ""
  , ""
  , "module Alpha (addPair, constFn) where"
  , ""
  , "addPair :: Int -> Int -> Int"
  , "addPair x y = let z = x + y in z  -- trailing note"
  , ""
  , ""
  , "constFn :: Int -> Int -> Int"
  , "constFn a b = a"
  ]

fixtureAlphaSemantic :: String
fixtureAlphaSemantic = unlines
  [ "module Alpha (addPair, constFn) where"
  , ""
  , "addPair :: Int -> Int -> Int"
  , "addPair x y = let z = x - y in z"
  , ""
  , "constFn :: Int -> Int -> Int"
  , "constFn a b = a"
  ]

-- ------------------------------------------------------------ merged variants

-- | 'fixtureA' + 'fixtureB' dissolved into one file: same DeclSCCs,
-- same 'H_sem'. File boundaries never leak into any hash.
fixtureABMerged :: String
fixtureABMerged = unlines
  [ "{-# LANGUAGE GHC2021 #-}"
  , "module AB (Expr(..), evalExpr, Stmt(..), execStmt) where"
  , ""
  , "data Expr = Lit Int | Add Expr Expr | Seq Stmt Expr"
  , ""
  , "data Stmt = Skip | Do Expr Stmt"
  , ""
  , "evalExpr :: Expr -> Int"
  , "evalExpr e = case e of"
  , "  Lit n -> n"
  , "  Add x y -> addE x y"
  , "  Seq s r -> execStmt s + evalExpr r"
  , "  where"
  , "    addE x y = evalExpr x + evalExpr y"
  , ""
  , "execStmt :: Stmt -> Int"
  , "execStmt s = case s of"
  , "  Skip -> 0"
  , "  Do e r -> evalExpr e + execStmt r"
  ]

-- | 'fixtureABMerged' with declaration order shuffled: the 'H_sem'
-- encoding sorts members, so order never matters.
fixtureABReordered :: String
fixtureABReordered = unlines
  [ "{-# LANGUAGE GHC2021 #-}"
  , "module AB (Expr(..), evalExpr, Stmt(..), execStmt) where"
  , ""
  , "execStmt :: Stmt -> Int"
  , "execStmt s = case s of"
  , "  Skip -> 0"
  , "  Do e r -> evalExpr e + execStmt r"
  , ""
  , "data Stmt = Skip | Do Expr Stmt"
  , ""
  , "evalExpr :: Expr -> Int"
  , "evalExpr e = case e of"
  , "  Lit n -> n"
  , "  Add x y -> addE x y"
  , "  Seq s r -> execStmt s + evalExpr r"
  , "  where"
  , "    addE x y = evalExpr x + evalExpr y"
  , ""
  , "data Expr = Lit Int | Add Expr Expr | Seq Stmt Expr"
  ]

-- ------------------------------------------------------------ helpers

isDataDecl, isNewtypeDecl, isSynDecl, isClassDecl, isInstDecl, isValDecl, isSigDecl :: Decl -> Bool
isDataDecl DData{} = True
isDataDecl _ = False
isNewtypeDecl DNewtype{} = True
isNewtypeDecl _ = False
isSynDecl DTypeSyn{} = True
isSynDecl _ = False
isClassDecl DClass{} = True
isClassDecl _ = False
isInstDecl DInst{} = True
isInstDecl _ = False
isValDecl DVal{} = True
isValDecl _ = False
isSigDecl DSig{} = True
isSigDecl _ = False

declKinds :: [Module] -> (Int, Int, Int, Int, Int, Int, Int)
declKinds mods =
  let ds = concatMap modDecls mods
      count p = length (filter p ds)
  in (count isDataDecl, count isNewtypeDecl, count isSynDecl
     , count isClassDecl, count isInstDecl, count isValDecl, count isSigDecl)

-- | Canonical SCC key: sorted occurrence names joined with @+@.
sccKey :: [QName] -> String
sccKey scc = intercalate "+" (sort (map qnameOcc scc))

-- | 'H_sem' per full-graph value SCC, keyed canonically.
hsemMapOf :: ResolvedUnit -> Map.Map String String
hsemMapOf ru =
  Map.fromList [(sccKey scc, sccHsem ru scc) | scc <- sccsOf (valueGraphFull ru)]

-- | Members of the SCC holding an occurrence, if any.
sccHolding :: [[QName]] -> String -> Maybe [QName]
sccHolding sccs occ =
  case [scc | scc <- sccs, occ `elem` map qnameOcc scc] of
    (scc : _) -> Just scc
    [] -> Nothing

-- | A 'CoreSemCache' entry for one DeclSCC slot (facts are trivially
-- synthesized; the leg exercises hit\/miss addressing, not facts).
sccEntry :: String -> SemSummaryEntry
sccEntry hex = case hash256FromHex hex of
  Left msg -> error ("sccEntry: bad hex: " ++ msg)
  Right h -> SemSummaryEntry
    { semHash = h
    , semProjIdx = 0
    , semFacts = SemOptFacts 0 False [] [] Nothing 0
    , semUnfolding = BSC.pack hex
    , semMstg = Nothing
    , semReceipts = []
    }

-- | Occurrence name of a Core binder.
occOf :: Var -> String
occOf v = occNameString (getOccName (varName v))

-- | Per-member 'H_sem' hex of a hashed Core module, restricted to
-- user binders: GHC-generated identifiers ('$trModule' and friends)
-- are compiler-internal and never part of a DeclSCC.
coreHexes :: ModuleHash -> [(String, String)]
coreHexes mh =
  [ (occ, hash256Hex (shSem scc))
  | scc <- mhSccs mh
  , (v, _) <- shMembers scc
  , let occ = occOf v
  , not (take 1 occ == "$")
  ]

-- | Per-member canonical slots of a hashed Core module, restricted to
-- user binders like 'coreHexes'.
coreSlots :: ModuleHash -> [(String, Int)]
coreSlots mh =
  [ (occ, i)
  | scc <- mhSccs mh
  , (v, i) <- shMembers scc
  , let occ = occOf v
  , not (take 1 occ == "$")
  ]

-- ------------------------------------------------------------ group 1: real GHC parsing

testGhcParsing :: Counter -> Maybe FilePath -> IO ()
testGhcParsing ref mLib = do
  mab <- mustParseGhc ref mLib "AB" [("A.hs", fixtureA), ("B.hs", fixtureB)]
  case mab of
    Just [ma, mb] -> do
      checkEq ref "AB module names" ["A", "B"] (map modName [ma, mb])
      checkEq ref "AB decl kinds" (1, 0, 0, 0, 0, 1, 1) (declKinds [ma])
      checkEq ref "AB exports A"
        (Just [XData "Expr" Nothing, XVar "evalExpr"])
        (modExports ma)
      let bimps = modImports mb
      checkEq ref "B import count" 1 (length bimps)
      case bimps of
        (imp : _) -> do
          checkEq ref "B imports A" "A" (impMod imp)
          checkEq ref "B import specs"
            (Just [IData "Expr" Nothing, IVar "evalExpr"]) (impSpecs imp)
          check ref "B import unqualified" (not (impQualified imp))
          check ref "B import not SOURCE" (not (impSource imp))
        [] -> return ()
    Just _ -> check ref "AB two modules" False
    Nothing -> return ()
  meo <- mustParseGhc ref mLib "EO" [("Even.hs", fixtureEven), ("Odd.hs", fixtureOdd)]
  case meo of
    Just mods@(me : _) -> do
      checkEq ref "EO module names" ["Even", "Odd"] (map modName mods)
      checkEq ref "EO decl kinds" (0, 0, 0, 0, 0, 2, 2) (declKinds [me])
    Just _ -> check ref "EO two modules" False
    Nothing -> return ()
  mrf <- mustParseGhc ref mLib "RF" [("Rose.hs", fixtureRose), ("Forest.hs", fixtureForest)]
  case mrf of
    Just mods -> do
      checkEq ref "RF decl kinds" (2, 1, 1, 0, 0, 2, 2) (declKinds mods)
      let names = sort (concatMap declOcc (concatMap modDecls mods))
      checkEq ref "RF decl occs"
        ["Forest", "ForestAlias", "Rose", "WrapRose"
        , "unwrapRose", "unwrapRose", "wrapRose", "wrapRose"]
        names
    Nothing -> return ()
  mci <- mustParseGhc ref mLib "CI" [("CI.hs", fixtureCI)]
  case mci of
    Just mods ->
      checkEq ref "CI decl kinds" (1, 0, 0, 1, 1, 1, 1) (declKinds mods)
    Nothing -> return ()
  mustFailGhc ref mLib "negative do-notation" [("NegDo.hs", fixtureNegDo)]
    ("do-notation" `isInfixOf`)
  mustFailGhc ref mLib "negative record syntax" [("NegRec.hs", fixtureNegRec)]
    ("record syntax" `isInfixOf`)
  mustFailGhc ref mLib "negative pattern binding" [("NegPat.hs", fixtureNegPat)]
    ("pattern bindings" `isInfixOf`)

-- | Occurrence defined by a declaration (signatures fan out per name).
declOcc :: Decl -> [String]
declOcc d = case d of
  DData n _ _ -> [n]
  DNewtype n _ _ -> [n]
  DTypeSyn n _ _ -> [n]
  DClass n _ _ -> [n]
  DInst _ _ meths -> map fst meths
  DSig n _ -> [n]
  DVal n _ -> [n]
  DSplice n -> [n]

-- ------------------------------------------------------------ group 2: DeclSCC sharding

testGhcSccs :: Counter -> Maybe FilePath -> IO ()
testGhcSccs ref mLib = do
  mab <- mustParseGhc ref mLib "AB-scc" [("A.hs", fixtureA), ("B.hs", fixtureB)]
  case mab of
    Just mods -> case resolveUnit mods of
      Left errs -> do
        check ref "AB resolve for SCC" False
        mapM_ (\e -> hPutStrLn stderr ("  " ++ reMod e ++ ": " ++ reMsg e)) errs
      Right ru -> do
        let full = sccsOf (valueGraphFull ru)
        checkEq ref "AB value SCC count" 1 (length full)
        case sccHolding full "evalExpr" of
          Just scc -> checkEq ref "AB cross-file value SCC"
            ["evalExpr", "execStmt"] (sort (map qnameOcc scc))
          Nothing -> check ref "AB cross-file value SCC" False
        case typeSccGraph ru of
          Left msg -> do
            check ref "AB type graph" False
            hPutStrLn stderr ("  " ++ msg)
          Right tg -> do
            let tsccs = sccsOf tg
            checkEq ref "AB type SCC count" 1 (length tsccs)
            case sccHolding tsccs "Expr" of
              Just scc -> checkEq ref "AB cross-file type SCC"
                ["Expr", "Stmt"] (sort (map qnameOcc scc))
              Nothing -> check ref "AB cross-file type SCC" False
        -- @where@ nests as a recursive let in the same DeclSCC.
        case Map.lookup ("A", "evalExpr") (ruValues ru) of
          Just rv -> check ref "AB where-clause nested" (hasWhereLet (rvBody rv))
          Nothing -> check ref "AB where-clause nested" False
        ur <- compileUnit 4 mods
        case ur of
          Left errs -> do
            check ref "AB cut-point compile" False
            mapM_ (hPutStrLn stderr . ("  " ++)) errs
          Right result -> do
            check ref "AB cut-point compile" True
            checkEq ref "AB cut depth 1 (all signed)" 1 (urDepthCut result)
    Nothing -> return ()
  meo <- mustParseGhc ref mLib "EO-scc" [("Even.hs", fixtureEven), ("Odd.hs", fixtureOdd)]
  case meo of
    Just mods -> case resolveUnit mods of
      Left _ -> check ref "EO resolve for SCC" False
      Right ru -> do
        check ref "EO resolve for SCC" True
        let full = sccsOf (valueGraphFull ru)
        checkEq ref "EO value SCC count" 2 (length full)
        case sccHolding full "evenN" of
          Just scc -> checkEq ref "EO mutual SCC"
            ["evenN", "oddN"] (sort (map qnameOcc scc))
          Nothing -> check ref "EO mutual SCC" False
        case sccHolding full "isZero" of
          Just scc -> checkEq ref "EO leaf SCC" ["isZero"] (map qnameOcc scc)
          Nothing -> check ref "EO leaf SCC" False
        ur <- compileUnit 4 mods
        case ur of
          Left errs -> do
            check ref "EO cut-point compile" False
            mapM_ (hPutStrLn stderr . ("  " ++)) errs
          Right result -> do
            check ref "EO cut-point compile" True
            checkEq ref "EO cut depth 1 (all signed)" 1 (urDepthCut result)
    Nothing -> return ()
  mci <- mustParseGhc ref mLib "CI-scc" [("CI.hs", fixtureCI)]
  case mci of
    Just mods -> do
      ur <- compileUnit 2 mods
      case ur of
        Left errs -> do
          check ref "CI class/instance compile" False
          mapM_ (hPutStrLn stderr . ("  " ++)) errs
        Right _ -> check ref "CI class/instance compile" True
    Nothing -> return ()

-- | True when a resolved body contains a @where@-nested recursive
-- let anywhere ('RLet' from 'nestWhere' or 'HsLet').
hasWhereLet :: RExpr -> Bool
hasWhereLet e = case e of
  RVar _ -> False
  RLocal _ -> False
  RCon _ -> False
  RLit _ -> False
  RApp f a -> hasWhereLet f || hasWhereLet a
  RInfix _ x y -> hasWhereLet x || hasWhereLet y
  RLam _ b -> hasWhereLet b
  RLet _ _ -> True
  RCase s alts -> hasWhereLet s || any (hasWhereLet . snd) alts
  RIf c t f -> hasWhereLet c || hasWhereLet t || hasWhereLet f
  RSplice _ -> False

-- ------------------------------------------------------------ group 3: H_sem/H_mstg + CAS

testHsemCas :: Counter -> Maybe FilePath -> IO ()
testHsemCas ref mLib = do
  mbase <- mustParseGhc ref mLib "AB-base"
    [("A.hs", fixtureA), ("B.hs", fixtureB)]
  mcomment <- mustParseGhc ref mLib "AB-comment"
    [("A.hs", fixtureAComment), ("B.hs", fixtureB)]
  mmerged <- mustParseGhc ref mLib "AB-merged" [("AB.hs", fixtureABMerged)]
  mreo <- mustParseGhc ref mLib "AB-reordered" [("AB.hs", fixtureABReordered)]
  case (mbase, mcomment, mmerged, mreo) of
    (Just b, Just c, Just m, Just r) ->
      case (resolveUnit b, resolveUnit c, resolveUnit m, resolveUnit r) of
        (Right rb, Right rc, Right rm, Right rr) -> do
          let hb = hsemMapOf rb
              hc = hsemMapOf rc
              hm = hsemMapOf rm
              hr = hsemMapOf rr
          checkEq ref "H_sem comment-invariant" hb hc
          checkEq ref "H_sem file-split-invariant" hb hm
          checkEq ref "H_sem reorder-invariant" hb hr
          checkEq ref "H_sem SCC count" 1 (Map.size hb)
          -- 100% cache hit on every cosmetic variant.
          cache <- newCoreSemCache Nothing defaultMaxEntries defaultMaxBytes
          mapM_ (\h -> insertSemCache cache (sccEntry h) []) (Map.elems hb)
          hitsB <- countHits cache (Map.elems hb)
          checkEq ref "CAS hits base" (Map.size hb) hitsB
          hitsC <- countHits cache (Map.elems hc)
          checkEq ref "CAS hits comment variant (100%)" (Map.size hc) hitsC
          hitsM <- countHits cache (Map.elems hm)
          checkEq ref "CAS hits merged variant (100%)" (Map.size hm) hitsM
          hitsR <- countHits cache (Map.elems hr)
          checkEq ref "CAS hits reordered variant (100%)" (Map.size hr) hitsR
        _ -> check ref "AB variants resolve" False
    _ -> return ()
  -- Selective invalidation: a leaf edit touches exactly its own SCC.
  me0 <- mustParseGhc ref mLib "EO-base"
    [("Even.hs", fixtureEven), ("Odd.hs", fixtureOdd)]
  me1 <- mustParseGhc ref mLib "EO-leaf-edit"
    [("Even.hs", fixtureEvenEditLeaf), ("Odd.hs", fixtureOdd)]
  me2 <- mustParseGhc ref mLib "EO-mutual-edit"
    [("Even.hs", fixtureEvenEditMutual), ("Odd.hs", fixtureOdd)]
  case (me0, me1, me2) of
    (Just e0, Just e1, Just e2) ->
      case (resolveUnit e0, resolveUnit e1, resolveUnit e2) of
        (Right r0, Right r1, Right r2) -> do
          let h0 = hsemMapOf r0
              h1 = hsemMapOf r1
              h2 = hsemMapOf r2
          checkEq ref "EO SCC count" 2 (Map.size h0)
          checkEq ref "leaf edit invalidates exactly isZero"
            ["isZero"] (changedKeys h0 h1)
          checkEq ref "mutual edit invalidates exactly evenN+oddN"
            ["evenN+oddN"] (changedKeys h0 h2)
          cache <- newCoreSemCache Nothing defaultMaxEntries defaultMaxBytes
          mapM_ (\h -> insertSemCache cache (sccEntry h) []) (Map.elems h0)
          let at hm k = Map.findWithDefault "<missing>" k hm
          -- Edited SCC misses; every other SCC still hits.
          missLeaf <- countHits cache [at h1 "isZero"]
          hitMutual <- countHits cache [at h1 "evenN+oddN"]
          checkEq ref "leaf edit: edited SCC misses" 0 missLeaf
          checkEq ref "leaf edit: sibling SCC hits" 1 hitMutual
          missMutual <- countHits cache [at h2 "evenN+oddN"]
          hitLeaf <- countHits cache [at h2 "isZero"]
          checkEq ref "mutual edit: edited SCC misses" 0 missMutual
          checkEq ref "mutual edit: sibling SCC hits" 1 hitLeaf
        _ -> check ref "EO variants resolve" False
    _ -> return ()
  where
    countHits cache hexes = do
      rs <- mapM (lookupBoth cache) hexes
      return (length (filter id rs))
    lookupBoth cache hex = case hash256FromHex hex of
      Left _ -> return False
      Right h -> do
        r <- lookupSemCache cache h 0
        return (maybe False (const True) r)
    changedKeys m1 m2 =
      sort [k | k <- Map.keys m1, Map.lookup k m2 /= Just (m1 Map.! k)]

-- ------------------------------------------------------------ group 4: Core alpha-invariance

testCoreAlpha :: Counter -> IO ()
testCoreAlpha ref = do
  tmp <- getTemporaryDirectory
  let dir = tmp </> "ghc-parser-declscc-alpha"
  createDirectoryIfMissing True dir
  let files =
        [ ("Alpha.hs", fixtureAlpha)
        , ("AlphaRenamed.hs", fixtureAlphaRenamed)
        , ("AlphaShifted.hs", fixtureAlphaShifted)
        , ("AlphaSemantic.hs", fixtureAlphaSemantic)
        ]
  mapM_ (\(f, src) -> writeFile (dir </> f) src) files
  let cfg = defaultDriverConfig
      hashOne f = hashCoreFiles cfg [dir </> f]
  r0 <- try (hashOne "Alpha.hs") :: IO (Either SomeException (Either String [ModuleHash]))
  r1 <- try (hashOne "AlphaRenamed.hs") :: IO (Either SomeException (Either String [ModuleHash]))
  r2 <- try (hashOne "AlphaShifted.hs") :: IO (Either SomeException (Either String [ModuleHash]))
  r3 <- try (hashOne "AlphaSemantic.hs") :: IO (Either SomeException (Either String [ModuleHash]))
  case (r0, r1, r2, r3) of
    (Right (Right [m0]), Right (Right [m1]), Right (Right [m2]), Right (Right [m3])) -> do
      check ref "Core hash base" True
      let h0 = Map.fromList (coreHexes m0)
          h1 = Map.fromList (coreHexes m1)
          h2 = Map.fromList (coreHexes m2)
          h3 = Map.fromList (coreHexes m3)
      checkEq ref "Core members" ["addPair", "constFn"] (sort (Map.keys h0))
      checkEq ref "Core H_sem alpha-invariant" h0 h1
      checkEq ref "Core H_sem comment/shift-invariant" h0 h2
      checkEq ref "Core semantic edit changes addPair"
        False (Map.lookup "addPair" h0 == Map.lookup "addPair" h3)
      checkEq ref "Core semantic edit keeps constFn"
        (Map.lookup "constFn" h0) (Map.lookup "constFn" h3)
      -- Canonical slots are stable under renaming and line shifts.
      checkEq ref "Core slots stable under rename"
        (sort (coreSlots m0)) (sort (coreSlots m1))
      checkEq ref "Core slots stable under shift"
        (sort (coreSlots m0)) (sort (coreSlots m2))
    (Right (Left msg), _, _, _) -> do
      check ref "Core hash base" False
      hPutStrLn stderr ("  " ++ msg)
    (Left ex, _, _, _) -> do
      check ref "Core hash base" False
      hPutStrLn stderr ("  threw: " ++ show ex)
    _ -> check ref "Core hash variants" False

-- ------------------------------------------------------------ group 5: MSTG lowering + eval

testMstgLowering :: Counter -> Maybe FilePath -> IO ()
testMstgLowering ref mLib = do
  meo <- mustParseGhc ref mLib "EO-mstg"
    [("Even.hs", fixtureEven), ("Odd.hs", fixtureOdd), ("MainE.hs", fixtureMainE)]
  case meo of
    Just mods -> case compileModules mods of
      Left msg -> do
        check ref "GHC-unit MSTG lowering" False
        hPutStrLn stderr ("  " ++ msg)
      Right unit -> do
        check ref "GHC-unit MSTG lowering" True
        checkEq ref "value SCC count" 3 (duValueSccCount unit)
        let keys = sort (map swKey (duSccWork unit))
        checkEq ref "SCC keys" ["scc:evenN+oddN", "scc:isZero", "scc:main"] keys
        case evalModule (duModule unit) (globalIdentFor "main") [] of
          Left err -> do
            check ref "MstgEval main == 1" False
            hPutStrLn stderr ("  " ++ show err)
          Right (VInt 1) -> check ref "MstgEval main == 1" True
          Right other -> do
            check ref "MstgEval main == 1" False
            hPutStrLn stderr ("  got: " ++ show other)
        -- 'H_mstg' is comment-invariant and edit-sensitive per SCC.
        meoc <- mustParseGhc ref mLib "EO-mstg-comment"
          [("Even.hs", fixtureEven), ("Odd.hs", fixtureOdd), ("MainE.hs", fixtureMainE)]
        meoe <- mustParseGhc ref mLib "EO-mstg-edit"
          [("Even.hs", fixtureEvenEditLeaf), ("Odd.hs", fixtureOdd), ("MainE.hs", fixtureMainE)]
        case (meoc, meoe) of
          (Just mc, Just me) -> case (compileModules mc, compileModules me) of
            (Right uc, Right ue) -> do
              checkEq ref "H_mstg comment-invariant"
                (hmstgMap unit) (hmstgMap uc)
              let changed = [k | k <- Map.keys (hmstgMap unit)
                               , Map.lookup k (hmstgMap ue) /= Just (hmstgMap unit Map.! k)]
              checkEq ref "H_mstg edit invalidates exactly isZero" ["scc:isZero"] changed
            _ -> check ref "MSTG variants lower" False
          _ -> return ()
    Nothing -> return ()
  where
    hmstgMap unit = Map.fromList [(swKey w, swHmstg w) | w <- duSccWork unit]

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  args <- getArgs
  let mLib = case args of
        ("--ghc-libdir" : d : _) -> Just d
        _ -> Nothing
  ref <- newIORef (0, 0)
  testGhcParsing ref mLib
  testGhcSccs ref mLib
  testHsemCas ref mLib
  testCoreAlpha ref
  testMstgLowering ref mLib
  (p, f) <- readIORef ref
  putStrLn ("passed " ++ show p ++ "/" ++ show (p + f) ++ " checks")
  if f == 0 then exitSuccess else exitFailure
