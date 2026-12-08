-- SPDX-License-Identifier: Apache-2.0
-- | Verification suite for the module-free declaration-SCC frontend.
--
-- Coverage (150+ checks): multi-file parsing (headers, exports,
-- qualified\/hiding\/SOURCE imports, boot files, parallel order),
-- cross-file cyclic types and functions without @.hs-boot@, file-split
-- 'H_sem' invariance, legacy boot compatibility and mismatch refusal,
-- explicit-signature cut-point concurrency (@-N4@, depth 1 versus 32),
-- three-way mutual-recursion cut points (N=3 signed shards versus
-- retained unsigned cycles; see Note [Tri-cluster cut points] in
-- 'DeclSccGraph'), 400-declaration god-module sharding with
-- worker-count-invariant hashes, Template Haskell minimal splice-cone
-- fencing, and negative semantic refusals (private import, ambiguity,
-- signature mismatch, overlapping instances, dangling bindings).
--
-- Run on @aarch64-darwin-3.lan@ (never on the local laptop):
--
-- > timeout 60 ./scripts/remote_ssh.sh --rsync -r native-hs/declscc aarch64-darwin-3.lan:/private/tmp/declscc-wo12-src/ && \
-- > timeout 180 ./scripts/remote_ssh.sh --timeout 160 aarch64-darwin-3.lan '...'
module Main (main) where

import Data.IORef (IORef, newIORef, modifyIORef', readIORef)
import Data.List (isInfixOf, nub, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import SurfaceSyntax
import ParallelUnitParser
import UnitSymbolResolver
import DeclSccGraph
import WorkStealingDriver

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

-- | Parse one fixture file; records a check.
mustParse :: Counter -> String -> String -> IO (Maybe Module)
mustParse ref fname src = case parseModuleText fname src of
  Left e -> do
    check ref ("parse " ++ fname) False
    hPutStrLn stderr ("  " ++ peFile e ++ ": " ++ peMsg e)
    return Nothing
  Right m -> do
    check ref ("parse " ++ fname) True
    return (Just m)

-- | Compile a unit; records a check.
mustCompile :: Counter -> String -> Int -> [Module] -> IO (Maybe UnitResult)
mustCompile ref name workers mods = do
  r <- compileUnit workers mods
  case r of
    Left errs -> do
      check ref name False
      mapM_ (hPutStrLn stderr . ("  " ++)) errs
      return Nothing
    Right ur -> do
      check ref name True
      return (Just ur)

-- | Expect failure whose rendered errors satisfy the predicate.
mustFail :: Counter -> String -> IO (Either [String] a) -> (String -> Bool) -> IO ()
mustFail ref name action p = do
  r <- action
  case r of
    Left errs ->
      let blob = unlines errs
      in if p blob
        then check ref name True
        else do
          check ref name False
          hPutStrLn stderr ("  wrong error: " ++ blob)
    Right _ -> check ref name False

-- ------------------------------------------------------------ fixtures: A <-> B

fixtureA :: String
fixtureA = unlines
  [ "module A (Expr(..), evalExpr) where"
  , "import B (Stmt(..), execStmt)"
  , "data Expr = Lit Int | Add Expr Expr | Seq Stmt Expr"
  , "evalExpr :: Expr -> Int"
  , "evalExpr e = case e of"
  , "  Lit n -> n"
  , "  Add x y -> evalExpr x + evalExpr y"
  , "  Seq s r -> execStmt s + evalExpr r"
  ]

fixtureB :: String
fixtureB = unlines
  [ "module B (Stmt(..), execStmt) where"
  , "import A (Expr(..), evalExpr)"
  , "data Stmt = Skip | Do Expr Stmt"
  , "execStmt :: Stmt -> Int"
  , "execStmt s = case s of"
  , "  Skip -> 0"
  , "  Do e r -> evalExpr e + execStmt r"
  ]

-- ------------------------------------------------------------ fixtures: Even <-> Odd

fixtureEven :: String
fixtureEven = unlines
  [ "module Even (evenN) where"
  , "import Odd (oddN)"
  , "evenN :: Int -> Bool"
  , "evenN 0 = True"
  , "evenN n = oddN (n - 1)"
  ]

fixtureOdd :: String
fixtureOdd = unlines
  [ "module Odd (oddN) where"
  , "import Even (evenN)"
  , "oddN :: Int -> Bool"
  , "oddN 0 = False"
  , "oddN n = evenN (n - 1)"
  ]

fixtureEvenOdd :: String
fixtureEvenOdd = unlines
  [ "module EvenOdd (evenN, oddN) where"
  , "evenN :: Int -> Bool"
  , "evenN 0 = True"
  , "evenN n = oddN (n - 1)"
  , "oddN :: Int -> Bool"
  , "oddN 0 = False"
  , "oddN n = evenN (n - 1)"
  ]

-- ------------------------------------------------------------ fixtures: misc small

fixtureWrap :: String
fixtureWrap = unlines
  [ "module Wrap (Wrap(..), unwrap, MyInt, mkMyInt) where"
  , "newtype Wrap = MkWrap Int"
  , "type MyInt = Int"
  , "unwrap :: Wrap -> Int"
  , "unwrap (MkWrap x) = x"
  , "mkMyInt :: Int -> MyInt"
  , "mkMyInt x = x + 0"
  ]

fixtureList :: String
fixtureList = unlines
  [ "module ListT (len, greeting, firstChar) where"
  , "len :: [a] -> Int"
  , "len [] = 0"
  , "len (x:xs) = 1 + len xs"
  , "greeting :: [Char]"
  , "greeting = \"hi\""
  , "firstChar :: [Char] -> Char"
  , "firstChar s = case s of"
  , "  [] -> 'z'"
  , "  (c:cs) -> c"
  ]

fixtureClass :: String
fixtureClass = unlines
  [ "module CI (EqC(..), eqInt, useEq) where"
  , "class EqC a where"
  , "  eqC :: a -> a -> Bool"
  , "instance EqC Int where"
  , "  eqC x y = x == y"
  , "eqInt :: Int -> Int -> Bool"
  , "eqInt x y = eqC x y"
  , "useEq :: Bool"
  , "useEq = eqInt 1 2"
  ]

fixtureExprs :: String
fixtureExprs = unlines
  [ "module Exprs (applyTwice, absVal, letEx, ifEx, dollarEx, polyId) where"
  , "applyTwice :: (Int -> Int) -> Int -> Int"
  , "applyTwice f x = f (f x)"
  , "absVal :: Int -> Int"
  , "absVal x = if x > 0 then x else 0 - x"
  , "letEx :: Int -> Int"
  , "letEx x = let y = x + 1 in y * 2"
  , "ifEx :: Int -> Int"
  , "ifEx x = if x == 0 then 1 else letEx x"
  , "dollarEx :: (Int -> Int) -> Int -> Int"
  , "dollarEx f x = f $ x + 1"
  , "polyId :: forall a. a -> a"
  , "polyId x = x"
  ]

-- | Chain of @n@ functions, optionally all explicitly signed.
chainFixture :: Int -> Bool -> String
chainFixture n signed =
  unlines (("module Chain where") : concatMap one [1 .. n])
  where
    one i =
      let prev = if i == 1 then "x" else "f" ++ show (i - 1) ++ " x"
      in (if signed then ["f" ++ show i ++ " :: Int -> Int"] else [])
        ++ ["f" ++ show i ++ " x = " ++ prev ++ " + 1"]

-- | God-module fixture: @n@ independent declarations.
godFixture :: Int -> String
godFixture n =
  unlines (("module God where") : ["v" ++ show i ++ " = " ++ show i | i <- [1 .. n]])

-- | Three-way mutual value recursion: the smallest declaration cycle
-- wider than a pair. See Note [Tri-cluster cut points] in
-- 'DeclSccGraph'.
fixtureTri :: String
fixtureTri = unlines
  [ "module Tri (f, g, h) where"
  , "f :: Int -> Int"
  , "f x = g x + h x"
  , "g :: Int -> Int"
  , "g x = h x + f x"
  , "h :: Int -> Int"
  , "h x = f x + g x"
  ]

-- | Unsigned three-way cycle: inference must see the whole group.
fixtureTriU :: String
fixtureTriU = unlines
  [ "module TriU (f, g, h) where"
  , "f x = g x + h x"
  , "g x = h x + f x"
  , "h x = f x + g x"
  ]

-- | Template Haskell fixture: a 3-SCC helper cone plus @k@
-- independent declarations and one splice site.
thFixture :: Int -> (String, String, String)
thFixture k =
  ( unlines $
      ["module TH (useSplice, helperA) where"]
      ++ ["u" ++ show i ++ " = " ++ show i | i <- [1 .. k]]
      ++ [ "h2 :: Int -> Int"
         , "h2 x = x + 1"
         , "h1 :: Int -> Int"
         , "h1 x = h2 x + 2"
         , "helperA :: Int -> Int"
         , "helperA x = h1 x + 3"
         , "useSplice :: Int -> Int"
         , "useSplice = $(helperA)"
         ]
  , "helperA"
  , "useSplice"
  )

-- ------------------------------------------------------------ decl predicates

isDataDecl, isNewtypeDecl, isSynDecl, isClassDecl, isInstDecl, isSpliceDecl :: Decl -> Bool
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
isSpliceDecl DSplice{} = True
isSpliceDecl _ = False
isValDecl :: Decl -> Bool
isValDecl DVal{} = True
isValDecl _ = False

isRightE :: Either a b -> Bool
isRightE (Right _) = True
isRightE _ = False

-- ------------------------------------------------------------ main groups

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  testParsing ref
  testCyclicTypes ref
  testCyclicFunctions ref
  testBootCompat ref
  testCutPoints ref
  testGodModule ref
  testSpliceCone ref
  testClasses ref
  testNegatives ref
  testTriCluster ref
  (p, f) <- readIORef ref
  putStrLn ("passed " ++ show p ++ "/" ++ show (p + f) ++ " checks")
  if f == 0 then exitSuccess else exitFailure

-- ------------------------------------------------------------ group 1: parsing

testParsing :: Counter -> IO ()
testParsing ref = do
  -- Module headers and export lists.
  m1 <- mustParse ref "M1.hs" "module M1 (foo, Bar(..), Baz(Qux), module Other) where\nfoo = 1\n"
  case m1 of
    Just m -> do
      checkEq ref "header name" "M1" (modName m)
      checkEq ref "export count" 4 (maybe 0 length (modExports m))
    Nothing -> return ()
  m2 <- mustParse ref "M2.hs" "module M2 where\nfoo = 1\n"
  case m2 of
    Just m -> checkEq ref "omitted exports" Nothing (modExports m)
    Nothing -> return ()
  -- Import forms.
  m3 <- mustParse ref "M3.hs" (unlines
    [ "module M3 where"
    , "import A (x, T(..), U(V))"
    , "import qualified B as Q"
    , "import C hiding (y)"
    , "import {-# SOURCE #-} D (z)"
    , "v = 1"
    ])
  case m3 of
    Just m -> case modImports m of
      [i0, i1, i2, i3] -> do
        checkEq ref "plain import specs" (Just [IVar "x", IData "T" Nothing, IData "U" (Just ["V"])])
          (impSpecs i0)
        check ref "qualified import" (impQualified i1 && impAlias i1 == Just "Q")
        check ref "hiding import" (impHiding i2)
        check ref "SOURCE import" (impSource i3)
      _ -> check ref "import count" False
    Nothing -> return ()
  -- Declaration forms.
  m4 <- mustParse ref "M4.hs" (unlines
    [ "module M4 where"
    , "data D a = C1 Int | C2 a [Int] deriving (Eq, Show)"
    , "newtype W = MkW Int deriving (Eq)"
    , "type S = Int"
    , "class C a where"
    , "  m :: a -> a -> Bool"
    , "instance C Int where"
    , "  m x y = x == y"
    , "sig :: Int -> Bool"
    , "sig 0 = True"
    , "sig n = False"
    ])
  case m4 of
    Just m -> do
      checkEq ref "decl count" 7 (length (modDecls m))
      checkEq ref "merged clauses" 1
        (length (filter isValDecl (modDecls m)))
      check ref "data decl" (any isDataDecl (modDecls m))
      check ref "newtype decl" (any isNewtypeDecl (modDecls m))
      check ref "synonym decl" (any isSynDecl (modDecls m))
      check ref "class decl" (any isClassDecl (modDecls m))
      check ref "instance decl" (any isInstDecl (modDecls m))
    Nothing -> return ()
  -- Expression forms and multi-clause merging across a signature.
  m5 <- mustParse ref "M5.hs" (unlines
    [ "module M5 where"
    , "f :: Int -> Int"
    , "f 0 = 0"
    , "f n = g n"
    , "g x = let y = x + 1 in \\z -> if y > z then y else z"
    , "h x = case x of 0 -> 1 ; _ -> 2"
    , "$(thing)"
    , "neg = -5"
    ])
  case m5 of
    Just m -> do
      let nClauses = sum [ length cs | DVal _ cs <- modDecls m ]
      checkEq ref "total clauses" 5 nClauses
      check ref "splice decl" (any isSpliceDecl (modDecls m))
    Nothing -> return ()
  -- Boot files.
  case parseBootText "A.hs-boot" "module A where\ndata Expr\nsig :: Int -> Bool\n" of
    Left _ -> check ref "parse boot" False
    Right bs -> do
      check ref "parse boot" True
      checkEq ref "boot decl count" 2 (length bs)
  case parseBootText "B.hs-boot" "sig :: Int -> Int\n" of
    Left _ -> check ref "parse boot without header" False
    Right bs -> checkEq ref "boot sig only" 1 (length bs)
  -- Boot must refuse bodies and instances.
  case parseBootText "Bad.hs-boot" "module Bad where\nf x = x\n" of
    Left _ -> check ref "boot refuses bodies" True
    Right _ -> check ref "boot refuses bodies" False
  -- Parallel parsing preserves order over many files.
  let many = [("F" ++ show i ++ ".hs", "module F" ++ show i ++ " where\nv = " ++ show i ++ "\n")
             | i <- [1 .. 64 :: Int]]
  parallel <- parseUnitParallel many
  checkEq ref "parallel count" 64 (length parallel)
  check ref "parallel all ok" (all isRightE parallel)
  checkEq ref "parallel order"
    ["F" ++ show i | i <- [1 .. 64 :: Int]]
    [ modName m | Right m <- parallel ]

-- ------------------------------------------------------------ group 2: cyclic types

testCyclicTypes :: Counter -> IO ()
testCyclicTypes ref = do
  ma <- mustParse ref "A.hs" fixtureA
  mb <- mustParse ref "B.hs" fixtureB
  case (ma, mb) of
    (Just a, Just b) -> do
      mur <- mustCompile ref "A<->B compiles without .hs-boot" 4 [a, b]
      case mur of
        Just ur -> do
          checkEq ref "type SCC count" 1 (urTypeSccCount ur)
          checkEq ref "mutual value SCC count" 1 (urValueSccCount ur)
          checkEq ref "mutual SCC shares one H_sem"
            (hashOf ur ("A", "evalExpr")) (hashOf ur ("B", "execStmt"))
          checkEq ref "cut depth" 1 (urDepthCut ur)
          case resolveUnit [a, b] of
            Left _ -> check ref "resolve A<->B" False
            Right ru -> do
              check ref "resolve A<->B" True
              checkEq ref "module count" 2 (length (ruModules ru))
              checkEq ref "constructor count" 9 (Map.size (ruCons ru))
              case typeSccGraph ru of
                Left _ -> check ref "type SCC is multi-file" False
                Right tg -> do
                  let sccs = sccsOf tg
                  checkEq ref "one type SCC" 1 (length sccs)
                  case sccs of
                    [members] -> checkEq ref "type SCC members"
                      (sort [("A", "Expr"), ("B", "Stmt")]) members
                    _ -> check ref "type SCC members" False
        Nothing -> return ()
    _ -> return ()
  where
    hashOf ur q = case Map.lookup q (urHashes ur) of
      Just h -> h
      Nothing -> "missing"

-- ------------------------------------------------------------ group 3: cyclic functions

testCyclicFunctions :: Counter -> IO ()
testCyclicFunctions ref = do
  me <- mustParse ref "Even.hs" fixtureEven
  mo <- mustParse ref "Odd.hs" fixtureOdd
  meo <- mustParse ref "EvenOdd.hs" fixtureEvenOdd
  case (me, mo, meo) of
    (Just e, Just o, Just eo) -> do
      mSplit <- mustCompile ref "Even<->Odd compiles without .hs-boot" 4 [e, o]
      mSingle <- mustCompile ref "EvenOdd single-file compiles" 4 [eo]
      case (mSplit, mSingle) of
        (Just split, Just single) -> do
          let hSplit = Map.lookup ("Even", "evenN") (urHashes split)
              hSingle = Map.lookup ("EvenOdd", "evenN") (urHashes single)
          checkEq ref "file-split H_sem invariance" hSingle hSplit
          check ref "hashes are 64 hex digits"
            (all (== 64) (map length (Map.elems (urHashes split))))
          checkEq ref "split value SCCs" 1 (urValueSccCount split)
          checkEq ref "single value SCCs" 1 (urValueSccCount single)
          checkEq ref "split cut depth" 1 (urDepthCut split)
        _ -> return ()
      -- Declaration order does not leak into the hash.
      let swapped = unlines
            [ "module EvenOdd (evenN, oddN) where"
            , "oddN :: Int -> Bool"
            , "oddN 0 = False"
            , "oddN n = evenN (n - 1)"
            , "evenN :: Int -> Bool"
            , "evenN 0 = True"
            , "evenN n = oddN (n - 1)"
            ]
      case parseModuleText "Swapped.hs" swapped of
        Left _ -> check ref "parse swapped" False
        Right mSwapped -> do
          check ref "parse swapped" True
          rSwapped <- compileUnit 4 [mSwapped]
          case (rSwapped, mSingle) of
            (Right urSwapped, Just single) ->
              checkEq ref "declaration-order invariance"
                (Map.lookup ("EvenOdd", "oddN") (urHashes single))
                (Map.lookup ("EvenOdd", "oddN") (urHashes urSwapped))
            _ -> check ref "declaration-order invariance" False
    _ -> return ()

-- ------------------------------------------------------------ group 4: legacy .hs-boot

testBootCompat :: Counter -> IO ()
testBootCompat ref = do
  me <- mustParse ref "Even.hs" fixtureEven
  mo <- mustParse ref "Odd.hs" fixtureOdd
  mw <- mustParse ref "Wrap.hs" fixtureWrap
  case (me, mo, mw) of
    (Just e, Just o, Just w) -> do
      let bootEven = "module Even where\nevenN :: Int -> Bool\n"
          bootOdd = "module Odd where\noddN :: Int -> Bool\n"
      case (parseBootText "Even.hs-boot" bootEven, parseBootText "Odd.hs-boot" bootOdd) of
        (Right be, Right bo) -> do
          check ref "parse matching boots" True
          rFree <- compileUnit 4 [e, o]
          rBoot <- compileUnitWithBoot 4 [e, o] [("Even", be), ("Odd", bo)]
          case (rFree, rBoot) of
            (Right free, Right withBoot) -> do
              check ref "matching boot compiles" True
              checkEq ref "boot-free H_sem identity"
                (Map.lookup ("Even", "evenN") (urHashes free))
                (Map.lookup ("Even", "evenN") (urHashes withBoot))
            _ -> check ref "matching boot compiles" False
          -- Mismatched boot signature is refused loudly.
          case parseBootText "Bad.hs-boot" "module Even where\nevenN :: Int -> Int\n" of
            Left _ -> check ref "parse mismatching boot" False
            Right bad -> mustFail ref "mismatched boot refused"
              (compileUnitWithBoot 4 [e, o] [("Even", bad)])
              ("mismatch" `isInfixOf`)
          -- Boot kind mismatch is refused loudly: @MyInt@ is a
          -- synonym in @Wrap@, not abstract data.
          case parseBootText "Kind.hs-boot" "module Wrap where\ndata MyInt\n" of
            Left _ -> check ref "parse kind-mismatch boot" False
            Right badKind -> mustFail ref "boot kind mismatch refused"
              (compileUnitWithBoot 4 [w] [("Wrap", badKind)])
              ("type synonym" `isInfixOf`)
          -- Unsigned boot signature is refused.
          let unsigned = "module Odd where\nunknownSig :: Int -> Int\n"
          case parseBootText "Unsigned.hs-boot" unsigned of
            Left _ -> check ref "parse unsigned boot" False
            Right un -> mustFail ref "unsigned boot refused"
              (compileUnitWithBoot 4 [e, o] [("Odd", un)])
              ("no implementation" `isInfixOf`)
        _ -> check ref "parse matching boots" False
    _ -> return ()

-- ------------------------------------------------------------ group 5: cut points

testCutPoints :: Counter -> IO ()
testCutPoints ref = do
  let srcSigned = chainFixture 32 True
      srcUnsigned = chainFixture 32 False
  case (parseModuleText "Chain.hs" srcSigned, parseModuleText "Chain.hs" srcUnsigned) of
    (Right mSigned, Right mUnsigned) -> do
      check ref "parse signed chain" True
      check ref "parse unsigned chain" True
      mRes <- mustCompile ref "signed chain compiles" 4 [mSigned]
      uRes <- mustCompile ref "unsigned chain compiles" 4 [mUnsigned]
      case (mRes, uRes) of
        (Just signed, Just unsigned) -> do
          checkEq ref "signed cut depth is 1" 1 (urDepthCut signed)
          checkEq ref "signed full depth is 32" 32 (urDepthFull signed)
          checkEq ref "unsigned cut depth is 32" 32 (urDepthCut unsigned)
          checkEq ref "unsigned full depth is 32" 32 (urDepthFull unsigned)
          checkEq ref "chain value SCCs" 32 (urValueSccCount signed)
          check ref "signed chain uses all workers" (urWorkersUsed signed == 4)
          -- Every link of the chain typechecks against its signature.
          checkEq ref "chain schemes solved" 32 (Map.size (urSchemes signed))
        _ -> return ()
    _ -> do
      check ref "parse signed chain" False
      check ref "parse unsigned chain" False

-- ------------------------------------------------------------ group 6: god module

testGodModule :: Counter -> IO ()
testGodModule ref = do
  case parseModuleText "God.hs" (godFixture 400) of
    Left _ -> check ref "parse god module" False
    Right mGod -> do
      check ref "parse god module" True
      r1 <- compileUnit 1 [mGod]
      r4 <- compileUnit 4 [mGod]
      case (r1, r4) of
        (Right ur1, Right ur4) -> do
          check ref "god module compiles" True
          checkEq ref "god shards into 400 SCCs" 400 (urValueSccCount ur4)
          checkEq ref "god cut depth is 1" 1 (urDepthCut ur4)
          checkEq ref "worker-count-invariant H_sem"
            (urHashes ur1) (urHashes ur4)
          checkEq ref "god schemes solved" 400 (Map.size (urSchemes ur4))
          check ref "god module uses all 4 workers" (urWorkersUsed ur4 == 4)
          check ref "god hashes are pairwise distinct"
            (let hs = Map.elems (urHashes ur4)
             in length (nub hs) == length hs)
        _ -> check ref "god module compiles" False

-- ------------------------------------------------------------ group 7: splice cone

testSpliceCone :: Counter -> IO ()
testSpliceCone ref = do
  let (src, helper, _site) = thFixture 47
  case parseModuleText "TH.hs" src of
    Left _ -> check ref "parse TH module" False
    Right mTH -> do
      check ref "parse TH module" True
      mRes <- mustCompile ref "TH module compiles" 4 [mTH]
      case mRes of
        Just ur -> do
          checkEq ref "TH value SCCs" 51 (urValueSccCount ur)
          case resolveUnit [mTH] of
            Left _ -> check ref "resolve TH module" False
            Right ru -> do
              check ref "resolve TH module" True
              let cone = spliceCone ru ("TH", helper)
              checkEq ref "splice cone is minimal (3 SCCs)" 3 (Set.size cone)
              checkEq ref "splice cone members"
                (Set.fromList [("TH", "helperA"), ("TH", "h1"), ("TH", "h2")]) cone
              let others = Set.fromList [("TH", "u" ++ show i) | i <- [1 .. 47 :: Int]]
              check ref "cone disjoint from independents"
                (Set.null (Set.intersection cone others))
              -- The splice site fences on the cone through the full
              -- graph, while independents share no dependency.
              let full = valueGraphFull ru
                  fence = case Map.lookup ("TH", "useSplice") full of
                    Just deps -> deps
                    Nothing -> []
              checkEq ref "fence edge is exactly the helper" [("TH", "helperA")] fence
              let cut = valueGraphCut ru
                  cutDeps = case Map.lookup ("TH", "useSplice") cut of
                    Just deps -> deps
                    Nothing -> []
              checkEq ref "splice edge survives the cut" [("TH", "helperA")] cutDeps
        Nothing -> return ()

-- ------------------------------------------------------------ group 8: classes

testClasses :: Counter -> IO ()
testClasses ref = do
  mCI <- mustParse ref "CI.hs" fixtureClass
  mW <- mustParse ref "Wrap.hs" fixtureWrap
  mL <- mustParse ref "ListT.hs" fixtureList
  mE <- mustParse ref "Exprs.hs" fixtureExprs
  case (mCI, mW, mL, mE) of
    (Just ci, Just w, Just l, Just e) -> do
      mur <- mustCompile ref "class+instance+use compiles" 4 [ci]
      case mur of
        Just ur -> do
          checkEq ref "class unit value SCCs" 3 (urValueSccCount ur)
          check ref "orphan-free class unit"
            (case resolveUnit [ci] of
              Right ru -> null (ruOrphanInstances ru)
              Left _ -> False)
        Nothing -> return ()
      mwRes <- mustCompile ref "newtype+synonym compiles" 4 [w]
      case mwRes of
        Just ur -> checkEq ref "wrap schemes" 2 (Map.size (urSchemes ur))
        Nothing -> return ()
      mlRes <- mustCompile ref "polymorphic list code compiles" 4 [l]
      case mlRes of
        Just ur -> checkEq ref "list schemes" 3 (Map.size (urSchemes ur))
        Nothing -> return ()
      meRes <- mustCompile ref "expression forms compile" 4 [e]
      case meRes of
        Just ur -> checkEq ref "expr schemes" 6 (Map.size (urSchemes ur))
        Nothing -> return ()
      -- Instance method with a wrong body type is refused.
      let badInst = unlines
            [ "module BadI (EqC(..)) where"
            , "class EqC a where"
            , "  eqC :: a -> a -> Bool"
            , "instance EqC Int where"
            , "  eqC x y = x"
            ]
      case parseModuleText "BadI.hs" badInst of
        Left _ -> check ref "parse bad instance" False
        Right mBad -> do
          check ref "parse bad instance" True
          mustFail ref "ill-typed instance method refused"
            (compileUnit 4 [mBad])
            ("mismatch" `isInfixOf`)
      -- A use at a type with no instance is refused loudly.
      let noInst = unlines
            [ "module NoI (EqC(..), bad) where"
            , "class EqC a where"
            , "  eqC :: a -> a -> Bool"
            , "bad :: Int -> Int -> Bool"
            , "bad x y = eqC x y"
            ]
      case parseModuleText "NoI.hs" noInst of
        Left _ -> check ref "parse no-instance use" False
        Right mNo -> do
          check ref "parse no-instance use" True
          mustFail ref "missing instance refused"
            (compileUnit 4 [mNo])
            ("no instance" `isInfixOf`)
      -- Two instances make method use ambiguous (loud refusal).
      let twoInst = unlines
            [ "module TwoI (EqC(..), bad) where"
            , "class EqC a where"
            , "  eqC :: a -> a -> Bool"
            , "instance EqC Int where"
            , "  eqC x y = x == y"
            , "instance EqC Bool where"
            , "  eqC x y = x"
            , "bad :: Int -> Int -> Bool"
            , "bad x y = eqC x y"
            ]
      case parseModuleText "TwoI.hs" twoInst of
        Left _ -> check ref "parse two-instance use" False
        Right mTwo -> do
          check ref "parse two-instance use" True
          mustFail ref "ambiguous method use refused"
            (compileUnit 4 [mTwo])
            ("ambiguous method use" `isInfixOf`)
    _ -> return ()

-- ------------------------------------------------------------ group 9: negatives

testNegatives :: Counter -> IO ()
testNegatives ref = do
  -- Private (unexported) symbol import is refused.
  let modA = "module A (pub) where\npub = 1\nsecret = 2\n"
      modB = "module B (useSecret) where\nimport A (secret)\nuseSecret = secret\n"
  case (parseModuleText "A.hs" modA, parseModuleText "B.hs" modB) of
    (Right a, Right b) -> do
      check ref "parse private-import pair" True
      mustFail ref "unexported-symbol import refused"
        (compileUnit 4 [a, b])
        ("not exported" `isInfixOf`)
    _ -> check ref "parse private-import pair" False
  -- Ambiguous import is refused.
  let modA2 = "module A2 (x) where\nx = 1\n"
      modB2 = "module B2 (x) where\nx = 2\n"
      modC2 = "module C2 (useX) where\nimport A2 (x)\nimport B2 (x)\nuseX = x\n"
  case (parseModuleText "A2.hs" modA2, parseModuleText "B2.hs" modB2,
        parseModuleText "C2.hs" modC2) of
    (Right a, Right b, Right c) -> do
      check ref "parse ambiguous-import trio" True
      mustFail ref "ambiguous import refused"
        (compileUnit 4 [a, b, c])
        ("ambiguous identifier" `isInfixOf`)
    _ -> check ref "parse ambiguous-import trio" False
  -- Type mismatch under an explicit cut-point signature fails the unit.
  let modF = "module F (f, g) where\nf :: Int -> Bool\nf x = x + 1\ng :: Bool\ng = f 1\n"
  case parseModuleText "F.hs" modF of
    Left _ -> check ref "parse mismatch fixture" False
    Right mF -> do
      check ref "parse mismatch fixture" True
      mustFail ref "signature mismatch refused"
        (compileUnit 4 [mF])
        ("mismatch" `isInfixOf`)
  -- Unknown identifier is refused.
  let modU = "module U (v) where\nv = y + 1\n"
  case parseModuleText "U.hs" modU of
    Left _ -> check ref "parse unknown-ident fixture" False
    Right mU -> do
      check ref "parse unknown-ident fixture" True
      mustFail ref "unknown identifier refused"
        (compileUnit 4 [mU])
        ("unknown identifier" `isInfixOf`)
  -- Unknown qualified name is refused.
  let modQ1 = "module Q1 (pub) where\npub = 1\n"
      modQ2 = "module Q2 (v) where\nimport Q1 (pub)\nv = Q1.secret\n"
  case (parseModuleText "Q1.hs" modQ1, parseModuleText "Q2.hs" modQ2) of
    (Right q1, Right q2) -> do
      check ref "parse unknown-qualified pair" True
      mustFail ref "unknown qualified name refused"
        (compileUnit 4 [q1, q2])
        ("unknown qualified name" `isInfixOf`)
    _ -> check ref "parse unknown-qualified pair" False
  -- Signature without a binding is refused.
  let modD = "module D (f) where\nf :: Int -> Int\n"
  case parseModuleText "D.hs" modD of
    Left _ -> check ref "parse dangling-sig fixture" False
    Right mD -> do
      check ref "parse dangling-sig fixture" True
      mustFail ref "signature without binding refused"
        (compileUnit 4 [mD])
        ("without binding" `isInfixOf`)
  -- Overlapping instances are refused deterministically.
  let modI1 = "module I1 (EqC(..)) where\nclass EqC a where\neqC :: a -> a -> Bool\n"
      modI2 = "module I2 where\nimport I1 (EqC(..))\ninstance EqC Int where\neqC x y = x == y\n"
      modI3 = "module I3 where\nimport I1 (EqC(..))\ninstance EqC Int where\neqC x y = y == x\n"
  case (parseModuleText "I1.hs" modI1, parseModuleText "I2.hs" modI2,
        parseModuleText "I3.hs" modI3) of
    (Right i1, Right i2, Right i3) -> do
      check ref "parse overlap trio" True
      mustFail ref "overlapping instances refused"
        (compileUnit 4 [i1, i2, i3])
        ("overlapping instances" `isInfixOf`)
    _ -> check ref "parse overlap trio" False
  -- Duplicate module names are refused.
  let modDup = "module Dup where\nv = 1\n"
  case (parseModuleText "Dup.hs" modDup, parseModuleText "Dup.hs" modDup) of
    (Right d1, Right d2) -> do
      check ref "parse duplicate modules" True
      mustFail ref "duplicate modules refused"
        (compileUnit 4 [d1, d2])
        ("duplicate modules" `isInfixOf`)
    _ -> check ref "parse duplicate modules" False
  -- Unknown class in an instance is refused.
  let modK = "module K where\ninstance Nope Int where\nfoo x = x\n"
  case parseModuleText "K.hs" modK of
    Left _ -> check ref "parse unknown-class fixture" False
    Right mK -> do
      check ref "parse unknown-class fixture" True
      mustFail ref "unknown class refused"
        (compileUnit 4 [mK])
        ("unknown class" `isInfixOf`)
  -- Orphan instances are recorded but not fatal.
  let modO1 = "module O1 (EqC(..)) where\nclass EqC a where\neqC :: a -> a -> Bool\n"
      modO2 = "module O2 where\nimport O1 (EqC(..))\ninstance EqC Int where\neqC x y = x == y\n"
  case (parseModuleText "O1.hs" modO1, parseModuleText "O2.hs" modO2) of
    (Right o1, Right o2) -> do
      check ref "parse orphan pair" True
      case resolveUnit [o1, o2] of
        Left _ -> check ref "orphan instance resolves" False
        Right ru -> do
          check ref "orphan instance resolves" True
          checkEq ref "one orphan recorded" 1 (length (ruOrphanInstances ru))
      mOrphan <- mustCompile ref "orphan instance still compiles" 4 [o1, o2]
      case mOrphan of
        Just _ -> check ref "orphan unit checked" True
        Nothing -> return ()
    _ -> check ref "parse orphan pair" False
  -- SOURCE imports and qualified aliases compile cyclic code.
  let modS1 = "module S1 (f) where\nimport {-# SOURCE #-} S2 (g)\nimport qualified S2 as Q\nf :: Int -> Int\nf x = g x + Q.g x\n"
      modS2 = "module S2 (g) where\nimport {-# SOURCE #-} S1 (f)\nf2 :: Int -> Int\nf2 x = x\ng :: Int -> Int\ng x = f2 x + 1\n"
  case (parseModuleText "S1.hs" modS1, parseModuleText "S2.hs" modS2) of
    (Right s1, Right s2) -> do
      check ref "parse SOURCE pair" True
      mSrc <- mustCompile ref "SOURCE+alias cycle compiles" 4 [s1, s2]
      case mSrc of
        Just ur -> checkEq ref "SOURCE pair schemes" 3 (Map.size (urSchemes ur))
        Nothing -> return ()
    _ -> check ref "parse SOURCE pair" False
  -- Re-exports resolve to the original binding.
  let modR1 = "module R1 (pub) where\npub = 41\n"
      modR2 = "module R2 (module R1) where\nimport R1 (pub)\n"
      modR3 = "module R3 (v) where\nimport R2 (pub)\nv = pub + 1\n"
  case (parseModuleText "R1.hs" modR1, parseModuleText "R2.hs" modR2,
        parseModuleText "R3.hs" modR3) of
    (Right r1, Right r2, Right r3) -> do
      check ref "parse re-export trio" True
      mRe <- mustCompile ref "re-export resolves to origin" 4 [r1, r2, r3]
      case mRe of
        Just ur -> checkEq ref "re-export schemes" 2 (Map.size (urSchemes ur))
        Nothing -> return ()
    _ -> check ref "parse re-export trio" False

-- ------------------------------------------------------------ group 10: tri-cluster
--
-- Three-way mutual value recursion pins the N>2 cut-point contract.
-- See Note [Tri-cluster cut points] in 'DeclSccGraph'.

testTriCluster :: Counter -> IO ()
testTriCluster ref = do
  mS <- mustParse ref "Tri.hs" fixtureTri
  mU <- mustParse ref "TriU.hs" fixtureTriU
  case (mS, mU) of
    (Just s, Just u) -> do
      mSigned <- mustCompile ref "signed tri-cluster compiles" 4 [s]
      mUnsigned <- mustCompile ref "unsigned tri-cluster compiles" 4 [u]
      case (mSigned, mUnsigned) of
        (Just signed, Just unsigned) -> do
          checkEq ref "tri schemes solved" 3 (Map.size (urSchemes signed))
          checkEq ref "tri unsigned schemes solved" 3 (Map.size (urSchemes unsigned))
          check ref "tri SCC shares one H_sem"
            (let hs = Map.elems (urHashes signed)
             in length hs == 3 && length (nub hs) == 1)
          check ref "signed tri uses 3 workers" (urWorkersUsed signed == 3)
          check ref "unsigned tri uses 1 worker" (urWorkersUsed unsigned == 1)
          case resolveUnit [s] of
            Left _ -> check ref "resolve signed tri" False
            Right ru -> do
              check ref "resolve signed tri" True
              checkEq ref "signed tri cut SCCs" 3 (length (sccsOf (valueGraphCut ru)))
              checkEq ref "signed tri full SCCs" 1 (length (sccsOf (valueGraphFull ru)))
              checkEq ref "signed tri cut depth" 1 (condensationDepth (valueGraphCut ru))
          case resolveUnit [u] of
            Left _ -> check ref "resolve unsigned tri" False
            Right ru -> do
              check ref "resolve unsigned tri" True
              -- Regression: the unsigned cycle must stay whole in the
              -- cut graph, so inference sees the full mutually
              -- recursive group in one wave instead of fragments that
              -- only solve together.
              checkEq ref "unsigned tri stays one cut SCC" 1 (length (sccsOf (valueGraphCut ru)))
        _ -> return ()
    _ -> return ()
  -- An unbound identifier inside a retained unsigned cycle fails
  -- closed instead of hanging the wave.
  let modTB = "module TriBad (f, g, h) where\nf x = g x + 1\ng x = h x + 1\nh x = zzz x + 1\n"
  mB <- mustParse ref "TriBad.hs" modTB
  case mB of
    Just b -> mustFail ref "unknown identifier in unsigned cycle refused"
      (compileUnit 4 [b])
      ("unknown identifier" `isInfixOf`)
    Nothing -> return ()
