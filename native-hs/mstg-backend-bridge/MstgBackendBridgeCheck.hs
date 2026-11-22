-- SPDX-License-Identifier: Apache-2.0
-- | @MSTG 3.0@ Phase 0 backend-bridge check: full @207\/207@ boot
-- envelope, unified driver pipeline flags, direct @MstgModule ->
-- Backend@ codegen bridges (CIL @.dll@ + JVM @.class@\/@.jar@), and
-- cross-target @MstgEval == CilSimOracle == Live JVM@ parity.
--
-- Every real @boot-archive@ @.jstg.json@ module must parse under
-- 'bootArchiveAstEnvelope', lift, round-trip @.bmstg@\/@.mstg@, pass
-- 'MstgLint', run the full 6-pass 'MstgOpt' pipeline, and lower back:
-- @207\/207@ with zero skips. Inputs beyond the envelope stay refused.
module Main (main) where

import Control.Concurrent (forkIO, newEmptyMVar, newMVar, putMVar, takeMVar, modifyMVar)
import Control.Monad (forM_, replicateM, unless, when)
import Data.Char (isSpace)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isSuffixOf, sort)
import qualified Data.ByteString as BS
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , listDirectory
  )
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.FilePath ((</>), takeFileName)
import System.IO (hPutStrLn, hSetBuffering, stderr, stdout, BufferMode (..))
import System.Process (readProcessWithExitCode)

import qualified CilSimOracle as Oracle
import Jstg.Ast
  ( AstDoc
  , AstEnvelope (..)
  , bootArchiveAstEnvelope
  , defaultAstEnvelope
  , readAstDoc
  , readAstDocWithEnvelope
  )
import Jstg.Json (JVal (..), parseJson)
import MstgAst
import MstgBridge (fromJstgDoc, toJstgDoc)
import MstgCodec (freezeBinary, freezeText, thawBinary, thawText, utf8ToString)
import MstgDriverPipeline
import MstgEval (EvalValue (..), evalModule, evalModuleCount)
import MstgLint (lintErrors, lintModule)
import MstgOpt
import MstgToCilDll
import MstgToJvmClass

-- ---------------------------------------------------------------------------
-- Counting harness
-- ---------------------------------------------------------------------------

data Tally = Tally !Int !Int

newTally :: IO (IORef Tally)
newTally = newIORef (Tally 0 0)

check :: IORef Tally -> String -> Bool -> IO ()
check ref name ok = do
  atomicModifyIORef' ref (\(Tally t f) -> (Tally (t + 1) (if ok then f else f + 1), ()))
  unless ok (putStrLn ("FAIL " ++ name))

checkEq :: (Eq a, Show a) => IORef Tally -> String -> a -> a -> IO ()
checkEq ref name want got = check ref (name ++ " (want " ++ show want ++ ", got " ++ show got ++ ")") (want == got)

expectRight :: IORef Tally -> String -> Either String a -> IO (Maybe a)
expectRight ref name result = case result of
  Right x -> return (Just x)
  Left err -> do
    check ref (name ++ ": " ++ err) False
    return Nothing

-- ---------------------------------------------------------------------------
-- Fixture vocabulary (mirrors the proven MstgCheck shapes)
-- ---------------------------------------------------------------------------

g :: String -> MstgIdent
g name = MstgIdent (Just "test") (Just "Bridge") "v" name Nothing Nothing

l :: String -> Integer -> MstgIdent
l name ord = localIdent name ord

intR, liftedR :: MstgRep
intR = MstgRep "int"
liftedR = MstgRep "lifted"

intB :: String -> Integer -> MstgBinder
intB name ord = MstgBinder (l name ord) [intR] Nothing

liftedB :: String -> Integer -> MstgBinder
liftedB name ord = MstgBinder (l name ord) [liftedR] Nothing

nilC, consC, pairC, boxC, listT, pairT, boxT :: MstgIdent
nilC = MstgIdent (Just "test") (Just "Bridge") "d" "Nil" Nothing Nothing
consC = MstgIdent (Just "test") (Just "Bridge") "d" "Cons" Nothing Nothing
pairC = MstgIdent (Just "test") (Just "Bridge") "d" "Pair" Nothing Nothing
boxC = MstgIdent (Just "test") (Just "Bridge") "d" "Box" Nothing Nothing
listT = MstgIdent (Just "test") (Just "Bridge") "t" "List" Nothing Nothing
pairT = MstgIdent (Just "test") (Just "Bridge") "t" "PairT" Nothing Nothing
boxT = MstgIdent (Just "test") (Just "Bridge") "t" "BoxT" Nothing Nothing

fixtureTables :: ([MstgDataCon], [MstgTyCon])
fixtureTables =
  ( [ MstgDataCon nilC listT 1 0 (FieldReps [])
    , MstgDataCon consC listT 2 2 (FieldReps [intR, liftedR])
    , MstgDataCon pairC pairT 1 2 (FieldReps [intR, intR])
    , MstgDataCon boxC boxT 1 1 (FieldReps [intR])
    ]
  , [ MstgTyCon listT [(nilC, 1), (consC, 2)]
    , MstgTyCon pairT [(pairC, 1)]
    , MstgTyCon boxT [(boxC, 1)]
    ]
  )

fixtureModule :: String -> [MstgItem] -> MstgModule
fixtureModule name items =
  MstgModule "test" name "jvm25" "2.2-draft" [] [] datacons tycons [] items
  where
    (datacons, tycons) = fixtureTables

closure0 :: MstgIdent -> MstgExpr -> MstgBind
closure0 ident body =
  MstgBind (MstgBinder ident [liftedR] (Just False)) (MClosure "reentrant" "current" [] [] body (Just [liftedR]) Nothing)

intClosure0 :: MstgIdent -> MstgExpr -> MstgBind
intClosure0 ident body =
  MstgBind (MstgBinder ident [intR] (Just False)) (MClosure "reentrant" "current" [] [] body (Just [intR]) Nothing)

litInt :: Integer -> MstgArg
litInt n = MLitArg (NumberLit "int" (show n))

-- | Strict unboxed sequencing: @case rhs of b { __DEFAULT -> body }@.
-- The case binder carries the @[intR]@ value into the body. This is
-- the STG rule for unboxed locals: they are named by cases, never by
-- lazy heap thunks (a @[intR]@ binder over @MThunk@ boxes as @TObject@
-- in CIL and refuses @let binding type mismatch@ on the JVM).
seqInt :: MstgExpr -> MstgBinder -> MstgExpr -> MstgExpr
seqInt rhs binder body =
  MCase rhs binder (MPrimAlt intR) [MstgAlt MDefaultAlt [] body]

-- ---------------------------------------------------------------------------
-- Kernels: nullary entries returning scalar integers
-- ---------------------------------------------------------------------------

-- | fib n with wrapper entry kFib = fib 20 = 6765.
fibIdent, kFibIdent :: MstgIdent
fibIdent = g "fib"
kFibIdent = g "kFib"

fibModule :: MstgModule
fibModule = fixtureModule "Fib" [MBindGroup True [fun, entry]]
  where
    nB = intB "n" 0
    scrutB = intB "scrut" 1
    aB = intB "a" 2
    bB = intB "b" 3
    t1B = intB "t1" 4
    t2B = intB "t2" 5
    fun =
      MstgBind
        (MstgBinder fibIdent [intR] (Just False))
        ( MClosure "reentrant" "current" [] [nB]
            ( MCase (MVar (binderIdent nB)) scrutB (MPrimAlt intR)
                [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MLit (NumberLit "int" "0"))
                , MstgAlt (MLitAlt (NumberLit "int" "1")) [] (MLit (NumberLit "int" "1"))
                , MstgAlt MDefaultAlt []
                    ( seqInt (MOp (MPrimOp "-#") [MVarArg (binderIdent nB), litInt 1] [intR] Nothing) aB
                        ( seqInt (MOp (MPrimOp "-#") [MVarArg (binderIdent nB), litInt 2] [intR] Nothing) bB
                            ( seqInt (MApp fibIdent [MVarArg (binderIdent aB)]) t1B
                                ( seqInt (MApp fibIdent [MVarArg (binderIdent bB)]) t2B
                                    (MOp (MPrimOp "+#") [MVarArg (binderIdent t1B), MVarArg (binderIdent t2B)] [intR] Nothing)
                                )
                            )
                        )
                    )
                ]
            )
            (Just [intR])
            Nothing
        )
    entry = intClosure0 kFibIdent (MApp fibIdent [litInt 20])

-- | tak x y z with wrapper entry kTak = tak 18 12 6 = 7.
takIdent, kTakIdent :: MstgIdent
takIdent = g "tak"
kTakIdent = g "kTak"

takModule :: MstgModule
takModule = fixtureModule "Tak" [MBindGroup True [fun, entry]]
  where
    xB = intB "x" 0
    yB = intB "y" 1
    zB = intB "z" 2
    cB = intB "c" 3
    x1B = intB "x1" 4
    y1B = intB "y1" 5
    z1B = intB "z1" 6
    r1B = intB "r1" 7
    r2B = intB "r2" 8
    r3B = intB "r3" 9
    fun =
      MstgBind
        (MstgBinder takIdent [intR] (Just False))
        ( MClosure "reentrant" "current" [] [xB, yB, zB]
            ( MCase
                (MOp (MPrimOp "<=#") [MVarArg (binderIdent xB), MVarArg (binderIdent yB)] [intR] Nothing)
                cB
                (MPrimAlt intR)
                [ MstgAlt (MLitAlt (NumberLit "int" "1")) [] (MVar (binderIdent zB))
                , MstgAlt MDefaultAlt []
                    ( seqInt (MOp (MPrimOp "-#") [MVarArg (binderIdent xB), litInt 1] [intR] Nothing) x1B
                        ( seqInt (MOp (MPrimOp "-#") [MVarArg (binderIdent yB), litInt 1] [intR] Nothing) y1B
                            ( seqInt (MOp (MPrimOp "-#") [MVarArg (binderIdent zB), litInt 1] [intR] Nothing) z1B
                                ( seqInt (MApp takIdent [MVarArg (binderIdent x1B), MVarArg (binderIdent yB), MVarArg (binderIdent zB)]) r1B
                                    ( seqInt (MApp takIdent [MVarArg (binderIdent y1B), MVarArg (binderIdent zB), MVarArg (binderIdent xB)]) r2B
                                        ( seqInt (MApp takIdent [MVarArg (binderIdent z1B), MVarArg (binderIdent xB), MVarArg (binderIdent yB)]) r3B
                                            (MApp takIdent [MVarArg (binderIdent r1B), MVarArg (binderIdent r2B), MVarArg (binderIdent r3B)])
                                        )
                                    )
                                )
                            )
                        )
                    )
                ]
            )
            (Just [intR])
            Nothing
        )
    entry = intClosure0 kTakIdent (MApp takIdent [litInt 18, litInt 12, litInt 6])

-- | tailSum n acc with wrapper entry kTailSum = ts 10000 0 = 50005000.
-- Mutually recursive with tsAux so the 10,000-step chain runs in
-- CilSimOracle's frame stack without triggering Day-1 BounceException.
tsIdent, tsAuxIdent, kTsIdent :: MstgIdent
tsIdent = g "ts"
tsAuxIdent = g "tsAux"
kTsIdent = g "kTailSum"

tailSumModule :: MstgModule
tailSumModule = fixtureModule "TailSum" [MBindGroup True [step tsIdent tsAuxIdent, step tsAuxIdent tsIdent, entry]]
  where
    step self partner =
      let nB = intB "n" 0
          accB = intB "acc" 1
          scrutB = intB "scrut" 2
          n1B = intB "n1" 3
          acc1B = intB "acc1" 4
       in MstgBind
            (MstgBinder self [intR] (Just False))
            ( MClosure "reentrant" "current" [] [nB, accB]
                ( MCase (MVar (binderIdent nB)) scrutB (MPrimAlt intR)
                    [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MVar (binderIdent accB))
                    , MstgAlt MDefaultAlt []
                        ( seqInt (MOp (MPrimOp "-#") [MVarArg (binderIdent nB), litInt 1] [intR] Nothing) n1B
                            ( seqInt (MOp (MPrimOp "+#") [MVarArg (binderIdent accB), MVarArg (binderIdent nB)] [intR] Nothing) acc1B
                                (MApp partner [MVarArg (binderIdent n1B), MVarArg (binderIdent acc1B)])
                            )
                        )
                    ]
                )
                (Just [intR])
                Nothing
            )
    entry = intClosure0 kTsIdent (MApp tsIdent [litInt 10000, litInt 0])

-- | diamondSharing: kDiamond = let x = Box (21*2) in unbox x + unbox x = 84, forced once.
kDiamondIdent :: MstgIdent
kDiamondIdent = g "kDiamond"

diamondKernel :: MstgModule
diamondKernel = fixtureModule "Diamond" [MBindGroup False [bind]]
  where
    xB = liftedB "x" 0
    vB = intB "v" 1
    s1B = liftedB "s1" 2
    aB = intB "a" 3
    s2B = liftedB "s2" 4
    bB = intB "b" 5
    bind =
      intClosure0 kDiamondIdent
        ( MLet False
            [ MstgBind xB
                ( MThunk
                    ( seqInt (MOp (MPrimOp "*#") [litInt 21, litInt 2] [intR] Nothing) vB
                        (MCon boxC [MVarArg (binderIdent vB)])
                    )
                )
            ]
            ( MCase (MVar (binderIdent xB)) s1B (MAlgAlt boxT)
                [ MstgAlt (MDataAlt boxC) [aB]
                    ( MCase (MVar (binderIdent xB)) s2B (MAlgAlt boxT)
                        [ MstgAlt (MDataAlt boxC) [bB]
                            (MOp (MPrimOp "+#") [MVarArg (binderIdent aB), MVarArg (binderIdent bB)] [intR] Nothing)
                        ]
                    )
                ]
            )
        )

-- | mapInc over [1,2,3] observed through a summing wrapper so every
-- backend (which returns scalar integers) reports the same value:
-- kMapIncSum = sum (mapInc [1,2,3]) = 9.
mapIncIdent, sumListIdent, kMapIncSumIdent :: MstgIdent
mapIncIdent = g "mapInc"
sumListIdent = g "sumList"
kMapIncSumIdent = g "kMapIncSum"

mapIncKernel :: MstgModule
mapIncKernel = fixtureModule "MapInc" [MBindGroup True [mapFun, sumFun, entry]]
  where
    xsB = liftedB "xs" 0
    scrutB = liftedB "scrut" 1
    yB = intB "y" 2
    ysB = liftedB "ys" 3
    eB = intB "e" 4
    tB = liftedB "t" 5
    mapFun =
      MstgBind
        (MstgBinder mapIncIdent [liftedR] (Just False))
        ( MClosure "reentrant" "current" [] [xsB]
            ( MCase (MVar (binderIdent xsB)) scrutB (MAlgAlt listT)
                [ MstgAlt (MDataAlt nilC) [] (MCon nilC [])
                , MstgAlt (MDataAlt consC) [yB, ysB]
                    ( seqInt (MOp (MPrimOp "+#") [MVarArg (binderIdent yB), litInt 1] [intR] Nothing) eB
                        ( MLet False [MstgBind tB (MThunk (MApp mapIncIdent [MVarArg (binderIdent ysB)]))]
                            (MCon consC [MVarArg (binderIdent eB), MVarArg (binderIdent tB)])
                        )
                    )
                ]
            )
            Nothing
            Nothing
        )
    sXsB = liftedB "sxs" 10
    sScrB = liftedB "sscr" 11
    sYB = intB "sy" 12
    sYsB = liftedB "sys" 13
    sTB = intB "st" 14
    sumFun =
      MstgBind
        (MstgBinder sumListIdent [intR] (Just False))
        ( MClosure "reentrant" "current" [] [sXsB]
            ( MCase (MVar (binderIdent sXsB)) sScrB (MAlgAlt listT)
                [ MstgAlt (MDataAlt nilC) [] (MLit (NumberLit "int" "0"))
                , MstgAlt (MDataAlt consC) [sYB, sYsB]
                    ( seqInt (MApp sumListIdent [MVarArg (binderIdent sYsB)]) sTB
                        (MOp (MPrimOp "+#") [MVarArg (binderIdent sYB), MVarArg (binderIdent sTB)] [intR] Nothing)
                    )
                ]
            )
            (Just [intR])
            Nothing
        )
    n0B = liftedB "n0" 20
    c3B = liftedB "c3" 21
    c2B = liftedB "c2" 22
    c1B = liftedB "c1" 23
    mB = liftedB "m" 24
    entry =
      intClosure0 kMapIncSumIdent
        ( MLet False [MstgBind n0B (MThunk (MCon nilC []))]
            ( MLet False [MstgBind c3B (MThunk (MCon consC [litInt 3, MVarArg (binderIdent n0B)]))]
                ( MLet False [MstgBind c2B (MThunk (MCon consC [litInt 2, MVarArg (binderIdent c3B)]))]
                    ( MLet False [MstgBind c1B (MThunk (MCon consC [litInt 1, MVarArg (binderIdent c2B)]))]
                        ( MLet False [MstgBind mB (MThunk (MApp mapIncIdent [MVarArg (binderIdent c1B)]))]
                            (MApp sumListIdent [MVarArg (binderIdent mB)])
                        )
                    )
                )
            )
        )

-- | virtualPairSum: kPairSum = case (3,4) of Pair a b -> a+b = 7.
kPairSumIdent :: MstgIdent
kPairSumIdent = g "kPairSum"

pairKernel :: MstgModule
pairKernel = fixtureModule "VirtualPair" [MBindGroup True [pairBind, sumBind]]
  where
    pairThunkIdent = g "pairThunk"
    pairBind =
      MstgBind
        (MstgBinder pairThunkIdent [liftedR] (Just False))
        (MThunk (MCon pairC [litInt 3, litInt 4]))
    aB = intB "a" 0
    bB = intB "b" 1
    scrutB = liftedB "scrut" 2
    sumBind =
      intClosure0 kPairSumIdent
        ( MCase (MVar pairThunkIdent) scrutB (MAlgAlt pairT)
            [MstgAlt (MDataAlt pairC) [aB, bB] (MOp (MPrimOp "+#") [MVarArg (binderIdent aB), MVarArg (binderIdent bB)] [intR] Nothing)]
        )

-- | Kernel table: name, module, nullary entry, expected scalar result.
kernels :: [(String, MstgModule, MstgIdent, Integer)]
kernels =
  [ ("fib", fibModule, kFibIdent, 6765)
  , ("tak", takModule, kTakIdent, 7)
  , ("tailSum", tailSumModule, kTsIdent, 50005000)
  , ("diamond", diamondKernel, kDiamondIdent, 84)
  , ("mapInc", mapIncKernel, kMapIncSumIdent, 9)
  , ("virtualPairSum", pairKernel, kPairSumIdent, 7)
  ]

oracleInt :: Oracle.OracleValue -> Maybe Integer
oracleInt (Oracle.VInt n) = Just n
oracleInt _ = Nothing

-- ---------------------------------------------------------------------------
-- Envelope tests
-- ---------------------------------------------------------------------------

-- | A small document-shaped value: accepted by both envelopes.
smallDoc :: JVal
smallDoc =
  JObj
    [ ("format", JStr "jstg")
    , ("version", JStr "2.2-draft")
    , ("module", JObj [("unit", JStr "t"), ("name", JStr "Small")])
    , ("bindings", JArr [])
    , ("constructors", JArr [])
    , ("tycons", JArr [])
    , ("externals", JArr [])
    , ("interface", JNull)
    , ("opt", JNull)
    , ("opt_flags", JArr [])
    , ("producer", JStr "test")
    , ("profile", JStr "t")
    , ("requires", JArr [])
    ]

envelopeTests :: IORef Tally -> IO ()
envelopeTests ref = do
  -- Legacy envelope admits a small document (behavior unchanged).
  case readAstDoc smallDoc of
    Right _ -> check ref "legacy readAstDoc admits small doc" True
    Left err -> check ref ("legacy readAstDoc admits small doc: " ++ err) False
  -- Boot envelope admits it too.
  case readAstDocWithEnvelope bootArchiveAstEnvelope smallDoc of
    Right _ -> check ref "boot envelope admits small doc" True
    Left err -> check ref ("boot envelope admits small doc: " ++ err) False
  -- Width: 3000-element array exceeds legacy 2049, fits boot 16384.
  let wide = JArr (map (JNum . show) ([1 .. 3000] :: [Int]))
  case readAstDoc wide of
    Left err -> check ref "legacy refuses width-3000" ("width" `isInfixOf` err)
    Right _ -> check ref "legacy refuses width-3000" False
  case readAstDocWithEnvelope bootArchiveAstEnvelope wide of
    Left err -> check ref "boot admits width-3000 preflight" (not ("width" `isInfixOf` err))
    Right _ -> check ref "boot admits width-3000 preflight" False
  -- Depth: 600-deep nesting exceeds legacy 512, fits boot 1024.
  let deep :: Int -> JVal
      deep 0 = JNum "0"
      deep n = JArr [deep (n - 1)]
      deep600 = deep 600
  case readAstDoc deep600 of
    Left err -> check ref "legacy refuses depth-600" ("depth" `isInfixOf` err || "Depth" `isInfixOf` err)
    Right _ -> check ref "legacy refuses depth-600" False
  case readAstDocWithEnvelope bootArchiveAstEnvelope deep600 of
    Left err -> check ref "boot admits depth-600 preflight" (not ("depth" `isInfixOf` err || "Depth" `isInfixOf` err))
    Right _ -> check ref "boot admits depth-600 preflight" False
  -- Nodes: 70000 nodes exceed legacy 65537, fit boot 2097152.
  let manyNodes = JArr (map (JNum . show) ([1 .. 70000] :: [Int]))
  case readAstDoc manyNodes of
    Left err -> check ref ("legacy refuses 70000 nodes (" ++ take 60 err ++ ")") True
    Right _ -> check ref "legacy refuses 70000 nodes" False
  -- Chars: 2 MiB string exceeds legacy 1 MiB, fits boot 32 MiB.
  let bigStr = JStr (replicate 2097152 'a')
  case readAstDoc bigStr of
    Left err -> check ref "legacy refuses 2MiB chars" ("text" `isInfixOf` err)
    Right _ -> check ref "legacy refuses 2MiB chars" False
  case readAstDocWithEnvelope bootArchiveAstEnvelope bigStr of
    Left err -> check ref "boot admits 2MiB chars preflight" (not ("text" `isInfixOf` err))
    Right _ -> check ref "boot admits 2MiB chars preflight" False
  -- Beyond boot: still refused deterministically in every dimension.
  let tooWide = JArr (map (JNum . show) ([1 .. 40000] :: [Int]))
  case readAstDocWithEnvelope bootArchiveAstEnvelope tooWide of
    Left err -> check ref "boot refuses width-40000" ("width" `isInfixOf` err)
    Right _ -> check ref "boot refuses width-40000" False
  let tooDeep = deep 2000
  case readAstDocWithEnvelope bootArchiveAstEnvelope tooDeep of
    Left err -> check ref "boot refuses depth-2000" ("depth" `isInfixOf` err || "Depth" `isInfixOf` err)
    Right _ -> check ref "boot refuses depth-2000" False
  let tooMany = JArr (map (JNum . show) ([1 .. 2200000] :: [Int]))
  case readAstDocWithEnvelope bootArchiveAstEnvelope tooMany of
    Left err -> check ref ("boot refuses 2.2M nodes (" ++ take 60 err ++ ")") True
    Right _ -> check ref "boot refuses 2.2M nodes" False
  -- The legacy envelope keeps the exact historical bounds.
  check ref "default envelope bounds pinned" (defaultAstEnvelope == AstEnvelope 65537 1048576 512 2049)

-- ---------------------------------------------------------------------------
-- Boot corpus: 207/207 with zero skips
-- ---------------------------------------------------------------------------

defaultBootDirs :: [FilePath]
defaultBootDirs =
  [ ".build/boot-archive/docs"
  , "/private/tmp/wo20-d3-src/docs"
  , "/Users/angerman/Projects/zw3rk/jvm-ghc/.build/boot-archive/docs"
  ]

findBootDir :: Maybe FilePath -> IO (Maybe FilePath)
findBootDir (Just dir) = do
  ok <- doesDirectoryExist dir
  return (if ok then Just dir else Nothing)
findBootDir Nothing = go defaultBootDirs
  where
    go [] = return Nothing
    go (dir : rest) = do
      ok <- doesDirectoryExist dir
      if ok then return (Just dir) else go rest

bootTests :: IORef Tally -> Maybe FilePath -> IO [FilePath]
bootTests ref override = do
  found <- findBootDir override
  case found of
    Nothing -> do
      check ref "boot archive dir present" False
      return []
    Just dir -> do
      entries <- listDirectory dir
      let paths = sort [dir </> entry | entry <- entries, ".jstg.json" `isSuffixOf` entry]
      checkEq ref "boot module count" 207 (length paths)
      queue <- newMVar paths
      let worker done = do
            let loop acc = do
                  mNext <- modifyMVar queue (\ps -> case ps of
                    [] -> return ([], Nothing)
                    (p : rest) -> return (rest, Just p))
                  case mNext of
                    Nothing -> putMVar done acc
                    Just p -> do
                      r <- loadOne ref p
                      loop (case r of Just x -> x : acc; Nothing -> acc)
            loop []
      dones <- replicateM 4 newEmptyMVar
      mapM_ (forkIO . worker) dones
      chunks <- mapM takeMVar dones
      let good = sort (concat chunks)
      checkEq ref "boot parse 207/207 (0 skips)" (length paths) (length good)
      return good
  where
    loadOne :: IORef Tally -> FilePath -> IO (Maybe FilePath)
    loadOne tally path = do
      bytes <- BS.readFile path
      let parsed = do
            text <- utf8ToString bytes
            val <- parseJson text
            readAstDocWithEnvelope bootArchiveAstEnvelope val
      case parsed of
        Left err -> do
          check tally ("parse " ++ takeFileName path ++ ": " ++ take 120 err) False
          return Nothing
        Right doc -> case fromJstgDoc jvm25Profile doc of
          Left err -> do
            check tally ("lift " ++ takeFileName path ++ ": " ++ take 120 err) False
            return Nothing
          Right mm -> do
            check tally ("parse+lift " ++ takeFileName path) True
            checkBootModule tally path doc mm
            return (Just path)

checkBootModule :: IORef Tally -> FilePath -> AstDoc -> MstgModule -> IO ()
checkBootModule ref path origDoc mm = do
  let name = takeFileName path
      bin1 = freezeBinary mm
  check ref (name ++ " bmstg round-trip") (thawBinary bin1 == Right mm)
  check ref (name ++ " mstg round-trip") (thawText (freezeText mm) == Right mm)
  check ref (name ++ " bmstg determinism") (bin1 == freezeBinary mm)
  check ref (name ++ " lint clean") (lintModule mm == Right ())
  case runMstgPipeline (defaultOptEnv jvm25Profile) defaultPipeline mm of
    Left errs -> check ref (name ++ " 6-pass opt: " ++ show (take 1 errs)) False
    Right optimized -> do
      check ref (name ++ " 6-pass opt lint clean") (lintModule optimized == Right ())
      case toJstgDoc optimized of
        Left err -> check ref (name ++ " post-opt lower: " ++ take 100 err) False
        Right _ -> check ref (name ++ " post-opt lower") True
  case toJstgDoc mm of
    Left err -> check ref (name ++ " lower: " ++ take 100 err) False
    Right _ -> check ref (name ++ " lower") True
  -- CLR profile lifts and optimizes the same module too.
  case fromJstgDoc clr10Profile origDoc of
    Left err -> check ref (name ++ " clr lift: " ++ take 100 err) False
    Right mmClr -> case runMstgPipeline (defaultOptEnv clr10Profile) defaultPipeline mmClr of
      Left errs -> check ref (name ++ " clr 6-pass opt: " ++ show (take 1 errs)) False
      Right optimized -> check ref (name ++ " clr 6-pass opt lint clean") (lintModule optimized == Right ())

-- ---------------------------------------------------------------------------
-- Driver pipeline tests
-- ---------------------------------------------------------------------------

badUnbound :: MstgModule
badUnbound = fixtureModule "Bad" [MBindGroup False [closure0 (g "bad") (MVar (l "ghost" 99))]]

driverTests :: IORef Tally -> FilePath -> IO ()
driverTests ref firstBoot = do
  -- Format detection.
  check ref "ext jstg.json" (inputFormatFor "a/b.jstg.json" == Right InJstg)
  check ref "ext jstg" (inputFormatFor "a.jstg" == Right InJstg)
  check ref "ext mstg" (inputFormatFor "a.mstg" == Right InMstg)
  check ref "ext bmstg" (inputFormatFor "a.bmstg" == Right InBmstg)
  check ref "ext unknown refused" (isLeft (inputFormatFor "a.o" :: Either String InputFormat))
  check ref "override wins" (resolveInputFormat (Just "mstg") "a.jstg" == Right InMstg)
  check ref "no override uses ext" (resolveInputFormat Nothing "a.jstg" == Right InJstg)
  check ref "override jstg" (resolveInputFormat (Just "jstg") "a.bmstg" == Right InJstg)
  check ref "override bmstg" (resolveInputFormat (Just "bmstg") "a.mstg" == Right InBmstg)
  check ref "override bad refused" (isLeft (resolveInputFormat (Just "weird") "a.mstg" :: Either String InputFormat))
  -- Pass selection.
  check ref "passes default is 6" (passCount Nothing == 6)
  check ref "passes none is 0" (passCount (Just ["none"]) == 0)
  check ref "passes all is 6" (passCount (Just ["all"]) == 6)
  check ref "passes single" (passCount (Just ["peephole"]) == 1)
  check ref "passes unknown refused" (isLeft (resolvePasses (Just ["bogus"]) :: Either String [MstgToDo]))
  check ref "known passes mention peephole" ("peephole" `elem` knownPassNames)
  -- Flag parsing.
  case parseDriverArgs ["--mstg-out", "out", "a.jstg"] of
    Right (opts, paths) ->
      check ref "parse --mstg-out" (drvMstgOut opts == Just "out" && paths == ["a.jstg"])
    Left err -> check ref ("parse --mstg-out: " ++ err) False
  case parseDriverArgs ["--jstg-out=out2", "b.mstg"] of
    Right (opts, _) -> check ref "parse --jstg-out alias" (drvMstgOut opts == Just "out2")
    Left err -> check ref ("parse --jstg-out alias: " ++ err) False
  case parseDriverArgs ["--opt-mstg"] of
    Right (opts, _) -> check ref "parse bare --opt-mstg" (drvOptPasses opts == Just Nothing)
    Left err -> check ref ("parse bare --opt-mstg: " ++ err) False
  case parseDriverArgs ["--opt-mstg=none"] of
    Right (opts, _) -> check ref "parse --opt-mstg=none" (drvOptPasses opts == Just (Just ["none"]))
    Left err -> check ref ("parse --opt-mstg=none: " ++ err) False
  case parseDriverArgs ["--opt-mstg=peephole,tmc"] of
    Right (opts, _) -> check ref "parse --opt-mstg=list" (drvOptPasses opts == Just (Just ["peephole", "tmc"]))
    Left err -> check ref ("parse --opt-mstg=list: " ++ err) False
  check ref "parse empty opt refused" (isLeft (parseDriverArgs ["--opt-mstg="] :: Either String (DriverOptions, [FilePath])))
  check ref "parse unknown flag refused" (isLeft (parseDriverArgs ["--bogus"] :: Either String (DriverOptions, [FilePath])))
  case parseDriverArgs ["-ddump-mstg-raw"] of
    Right (opts, _) -> check ref "parse -ddump-mstg-raw" (drvDumpRaw opts)
    Left err -> check ref ("parse -ddump-mstg-raw: " ++ err) False
  case parseDriverArgs ["-ddump-jstg"] of
    Right (opts, _) -> check ref "parse -ddump-jstg alias" (drvDumpRaw opts)
    Left err -> check ref ("parse -ddump-jstg alias: " ++ err) False
  case parseDriverArgs ["-ddump-mstg"] of
    Right (opts, _) -> check ref "parse -ddump-mstg" (drvDumpMstg opts)
    Left err -> check ref ("parse -ddump-mstg: " ++ err) False
  case parseDriverArgs ["-dmstg-lint"] of
    Right (opts, _) -> check ref "parse -dmstg-lint" (drvLint opts)
    Left err -> check ref ("parse -dmstg-lint: " ++ err) False
  case parseDriverArgs ["-fno-mstg-lint"] of
    Right (opts, _) -> check ref "parse -fno-mstg-lint" (not (drvLint opts))
    Left err -> check ref ("parse -fno-mstg-lint: " ++ err) False
  case parseDriverArgs ["--target=clr"] of
    Right (opts, _) -> check ref "parse --target=clr" (tpName (drvTarget opts) == "clr10")
    Left err -> check ref ("parse --target=clr: " ++ err) False
  case parseDriverArgs ["--target=jvm"] of
    Right (opts, _) -> check ref "parse --target=jvm" (tpName (drvTarget opts) == "jvm25")
    Left err -> check ref ("parse --target=jvm: " ++ err) False
  check ref "parse bad target refused" (isLeft (parseDriverArgs ["--target=bogus"] :: Either String (DriverOptions, [FilePath])))
  case parseDriverArgs ["-x", "bmstg", "f"] of
    Right (opts, paths) ->
      check ref "parse -x bmstg" (drvLangOverride opts == Just "bmstg" && paths == ["f"])
    Left err -> check ref ("parse -x bmstg: " ++ err) False
  -- Output naming.
  check ref "output name jstg.json" (driverOutputName "out" "a/b.jstg.json" == "out/b.mstg")
  check ref "output name bmstg" (driverOutputName "out" "b.bmstg" == "out/b.mstg")
  check ref "dump name raw" (driverDumpName "out" "a/b.jstg" True == "out/b.dump-mstg-raw")
  check ref "dump name post" (driverDumpName "out" "a/b.mstg" False == "out/b.dump-mstg")
  -- Decode paths over real bytes.
  bootBytes <- BS.readFile firstBoot
  case decodeDriverInput jvm25Profile InJstg bootBytes of
    Right _ -> check ref "decode real boot jstg" True
    Left err -> check ref ("decode real boot jstg: " ++ take 100 err) False
  check ref "decode empty bmstg refused" (isLeft (decodeDriverInput jvm25Profile InBmstg BS.empty :: Either String MstgModule))
  check ref "decode garbage mstg refused"
    (isLeft (decodeDriverInput jvm25Profile InMstg (BS.pack (map (fromIntegral . fromEnum) ("not mstg" :: String))) :: Either String MstgModule))
  check ref "decode garbage jstg refused"
    (isLeft (decodeDriverInput jvm25Profile InJstg (BS.pack (map (fromIntegral . fromEnum) ("nope" :: String))) :: Either String MstgModule))
  -- Optimization runs: default 6 passes vs explicit none on fib.
  case runDriverOpt defaultDriverOptions fibModule of
    Right driven -> do
      check ref "driver 6-pass lints clean" (lintModule (drivenPost driven) == Right ())
      mDoc <- expectRight ref "driver post lower" (toJstgDoc (drivenPost driven))
      case mDoc of
        Just _ -> check ref "driver post lower ok" True
        Nothing -> return ()
    Left errs -> check ref ("driver 6-pass: " ++ show (take 1 errs)) False
  let noneOpts = defaultDriverOptions {drvOptPasses = Just (Just ["none"])}
  case runDriverOpt noneOpts fibModule of
    Right driven -> check ref "driver none-pass identity" (drivenPre driven == drivenPost driven)
    Left errs -> check ref ("driver none-pass: " ++ show (take 1 errs)) False
  -- Fail-closed lint on planted bad IR.
  check ref "planted bad IR lints dirty" (not (null (lintErrors badUnbound)))
  case runDriverOpt defaultDriverOptions badUnbound of
    Left _ -> check ref "driver lint fails closed" True
    Right _ -> check ref "driver lint fails closed" False
  case runDriverOpt defaultDriverOptions {drvLint = False} fibModule of
    Right _ -> check ref "driver lint-off runs clean module" True
    Left errs -> check ref ("driver lint-off runs clean module: " ++ show (take 1 errs)) False
  where
    passCount sel = case resolvePasses sel of
      Right ps -> length ps
      Left _ -> -1
    isLeft :: Either a b -> Bool
    isLeft (Left _) = True
    isLeft _ = False

-- ---------------------------------------------------------------------------
-- CIL bridge tests
-- ---------------------------------------------------------------------------

cilTests :: IORef Tally -> IO [(String, Integer, Integer)]
cilTests ref = do
  results <- mapM (cilKernel ref) kernels
  -- diamond sharing: exactly one force.
  case evalModuleCount diamondKernel kDiamondIdent [] of
    Right (val, forces) -> do
      check ref "diamond value" (val == VInt 84)
      checkEq ref "diamond forces == 1" 1 forces
    Left err -> check ref ("diamond count: " ++ show err) False
  return [(name, want, got) | (name, want, Just got) <- results]
  where
    cilKernel :: IORef Tally -> (String, MstgModule, MstgIdent, Integer) -> IO (String, Integer, Maybe Integer)
    cilKernel tally (name, mm, entry, want) = do
      let entryName = miName entry
          mmClr = mm {mstgTarget = "clr10"}
      -- MSTG oracle pins (0-pass and 6-pass).
      case evalModule mm entry [] of
        Right val -> check tally (name ++ " MstgEval == " ++ show want) (val == VInt want)
        Left err -> check tally (name ++ " MstgEval: " ++ show err) False
      case runMstgPipeline (defaultOptEnv clr10Profile) defaultPipeline mmClr of
        Right opt6 -> case evalModule opt6 entry [] of
          Right val -> check tally (name ++ " MstgEval 6-pass stable") (val == VInt want)
          Left err -> check tally (name ++ " MstgEval 6-pass: " ++ show err) False
        Left errs -> check tally (name ++ " 6-pass opt: " ++ show (take 1 errs)) False
      -- 0-pass DLL: verify + maxstack + oracle.
      mDll0 <- expectRight tally (name ++ " 0-pass dll") (mstgToDll mmClr)
      got0 <- case mDll0 of
        Nothing -> return Nothing
        Just dll0 -> do
          checkDll tally name dll0
          checkOracle tally name dll0 entryName want
      -- 1-pass DLL.
      case mstgToDllWith clr10Profile [passPeephole] mmClr of
        Right dll1 -> do
          checkDll tally (name ++ " 1-pass") dll1
          _ <- checkOracle tally (name ++ " 1-pass") dll1 entryName want
          return ()
        Left err -> check tally (name ++ " 1-pass dll: " ++ take 150 err) False
      -- Full 6-pass DLL.
      case mstgToDllWith clr10Profile defaultPipeline mmClr of
        Right dll6 -> do
          checkDll tally (name ++ " 6-pass") dll6
          got6 <- checkOracle tally (name ++ " 6-pass") dll6 entryName want
          -- Deterministic emission.
          case mstgToDll mmClr of
            Right dll0b -> case mDll0 of
              Just dll0 -> check tally (name ++ " dll deterministic") (dll0 == dll0b)
              Nothing -> return ()
            Left err -> check tally (name ++ " dll redeterminism: " ++ take 100 err) False
          -- Freeze/thaw commutation: identical 6-pass DLL across .bmstg/.mstg resume.
          case thawBinary (freezeBinary mmClr) of
            Right resumed -> case mstgToDllWith clr10Profile defaultPipeline resumed of
              Right dllR -> check tally (name ++ " dll commutes over .bmstg") (dllR == dll6)
              Left err -> check tally (name ++ " dll over .bmstg resume: " ++ take 100 err) False
            Left err -> check tally (name ++ " .bmstg resume: " ++ take 100 err) False
          case thawText (freezeText mmClr) of
            Right resumed -> case mstgToDllWith clr10Profile defaultPipeline resumed of
              Right dllR -> check tally (name ++ " dll commutes over .mstg") (dllR == dll6)
              Left err -> check tally (name ++ " dll over .mstg resume: " ++ take 100 err) False
            Left err -> check tally (name ++ " .mstg resume: " ++ take 100 err) False
          return (name, want, got6)
        Left err -> do
          check tally (name ++ " 6-pass dll: " ++ take 150 err) False
          return (name, want, got0)
    checkDll :: IORef Tally -> String -> BS.ByteString -> IO ()
    checkDll tally label dll = do
      case verifyBridgeDll dll of
        Right methods -> do
          check tally (label ++ " PeCliVerifier clean") True
          check tally (label ++ " method table nonempty") (not (null methods))
        Left err -> check tally (label ++ " verify: " ++ take 150 err) False
      case maxStackBridgeDll dll of
        Right _ -> check tally (label ++ " maxstack exact") True
        Left err -> check tally (label ++ " maxstack: " ++ take 150 err) False
    checkOracle :: IORef Tally -> String -> BS.ByteString -> String -> Integer -> IO (Maybe Integer)
    checkOracle tally label dll entryName want = case evalBridgeMethod dll entryName [] of
      Right val -> do
        let got = oracleInt val
        case got of
          Just n -> check tally (label ++ " oracle == " ++ show want) (n == want)
          Nothing -> check tally (label ++ " oracle scalar, got " ++ show val) False
        return got
      Left err -> do
        let methods = case verifyBridgeDll dll of
              Right ms -> show (map fst ms)
              Left _ -> "<unverifiable>"
        check tally (label ++ " oracle (" ++ take 150 err ++ "; methods=" ++ take 300 methods ++ ")") False
        return Nothing

-- ---------------------------------------------------------------------------
-- JVM bridge tests (live Temurin 25 execution)
-- ---------------------------------------------------------------------------

data JavaTooling = JavaTooling
  { javaBin :: FilePath
  , javapBin :: FilePath
  , workDir :: FilePath
  }

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

writeProgram :: FilePath -> JvmProgram -> IO ()
writeProgram dir prog = forM_ (jvmClasses prog) writeOne
  where
    writeOne (name, bytes) = do
      let rel = map (\c -> if c == '/' then '/' else c) name ++ ".class"
          path = dir </> rel
      createDirectoryIfMissing True (dir </> takeDir rel)
      BS.writeFile path bytes
    takeDir rel = reverse (dropWhile (/= '/') (reverse rel))

jvmTests :: IORef Tally -> JavaTooling -> [(String, Integer, Integer)] -> IO ()
jvmTests ref tooling cilParity = do
  forM_ kernels (jvmKernel ref cilParity)
  -- javap evidence on the fib 6-pass program.
  case runMstgPipeline (defaultOptEnv jvm25Profile) defaultPipeline fibModule of
    Left errs -> check ref ("javap fib opt: " ++ show (take 1 errs)) False
    Right opt6 -> case mstgToJvmProgram opt6 (miName kFibIdent) [] of
      Left err -> check ref ("javap fib compile: " ++ take 150 err) False
      Right prog -> case jvmClasses prog of
        [] -> check ref "javap fib has classes" False
        ((_, bytes) : _) -> do
          let dir = workDir tooling </> "javap"
          createDirectoryIfMissing True dir
          BS.writeFile (dir </> "FibMain.class") bytes
          (code, out, errOut) <- readProcessWithExitCode (javapBin tooling) ["-v", "-c", dir </> "FibMain.class"] ""
          check ref "javap exit ok" (code == ExitSuccess)
          check ref "javap shows StackMapTable" ("StackMapTable" `isInfixOf` (out ++ errOut))
  where
    jvmKernel :: IORef Tally -> [(String, Integer, Integer)] -> (String, MstgModule, MstgIdent, Integer) -> IO ()
    jvmKernel tally parity (name, mm, entry, want) = do
      let entryName = miName entry
      mOpt6 <- case runMstgPipeline (defaultOptEnv jvm25Profile) defaultPipeline mm of
        Left errs -> do
          check tally (name ++ " jvm 6-pass opt: " ++ show (take 1 errs)) False
          return Nothing
        Right opt6 -> return (Just opt6)
      case mOpt6 of
        Nothing -> return ()
        Just opt6 -> do
          check tally (name ++ " jvm 6-pass lint clean") (lintModule opt6 == Right ())
          mProg0 <- expectRight tally (name ++ " jvm 0-pass compile") (mstgToJvmProgram mm entryName [])
          mProg6 <- expectRight tally (name ++ " jvm 6-pass compile") (mstgToJvmProgram opt6 entryName [])
          case (mProg0, mProg6) of
            (Just prog0, Just prog6) -> do
              checkProgram tally (name ++ " 0-pass") prog0
              checkProgram tally (name ++ " 6-pass") prog6
              -- Codec-resume commutation: identical class bytes.
              case thawBinary (freezeBinary mm) of
                Right resumed -> case mstgToJvmProgram resumed entryName [] of
                  Right progR -> check tally (name ++ " class commutes over .bmstg")
                    (jvmClasses progR == jvmClasses prog0)
                  Left err -> check tally (name ++ " class over .bmstg resume: " ++ take 100 err) False
                Left err -> check tally (name ++ " .bmstg resume: " ++ take 100 err) False
              case thawText (freezeText mm) of
                Right resumed -> case mstgToJvmProgram resumed entryName [] of
                  Right progR -> check tally (name ++ " class commutes over .mstg")
                    (jvmClasses progR == jvmClasses prog0)
                  Left err -> check tally (name ++ " class over .mstg resume: " ++ take 100 err) False
                Left err -> check tally (name ++ " .mstg resume: " ++ take 100 err) False
              case (jvmAssembleJar prog0, jvmAssembleJar prog6) of
                (Right jar0, Right jar6) -> do
                  check tally (name ++ " jar magic") (take 4 (BS.unpack jar0) == [0x50, 0x4B, 0x03, 0x04])
                  check tally (name ++ " jars nonempty") (not (BS.null jar0) && not (BS.null jar6))
                  case thawBinary (freezeBinary mm) of
                    Right resumed -> case mstgToJvmProgram resumed entryName [] >>= jvmAssembleJar of
                      Right jarR -> check tally (name ++ " jar commutes over .bmstg") (jarR == jar0)
                      Left err -> check tally (name ++ " jar over .bmstg resume: " ++ take 100 err) False
                    Left err -> check tally (name ++ " .bmstg resume jar: " ++ take 100 err) False
                (Left err, _) -> check tally (name ++ " jar0: " ++ take 100 err) False
                (_, Left err) -> check tally (name ++ " jar6: " ++ take 100 err) False
              -- Live execution on both pass counts.
              got0 <- runJava tally (name ++ " 0-pass") prog0
              got6 <- runJava tally (name ++ " 6-pass") prog6
              case (got0, got6) of
                (Just v0, Just v6) -> do
                  check tally (name ++ " jvm 0-pass == MstgEval") (v0 == want)
                  check tally (name ++ " jvm 6-pass == MstgEval") (v6 == want)
                  check tally (name ++ " jvm 0-pass == 6-pass") (v0 == v6)
                  case [c | (n, _, c) <- parity, n == name] of
                    (cil : _) -> do
                      check tally (name ++ " jvm == cil oracle") (v0 == cil)
                      check tally (name ++ " cil == MstgEval") (cil == want)
                    [] -> check tally (name ++ " cil parity present") False
                _ -> return ()
            _ -> return ()
    checkProgram :: IORef Tally -> String -> JvmProgram -> IO ()
    checkProgram tally label prog = case lookup (jvmMainClass prog) (jvmClasses prog) of
      Nothing -> check tally (label ++ " main class present") False
      Just bytes -> do
        check tally (label ++ " main class present") True
        check tally (label ++ " StackMapTable present") (hasStackMapTable bytes)
        let header = take 8 (BS.unpack bytes)
        check tally (label ++ " v69 class magic+version") (header == [0xCA, 0xFE, 0xBA, 0xBE, 0, 0, 0, 69])
    runJava :: IORef Tally -> String -> JvmProgram -> IO (Maybe Integer)
    runJava tally label prog = do
      let dir = workDir tooling </> label
      writeProgram dir prog
      (code, out, errOut) <- readProcessWithExitCode (javaBin tooling) ["-cp", dir, dotMain (jvmMainClass prog)] ""
      case code of
        ExitSuccess -> case reads (trim out) of
          [(n, "")] -> do
            check tally (label ++ " live jvm prints integer") True
            return (Just n)
          _ -> do
            check tally (label ++ " live jvm output parses (" ++ take 100 (out ++ errOut) ++ ")") False
            return Nothing
        ExitFailure rc -> do
          check tally (label ++ " live jvm exit 0, got " ++ show rc ++ " (" ++ take 200 (out ++ errOut) ++ ")") False
          return Nothing
    dotMain = map (\c -> if c == '/' then '.' else c)

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

flagValue :: String -> [String] -> Maybe String
flagValue _ [] = Nothing
flagValue flag (x : rest) = case break (== '=') x of
  (name, '=' : value) | name == flag -> Just value
  _ | x == flag -> case rest of
    (value : _) | not (take 1 value == "-") -> Just value
    _ -> flagValue flag rest
  _ -> flagValue flag rest

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  let bootOverride = flagValue "--boot" args
      javaPath = maybe "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java" id (flagValue "--java" args)
      javapPath = maybe "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/javap" id (flagValue "--javap" args)
      tmpRoot = maybe "/tmp/wo20-bridge" id (flagValue "--tmp" args)
  ref <- newTally
  putStrLn "== MSTG 3.0 Phase 0 backend-bridge checks =="
  putStrLn "-- envelope --"
  envelopeTests ref
  putStrLn "-- boot corpus --"
  bootMods <- bootTests ref bootOverride
  let firstBoot = case bootMods of
        (path : _) -> path
        [] -> "/private/tmp/wo20-d3-src/docs/GHC.Internal.Base.jstg.json"
  putStrLn "-- driver --"
  driverTests ref firstBoot
  putStrLn "-- cil bridge --"
  parity <- cilTests ref
  putStrLn "-- jvm bridge (live) --"
  let tooling = JavaTooling javaPath javapPath (tmpRoot </> "classes")
  createDirectoryIfMissing True (workDir tooling)
  when (null parity) (hPutStrLn stderr "warning: empty CIL parity table; JVM cross-checks will fail")
  jvmTests ref tooling parity
  Tally total failed <- readIORef ref
  putStrLn (show (total - failed) ++ "/" ++ show total ++ " assertions green")
  if failed == 0 then exitSuccess else exitFailure
