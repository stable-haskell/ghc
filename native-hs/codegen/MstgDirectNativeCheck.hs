-- SPDX-License-Identifier: Apache-2.0
-- | End-to-end differential suite for the general @MSTG 3.0 -> CAS CodeAtom
-- -> direct native image@ compiler.
--
-- Fifteen real @.mstg@\/@.bmstg@\/@.jstg.json@ programs are built as
-- 'MstgModule's, round-tripped through 'freezeText'\/'thawText' and
-- 'freezeBinary'\/'thawBinary', compiled 0-pass and 6-pass
-- ('compileMstgModuleWithOpt'), lowered to CAS 'CodeAtom's, linked with
-- 'linkReachable', emitted as Mach-O, ELF64 PIE, and PE32+, structurally
-- verified, and (on @aarch64-darwin@) live-executed under @env -i@.
-- CAS hit\/miss accounting, unreachable-SCC dead-code elimination,
-- sub-millisecond GOT hot-patching, the poisoned-toolchain CLI run, and
-- multi-module @Lib.bmstg + Main.bmstg@ linking are covered alongside
-- fail-closed refusal vectors.
module Main (main) where

import qualified Data.ByteString as B
import CodeAtom (ArchABI (..), atomCode, atomExports, linkReachable)
import qualified Data.Map.Strict as Map
import DirectNativeCasStore (CasStats (..), compileWithCas, hotPatchGotFile, sccKeysFor)
import ElfVerifier (ElfGotInfo (..), verifyElfWithGot)
import ElfWriter (ElfKind (..), ElfMachine (..), emitElfWithGot)
import GotImageSection (ghcColdTableSymbol, ghcEntryGotSymbol)
import GotInfoLayout (ClosureKind (..), ColdInfoEntry (..), InfoRegistry (..), coldTableFromBytes, packClosureHeader, traceHeapViaColdInfoTable)
import Jstg.Ast (readAstDoc)
import Jstg.Json (parseJson)
import MachOVerifier (MachOInfo (..), verifyMachOWithGot)
import MachOWriter (emitMachOWithGot, patchGotSlotInMachO)
import MstgAst
import MstgCodec (freezeBinary, freezeText, thawBinary, thawText)
import MstgToArm64Atoms (CompiledNative (..), compileAstDoc, compileMstgModuleWithOpt)
import PeCoffVerifier (PeGotInfo (..), verifyPeWithGot)
import PeCoffWriter (PeArch (..), PeKind (..), emitPeWithGot)
import System.CPUTime (getCPUTime)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getTemporaryDirectory, removeDirectoryRecursive)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.Info (os)
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (setFileMode)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)

-- ------------------------------------------------------------ harness

type Counts = (Int, Int)

bump :: Counts -> Bool -> Counts
bump (p, f) True = (p + 1, f)
bump (p, f) False = (p, f + 1)

ok :: Counts -> String -> Bool -> IO Counts
ok ref name cond = do
  if cond then return () else hPutStrLn stderr ("FAIL: " ++ name)
  return (bump ref cond)

okFails :: Counts -> String -> Either String a -> IO Counts
okFails ref name r = case r of
  Left _ -> return (bump ref True)
  Right _ -> do
    hPutStrLn stderr ("FAIL (expected failure): " ++ name)
    return (bump ref False)

expectRight :: Counts -> String -> Either String a -> IO (Counts, a)
expectRight ref name r = case r of
  Right a -> return (bump ref True, a)
  Left e -> do
    hPutStrLn stderr ("FAIL: " ++ name ++ ": " ++ e)
    error ("fatal: " ++ name)

isDarwin :: Bool
isDarwin = os == "darwin"

-- | Live-execute a Mach-O image with an empty environment.
runLive :: Counts -> String -> String -> B.ByteString -> String -> IO Counts
runLive ref dir name img want = do
  let path = dir ++ "/img-wo31-" ++ name
  B.writeFile path img
  setFileMode path 0o755
  (code, out, err) <- readCreateProcessWithExitCode ((proc path []) {env = Just []}) ""
  if code == ExitSuccess && out == want && null err
    then return ()
    else hPutStrLn stderr ("LIVE-DIAG " ++ name ++ ": code=" ++ show code ++ " out=" ++ show out ++ " want=" ++ show want ++ " err=" ++ show err)
  ref1 <- ok ref ("live-exit-" ++ name) (code == ExitSuccess)
  ref2 <- ok ref1 ("live-stdout-" ++ name) (out == want)
  ok ref2 ("live-stderr-" ++ name) (null err)

-- ------------------------------------------------------------ MSTG DSL

intRep :: MstgRep
intRep = MstgRep "int"

ptrRep :: MstgRep
ptrRep = MstgRep "ptr"

gId :: String -> MstgIdent
gId n = MstgIdent (Just "test") (Just "Main") "v" n Nothing Nothing

gCon :: String -> MstgIdent
gCon n = MstgIdent (Just "test") (Just "Main") "c" n Nothing Nothing

gTy :: String -> MstgIdent
gTy n = MstgIdent (Just "test") (Just "Main") "t" n Nothing Nothing

lId :: String -> Integer -> MstgIdent
lId = localIdent

lInt :: String -> Integer -> MstgBinder
lInt n k = MstgBinder (lId n k) [intRep] Nothing

lPtr :: String -> Integer -> MstgBinder
lPtr n k = MstgBinder (lId n k) [ptrRep] Nothing

numA :: Integer -> MstgArg
numA n = MLitArg (NumberLit "int" (show n))

-- | A @Double#@ bit-pattern literal (see Note [Double-precision floating
-- point] in 'MstgToArm64Atoms').
dblA :: String -> MstgArg
dblA hex = MLitArg (DoubleBits hex)

varA :: MstgIdent -> MstgArg
varA = MVarArg

iop :: String -> [MstgArg] -> MstgExpr
iop op args = MOp (MPrimOp op) args [intRep] Nothing

dcall :: String -> [MstgArg] -> MstgExpr
dcall f args = MDirectCall (gId f) args [intRep]

gFn :: String -> [MstgBinder] -> MstgExpr -> MstgBind
gFn n args body =
  MstgBind (MstgBinder (gId n) [intRep] (Just True)) (MClosure "reentrant" "current" (freeOf body) args body Nothing Nothing)
  where
    argIds = map binderIdent args
    freeOf b = [i | i <- freeVarsExpr b, isLocalIdent i, i `notElem` argIds]

mlet :: MstgBinder -> MstgRhs -> MstgExpr -> MstgExpr
mlet b rhs body = MLet False [MstgBind b rhs] body

thunkRhs :: MstgExpr -> MstgRhs
thunkRhs body = MClosure "updatable" "current" [i | i <- freeVarsExpr body, isLocalIdent i] [] body Nothing Nothing

caseInt :: MstgExpr -> MstgBinder -> [MstgAlt] -> MstgExpr
caseInt scrut b alts = MCase scrut b (MPrimAlt intRep) alts

litAlt :: Integer -> MstgExpr -> MstgAlt
litAlt n body = MstgAlt (MLitAlt (NumberLit "int" (show n))) [] body

defAlt :: [MstgBinder] -> MstgExpr -> MstgAlt
defAlt bs body = MstgAlt MDefaultAlt bs body

dataAlt :: String -> [MstgBinder] -> MstgExpr -> MstgAlt
dataAlt con bs body = MstgAlt (MDataAlt (gCon con)) bs body

conDecl :: String -> String -> Integer -> Integer -> [MstgRep] -> MstgDataCon
conDecl con ty tag arity reps = MstgDataCon (gCon con) (gTy ty) tag arity (FieldReps reps)

tyDecl :: String -> [(String, Integer)] -> MstgTyCon
tyDecl ty cons = MstgTyCon (gTy ty) [(gCon c, t) | (c, t) <- cons]

mkModule :: [MstgDataCon] -> [MstgTyCon] -> [MstgItem] -> MstgModule
mkModule cons tys items =
  MstgModule
    { mstgUnit = "test"
    , mstgName = "Main"
    , mstgTarget = "llvm-phaseB"
    , mstgJstgVersion = "2.3"
    , mstgHeader = []
    , mstgAdvisory = []
    , mstgDataCons = cons
    , mstgTyCons = tys
    , mstgExternals = []
    , mstgItems = items
    }

fnItem :: MstgBind -> MstgItem
fnItem b = MBindGroup False [b]

-- ------------------------------------------------------------ programs

-- | @(name, module, expectedStdout)@, 0-pass and 6-pass alike.
type Prog = (String, MstgModule, String)

progFib :: Prog
progFib =
  ( "fib20"
  , mkModule [] [] [fnItem go, fnItem mainFn]
  , "6765\n"
  )
  where
    a = lId "a" 1
    b = lId "b" 2
    i = lId "i" 3
    go =
      gFn
        "fibgo"
        [lInt "a" 1, lInt "b" 2, lInt "i" 3]
        ( caseInt
            (iop "==#" [varA i, numA 20])
            (lInt "c" 4)
            [ litAlt 1 (MVar a)
            , defAlt [] (mlet (lInt "s" 5) (thunkRhs (iop "+#" [varA b, varA a])) (mlet (lInt "j" 6) (thunkRhs (iop "+#" [varA i, numA 1])) (dcall "fibgo" [varA b, varA (lId "s" 5), varA (lId "j" 6)])))
            ]
        )
    mainFn = gFn "main" [] (dcall "fibgo" [numA 0, numA 1, numA 0])

progTak :: Prog
progTak =
  ( "tak"
  , mkModule [] [] [fnItem go, fnItem mainFn]
  , "18\n"
  )
  where
    x = lId "x" 1
    y = lId "y" 2
    z = lId "z" 3
    go =
      gFn
        "tak"
        [lInt "x" 1, lInt "y" 2, lInt "z" 3]
        ( caseInt
            (iop "<=#" [varA x, varA y])
            (lInt "c" 4)
            [ litAlt 1 (MVar y)
            , defAlt
                []
                ( mlet
                    (lInt "xm" 5)
                    (thunkRhs (iop "-#" [varA x, numA 1]))
                    ( mlet
                        (lInt "a" 6)
                        (thunkRhs (dcall "tak" [varA (lId "xm" 5), varA y, varA z]))
                        ( mlet
                            (lInt "ym" 7)
                            (thunkRhs (iop "-#" [varA y, numA 1]))
                            ( mlet
                                (lInt "b" 8)
                                (thunkRhs (dcall "tak" [varA (lId "ym" 7), varA z, varA x]))
                                ( mlet
                                    (lInt "zm" 9)
                                    (thunkRhs (iop "-#" [varA z, numA 1]))
                                    (mlet (lInt "c" 10) (thunkRhs (dcall "tak" [varA (lId "zm" 9), varA x, varA y])) (dcall "tak" [varA (lId "a" 6), varA (lId "b" 8), varA (lId "c" 10)]))
                                )
                            )
                        )
                    )
                )
            ]
        )
    mainFn = gFn "main" [] (dcall "tak" [numA 18, numA 12, numA 6])

progCollatz :: Prog
progCollatz =
  ( "collatz27"
  , mkModule [] [] [fnItem go, fnItem mainFn]
  , "111\n"
  )
  where
    n = lId "n" 1
    c = lId "c" 2
    go =
      gFn
        "col"
        [lInt "n" 1, lInt "c" 2]
        ( caseInt
            (iop "==#" [varA n, numA 1])
            (lInt "s" 3)
            [ litAlt 1 (MVar c)
            , defAlt
                []
                ( mlet
                    (lInt "q" 4)
                    (thunkRhs (iop "quotInt#" [varA n, numA 2]))
                    ( mlet
                        (lInt "e" 5)
                        (thunkRhs (iop "*#" [varA (lId "q" 4), numA 2]))
                        ( caseInt
                            (iop "==#" [varA (lId "e" 5), varA n])
                            (lInt "s2" 6)
                            [ litAlt
                                1
                                (mlet (lInt "c1" 7) (thunkRhs (iop "+#" [varA c, numA 1])) (dcall "col" [varA (lId "q" 4), varA (lId "c1" 7)]))
                            , defAlt
                                []
                                ( mlet
                                    (lInt "d" 8)
                                    (thunkRhs (iop "*#" [varA n, numA 3]))
                                    ( mlet
                                        (lInt "n3" 9)
                                        (thunkRhs (iop "+#" [varA (lId "d" 8), numA 1]))
                                        (mlet (lInt "c1" 10) (thunkRhs (iop "+#" [varA c, numA 1])) (dcall "col" [varA (lId "n3" 9), varA (lId "c1" 10)]))
                                    )
                                )
                            ]
                        )
                    )
                )
            ]
        )
    mainFn = gFn "main" [] (dcall "col" [numA 27, numA 0])

progTailSum :: Prog
progTailSum =
  ( "tailsum100000"
  , mkModule [] [] [fnItem go, fnItem mainFn]
  , "5000050000\n"
  )
  where
    acc = lId "acc" 1
    i = lId "i" 2
    go =
      gFn
        "ts"
        [lInt "acc" 1, lInt "i" 2]
        ( caseInt
            (iop ">#" [varA i, numA 100000])
            (lInt "s" 3)
            [ litAlt 1 (MVar acc)
            , defAlt
                []
                ( mlet
                    (lInt "a" 4)
                    (thunkRhs (iop "+#" [varA acc, varA i]))
                    (mlet (lInt "j" 5) (thunkRhs (iop "+#" [varA i, numA 1])) (dcall "ts" [varA (lId "a" 4), varA (lId "j" 5)]))
                )
            ]
        )
    mainFn = gFn "main" [] (dcall "ts" [numA 0, numA 1])

progMutual :: Prog
progMutual =
  ( "mutualEvenOdd"
  , mkModule [] [] [MBindGroup True [evenB, oddB], fnItem mainFn]
  , "1\n"
  )
  where
    evenB =
      gFn
        "evenM"
        [lInt "n" 1]
        ( caseInt
            (iop "==#" [varA (lId "n" 1), numA 0])
            (lInt "s" 2)
            [ litAlt 1 (MLit (NumberLit "int" "1"))
            , defAlt [] (mlet (lInt "m" 3) (thunkRhs (iop "-#" [varA (lId "n" 1), numA 1])) (dcall "oddM" [varA (lId "m" 3)]))
            ]
        )
    oddB =
      gFn
        "oddM"
        [lInt "n" 11]
        ( caseInt
            (iop "==#" [varA (lId "n" 11), numA 0])
            (lInt "s" 12)
            [ litAlt 1 (MLit (NumberLit "int" "0"))
            , defAlt [] (mlet (lInt "m" 13) (thunkRhs (iop "-#" [varA (lId "n" 11), numA 1])) (dcall "evenM" [varA (lId "m" 13)]))
            ]
        )
    mainFn =
      gFn
        "main"
        []
        ( mlet
            (lInt "a" 21)
            (thunkRhs (dcall "evenM" [numA 101]))
            (mlet (lInt "b" 22) (thunkRhs (dcall "evenM" [numA 100])) (mlet (lInt "t" 23) (thunkRhs (iop "*#" [varA (lId "a" 21), numA 2])) (iop "+#" [varA (lId "t" 23), varA (lId "b" 22)])))
        )

progTree :: Prog
progTree =
  ( "adtTreeSum"
  , mkModule [conDecl "Leaf" "Tree" 1 0 [], conDecl "Node" "Tree" 2 2 [ptrRep, ptrRep]] [tyDecl "Tree" [("Leaf", 1), ("Node", 2)]] [fnItem build, fnItem sumF, fnItem mainFn]
  , "128\n"
  )
  where
    build =
      gFn
        "build"
        [lInt "d" 1]
        ( caseInt
            (iop "==#" [varA (lId "d" 1), numA 0])
            (lInt "s" 2)
            [ litAlt 1 (MCon (gCon "Leaf") [])
            , defAlt
                []
                ( mlet
                    (lInt "d1" 3)
                    (thunkRhs (iop "-#" [varA (lId "d" 1), numA 1]))
                    ( mlet
                        (lInt "l" 4)
                        (thunkRhs (dcall "build" [varA (lId "d1" 3)]))
                        (mlet (lInt "r" 5) (thunkRhs (dcall "build" [varA (lId "d1" 3)])) (MCon (gCon "Node") [varA (lId "l" 4), varA (lId "r" 5)]))
                    )
                )
            ]
        )
    sumF =
      gFn
        "sumT"
        [lPtr "t" 1]
        ( MCase
            (MVar (lId "t" 1))
            (lPtr "b" 2)
            (MAlgAlt (gTy "Tree"))
            [ dataAlt "Node" [lPtr "l" 3, lPtr "r" 4] (mlet (lInt "sl" 5) (thunkRhs (dcall "sumT" [varA (lId "l" 3)])) (mlet (lInt "sr" 6) (thunkRhs (dcall "sumT" [varA (lId "r" 4)])) (iop "+#" [varA (lId "sl" 5), varA (lId "sr" 6)])))
            , dataAlt "Leaf" [] (MLit (NumberLit "int" "1"))
            ]
        )
    mainFn = gFn "main" [] (mlet (lPtr "u" 8) (thunkRhs (dcall "build" [numA 7])) (dcall "sumT" [varA (lId "u" 8)]))

progMapFold :: Prog
progMapFold =
  ( "listMapFold"
  , mkModule
      [ conDecl "Nil" "List" 1 0 []
      , conDecl "Cons" "List" 2 2 [intRep, ptrRep]
      , conDecl "MkFun" "Fun" 1 0 []
      ]
      [tyDecl "List" [("Nil", 1), ("Cons", 2)], tyDecl "Fun" [("MkFun", 1)]]
      [fnItem add3, fnItem map3, fnItem foldS, fnItem mainFn]
  , "85\n"
  )
  where
    add3 = gFn "add3" [lPtr "clo" 1, lInt "x" 2] (iop "+#" [varA (lId "x" 2), numA 3])
    map3 =
      gFn
        "map3"
        [lPtr "f" 1, lPtr "xs" 2]
        ( MCase
            (MVar (lId "xs" 2))
            (lPtr "b" 3)
            (MAlgAlt (gTy "List"))
            [ dataAlt "Nil" [] (MCon (gCon "Nil") [])
            , dataAlt
                "Cons"
                [lInt "h" 4, lPtr "t" 5]
                ( mlet
                    (lPtr "m" 6)
                    (thunkRhs (dcall "map3" [varA (lId "f" 1), varA (lId "t" 5)]))
                    (mlet (lInt "nh" 7) (thunkRhs (MApp (lId "f" 1) [varA (lId "h" 4)])) (MCon (gCon "Cons") [varA (lId "nh" 7), varA (lId "m" 6)]))
                )
            ]
        )
    foldS =
      gFn
        "foldS"
        [lPtr "xs" 1]
        ( MCase
            (MVar (lId "xs" 1))
            (lPtr "b" 2)
            (MAlgAlt (gTy "List"))
            [ dataAlt "Nil" [] (MLit (NumberLit "int" "0"))
            , dataAlt
                "Cons"
                [lInt "h" 3, lPtr "t" 4]
                (mlet (lInt "r" 5) (thunkRhs (dcall "foldS" [varA (lId "t" 4)])) (iop "+#" [varA (lId "h" 3), varA (lId "r" 5)]))
            ]
        )
    mainFn =
      gFn
        "main"
        []
        ( mlet
            (lPtr "f" 10)
            (MConRhs "current" (gCon "MkFun") [] Nothing)
            ( mlet
                (lPtr "n0" 11)
                (MConRhs "current" (gCon "Nil") [] Nothing)
                ( mlet
                    (lPtr "c10" 12)
                    (MConRhs "current" (gCon "Cons") [numA 10, varA (lId "n0" 11)] Nothing)
                    ( mlet
                        (lPtr "c9" 13)
                        (MConRhs "current" (gCon "Cons") [numA 9, varA (lId "c10" 12)] Nothing)
                        ( mlet
                            (lPtr "c8" 14)
                            (MConRhs "current" (gCon "Cons") [numA 8, varA (lId "c9" 13)] Nothing)
                            ( mlet
                                (lPtr "c7" 15)
                                (MConRhs "current" (gCon "Cons") [numA 7, varA (lId "c8" 14)] Nothing)
                                ( mlet
                                    (lPtr "c6" 16)
                                    (MConRhs "current" (gCon "Cons") [numA 6, varA (lId "c7" 15)] Nothing)
                                    ( mlet
                                        (lPtr "c5" 17)
                                        (MConRhs "current" (gCon "Cons") [numA 5, varA (lId "c6" 16)] Nothing)
                                        ( mlet
                                            (lPtr "c4" 18)
                                            (MConRhs "current" (gCon "Cons") [numA 4, varA (lId "c5" 17)] Nothing)
                                            ( mlet
                                                (lPtr "c3" 19)
                                                (MConRhs "current" (gCon "Cons") [numA 3, varA (lId "c4" 18)] Nothing)
                                                ( mlet
                                                    (lPtr "c2" 20)
                                                    (MConRhs "current" (gCon "Cons") [numA 2, varA (lId "c3" 19)] Nothing)
                                                    ( mlet
                                                        (lPtr "c1" 21)
                                                        (MConRhs "current" (gCon "Cons") [numA 1, varA (lId "c2" 20)] Nothing)
                                                        (mlet (lPtr "m" 22) (thunkRhs (dcall "map3" [varA (lId "f" 10), varA (lId "c1" 21)])) (dcall "foldS" [varA (lId "m" 22)]))
                                                    )
                                                )
                                            )
                                        )
                                    )
                                )
                            )
                        )
                    )
                )
            )
        )

progNQueens :: Prog
progNQueens =
  ( "nqueens8"
  , mkModule
      [conDecl "Nil" "List" 1 0 [], conDecl "Cons" "List" 2 2 [intRep, ptrRep]]
      [tyDecl "List" [("Nil", 1), ("Cons", 2)]]
      [fnItem safe, fnItem count, fnItem tryR, fnItem mainFn]
  , "92\n"
  )
  where
    safe =
      gFn
        "safe"
        [lInt "r" 1, lInt "row" 2, lInt "col" 3, lPtr "qs" 4]
        ( MCase
            (MVar (lId "qs" 4))
            (lPtr "b" 5)
            (MAlgAlt (gTy "List"))
            [ dataAlt "Nil" [] (MLit (NumberLit "int" "1"))
            , dataAlt
                "Cons"
                [lInt "q" 6, lPtr "t" 7]
                ( caseInt
                    (iop "==#" [varA (lId "col" 3), varA (lId "q" 6)])
                    (lInt "s" 8)
                    [ litAlt 1 (MLit (NumberLit "int" "0"))
                    , defAlt
                        []
                        ( caseInt
                            (iop ">#" [varA (lId "col" 3), varA (lId "q" 6)])
                            (lInt "s2" 9)
                            [ litAlt
                                1
                                ( mlet
                                    (lInt "dc" 10)
                                    (thunkRhs (iop "-#" [varA (lId "col" 3), varA (lId "q" 6)]))
                                    (mlet (lInt "dr" 11) (thunkRhs (iop "-#" [varA (lId "row" 2), varA (lId "r" 1)])) (chkBody 10 11))
                                )
                            , defAlt
                                []
                                ( mlet
                                    (lInt "dc" 20)
                                    (thunkRhs (iop "-#" [varA (lId "q" 6), varA (lId "col" 3)]))
                                    (mlet (lInt "dr" 21) (thunkRhs (iop "-#" [varA (lId "row" 2), varA (lId "r" 1)])) (chkBody 20 21))
                                )
                            ]
                        )
                    ]
                )
            ]
        )
      where
        chkBody dc dr =
          caseInt
            (iop "==#" [varA (lId "dc" dc), varA (lId "dr" dr)])
            (lInt "s3" 30)
            [ litAlt 1 (MLit (NumberLit "int" "0"))
            , defAlt [] (mlet (lInt "r1" 31) (thunkRhs (iop "-#" [varA (lId "r" 1), numA 1])) (dcall "safe" [varA (lId "r1" 31), varA (lId "row" 2), varA (lId "col" 3), varA (lId "t" 7)]))
            ]
    count =
      gFn
        "count"
        [lInt "row" 1, lPtr "qs" 2]
        ( caseInt
            (iop "==#" [varA (lId "row" 1), numA 8])
            (lInt "s" 3)
            [ litAlt 1 (MLit (NumberLit "int" "1"))
            , defAlt [] (dcall "tryR" [varA (lId "row" 1), varA (lId "qs" 2), numA 0])
            ]
        )
    tryR =
      gFn
        "tryR"
        [lInt "row" 1, lPtr "qs" 2, lInt "col" 3]
        ( caseInt
            (iop "==#" [varA (lId "col" 3), numA 8])
            (lInt "s" 4)
            [ litAlt 1 (MLit (NumberLit "int" "0"))
            , defAlt
                []
                ( mlet
                    (lInt "r0" 5)
                    (thunkRhs (iop "-#" [varA (lId "row" 1), numA 1]))
                    ( mlet
                        (lInt "s" 6)
                        (thunkRhs (dcall "safe" [varA (lId "r0" 5), varA (lId "row" 1), varA (lId "col" 3), varA (lId "qs" 2)]))
                        ( caseInt
                            (MVar (lId "s" 6))
                            (lInt "b" 7)
                            [ litAlt 1 (mlet (lPtr "nc" 8) (MConRhs "current" (gCon "Cons") [varA (lId "col" 3), varA (lId "qs" 2)] Nothing) (mlet (lInt "nr" 9) (thunkRhs (iop "+#" [varA (lId "row" 1), numA 1])) (mlet (lInt "a" 10) (thunkRhs (dcall "count" [varA (lId "nr" 9), varA (lId "nc" 8)])) (mlet (lInt "co" 11) (thunkRhs (iop "+#" [varA (lId "col" 3), numA 1])) (mlet (lInt "b" 12) (thunkRhs (dcall "tryR" [varA (lId "row" 1), varA (lId "qs" 2), varA (lId "co" 11)])) (iop "+#" [varA (lId "a" 10), varA (lId "b" 12)]))))))
                            , defAlt [] (mlet (lInt "co" 13) (thunkRhs (iop "+#" [varA (lId "col" 3), numA 1])) (dcall "tryR" [varA (lId "row" 1), varA (lId "qs" 2), varA (lId "co" 13)]))
                            ]
                        )
                    )
                )
            ]
        )
    mainFn = gFn "main" [] (mlet (lPtr "n0" 20) (MConRhs "current" (gCon "Nil") [] Nothing) (dcall "count" [numA 0, varA (lId "n0" 20)]))

progDiamond :: Prog
progDiamond =
  ( "diamondLazy"
  , mkModule [conDecl "ThunkCell" "Thunk" 1 2 [intRep, intRep]] [tyDecl "Thunk" [("ThunkCell", 1)]] [fnItem mainFn]
  , "841\n"
  )
  where
    x = lId "x" 1
    s = lId "s" 2
    f = lId "f" 3
    r1 = lId "r1" 4
    mainFn =
      gFn
        "main"
        []
        ( mlet
            (lInt "x" 1)
            (thunkRhs (iop "+#" [numA 40, numA 2]))
            ( mlet
                (lInt "s" 2)
                (thunkRhs (iop "+#" [varA x, varA x]))
                ( mlet
                    (lInt "f" 3)
                    (thunkRhs (MAllocSelector 1 (gCon "ThunkCell") (varA x)))
                    (mlet (lInt "r1" 4) (thunkRhs (iop "*#" [varA s, numA 10])) (iop "+#" [varA r1, varA f]))
                )
            )
        )

progQuotRem :: Prog
progQuotRem =
  ( "unboxedQuotRem"
  , mkModule [conDecl "Tup2" "Tuple" 1 2 [intRep, intRep]] [tyDecl "Tuple" [("Tup2", 1)]] [fnItem qr, fnItem mainFn]
  , "42\n"
  )
  where
    qr =
      gFn
        "qr"
        [lInt "a" 1, lInt "b" 2]
        ( mlet
            (lInt "q" 3)
            (thunkRhs (iop "quotInt#" [varA (lId "a" 1), varA (lId "b" 2)]))
            (mlet (lInt "r" 4) (thunkRhs (iop "remInt#" [varA (lId "a" 1), varA (lId "b" 2)])) (MUnboxedReturn (gCon "Tup2") [varA (lId "q" 3), varA (lId "r" 4)]))
        )
    mainFn =
      gFn
        "main"
        []
        ( MCase
            (dcall "qr" [numA 85, numA 2])
            (lInt "t" 5)
            (MMultiAlt 2)
            [MstgAlt MDefaultAlt [lInt "q" 6, lInt "r" 7] (MVar (lId "q" 6))]
        )

progBitops :: Prog
progBitops =
  ( "wordBitops"
  , mkModule [] [] [fnItem mainFn]
  , "285\n"
  )
  where
    mainFn =
      gFn
        "main"
        []
        ( mlet
            (lInt "r1" 1)
            (thunkRhs (iop "xorI#" [numA 170, numA 85]))
            ( mlet
                (lInt "r2" 2)
                (thunkRhs (iop "andI#" [varA (lId "r1" 1), numA 255]))
                ( mlet
                    (lInt "r3" 3)
                    (thunkRhs (iop "uncheckedIShl#" [numA 15, numA 4]))
                    ( mlet
                        (lInt "r4" 4)
                        (thunkRhs (iop "uncheckedIShr#" [numA 240, numA 4]))
                        ( mlet
                            (lInt "r5" 5)
                            (thunkRhs (iop "uncheckedShiftRL#" [numA 240, numA 4]))
                            (mlet (lInt "s" 6) (thunkRhs (iop "+#" [varA (lId "r2" 2), varA (lId "r4" 4)])) (iop "+#" [varA (lId "s" 6), varA (lId "r5" 5)]))
                    )
                )
            )
        ))

-- | Variable-count shifts over the real GHC 9.14 primop names
-- (@uncheckedShiftL#@\/@uncheckedShiftRL#@ and @uncheckedIShiftL#@\/
-- @uncheckedIShiftRA#@\/@uncheckedIShiftRL#@). Amounts arrive as
-- function parameters, so both the 0-pass and 6-pass runs must take
-- the register-count path (@LSLV@\/@LSRV@\/@ASRV@); on
-- @aarch64-darwin@ the Mach-O image live-runs to @125@.
progVarShift :: Prog
progVarShift =
  ( "varShift"
  , mkModule [] [] [fnItem shf, fnItem mainFn]
  , "125\n"
  )
  where
    shf =
      gFn
        "shf"
        [lInt "v" 1, lInt "w" 2, lInt "u" 3, lInt "n" 4, lInt "m" 5]
        ( mlet
            (lInt "s1" 6)
            (thunkRhs (iop "uncheckedShiftL#" [varA (lId "v" 1), varA (lId "n" 4)]))
            ( mlet
                (lInt "s2" 7)
                (thunkRhs (iop "uncheckedShiftRL#" [varA (lId "w" 2), varA (lId "m" 5)]))
                ( mlet
                    (lInt "s3" 8)
                    (thunkRhs (iop "uncheckedIShiftL#" [varA (lId "v" 1), varA (lId "n" 4)]))
                    ( mlet
                        (lInt "s4" 9)
                        (thunkRhs (iop "uncheckedIShiftRA#" [varA (lId "u" 3), varA (lId "m" 5)]))
                        ( mlet
                            (lInt "s5" 10)
                            (thunkRhs (iop "uncheckedIShiftRL#" [varA (lId "w" 2), varA (lId "m" 5)]))
                            ( mlet
                                (lInt "t1" 11)
                                (thunkRhs (iop "+#" [varA (lId "s1" 6), varA (lId "s2" 7)]))
                                ( mlet
                                    (lInt "t2" 12)
                                    (thunkRhs (iop "+#" [varA (lId "t1" 11), varA (lId "s3" 8)]))
                                    ( mlet
                                        (lInt "t3" 13)
                                        (thunkRhs (iop "+#" [varA (lId "t2" 12), varA (lId "s4" 9)]))
                                        (iop "+#" [varA (lId "t3" 13), varA (lId "s5" 10)])
                                    )
                                )
                            )
                        )
                    )
                )
            )
        )
    -- Amounts 68 alias to 4 on every lane (@LSLV@ low 6 bits, @D3@ CL
    -- masking, WasmGC @i64.shl@ mod 64), so @125@ also pins masking
    -- parity across backends.
    mainFn = gFn "main" [] (dcall "shf" [numA 3, numA 240, numA (-16), numA 68, numA 68])

-- | Word bit-count and byteswap over the real GHC 9.14 direct primops
-- (@popCnt64#@\/@popCnt#@, @clz64#@\/@clz#@, @ctz64#@\/@ctz#@,
-- @byteSwap64#@\/@byteSwap#@). The @Word#@\/@Word64#@ spellings share the
-- 64-bit machine model, so each pair lowers identically. The worker sums
-- all eight primops over @(0, maxBound)@ and @(1, 0x0123456789ABCDEF)@,
-- covering zero, all-ones and patterned inputs (zero maps to 64 for
-- @clz64#@\/@ctz64#@ on every lane); on @aarch64-darwin@ the Mach-O
-- image live-runs to @17351713545959842855@.
progBitCount :: Prog
progBitCount =
  ( "bitCount"
  , mkModule [] [] [fnItem bc, fnItem mainFn]
  , "17351713545959842855\n"
  )
  where
    bc =
      gFn
        "bc"
        [lInt "v" 1, lInt "w" 2]
        ( mlet
            (lInt "p1" 3)
            (thunkRhs (iop "popCnt64#" [varA (lId "v" 1)]))
            ( mlet
                (lInt "c1" 4)
                (thunkRhs (iop "clz64#" [varA (lId "v" 1)]))
                ( mlet
                    (lInt "t1" 5)
                    (thunkRhs (iop "ctz64#" [varA (lId "v" 1)]))
                    ( mlet
                        (lInt "s1" 6)
                        (thunkRhs (iop "byteSwap64#" [varA (lId "v" 1)]))
                        ( mlet
                            (lInt "p2" 7)
                            (thunkRhs (iop "popCnt#" [varA (lId "w" 2)]))
                            ( mlet
                                (lInt "c2" 8)
                                (thunkRhs (iop "clz#" [varA (lId "w" 2)]))
                                ( mlet
                                    (lInt "t2" 9)
                                    (thunkRhs (iop "ctz#" [varA (lId "w" 2)]))
                                    ( mlet
                                        (lInt "s2" 10)
                                        (thunkRhs (iop "byteSwap#" [varA (lId "w" 2)]))
                                        ( mlet
                                            (lInt "a1" 11)
                                            (thunkRhs (iop "+#" [varA (lId "p1" 3), varA (lId "c1" 4)]))
                                            ( mlet
                                                (lInt "a2" 12)
                                                (thunkRhs (iop "+#" [varA (lId "a1" 11), varA (lId "t1" 5)]))
                                                ( mlet
                                                    (lInt "a3" 13)
                                                    (thunkRhs (iop "+#" [varA (lId "a2" 12), varA (lId "s1" 6)]))
                                                    ( mlet
                                                        (lInt "a4" 14)
                                                        (thunkRhs (iop "+#" [varA (lId "a3" 13), varA (lId "p2" 7)]))
                                                        ( mlet
                                                            (lInt "a5" 15)
                                                            (thunkRhs (iop "+#" [varA (lId "a4" 14), varA (lId "c2" 8)]))
                                                            ( mlet
                                                                (lInt "a6" 16)
                                                                (thunkRhs (iop "+#" [varA (lId "a5" 15), varA (lId "t2" 9)]))
                                                                (iop "+#" [varA (lId "a6" 16), varA (lId "s2" 10)])
                                                            )
                                                        )
                                                    )
                                                )
                                            )
                                        )
                                    )
                                )
                            )
                        )
                    )
                )
            )
        )
    mainFn =
      gFn
        "main"
        []
        ( mlet
            (lInt "r1" 17)
            (thunkRhs (dcall "bc" [numA 0, numA 18446744073709551615]))
            (mlet (lInt "r2" 18) (thunkRhs (dcall "bc" [numA 1, numA 81985529216486895])) (iop "+#" [varA (lId "r1" 17), varA (lId "r2" 18)]))
        )

-- | Spectral-style @Double#@ loop over the real GHC 9.14 primops
-- (@int2Double#@, @/##@, @sqrtDouble#@, @*##@, @+##@ with an @Int#@
-- counter): @acc = sum_{i=1..1250} sqrt (i/3) * i@, the seed-1 point
-- of the triad's embedded spectral oracle. The loop counter stays on
-- the proven @Int#@ lane (@>#@\/@+#@); only the accumulator and the
-- summand ride the @Double#@ lane as @u64@ bit patterns. On
-- @aarch64-darwin@ the Mach-O image live-runs to
-- @4713117730984616526@.
progDoubleSpectral :: Prog
progDoubleSpectral =
  ( "doubleSpectral"
  , mkModule [] [] [fnItem ds, fnItem mainFn]
  , "4713117730984616526\n"
  )
  where
    acc = lId "acc" 1
    i = lId "i" 2
    sv = lId "sv" 3
    ds =
      gFn
        "ds"
        [lInt "acc" 1, lInt "i" 2, lInt "sv" 3]
        ( caseInt
            (iop ">#" [varA i, numA 1250])
            (lInt "c" 4)
            [ litAlt 1 (MVar acc)
            , defAlt
                []
                ( mlet
                    (lInt "di" 5)
                    (thunkRhs (iop "int2Double#" [varA i]))
                    ( mlet
                        (lInt "t" 6)
                        (thunkRhs (iop "/##" [varA (lId "di" 5), varA sv]))
                        ( mlet
                            (lInt "r" 7)
                            (thunkRhs (iop "sqrtDouble#" [varA (lId "t" 6)]))
                            ( mlet
                                (lInt "p" 8)
                                (thunkRhs (iop "*##" [varA (lId "r" 7), varA (lId "di" 5)]))
                                ( mlet
                                    (lInt "a" 9)
                                    (thunkRhs (iop "+##" [varA acc, varA (lId "p" 8)]))
                                    ( mlet
                                        (lInt "j" 10)
                                        (thunkRhs (iop "+#" [varA i, numA 1]))
                                        (dcall "ds" [varA (lId "a" 9), varA (lId "j" 10), varA sv])
                                    )
                                )
                            )
                        )
                    )
                )
            ]
        )
    mainFn =
      gFn
        "main"
        []
        ( mlet
            (lInt "sv" 11)
            (thunkRhs (iop "int2Double#" [numA 3]))
            (dcall "ds" [numA 0, numA 1, varA (lId "sv" 11)])
        )

-- | Straight-line @Double#@ checksum over the whole spectral-slice
-- family: @+##@\/@-##@\/@*##@\/@/##@, @negateDouble#@, @sqrtDouble#@,
-- all six @Double#@ comparisons (including @NaN@ vectors, which read
-- @0@ for @==##@\/@<##@\/@<=##@\/@>##@\/@>=##@ and @1@ for @\/=##@),
-- @int2Double#@, @word2Double#@ (of @maxBound@, rounding once to
-- @2^64@), and @double2Int#@ (of @-83.0@ and the register @41.0@).
-- Register operands arrive as parameters (@1.5@, @2.5@, @maxBound@,
-- @41@); the rest are @DoubleBits@ literals. Every term is summed as
-- @u64@ mod @2^64@ (like @progBitCount@), so the single printed word
-- @322260700836030019@ pins all fifteen primops bit-for-bit on every
-- lane.
progDoubleStraight :: Prog
progDoubleStraight =
  ( "doubleStraight"
  , mkModule [] [] [fnItem dqA, fnItem dqB, fnItem dqC, fnItem mainFn]
  , "322260700836030019\n"
  )
  where
    nan = dblA "7FF8000000000000"
    -- | Arithmetic rows plus their @u64@ partial sum (12 frame slots).
    dqA =
      gFn
        "dqA"
        [lInt "a" 1, lInt "b" 2]
        ( mlet
            (lInt "d1" 3)
            (thunkRhs (iop "+##" [varA (lId "a" 1), dblA "4002000000000000"]))
            ( mlet
                (lInt "d2" 4)
                (thunkRhs (iop "-##" [dblA "4016000000000000", varA (lId "b" 2)]))
                ( mlet
                    (lInt "d3" 5)
                    (thunkRhs (iop "*##" [varA (lId "a" 1), dblA "C000000000000000"]))
                    ( mlet
                        (lInt "d4" 6)
                        (thunkRhs (iop "/##" [dblA "401C000000000000", varA (lId "b" 2)]))
                        ( mlet
                            (lInt "d5" 7)
                            (thunkRhs (iop "negateDouble#" [varA (lId "a" 1)]))
                            ( mlet
                                (lInt "d6" 8)
                                (thunkRhs (iop "sqrtDouble#" [dblA "4062000000000000"]))
                                (sumLets [("d1", 3), ("d2", 4), ("d3", 5), ("d4", 6), ("d5", 7), ("d6", 8)] 9)
                            )
                        )
                    )
                )
            )
        )
    -- | Ordered-comparison rows plus their partial sum (12 slots).
    dqB =
      gFn
        "dqB"
        [lInt "a" 1, lInt "b" 2]
        ( mlet
            (lInt "e1" 3)
            (thunkRhs (iop "==##" [varA (lId "a" 1), dblA "3FF8000000000000"]))
            ( mlet
                (lInt "e2" 4)
                (thunkRhs (iop "/=##" [varA (lId "a" 1), varA (lId "b" 2)]))
                ( mlet
                    (lInt "e3" 5)
                    (thunkRhs (iop "<##" [varA (lId "a" 1), varA (lId "b" 2)]))
                    ( mlet
                        (lInt "e4" 6)
                        (thunkRhs (iop "<=##" [varA (lId "b" 2), varA (lId "b" 2)]))
                        ( mlet
                            (lInt "e5" 7)
                            (thunkRhs (iop ">##" [varA (lId "b" 2), varA (lId "a" 1)]))
                            ( mlet
                                (lInt "e6" 8)
                                (thunkRhs (iop ">=##" [varA (lId "b" 2), varA (lId "b" 2)]))
                                (sumLets [("e1", 3), ("e2", 4), ("e3", 5), ("e4", 6), ("e5", 7), ("e6", 8)] 9)
                            )
                        )
                    )
                )
            )
        )
    -- | @NaN@ vectors, conversions, and their partial sum (23 slots:
    -- four params plus ten terms plus nine partial sums).
    dqC =
      gFn
        "dqC"
        [lInt "a" 1, lInt "b" 2, lInt "c" 3, lInt "n" 4]
        ( mlet
            (lInt "f1" 5)
            (thunkRhs (iop "==##" [nan, nan]))
            ( mlet
                (lInt "f2" 6)
                (thunkRhs (iop "/=##" [nan, dblA "3FF0000000000000"]))
                ( mlet
                    (lInt "f3" 7)
                    (thunkRhs (iop "<##" [nan, varA (lId "a" 1)]))
                    ( mlet
                        (lInt "f4" 8)
                        (thunkRhs (iop "<=##" [varA (lId "a" 1), nan]))
                        ( mlet
                            (lInt "f5" 9)
                            (thunkRhs (iop ">##" [nan, varA (lId "b" 2)]))
                            ( mlet
                                (lInt "f6" 10)
                                (thunkRhs (iop ">=##" [nan, nan]))
                                ( mlet
                                    (lInt "w" 11)
                                    (thunkRhs (iop "word2Double#" [varA (lId "c" 3)]))
                                    ( mlet
                                        (lInt "v" 12)
                                        (thunkRhs (iop "int2Double#" [varA (lId "n" 4)]))
                                        ( mlet
                                            (lInt "z1" 13)
                                            (thunkRhs (iop "double2Int#" [dblA "C054C00000000000"]))
                                            ( mlet
                                                (lInt "z2" 14)
                                                (thunkRhs (iop "double2Int#" [varA (lId "v" 12)]))
                                                (sumLets [("f1", 5), ("f2", 6), ("f3", 7), ("f4", 8), ("f5", 9), ("f6", 10), ("w", 11), ("v", 12), ("z1", 13), ("z2", 14)] 15)
                                            )
                                        )
                                    )
                                )
                            )
                        )
                    )
                )
            )
        )
    mainFn =
      gFn
        "main"
        []
        ( mlet
            (lInt "r1" 15)
            (thunkRhs (dcall "dqA" [dblA "3FF8000000000000", dblA "4004000000000000"]))
            ( mlet
                (lInt "r2" 16)
                (thunkRhs (dcall "dqB" [dblA "3FF8000000000000", dblA "4004000000000000"]))
                ( mlet
                    (lInt "r3" 17)
                    (thunkRhs (dcall "dqC" [dblA "3FF8000000000000", dblA "4004000000000000", numA 18446744073709551615, numA 41]))
                    ( mlet
                        (lInt "s" 18)
                        (thunkRhs (iop "+#" [varA (lId "r1" 15), varA (lId "r2" 16)]))
                        (iop "+#" [varA (lId "s" 18), varA (lId "r3" 17)])
                    )
                )
            )
        )

-- | Left-nested @+#@ sum of the bound terms (mod @2^64@), one let
-- per partial sum starting at the given ord. Shared by the checksum
-- images ('progDoubleStraight', 'progByteArrayWriteIndex',
-- 'progByteArrayCopy', 'progByteArrayCompare').
sumLets :: [(String, Integer)] -> Integer -> MstgExpr
sumLets [] _ = MLit (NumberLit "int" "0")
sumLets (first : more) k = go first more k
  where
    go acc [] _ = MVar (lId (fst acc) (snd acc))
    go acc ((nm2, od2) : rest) j =
      mlet
        (lInt ("t" ++ show j) j)
        (thunkRhs (iop "+#" [varA (lId (fst acc) (snd acc)), varA (lId nm2 od2)]))
        (go ("t" ++ show j, j) rest (j + 1))

-- | @newByteArray#@\/@writeWord8Array#@\/@indexWord8Array#@ over one
-- 16-byte cell (see Note [Heap byte arrays] in 'MstgToArm64Atoms'):
-- slots 0, 1, 2 and 15 hold @65@, @66@, @255@ and @7@, the four reads
-- sum to @393@ (writes yield @0@). Every effect binding is used, so no
-- write is dropped as a dead thunk.
progByteArrayWriteIndex :: Prog
progByteArrayWriteIndex =
  ( "byteWriteIndex"
  , mkModule [] [] [fnItem mainFn]
  , "393\n"
  )
  where
    mainFn =
      gFn
        "main"
        []
        ( mlet
            (lPtr "a" 1)
            (thunkRhs (iop "newByteArray#" [numA 16]))
            ( mlet
                (lInt "w0" 2)
                (thunkRhs (iop "writeWord8Array#" [varA (lId "a" 1), numA 0, numA 65]))
                ( mlet
                    (lInt "w1" 3)
                    (thunkRhs (iop "writeWord8Array#" [varA (lId "a" 1), numA 1, numA 66]))
                    ( mlet
                        (lInt "w2" 4)
                        (thunkRhs (iop "writeWord8Array#" [varA (lId "a" 1), numA 2, numA 255]))
                        ( mlet
                            (lInt "w3" 5)
                            (thunkRhs (iop "writeWord8Array#" [varA (lId "a" 1), numA 15, numA 7]))
                            ( mlet
                                (lInt "r0" 6)
                                (thunkRhs (iop "indexWord8Array#" [varA (lId "a" 1), numA 0]))
                                ( mlet
                                    (lInt "r1" 7)
                                    (thunkRhs (iop "indexWord8Array#" [varA (lId "a" 1), numA 1]))
                                    ( mlet
                                        (lInt "r2" 8)
                                        (thunkRhs (iop "indexWord8Array#" [varA (lId "a" 1), numA 2]))
                                        ( mlet
                                            (lInt "r3" 9)
                                            (thunkRhs (iop "indexWord8Array#" [varA (lId "a" 1), numA 15]))
                                            (sumLets [("w0", 2), ("w1", 3), ("w2", 4), ("w3", 5), ("r0", 6), ("r1", 7), ("r2", 8), ("r3", 9)] 10)
                                        )
                                    )
                                )
                            )
                        )
                    )
                )
            )
        )

-- | @copyByteArray#@ across two 8-byte cells: @10@, @20@, @30@, @200@
-- land in the destination and sum to @260@ (the copy itself yields
-- @0@, like the writes).
progByteArrayCopy :: Prog
progByteArrayCopy =
  ( "byteArrayCopy"
  , mkModule [] [] [fnItem mainFn]
  , "260\n"
  )
  where
    mainFn =
      gFn
        "main"
        []
        ( mlet
            (lPtr "s" 1)
            (thunkRhs (iop "newByteArray#" [numA 8]))
            ( mlet
                (lInt "w0" 2)
                (thunkRhs (iop "writeWord8Array#" [varA (lId "s" 1), numA 0, numA 10]))
                ( mlet
                    (lInt "w1" 3)
                    (thunkRhs (iop "writeWord8Array#" [varA (lId "s" 1), numA 1, numA 20]))
                    ( mlet
                        (lInt "w2" 4)
                        (thunkRhs (iop "writeWord8Array#" [varA (lId "s" 1), numA 2, numA 30]))
                        ( mlet
                            (lInt "w3" 5)
                            (thunkRhs (iop "writeWord8Array#" [varA (lId "s" 1), numA 3, numA 200]))
                            ( mlet
                                (lPtr "d" 6)
                                (thunkRhs (iop "newByteArray#" [numA 8]))
                                ( mlet
                                    (lInt "c" 7)
                                    (thunkRhs (iop "copyByteArray#" [varA (lId "s" 1), numA 0, varA (lId "d" 6), numA 0, numA 4]))
                                    ( mlet
                                        (lInt "r0" 8)
                                        (thunkRhs (iop "indexWord8Array#" [varA (lId "d" 6), numA 0]))
                                        ( mlet
                                            (lInt "r1" 9)
                                            (thunkRhs (iop "indexWord8Array#" [varA (lId "d" 6), numA 1]))
                                            ( mlet
                                                (lInt "r2" 10)
                                                (thunkRhs (iop "indexWord8Array#" [varA (lId "d" 6), numA 2]))
                                                ( mlet
                                                    (lInt "r3" 11)
                                                    (thunkRhs (iop "indexWord8Array#" [varA (lId "d" 6), numA 3]))
                                                    (sumLets [("w0", 2), ("w1", 3), ("w2", 4), ("w3", 5), ("c", 7), ("r0", 8), ("r1", 9), ("r2", 10), ("r3", 11)] 12)
                                                )
                                            )
                                        )
                                    )
                                )
                            )
                        )
                    )
                )
            )
        )

-- | @compareByteArrays#@ over two 8-byte cells (@65,66,67@ vs
-- @65,66,68@): the 2-byte equal prefix reads @0@, the 3-byte spans
-- read @-1@ and @+1@ (@memcmp@ order), and the empty span reads @0@.
-- The weighted checksum @e0 + 7*e1 + 13*e2 + 101*e3 + 1111 = 1117@
-- pins every row bit-for-bit (a stuck-at-zero compare reads @1111@).
-- The six @writeWord8Array#@ bindings yield @0@ and are added into the
-- tail sum below: every effect binding is used, so no write is dropped
-- as a dead thunk by the 6-pass optimiser (which folds pure dead lets).
progByteArrayCompare :: Prog
progByteArrayCompare =
  ( "byteArrayCompare"
  , mkModule [] [] [fnItem mainFn]
  , "1117\n"
  )
  where
    mainFn =
      gFn
        "main"
        []
        ( mlet
            (lPtr "a" 1)
            (thunkRhs (iop "newByteArray#" [numA 8]))
            ( mlet
                (lInt "w0" 2)
                (thunkRhs (iop "writeWord8Array#" [varA (lId "a" 1), numA 0, numA 65]))
                ( mlet
                    (lInt "w1" 3)
                    (thunkRhs (iop "writeWord8Array#" [varA (lId "a" 1), numA 1, numA 66]))
                    ( mlet
                        (lInt "w2" 4)
                        (thunkRhs (iop "writeWord8Array#" [varA (lId "a" 1), numA 2, numA 67]))
                        ( mlet
                            (lPtr "b" 5)
                            (thunkRhs (iop "newByteArray#" [numA 8]))
                            ( mlet
                                (lInt "v0" 6)
                                (thunkRhs (iop "writeWord8Array#" [varA (lId "b" 5), numA 0, numA 65]))
                                ( mlet
                                    (lInt "v1" 7)
                                    (thunkRhs (iop "writeWord8Array#" [varA (lId "b" 5), numA 1, numA 66]))
                                    ( mlet
                                        (lInt "v2" 8)
                                        (thunkRhs (iop "writeWord8Array#" [varA (lId "b" 5), numA 2, numA 68]))
                                        ( mlet
                                            (lInt "e0" 9)
                                            (thunkRhs (iop "compareByteArrays#" [varA (lId "a" 1), numA 0, varA (lId "b" 5), numA 0, numA 2]))
                                            ( mlet
                                                (lInt "e1" 10)
                                                (thunkRhs (iop "compareByteArrays#" [varA (lId "a" 1), numA 0, varA (lId "b" 5), numA 0, numA 3]))
                                                ( mlet
                                                    (lInt "e2" 11)
                                                    (thunkRhs (iop "compareByteArrays#" [varA (lId "b" 5), numA 0, varA (lId "a" 1), numA 0, numA 3]))
                                                    ( mlet
                                                        (lInt "e3" 12)
                                                        (thunkRhs (iop "compareByteArrays#" [varA (lId "a" 1), numA 0, varA (lId "a" 1), numA 0, numA 0]))
                                                        ( mlet
                                                            (lInt "m1" 13)
                                                            (thunkRhs (iop "*#" [numA 7, varA (lId "e1" 10)]))
                                                            ( mlet
                                                                (lInt "m2" 14)
                                                                (thunkRhs (iop "*#" [numA 13, varA (lId "e2" 11)]))
                                                                ( mlet
                                                                    (lInt "m3" 15)
                                                                    (thunkRhs (iop "*#" [numA 101, varA (lId "e3" 12)]))
                                                                    ( mlet
                                                                        (lInt "s1" 16)
                                                                        (thunkRhs (iop "+#" [varA (lId "e0" 9), varA (lId "m1" 13)]))
                                                                        ( mlet
                                                                            (lInt "s2" 17)
                                                                            (thunkRhs (iop "+#" [varA (lId "s1" 16), varA (lId "m2" 14)]))
                                                                            ( mlet
                                                                                (lInt "s3" 18)
                                                                                (thunkRhs (iop "+#" [varA (lId "s2" 17), varA (lId "m3" 15)]))
                                                                                ( mlet
                                                                                    (lInt "s4" 19)
                                                                                    (thunkRhs (iop "+#" [varA (lId "s3" 18), varA (lId "w0" 2)]))
                                                                                    ( mlet
                                                                                        (lInt "s5" 20)
                                                                                        (thunkRhs (iop "+#" [varA (lId "s4" 19), varA (lId "w1" 3)]))
                                                                                        ( mlet
                                                                                            (lInt "s6" 21)
                                                                                            (thunkRhs (iop "+#" [varA (lId "s5" 20), varA (lId "w2" 4)]))
                                                                                            ( mlet
                                                                                                (lInt "s7" 22)
                                                                                                (thunkRhs (iop "+#" [varA (lId "s6" 21), varA (lId "v0" 6)]))
                                                                                                ( mlet
                                                                                                    (lInt "s8" 23)
                                                                                                    (thunkRhs (iop "+#" [varA (lId "s7" 22), varA (lId "v1" 7)]))
                                                                                                    ( mlet
                                                                                                        (lInt "s9" 24)
                                                                                                        (thunkRhs (iop "+#" [varA (lId "s8" 23), varA (lId "v2" 8)]))
                                                                                                        (iop "+#" [varA (lId "s9" 24), numA 1111])
                                                                                                    )
                                                                                                )
                                                                                            )
                                                                                        )
                                                                                    )
                                                                                )
                                                                            )
                                                                        )
                                                                    )
                                                                )
                                                            )
                                                        )
                                                    )
                                                )
                                            )
                                        )
                                    )
                                )
                            )
                        )
                    )
                )
            )
        )

-- | Multi-module pair: @Lib.bmstg@ defines @libAdd7@, @Main.bmstg@ calls it.
libModule :: MstgModule
libModule =
  (mkModule [] [] [fnItem (gFn "libAdd7" [lInt "x" 1] (iop "+#" [varA (lId "x" 1), numA 7]))])
    { mstgUnit = "lib"
    , mstgName = "Lib"
    }

mainModule :: MstgModule
mainModule = mkModule [] [] [fnItem (gFn "main" [] (MDirectCall (MstgIdent (Just "lib") (Just "Lib") "v" "libAdd7" Nothing Nothing) [numA 35] [intRep]))]

-- | @main@ body shared by both CAS modules: sums @w1(1)..w8(8)@.
casMainBody :: MstgExpr
casMainBody =
  mlet
    (lInt "a1" 11)
    (thunkRhs (dcall "w1" [numA 1]))
    ( mlet
        (lInt "a2" 12)
        (thunkRhs (dcall "w2" [numA 2]))
        ( mlet
            (lInt "a3" 13)
            (thunkRhs (dcall "w3" [numA 3]))
            ( mlet
                (lInt "a4" 14)
                (thunkRhs (dcall "w4" [numA 4]))
                ( mlet
                    (lInt "a5" 15)
                    (thunkRhs (dcall "w5" [numA 5]))
                    ( mlet
                        (lInt "a6" 16)
                        (thunkRhs (dcall "w6" [numA 6]))
                        ( mlet
                            (lInt "a7" 17)
                            (thunkRhs (dcall "w7" [numA 7]))
                            ( mlet
                                (lInt "a8" 18)
                                (thunkRhs (dcall "w8" [numA 8]))
                                ( mlet
                                    (lInt "s12" 19)
                                    (thunkRhs (iop "+#" [varA (lId "a1" 11), varA (lId "a2" 12)]))
                                    ( mlet
                                        (lInt "s34" 20)
                                        (thunkRhs (iop "+#" [varA (lId "a3" 13), varA (lId "a4" 14)]))
                                        ( mlet
                                            (lInt "s56" 21)
                                            (thunkRhs (iop "+#" [varA (lId "a5" 15), varA (lId "a6" 16)]))
                                            ( mlet
                                                (lInt "s78" 22)
                                                (thunkRhs (iop "+#" [varA (lId "a7" 17), varA (lId "a8" 18)]))
                                                ( mlet
                                                    (lInt "t1" 23)
                                                    (thunkRhs (iop "+#" [varA (lId "s12" 19), varA (lId "s34" 20)]))
                                                    (mlet (lInt "t2" 24) (thunkRhs (iop "+#" [varA (lId "s56" 21), varA (lId "s78" 22)])) (iop "+#" [varA (lId "t1" 23), varA (lId "t2" 24)]))
                                            )
                                        )
                                    )
                                )
                            )
                        )
                    )
                )
            )
        )
    ))

-- | Ten-binding CAS module: @main@, eight workers, one dead binding.
casModule :: MstgModule
casModule = mkModule [] [] ([fnItem (gFn "main" [] casMainBody)] ++ [fnItem (worker n) | n <- [1 .. 8 :: Integer]] ++ [fnItem dead])
  where
    worker n = gFn ("w" ++ show n) [lInt "x" 1] (iop "+#" [varA (lId "x" 1), numA n])
    dead = gFn "dead" [lInt "x" 1] (iop "+#" [varA (lId "x" 1), numA 999])

-- | CAS module with only @w5@ edited (@+# x 5@ -> @+# x 50@).
casModuleEdited :: MstgModule
casModuleEdited = mkModule [] [] ([fnItem (gFn "main" [] casMainBody)] ++ [fnItem (workerE n) | n <- [1 .. 8 :: Integer]] ++ [fnItem deadE])
  where
    workerE n
      | n == 5 = gFn "w5" [lInt "x" 1] (iop "+#" [varA (lId "x" 1), numA 50])
      | otherwise = gFn ("w" ++ show n) [lInt "x" 1] (iop "+#" [varA (lId "x" 1), numA n])
    deadE = gFn "dead" [lInt "x" 1] (iop "+#" [varA (lId "x" 1), numA 999])

-- | Hot-patch module: @main@ references both workers so both link.
hotModule :: MstgModule
hotModule =
  mkModule
    []
    []
    [ fnItem (gFn "pa" [lInt "x" 1] (iop "+#" [varA (lId "x" 1), numA 1]))
    , fnItem (gFn "pb" [lInt "x" 1] (iop "+#" [varA (lId "x" 1), numA 2]))
    , fnItem mainFn
    ]
  where
    mainFn =
      gFn
        "main"
        []
        ( mlet
            (lInt "a" 11)
            (thunkRhs (dcall "pa" [numA 10]))
            (mlet (lInt "b" 12) (thunkRhs (dcall "pb" [numA 20])) (mlet (lInt "z" 13) (thunkRhs (iop "*#" [varA (lId "b" 12), numA 0])) (iop "+#" [varA (lId "a" 11), varA (lId "z" 13)])))
        )

-- ------------------------------------------------------------ suites

allProgs :: [Prog]
allProgs =
  [ progFib
  , progTak
  , progCollatz
  , progTailSum
  , progMutual
  , progTree
  , progMapFold
  , progNQueens
  , progDiamond
  , progQuotRem
  , progBitops
  , progVarShift
  , progBitCount
  , progDoubleSpectral
  , progDoubleStraight
  , progByteArrayWriteIndex
  , progByteArrayCopy
  , progByteArrayCompare
  ]

-- | Compile one program (both opt levels, three targets), verify all
-- images, and live-run the Mach-O build when on @aarch64-darwin@.
programSuite :: Counts -> String -> IO Counts
programSuite ref0 tmp = foldr perProg (return ref0) allProgs
  where
    perProg (name, mm, want) acc = do
      ref <- acc
      ref1 <- roundtripCheck ref name mm
      ref2 <- optRun ref1 name mm want False tmp
      optRun ref2 name mm want True tmp
    roundtripCheck ref name mm = do
      ref1 <- ok ref ("roundtrip-text-" ++ name) (thawText (freezeText mm) == Right mm)
      ref2 <- ok ref1 ("roundtrip-binary-" ++ name) (thawBinary (freezeBinary mm) == Right mm)
      ok ref2 ("freeze-deterministic-" ++ name) (freezeBinary mm == freezeBinary mm)
    optRun ref name mm want doOpt tmpDir = do
      let tag = name ++ "-opt" ++ (if doOpt then "6" else "0")
      (ref1, cnD) <- expectRight ref ("lower-darwin-" ++ tag) (compileMstgModuleWithOpt DarwinArm64 doOpt mm)
      (ref2, cnL) <- expectRight ref1 ("lower-linux-" ++ tag) (compileMstgModuleWithOpt LinuxArm64 doOpt mm)
      (ref3, reachD) <- linkD ref2 tag cnD
      (ref4, reachL) <- linkL ref3 tag cnL
      (ref5, machImg) <- machoEmit ref4 tag name cnD reachD
      ref6 <- elfEmit ref5 tag name cnL reachL
      ref7 <- peEmit ref6 tag name cnD reachD
      ref8 <- coldTrace ref7 tag cnD
      if isDarwin then runLive ref8 tmpDir ("wo31-" ++ tag) machImg want else ok ref8 ("live-skip-" ++ tag) True
    linkD ref tag cn = do
      (ref1, reach) <- expectRight ref ("reachable-darwin-" ++ tag) (linkReachable DarwinArm64 (cnStore cn) (cnEntry cn))
      ref2 <- ok ref1 ("entry-darwin-" ++ tag) (cnEntry cn == "_main")
      return (ref2, reach)
    linkL ref tag cn = do
      (ref1, reach) <- expectRight ref ("reachable-linux-" ++ tag) (linkReachable LinuxArm64 (cnStore cn) (cnEntry cn))
      ref2 <- ok ref1 ("entry-linux-" ++ tag) (cnEntry cn == "main")
      return (ref2, reach)
    machoEmit ref tag name cn reach = do
      (ref1, img) <- expectRight ref ("macho-emit-" ++ tag) (emitMachOWithGot reach (cnEntry cn) name (cnColdBytes cn) (cnGotSyms cn))
      (ref2, info) <- expectRight ref1 ("macho-verify-" ++ tag) (verifyMachOWithGot img)
      ref3 <- ok ref2 ("macho-slots-" ++ tag) (miGotNSlots info == length (cnGotSyms cn))
      (ref4, img2) <- expectRight ref3 ("macho-emit2-" ++ tag) (emitMachOWithGot reach (cnEntry cn) name (cnColdBytes cn) (cnGotSyms cn))
      ref5 <- ok ref4 ("macho-deterministic-" ++ tag) (img == img2)
      ref6 <- okFails ref5 ("macho-truncate-" ++ tag) (verifyMachOWithGot (B.take (B.length img - 64) img))
      return (ref6, img)
    elfEmit ref tag _name cn reach = do
      (ref1, img) <- expectRight ref ("elf-emit-" ++ tag) (emitElfWithGot ElfPie ElfAarch64 reach "main" (cnColdBytes cn) (cnGotSyms cn))
      (ref2, info) <- expectRight ref1 ("elf-verify-" ++ tag) (verifyElfWithGot ElfPie ElfAarch64 img)
      ref3 <- ok ref2 ("elf-slots-" ++ tag) (length (egiGotSlots info) == length (cnGotSyms cn))
      (ref4, img2) <- expectRight ref3 ("elf-emit2-" ++ tag) (emitElfWithGot ElfPie ElfAarch64 reach "main" (cnColdBytes cn) (cnGotSyms cn))
      ref5 <- ok ref4 ("elf-deterministic-" ++ tag) (img == img2)
      okFails ref5 ("elf-truncate-" ++ tag) (verifyElfWithGot ElfPie ElfAarch64 (B.take (B.length img - 64) img))
    peEmit ref tag _name cn reach = do
      let reachPE = filter (not . any (`elem` [ghcEntryGotSymbol, ghcColdTableSymbol]) . atomExports) reach
      (ref1, img) <- expectRight ref ("pe-emit-" ++ tag) (emitPeWithGot PeArm64 PeExe reachPE "_main" [] (cnColdBytes cn) (cnGotSyms cn))
      (ref2, info) <- expectRight ref1 ("pe-verify-" ++ tag) (verifyPeWithGot PeArm64 PeExe img)
      ref3 <- ok ref2 ("pe-slots-" ++ tag) (length (pgiGotSlots info) == length (cnGotSyms cn))
      (ref4, img2) <- expectRight ref3 ("pe-emit2-" ++ tag) (emitPeWithGot PeArm64 PeExe reachPE "_main" [] (cnColdBytes cn) (cnGotSyms cn))
      ref5 <- ok ref4 ("pe-deterministic-" ++ tag) (img == img2)
      okFails ref5 ("pe-truncate-" ++ tag) (verifyPeWithGot PeArm64 PeExe (B.take (B.length img - 64) img))
    coldTrace ref tag cn = do
      (ref1, pairs) <- expectRight ref ("cold-decode-" ++ tag) (coldTableFromBytes (cnColdBytes cn) 0)
      ref2 <- ok ref1 ("cold-count-" ++ tag) (length pairs == Map.size (unRegistry (cnRegistry cn)))
      case [iid | (iid, e) <- pairs, ieClosureKind e == KindCon, iePtrWords e == 2] of
        (conIid : _) -> do
          let hdr = packClosureHeader conIid 2 KindCon
              heap = Map.fromList [(0x1000, [hdr, 0x2000, 0x3000]), (0x2000, [hdr, 0x2000, 0x2000]), (0x3000, [hdr, 0x3000, 0x3000])]
              look i = lookup i pairs
          (ref3, reached) <- expectRight ref2 ("trace-reach-" ++ tag) (traceHeapViaColdInfoTable look heap [0x1000])
          ref4 <- ok ref3 ("trace-set-" ++ tag) (reached == [0x1000, 0x2000, 0x3000])
          okFails ref4 ("trace-unknown-" ++ tag) (traceHeapViaColdInfoTable look (Map.singleton 0xF000 [packClosureHeader 999 0 KindCon, 0]) [0xF000])
        [] -> ok ref2 ("trace-skip-nocon-" ++ tag) True

-- | CAS accounting: cold build misses everything, warm build hits @10\/10@
-- with zero SCC recompilations, a one-leaf edit hits @9\/10@, and the dead
-- binding leaves zero bytes in the image.
casSuite :: Counts -> String -> IO Counts
casSuite ref0 tmp = do
  let casDir = tmp ++ "/cas"
  createDirectoryIfMissing True casDir
  ref1 <- ok ref0 "cas-keys-10" (length (sccKeysFor DarwinArm64 False casModule) == 10)
  (ref2, mCold) <- expectCas ref1 "cas-cold" (compileWithCas DarwinArm64 casDir False "main" casModule)
  ref3 <- ok ref2 "cas-cold-misses" (maybe False (\(_, s) -> csMisses s == 10 && csHits s == 0) mCold)
  (ref4, mWarm) <- expectCas ref3 "cas-warm" (compileWithCas DarwinArm64 casDir False "main" casModule)
  ref5 <- ok ref4 "cas-warm-hits" (maybe False (\(_, s) -> csHits s == 10 && csMisses s == 0 && csCodegenRuns s == 0) mWarm)
  (ref6, mEdit) <- expectCas ref5 "cas-edit" (compileWithCas DarwinArm64 casDir False "main" casModuleEdited)
  ref7 <- ok ref6 "cas-edit-9of10" (maybe False (\(_, s) -> csHits s == 9 && csMisses s == 1 && csCodegenRuns s == 1) mEdit)
  ref8 <- case mWarm of
    Just (cn, _) -> dceCheck ref7 cn
    Nothing -> ok ref7 "dce-skipped" False
  ref9 <- case mWarm of
    Just (cn, _) -> liveCheck ref8 tmp "cas-orig" cn "72\n"
    Nothing -> ok ref8 "live-skipped-orig" False
  case mEdit of
    Just (cn, _) -> liveCheck ref9 tmp "cas-edit" cn "117\n"
    Nothing -> ok ref9 "live-skipped-edit" False
  where
    expectCas ref tag action = do
      r <- action
      case r of
        Left err -> do
          ref1 <- ok ref (tag ++ "-ok") False
          hPutStrLn stderr ("FAIL: " ++ tag ++ ": " ++ err)
          return (ref1, Nothing)
        Right (cn, stats) -> do
          ref1 <- ok ref (tag ++ "-ok") True
          return (ref1, Just (cn, stats))
    dceCheck ref cn = do
      (ref1, reach) <- expectRight ref "dce-reachable" (linkReachable DarwinArm64 (cnStore cn) (cnEntry cn))
      ref2 <- ok ref1 "dce-drops-dead" (not (any (elem "fn.dead" . atomExports) reach))
      (ref3, img) <- expectRight ref2 "dce-emit" (emitMachOWithGot reach (cnEntry cn) "casdce" (cnColdBytes cn) (cnGotSyms cn))
      ref4 <- ok ref3 "dce-no-dead-syms" (not (any ((== "fn.dead") . fst) (miSymbolsOf img)))
      case [a | a <- Map.elems (cnStore cn), "fn.dead" `elem` atomExports a] of
        (deadAtom : _) -> do
          ref5 <- ok ref4 "dce-no-dead-bytes" (not (atomCode deadAtom `B.isInfixOf` img))
          ok ref5 "dce-image-nonempty" (not (B.null img))
        [] -> ok ref4 "dce-dead-present-in-store" False
    miSymbolsOf bs = case verifyMachOWithGot bs of
      Right info -> miSymbols info
      Left _ -> []
    liveCheck ref dir name cn want = do
      (ref1, reach) <- expectRight ref ("live-reach-" ++ name) (linkReachable DarwinArm64 (cnStore cn) (cnEntry cn))
      (ref2, img) <- expectRight ref1 ("live-emit-" ++ name) (emitMachOWithGot reach (cnEntry cn) name (cnColdBytes cn) (cnGotSyms cn))
      if isDarwin then runLive ref2 dir ("wo31-" ++ name) img want else ok ref2 ("live-skip-" ++ name) True

-- | Sub-millisecond GOT hot-swap at library level and through files.
hotswapSuite :: Counts -> String -> IO Counts
hotswapSuite ref0 tmp = do
  (ref1, cn) <- expectRight ref0 "hot-lower" (compileMstgModuleWithOpt DarwinArm64 False hotModule)
  (ref2, reach) <- expectRight ref1 "hot-reachable" (linkReachable DarwinArm64 (cnStore cn) (cnEntry cn))
  (ref3, img) <- expectRight ref2 "hot-emit" (emitMachOWithGot reach (cnEntry cn) "hot" (cnColdBytes cn) (cnGotSyms cn))
  (ref4, info) <- expectRight ref3 "hot-verify" (verifyMachOWithGot img)
  ref5 <- if isDarwin then runLive ref4 tmp "wo31-hot-v1" img "11\n" else ok ref4 "live-skip-hot-v1" True
  (ref6, vmaPb) <- expectRight ref5 "hot-vma-pb" (maybe (Left "fn.pb missing") Right (lookup "fn.pb" (miSymbols info)))
  t0 <- getCPUTime
  (ref7, patched) <- expectRight ref6 "hot-patch" (patchGotSlotInMachO 1 vmaPb img)
  t1 <- getCPUTime
  ref8 <- ok ref7 "hot-sub-ms" (t1 - t0 < 500000000)
  (ref9, _) <- expectRight ref8 "hot-reverify" (verifyMachOWithGot patched)
  (ref10, goff) <- expectRight ref9 "hot-got-off" (maybe (Left "no got section") Right (miGotFileOff info))
  ref11 <- ok ref10 "hot-text-identical" (B.take goff img == B.take goff patched)
  ref12 <- ok ref11 "hot-slot-changed" (patched /= img)
  ref13 <- if isDarwin then runLive ref12 tmp "wo31-hot-v2" patched "12\n" else ok ref12 "live-skip-hot-v2" True
  let filePath = tmp ++ "/hot-file"
  B.writeFile filePath img
  msReal <- hotPatchGotFile filePath 1 vmaPb
  case msReal of
    Left err -> ok ref13 ("hot-file-err: " ++ err) False
    Right elapsed -> do
      ref14 <- ok ref13 "hot-file-sub-ms" (elapsed < 0.5)
      patchedFile <- B.readFile filePath
      (ref15, _) <- expectRight ref14 "hot-file-reverify" (verifyMachOWithGot patchedFile)
      if isDarwin then runLive ref15 tmp "wo31-hot-file" patchedFile "12\n" else ok ref15 "live-skip-hot-file" True

-- | CLI end-to-end: multi-module @Lib.bmstg + Main.bmstg@ link with
-- poisoned toolchain shims on @PATH@ (zero invocations), the file-level
-- hot-patch command, and a refusal vector.
cliSuite :: Counts -> String -> IO Counts
cliSuite ref0 tmp = do
  mCli <- lookupEnv "MSTG_DIRECT_CLI"
  let cli = case mCli of
        Just p -> p
        Nothing -> ".build/bin/mstg-direct-cli"
  present <- doesFileExist cli
  ref1 <- ok ref0 "cli-present" present
  if not present
    then return ref1
    else do
      let libPath = tmp ++ "/Lib.bmstg"
          mainPath = tmp ++ "/Main.bmstg"
          appPath = tmp ++ "/wo31-multiapp"
          casDir = tmp ++ "/cli-cas"
      B.writeFile libPath (freezeBinary libModule)
      B.writeFile mainPath (freezeBinary mainModule)
      ref2 <- poisonShims ref1 tmp
      (code, _, _) <-
        readCreateProcessWithExitCode
          ( (proc cli [libPath, mainPath, "--arch=darwin-arm64", "--cas-dir", casDir, "--entry", "main", "-o", appPath])
              {env = Just [("PATH", tmp ++ "/shims:/usr/bin:/bin")]}
          )
          ""
      ref3 <- ok ref2 "cli-multi-exit" (code == ExitSuccess)
      shimHit <- doesFileExist (tmp ++ "/shims/invoked.log")
      ref4 <- ok ref3 "cli-no-toolchain" (not shimHit)
      appOk <- doesFileExist appPath
      ref5 <- ok ref4 "cli-wrote-app" appOk
      ref6 <-
        if appOk && isDarwin
          then do
            app <- B.readFile appPath
            runLive ref5 tmp "wo31-multiapp" app "42\n"
          else ok ref5 "live-skip-multiapp" True
      ref7 <- cliHotPatch ref6 cli tmp
      (badCode, _, _) <-
        readCreateProcessWithExitCode
          (proc cli [libPath, "--arch=nope-arm64", "-o", tmp ++ "/nope"])
          ""
      ok ref7 "cli-refuses-bad-arch" (badCode /= ExitSuccess)
  where
    poisonShims ref dir = do
      let shimDir = dir ++ "/shims"
      createDirectoryIfMissing True shimDir
      mapM_ (writeShim shimDir) ["clang", "ld", "as", "cc", "gcc", "python", "python3"]
      return ref
    writeShim shimDir tool = do
      writeFile (shimDir ++ "/" ++ tool) ("#!/bin/sh\necho \"$0 $@\" >> " ++ shimDir ++ "/invoked.log\nexit 1\n")
      setFileMode (shimDir ++ "/" ++ tool) 0o755
    cliHotPatch ref cli dir = do
      (ref1, cnHot) <- expectRight ref "cli-hot-lower" (compileMstgModuleWithOpt DarwinArm64 False hotModule)
      (ref2, reach) <- expectRight ref1 "cli-hot-reach" (linkReachable DarwinArm64 (cnStore cnHot) (cnEntry cnHot))
      (ref3, img) <- expectRight ref2 "cli-hot-emit" (emitMachOWithGot reach (cnEntry cnHot) "hotcli" (cnColdBytes cnHot) (cnGotSyms cnHot))
      let orig = dir ++ "/hotcli-orig"
          patched = dir ++ "/hotcli-patched"
      B.writeFile orig img
      (code, _, _) <-
        readCreateProcessWithExitCode
          (proc cli ["--hot-patch-got", orig, "--slot", "1", "--target", "fn.pb", "-o", patched])
          ""
      ref4 <- ok ref3 "cli-hotpatch-exit" (code == ExitSuccess)
      patchedOk <- doesFileExist patched
      ref5 <- ok ref4 "cli-hotpatch-wrote" patchedOk
      if patchedOk && isDarwin
        then do
          app <- B.readFile patched
          runLive ref5 dir "wo31-hotcli" app "12\n"
        else ok ref5 "live-skip-hotcli" True

-- | Fail-closed refusal vectors: every out-of-subset shape is a 'Left'
-- starting with @refuse-@, never a miscompile.
refusalSuite :: Counts -> String -> IO Counts
refusalSuite ref0 _tmp = do
  ref1 <- isRefusal ref0 "refuse-foreign" foreignMod
  ref2 <- isRefusal ref1 "refuse-primop" primopMod
  ref3 <- isRefusal ref2 "refuse-unknown-call" unknownCallMod
  ref4 <- isRefusal ref3 "refuse-recursive-let" recLetMod
  isRefusal ref4 "refuse-top-con" topConMod
  where
    isRefusal ref name mm = case compileMstgModuleWithOpt DarwinArm64 False mm of
      Left err -> ok ref name (take 7 err == "refuse-")
      Right _ -> ok ref name False
    foreignMod =
      mkModule [] [] [fnItem (gFn "main" [] (MOp (MForeignStatic "current" "static" "ext_fn" False) [] [intRep] Nothing))]
    primopMod = mkModule [] [] [fnItem (gFn "main" [] (iop "bogusPrim#" [numA 1]))]
    unknownCallMod = mkModule [] [] [fnItem (gFn "main" [] (dcall "nosuchfn" [numA 1]))]
    recLetMod =
      mkModule [] [] [fnItem (gFn "main" [] (MLet True [MstgBind (lInt "x" 1) (thunkRhs (MLit (NumberLit "int" "1")))] (MVar (lId "x" 1))))]
    topConMod =
      mkModule
        [conDecl "K" "T" 1 0 []]
        [tyDecl "T" [("K", 1)]]
        [MBindGroup False [MstgBind (MstgBinder (gId "k") [intRep] (Just True)) (MConRhs "current" (gCon "K") [] Nothing)]]

-- | Input round-trips: thawed @.mstg@ lowers identically, and a
-- hand-written @.jstg.json@ document flows @parseJson -> readAstDoc ->
-- compileAstDoc@ into a verified, live image.
roundtripSuite :: Counts -> String -> IO Counts
roundtripSuite ref0 tmp = do
  let (_, fibMm, _) = progFib
  (ref1, thawed) <- expectRight ref0 "thaw-text-fib" (thawText (freezeText fibMm))
  (ref2, cnT) <- expectRight ref1 "lower-thawed" (compileMstgModuleWithOpt DarwinArm64 False thawed)
  (ref3, cnD) <- expectRight ref2 "lower-direct" (compileMstgModuleWithOpt DarwinArm64 False fibMm)
  ref4 <- ok ref3 "thawed-identical" (map atomCode (cnAtoms cnT) == map atomCode (cnAtoms cnD))
  (ref5, doc) <- expectRight ref4 "jstg-parse" (parseJson jstgDoc >>= readAstDoc)
  (ref6, cnJ) <- expectRight ref5 "jstg-lower" (compileAstDoc DarwinArm64 doc)
  (ref7, reach) <- expectRight ref6 "jstg-reachable" (linkReachable DarwinArm64 (cnStore cnJ) (cnEntry cnJ))
  (ref8, img) <- expectRight ref7 "jstg-emit" (emitMachOWithGot reach (cnEntry cnJ) "jstgdoc" (cnColdBytes cnJ) (cnGotSyms cnJ))
  (ref9, _) <- expectRight ref8 "jstg-verify" (verifyMachOWithGot img)
  if isDarwin then runLive ref9 tmp "wo31-jstgdoc" img "42\n" else ok ref9 "live-skip-jstgdoc" True
  where
    jstgDoc =
      "{\"format\": \"jstg\", \"version\": \"2.2-draft\", \"profile\": \"pure\", \"producer\": {\"compiler\": \"ghc\", \"version\": \"9.14.1\", \"adapter\": \"test\"}, \"opt\": \"O0\", \"opt_flags\": [], \"interface\": null, \"requires\": [], \"module\": {\"unit\": \"test\", \"name\": \"Main\"}, \"bindings\": [{\"kind\": \"bind\", \"rec\": false, \"binds\": [{\"binder\": {\"id\": {\"entity\": \"binding\", \"unit\": \"test\", \"module\": \"Main\", \"name\": \"main\", \"ns\": \"v\"}, \"reps\": [\"int\"], \"exported\": true}, \"rhs\": {\"kind\": \"closure\", \"args\": [], \"body\": {\"e\": \"lit\", \"lit\": {\"l\": \"number\", \"type\": \"int\", \"value\": \"42\"}}, \"ccs\": \"current\", \"free\": [], \"update\": \"reentrant\"}}]}], \"constructors\": [], \"tycons\": [], \"externals\": []}"

main :: IO ()
main = do
  tmp0 <- getTemporaryDirectory
  let tmp = tmp0 ++ "/wo31-check"
  ex <- doesDirectoryExist tmp
  if ex then removeDirectoryRecursive tmp else return ()
  createDirectoryIfMissing True tmp
  ref1 <- programSuite (0, 0) tmp
  ref2 <- casSuite ref1 tmp
  ref3 <- hotswapSuite ref2 tmp
  ref4 <- cliSuite ref3 tmp
  ref5 <- refusalSuite ref4 tmp
  ref6 <- roundtripSuite ref5 tmp
  let (passed, failed) = ref6
  hPutStrLn stderr ("WO31 checks: " ++ show passed ++ " passed, " ++ show failed ++ " failed")
  if failed == 0 then return () else error "WO31 checks failed"

