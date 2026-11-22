-- SPDX-License-Identifier: Apache-2.0
-- | End-to-end differential suite for the unified 6-target multi-architecture
-- content-addressed @(H_mstg x ArchABI x BackendPassEpoch)@ direct native
-- cross-compiler.
--
-- Ten canonical programs (@fib20=6765@, @tak=7@, @collatz27=111@,
-- @tailsum10000=50005000@, @mutualEvenOdd=1@, @adtTreeSum=128@,
-- @listMapFold=85@, @nqueens8=92@, @diamondLazy=841@,
-- @unboxedQuotRem=42@) are compiled at 0-pass and 6-pass 'MstgOpt' across
-- all six targets (@120@ verified native binaries), structurally verified
-- in all four formats, and executed with 5-way live plus multi-ISA
-- simulation parity (byte-for-byte identical stdout across ARM64, x86-64,
-- and RISC-V 64). Warm CAS replays, 1-leaf edits, cross-OS worker sharing,
-- per-ISA epoch isolation, deterministic byte-identity, the poisoned-PATH
-- @--target=all@ CLI run, and refusal\/tamper vectors are covered.
module Main (main) where

import qualified Data.ByteString as B
import ElfVerifier (ElfGotInfo (..), verifyElfWithGot)
import ElfWriter (ElfKind (..), ElfMachine (..))
import MachOVerifier (MachOInfo (..), verifyMachOWithGot)
import MstgAst
import MstgCodec (freezeBinary, freezeText, thawBinary, thawText)
import MultiArchCasStore (CasStats (..), compileWithCasMulti)
import MultiArchNativeCompiler (TargetImage (..), compileTargetImage)
import MultiArchTarget
import PeCoffVerifier (PeGotInfo (..), verifyPeWithGot)
import PeCoffWriter (PeArch (..), PeKind (..))
import Rv64ElfVerifier (Rv64ElfInfo (..), verifyRv64ElfPie)
import qualified Rv64SimOracle as Rv64
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getTemporaryDirectory, removeDirectoryRecursive)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.Exit (ExitCode (..))
import System.Info (os)
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (setFileMode)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import qualified X86_64SimOracle as X86

-- ------------------------------------------------------------ harness

type Counts = (Int, Int)

bump :: Counts -> Bool -> Counts
bump (p, f) True = (p + 1, f)
bump (p, f) False = (p, f + 1)

ok :: Counts -> String -> Bool -> IO Counts
ok ref name cond = do
  if cond then return () else hPutStrLn stderr ("FAIL: " ++ name)
  return (bump ref cond)

expectRight :: Counts -> String -> Either String a -> IO (Counts, a)
expectRight ref name r = case r of
  Right a -> return (bump ref True, a)
  Left e -> do
    hPutStrLn stderr ("FAIL: " ++ name ++ ": " ++ e)
    error ("fatal: " ++ name)

zeroEpochs :: BackendPassEpoch
zeroEpochs = BackendPassEpoch 0 0 0

isDarwin :: Bool
isDarwin = os == "darwin"

-- | Live-execute a Mach-O image with an empty environment; return stdout.
runLive :: Counts -> String -> String -> B.ByteString -> String -> IO (Counts, String)
runLive ref dir name img want = do
  let path = dir ++ "/img-wo44-" ++ name
  B.writeFile path img
  setFileMode path 0o755
  (code, out, err) <- readCreateProcessWithExitCode ((proc path []) {env = Just []}) ""
  if code == ExitSuccess && out == want && null err
    then return ()
    else hPutStrLn stderr ("LIVE-DIAG " ++ name ++ ": code=" ++ show code ++ " out=" ++ show out ++ " want=" ++ show want ++ " err=" ++ show err)
  ref1 <- ok ref ("live-exit-" ++ name) (code == ExitSuccess)
  ref2 <- ok ref1 ("live-stdout-" ++ name) (out == want)
  ref3 <- ok ref2 ("live-stderr-" ++ name) (null err)
  return (ref3, out)

simBytes :: B.ByteString -> String
simBytes = map (toEnum . fromIntegral) . B.unpack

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

-- | @(name, module, expectedStdout, simFuel)@, 0-pass and 6-pass alike.
type Prog = (String, MstgModule, String, Int)

progFib :: Prog
progFib =
  ( "fib20"
  , mkModule [] [] [fnItem go, fnItem mainFn]
  , "6765\n"
  , 20000000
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
  , "7\n"
  , 100000000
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
            [ litAlt 1 (MVar z)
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
  , 20000000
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
  ( "tailsum10000"
  , mkModule [] [] [fnItem go, fnItem mainFn]
  , "50005000\n"
  , 50000000
  )
  where
    acc = lId "acc" 1
    i = lId "i" 2
    go =
      gFn
        "ts"
        [lInt "acc" 1, lInt "i" 2]
        ( caseInt
            (iop ">#" [varA i, numA 10000])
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
  , 20000000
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
  , 50000000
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
  , 50000000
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
  , 400000000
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
  , 20000000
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
  , 20000000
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
  ]

-- ------------------------------------------------------------ program runner

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

-- | Structural verification of one image in its own format.
verifyTarget :: MultiTarget -> B.ByteString -> Either String ()
verifyTarget TgtDarwinArm64 img = case verifyMachOWithGot img of
  Left err -> Left err
  Right _ -> Right ()
verifyTarget TgtLinuxArm64 img = case verifyElfWithGot ElfPie ElfAarch64 img of
  Left err -> Left err
  Right _ -> Right ()
verifyTarget TgtWinArm64 img = case verifyPeWithGot PeArm64 PeExe img of
  Left err -> Left err
  Right _ -> Right ()
verifyTarget TgtLinuxX86_64 img = case verifyElfWithGot ElfPie ElfX86_64 img of
  Left err -> Left err
  Right _ -> Right ()
verifyTarget TgtWinAmd64 img = case verifyPeWithGot PeAmd64 PeExe img of
  Left err -> Left err
  Right _ -> Right ()
verifyTarget TgtLinuxRv64 img = case verifyRv64ElfPie img of
  Left err -> Left err
  Right _ -> Right ()

-- | GOT slot and symbol sanity per format: slot counts match the linked
-- GOT symbol table and the entry symbol resolves.
slotCheck :: Counts -> String -> TargetImage -> IO Counts
slotCheck ref tag ti = case tiTarget ti of
  TgtDarwinArm64 -> do
    (ref1, info) <- expectRight ref (tag ++ "-verify") (verifyMachOWithGot (tiBytes ti))
    ref2 <- ok ref1 (tag ++ "-entry") (lookup (tiEntry ti) (miSymbols info) /= Nothing)
    ok ref2 (tag ++ "-got") (miGotNSlots info > 0)
  TgtLinuxArm64 -> do
    (ref1, info) <- expectRight ref (tag ++ "-verify") (verifyElfWithGot ElfPie ElfAarch64 (tiBytes ti))
    ok ref1 (tag ++ "-slots") (length (egiGotSlots info) == length (tiGotSyms ti))
  TgtWinArm64 -> do
    (ref1, info) <- expectRight ref (tag ++ "-verify") (verifyPeWithGot PeArm64 PeExe (tiBytes ti))
    ok ref1 (tag ++ "-slots") (length (pgiGotSlots info) == length (tiGotSyms ti))
  TgtLinuxX86_64 -> do
    (ref1, info) <- expectRight ref (tag ++ "-verify") (verifyElfWithGot ElfPie ElfX86_64 (tiBytes ti))
    ok ref1 (tag ++ "-slots") (length (egiGotSlots info) == length (tiGotSyms ti))
  TgtWinAmd64 -> do
    (ref1, info) <- expectRight ref (tag ++ "-verify") (verifyPeWithGot PeAmd64 PeExe (tiBytes ti))
    ok ref1 (tag ++ "-slots") (length (pgiGotSlots info) == length (tiGotSyms ti))
  TgtLinuxRv64 -> do
    (ref1, info) <- expectRight ref (tag ++ "-verify") (verifyRv64ElfPie (tiBytes ti))
    ref2 <- ok ref1 (tag ++ "-entry") (lookup (tiEntry ti) (reiSymbols info) /= Nothing)
    ok ref2 (tag ++ "-got") (reiGotSize info > 0)

-- | Truncation tamper: the image minus 64 bytes must fail verification.
tamperCheck :: Counts -> String -> TargetImage -> IO Counts
tamperCheck ref tag ti =
  ok ref (tag ++ "-tamper") (isLeft (verifyTarget (tiTarget ti) (B.take (B.length (tiBytes ti) - 64) (tiBytes ti))))

-- | Simulate an x86-64 ELF image at both slides; return stdout.
simX86 :: Counts -> String -> B.ByteString -> String -> Int -> IO (Counts, String)
simX86 ref tag img want fuel = do
  r1 <- X86.runX86ImageIO img X86.simSlideUnslid fuel
  (ref1, out1) <- case r1 of
    Left err -> do
      hPutStrLn stderr ("FAIL: sim-x86-unslid-" ++ tag ++ ": " ++ err)
      return (bump (bump ref False) False, "")
    Right res -> do
      a <- ok ref (tag ++ "-x86-unslid-exit") (X86.srExitCode res == 0)
      b <- ok a (tag ++ "-x86-unslid-stdout") (simBytes (X86.srStdout res) == want)
      return (b, simBytes (X86.srStdout res))
  r2 <- X86.runX86ImageIO img X86.simSlideAslr fuel
  case r2 of
    Left err -> do
      hPutStrLn stderr ("FAIL: sim-x86-slid-" ++ tag ++ ": " ++ err)
      return (bump (bump ref1 False) False, out1)
    Right res -> do
      a <- ok ref1 (tag ++ "-x86-slid-exit") (X86.srExitCode res == 0)
      b <- ok a (tag ++ "-x86-slid-stdout") (simBytes (X86.srStdout res) == want)
      return (b, out1)

-- | Simulate an rv64 ELF image at both slides; return stdout.
simRv64 :: Counts -> String -> B.ByteString -> String -> Int -> IO (Counts, String)
simRv64 ref tag img want fuel = do
  r1 <- Rv64.runRv64ImageIO img Rv64.simSlideUnslid fuel
  (ref1, out1) <- case r1 of
    Left err -> do
      hPutStrLn stderr ("FAIL: sim-rv64-unslid-" ++ tag ++ ": " ++ err)
      return (bump (bump ref False) False, "")
    Right res -> do
      a <- ok ref (tag ++ "-rv64-unslid-exit") (Rv64.srExitCode res == 0)
      b <- ok a (tag ++ "-rv64-unslid-stdout") (simBytes (Rv64.srStdout res) == want)
      return (b, simBytes (Rv64.srStdout res))
  r2 <- Rv64.runRv64ImageIO img Rv64.simSlideAslr fuel
  case r2 of
    Left err -> do
      hPutStrLn stderr ("FAIL: sim-rv64-slid-" ++ tag ++ ": " ++ err)
      return (bump (bump ref1 False) False, out1)
    Right res -> do
      a <- ok ref1 (tag ++ "-rv64-slid-exit") (Rv64.srExitCode res == 0)
      b <- ok a (tag ++ "-rv64-slid-stdout") (simBytes (Rv64.srStdout res) == want)
      return (b, out1)

-- | Cold-compile one target, asserting exact cold CAS counts at 0-pass
-- (6-pass asserts presence only: 'MstgOpt' may reshape items).
coldOne :: Counts -> FilePath -> String -> MstgModule -> Bool -> MultiTarget -> Int -> Int -> IO (Counts, TargetImage)
coldOne ref casDir tag mm doOpt tgt expHits expMisses = do
  res <- compileTargetImage tgt zeroEpochs casDir doOpt "main" mm
  (ref1, ti) <- expectRight ref ("cold-" ++ tag ++ "-" ++ targetName tgt) res
  ref2 <-
    if doOpt
      then ok ref1 (tag ++ "-cold-hits-" ++ targetName tgt) (csHits (tiStats ti) + csMisses (tiStats ti) > 0)
      else do
        a <- ok ref1 (tag ++ "-cold-hits-" ++ targetName tgt) (csHits (tiStats ti) == expHits)
        ok a (tag ++ "-cold-misses-" ++ targetName tgt) (csMisses (tiStats ti) == expMisses)
  ref3 <- ok ref2 (tag ++ "-gotsyms-" ++ targetName tgt) (not (null (tiGotSyms ti)))
  ref4 <- slotCheck ref3 (tag ++ "-" ++ targetName tgt) ti
  tamperCheck ref4 (tag ++ "-" ++ targetName tgt) ti >>= \ref5 -> return (ref5, ti)

-- | Warm recompile: 100% hits, 0 misses, 0 codegen runs, byte-identical.
warmOne :: Counts -> FilePath -> String -> MstgModule -> Bool -> TargetImage -> IO (Counts, TargetImage)
warmOne ref casDir tag mm doOpt coldTi = do
  let tgt = tiTarget coldTi
  res <- compileTargetImage tgt zeroEpochs casDir doOpt "main" mm
  (ref1, ti) <- expectRight ref ("warm-" ++ tag ++ "-" ++ targetName tgt) res
  ref2 <- ok ref1 (tag ++ "-warm-hits-" ++ targetName tgt) (csHits (tiStats ti) == csHits (tiStats coldTi) + csMisses (tiStats coldTi))
  ref3 <- ok ref2 (tag ++ "-warm-misses-" ++ targetName tgt) (csMisses (tiStats ti) == 0)
  ref4 <- ok ref3 (tag ++ "-warm-runs-" ++ targetName tgt) (csCodegenRuns (tiStats ti) == 0)
  ref5 <- ok ref4 (tag ++ "-warm-bytes-" ++ targetName tgt) (tiBytes ti == tiBytes coldTi)
  return (ref5, ti)

imgFor :: String -> [TargetImage] -> MultiTarget -> TargetImage
imgFor tag imgs tgt = case [ti | ti <- imgs, tiTarget ti == tgt] of
  [ti] -> ti
  _ -> error ("fatal: missing image for " ++ tag ++ " " ++ targetName tgt)

-- | Compile one program at one opt level for all six targets, verify,
-- execute 5-way, and assert cross-ISA parity.
programRun :: Counts -> FilePath -> Prog -> Bool -> IO Counts
programRun ref0 tmp (name, mm, want, fuel) doOpt = do
  let tag = name ++ "-opt" ++ (if doOpt then "6" else "0")
      casDir = tmp </> ("cas-" ++ tag)
      nItems = length (mstgItems mm)
  createDirectoryIfMissing True casDir
  (ref1, iDarwin) <- coldOne ref0 casDir tag mm doOpt TgtDarwinArm64 0 nItems
  (ref2, iLinuxA) <- coldOne ref1 casDir tag mm doOpt TgtLinuxArm64 (nItems - 1) 1
  (ref3, iWinA) <- coldOne ref2 casDir tag mm doOpt TgtWinArm64 nItems 0
  (ref4, iLinuxX) <- coldOne ref3 casDir tag mm doOpt TgtLinuxX86_64 0 nItems
  (ref5, iWinX) <- coldOne ref4 casDir tag mm doOpt TgtWinAmd64 nItems 0
  (ref6, iRv) <- coldOne ref5 casDir tag mm doOpt TgtLinuxRv64 0 nItems
  let coldImgs = [iDarwin, iLinuxA, iWinA, iLinuxX, iWinX, iRv]
  (ref7, warmImgs) <- warmAll ref6 casDir tag mm doOpt coldImgs
  execAll ref7 tmp tag warmImgs want fuel
  where
    warmAll ref _ _ _ _ [] = return (ref, [])
    warmAll ref casDirW tagW mmW doOptW (coldTi : rest) = do
      (ref1, ti) <- warmOne ref casDirW tagW mmW doOptW coldTi
      (ref2, restImgs) <- warmAll ref1 casDirW tagW mmW doOptW rest
      return (ref2, ti : restImgs)

-- | 5-way execution parity: live ARM64 plus unslid\/slid simulation on
-- x86-64 and rv64, with byte-for-byte identical stdout.
execAll :: Counts -> FilePath -> String -> [TargetImage] -> String -> Int -> IO Counts
execAll ref tmp tag imgs want fuel = do
  let x86img = tiBytes (imgFor tag imgs TgtLinuxX86_64)
      rvimg = tiBytes (imgFor tag imgs TgtLinuxRv64)
      darwinimg = tiBytes (imgFor tag imgs TgtDarwinArm64)
  (ref1, x86out) <- simX86 ref tag x86img want fuel
  (ref2, rvout) <- simRv64 ref1 tag rvimg want fuel
  ref3 <- ok ref2 (tag ++ "-parity-x86-rv64") (x86out == rvout)
  if isDarwin
    then do
      (ref4, liveOut) <- runLive ref3 tmp tag darwinimg want
      ok ref4 (tag ++ "-parity-live-x86") (liveOut == x86out)
    else ok ref3 (tag ++ "-live-skip") True

-- ------------------------------------------------------------ CAS suite

-- | @main@ body shared by all CAS modules: sums @w1(1)..w8(8)@ = 72.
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

-- | CAS module with only @w5@ edited (@+# x 5@ -> @+# x 50@: 72 -> 117).
casModuleEdited :: MstgModule
casModuleEdited = mkModule [] [] ([fnItem (gFn "main" [] casMainBody)] ++ [fnItem (workerE n) | n <- [1 .. 8 :: Integer]] ++ [fnItem deadE])
  where
    workerE n
      | n == 5 = gFn "w5" [lInt "x" 1] (iop "+#" [varA (lId "x" 1), numA 50])
      | otherwise = gFn ("w" ++ show n) [lInt "x" 1] (iop "+#" [varA (lId "x" 1), numA n])
    deadE = gFn "dead" [lInt "x" 1] (iop "+#" [varA (lId "x" 1), numA 999])

-- | Compile for one target in one CAS dir; return the image.
casCompile :: Counts -> FilePath -> String -> MultiTarget -> BackendPassEpoch -> MstgModule -> IO (Counts, TargetImage)
casCompile ref casDir name tgt eps mm = do
  res <- compileTargetImage tgt eps casDir False "main" mm
  expectRight ref ("cas-compile-" ++ name ++ "-" ++ targetName tgt) res

-- | Assert exact hit\/miss counts plus codegen runs.
casExpect :: Counts -> String -> TargetImage -> Int -> Int -> Int -> IO Counts
casExpect ref name ti expHits expMisses expRuns = do
  ref1 <- ok ref (name ++ "-hits") (csHits (tiStats ti) == expHits)
  ref2 <- ok ref1 (name ++ "-misses") (csMisses (tiStats ti) == expMisses)
  ok ref2 (name ++ "-runs") (csCodegenRuns (tiStats ti) == expRuns)

casSuite :: Counts -> FilePath -> IO Counts
casSuite ref0 tmp = do
  let dir = tmp </> "cas"
  createDirectoryIfMissing True dir
  -- Arm64 family: cold, warm, 1-leaf edit.
  (ref1, aCold) <- casCompile ref0 dir "arm64-cold" TgtDarwinArm64 zeroEpochs casModule
  ref2 <- casExpect ref1 "arm64-cold" aCold 0 10 10
  (ref3, aWarm) <- casCompile ref2 dir "arm64-warm" TgtDarwinArm64 zeroEpochs casModule
  ref4 <- casExpect ref3 "arm64-warm" aWarm 10 0 0
  (ref5, aEdit) <- casCompile ref4 dir "arm64-edit" TgtDarwinArm64 zeroEpochs casModuleEdited
  ref6 <- casExpect ref5 "arm64-edit" aEdit 9 1 1
  -- x86-64 family: cold, warm, 1-leaf edit.
  (ref7, xCold) <- casCompile ref6 dir "x86-cold" TgtLinuxX86_64 zeroEpochs casModule
  ref8 <- casExpect ref7 "x86-cold" xCold 0 10 1
  (ref9, xWarm) <- casCompile ref8 dir "x86-warm" TgtLinuxX86_64 zeroEpochs casModule
  ref10 <- casExpect ref9 "x86-warm" xWarm 10 0 0
  (ref11, xEdit) <- casCompile ref10 dir "x86-edit" TgtLinuxX86_64 zeroEpochs casModuleEdited
  ref12 <- casExpect ref11 "x86-edit" xEdit 9 1 1
  -- Rv64 family: cold, warm, 1-leaf edit.
  (ref13, rCold) <- casCompile ref12 dir "rv64-cold" TgtLinuxRv64 zeroEpochs casModule
  ref14 <- casExpect ref13 "rv64-cold" rCold 0 10 1
  (ref15, rWarm) <- casCompile ref14 dir "rv64-warm" TgtLinuxRv64 zeroEpochs casModule
  ref16 <- casExpect ref15 "rv64-warm" rWarm 10 0 0
  (ref17, rEdit) <- casCompile ref16 dir "rv64-edit" TgtLinuxRv64 zeroEpochs casModuleEdited
  ref18 <- casExpect ref17 "rv64-edit" rEdit 9 1 1
  -- The edited images still execute the new total (117).
  (ref19, _) <- simX86 ref18 "cas-edit" (tiBytes xEdit) "117\n" 20000000
  -- Epoch isolation: bumping only the Rv64 lane leaves Arm64/X86_64 warm.
  let dir2 = tmp </> "cas-epoch"
      bumped = BackendPassEpoch 0 0 1
  createDirectoryIfMissing True dir2
  (ref20, _) <- casCompile ref19 dir2 "epoch-rv64" TgtLinuxRv64 zeroEpochs casModule
  (ref21, _) <- casCompile ref20 dir2 "epoch-arm64" TgtDarwinArm64 zeroEpochs casModule
  (ref22, _) <- casCompile ref21 dir2 "epoch-x86" TgtLinuxX86_64 zeroEpochs casModule
  (ref23, eArm) <- casCompile ref22 dir2 "epoch-arm64-bump" TgtDarwinArm64 bumped casModule
  ref24 <- casExpect ref23 "epoch-arm64-kept" eArm 10 0 0
  (ref25, eX86) <- casCompile ref24 dir2 "epoch-x86-bump" TgtLinuxX86_64 bumped casModule
  ref26 <- casExpect ref25 "epoch-x86-kept" eX86 10 0 0
  (ref27, eRv) <- casCompile ref26 dir2 "epoch-rv64-bump" TgtLinuxRv64 bumped casModule
  ref28 <- casExpect ref27 "epoch-rv64-invalid" eRv 0 10 1
  (ref29, eRv2) <- casCompile ref28 dir2 "epoch-rv64-rewarm" TgtLinuxRv64 bumped casModule
  ref30 <- casExpect ref29 "epoch-rv64-rewarm" eRv2 10 0 0
  -- Cross-OS worker sharing on one ISA.
  let dir3 = tmp </> "cas-xos"
  createDirectoryIfMissing True dir3
  let (_, fibMm, _, _) = progFib
  (ref31, sDarwin) <- casCompile ref30 dir3 "xos-darwin" TgtDarwinArm64 zeroEpochs fibMm
  ref32 <- casExpect ref31 "xos-darwin" sDarwin 0 2 2
  (ref33, sLinux) <- casCompile ref32 dir3 "xos-linux" TgtLinuxArm64 zeroEpochs fibMm
  ref34 <- casExpect ref33 "xos-linux-workers" sLinux 1 1 1
  (ref35, sWin) <- casCompile ref34 dir3 "xos-win" TgtWinArm64 zeroEpochs fibMm
  ref36 <- casExpect ref35 "xos-win-full" sWin 2 0 0
  (ref37, sX86) <- casCompile ref36 dir3 "xos-x86" TgtLinuxX86_64 zeroEpochs fibMm
  ref38 <- casExpect ref37 "xos-x86" sX86 0 2 1
  (ref39, sAmd) <- casCompile ref38 dir3 "xos-amd64" TgtWinAmd64 zeroEpochs fibMm
  ref40 <- casExpect ref39 "xos-amd64-full" sAmd 2 0 0
  -- Deterministic byte-identity across CAS directories.
  let dir4 = tmp </> "cas-det"
  createDirectoryIfMissing True dir4
  (ref41, dArm) <- casCompile ref40 dir4 "det-arm64" TgtDarwinArm64 zeroEpochs fibMm
  ref42 <- ok ref41 "det-arm64-bytes" (tiBytes dArm == tiBytes sDarwin)
  (ref43, dX86) <- casCompile ref42 dir4 "det-x86" TgtLinuxX86_64 zeroEpochs fibMm
  ref44 <- ok ref43 "det-x86-bytes" (tiBytes dX86 == tiBytes sX86)
  (ref45, dRv) <- casCompile ref44 dir4 "det-rv64" TgtLinuxRv64 zeroEpochs fibMm
  (ref46, dRv2) <- casCompile ref45 dir3 "det-rv64-b" TgtLinuxRv64 zeroEpochs fibMm
  ok ref46 "det-rv64-bytes" (tiBytes dRv == tiBytes dRv2)

-- ------------------------------------------------------------ CLI suite

-- | Multi-module pair: @Lib.bmstg@ defines @libAdd7@, @Main.bmstg@ calls it.
libModule :: MstgModule
libModule =
  (mkModule [] [] [fnItem (gFn "libAdd7" [lInt "x" 1] (iop "+#" [varA (lId "x" 1), numA 7]))])
    { mstgUnit = "lib"
    , mstgName = "Lib"
    }

mainModule :: MstgModule
mainModule = mkModule [] [] [fnItem (gFn "main" [] (MDirectCall (MstgIdent (Just "lib") (Just "Lib") "v" "libAdd7" Nothing Nothing) [numA 35] [intRep]))]

-- | CLI end-to-end with poisoned toolchain shims on @PATH@: the pure
-- Haskell CLI must never invoke @clang@\/@ld@\/@as@\/@python@.
cliSuite :: Counts -> FilePath -> IO Counts
cliSuite ref0 tmp = do
  mCli <- lookupEnv "MSTG_MULTIARCH_CLI"
  let cli = case mCli of
        Just p -> p
        Nothing -> "/private/tmp/wo44-multiarch-native/bin/mstg-multiarch-native"
  present <- doesFileExist cli
  ref1 <- ok ref0 "cli-present" present
  if not present
    then return ref1
    else do
      let (_, fibMm, _, _) = progFib
          fibPath = tmp </> "Fib.bmstg"
          outDir = tmp </> "cli-out"
      B.writeFile fibPath (freezeBinary fibMm)
      ref2 <- poisonShims ref1 tmp
      (code, _, _) <-
        readCreateProcessWithExitCode
          ( (proc cli [fibPath, "--target=all", "--out-dir", outDir, "--cas-dir", tmp </> "cli-cas"])
              {env = Just [("PATH", tmp ++ "/shims:/usr/bin:/bin")]}
          )
          ""
      ref3 <- ok ref2 "cli-all-exit" (code == ExitSuccess)
      ref4 <- checkCliOutputs ref3 outDir
      shimHit <- doesFileExist (tmp ++ "/shims/invoked.log")
      ref5 <- ok ref4 "cli-no-toolchain" (not shimHit)
      (ref6, x86img) <- readCliImage ref5 outDir TgtLinuxX86_64
      (ref7, _) <- simX86 ref6 "cli-fib" x86img "6765\n" 20000000
      ref8 <-
        if isDarwin
          then do
            (refA, darwinimg) <- readCliImage ref7 outDir TgtDarwinArm64
            (refB, _) <- runLiveFiles refA tmp "cli-fib" darwinimg "6765\n"
            return refB
          else ok ref7 "cli-live-skip" True
      ref9 <- cliMultiModule ref8 cli tmp
      ref10 <- cliBadTarget ref9 cli tmp
      cliDashOAll ref10 cli tmp
  where
    poisonShims ref dir = do
      let shimDir = dir ++ "/shims"
      createDirectoryIfMissing True shimDir
      mapM_ (writeShim shimDir) ["clang", "ld", "as", "cc", "gcc", "python", "python3"]
      return ref
    writeShim shimDir tool = do
      writeFile (shimDir ++ "/" ++ tool) ("#!/bin/sh\necho \"$0 $@\" >> " ++ shimDir ++ "/invoked.log\nexit 1\n")
      setFileMode (shimDir ++ "/" ++ tool) 0o755
    checkCliOutputs ref dir = do
      foldr checkOne (return ref) allTargets
      where
        checkOne tgt acc = do
          refA <- acc
          let path = dir </> targetName tgt
          exists <- doesFileExist path
          refB <- ok refA ("cli-exists-" ++ targetName tgt) exists
          if not exists
            then return refB
            else do
              img <- B.readFile path
              ok refB ("cli-verify-" ++ targetName tgt) (not (isLeft (verifyTarget tgt img)))
    readCliImage ref dir tgt = do
      img <- B.readFile (dir </> targetName tgt)
      return (bump ref True, img)
    runLiveFiles ref dir name img want = do
      (ref1, _) <- runLive ref dir name img want
      return (ref1, ())
    cliMultiModule ref cli dir = do
      let libPath = dir ++ "/Lib.bmstg"
          mainPath = dir ++ "/Main.bmstg"
          appPath = dir ++ "/cli-multiapp"
      B.writeFile libPath (freezeBinary libModule)
      B.writeFile mainPath (freezeBinary mainModule)
      (code, _, _) <-
        readCreateProcessWithExitCode
          (proc cli [libPath, mainPath, "--target=linux-x86_64", "--entry", "main", "--cas-dir", dir ++ "/cli-cas2", "-o", appPath])
          ""
      ref1 <- ok ref ("cli-multi-exit") (code == ExitSuccess)
      appOk <- doesFileExist appPath
      ref2 <- ok ref1 "cli-multi-wrote" appOk
      if appOk
        then do
          app <- B.readFile appPath
          (refA, _) <- expectRight ref2 "cli-multi-verify" (verifyTarget TgtLinuxX86_64 app)
          (refB, _) <- simX86 refA "cli-multiapp" app "42\n" 20000000
          return refB
        else return ref2
    cliBadTarget ref cli dir = do
      (badCode, _, _) <-
        readCreateProcessWithExitCode
          (proc cli [dir ++ "/Fib.bmstg", "--target=nope-arm64", "-o", dir ++ "/nope"])
          ""
      ok ref "cli-refuses-bad-target" (badCode /= ExitSuccess)
    cliDashOAll ref cli dir = do
      (code, _, _) <-
        readCreateProcessWithExitCode
          (proc cli [dir ++ "/Fib.bmstg", "--target=all", "-o", dir ++ "/nope-all"])
          ""
      ok ref "cli-refuses-dash-o-all" (code /= ExitSuccess)

-- ------------------------------------------------------------ refusal suite

-- | Fail-closed refusal vectors: every out-of-subset shape is a 'Left'
-- with the per-ISA prefix, never a miscompile.
refusalSuite :: Counts -> FilePath -> IO Counts
refusalSuite ref0 tmp = do
  let dir = tmp </> "refuse"
  createDirectoryIfMissing True dir
  ref1 <- isRefusal ref0 dir "refuse-foreign" "refuse-mstg:" TgtDarwinArm64 foreignMod
  ref2 <- isRefusal ref1 dir "refuse-primop" "refuse-mstg:" TgtDarwinArm64 primopMod
  ref3 <- isRefusal ref2 dir "refuse-unknown-call" "refuse-mstg:" TgtDarwinArm64 unknownCallMod
  ref4 <- isRefusal ref3 dir "refuse-recursive-let" "refuse-mstg:" TgtDarwinArm64 recLetMod
  ref5 <- isRefusal ref4 dir "refuse-top-con" "refuse-mstg:" TgtDarwinArm64 topConMod
  ref6 <- isRefusal ref5 dir "refuse-primop-x86" "refuse-x86_64:" TgtLinuxX86_64 primopMod
  ref7 <- isRefusal ref6 dir "refuse-primop-rv64" "refuse-rv64:" TgtLinuxRv64 primopMod
  isRefusalEntry ref7 dir
  where
    isRefusal ref dir name pfx tgt mm = do
      res <- compileWithCasMulti tgt zeroEpochs (dir ++ "/cas") False "main" mm
      case res of
        Left err -> do
          a <- ok ref (name ++ "-left") True
          ok a (name ++ "-prefix") (take (length pfx) err == pfx)
        Right _ -> ok ref name False
    isRefusalEntry ref dir = do
      let (_, fibMm, _, _) = progFib
      res <- compileWithCasMulti TgtDarwinArm64 zeroEpochs (dir ++ "/cas") False "nosuchentry" fibMm
      case res of
        Left _ -> ok ref "refuse-unknown-entry-left" True
        Right _ -> ok ref "refuse-unknown-entry" False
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

-- ------------------------------------------------------------ round-trips

-- | Input round-trips: thawed @.mstg@ and @.bmstg@ lower identically and
-- simulate to the same stdout.
roundtripSuite :: Counts -> FilePath -> IO Counts
roundtripSuite ref0 tmp = do
  let (_, fibMm, _, _) = progFib
      dir = tmp </> "roundtrip"
  createDirectoryIfMissing True dir
  (ref1, thawed) <- expectRight ref0 "thaw-text-fib" (thawText (freezeText fibMm))
  (ref2, tiT) <- casCompile ref1 dir "roundtrip-text" TgtLinuxX86_64 zeroEpochs thawed
  (ref3, tiD) <- casCompile ref2 (dir ++ "-direct") "roundtrip-direct" TgtLinuxX86_64 zeroEpochs fibMm
  ref4 <- ok ref3 "thawed-identical" (tiBytes tiT == tiBytes tiD)
  (ref5, thawedB) <- expectRight ref4 "thaw-binary-fib" (thawBinary (freezeBinary fibMm))
  (ref6, tiB) <- casCompile ref5 (dir ++ "-binary") "roundtrip-binary" TgtLinuxX86_64 zeroEpochs thawedB
  ref7 <- ok ref6 "binary-identical" (tiBytes tiB == tiBytes tiD)
  (ref8, _) <- simX86 ref7 "roundtrip-fib" (tiBytes tiT) "6765\n" 20000000
  (ref9, tiA) <- casCompile ref8 (dir ++ "-arm64") "roundtrip-arm64" TgtDarwinArm64 zeroEpochs thawed
  ref10 <- ok ref9 "roundtrip-arm64-verify" (not (isLeft (verifyTarget TgtDarwinArm64 (tiBytes tiA))))
  (ref11, tiR) <- casCompile ref10 (dir ++ "-rv64") "roundtrip-rv64" TgtLinuxRv64 zeroEpochs thawed
  ok ref11 "roundtrip-rv64-verify" (not (isLeft (verifyTarget TgtLinuxRv64 (tiBytes tiR))))

main :: IO ()
main = do
  tmp0 <- getTemporaryDirectory
  let tmp = tmp0 ++ "/wo44-check"
  ex <- doesDirectoryExist tmp
  if ex then removeDirectoryRecursive tmp else return ()
  createDirectoryIfMissing True tmp
  ref1 <- programSuite (0, 0) tmp
  ref2 <- casSuite ref1 tmp
  ref3 <- cliSuite ref2 tmp
  ref4 <- refusalSuite ref3 tmp
  ref5 <- roundtripSuite ref4 tmp
  let (passed, failed) = ref5
  hPutStrLn stderr ("WO44 checks: " ++ show passed ++ " passed, " ++ show failed ++ " failed (" ++ show (passed + failed) ++ " total)")
  if failed == 0 then return () else error "WO44 checks failed"
  where
    programSuite ref tmp0 = foldr perProg (return ref) allProgs
      where
        perProg prog acc = do
          r <- acc
          r1 <- programRun r tmp0 prog False
          programRun r1 tmp0 prog True
