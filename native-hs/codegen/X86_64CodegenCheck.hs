-- SPDX-License-Identifier: Apache-2.0
-- | End-to-end verification for the pure-Haskell @MSTG 3.0 -> x86-64
-- CodeAtom -> direct ELF64\/PE32+@ native compiler plus the
-- deterministic 'X86_64SimOracle' user-mode CPU\/syscall simulator.
--
-- Twelve canonical programs are lowered at 0-pass and 6-pass 'MstgOpt',
-- emitted as @ELF64@ PIE (@ElfX86_64@) and @PE32+@ (@PeAmd64@),
-- structurally verified, checked for byte-identical re-emission, and
-- executed end-to-end on the simulator at both the unslid base and an
-- ASLR-slid base. Encoder bytes are cross-checked against LLVM 21
-- @llvm-mc --disassemble@, and GOT hot-patching, poisoned-@PATH@ CLI
-- execution, refusal vectors, and tamper plants are covered.
module Main (main) where

import qualified Data.ByteString as B
import CodeAtom (ArchABI (..), atomCode)
import qualified Data.Map.Strict as Map
import ElfVerifier (ElfGotInfo (..), verifyElfWithGot)
import ElfWriter (ElfKind (..), ElfMachine (..))
import GotInfoLayout (InfoRegistry (..), coldTableFromBytes)
import Jstg.Ast (readAstDoc)
import Jstg.Json (parseJson)
import MstgAst
import MstgBridge (fromJstgDoc)
import MstgCodec (freezeBinary, freezeText, thawText)
import MstgToX86_64Atoms
  ( CompiledX86 (..)
  , compileX86AstDoc
  , compileX86Module
  , compileX86ModuleWithOpt
  , x86LinkReachable
  )
import PeCoffVerifier (PeGotInfo (..), verifyPeWithGot)
import PeCoffWriter (PeArch (..), PeKind (..))
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getTemporaryDirectory, removeDirectoryRecursive)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (setFileMode)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Text.Printf (printf)
import X86_64BinaryEncode
import X86_64ImageEmit
  ( elfGotSlot
  , elfTextRange
  , emitX86Elf
  , emitX86Pe
  , patchElfGotSlot
  )
import X86_64SimOracle (SimResult (..), runX86ImageIO, simSlideAslr, simSlideUnslid)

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

-- | Normalize @llvm-mc@ disassembly: drop @#@ comments, collapse every
-- whitespace run (tabs included) to one space, drop blank lines.
normAsm :: String -> String
normAsm = unlines . map normLine . filter (not . null) . lines
  where
    normLine = unwords . words . takeWhile (/= '#')

-- | Feed raw bytes to @llvm-mc --disassemble@, return normalized stdout.
runMcDis :: String -> B.ByteString -> IO (Either String String)
runMcDis mcPath bytes = do
  let stdinHex = unwords ["0x" ++ printf "%02x" b | b <- B.unpack bytes]
  (code, out, err) <- readCreateProcessWithExitCode (proc mcPath ["-triple=x86_64-unknown-linux-gnu", "--disassemble"]) stdinHex
  case code of
    ExitSuccess -> return (Right (normAsm out))
    _ -> return (Left ("llvm-mc failed: " ++ err))

mcPathOf :: IO String
mcPathOf = do
  mEnv <- lookupEnv "LLVM21_MC"
  case mEnv of
    Just p -> return p
    Nothing -> return "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin/llvm-mc"

-- | One encoder golden: our bytes must disassemble to the expected text.
checkGolden :: Counts -> String -> String -> B.ByteString -> String -> IO Counts
checkGolden ref mcPath name bytes want = do
  r <- runMcDis mcPath bytes
  case r of
    Left err -> do
      hPutStrLn stderr ("FAIL-MC " ++ name ++ ": " ++ err)
      return (bump ref False)
    Right got ->
      if got == normAsm want
        then return (bump ref True)
        else do
          hPutStrLn stderr ("FAIL: golden-" ++ name)
          hPutStrLn stderr ("  bytes: " ++ unwords ["0x" ++ printf "%02x" b | b <- B.unpack bytes])
          hPutStrLn stderr ("  want:  " ++ show (normAsm want))
          hPutStrLn stderr ("  got:   " ++ show got)
          return (bump ref False)

-- ------------------------------------------------------------ encoder goldens

-- | @(name, bytes, expected llvm-mc disassembly)@. The oracle is
-- authoritative: our bytes are fixed, the text must match @llvm-mc@.
encoderGoldens :: [(String, B.ByteString, String)]
encoderGoldens =
  [ ("push-rbp", encPush RBP, "pushq %rbp")
  , ("push-r15", encPush R15, "pushq %r15")
  , ("pop-rbp", encPop RBP, "popq %rbp")
  , ("pop-r12", encPop R12, "popq %r12")
  , ("mov-rr", encMovRR RAX RBX, "movq %rbx, %rax")
  , ("mov-rr-ext", encMovRR R8 R15, "movq %r15, %r8")
  , ("movabs", encMovAbs64 RAX 42, "movabsq $42, %rax")
  , ("movabs-neg1", encMovAbs64 R8 0xFFFFFFFFFFFFFFFF, "movabsq $-1, %r8")
  , ("mov-ri32", encMovRI32 RAX 42, "movl $42, %eax")
  , ("mov-ri32-ext", encMovRI32 R9 100, "movl $100, %r9d")
  , ("lea-rip", encLeaRip RAX 0, "leaq (%rip), %rax")
  , ("load-rbp8", encMovLoad RAX RBP (-8), "movq -8(%rbp), %rax")
  , ("load-rbp320", encMovLoad RAX RBP (-320), "movq -320(%rbp), %rax")
  , ("load-rsp16", encMovLoad RAX RSP 16, "movq 16(%rsp), %rax")
  , ("load-ind", encMovLoad RAX RDI 0, "movq (%rdi), %rax")
  , ("load-disp8", encMovLoad RAX RDI 8, "movq 8(%rdi), %rax")
  , ("load-sib", encMovSIBLoad RAX R11 R10 3, "movq (%r11,%r10,8), %rax")
  , ("store-rbp8", encMovStore RAX RBP (-8), "movq %rax, -8(%rbp)")
  , ("store-rsp0", encMovStore RAX RSP 0, "movq %rax, (%rsp)")
  , ("store-ind8", encMovStore R10 R15 8, "movq %r10, 8(%r15)")
  , ("store-m8", encStoreM8 RDX RSI 0, "movb %dl, (%rsi)")
  , ("add-rr", encAddRR RAX RBX, "addq %rbx, %rax")
  , ("sub-rr", encSubRR RAX RBX, "subq %rbx, %rax")
  , ("imul-rr", encImulRR RAX RBX, "imulq %rbx, %rax")
  , ("cqo", encCqo, "cqto")
  , ("idiv-r", encIdivR RBX, "idivq %rbx")
  , ("div-r", encDivR RCX, "divq %rcx")
  , ("neg-r", encNegR RAX, "negq %rax")
  , ("xor-rr", encXorRR RDX RDX, "xorq %rdx, %rdx")
  , ("and-rr", encAndRR RAX R10, "andq %r10, %rax")
  , ("or-rr", encOrRR RAX R11, "orq %r11, %rax")
  , ("add-ri32", encAddRI32 RAX 5, "addq $5, %rax")
  , ("sub-ri32", encSubRI32 RSP 336, "subq $336, %rsp")
  , ("cmp-ri32", encCmpRI32 RAX 100, "cmpq $100, %rax")
  , ("cmp-ri8", encCmpRI8 RAX 0xFF, "cmpq $-1, %rax")
  , ("and-ri32", encAndRI32 R10 0xFFFF, "andq $65535, %r10")
  , ("cmp-rr", encCmpRR R10 R11, "cmpq %r11, %r10")
  , ("test-rr", encTestRR RAX RAX, "testq %rax, %rax")
  , ("shl-ri8", encShlRI8 RAX 4, "shlq $4, %rax")
  , ("sar-ri8", encSarRI8 RAX 4, "sarq $4, %rax")
  , ("shr-ri8", encShrRI8 R10 32, "shrq $32, %r10")
  , ("popcnt-rr", encPopcntRR RAX R10, "popcntq %r10, %rax")
  , ("lzcnt-rr", encLzcntRR RAX R10, "lzcntq %r10, %rax")
  , ("tzcnt-rr", encTzcntRR RAX R10, "tzcntq %r10, %rax")
  , ("bswap-rax", encBswapR RAX, "bswapq %rax")
  , ("bswap-r10", encBswapR R10, "bswapq %r10")
  , ("addsd-00", encAddsdRR 0 0, "addsd %xmm0, %xmm0")
  , ("subsd-01", encSubsdRR 0 1, "subsd %xmm1, %xmm0")
  , ("mulsd-10", encMulsdRR 1 0, "mulsd %xmm0, %xmm1")
  , ("divsd-21", encDivsdRR 2 1, "divsd %xmm1, %xmm2")
  , ("sqrtsd-44", encSqrtsdR 4 4, "sqrtsd %xmm4, %xmm4")
  , ("movq-to-xmm", encMovqToXmm 0 RCX, "movq %rcx, %xmm0")
  , ("movq-from-xmm", encMovqFromXmm RAX 1, "movq %xmm1, %rax")
  , ("xorpd-00", encXorpdRR 0 0, "xorpd %xmm0, %xmm0")
  , ("ucomisd-21", encUcomisdRR 2 1, "ucomisd %xmm1, %xmm2")
  , ("cvtsi2sd", encCvtsi2sdR64 0 RCX, "cvtsi2sd %rcx, %xmm0")
  , ("cvttsd2si", encCvttsd2siR64 RCX 0, "cvttsd2si %xmm0, %rcx")
  , ("sete", encSetCC CE RAX, "sete %al")
  , ("setl", encSetCC CL R10, "setl %r10b")
  , ("sets", encSetCC CS RAX, "sets %al")
  , ("setnp", encSetCC CNP RAX, "setnp %al")
  , ("jcc-rel32-js", encJccRel32 CS 0, "js 0")
  , ("movzx", encMovzx8 RAX RAX, "movzbq %al, %rax")
  , ("jmp-rel32", encJmpRel32 0, "jmp 0")
  , ("jcc-rel32", encJccRel32 CE 0, "je 0")
  , ("call-rel32", encCallRel32 0, "callq 0")
  , ("call-r", encCallR R11, "callq *%r11")
  , ("call-memrip", encCallMemRip 0, "callq *(%rip)")
  , ("ret", encRet, "retq")
  , ("syscall", encSyscall, "syscall")
  ]

encoderSuite :: Counts -> IO Counts
encoderSuite ref0 = do
  mcPath <- mcPathOf
  foldr (perGolden mcPath) (return ref0) encoderGoldens
  where
    perGolden mc (name, bytes, want) acc = do
      ref <- acc
      ref1 <- checkGolden ref mc name bytes want
      ok ref1 ("golden-len-" ++ name) (not (B.null bytes))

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
-- point] in 'X86_64BinaryEncode').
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

progBitops :: Prog
progBitops =
  ( "wordBitops"
  , mkModule [] [] [fnItem mainFn]
  , "285\n"
  , 20000000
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
-- the @%cl@-count path (@D3 \/4@\/@\/5@\/@\/7@); the simulator runs
-- both slides to @125@.
progVarShift :: Prog
progVarShift =
  ( "varShift"
  , mkModule [] [] [fnItem shf, fnItem mainFn]
  , "125\n"
  , 20000000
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
    -- Amounts 68 alias to 4 on every lane (@D3@ CL masking, @LSLV@
    -- low 6 bits, WasmGC @i64.shl@ mod 64), so @125@ also pins masking
    -- parity across backends.
    mainFn = gFn "main" [] (dcall "shf" [numA 3, numA 240, numA (-16), numA 68, numA 68])

-- | Word bit-count and byteswap over the real GHC 9.14 direct primops
-- (@popCnt64#@\/@popCnt#@, @clz64#@\/@clz#@, @ctz64#@\/@ctz#@,
-- @byteSwap64#@\/@byteSwap#@). The @Word#@\/@Word64#@ spellings share the
-- 64-bit machine model, so each pair lowers identically. The worker sums
-- all eight primops over @(0, maxBound)@ and @(1, 0x0123456789ABCDEF)@,
-- covering zero, all-ones and patterned inputs (zero maps to 64 for
-- @clz64#@\/@ctz64#@ on every lane); the simulator runs both slides to
-- @17351713545959842855@.
progBitCount :: Prog
progBitCount =
  ( "bitCount"
  , mkModule [] [] [fnItem bc, fnItem mainFn]
  , "17351713545959842855\n"
  , 20000000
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
-- of the triad's embedded spectral oracle. The simulator runs both
-- slides to @4713117730984616526@.
progDoubleSpectral :: Prog
progDoubleSpectral =
  ( "doubleSpectral"
  , mkModule [] [] [fnItem ds, fnItem mainFn]
  , "4713117730984616526\n"
  , 50000000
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
-- family (see @progDoubleStraight@ in 'MstgDirectNativeCheck'): the
-- simulator runs both slides to @322260700836030019@.
progDoubleStraight :: Prog
progDoubleStraight =
  ( "doubleStraight"
  , mkModule [] [] [fnItem dqA, fnItem dqB, fnItem dqC, fnItem mainFn]
  , "322260700836030019\n"
  , 20000000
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

-- | @newByteArray#@-- | @newByteArray#@\/@writeWord8Array#@\/@indexWord8Array#@ over one
-- 16-byte cell (see Note [Heap byte arrays] in 'MstgToX86_64Atoms'):
-- slots 0, 1, 2 and 15 hold @65@, @66@, @255@ and @7@, the four reads
-- sum to @393@ (writes yield @0@). Simulates on both slides.
progByteArrayWriteIndex :: Prog
progByteArrayWriteIndex =
  ( "byteWriteIndex"
  , mkModule [] [] [fnItem mainFn]
  , "393\n"
  , 20000000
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
-- @0@, like the writes). Simulates on both slides.
progByteArrayCopy :: Prog
progByteArrayCopy =
  ( "byteArrayCopy"
  , mkModule [] [] [fnItem mainFn]
  , "260\n"
  , 20000000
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
-- pins every row (a stuck-at-zero compare reads @1111@). Simulates on
-- both slides. The six @writeWord8Array#@ bindings yield @0@ and are
-- added into the tail sum: every effect binding is used, so no write
-- is dropped as a dead thunk by the 6-pass optimiser.
progByteArrayCompare :: Prog
progByteArrayCompare =
  ( "byteArrayCompare"
  , mkModule [] [] [fnItem mainFn]
  , "1117\n"
  , 20000000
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

-- | Multi-module pair: @Lib.bmstg@ defines @libAdd7@, @Main.bmstg@ calls it.
libModule :: MstgModule
libModule =
  (mkModule [] [] [fnItem (gFn "libAdd7" [lInt "x" 1] (iop "+#" [varA (lId "x" 1), numA 7]))])
    { mstgUnit = "lib"
    , mstgName = "Lib"
    }

mainModule :: MstgModule
mainModule = mkModule [] [] [fnItem (gFn "main" [] (MDirectCall (MstgIdent (Just "lib") (Just "Lib") "v" "libAdd7" Nothing Nothing) [numA 35] [intRep]))]

-- ------------------------------------------------------------ program runner

simBytes :: B.ByteString -> String
simBytes = map (toEnum . fromIntegral) . B.unpack

-- | Run one emitted image on the simulator at both bases; assert exact
-- stdout and exit code 0.
simBoth :: Counts -> String -> B.ByteString -> Int -> String -> IO Counts
simBoth ref name img fuel want = do
  r1 <- runX86ImageIO img simSlideUnslid fuel
  ref1 <- case r1 of
    Left err -> do
      hPutStrLn stderr ("FAIL: sim-unslid-" ++ name ++ ": " ++ err)
      B.writeFile ("/tmp/wo35-fail-" ++ name ++ ".bin") img
      return (bump ref False)
    Right res -> do
      a <- ok ref ("sim-unslid-exit-" ++ name) (srExitCode res == 0)
      ok a ("sim-unslid-stdout-" ++ name) (simBytes (srStdout res) == want)
  r2 <- runX86ImageIO img simSlideAslr fuel
  case r2 of
    Left err -> do
      hPutStrLn stderr ("FAIL: sim-slid-" ++ name ++ ": " ++ err)
      return (bump ref1 False)
    Right res -> do
      a <- ok ref1 ("sim-slid-exit-" ++ name) (srExitCode res == 0)
      ok a ("sim-slid-stdout-" ++ name) (simBytes (srStdout res) == want)

-- | Compile one program (both opt levels), emit ELF64 + PE32+, verify,
-- check deterministic re-emission, and simulate both bases.
programRun :: Counts -> Prog -> IO Counts
programRun ref0 (name, mm, want, fuel) = do
  ref1 <- optRun ref0 False
  optRun ref1 True
  where
    optRun ref doOpt = do
      let tag = name ++ "-opt" ++ (if doOpt then "6" else "0")
      (refA, cn) <- expectRight ref ("lower-" ++ tag) (compileX86ModuleWithOpt LinuxX86_64 doOpt mm)
      (refB, _reach) <- expectRight refA ("reachable-" ++ tag) (x86LinkReachable cn)
      refC <- ok refB ("entry-" ++ tag) (cxEntry cn == "main")
      -- ELF64 PIE.
      (refD, elfImg) <- expectRight refC ("elf-emit-" ++ tag) (emitX86Elf cn)
      (refE, elfInfo) <- expectRight refD ("elf-verify-" ++ tag) (verifyElfWithGot ElfPie ElfX86_64 elfImg)
      refF <- ok refE ("elf-slots-" ++ tag) (length (egiGotSlots elfInfo) == length (cxGotSyms cn))
      (refG, elfImg2) <- expectRight refF ("elf-emit2-" ++ tag) (emitX86Elf cn)
      refH <- ok refG ("elf-deterministic-" ++ tag) (elfImg == elfImg2)
      refI <- okFails refH ("elf-truncate-" ++ tag) (verifyElfWithGot ElfPie ElfX86_64 (B.take (B.length elfImg - 64) elfImg))
      -- PE32+.
      (refJ, peImg) <- expectRight refI ("pe-emit-" ++ tag) (emitX86Pe cn)
      (refK, peInfo) <- expectRight refJ ("pe-verify-" ++ tag) (verifyPeWithGot PeAmd64 PeExe peImg)
      refL <- ok refK ("pe-slots-" ++ tag) (length (pgiGotSlots peInfo) == length (cxGotSyms cn))
      (refM, peImg2) <- expectRight refL ("pe-emit2-" ++ tag) (emitX86Pe cn)
      refN <- ok refM ("pe-deterministic-" ++ tag) (peImg == peImg2)
      refO <- okFails refN ("pe-truncate-" ++ tag) (verifyPeWithGot PeAmd64 PeExe (B.take (B.length peImg - 64) peImg))
      -- Cold table round-trip + simulator at both bases.
      (refP, pairs) <- expectRight refO ("cold-decode-" ++ tag) (coldTableFromBytes (cxColdBytes cn) 0)
      refQ <- ok refP ("cold-count-" ++ tag) (length pairs == Map.size (unRegistry (cxRegistry cn)))
      simBoth refQ tag elfImg fuel want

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

-- ------------------------------------------------------------ GOT hot-patch

hotswapSuite :: Counts -> IO Counts
hotswapSuite ref0 = do
  (ref1, cn) <- expectRight ref0 "hot-lower" (compileX86ModuleWithOpt LinuxX86_64 False hotModule)
  ref2 <- ok ref1 "hot-gotsyms" (cxGotSyms cn == ["fn.main", "fn.pa", "fn.pb"])
  (ref3, img) <- expectRight ref2 "hot-emit" (emitX86Elf cn)
  ref4 <- simBoth ref3 "hot-v1" img 20000000 "11\n"
  (ref5, slot1) <- expectRight ref4 "hot-slot1" (elfGotSlot img 1)
  (ref6, slot2) <- expectRight ref5 "hot-slot2" (elfGotSlot img 2)
  ref7 <- ok ref6 "hot-slots-differ" (slot1 /= slot2)
  (ref8, patched) <- expectRight ref7 "hot-patch" (patchElfGotSlot img 1 slot2)
  (ref9, _) <- expectRight ref8 "hot-reverify" (verifyElfWithGot ElfPie ElfX86_64 patched)
  (ref10, slot1p) <- expectRight ref9 "hot-slot1p" (elfGotSlot patched 1)
  ref11 <- ok ref10 "hot-slot-changed" (slot1p == slot2)
  (ref12, rangeBefore) <- expectRight ref11 "hot-text-before" (elfTextRange img)
  (ref13, rangeAfter) <- expectRight ref12 "hot-text-after" (elfTextRange patched)
  let slice bs (off, len) = B.take len (B.drop off bs)
  ref14 <- ok ref13 "hot-text-identical" (rangeBefore == rangeAfter && slice img rangeBefore == slice patched rangeAfter)
  simBoth ref14 "hot-v2" patched 20000000 "12\n"

-- ------------------------------------------------------------ CLI end-to-end

-- | CLI end-to-end with poisoned toolchain shims on @PATH@: the pure
-- Haskell CLI must never invoke @clang@\/@ld@\/@as@\/@python@.
cliSuite :: Counts -> String -> IO Counts
cliSuite ref0 tmp = do
  mCli <- lookupEnv "MSTG_X86_64_CLI"
  let cli = case mCli of
        Just p -> p
        Nothing -> ".build/bin/mstg-x86_64-native"
  present <- doesFileExist cli
  ref1 <- ok ref0 "cli-present" present
  if not present
    then return ref1
    else do
      let libPath = tmp ++ "/Lib.bmstg"
          mainPath = tmp ++ "/Main.bmstg"
          appPath = tmp ++ "/wo35-x86-64-multiapp"
      B.writeFile libPath (freezeBinary libModule)
      B.writeFile mainPath (freezeBinary mainModule)
      ref2 <- poisonShims ref1 tmp
      (code, _, _) <-
        readCreateProcessWithExitCode
          ( (proc cli [libPath, mainPath, "--arch=linux-x86_64", "--entry", "main", "-o", appPath])
              {env = Just [("PATH", tmp ++ "/shims:/usr/bin:/bin")]}
          )
          ""
      ref3 <- ok ref2 "cli-multi-exit" (code == ExitSuccess)
      shimHit <- doesFileExist (tmp ++ "/shims/invoked.log")
      ref4 <- ok ref3 "cli-no-toolchain" (not shimHit)
      appOk <- doesFileExist appPath
      ref5 <- ok ref4 "cli-wrote-app" appOk
      ref6 <-
        if appOk
          then do
            app <- B.readFile appPath
            (refA, _) <- expectRight ref5 "cli-verify" (verifyElfWithGot ElfPie ElfX86_64 app)
            simBoth refA "cli-multiapp" app 20000000 "42\n"
          else return ref5
      ref7 <- cliHotPatch ref6 cli tmp
      (badCode, _, _) <-
        readCreateProcessWithExitCode
          (proc cli [libPath, "--arch=nope-x86_64", "-o", tmp ++ "/nope"])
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
      (ref1, cnHot) <- expectRight ref "cli-hot-lower" (compileX86ModuleWithOpt LinuxX86_64 False hotModule)
      (ref2, img) <- expectRight ref1 "cli-hot-emit" (emitX86Elf cnHot)
      let orig = dir ++ "/hotcli-orig"
          patched = dir ++ "/hotcli-patched"
      B.writeFile orig img
      (code, _, _) <-
        readCreateProcessWithExitCode
          (proc cli ["--hot-patch-got", orig, "--slot", "1", "--target", "fn.pb", "-o", patched])
          ""
      ref3 <- ok ref2 "cli-hotpatch-exit" (code == ExitSuccess)
      patchedOk <- doesFileExist patched
      ref4 <- ok ref3 "cli-hotpatch-wrote" patchedOk
      if patchedOk
        then do
          app <- B.readFile patched
          simBoth ref4 "cli-hotcli" app 20000000 "12\n"
        else return ref4

-- ------------------------------------------------------------ refusals

-- | Fail-closed refusal vectors: every out-of-subset shape is a 'Left'
-- starting with @refuse-x86_64:@, never a miscompile.
refusalSuite :: Counts -> IO Counts
refusalSuite ref0 = do
  ref1 <- isRefusal ref0 "refuse-foreign" foreignMod
  ref2 <- isRefusal ref1 "refuse-primop" primopMod
  ref3 <- isRefusal ref2 "refuse-unknown-call" unknownCallMod
  ref4 <- isRefusal ref3 "refuse-recursive-let" recLetMod
  ref5 <- isRefusal ref4 "refuse-top-con" topConMod
  isRefusalArch ref5 "refuse-non-x86-arch"
  where
    isRefusal ref name mm = case compileX86ModuleWithOpt LinuxX86_64 False mm of
      Left err -> do
        a <- ok ref (name ++ "-left") True
        ok a (name ++ "-prefix") (take (length pfx) err == pfx)
      Right _ -> ok ref name False
    isRefusalArch ref name = case compileX86ModuleWithOpt DarwinArm64 False (let (_, mm, _, _) = progFib in mm) of
      Left err -> do
        a <- ok ref (name ++ "-left") True
        ok a (name ++ "-prefix") (take (length pfx) err == pfx)
      Right _ -> ok ref name False
    pfx = "refuse-x86_64:"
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

-- ------------------------------------------------------------ tampers

-- | Negative tamper plants: truncated or corrupted images fail closed.
tamperSuite :: Counts -> IO Counts
tamperSuite ref0 = do
  let (_, fibMm, _, _) = progFib
  (ref1, cn) <- expectRight ref0 "tamper-lower" (compileX86ModuleWithOpt LinuxX86_64 False fibMm)
  (ref2, img) <- expectRight ref1 "tamper-emit" (emitX86Elf cn)
  (ref3, peImg) <- expectRight ref2 "tamper-pe-emit" (emitX86Pe cn)
  ref4 <- okFails ref3 "tamper-trunc-elf" (verifyElfWithGot ElfPie ElfX86_64 (B.take (B.length img - 64) img))
  ref5 <- okFails ref4 "tamper-trunc-pe" (verifyPeWithGot PeAmd64 PeExe (B.take (B.length peImg - 64) peImg))
  ref6 <- okFails ref5 "tamper-slot-oob" (patchElfGotSlot img 100000 0)
  ref7 <- okFails ref6 "tamper-slotread-oob" (elfGotSlot img 100000)
  ref8 <- okFails ref7 "tamper-nonelf" (verifyElfWithGot ElfPie ElfX86_64 (B.pack (map (fromIntegral . fromEnum) ("not an elf image at all" :: String))))
  let badMachine = B.concat [B.take 18 img, B.pack [183, 0], B.drop 20 img]
  ref9 <- okFails ref8 "tamper-bad-machine" (verifyElfWithGot ElfPie ElfX86_64 badMachine)
  let cnBad = cn {cxGotSyms = cxGotSyms cn ++ ["fn.nosuchfn"]}
  ref10 <- okFails ref9 "tamper-unknown-got" (emitX86Elf cnBad)
  okFails ref10 "tamper-sim-nonelf" (verifyElfWithGot ElfPie ElfX86_64 B.empty)

-- ------------------------------------------------------------ round-trips

-- | Input round-trips: thawed @.mstg@ lowers identically, and a
-- hand-written @.jstg.json@ document flows @parseJson -> readAstDoc ->
-- fromJstgDoc -> compileX86Module@ into verified, simulated images: the
-- 12th canonical program (@jstgdoc=42@).
roundtripSuite :: Counts -> IO Counts
roundtripSuite ref0 = do
  let (_, fibMm, _, _) = progFib
  (ref1, thawed) <- expectRight ref0 "thaw-text-fib" (thawText (freezeText fibMm))
  (ref2, cnT) <- expectRight ref1 "lower-thawed" (compileX86ModuleWithOpt LinuxX86_64 False thawed)
  (ref3, cnD) <- expectRight ref2 "lower-direct" (compileX86ModuleWithOpt LinuxX86_64 False fibMm)
  ref4 <- ok ref3 "thawed-identical" (map atomCode (cxAtoms cnT) == map atomCode (cxAtoms cnD))
  (ref5, doc) <- expectRight ref4 "jstg-parse" (parseJson jstgDoc >>= readAstDoc)
  (ref6, mmJ) <- expectRight ref5 "jstg-bridge" (fromJstgDoc llvmPhaseBProfile doc)
  (ref7, cnJ) <- expectRight ref6 "jstg-lower" (compileX86Module LinuxX86_64 mmJ)
  (ref8, cnJ2) <- expectRight ref7 "jstg-lower-direct" (compileX86AstDoc LinuxX86_64 doc)
  ref9 <- ok ref8 "jstg-identical" (map atomCode (cxAtoms cnJ) == map atomCode (cxAtoms cnJ2))
  programRun ref9 ("jstgdoc", mmJ, "42\n", 20000000)
  where
    jstgDoc =
      "{\"format\": \"jstg\", \"version\": \"2.2-draft\", \"profile\": \"pure\", \"producer\": {\"compiler\": \"ghc\", \"version\": \"9.14.1\", \"adapter\": \"test\"}, \"opt\": \"O0\", \"opt_flags\": [], \"interface\": null, \"requires\": [], \"module\": {\"unit\": \"test\", \"name\": \"Main\"}, \"bindings\": [{\"kind\": \"bind\", \"rec\": false, \"binds\": [{\"binder\": {\"id\": {\"entity\": \"binding\", \"unit\": \"test\", \"module\": \"Main\", \"name\": \"main\", \"ns\": \"v\"}, \"reps\": [\"int\"], \"exported\": true}, \"rhs\": {\"kind\": \"closure\", \"args\": [], \"body\": {\"e\": \"lit\", \"lit\": {\"l\": \"number\", \"type\": \"int\", \"value\": \"42\"}}, \"ccs\": \"current\", \"free\": [], \"update\": \"reentrant\"}}]}], \"constructors\": [], \"tycons\": [], \"externals\": []}"

main :: IO ()
main = do
  tmp0 <- getTemporaryDirectory
  let tmp = tmp0 ++ "/wo35-x86-64-check"
  ex <- doesDirectoryExist tmp
  if ex then removeDirectoryRecursive tmp else return ()
  createDirectoryIfMissing True tmp
  ref1 <- encoderSuite (0, 0)
  ref2 <- foldr perProg (return ref1) allProgs
  ref3 <- hotswapSuite ref2
  ref4 <- cliSuite ref3 tmp
  ref5 <- refusalSuite ref4
  ref6 <- tamperSuite ref5
  ref7 <- roundtripSuite ref6
  let (passed, failed) = ref7
  hPutStrLn stderr ("WO35 checks: " ++ show passed ++ " passed, " ++ show failed ++ " failed")
  if failed == 0 then return () else error "WO35 checks failed"
  where
    perProg prog acc = do
      ref <- acc
      programRun ref prog
