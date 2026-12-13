-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the pure-Haskell classfile writer: a real
-- adapter-built arithmetic method plus a branching method emit
-- deterministic Java 25 bytes whose binary structure parses
-- (magic, version, pool indexing, flags, fields, methods, @Code@
-- and @StackMapTable@ attributes), the seven senior-review hardening
-- fixes are pinned by focused positive/negative probes (strict array
-- and method descriptor parsing with exact frame types, @setLocal@
-- preservation plus split-wide clobbering, @newarray@ without a stack
-- pop, Modified UTF-8, @<init>@ substitution with no silent @Top@,
-- @u2@/@code_length@/thunk-arity/infos refusal, offset-0 branch
-- frames with terminal @goto@ and no unreachable code), reference
-- joins widen to the least upper bound (array/Fiber to
-- @java/lang/Object@, with @aload@ from a non-reference slot
-- refused) plus a 2,000-op scaling probe, and
-- @--emit-arithmetic-dir@ writes loadable @hs/main/ArithSample.class@,
-- @hs/main/RichSample.class@ and @hs/main/ModuleSample.class@ files
-- plus @SampleBundle.jar@ (and a long-@Main-Class@
-- @SampleLongManifest.jar@) for the JVM harness, and the Step 6
-- envelope route writes @HelloPure.jar@ (the real Hello document
-- packaged in pure Haskell) plus @PureMultiModule.jar@ (a synthetic
-- two-module @Linker@ program) for end-to-end JVM qualification. The
-- Phase 7/8 hardening is pinned by negative probes for
-- multi-@MethodInfo@ methods, zero-incoming and captured-thunk
-- geometry, duplicate CAF info indices, a captured-thunk CAF
-- registration, empty JAR segments, surrogate code points, and
-- overlong @Main-Class@ wrapping (with a Haskell unwrap pin plus a
-- @java.util.jar.Manifest@ roundtrip in the JVM harness), and the
-- Step 6 envelope gate is pinned by eighteen packaging negatives
-- (empty/two-entry/duplicate-module jars, four out-of-bounds table
-- windows, two unplaced @infos@ holes, a statics-missing @Thunk@,
-- two @void#@ table rows, a foreign method owner, two binding row
-- mismatches, an entry identity mismatch, and a return-point entry)
-- plus one thunk-entry positive (the O0 CAF-root shape) and four wire-v2
-- decode negatives (unknown top-level key, entry without
-- entry_label, duplicate captured-thunk label, sat label naming the
-- group entry) and a gapped-placement positive (labels @[0, 5]@
-- admit @infos[5]@). The pruned standalone leg refuses a
-- boot-links archive whose path/CRC/size set disagrees with the boot
-- archive. Pure legs only: no @java@ call, no oracle weakening. The
-- MSTG 3.0 pure-JVM-backend legs drive thirteen scalar kernels
-- (hello, fib20, tak, collatz(27)=111, tailSum, diamondSharing with
-- an exact force count, higherOrderMapFold=85, letRecMutual,
-- nqueens(8)=92, rbTreeMap=80, byteArraySieve(<1000)=168,
-- mutVarAccum, unboxedQuotRem) plus two beyond-oracle kernels with
-- pinned refusal reasons (overAppliedPap=42 through a real @Pap@
-- over-application chain, catchRaiseRecovery=77 through @catch#@
-- over a JVM exception table) plus a @raise#@ refusal kernel
-- through the unified driver into executable JARs, link a two-module
-- Lib+Main program with duplicate-module refusal, probe the boot
-- archive through parse\/lift\/lint\/opt\/lower, and self-check the
-- Haskell-side boot cache. Live @java -jar@ legs run only when
-- @GHC_JVM_JAVA@ names a JVM; the probe and cache legs need
-- @GHC_JVM_BOOT_DOCS@ and the boot-archive paths.
module Main (main) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException, bracket, evaluate, finally, try)
import Control.Monad (forM, forM_, unless, when)
import Data.Bits (shiftL)
import Data.Char (chr, isSpace, ord)
import qualified Data.ByteString as BS
import Data.Word (Word8)
import System.CPUTime (getCPUTime)
import System.Directory (createDirectory, createDirectoryIfMissing, doesFileExist, getPermissions, setPermissions, getTemporaryDirectory, listDirectory, makeAbsolute, removeDirectoryRecursive, removeFile, Permissions (executable))
import System.Environment (getArgs, lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode (..))
import System.IO (hClose, hGetContents, openTempFile)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, sort)
import System.FilePath ((</>), takeDirectory, takeFileName)
import qualified System.Process as Process
import qualified Data.Map.Strict as Map
import qualified LinkMetadata as LM
import FinishedBodyAdapter (adaptPureBody)
import FinishedMethod
  ( FinishedMethod (..)
  , FinishedOp (..)
  , InfoKind (..)
  , MethodInfo (..)
  )
import PlanModel
  ( Admission (..)
  , MethodRef (..)
  , Op (..)
  , Plan (..)
  , ReservedSlot (..)
  , SlotDecl (..)
  , SlotType (..)
  , WorkerIdent (..)
  , planGate
  , validatePlan
  )
import ClassFileWriter
  (ModuleCodeSpec (..), wave22bLinkingContract, writeCodeClass, writeModuleCodeClass)
import JarWriter
  ( ZipEntryRaw (..)
  , crc32
  , decodeNameBytes
  , encodeUtf8
  , readZipEntriesRaw
  , writeJar
  , writeJarRaw
  , writeJarWithManifestRaw
  )
import ExecutableJarAssembler
  ( ExecutableJarSpec (..)
  , PreloadedBootCache (..)
  , preloadBootCache
  , assembleExecutableJarBytes
  , assembleExecutableJarCachedBytes
  , assembleExecutableJarPrunedBytes
  , assembleExecutableJarPrunedCachedBytes
  , checkClassPlacement
  , depRaws
  )
import EnvelopePackager
  ( PackagedEnvelope (..)
  , decodePackagedEnvelopeBytes
  , helloPackagedEnvelope
  , normalizeNixStoreLibraryPath
  , packageEnvelope
  , packageEnvelopesToJar
  , rewriteSrcLocFileArgs
  )
import PureCompilerDaemon (normalizeDaemonArgv)
import PureSourceToJar
  ( PureSourceToJarSpec (..)
  , PureEnvelopeToJarSpec (..)
  , MstgDriveResult (..)
  , MstgDriverRequest (..)
  , PureJvmBackendLink (..)
  , compileAstDocInMemoryPureBytes
  , compilePureJvmBackend
  , compileSourceToJarPureBytes
  , compileSourcesViaModuleEnvelopePureBytes
  , defaultMstgDriverRequest
  , driveMstgLabeled
  , jvmLinkDrivenModules
  , resolvePureJvmEntry
  )
import Jstg.Ast
  ( AstAlt (..)
  , AstAltCon (..)
  , AstAltType (..)
  , AstArg (..)
  , AstBind (..)
  , AstBinder (AstBinder)
  , AstDoc (..)
  , AstExpr (..)
  , AstIdent (..)
  , AstItem (..)
  , AstLiteral (..)
  , AstRep (..)
  , AstRhs (..)
  , AstConstructor (AstConstructor)
  , AstExternal (..)
  , AstTycon (..)
  , Entity (..)
  , astModule
  , bootArchiveAstEnvelope
  , readAstDoc
  , readAstDocWithEnvelope
  )
import qualified Jstg.Ast as AstA
import MstgAst
  ( MstgAlt (..)
  , MstgAltCon (..)
  , MstgAltType (..)
  , MstgArg (..)
  , MstgBind (..)
  , MstgBinder (..)
  , MstgConLayout (..)
  , MstgDataCon (..)
  , MstgExpr (..)
  , MstgIdent (..)
  , MstgItem (..)
  , MstgLit (..)
  , MstgModule (..)
  , MstgOp (..)
  , MstgRep (..)
  , MstgRhs (..)
  , MstgTyCon (..)
  , jvm25Profile
  )
import MstgBridge (fromJstgDoc, toJstgDoc)
import MstgCodec (freezeBinary, freezeText, thawBinary, thawText)
import MstgDriverPipeline (InputFormat (..), decodeDriverInput)
import MstgEval (EvalValue (..), evalModule, evalModuleCount)
import MstgLint (lintModule)
import MstgOpt (defaultOptEnv, defaultPipeline, runMstgPipeline)
import MstgToJvmClass (JvmProgram (..), hasStackMapTable, jvmAssembleJar, jvmMainClass)
import Jstg.Json (parseJson)
import ModuleRefCaseLower
  ( caseGlobalRefs
  , caseResumeLayout
  , entryKind
  , lowerRefCaseMethods
  , sourceLabel
  )
import ModuleRequest
  ( CaseResume (..)
  , ModuleRequest (..)
  , RefBodyAlt (..)
  )
import ModuleEnvelope (produceEnvelopeNative)
import StockTestsuiteHc
  ( StockInvocation (..)
  , cleanFrontendStderr
  , parseStockInvocation
  )

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> runChecks
    ["--emit-arithmetic-dir", dir] -> do
      absDir <- makeAbsolute dir
      emitArithmetic absDir
    _ -> ioError (userError "usage: classfile-writer-check [--emit-arithmetic-dir DIR]")

-- ------------------------------------------------------------ samples

-- Note [Total List Indexing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Every list lookup in this module is total: 'atMay' uses 'drop'
-- plus an explicit constructor match ('Nothing' on negative or
-- out-of-range positions), 'lastIs' matches on 'reverse' instead of
-- partial 'last', and prefix drops use total 'take' instead of
-- partial 'init'. Out-of-range probes fail closed as 'False' (or a
-- benign fallback) rather than throwing on '(!!)'/'last'/'init'.

-- | Total indexed read ('Nothing' for negative or out-of-range).
-- See Note [Total List Indexing].
atMay :: [a] -> Int -> Maybe a
atMay xs i
  | i < 0 = Nothing
  | otherwise = case drop i xs of
      (y : _) -> Just y
      [] -> Nothing

-- | Total last-byte check ('False' on empty input).
-- See Note [Total List Indexing].
lastIs :: Eq a => [a] -> a -> Bool
lastIs xs want = case reverse xs of
  (y : _) -> y == want
  [] -> False

-- | Total drop-last: all but the final element, '[]' on empty input.
-- See Note [Total List Indexing].
dropLast :: [a] -> [a]
dropLast xs = take (length xs - 1) xs

docHash :: String
docHash = replicate 64 'a'

srcHash :: String
srcHash = replicate 64 'b'

vIdent :: LM.Identity
vIdent = LM.Identity "binding" "main" "ArithSample" "arith" "v" Nothing Nothing

vWorker :: WorkerIdent
vWorker = WorkerIdent "main" "ArithSample" "arith" "v"

reservedSlots :: [ReservedSlot]
reservedSlots =
  [ ReservedSlot 0 1 TyRef "receiver"
  , ReservedSlot 1 1 TyRef "fiber"
  ]

className :: String
className = "hs/main/ArithSample"

mkPlan :: String -> [SlotDecl] -> [Op] -> Plan
mkPlan mname slots code =
  Plan
    vWorker
    (MethodRef className mname)
    docHash
    srcHash
    reservedSlots
    slots
    code
    (Admission vWorker docHash srcHash planGate)

longSlot :: [SlotDecl]
longSlot = [SlotDecl 2 2 TyLong]

bankRead :: Int -> [Op]
bankRead idx = [OALoad 1, OGetField, OLdcInt (toInteger idx), OLALoad]

-- | The frozen word-bank result write plus @RETURN = 2@: bank @w0@
-- from slot 2, then @ldc_int 2, ireturn@.
bankTail :: [Op]
bankTail =
  [ OALoad 1, OGetField, OLdcInt 0, OLLoad 2, OLAStore
  , OLdcInt 2, OIReturn
  ]

-- | @(w0 + w1) * 3 - 7@ into @w0@: add, scaled multiply, subtract,
-- chained through the word local, then the @RETURN@ tail.
planArith :: Plan
planArith = mkPlan "b0" longSlot
  ( [OLabel "e" [0, 1]]
    ++ bankRead 0 ++ bankRead 1 ++ [OLAdd, OLStore 2]
    ++ [OLLoad 2, OLdcLong 3, OLMul, OLStore 2]
    ++ [OLLoad 2, OLdcLong 7, OLSub, OLStore 2]
    ++ bankTail
  )

-- | Branching equality probe: @1@ when @w0 == w1@ else @0@, through
-- @ifeq@/@goto@/labels plus the @RETURN@ tail.
planBranch :: Plan
planBranch = mkPlan "b1" longSlot
  ( [OLabel "e" [0, 1]]
    ++ bankRead 0 ++ bankRead 1 ++ [OLCmp, OIfeq "t"]
    ++ [OLdcLong 0, OLStore 2, OGoto "done"]
    ++ [OLabel "t" [0, 1], OLdcLong 1, OLStore 2]
    ++ [OLabel "done" [0, 1, 2]]
    ++ bankTail
  )

info0 :: MethodInfo
info0 = MethodInfo 0 Function "b0" 0 0 0 0 0 False

info1 :: MethodInfo
info1 = MethodInfo 1 Function "b1" 0 0 0 0 0 False

adapt :: String -> LM.Identity -> Integer -> [MethodInfo] -> Plan -> IO FinishedMethod
adapt ctx ident label infos plan = do
  case validatePlan plan of
    Left why -> ioError (userError (ctx ++ ": plan refused: " ++ why))
    Right () -> pure ()
  case adaptPureBody ident label infos plan of
    Left why -> ioError (userError (ctx ++ ": adapter refused: " ++ why))
    Right method -> pure method

sampleMethods :: IO [FinishedMethod]
sampleMethods = do
  arith <- adapt "arith" vIdent 0 [info0] planArith
  branch <- adapt "branch" vIdent 1 [info1] planBranch
  pure [arith, branch]

sampleBytes :: IO BS.ByteString
sampleBytes = do
  methods <- sampleMethods
  case writeCodeClass className methods of
    Left why -> ioError (userError ("emission refused: " ++ why))
    Right bytes -> pure bytes

-- ------------------------------------------------------------ classfile parser

pU1 :: [Word8] -> Either String (Int, [Word8])
pU1 (b : rest) = Right (fromIntegral b, rest)
pU1 [] = Left "classfile parser: truncated"

pU2 :: [Word8] -> Either String (Int, [Word8])
pU2 (a : b : rest) = Right (fromIntegral a `shiftL` 8 + fromIntegral b, rest)
pU2 _ = Left "classfile parser: truncated"

pU4 :: [Word8] -> Either String (Integer, [Word8])
pU4 (a : b : c : d : rest) =
  Right (fromIntegral a `shiftL` 24 + fromIntegral b `shiftL` 16
    + fromIntegral c `shiftL` 8 + fromIntegral d, rest)
pU4 _ = Left "classfile parser: truncated"

pBytes :: Int -> [Word8] -> Either String ([Word8], [Word8])
pBytes n input
  | length input >= n = Right (take n input, drop n input)
  | otherwise = Left "classfile parser: truncated"

data CPEnt
  = CP_Utf8 String [Word8]
  | CP_Int Int
  | CP_Long Integer
  | CP_Skip8
  | CP_Class Int
  | CP_String Int
  | CP_Field Int Int
  | CP_Method Int Int
  | CP_Iface Int Int
  | CP_NT Int Int
  | CP_Handle Int Int
  | CP_MType Int
  | CP_Dyn Int Int
  | CP_ModPack Int
  deriving (Eq, Show)

-- | Parse @cpCount - 1@ slots: @Long@/@Double@ consume two, and the
-- padding index is recorded so the check can prove the 2-slot rule.
parseCP :: Int -> [Word8] -> Either String ([(Int, CPEnt)], [Int], [Word8])
parseCP count input = go 1 input [] []
  where
    go :: Int -> [Word8] -> [(Int, CPEnt)] -> [Int] -> Either String ([(Int, CPEnt)], [Int], [Word8])
    go idx rest acc pads
      | idx >= count = Right (reverse acc, reverse pads, rest)
      | otherwise = do
          (tag, rest1) <- pU1 rest
          case tag of
            1 -> do
              (len, rest2) <- pU2 rest1
              (bytes, rest3) <- pBytes len rest2
              go (idx + 1) rest3 ((idx, CP_Utf8 (decodeUtf8 bytes) bytes) : acc) pads
            3 -> do
              (val, rest2) <- pU4 rest1
              go (idx + 1) rest2 ((idx, CP_Int (fromInteger (signed32 val))) : acc) pads
            4 -> do
              (_, rest2) <- pBytes 4 rest1
              go (idx + 1) rest2 ((idx, CP_Skip8) : acc) pads
            5 -> do
              (hi, rest2) <- pU4 rest1
              (lo, rest3) <- pU4 rest2
              go (idx + 2) rest3 ((idx, CP_Long (signed64 hi lo)) : acc) ((idx + 1) : pads)
            6 -> do
              (_, rest2) <- pBytes 8 rest1
              go (idx + 2) rest2 ((idx, CP_Skip8) : acc) ((idx + 1) : pads)
            7 -> do
              (name, rest2) <- pU2 rest1
              go (idx + 1) rest2 ((idx, CP_Class name) : acc) pads
            8 -> do
              (text, rest2) <- pU2 rest1
              go (idx + 1) rest2 ((idx, CP_String text) : acc) pads
            9 -> refPair CP_Field rest1 idx acc pads
            10 -> refPair CP_Method rest1 idx acc pads
            11 -> refPair CP_Iface rest1 idx acc pads
            12 -> refPair CP_NT rest1 idx acc pads
            15 -> do
              (kind, rest2) <- pU1 rest1
              (ref, rest3) <- pU2 rest2
              go (idx + 1) rest3 ((idx, CP_Handle kind ref) : acc) pads
            16 -> do
              (desc, rest2) <- pU2 rest1
              go (idx + 1) rest2 ((idx, CP_MType desc) : acc) pads
            17 -> refPair CP_Dyn rest1 idx acc pads
            18 -> refPair CP_Dyn rest1 idx acc pads
            19 -> do
              (name, rest2) <- pU2 rest1
              go (idx + 1) rest2 ((idx, CP_ModPack name) : acc) pads
            20 -> do
              (name, rest2) <- pU2 rest1
              go (idx + 1) rest2 ((idx, CP_ModPack name) : acc) pads
            _ -> Left ("classfile parser: unknown constant pool tag: " ++ show tag)
    refPair :: (Int -> Int -> CPEnt) -> [Word8] -> Int -> [(Int, CPEnt)] -> [Int]
      -> Either String ([(Int, CPEnt)], [Int], [Word8])
    refPair mk rest1 idx acc pads = do
      (a, rest2) <- pU2 rest1
      (b, rest3) <- pU2 rest2
      go (idx + 1) rest3 ((idx, mk a b) : acc) pads
    signed32 :: Integer -> Integer
    signed32 v = if v >= 0x80000000 then v - 0x100000000 else v
    signed64 :: Integer -> Integer -> Integer
    signed64 hi lo =
      let raw = hi `shiftL` 32 + lo
      in if raw >= 0x8000000000000000 then raw - 0x10000000000000000 else raw

decodeUtf8 :: [Word8] -> String
decodeUtf8 [] = []
decodeUtf8 (b : rest)
  | b < 0x80 = chr (fromIntegral b) : decodeUtf8 rest
  | otherwise = '?' : decodeUtf8 rest

lookupCP :: [(Int, CPEnt)] -> Int -> Either String CPEnt
lookupCP entries idx = case lookup idx entries of
  Just ent -> Right ent
  Nothing -> Left ("classfile parser: missing pool entry: " ++ show idx)

cpUtf8At :: [(Int, CPEnt)] -> Int -> Either String String
cpUtf8At entries idx = do
  ent <- lookupCP entries idx
  case ent of
    CP_Utf8 text _ -> Right text
    _ -> Left ("classfile parser: pool entry is not Utf8: " ++ show idx)

-- | Every raw Modified UTF-8 byte string in the pool, for byte-exact
-- encoding pins that decoded text cannot express.
cpUtf8Raw :: [(Int, CPEnt)] -> [[Word8]]
cpUtf8Raw entries = [bytes | (_, CP_Utf8 _ bytes) <- entries]

classNameAt :: [(Int, CPEnt)] -> Int -> Either String String
classNameAt entries idx = do
  ent <- lookupCP entries idx
  case ent of
    CP_Class nameIdx -> cpUtf8At entries nameIdx
    _ -> Left ("classfile parser: pool entry is not Class: " ++ show idx)

-- | One parsed attribute: name plus raw body.
data Attr = Attr
  { attrName :: String
  , attrBody :: [Word8]
  } deriving (Show)

parseAttrs :: [(Int, CPEnt)] -> Int -> [Word8] -> Either String ([Attr], [Word8])
parseAttrs cp count input = go count input []
  where
    go :: Int -> [Word8] -> [Attr] -> Either String ([Attr], [Word8])
    go 0 rest acc = Right (reverse acc, rest)
    go n rest acc = do
      (nameIdx, rest1) <- pU2 rest
      (len, rest2) <- pU4 rest1
      (body, rest3) <- pBytes (fromInteger len) rest2
      name <- cpUtf8At cp nameIdx
      go (n - 1) rest3 (Attr name body : acc)

data FieldRow = FieldRow
  { fieldFlags :: Int
  , fieldName :: String
  , fieldDesc :: String
  } deriving (Show)

parseFields :: [(Int, CPEnt)] -> Int -> [Word8] -> Either String ([FieldRow], [Word8])
parseFields cp count input = go count input []
  where
    go :: Int -> [Word8] -> [FieldRow] -> Either String ([FieldRow], [Word8])
    go 0 rest acc = Right (reverse acc, rest)
    go n rest acc = do
      (flags, rest1) <- pU2 rest
      (nameIdx, rest2) <- pU2 rest1
      (descIdx, rest3) <- pU2 rest2
      (attrCount, rest4) <- pU2 rest3
      (attrs, rest5) <- parseAttrs cp attrCount rest4
      name <- cpUtf8At cp nameIdx
      desc <- cpUtf8At cp descIdx
      when (not (null attrs)) (Left "classfile parser: field carries attributes")
      go (n - 1) rest5 (FieldRow flags name desc : acc)

data CodeAttr = CodeAttr
  { codeMaxStack :: Int
  , codeMaxLocals :: Int
  , codeBytes :: [Word8]
  , codeSMT :: Maybe [Word8]
  } deriving (Show)

data MethodRow = MethodRow
  { methodFlags :: Int
  , methodName :: String
  , methodDesc :: String
  , methodCode :: CodeAttr
  } deriving (Show)

parseMethods :: [(Int, CPEnt)] -> Int -> [Word8] -> Either String ([MethodRow], [Word8])
parseMethods cp count input = go count input []
  where
    go :: Int -> [Word8] -> [MethodRow] -> Either String ([MethodRow], [Word8])
    go 0 rest acc = Right (reverse acc, rest)
    go n rest acc = do
      (flags, rest1) <- pU2 rest
      (nameIdx, rest2) <- pU2 rest1
      (descIdx, rest3) <- pU2 rest2
      (attrCount, rest4) <- pU2 rest3
      (attrs, rest5) <- parseAttrs cp attrCount rest4
      name <- cpUtf8At cp nameIdx
      desc <- cpUtf8At cp descIdx
      code <- findCode attrs
      go (n - 1) rest5 (MethodRow flags name desc code : acc)
    findCode :: [Attr] -> Either String CodeAttr
    findCode attrs = case [bd | Attr an bd <- attrs, an == "Code"] of
      [body] -> decodeCode body
      _ -> Left "classfile parser: method without exactly one Code attribute"
    decodeCode :: [Word8] -> Either String CodeAttr
    decodeCode body = do
      (maxStack, rest1) <- pU2 body
      (maxLocals, rest2) <- pU2 rest1
      (codeLen, rest3) <- pU4 rest2
      (code, rest4) <- pBytes (fromInteger codeLen) rest3
      (exLen, rest5) <- pU2 rest4
      (_, rest6) <- pBytes (exLen * 8) rest5
      (attrCount, rest7) <- pU2 rest6
      (inner, rest8) <- parseAttrs cp attrCount rest7
      when (not (null rest8)) (Left "classfile parser: trailing Code bytes")
      let smt = case [ib | Attr ina ib <- inner, ina == "StackMapTable"] of
            [innerBody] -> Just innerBody
            _ -> Nothing
          others = [ina | Attr ina _ <- inner, ina /= "StackMapTable"]
      when (not (null others)) (Left "classfile parser: unexpected Code attribute")
      Right (CodeAttr maxStack maxLocals code smt)

data ClassFile = ClassFile
  { clsMinor :: Int
  , clsMajor :: Int
  , clsCP :: [(Int, CPEnt)]
  , clsPads :: [Int]
  , clsCount :: Int
  , clsFlags :: Int
  , clsThis :: String
  , clsSuper :: String
  , clsFields :: [FieldRow]
  , clsMethods :: [MethodRow]
  } deriving (Show)

parseClassFile :: BS.ByteString -> Either String ClassFile
parseClassFile bytes = do
  let input = BS.unpack bytes
  (magic, rest1) <- pU4 input
  when (magic /= 0xcafebabe) (Left "classfile parser: bad magic")
  (minor, rest2) <- pU2 rest1
  (major, rest3) <- pU2 rest2
  (count, rest4) <- pU2 rest3
  (entries, pads, rest5) <- parseCP count rest4
  (flags, rest6) <- pU2 rest5
  (thisIdx, rest7) <- pU2 rest6
  (superIdx, rest8) <- pU2 rest7
  (ifaceCount, rest9) <- pU2 rest8
  (_, rest10) <- pBytes (ifaceCount * 2) rest9
  (fieldCount, rest11) <- pU2 rest10
  (fields, rest12) <- parseFields entries fieldCount rest11
  (methodCount, rest13) <- pU2 rest12
  (methods, rest14) <- parseMethods entries methodCount rest13
  (classAttrCount, rest15) <- pU2 rest14
  (classAttrs, rest16) <- parseAttrs entries classAttrCount rest15
  when (not (null rest16)) (Left "classfile parser: trailing class bytes")
  when (not (null classAttrs)) (Left "classfile parser: unexpected class attributes")
  thisName <- classNameAt entries thisIdx
  superName <- classNameAt entries superIdx
  Right ClassFile
    { clsMinor = minor
    , clsMajor = major
    , clsCP = entries
    , clsPads = pads
    , clsCount = count
    , clsFlags = flags
    , clsThis = thisName
    , clsSuper = superName
    , clsFields = fields
    , clsMethods = methods
    }

-- ------------------------------------------------------------ assertions

assert :: String -> Bool -> IO ()
assert label cond = unless cond (ioError (userError ("check failed: " ++ label)))

parseOrDie :: BS.ByteString -> IO ClassFile
parseOrDie bytes = case parseClassFile bytes of
  Left why -> ioError (userError ("binary parse refused: " ++ why))
  Right cls -> pure cls

findMethod :: ClassFile -> String -> IO MethodRow
findMethod cls name = case [m | m <- clsMethods cls, methodName m == name] of
  [m] -> pure m
  _ -> ioError (userError ("method missing or duplicated: " ++ name))

checkStructure :: ClassFile -> IO ()
checkStructure cls = do
  assert "magic minor is 0" (clsMinor cls == 0)
  assert "major is Java 25 (69)" (clsMajor cls == 69)
  assert "pool is nontrivial" (clsCount cls > 30)
  let entries = clsCP cls
      pads = clsPads cls
      longs = [idx | (idx, CP_Long _) <- entries]
  assert "a Long entry exists (ldc2_w constants)" (not (null longs))
  forM_ longs $ \idx -> do
    assert "Long padding index is skipped" (idx + 1 `elem` pads)
    assert "padding index carries no entry" (lookup (idx + 1) entries == Nothing)
  assert "valid plus padding slots cover the pool"
    (length entries + length pads == clsCount cls - 1)
  assert "class flags are PUBLIC|FINAL|SUPER" (clsFlags cls == 0x0031)
  assert "this class" (clsThis cls == className)
  assert "superclass is ghcjvm/rts/Code" (clsSuper cls == "ghcjvm/rts/Code")
  let fieldShapes =
        [(fieldFlags f, fieldName f, fieldDesc f) | f <- clsFields cls]
  assert "four module tables" (fieldShapes ==
    [ (0x0012, "infos", "[Lghcjvm/rts/Info;")
    , (0x0012, "imports", "[Lghcjvm/rts/Info;")
    , (0x0012, "statics", "[Ljava/lang/Object;")
    , (0x0012, "cons", "[Lghcjvm/rts/Info;")
    ])
  assert "five methods" (length (clsMethods cls) == 5)
  initM <- findMethod cls "<init>"
  infoM <- findMethod cls "info"
  runM <- findMethod cls "run"
  b0 <- findMethod cls "b0"
  b1 <- findMethod cls "b1"
  assert "ctor descriptor" (methodDesc initM == "([Lghcjvm/rts/Info;[Ljava/lang/Object;[Lghcjvm/rts/Info;)V")
  assert "ctor flags" (methodFlags initM == 0x0001)
  assert "info descriptor" (methodDesc infoM == "(I)Lghcjvm/rts/Info;")
  assert "info flags" (methodFlags infoM == 0x0011)
  assert "run descriptor" (methodDesc runM == "(ILghcjvm/rts/Fiber;)I")
  assert "run flags" (methodFlags runM == 0x0011)
  assert "b0 descriptor" (methodDesc b0 == "(Lghcjvm/rts/Fiber;)I")
  assert "b0 flags" (methodFlags b0 == 0x0012)
  assert "b1 descriptor" (methodDesc b1 == "(Lghcjvm/rts/Fiber;)I")
  assert "b1 flags" (methodFlags b1 == 0x0012)
  let codeOf = methodCode
  assert "ctor max_locals" (codeMaxLocals (codeOf initM) == 4)
  assert "info max_locals" (codeMaxLocals (codeOf infoM) == 2)
  assert "run max_locals" (codeMaxLocals (codeOf runM) == 3)
  assert "b0 max_locals" (codeMaxLocals (codeOf b0) == 4)
  assert "b1 max_locals" (codeMaxLocals (codeOf b1) == 4)
  forM_ [initM, infoM, runM, b0, b1] $ \m ->
    assert ("nonempty code in " ++ methodName m) (not (null (codeBytes (codeOf m))))
  forM_ [initM, infoM, runM, b0, b1] $ \m ->
    assert ("positive max_stack in " ++ methodName m) (codeMaxStack (codeOf m) > 0)
  assert "ctor returns" (lastIs (codeBytes (codeOf initM)) 0xb1)
  assert "info areturns" (lastIs (codeBytes (codeOf infoM)) 0xb0)
  let infoCode = codeBytes (codeOf infoM)
  assert "info is the 7-byte direct read" (length infoCode == 7)
  assert "info opens aload_0; getfield" (take 2 infoCode == [0x2a, 0xb4])
  assert "info reads slot 1" (take 1 (drop 4 infoCode) == [0x1b])
  assert "info aaloads" (take 1 (drop 5 infoCode) == [0x32])
  assert "b0 carries ladd" (0x61 `elem` codeBytes (codeOf b0))
  assert "b0 carries lmul" (0x69 `elem` codeBytes (codeOf b0))
  assert "b0 carries lsub" (0x65 `elem` codeBytes (codeOf b0))
  assert "b0 carries lastore for the bank write" (0x50 `elem` codeBytes (codeOf b0))
  assert "b0 ireturns" (lastIs (codeBytes (codeOf b0)) 0xac)
  assert "run carries tableswitch" (0xaa `elem` codeBytes (codeOf runM))
  assert "run opens iload_1" (take 1 (codeBytes (codeOf runM)) == [0x1b])
  assert "ctor carries anewarray" (0xbd `elem` codeBytes (codeOf initM))
  assert "run has StackMapTable" (codeSMT (codeOf runM) /= Nothing)
  assert "branching b1 has StackMapTable" (codeSMT (codeOf b1) /= Nothing)
  assert "straight-line b0 has no StackMapTable" (codeSMT (codeOf b0) == Nothing)
  assert "ctor has no StackMapTable" (codeSMT (codeOf initM) == Nothing)
  assert "info has no StackMapTable" (codeSMT (codeOf infoM) == Nothing)
  case codeSMT (codeOf runM) of
    Just smt -> checkRunFrames (clsCP cls) smt
    Nothing -> ioError (userError "run StackMapTable vanished")
  case codeSMT (codeOf b1) of
    Just smt -> do
      _ <- checkFramesDecode (clsCP cls) smt
      pure ()
    Nothing -> ioError (userError "b1 StackMapTable vanished")

-- | Decode one verification type to its display shape, resolving
-- object classes through the pool: array descriptors keep their
-- spelling, classes resolve to internal binary names, and
-- uninitialized values keep their code offset.
frameTypeFull :: [(Int, CPEnt)] -> [Word8] -> Either String (String, [Word8])
frameTypeFull entries input = do
  (tag, rest) <- pU1 input
  case tag of
    0 -> Right ("Top", rest)
    1 -> Right ("Int", rest)
    2 -> Right ("Float", rest)
    3 -> Right ("Double", rest)
    4 -> Right ("Long", rest)
    5 -> Right ("Null", rest)
    6 -> Right ("UninitThis", rest)
    7 -> do
      (idx, rest1) <- pU2 rest
      name <- classNameAt entries idx
      Right ("Object:" ++ name, rest1)
    8 -> do
      (off, rest1) <- pU2 rest
      Right ("Uninit:" ++ show off, rest1)
    _ -> Left ("frames: bad verification type tag: " ++ show tag)

-- | Decode every frame: strictly increasing offsets from the
-- @-1$-based delta chain, with full local and stack type lists. The
-- writer emits @full_frame@ entries plus @same_frame@ compressions
-- (identical locals, empty stack), so the decoder threads the previous
-- frame's locals: a @same_frame@ resolves to those locals with an empty
-- stack. Other compressed tags keep their historical shapes (they never
-- appear in writer output).
decodeFrames :: [(Int, CPEnt)] -> [Word8] -> Either String [(Int, [String], [String])]
decodeFrames entries input = do
  (count, rest) <- pU2 input
  go (-1) [] count rest []
  where
    go :: Int -> [String] -> Int -> [Word8] -> [(Int, [String], [String])]
      -> Either String [(Int, [String], [String])]
    go _ _ 0 rest acc = do
      when (not (null rest)) (Left "frames: trailing StackMapTable bytes")
      Right (reverse acc)
    go prev prevLocals n rest acc = do
      (tag, rest1) <- pU1 rest
      if tag <= 63
        then go (off tag 0) prevLocals (n - 1) rest1 ((off tag 0, prevLocals, []) : acc)
        else if tag <= 127
          then do
            (typ, rest2) <- frameTypeFull entries rest1
            go (off tag 64) prevLocals (n - 1) rest2 ((off tag 64, prevLocals, [typ]) : acc)
          else case tag of
            247 -> do
              (delta, rest2) <- pU2 rest1
              (typ, rest3) <- frameTypeFull entries rest2
              go (prevDelta delta) prevLocals (n - 1) rest3 ((prevDelta delta, prevLocals, [typ]) : acc)
            _ | tag >= 248 && tag <= 250 -> do
              (delta, rest2) <- pU2 rest1
              go (prevDelta delta) [] (n - 1) rest2 ((prevDelta delta, [], []) : acc)
            251 -> do
              (delta, rest2) <- pU2 rest1
              go (prevDelta delta) [] (n - 1) rest2 ((prevDelta delta, [], []) : acc)
            _ | tag >= 252 && tag <= 254 -> do
              (delta, rest2) <- pU2 rest1
              (typs, rest3) <- readTypes (tag - 251) rest2
              go (prevDelta delta) [] (n - 1) rest3 ((prevDelta delta, typs, []) : acc)
            255 -> do
              (delta, rest2) <- pU2 rest1
              (nLoc, rest3) <- pU2 rest2
              (locs, rest4) <- readTypes nLoc rest3
              (nStack, rest5) <- pU2 rest4
              (stack, rest6) <- readTypes nStack rest5
              go (prevDelta delta) locs (n - 1) rest6 ((prevDelta delta, locs, stack) : acc)
            _ -> Left ("frames: bad frame tag: " ++ show tag)
      where
        prevDelta delta = prev + delta + 1
        off tag base = prev + (tag - base) + 1
    readTypes :: Int -> [Word8] -> Either String ([String], [Word8])
    readTypes 0 rest = Right ([], rest)
    readTypes k rest = do
      (typ, rest1) <- frameTypeFull entries rest
      (typs, rest2) <- readTypes (k - 1) rest1
      Right (typ : typs, rest2)

checkFramesDecode :: [(Int, CPEnt)] -> [Word8] -> IO [(Int, [String], [String])]
checkFramesDecode entries smt = case decodeFrames entries smt of
  Left why -> ioError (userError ("frame decode refused: " ++ why))
  Right frames -> do
    assert "branch frames exist" (not (null frames))
    let offs = [off | (off, _, _) <- frames]
    assert "frame offsets strictly increase" (strictlyIncreasing offs)
    pure frames
  where
    strictlyIncreasing :: [Int] -> Bool
    strictlyIncreasing [] = True
    strictlyIncreasing [_] = True
    strictlyIncreasing (a : b : rest) = a < b && strictlyIncreasing (b : rest)

-- | The @run@ arms share one shape: @full_frame@ over exactly
-- @[this, int, Fiber]@ with an empty stack.
checkRunFrames :: [(Int, CPEnt)] -> [Word8] -> IO ()
checkRunFrames entries smt = case decodeFrames entries smt of
  Left why -> ioError (userError ("run frame decode refused: " ++ why))
  Right frames -> do
    assert "run frames exist" (not (null frames))
    forM_ frames $ \(_, locs, stack) -> do
      assert "run frame carries 3 locals" (length locs == 3)
      assert "run frame carries an empty stack" (null stack)

-- ------------------------------------------------------------ negative controls

expectLeft :: String -> Either String a -> IO ()
expectLeft label result = case result of
  Left _ -> pure ()
  Right _ -> ioError (userError ("negative control passed unexpectedly: " ++ label))

mkMethod :: String -> String -> Int -> [FinishedOp] -> FinishedMethod
mkMethod owner name maxLocals code =
  FinishedMethod
    { fmBinding = vIdent
    , fmOwner = owner
    , fmName = name
    , fmDescriptor = "(Lghcjvm/rts/Fiber;)I"
    , fmDocHash = docHash
    , fmSrcHash = srcHash
    , fmMaxLocals = maxLocals
    , fmInfos = [MethodInfo 0 Function name 0 0 0 0 0 False]
    , fmCode = code
    }

-- | A probe class name for single-method emissions that never reach
-- the JVM: descriptor and dataflow pins only need writer refusal or
-- acceptance plus StackMapTable bytes.
probeClass :: String
probeClass = "hs/main/Probe"

probeMethod :: String -> Int -> [FinishedOp] -> FinishedMethod
probeMethod = mkMethod probeClass

expectRight :: String -> Either String a -> IO a
expectRight label result = case result of
  Right val -> pure val
  Left why -> ioError (userError ("positive probe refused unexpectedly: " ++ label ++ ": " ++ why))

checkNegatives :: IO ()
checkNegatives = do
  let good = mkMethod className "b0" 4 [FLoadRef 1, FIReturn]
  expectLeft "unresolved branch label"
    (writeCodeClass className [good { fmCode = [FGoto "missing", FIReturn] }])
  expectLeft "duplicate label"
    (writeCodeClass className [good { fmCode = [FLabel "x", FLabel "x", FIReturn] }])
  expectLeft "invalid descriptor"
    (writeCodeClass className [good { fmDescriptor = "(I)V", fmCode = [FReturn] }])
  expectLeft "invalid owner name"
    (writeCodeClass "bad.name" [good { fmOwner = "bad.name" }])
  expectLeft "store slot below receiver/fiber"
    (writeCodeClass className [good { fmCode = [FStoreWord 1, FReturn] }])
  expectLeft "load slot out of bounds"
    (writeCodeClass className [good { fmCode = [FLoadRef 99, FAReturn] }])
  expectLeft "empty method list"
    (writeCodeClass className [])
  expectLeft "method without infos"
    (writeCodeClass className [good { fmInfos = [] }])
  expectLeft "FinishedMethod with 2 MethodInfos"
    (writeCodeClass className
      [good { fmInfos =
        [ MethodInfo 0 Function "b0" 0 0 0 0 0 False
        , MethodInfo 1 Function "b1" 0 0 0 0 0 False ] }])
  expectLeft "duplicate dispatch label"
    (writeCodeClass className [good, good { fmName = "b1" }])
  expectLeft "ldc_int outside signed 32-bit range"
    (writeCodeClass className
      [good { fmCode = [FLdcInt 2147483648, FPop, FReturn] }])
  expectLeft "ldc_long outside signed 64-bit range"
    (writeCodeClass className [good { fmCode = [FLdcLong 9223372036854775808, FPop, FReturn] }])
  expectLeft "thunk with nonzero formal arity"
    (writeCodeClass className
      [good { fmInfos = [MethodInfo 0 Thunk "b0" 1 0 0 0 0 False] }])
  expectLeft "zero-incoming thunk with non-zero saved geometry"
    (writeCodeClass className
      [good { fmInfos = [MethodInfo 0 Thunk "b0" 0 0 0 1 0 False] }])
  expectLeft "zero-incoming thunk with capture geometry"
    (writeCodeClass className
      [good { fmInfos = [MethodInfo 0 Thunk "b0" 0 0 0 0 0 True] }])
  expectLeft "captured thunk arity mismatch"
    (writeCodeClass className
      [good { fmInfos = [MethodInfo 0 Thunk "b0" 2 1 0 1 0 True] }])
  expectLeft "captured thunk saved mismatch"
    (writeCodeClass className
      [good { fmInfos = [MethodInfo 0 Thunk "b0" 1 1 0 0 0 True] }])
  expectLeft "captured thunk width mismatch"
    (writeCodeClass className
      [good { fmInfos = [MethodInfo 0 Thunk "b0" 1 1 0 1 0 False] }])
  expectLeft "unreachable instruction after goto"
    (writeCodeClass className
      [good { fmCode = [FLabel "e", FLdcInt 1, FGoto "x", FLdcInt 2, FLabel "x", FIReturn] }])
  expectLeft "unreached label"
    (writeCodeClass className
      [good { fmCode = [FLabel "e", FGoto "x", FLabel "dead", FGoto "x", FLabel "x", FIReturn] }])
  expectLeft "malformed field descriptor"
    (writeCodeClass className
      [good { fmCode = [FLoadRef 1, FGetField "ghcjvm/rts/Fiber" "w" "X", FAReturn] }])
  expectLeft "malformed method descriptor"
    (writeCodeClass className
      [good { fmCode = [FInvokeStatic "h" "m" "(I", FReturn] }])
  expectLeft "array descriptor arity is exact"
    (writeCodeClass probeClass
      [probeMethod "b0" 2
        [ FLoadRef 1, FCheckCast "[J"
        , FInvokeStatic "hs/main/Helper" "combine" "([JI)V", FReturn ]])
  expectLeft "wide array descriptor arity is exact"
    (writeCodeClass probeClass
      [probeMethod "b0" 2
        [ FLoadRef 1, FCheckCast "[[J"
        , FInvokeStatic "hs/main/Helper" "combine" "([[JJ)I", FReturn ]])
  expectLeft "static <init>"
    (writeCodeClass probeClass
      [probeMethod "b0" 2
        [FInvokeStatic "java/lang/Object" "<init>" "()V", FReturn]])
  expectLeft "<init> on an initialized receiver"
    (writeCodeClass probeClass
      [probeMethod "b0" 2
        [ FLoadRef 1
        , FInvokeSpecial "java/lang/Object" "<init>" "()V", FReturn ]])
  expectLeft "aload from non-reference local slot"
    (writeCodeClass probeClass
      [probeMethod "b0" 3
        [FLdcInt 5, FStoreInt 2, FLoadRef 2, FPop, FReturn]])

-- | Emit one probe method and parse the class back.
emitProbe :: FinishedMethod -> IO ClassFile
emitProbe m = case writeCodeClass probeClass [m] of
  Left why -> ioError (userError ("probe emission refused: " ++ why))
  Right bytes -> parseOrDie bytes

-- | Decoded frames of one method, refusing a missing StackMapTable.
framesOf :: ClassFile -> String -> IO [(Int, [String], [String])]
framesOf cls name = do
  m <- findMethod cls name
  case codeSMT (methodCode m) of
    Just smt -> checkFramesDecode (clsCP cls) smt
    Nothing -> ioError (userError ("expected StackMapTable in " ++ name))

-- | One exact frame must appear: the given locals and stack shapes.
assertFrame :: String -> [(Int, [String], [String])] -> [String] -> [String] -> IO ()
assertFrame label frames wantLocs wantStack =
  assert ("frame " ++ label)
    (any (\(_, locs, stack) -> locs == wantLocs && stack == wantStack) frames)

-- | Strict descriptor parsing pins: array arguments count exactly,
-- and the exact reference return type reaches the frame.
checkDescriptors :: IO ()
checkDescriptors = do
  _ <- expectRight "array descriptor arity"
    (writeCodeClass probeClass
      [probeMethod "b0" 2
        [ FLoadRef 1, FCheckCast "[J", FLdcInt 3
        , FInvokeStatic "hs/main/Helper" "combine" "([JI)V", FReturn ]])
  _ <- expectRight "object array descriptor arity"
    (writeCodeClass probeClass
      [probeMethod "b0" 2
        [ FLoadRef 1, FCheckCast "[Lghcjvm/rts/Info;", FLdcInt 3
        , FInvokeStatic "hs/main/Helper" "consume" "([Lghcjvm/rts/Info;I)V"
        , FReturn ]])
  _ <- expectRight "nested array descriptor arity"
    (writeCodeClass probeClass
      [probeMethod "b0" 2
        [ FLoadRef 1, FCheckCast "[[J", FLdcLong 5
        , FInvokeStatic "hs/main/Helper" "combine" "([[JJ)I"
        , FPop, FLdcInt 2, FIReturn ]])
  cls <- emitProbe
    (probeMethod "b0" 2
      [ FInvokeStatic "hs/main/Helper" "fetch" "()Lghcjvm/rts/Info;"
      , FLabel "got", FPop, FLdcInt 2, FIReturn ])
  frames <- framesOf cls "b0"
  assertFrame "exact reference return type"
    frames
    ["Object:hs/main/Probe", "Object:ghcjvm/rts/Fiber"]
    ["Object:ghcjvm/rts/Info"]

-- | @setLocal@ pins: storing into the second half of a wide local
-- clobbers the start slot; higher-local preservation across a label
-- is pinned by the rich class below.
checkLocals :: IO ()
checkLocals = do
  cls <- emitProbe
    (probeMethod "b0" 6
      [ FLdcLong 9, FStoreWord 4
      , FLdcInt 7, FStoreInt 5
      , FLabel "split", FLdcInt 2, FIReturn ])
  frames <- framesOf cls "b0"
  assertFrame "split wide clobbers the start slot"
    frames
    ["Object:hs/main/Probe", "Object:ghcjvm/rts/Fiber", "Top", "Top", "Top", "Int"]
    []

-- | The bounded guest-array allocations replay @ldc count@ followed
-- by @newarray@/@anewarray@: they pop nothing, so they are legal on
-- an empty stack and push the exact array type.
checkNewArrays :: IO ()
checkNewArrays = do
  cls <- emitProbe
    (probeMethod "b0" 3
      [ FNewWordArray 4
      , FLabel "w", FPop, FNewRefArray 2
      , FLabel "r", FPop, FNewByteArray 3
      , FLabel "by", FPop, FLdcInt 2, FIReturn ])
  frames <- framesOf cls "b0"
  let thisFiberTop =
        ["Object:hs/main/Probe", "Object:ghcjvm/rts/Fiber", "Top"]
  assertFrame "word array type" frames thisFiberTop ["Object:[J"]
  assertFrame "ref array type" frames thisFiberTop ["Object:[Ljava/lang/Object;"]
  assertFrame "byte array type" frames thisFiberTop ["Object:[B"]

-- | A worker may end with a backward goto: reachability follows the
-- edge and the terminal check accepts it. The offset-0 frame the
-- verifier requires is pinned by the rich loop below.
checkControlFlow :: IO ()
checkControlFlow = do
  _ <- expectRight "terminal goto"
    (writeCodeClass probeClass
      [probeMethod "b0" 2 [FLabel "top", FLoadRef 1, FPop, FGoto "top"]])
  cls <- emitProbe
    (probeMethod "b0" 3
      [ FLdcInt 1, FIfNe "con"
      , FLoadRef 1, FCheckCast "ghcjvm/rts/Thunk", FStoreRef 2, FGoto "j"
      , FLabel "con", FLoadRef 1, FCheckCast "ghcjvm/rts/Con", FStoreRef 2
      , FLabel "j", FLoadRef 2, FPop, FLdcInt 2, FIReturn ])
  frames <- framesOf cls "b0"
  assertFrame "Thunk and Con join at java/lang/Object"
    frames
    ["Object:hs/main/Probe", "Object:ghcjvm/rts/Fiber", "Object:java/lang/Object"]
    []

-- | Long-shift opcode triad (INV-QUAL-007): the writer mapped
-- @FLShl@/@FLShr@/@FLUShr@ to @0x71@/@0x73@/@0x75@
-- (@lrem@/@drem@/@lneg@), silently miscompiling every long shift.
-- Regression: the three shifts assemble to exactly @0x79@/@0x7B@/@0x7D
-- (fails on the old mapping). Positive: a shift probe flows through
-- emission end to end with each shift present exactly once. Negative:
-- the three wrong bytes are absent from the probe and the neighboring
-- long arithmetic (@ladd@/@lsub@/@lmul@) keeps its established encodings.
checkLongShifts :: IO ()
checkLongShifts = do
  cls <- emitProbe
    (probeMethod "b0" 4
      [ FLdcLong 8, FLdcInt 2, FLShl, FStoreWord 2
      , FLoadWord 2, FLdcInt 1, FLShr, FStoreWord 2
      , FLoadWord 2, FLdcInt 1, FLUShr, FStoreWord 2
      , FLoadWord 2, FLdcLong 1, FLAdd, FLdcLong 2, FLSub, FLdcLong 3, FLMul
      , FStoreWord 2, FLdcInt 2, FIReturn ])
  m <- findMethod cls "b0"
  let bytes = codeBytes (methodCode m)
      count b = length (filter (== b) bytes)
  assert "lshl assembles to 0x79" (count 0x79 == 1)
  assert "lshr assembles to 0x7b" (count 0x7b == 1)
  assert "lushr assembles to 0x7d" (count 0x7d == 1)
  assert "no lrem byte from shifts" (count 0x71 == 0)
  assert "no drem byte from shifts" (count 0x73 == 0)
  assert "no lneg byte from shifts" (count 0x75 == 0)
  assert "neighbor ladd intact" (count 0x61 == 1)
  assert "neighbor lsub intact" (count 0x65 == 1)
  assert "neighbor lmul intact" (count 0x69 == 1)

-- | Fallthrough-@goto@ elision: a @goto@ whose target is the
-- immediately following label is exactly fallthrough, so the writer
-- drops its 3 bytes. The probe below must emit the 4-byte
-- @iconst_1, pop, iconst_2, ireturn@ stream with no @0xa7@ byte, stay
-- byte-identical across runs, and keep the single @mid@ frame over
-- @[Probe, Fiber]@ with an empty stack. A surviving @goto@ (one that
-- jumps over code) is pinned byte-exact by 'checkSameFrame' instead.
checkGotoElision :: IO ()
checkGotoElision = do
  let method = probeMethod "b0" 2
        [ FLabel "e", FLdcInt 1, FPop, FGoto "mid"
        , FLabel "mid", FLdcInt 2, FIReturn ]
  first <- case writeCodeClass probeClass [method] of
    Left why -> ioError (userError ("elision probe refused: " ++ why))
    Right bytes -> pure bytes
  second <- case writeCodeClass probeClass [method] of
    Left why -> ioError (userError ("elision probe refused: " ++ why))
    Right bytes -> pure bytes
  assert "elided emission is byte-identical" (first == second)
  cls <- parseOrDie first
  worker <- findMethod cls "b0"
  assert "fallthrough goto vanishes from the code stream"
    (codeBytes (methodCode worker) == [0x04, 0x57, 0x05, 0xac])
  frames <- framesOf cls "b0"
  assert "elided join keeps its single frame" (length frames == 1)
  assertFrame "elided join locals"
    frames
    ["Object:hs/main/Probe", "Object:ghcjvm/rts/Fiber"]
    []

-- | @same_frame@ compression: a frame repeating the previous frame's
-- locals with an empty stack and a @0..63@ delta travels as one byte.
-- The probe carries two such frames (@j@ full, @end@ compressed over
-- the identical @[Probe, Fiber]@ locals): the 13-byte code stream is
-- pinned exact (proving the surviving @goto "end"@ still jumps over
-- @j@), the table is exactly 16 bytes (@u2@ count, one 13-byte
-- @full_frame@, one @same_frame@ byte), and both frames decode to the
-- full local shapes. An all-@full_frame@ regression would emit 28
-- bytes; a dropped frame would decode to one entry.
checkSameFrame :: IO ()
checkSameFrame = do
  let method = probeMethod "b0" 2
        [ FLabel "e", FLdcInt 0, FIfEq "j"
        , FLdcInt 1, FPop, FGoto "end"
        , FLabel "j", FLdcInt 2, FPop
        , FLabel "end", FLdcInt 2, FIReturn ]
  cls <- emitProbe method
  worker <- findMethod cls "b0"
  assert "branching code stream is exact"
    (codeBytes (methodCode worker) ==
      [0x03, 0x99, 0x00, 0x08, 0x04, 0x57, 0xa7, 0x00, 0x05
      , 0x05, 0x57, 0x05, 0xac])
  smt <- case codeSMT (methodCode worker) of
    Just bytes -> pure bytes
    Nothing -> ioError (userError "same_frame probe lost its StackMapTable")
  assert "repeated locals compress to one same_frame byte" (length smt == 16)
  frames <- checkFramesDecode (clsCP cls) smt
  assert "compressed table keeps both frames" (length frames == 2)
  assertFrame "compressed join locals"
    frames
    ["Object:hs/main/Probe", "Object:ghcjvm/rts/Fiber"]
    []

-- | @same_frame@ boundary: the writer compresses an identical-locals,
-- empty-stack frame only when @0 <= offset_delta <= 63@. At exactly
-- @offset_delta == 63@ the second entry travels as one @same_frame@
-- byte (tag @63@, 16-byte table with the leading @full_frame@); at
-- @offset_delta == 64@ it falls back to a second @full_frame@ (tag
-- @255@, 28-byte table). Both probes pad the @j@-to-@end@ gap with
-- balanced @ldc/pop@ pairs (2 bytes each, plus one 3-byte
-- @bipush/pop@ for the odd case) so the stacks stay empty and only
-- the delta decides the encoding. Decoded offsets pin the exact
-- deltas.
checkSameFrameBoundary :: IO ()
checkSameFrameBoundary = do
  let pad31 = concat (replicate 31 [FLdcInt 1, FPop])
      padOdd = concat (replicate 30 [FLdcInt 1, FPop]) ++ [FLdcInt 100, FPop]
      mk pad = probeMethod "b0" 2
        ([FLabel "e", FLdcInt 0, FIfEq "j"
         , FLdcInt 1, FPop, FGoto "end"
         , FLabel "j"] ++ pad ++ [FLdcInt 2, FPop
         , FLabel "end", FLdcInt 2, FIReturn])
  cls63 <- emitProbe (mk pad31)
  worker63 <- findMethod cls63 "b0"
  smt63 <- case codeSMT (methodCode worker63) of
    Just bytes -> pure bytes
    Nothing -> ioError (userError "boundary-63 probe lost its StackMapTable")
  assert "delta-63 table is full plus one same_frame byte" (length smt63 == 16)
  assert "delta-63 second entry is same_frame tag 63" (atMay smt63 15 == Just 63)
  frames63 <- checkFramesDecode (clsCP cls63) smt63
  assert "boundary-63 keeps both frames" (length frames63 == 2)
  case frames63 of
    [(off1, _, _), (off2, _, _)] ->
      assert "boundary-63 delta is exactly 63" (off2 - off1 - 1 == 63)
    _ -> ioError (userError "boundary-63 frame shape changed")
  cls64 <- emitProbe (mk padOdd)
  worker64 <- findMethod cls64 "b0"
  smt64 <- case codeSMT (methodCode worker64) of
    Just bytes -> pure bytes
    Nothing -> ioError (userError "boundary-64 probe lost its StackMapTable")
  assert "delta-64 table is two full_frames" (length smt64 == 28)
  assert "delta-64 second entry is full_frame tag 255" (atMay smt64 15 == Just 255)
  assert "delta-64 second entry delta is 64" (take 2 (drop 16 smt64) == [0, 64])
  frames64 <- checkFramesDecode (clsCP cls64) smt64
  assert "boundary-64 keeps both frames" (length frames64 == 2)
  case frames64 of
    [(off1, _, _), (off2, _, _)] ->
      assert "boundary-64 delta is exactly 64" (off2 - off1 - 1 == 64)
    _ -> ioError (userError "boundary-64 frame shape changed")

-- | Fallthrough-@goto@ elision with an uninitialized object: the writer
-- drops a @goto@ whose target is the immediately following label even
-- when an @ITEM_Uninitialized@ value is live. One probe carries the
-- uninitialized object on the stack (@new@ then fallthrough @goto@,
-- joined by a @pop@); the other carries it in a local (@new@,
-- @astore@, fallthrough @goto@). Both must emit with no @0xa7@ byte,
-- stay byte-identical across runs, and keep a frame mentioning
-- @Uninit:@ (stack for the first, locals for the second).
checkUninitGotoElision :: IO ()
checkUninitGotoElision = do
  let stackMethod = probeMethod "b0" 2
        [ FLabel "e", FNew "java/lang/Object", FGoto "mid"
        , FLabel "mid", FPop, FLdcInt 2, FIReturn ]
  firstStack <- case writeCodeClass probeClass [stackMethod] of
    Left why -> ioError (userError ("uninit-stack elision probe refused: " ++ why))
    Right bytes -> pure bytes
  secondStack <- case writeCodeClass probeClass [stackMethod] of
    Left why -> ioError (userError ("uninit-stack elision probe refused: " ++ why))
    Right bytes -> pure bytes
  assert "uninit-stack elision is byte-identical" (firstStack == secondStack)
  clsStack <- parseOrDie firstStack
  workerStack <- findMethod clsStack "b0"
  assert "fallthrough goto with uninit on stack vanishes"
    (0xa7 `notElem` codeBytes (methodCode workerStack))
  framesStack <- framesOf clsStack "b0"
  let hasUninitStack (_, _, stack) = any (\s -> take 7 s == "Uninit:") stack
  assert "uninit stack frame survives elision"
    (any hasUninitStack framesStack)
  let localMethod = probeMethod "b0" 3
        [ FLabel "e", FNew "java/lang/Object", FStoreRef 2, FGoto "mid"
        , FLabel "mid", FLdcInt 2, FIReturn ]
  firstLocal <- case writeCodeClass probeClass [localMethod] of
    Left why -> ioError (userError ("uninit-local elision probe refused: " ++ why))
    Right bytes -> pure bytes
  secondLocal <- case writeCodeClass probeClass [localMethod] of
    Left why -> ioError (userError ("uninit-local elision probe refused: " ++ why))
    Right bytes -> pure bytes
  assert "uninit-local elision is byte-identical" (firstLocal == secondLocal)
  clsLocal <- parseOrDie firstLocal
  workerLocal <- findMethod clsLocal "b0"
  assert "fallthrough goto with uninit in locals vanishes"
    (0xa7 `notElem` codeBytes (methodCode workerLocal))
  framesLocal <- framesOf clsLocal "b0"
  let hasUninitLocal (locs, _) = any (\s -> take 7 s == "Uninit:") locs
  assert "uninit local frame survives elision"
    (any (\( _, locs, stack) -> hasUninitLocal (locs, stack)) framesLocal)

-- | Scaling probe: a 2,000-op straight-line method (1,000
-- @[ldc_int 1, pop]@ pairs closed by @ldc_int 2, ireturn@) must emit
-- swiftly. The reachability and dataflow passes run on @IntMap@ /
-- @IntSet@ worklists, so this completes in well under a second; the
-- 60-second CPU bound here only trips if a quadratic scan regresses.
checkScaling :: IO ()
checkScaling = do
  let ops = concat (replicate 1000 [FLdcInt 1, FPop]) ++ [FLdcInt 2, FIReturn]
  start <- getCPUTime
  _ <- expectRight "2000-op scaling method"
    (writeCodeClass probeClass [probeMethod "bscale" 2 ops])
  end <- getCPUTime
  assert "2000-op scaling completes swiftly" (end - start < 60 * 1000000000000)

-- ------------------------------------------------------------ rich class

-- | Second emission class for the JVM harness: the new-array,
-- @<init>@-across-a-label, higher-local-preservation and
-- offset-0-loop exercises plus a Modified UTF-8 info name.
richClass :: String
richClass = "hs/main/RichSample"

richNewObj :: FinishedMethod
richNewObj = (mkMethod richClass "b10" 7
  [ FLoadRef 1, FStoreRef 2
  , FNew "java/lang/Object"
  , FLabel "fresh"
  , FDup
  , FInvokeSpecial "java/lang/Object" "<init>" "()V"
  , FStoreRef 3
  , FNewWordArray 4, FStoreRef 4
  , FLdcLong 42, FStoreWord 5
  , FLabel "mid"
  , FLoadRef 2, FPop, FLoadRef 3, FPop, FLoadWord 5, FPop2
  , FLdcInt 2, FIReturn ])
  { fmInfos = [MethodInfo 10 Function "newobj\0\xE9\x20AC\x1D538" 0 0 0 0 0 False] }

richLoop :: FinishedMethod
richLoop = (mkMethod richClass "b11" 2
  [ FLabel "top", FLoadRef 1, FPop, FGoto "top" ])
  { fmInfos = [MethodInfo 11 Function "loop0" 0 0 0 0 0 False] }

richKeep :: FinishedMethod
richKeep = (mkMethod richClass "b12" 6
  [ FLdcLong 9, FStoreWord 4
  , FLabel "pre"
  , FLoadRef 1, FStoreRef 2
  , FLabel "post"
  , FLoadWord 4, FPop2, FLoadRef 2, FPop, FLdcInt 2, FIReturn ])
  { fmInfos = [MethodInfo 12 Function "keep" 0 0 0 0 0 False] }

-- | Reference-join probe: one branch stores a @[J@ word array into
-- slot 2, the other stores the @Fiber@ reference there; the join at
-- @j@ must widen slot 2 to @java/lang/Object@ (not @Top@), so the
-- following @aload_2@ verifies. The worker discards the reference
-- and returns @2@ so the @(Lghcjvm/rts/Fiber;)I@ shape holds.
richJoin :: FinishedMethod
richJoin = (mkMethod richClass "b13" 3
  [ FLdcInt 1, FIfNe "a"
  , FNewWordArray 1, FStoreRef 2, FGoto "j"
  , FLabel "a", FLoadRef 1, FStoreRef 2
  , FLabel "j", FLoadRef 2, FPop, FLdcInt 2, FIReturn ])
  { fmInfos = [MethodInfo 13 Function "join" 0 0 0 0 0 False] }

-- | Fallthrough-@goto@ worker: the @goto "mid"@ targets the
-- immediately following label, so the writer elides it and the shipped
-- bytes are the 4-byte straight-line stream. Verify-only through the
-- JVM harness (like the @b11@ loop): the harness verifies and loads
-- the whole class with @-Xverify:all@, and 'checkRich' pins the exact
-- elided bytes below.
richGoto :: FinishedMethod
richGoto = (mkMethod richClass "b14" 2
  [ FLabel "e", FLdcInt 1, FPop, FGoto "mid"
  , FLabel "mid", FLdcInt 2, FIReturn ])
  { fmInfos = [MethodInfo 14 Function "gotoNext" 0 0 0 0 0 False] }

richMethods :: [FinishedMethod]
richMethods = [richNewObj, richLoop, richKeep, richJoin, richGoto]

richBytes :: IO BS.ByteString
richBytes = case writeCodeClass richClass richMethods of
  Left why -> ioError (userError ("rich emission refused: " ++ why))
  Right bytes -> pure bytes

checkRich :: IO ()
checkRich = do
  first <- richBytes
  second <- richBytes
  assert "rich emission is byte-identical" (first == second)
  assert "rich class is nontrivial" (BS.length first > 500)
  cls <- parseOrDie first
  assert "eight rich methods (ctor, info, run, five workers)"
    (length (clsMethods cls) == 8)
  newObj <- findMethod cls "b10"
  loop <- findMethod cls "b11"
  keep <- findMethod cls "b12"
  joinM <- findMethod cls "b13"
  gotoM <- findMethod cls "b14"
  assert "b10 descriptor" (methodDesc newObj == "(Lghcjvm/rts/Fiber;)I")
  assert "b11 descriptor" (methodDesc loop == "(Lghcjvm/rts/Fiber;)I")
  assert "b12 descriptor" (methodDesc keep == "(Lghcjvm/rts/Fiber;)I")
  assert "b13 descriptor" (methodDesc joinM == "(Lghcjvm/rts/Fiber;)I")
  assert "b14 descriptor" (methodDesc gotoM == "(Lghcjvm/rts/Fiber;)I")
  assert "b10 max_locals" (codeMaxLocals (methodCode newObj) == 7)
  assert "b11 max_locals" (codeMaxLocals (methodCode loop) == 2)
  assert "b12 max_locals" (codeMaxLocals (methodCode keep) == 6)
  assert "b13 max_locals" (codeMaxLocals (methodCode joinM) == 3)
  assert "b14 max_locals" (codeMaxLocals (methodCode gotoM) == 2)
  assert "shipped b14 elides its fallthrough goto"
    (codeBytes (methodCode gotoM) == [0x04, 0x57, 0x05, 0xac])
  fGoto <- framesOf cls "b14"
  assert "shipped b14 keeps its single join frame" (length fGoto == 1)
  assertFrame "shipped b14 join locals"
    fGoto
    ["Object:hs/main/RichSample", "Object:ghcjvm/rts/Fiber"]
    []
  fNew <- framesOf cls "b10"
  let hasUninit (_, locs, stack) =
        any (\s -> take 7 s == "Uninit:") (locs ++ stack)
  assert "exactly one frame predates <init>"
    (length (filter hasUninit fNew) == 1)
  assertFrame "newobj mid locals"
    fNew
    [ "Object:hs/main/RichSample", "Object:ghcjvm/rts/Fiber"
    , "Object:ghcjvm/rts/Fiber", "Object:java/lang/Object"
    , "Object:[J", "Long"
    ]
    []
  fLoop <- framesOf cls "b11"
  assert "loop frame at offset 0" (0 `elem` [off | (off, _, _) <- fLoop])
  fKeep <- framesOf cls "b12"
  assertFrame "keep pre locals"
    fKeep
    ["Object:hs/main/RichSample", "Object:ghcjvm/rts/Fiber", "Top", "Top", "Long"]
    []
  assertFrame "keep post locals"
    fKeep
    ["Object:hs/main/RichSample", "Object:ghcjvm/rts/Fiber"
    , "Object:ghcjvm/rts/Fiber", "Top", "Long"]
    []
  fJoin <- framesOf cls "b13"
  assertFrame "join widens the array and Fiber stores to Object"
    fJoin
    ["Object:hs/main/RichSample", "Object:ghcjvm/rts/Fiber"
    , "Object:java/lang/Object"]
    []
  let raw = cpUtf8Raw (clsCP cls)
      want =
        map (fromIntegral . ord) "newobj"
          ++ [0xC0, 0x80, 0xC3, 0xA9, 0xE2, 0x82, 0xAC
             , 0xED, 0xA0, 0xB5, 0xED, 0xB4, 0xB8]
  assert "modified UTF-8 info name bytes" (want `elem` raw)

-- ------------------------------------------------------------ module class

-- | Full module emission sample: two @Function@ workers plus a
-- @Thunk@ worker, public renames for entries 0 and 1, a two-payload
-- body-literal pool, and one CAF slot registering the thunk at
-- @statics[0]@ under @Main.caf0@.
moduleClass :: String
moduleClass = "hs/main/ModuleSample"

mkModuleMethod :: String -> Int -> InfoKind -> String -> [FinishedOp] -> FinishedMethod
mkModuleMethod name idx kind infoName code =
  FinishedMethod
    { fmBinding = vIdent
    , fmOwner = moduleClass
    , fmName = name
    , fmDescriptor = "(Lghcjvm/rts/Fiber;)I"
    , fmDocHash = docHash
    , fmSrcHash = srcHash
    , fmMaxLocals = 2
    , fmInfos = [MethodInfo idx kind infoName 0 0 0 0 0 False]
    , fmCode = code
    }

modB0 :: FinishedMethod
modB0 = mkModuleMethod "b0" 0 Function "b0"
  [FLoadRef 1, FPop, FLdcInt 2, FIReturn]

modB1 :: FinishedMethod
modB1 = mkModuleMethod "b1" 1 Function "b1"
  [FLdcLong 7, FPop2, FLdcInt 2, FIReturn]

modB2 :: FinishedMethod
modB2 = mkModuleMethod "b2" 2 Thunk "caf0"
  [FLoadRef 1, FPop, FLdcInt 2, FIReturn]

modRet :: FinishedMethod
modRet = mkModuleMethod "b9" 9 ReturnPoint "ret"
  [FLdcInt 2, FIReturn]

moduleSpec :: ModuleCodeSpec
moduleSpec = ModuleCodeSpec
  { mcsClassName = moduleClass
  , mcsMethods = [modB0, modB1, modB2]
  , mcsPublicInfoNames = Map.fromList [(0, "Main.main"), (1, "Main.helper#1")]
  , mcsBodyLiterals = [(0, [0x48, 0x69, 0x00]), (1, [0xde, 0xad, 0xbe, 0xef])]
  , mcsCafs = [(0, "Main.caf0", 2)]
  }

moduleBytes :: IO BS.ByteString
moduleBytes = case writeModuleCodeClass moduleSpec of
  Left why -> ioError (userError ("module emission refused: " ++ why))
  Right bytes -> pure bytes

ntOf :: [(Int, CPEnt)] -> Int -> Either String (String, String)
ntOf entries idx = case lookup idx entries of
  Just (CP_NT nameIdx descIdx) -> do
    name <- cpUtf8At entries nameIdx
    desc <- cpUtf8At entries descIdx
    pure (name, desc)
  _ -> Left ("check failed: pool entry is not NameAndType: " ++ show idx)

methodRefsOf :: [(Int, CPEnt)] -> Either String [(String, String, String)]
methodRefsOf entries =
  mapM resolve [(clsIdx, ntIdx) | (_, CP_Method clsIdx ntIdx) <- entries]
  where
    resolve (clsIdx, ntIdx) = do
      cls <- classNameAt entries clsIdx
      (name, desc) <- ntOf entries ntIdx
      pure (cls, name, desc)

fieldRefsOf :: [(Int, CPEnt)] -> Either String [(String, String, String)]
fieldRefsOf entries =
  mapM resolve [(clsIdx, ntIdx) | (_, CP_Field clsIdx ntIdx) <- entries]
  where
    resolve (clsIdx, ntIdx) = do
      cls <- classNameAt entries clsIdx
      (name, desc) <- ntOf entries ntIdx
      pure (cls, name, desc)

checkModule :: IO ()
checkModule = do
  first <- moduleBytes
  second <- moduleBytes
  assert "module emission is byte-identical" (first == second)
  assert "module class is nontrivial" (BS.length first > 500)
  cls <- parseOrDie first
  assert "six module methods (ctor, info, run, three workers)"
    (length (clsMethods cls) == 6)
  let fieldShapes =
        [(fieldFlags f, fieldName f, fieldDesc f) | f <- clsFields cls]
  assert "five module tables with bodyLiterals" (fieldShapes ==
    [ (0x0012, "infos", "[Lghcjvm/rts/Info;")
    , (0x0012, "imports", "[Lghcjvm/rts/Info;")
    , (0x0012, "statics", "[Ljava/lang/Object;")
    , (0x0012, "cons", "[Lghcjvm/rts/Info;")
    , (0x0012, "bodyLiterals", "[Ljava/lang/Object;")
    ])
  initM <- findMethod cls "<init>"
  runM <- findMethod cls "run"
  assert "module ctor max_stack pins literal and caf accounting"
    (codeMaxStack (methodCode initM) == 13)
  assert "module ctor max_locals" (codeMaxLocals (methodCode initM) == 4)
  assert "module run carries tableswitch" (0xaa `elem` codeBytes (methodCode runM))
  let texts = [text | (_, CP_Utf8 text _) <- clsCP cls]
  forM_ ["Main.main", "Main.helper#1", "Main.caf0", "caf0", "bodyLiterals"] $ \want ->
    assert ("module pool carries " ++ want) (want `elem` texts)
  mrefs <- expectRight "method refs" (methodRefsOf (clsCP cls))
  assert "module calls Addr.staticBytes"
    (("ghcjvm/rts/Addr", "staticBytes", "([B)Lghcjvm/rts/Addr;") `elem` mrefs)
  assert "module calls Thunk.cafThunk"
    (("ghcjvm/rts/Thunk", "cafThunk", "(Lghcjvm/rts/Info;)Lghcjvm/rts/Thunk;") `elem` mrefs)
  assert "module calls CafRegistry.putIfAbsent"
    (("ghcjvm/rts/CafRegistry", "putIfAbsent",
      "(Ljava/lang/String;Ljava/lang/Object;)Ljava/lang/Object;") `elem` mrefs)
  frefs <- expectRight "field refs" (fieldRefsOf (clsCP cls))
  assert "module reads CafRegistry.RUNTIME"
    (("ghcjvm/rts/CafRegistry", "RUNTIME", "Lghcjvm/rts/CafRegistry;") `elem` frefs)
  assert "module stores bodyLiterals"
    ((moduleClass, "bodyLiterals", "[Ljava/lang/Object;") `elem` frefs)
  bare <- expectRight "empty module tables emit"
    (writeModuleCodeClass moduleSpec
      { mcsPublicInfoNames = Map.empty, mcsBodyLiterals = [], mcsCafs = [] })
  bareCls <- parseOrDie bare
  assert "bare module keeps four tables" (length (clsFields bareCls) == 4)
  checkModuleNegatives

checkModuleNegatives :: IO ()
checkModuleNegatives = do
  expectLeft "public name for an undeclared index"
    (writeModuleCodeClass moduleSpec
      { mcsPublicInfoNames = Map.fromList [(7, "Main.main")] })
  expectLeft "public name is empty"
    (writeModuleCodeClass moduleSpec
      { mcsPublicInfoNames = Map.fromList [(0, "")] })
  expectLeft "public name for a ReturnPoint index"
    (writeModuleCodeClass moduleSpec
      { mcsMethods = [modRet]
      , mcsPublicInfoNames = Map.fromList [(9, "Main.ret")]
      , mcsBodyLiterals = []
      , mcsCafs = []
      })
  expectLeft "body literal indices are not dense"
    (writeModuleCodeClass moduleSpec
      { mcsBodyLiterals = [(0, [0x01]), (2, [0x02])] })
  expectLeft "body literal payloads are duplicated"
    (writeModuleCodeClass moduleSpec
      { mcsBodyLiterals = [(0, [0x01]), (1, [0x01])] })
  expectLeft "caf info is not a Thunk"
    (writeModuleCodeClass moduleSpec { mcsCafs = [(0, "Main.caf0", 0)] })
  expectLeft "captured thunk caf registration"
    (writeModuleCodeClass moduleSpec
      { mcsMethods = [modB0, modB1, modB2
          { fmInfos = [MethodInfo 2 Thunk "caf0" 1 1 0 1 0 True] }] })
  expectLeft "caf info is undeclared"
    (writeModuleCodeClass moduleSpec { mcsCafs = [(0, "Main.caf0", 9)] })
  expectLeft "duplicate caf statics index"
    (writeModuleCodeClass moduleSpec
      { mcsCafs = [(0, "Main.caf0", 2), (0, "Main.caf1", 2)] })
  expectLeft "duplicate caf key"
    (writeModuleCodeClass moduleSpec
      { mcsCafs = [(0, "Main.caf0", 2), (1, "Main.caf0", 2)] })
  expectLeft "duplicate caf info index"
    (writeModuleCodeClass moduleSpec
      { mcsCafs = [(0, "Main.caf0", 2), (1, "Main.caf1", 2)] })
  expectLeft "negative caf statics index"
    (writeModuleCodeClass moduleSpec { mcsCafs = [(-1, "Main.caf0", 2)] })
  expectLeft "empty caf key"
    (writeModuleCodeClass moduleSpec { mcsCafs = [(0, "", 2)] })

-- ------------------------------------------------------------ jar writer

sampleJarEntries :: IO [(String, BS.ByteString)]
sampleJarEntries = do
  arith <- sampleBytes
  rich <- richBytes
  modul <- moduleBytes
  pure [ ("hs/main/ArithSample.class", arith)
       , ("hs/main/RichSample.class", rich)
       , ("hs/main/ModuleSample.class", modul)
       ]

sampleJar :: IO BS.ByteString
sampleJar = do
  entries <- sampleJarEntries
  case writeJar (Just "hs.main.ArithSample") entries of
    Left why -> ioError (userError ("jar emission refused: " ++ why))
    Right bytes -> pure bytes

checkCrc :: IO ()
checkCrc = do
  assert "crc32 of the empty string is zero" (crc32 BS.empty == 0x00000000)
  assert "crc32 IEEE check value"
    (crc32 (BS.pack (map (fromIntegral . ord) "123456789")) == 0xCBF43926)

-- | Little-endian readers for the ZIP structures.
pU2le :: [Word8] -> Either String (Int, [Word8])
pU2le (a : b : rest) =
  Right (fromIntegral a + fromIntegral b `shiftL` 8, rest)
pU2le _ = Left "jar parser: truncated"

pU4le :: [Word8] -> Either String (Integer, [Word8])
pU4le (a : b : c : d : rest) =
  Right (fromIntegral a + fromIntegral b `shiftL` 8
    + fromIntegral c `shiftL` 16 + fromIntegral d `shiftL` 24, rest)
pU4le _ = Left "jar parser: truncated"

needJar :: Bool -> String -> Either String ()
needJar True _ = Right ()
needJar False msg = Left ("jar parser: " ++ msg)

-- | One parsed STORED local header plus its payload.
data JarLocalRow = JarLocalRow
  { jarName :: [Word8]
  , jarCrc :: Integer
  , jarSize :: Integer
  , jarPayload :: [Word8]
  } deriving (Show)

-- | Parse every local header in order; the remainder starts at the
-- central directory.
parseJarLocals :: [Word8] -> Either String ([JarLocalRow], [Word8])
parseJarLocals input = go input []
  where
    go :: [Word8] -> [JarLocalRow] -> Either String ([JarLocalRow], [Word8])
    go rest acc = case take 4 rest of
      [0x50, 0x4b, 0x03, 0x04] -> do
        (verNeed, r1) <- pU2le (drop 4 rest)
        (flags, r2) <- pU2le r1
        (method, r3) <- pU2le r2
        (mtime, r4) <- pU2le r3
        (mdate, r5) <- pU2le r4
        (crc, r6) <- pU4le r5
        (csize, r7) <- pU4le r6
        (usize, r8) <- pU4le r7
        (nameLen, r9) <- pU2le r8
        (extraLen, r10) <- pU2le r9
        needJar (verNeed == 20) "version needed is not 20"
        needJar (flags == 0x0800) "flag is not UTF-8 only"
        needJar (method == 0) "method is not STORED"
        needJar (mtime == 0) "mod time is not fixed"
        needJar (mdate == 0x0021) "mod date is not 1980-01-01"
        needJar (csize == usize) "compressed size differs from uncompressed"
        (nameBytes, r11) <- pBytes nameLen r10
        (_, r12) <- pBytes extraLen r11
        (payload, r13) <- pBytes (fromInteger csize) r12
        go r13 (JarLocalRow nameBytes crc csize payload : acc)
      _ -> Right (reverse acc, rest)

-- | One parsed central directory entry.
data JarCentralRow = JarCentralRow
  { centralName :: [Word8]
  , centralCrc :: Integer
  , centralSize :: Integer
  , centralOffset :: Integer
  } deriving (Show)

-- | Parse exactly @count@ central entries; the remainder starts at
-- the end record.
parseJarCentral :: Int -> [Word8] -> Either String ([JarCentralRow], [Word8])
parseJarCentral count input = go count input []
  where
    go :: Int -> [Word8] -> [JarCentralRow] -> Either String ([JarCentralRow], [Word8])
    go 0 rest acc = Right (reverse acc, rest)
    go n rest acc = case take 4 rest of
      [0x50, 0x4b, 0x01, 0x02] -> do
        let body = drop 4 rest
        (verMade, r1) <- pU2le body
        (verNeed, r2) <- pU2le r1
        (flags, r3) <- pU2le r2
        (method, r4) <- pU2le r3
        (mtime, r5) <- pU2le r4
        (mdate, r6) <- pU2le r5
        (crc, r7) <- pU4le r6
        (csize, r8) <- pU4le r7
        (usize, r9) <- pU4le r8
        (nameLen, r10) <- pU2le r9
        (extraLen, r11) <- pU2le r10
        (commentLen, r12) <- pU2le r11
        (_, r13) <- pBytes (2 + 2 + 4) r12
        (offset, r14) <- pU4le r13
        needJar (verMade == 20) "made-by version is not 20"
        needJar (verNeed == 20) "central version needed is not 20"
        needJar (flags == 0x0800) "central flag is not UTF-8 only"
        needJar (method == 0) "central method is not STORED"
        needJar (mtime == 0) "central mod time is not fixed"
        needJar (mdate == 0x0021) "central mod date is not 1980-01-01"
        needJar (csize == usize) "central sizes disagree"
        needJar (extraLen == 0) "central extra field is not empty"
        needJar (commentLen == 0) "central comment is not empty"
        (nameBytes, r15) <- pBytes nameLen r14
        (_, r16) <- pBytes extraLen r15
        (_, r17) <- pBytes commentLen r16
        go (n - 1) r17 (JarCentralRow nameBytes crc csize offset : acc)
      _ -> Left "jar parser: central entry without a signature"

-- | Parse the end record: total count, directory size and offset.
parseJarEnd :: [Word8] -> Either String (Int, Integer, Integer, [Word8])
parseJarEnd input = case take 4 input of
  [0x50, 0x4b, 0x05, 0x06] -> do
    let body = drop 4 input
    (_, r1) <- pU2le body
    (_, r2) <- pU2le r1
    (_, r3) <- pU2le r2
    (count, r4) <- pU2le r3
    (cdSize, r5) <- pU4le r4
    (cdOffset, r6) <- pU4le r5
    (commentLen, r7) <- pU2le r6
    (_, r8) <- pBytes commentLen r7
    needJar (commentLen == 0) "archive comment is not empty"
    Right (count, cdSize, cdOffset, r8)
  _ -> Left "jar parser: end record without a signature"

checkJar :: IO ()
checkJar = do
  checkCrc
  first <- sampleJar
  second <- sampleJar
  assert "jar emission is byte-identical" (first == second)
  assert "jar is nontrivial" (BS.length first > 1000)
  let bytes = BS.unpack first
  (locals, rest1) <- expectRight "jar local headers" (parseJarLocals bytes)
  assert "jar carries manifest plus three classes" (length locals == 4)
  let names = map jarName locals
      wantNames = map (map (fromIntegral . ord))
        ["META-INF/MANIFEST.MF", "hs/main/ArithSample.class"
        , "hs/main/RichSample.class", "hs/main/ModuleSample.class"]
  assert "jar entry order and names" (names == wantNames)
  manifestRow <- case locals of
    (row : _) -> pure row
    [] -> ioError (userError "check failed: jar has no entries")
  let manifestPayload = jarPayload manifestRow
      wantManifest = map (fromIntegral . ord)
        "Manifest-Version: 1.0\r\nMain-Class: hs.main.ArithSample\r\n\r\n"
  assert "manifest bytes are exact" (manifestPayload == wantManifest)
  forM_ locals $ \row ->
    assert "jar crc and size recompute"
      (jarCrc row == toInteger (crc32 (BS.pack (jarPayload row)))
        && jarSize row == toInteger (length (jarPayload row)))
  (centrals, rest2) <- expectRight "jar central directory"
    (parseJarCentral (length locals) rest1)
  assert "central names match local order"
    (map centralName centrals == names)
  forM_ (zip locals centrals) $ \(local, central) -> do
    assert "central crc matches local" (centralCrc central == jarCrc local)
    assert "central size matches local" (centralSize central == jarSize local)
  let localLens =
        [30 + length (jarName row) + fromInteger (jarSize row) | row <- locals]
      wantOffs = take (length localLens) (scanl (+) 0 localLens)
  assert "central offsets are cumulative"
    (map centralOffset centrals == map toInteger wantOffs)
  let localTotal = sum localLens
  (count, cdSize, cdOffset, rest3) <-
    expectRight "jar end record" (parseJarEnd rest2)
  assert "end record count matches" (count == length locals)
  assert "end record offset matches local total" (cdOffset == toInteger localTotal)
  assert "end record size matches central total"
    (cdSize == toInteger (length bytes - localTotal - 22))
  assert "no trailing bytes" (null rest3)
  empty <- expectRight "empty archive" (writeJar Nothing [])
  assert "empty archive is the bare end record" (BS.length empty == 22)
  checkJarNegatives
  checkJarWrap

checkJarNegatives :: IO ()
checkJarNegatives = do
  two <- fmap (take 2) sampleJarEntries
  expectLeft "duplicate entry name"
    (writeJar Nothing [("a.class", BS.pack [1]), ("a.class", BS.pack [2])])
  expectLeft "manifest collision closes D-034"
    (writeJar (Just "hs.main.ArithSample") [("META-INF/MANIFEST.MF", BS.pack [0])])
  expectLeft "dot-dot segment"
    (writeJar Nothing [("a/../b.class", BS.pack [0])])
  expectLeft "empty segment"
    (writeJar Nothing [("a//b.class", BS.pack [0])])
  expectLeft "surrogate in entry name"
    (writeJar Nothing [("a\xD800\&b.class", BS.pack [0])])
  expectLeft "surrogate in main class"
    (writeJar (Just "hs.main.A\xD800") two)
  expectLeft "dot segment"
    (writeJar Nothing [("a/./b.class", BS.pack [0])])
  expectLeft "leading slash"
    (writeJar Nothing [("/a.class", BS.pack [0])])
  expectLeft "trailing slash"
    (writeJar Nothing [("a/", BS.pack [0])])
  expectLeft "backslash"
    (writeJar Nothing [("a\\b.class", BS.pack [0])])
  expectLeft "NUL name"
    (writeJar Nothing [("a\0b.class", BS.pack [0])])
  expectLeft "empty name"
    (writeJar Nothing [("", BS.pack [0])])
  expectLeft "empty main class"
    (writeJar (Just "") two)
  expectLeft "newline main class"
    (writeJar (Just "a\nb") two)
  expectLeft "CR main class"
    (writeJar (Just "a\rb") two)
  expectLeft "NUL main class"
    (writeJar (Just "a\0b") two)
  z64 <- expectRight "entry count above 65535 emits ZIP64 end records"
    (writeJar Nothing [(show i, BS.pack [0]) | i <- [1 .. 65536 :: Int]])
  let tail98 = BS.unpack (BS.drop (BS.length z64 - 98) z64)
  assert "ZIP64 EOCD signature PK\\6\\6" (take 4 tail98 == [0x50, 0x4b, 0x06, 0x06])
  assert "ZIP64 EOCD count == 65536"
    (take 8 (drop 24 tail98) == [0x00, 0x00, 0x01, 0x00, 0x00, 0x00, 0x00, 0x00])
  assert "ZIP64 locator signature PK\\6\\7" (take 4 (drop 56 tail98) == [0x50, 0x4b, 0x06, 0x07])
  assert "ZIP64 classic sentinel EOCD PK\\5\\6 + 0xFFFF"
    (take 4 (drop 76 tail98) == [0x50, 0x4b, 0x05, 0x06]
      && take 4 (drop 84 tail98) == [0xff, 0xff, 0xff, 0xff])

-- | A @Main-Class@ over 72 UTF-8 bytes, mixing ASCII with two-byte
-- @é@ characters so the wrap must respect character boundaries. The
-- JVM harness parses the emitted manifest with
-- @java.util.jar.Manifest@ and asserts the exact unwrapped value.
longMainClass :: String
longMainClass = "hs.main." ++ concat (replicate 40 "\xE9L")

-- | Split manifest payload bytes on @\r\n@ boundaries. A trailing
-- @\r\n@ yields a trailing empty line, so the manifest's closing
-- blank line survives the split.
splitCrlf :: [Word8] -> [[Word8]]
splitCrlf xs = case breakCrlf xs of
  (line, Nothing) -> [line]
  (line, Just rest) -> line : splitCrlf rest
  where
    breakCrlf :: [Word8] -> ([Word8], Maybe [Word8])
    breakCrlf [] = ([], Nothing)
    breakCrlf [b] = ([b], Nothing)
    breakCrlf (a : b : rest)
      | a == 0x0d && b == 0x0a = ([], Just rest)
      | otherwise =
          let (line, tailBs) = breakCrlf (b : rest)
          in (a : line, tailBs)

-- | Strict structural UTF-8 validation: a physical line carrying a
-- split multi-byte character fails (a lead byte without its
-- continuations, or a stray continuation byte).
validUtf8 :: [Word8] -> Bool
validUtf8 [] = True
validUtf8 (b : rest)
  | b < 0x80 = validUtf8 rest
  | b < 0xc2 = False
  | b < 0xe0 = need 1 rest
  | b < 0xf0 = need 2 rest
  | b < 0xf5 = need 3 rest
  | otherwise = False
  where
    need :: Int -> [Word8] -> Bool
    need n xs =
      length xs >= n && all isCont (take n xs) && validUtf8 (drop n xs)
    isCont :: Word8 -> Bool
    isCont x = 0x80 <= x && x < 0xc0

checkJarWrap :: IO ()
checkJarWrap = do
  entries <- sampleJarEntries
  bundle <- expectRight "long manifest jar" (writeJar (Just longMainClass) entries)
  let bytes = BS.unpack bundle
  (locals, _) <- expectRight "long manifest jar locals" (parseJarLocals bytes)
  manifestRow <- case locals of
    (row : _) -> pure row
    [] -> ioError (userError "check failed: long manifest jar has no entries")
  let physical = splitCrlf (jarPayload manifestRow)
  assert "every manifest physical line fits 72 bytes"
    (all (\line -> length line <= 72) physical)
  assert "every manifest physical line is intact UTF-8"
    (all validUtf8 physical)
  case drop 1 physical of
    [] -> ioError (userError "check failed: manifest lost its Main-Class line")
    (first : rest) -> do
      let (conts, trailing) = span (not . null) rest
      assert "long manifest wraps onto continuation lines" (not (null conts))
      assert "continuation lines start with a space"
        (all (\line -> take 1 line == [0x20]) conts)
      let unwrapped = first ++ concatMap (drop 1) conts
      want <- expectRight "expected manifest line"
        (encodeUtf8 ("Main-Class: " ++ longMainClass))
      assert "manifest unwraps to the exact Main-Class"
        (unwrapped == BS.unpack want)
      assert "manifest ends with a blank line" (not (null trailing))

-- ------------------------------------------------------------ envelopes

-- | The bound Hello document the packager consumes.
helloFixture :: FilePath
helloFixture = "tests/e2e/fixtures-finished-method/hello-main.jstg.json"

-- | Pinned digests carried into the Hello envelope: the SHA-256 of
-- the fixture bytes plus the source hash the finished-method corpus
-- records for the same document (hashes are carried, never
-- computed, exactly like every other native lane).
helloDocHash :: String
helloDocHash = "59f0943124b6b91b889c9f42f55036503ce8ff2c9175e27658183824c7f504c5"

helloSrcHash :: String
helloSrcHash = "7b7f9d2aa18bdea145fe5b31589d5715f5b7f165ebb755d19b422c4bcf65ce03"

-- | Synthetic two-module program digests (valid lowercase hex,
-- distinct from the Hello digests).
pureDocHash :: String
pureDocHash = replicate 64 'c'

pureSrcHash :: String
pureSrcHash = replicate 64 'd'

readHelloDoc :: IO AstDoc
readHelloDoc = do
  text <- readFile helloFixture
  case parseJson text >>= readAstDoc of
    Left why -> ioError (userError ("hello fixture refused: " ++ why))
    Right doc -> pure doc

helloEnvelope :: IO PackagedEnvelope
helloEnvelope = do
  doc <- readHelloDoc
  case helloPackagedEnvelope helloDocHash helloSrcHash doc of
    Left why -> ioError (userError ("hello envelope refused: " ++ why))
    Right env -> pure env

-- | @PureHelper.step@: @(w0 * 5) + 11@ into @fiber.w[0]@, @RETURN@.
pureHelperStep :: FinishedMethod
pureHelperStep = FinishedMethod
  { fmBinding = LM.Identity "binding" "main" "PureHelper" "step" "v" Nothing Nothing
  , fmOwner = "hs/main/PureHelper"
  , fmName = "b0"
  , fmDescriptor = "(Lghcjvm/rts/Fiber;)I"
  , fmDocHash = pureDocHash
  , fmSrcHash = pureSrcHash
  , fmMaxLocals = 4
  , fmInfos = [MethodInfo 0 Function "step" 1 1 0 0 0 False]
  , fmCode =
    [ FLabel "e"
    , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt 0, FArrayLoadLong
    , FLdcLong 5, FLMul, FLdcLong 11, FLAdd
    , FStoreWord 2
    , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt 0, FLoadWord 2, FArrayStoreLong
    , FLdcInt 2, FIReturn
    ]
  }

pureHelperEnv :: PackagedEnvelope
pureHelperEnv = PackagedEnvelope
  { peUnit = "main"
  , peModule = "PureHelper"
  , peOwner = "hs/main/PureHelper"
  , peDocHash = pureDocHash
  , peSrcHash = pureSrcHash
  , peMethods = [pureHelperStep]
  , peImports = []
  , peStatics = []
  , peDataBindings = []
  , peBindings =
    [ LM.Binding
        (LM.Identity "binding" "main" "PureHelper" "step" "v" Nothing Nothing)
        []
        LM.KindFunction
        (Just 0)
        (Just 1)
        (Just ["int"])
        (Just ["int"])
        Nothing
        Nothing
    ]
  , peImportRows = []
  , peStaticRows = []
  , peCtors = []
  , peStaticDefs = []
  , peBodyLiterals = []
  , peNonPublicLabels = []
  , peEntry = Nothing
  }

pureMainIdent :: LM.Identity
pureMainIdent = LM.Identity "binding" "main" "PureMain" "entry" "v" Nothing Nothing

pureStepIdent :: LM.Identity
pureStepIdent = LM.Identity "binding" "main" "PureHelper" "step" "v" Nothing Nothing

-- | @PureMain.entry@: @w0 + 3@ into @fiber.w[0]@, tail-jump to
-- @imports[0]@ (@PureHelper.step@) by returning @CONTINUE@ (0):
-- the dispatcher then runs @fiber.next@, exactly like every
-- compiled tail call (there is no @JUMP@ status; @Abi@ 1 is
-- @ENTER@, which evaluates @r[0]@ instead).
pureMainEntry :: FinishedMethod
pureMainEntry = FinishedMethod
  { fmBinding = pureMainIdent
  , fmOwner = "hs/main/PureMain"
  , fmName = "b0"
  , fmDescriptor = "(Lghcjvm/rts/Fiber;)I"
  , fmDocHash = pureDocHash
  , fmSrcHash = pureSrcHash
  , fmMaxLocals = 4
  , fmInfos = [MethodInfo 0 Function "entry" 1 1 0 0 0 False]
  , fmCode =
    [ FLabel "e"
    , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt 0, FArrayLoadLong
    , FLdcLong 3, FLAdd
    , FStoreWord 2
    , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt 0, FLoadWord 2, FArrayStoreLong
    , FLoadRef 1
    , FLoadRef 0
    , FGetField "hs/main/PureMain" "imports" "[Lghcjvm/rts/Info;", FLdcInt 0, FArrayLoad
    , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
    , FLdcInt 0, FIReturn
    ]
  }

pureMainEnv :: PackagedEnvelope
pureMainEnv = PackagedEnvelope
  { peUnit = "main"
  , peModule = "PureMain"
  , peOwner = "hs/main/PureMain"
  , peDocHash = pureDocHash
  , peSrcHash = pureSrcHash
  , peMethods = [pureMainEntry]
  , peImports = [pureStepIdent]
  , peStatics = []
  , peDataBindings = []
  , peBindings =
    [ LM.Binding
        pureMainIdent
        [pureStepIdent]
        LM.KindFunction
        (Just 0)
        (Just 1)
        (Just ["int"])
        (Just ["int"])
        Nothing
        Nothing
    ]
  , peImportRows = [LM.Import pureStepIdent 1 ["int"] (Just ["int"])]
  , peStaticRows = []
  , peCtors = []
  , peStaticDefs = []
  , peBodyLiterals = []
  , peNonPublicLabels = []
  , peEntry = Just ("PureMain", pureMainIdent, 0)
  }

-- | O0 CAF-root entry worker: the 'Thunk' shape of a genuine -O0
-- program root (zero geometry, fiber-only code like the module
-- sample's @b2@ CAF worker).
thunkEntryMethod :: FinishedMethod
thunkEntryMethod = pureMainEntry
  { fmMaxLocals = 2
  , fmInfos = [MethodInfo 0 Thunk "entry" 0 0 0 0 0 False]
  , fmCode = [FLoadRef 1, FPop, FLdcInt 2, FIReturn]
  }

-- | O0 CAF-root entry envelope: @PureMain.entry@ as a 'Thunk'
-- ('KindCaf' row, statics cell, entry label 0) — the genuine -O0
-- shape the RTS @linkCafRoot@/@CafEntryOps@ adapter executes.
thunkEntryEnv :: PackagedEnvelope
thunkEntryEnv = pureMainEnv
  { peMethods = [thunkEntryMethod]
  , peBindings = [LM.Binding pureMainIdent [pureStepIdent] LM.KindCaf
      (Just 0) Nothing Nothing Nothing Nothing Nothing]
  , peStatics = [pureMainIdent]
  , peStaticRows = [LM.StaticEntry pureMainIdent "binding"]
  }

-- | Gapped two-method envelope: labels @[0, 5]@ leave holes
-- @1..4@ unplaced, so @infos[5]@ is in-bounds (six slots) while
-- @infos[2]@ refuses as an unplaced hole.
gapIdent0 :: LM.Identity
gapIdent0 = LM.Identity "binding" "main" "Gap" "g0" "v" Nothing Nothing

gapIdent5 :: LM.Identity
gapIdent5 = LM.Identity "binding" "main" "Gap" "g5" "v" Nothing Nothing

gapMethod :: Int -> LM.Identity -> [FinishedOp] -> FinishedMethod
gapMethod label ident code = FinishedMethod
  { fmBinding = ident
  , fmOwner = "hs/main/Gap"
  , fmName = "b" ++ show label
  , fmDescriptor = "(Lghcjvm/rts/Fiber;)I"
  , fmDocHash = pureDocHash
  , fmSrcHash = pureSrcHash
  , fmMaxLocals = 2
  , fmInfos = [MethodInfo label Function ("b" ++ show label) 0 0 0 0 0 False]
  , fmCode = code
  }

gapRead :: Int -> [FinishedOp]
gapRead idx =
  [ FLoadRef 0
  , FGetField "hs/main/Gap" "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt idx, FArrayLoad, FPop
  , FLdcInt 2, FIReturn
  ]

gapEnv :: PackagedEnvelope
gapEnv = PackagedEnvelope
  { peUnit = "main"
  , peModule = "Gap"
  , peOwner = "hs/main/Gap"
  , peDocHash = pureDocHash
  , peSrcHash = pureSrcHash
  , peMethods = [gapMethod 0 gapIdent0 (gapRead 5), gapMethod 5 gapIdent5 (gapRead 5)]
  , peImports = []
  , peStatics = []
  , peDataBindings = []
  , peBindings =
    [ LM.Binding gapIdent0 [] LM.KindFunction (Just 0) (Just 0) (Just []) Nothing Nothing Nothing
    , LM.Binding gapIdent5 [] LM.KindFunction (Just 5) (Just 0) (Just []) Nothing Nothing Nothing
    ]
  , peImportRows = []
  , peStaticRows = []
  , peCtors = []
  , peStaticDefs = []
  , peBodyLiterals = []
  , peNonPublicLabels = []
  , peEntry = Nothing
  }

-- | Same module under a second owner: distinct class paths, but the
-- @(unit, module)@ pair collides and refuses.
pureHelperAltEnv :: PackagedEnvelope
pureHelperAltEnv = pureHelperEnv
  { peOwner = "hs/main/PureHelperAlt"
  , peMethods = [pureHelperStep { fmOwner = "hs/main/PureHelperAlt" }]
  }

lookupRow :: String -> [(String, BS.ByteString)] -> IO BS.ByteString
lookupRow name rows = case lookup name rows of
  Just bytes -> pure bytes
  Nothing -> ioError (userError ("envelope row missing: " ++ name))

-- | Loose class files for the JVM harness: @ClassFile.verify@ resolves
-- the current class through the application classpath, so the emitted
-- classes travel loose in the emit directory exactly like the
-- @ArithSample@ legs (the JAR bytes stay the verified artefact).
writeLooseClasses :: FilePath -> [PackagedEnvelope] -> IO ()
writeLooseClasses dir envs = forM_ envs $ \env ->
  case packageEnvelope env of
    Left why -> ioError (userError ("loose class emission refused: " ++ why))
    Right rows -> forM_ rows $ \(name, bytes) ->
      when (".class" `isSuffixOf` name) $ do
        let file = dir </> name
        createDirectoryIfMissing True (takeDirectory file)
        BS.writeFile file bytes
        putStrLn ("ClassFileWriterCheck: wrote " ++ file)

-- | The exact entry record the packager emits for Hello, pinned
-- byte-for-byte (canonical sorted keys at every level).
expectedEntryJson :: String
expectedEntryJson =
  "{\"declaring_module\":\"Main\",\"entry\":\
  \{\"entity\":\"binding\",\"module\":\":Main\",\"name\":\"main\",\
  \\"ns\":\"v\",\"unit\":\"main\"},\"io\":true,\"schema\":1}"

checkEnvelopePackager :: IO ()
checkEnvelopePackager = do
  env <- helloEnvelope
  rows <- expectRight "hello envelope packages" (packageEnvelope env)
  second <- expectRight "hello envelope repackages" (packageEnvelope env)
  assert "hello packaging is deterministic" (rows == second)
  assert "hello envelope emits class, link and entry rows"
    (map fst rows ==
      ["hs/main/Main.class", "hs/main/Main.link.json", "META-INF/ghcjvm/entry.json"])
  cls <- parseOrDie =<< lookupRow "hs/main/Main.class" rows
  assert "hello class owner" (clsThis cls == "hs/main/Main")
  assert "hello class carries ctor, info, run and five workers"
    (length (clsMethods cls) == 8)
  forM_ ["b0", "b1", "b2", "b3", "b4"] $ \name -> do
    _ <- findMethod cls name
    pure ()
  linkBytes <- lookupRow "hs/main/Main.link.json" rows
  let linkText = map (chr . fromIntegral) (BS.unpack linkBytes)
  manifest <- case LM.decodeManifest linkText of
    Left why -> ioError (userError ("link manifest refused: " ++ why))
    Right decoded -> pure decoded
  assert "manifest unit" (LM.manifestUnit manifest == "main")
  assert "manifest module" (LM.manifestModule manifest == "Main")
  assert "manifest class" (LM.manifestClass manifest == "hs/main/Main")
  assert "manifest carries eleven bindings" (length (LM.manifestBindings manifest) == 11)
  assert "manifest carries three imports" (length (LM.manifestImports manifest) == 3)
  assert "manifest carries four statics" (length (LM.manifestStatics manifest) == 4)
  assert "manifest carries three constructors" (length (LM.manifestConstructors manifest) == 3)
  assert "manifest carries three static defs" (length (LM.manifestStaticDefs manifest) == 3)
  assert "manifest import arities are 1/4/2"
    (map LM.importArity (LM.manifestImports manifest) == [1, 4, 2])
  entryBytes <- lookupRow "META-INF/ghcjvm/entry.json" rows
  assert "entry record is byte-exact"
    (BS.unpack entryBytes == map (fromIntegral . ord) expectedEntryJson)
  jar1 <- expectRight "hello jar packages"
    (packageEnvelopesToJar (Just "ghcjvm.rts.JarMain") [env])
  jar2 <- expectRight "hello jar repackages"
    (packageEnvelopesToJar (Just "ghcjvm.rts.JarMain") [env])
  assert "hello jar packaging is deterministic" (jar1 == jar2)
  assert "hello jar is nontrivial" (BS.length jar1 > 1000)
  multi1 <- expectRight "pure multi-module jar packages"
    (packageEnvelopesToJar Nothing [pureHelperEnv, pureMainEnv])
  multi2 <- expectRight "pure multi-module jar repackages"
    (packageEnvelopesToJar Nothing [pureHelperEnv, pureMainEnv])
  assert "pure multi-module jar packaging is deterministic" (multi1 == multi2)
  assert "pure multi-module jar is nontrivial" (BS.length multi1 > 1000)
  checkEnvelopeNegatives env

-- | Rewrite the @ldc@ index of the first table triple for @table@
-- in one method's code.
retargetTableRead :: String -> String -> Int -> FinishedMethod -> FinishedMethod
retargetTableRead owner table idx m = m { fmCode = go (fmCode m) }
  where
    go (FGetField o name desc : FLdcInt _ : FArrayLoad : rest)
      | o == owner && name == table =
          FGetField o name desc : FLdcInt idx : FArrayLoad : rest
    go (op : rest) = op : go rest
    go [] = []

atMethod :: Int -> PackagedEnvelope -> Either String FinishedMethod
atMethod n env = case drop n (peMethods env) of
  (m : _) -> Right m
  [] -> Left "envelope negative control: method index out of range"

replaceAt :: Int -> FinishedMethod -> PackagedEnvelope -> Either String PackagedEnvelope
replaceAt n m env = case splitAt n (peMethods env) of
  (before, _ : after) -> Right (env { peMethods = before ++ [m] ++ after })
  _ -> Left "envelope negative control: method index out of range"

checkEnvelopeNegatives :: PackagedEnvelope -> IO ()
checkEnvelopeNegatives env = do
  _ <- expectRight "ordinary finished function packages" (packageEnvelope pureHelperEnv)
  let marked result b = b { LM.bindingKind = LM.KindForwardFunction
                          , LM.bindingResultReps = result }
      claim result = packageEnvelope (pureHelperEnv
        { peBindings = map (marked result) (peBindings pureHelperEnv) })
  expectLeft "finished envelope lacks a proof for a forwarding row" (claim Nothing)
  expectLeft "forwarding claim cannot override a concrete result" (claim (Just ["int"]))
  expectLeft "empty envelope list refused"
    (packageEnvelopesToJar Nothing [])
  expectLeft "two entry-carrying envelopes refused"
    (packageEnvelopesToJar Nothing [env, env])
  expectLeft "duplicate module owner across envelopes refused"
    (packageEnvelopesToJar Nothing [pureHelperEnv, pureHelperEnv])
  expectLeft "duplicate module with a different owner refused"
    (packageEnvelopesToJar Nothing [pureHelperEnv, pureHelperAltEnv])
  expectLeft "out-of-bounds imports read refused" $ do
    entry <- atMethod 0 pureMainEnv
    packageEnvelope
      (pureMainEnv { peMethods = [retargetTableRead (peOwner pureMainEnv) "imports" 1 entry] })
  expectLeft "out-of-bounds statics read refused" $ do
    m0 <- atMethod 0 env
    bad <- replaceAt 0 (retargetTableRead (peOwner env) "statics" 4 m0) env
    packageEnvelope bad
  expectLeft "out-of-bounds cons read refused" $ do
    m0 <- atMethod 0 env
    let withCons = m0
          { fmCode = fmCode m0
            ++ [ FGetField (peOwner env) "cons" "[Lghcjvm/rts/Info;"
               , FLdcInt 5
               , FArrayLoad
               ]
          }
    bad <- replaceAt 0 withCons env
    packageEnvelope bad
  expectLeft "out-of-bounds infos read refused" $ do
    m4 <- atMethod 4 env
    bad <- replaceAt 4 (retargetTableRead (peOwner env) "infos" 9 m4) env
    packageEnvelope bad
  expectLeft "unplaced infos hole read refused" $ do
    m3 <- atMethod 3 env
    let hole = retargetTableRead (peOwner env) "infos" 0 m3
    packageEnvelope (env { peMethods = [hole], peEntry = Nothing })
  _ <- expectRight "gapped infos[5] read succeeds" (packageEnvelope gapEnv)
  expectLeft "unplaced gapped infos hole refused" $ do
    m5 <- atMethod 1 gapEnv
    bad <- replaceAt 1 (retargetTableRead (peOwner gapEnv) "infos" 2 m5) gapEnv
    packageEnvelope bad
  expectLeft "binding label mismatch refused" $ do
    rows <- case peBindings pureMainEnv of
      [b] -> Right [b { LM.bindingLabel = Just 7 }]
      _ -> Left "envelope negative control: bindings shape changed"
    packageEnvelope (pureMainEnv { peBindings = rows })
  expectLeft "binding kind mismatch refused" $ do
    rows <- case peBindings pureMainEnv of
      [b] -> Right [b { LM.bindingKind = LM.KindCaf
                      , LM.bindingArity = Nothing
                      , LM.bindingArgReps = Nothing
                      , LM.bindingResultReps = Nothing }]
      _ -> Left "envelope negative control: bindings shape changed"
    packageEnvelope (pureMainEnv { peBindings = rows })
  expectLeft "entry identity mismatch refused" $
    packageEnvelope (pureMainEnv { peEntry = Just ("PureMain", pureStepIdent, 0) })
  _ <- expectRight "thunk entry admits O0 CAF roots" (packageEnvelope thunkEntryEnv)
  case packageEnvelope (thunkEntryEnv
         { peMethods = [thunkEntryMethod
             { fmInfos = [MethodInfo 0 ReturnPoint "entry" 0 0 0 0 0 False] }]
         , peBindings = []
         }) of
    Left why ->
      assert "return-point entry refused with expected reason"
        ("entry method is not a Function or Thunk" `isInfixOf` why)
    Right _ ->
      assert "return-point entry refused" False
  case packageEnvelope (thunkEntryEnv { peNonPublicLabels = [0], peBindings = [] }) of
    Left why ->
      assert "non-public thunk entry refused with expected reason"
        ("entry label names a non-public method" `isInfixOf` why)
    Right _ ->
      assert "non-public thunk entry refused" False
  expectLeft "public thunk missing from statics refused" $ do
    let dummy = LM.Identity "binding" "main" "Main" "zzz" "v" Nothing Nothing
    statics <- case peStatics env of
      [s0, s1, _, s3] -> Right [s0, s1, dummy, s3]
      _ -> Left "envelope negative control: statics shape changed"
    rows <- case peStaticRows env of
      [r0, r1, _, r3] ->
        Right [r0, r1, LM.StaticEntry dummy "binding", r3]
      _ -> Left "envelope negative control: static rows shape changed"
    packageEnvelope (env { peStatics = statics, peStaticRows = rows })
  expectLeft "void# in peImports refused" $ do
    let voidIdent =
          LM.Identity "binding" "ghc-internal" "GHC.Internal.Prim" "void#" "v" Nothing Nothing
    imports <- case peImports env of
      (_ : rest) -> Right (voidIdent : rest)
      [] -> Left "envelope negative control: imports shape changed"
    packageEnvelope (env { peImports = imports })
  expectLeft "void# in peStatics refused" $ do
    let voidIdent =
          LM.Identity "binding" "ghc-internal" "GHC.Internal.Prim" "void#" "v" Nothing Nothing
    statics <- case peStatics env of
      (_ : rest) -> Right (voidIdent : rest)
      [] -> Left "envelope negative control: statics shape changed"
    packageEnvelope (env { peStatics = statics })
  expectLeft "foreign method owner refused" $ do
    m0 <- atMethod 0 env
    bad <- replaceAt 0 (m0 { fmOwner = "hs/main/Other" }) env
    packageEnvelope bad
  checkEnvelopeDecodeNegatives

-- ------------------------------------------------------------ envelope decode

-- | Minimal synthetic library envelope for the wire-v2 decode
-- negatives: one @Function@ worker @b0@ with its manifest code row,
-- empty tables otherwise, and no context arrays. It decodes cleanly,
-- so each negative below pins exactly its own defect.
miniDocHash :: String
miniDocHash = replicate 64 'e'

miniSrcHash :: String
miniSrcHash = replicate 64 'f'

miniIdentJson :: String
miniIdentJson =
  "{\"entity\":\"binding\",\"module\":\"Mini\",\"name\":\"f0\",\"ns\":\"v\",\"unit\":\"main\"}"

miniMethodJson :: String
miniMethodJson =
  "{\"binding\":" ++ miniIdentJson
    ++ ",\"code\":[{\"op\":\"ldc_int\",\"value\":2},{\"op\":\"ireturn\"}]"
    ++ ",\"descriptor\":\"(Lghcjvm/rts/Fiber;)I\""
    ++ ",\"doc_sha256\":\"" ++ miniDocHash ++ "\""
    ++ ",\"infos\":[{\"capture_words_full_width\":false,\"formal_arity\":0"
    ++ ",\"incoming_r\":0,\"incoming_w\":0,\"index\":0,\"kind\":\"function\""
    ++ ",\"name\":\"f0\",\"saved_r\":0,\"saved_w\":0}]"
    ++ ",\"max_locals\":2,\"method_schema\":1,\"name\":\"b0\""
    ++ ",\"owner\":\"hs/main/Mini\",\"profile\":\"mplan-method-v1\""
    ++ ",\"source_sha256\":\"" ++ miniSrcHash ++ "\"}"

miniManifestJson :: String
miniManifestJson =
  "{\"bindings\":[{\"id\":" ++ miniIdentJson
    ++ ",\"refs\":[],\"kind\":\"function\",\"label\":0,\"arity\":0"
    ++ ",\"arg_reps\":[],\"result_reps\":[\"int\"]}]"
    ++ ",\"constructors\":[],\"imports\":[],\"static_defs\":[],\"statics\":[]}"

miniEnvelopeJson :: String
miniEnvelopeJson =
  "{\"class\":\"hs/main/Mini\",\"coverage\":\"full\",\"data_bindings\":[]"
    ++ ",\"doc_sha256\":\"" ++ miniDocHash ++ "\""
    ++ ",\"envelope_schema\":1,\"imports\":[]"
    ++ ",\"manifest\":" ++ miniManifestJson
    ++ ",\"methods\":[" ++ miniMethodJson ++ "]"
    ++ ",\"module\":\"Mini\",\"owner\":\"hs/main/Mini\""
    ++ ",\"profile\":\"finished-module-v1\""
    ++ ",\"source_sha256\":\"" ++ miniSrcHash ++ "\""
    ++ ",\"statics\":[],\"unit\":\"main\"}"

-- | The mini envelope plus one extra top-level field fragment
-- injected before the closing brace.
injectTopJson :: String -> BS.ByteString
injectTopJson extra =
  BS.pack (map (fromIntegral . ord) (dropLast miniEnvelopeJson ++ extra ++ "}"))

checkEnvelopeDecodeNegatives :: IO ()
checkEnvelopeDecodeNegatives = do
  _ <- expectRight "mini envelope decodes"
    (decodePackagedEnvelopeBytes (BS.pack (map (fromIntegral . ord) miniEnvelopeJson)))
  expectLeft "unknown top-level key refused" $
    decodePackagedEnvelopeBytes (injectTopJson ",\"zzz_unknown\":1")
  expectLeft "entry without entry_label refused" $
    decodePackagedEnvelopeBytes
      (injectTopJson (",\"entry\":{\"declaring_module\":\"Mini\",\"id\":" ++ miniIdentJson ++ "}"))
  expectLeft "duplicate captured thunk label refused" $
    decodePackagedEnvelopeBytes
      (injectTopJson (",\"captured_thunk_infos\":[{\"label\":7,\"owner\":"
        ++ miniIdentJson ++ "},{\"label\":7,\"owner\":" ++ miniIdentJson ++ "}]"))
  expectLeft "sat label naming the group entry refused" $
    decodePackagedEnvelopeBytes
      (injectTopJson (",\"main_group_infos\":[{\"labels\":[7,8],\"owner\":"
        ++ miniIdentJson ++ ",\"sat_labels\":[7]}]"))

-- ------------------------------------------------------------ driver

checkDeterminism :: IO ()
checkDeterminism = do
  first <- sampleBytes
  second <- sampleBytes
  assert "repeated emission is byte-identical" (first == second)
  assert "emitted class is nontrivial" (BS.length first > 500)

-- ------------------------------------------------------------ raw splicing
--
-- | Raw-entry round-trips and refusals (Goal 0030 Steps 7-8): the
-- structural half of the raw ZIP support, with small synthetic
-- entries only. Real-archive fidelity (a Java-built @DEFLATED@
-- archive) rides the standalone assembly leg below.
checkJarRaw :: IO ()
checkJarRaw = do
  let helloPayload = BS.pack (map (fromIntegral . ord) "Hello JVM!\n")
      helloRaw = ZipEntryRaw "hello.txt" 0 (crc32 helloPayload)
        (fromIntegral (BS.length helloPayload)) helloPayload
      -- A minimal valid empty DEFLATE stream (final fixed-Huffman
      -- block with end-of-block only): the raw splice path never
      -- decompresses, so a hand-built method-8 entry pins that the
      -- deflated bytes round-trip untouched without any compressor.
      deflatedPayload = BS.pack [0x03, 0x00]
      deflatedRaw = ZipEntryRaw "empty.deflated" 8 0 0 deflatedPayload
  first <- expectRight "raw jar writes" $
    writeJarWithManifestRaw (Just "com.Example") [("X-Extra", "yes")] [helloRaw, deflatedRaw]
  second <- expectRight "raw jar rewrites" $
    writeJarWithManifestRaw (Just "com.Example") [("X-Extra", "yes")] [helloRaw, deflatedRaw]
  assert "raw jar emission is byte-identical" (first == second)
  parsed <- expectRight "raw jar parses" (readZipEntriesRaw first)
  assert "raw jar carries manifest plus two entries" (length parsed == 3)
  assert "raw manifest leads" (fmap zerPath (atMay parsed 0) == Just "META-INF/MANIFEST.MF")
  assert "raw manifest is STORED" (fmap zerMethod (atMay parsed 0) == Just 0)
  assert "raw entries sort by path"
    (map zerPath parsed ==
      ["META-INF/MANIFEST.MF", "empty.deflated", "hello.txt"])
  assert "raw STORED entry preserves method, crc and sizes"
    (case atMay parsed 2 of
       Just e -> zerMethod e == 0 && zerCrc32 e == crc32 helloPayload
         && zerUncompSize e == fromIntegral (BS.length helloPayload)
         && zerPayload e == helloPayload
       Nothing -> False)
  assert "raw DEFLATED entry preserves bytes, crc and sizes"
    (case atMay parsed 1 of
       Just e -> zerMethod e == 8 && zerCrc32 e == 0 && zerUncompSize e == 0
         && zerPayload e == deflatedPayload
       Nothing -> False)
  let manifestBytes = case atMay parsed 0 of
        Just e -> zerPayload e
        Nothing -> BS.empty
  assert "raw manifest carries Main-Class"
    (BS.pack (map (fromIntegral . ord) "Main-Class: com.Example") `BS.isInfixOf` manifestBytes)
  assert "raw manifest carries the extra header"
    (BS.pack (map (fromIntegral . ord) "X-Extra: yes") `BS.isInfixOf` manifestBytes)
  expectLeft "raw duplicate names refuse" $
    writeJarWithManifestRaw Nothing [] [helloRaw, helloRaw]
  expectLeft "raw manifest collision refuses" $
    writeJarWithManifestRaw (Just "com.Example") [] [manifestRawEntry]
  expectLeft "raw method 12 refuses" $
    writeJarWithManifestRaw Nothing [] [helloRaw { zerMethod = 12 }]
  expectLeft "raw STORED size mismatch refuses" $
    writeJarWithManifestRaw Nothing [] [helloRaw { zerUncompSize = 1 }]
  expectLeft "raw empty main class refuses" $
    writeJarWithManifestRaw (Just "") [] [helloRaw]
  expectLeft "raw colon header name refuses" $
    writeJarWithManifestRaw (Just "com.Example") [("X:Y", "yes")] [helloRaw]
  expectLeft "raw CR header value refuses" $
    writeJarWithManifestRaw (Just "com.Example") [("X-Ok", "ye\rs")] [helloRaw]
  expectLeft "raw reader refuses garbage" (readZipEntriesRaw (BS.pack [0, 1, 2, 3]))
  expectLeft "raw extras without main class refuse" $
    writeJarWithManifestRaw Nothing [("X-Extra", "yes")] [helloRaw]
  -- LOW 1: the end-of-central-directory search honors the comment
  -- length. A 30-byte comment carrying a @PK\5\6@ decoy near its head
  -- parses (the decoy is skipped); a lying comment length refuses.
  base <- expectRight "comment base writes" $
    writeJarWithManifestRaw (Just "com.Example") [] [helloRaw]
  let eocdAt = BS.length base - 22
      comment = BS.pack ([0x41, 0x41, 0x50, 0x4b, 0x05, 0x06] ++ replicate 24 0x43)
      withComment =
        BS.take (eocdAt + 20) base
          <> BS.pack [fromIntegral (BS.length comment), 0x00]
          <> BS.drop (eocdAt + 22) base
          <> comment
  commented <- expectRight "commented jar parses" (readZipEntriesRaw withComment)
  assert "commented jar keeps its entries"
    (map zerPath commented == ["META-INF/MANIFEST.MF", "hello.txt"])
  let badComment =
        BS.take (eocdAt + 20) base
          <> BS.pack [0x01, 0x00]
          <> BS.drop (eocdAt + 22) base
          <> comment
  expectLeft "comment length mismatch refuses" (readZipEntriesRaw badComment)
  -- LOW 2: disk numbers, ZIP64 sentinels and the central-directory
  -- extent. Patches apply to the comment-free base jar above.
  let patch off bytes input =
        BS.take off input <> bytes <> BS.drop (off + BS.length bytes) input
  expectLeft "multi-disk number refuses" $
    readZipEntriesRaw (patch (eocdAt + 4) (BS.pack [0x01, 0x00]) base)
  expectLeft "central-directory disk refuses" $
    readZipEntriesRaw (patch (eocdAt + 6) (BS.pack [0x01, 0x00]) base)
  expectLeft "split central directory refuses" $
    readZipEntriesRaw (patch (eocdAt + 8) (BS.pack [0x01, 0x00]) base)
  expectLeft "ZIP64 entry count refuses" $
    readZipEntriesRaw (patch (eocdAt + 10) (BS.pack [0xff, 0xff]) base)
  expectLeft "ZIP64 central size refuses" $
    readZipEntriesRaw (patch (eocdAt + 12) (BS.pack [0xff, 0xff, 0xff, 0xff]) base)
  expectLeft "ZIP64 central offset refuses" $
    readZipEntriesRaw (patch (eocdAt + 16) (BS.pack [0xff, 0xff, 0xff, 0xff]) base)
  expectLeft "short entry count refuses" $
    readZipEntriesRaw (patch (eocdAt + 8) (BS.pack [0x01, 0x00])
      (patch (eocdAt + 10) (BS.pack [0x01, 0x00]) base))
  -- LOW 3: general-purpose encryption flags refuse in both the
  -- central and the local header (bit 0 set; the writer emits
  -- @0x0800@, which carries neither bit 0 nor bit 6).
  let cdOff = getU32le base (eocdAt + 16)
      getU32le input off =
        fromIntegral (BS.index input off)
          + 256 * fromIntegral (BS.index input (off + 1))
          + 65536 * fromIntegral (BS.index input (off + 2))
          + 16777216 * fromIntegral (BS.index input (off + 3)) :: Int
  expectLeft "central encryption flag refuses" $
    readZipEntriesRaw (patch (cdOff + 8) (BS.pack [0x01, 0x08]) base)
  expectLeft "local encryption flag refuses" $
    readZipEntriesRaw (patch 6 (BS.pack [0x01, 0x08]) base)
  -- MEDIUM 2 / LOW 5: dependency filtering mirrors @JarAsm@: module
  -- descriptors, the dependency manifest and signing material drop,
  -- while library, versioned and service entries survive.
  let depPayload = BS.pack [1, 2, 3]
      mkDep path = ZipEntryRaw path 0 (crc32 depPayload)
        (fromIntegral (BS.length depPayload)) depPayload
  depBytes <- expectRight "dep fixture writes" $ writeJarRaw
    [ mkDep "org/bouncycastle/crypto/Digest.class"
    , mkDep "META-INF/versions/9/org/bouncycastle/asn1/DERFactory.class"
    , mkDep "META-INF/services/java.security.Provider"
    , mkDep "module-info.class"
    , mkDep "META-INF/versions/9/module-info.class"
    , mkDep "META-INF/MANIFEST.MF"
    , mkDep "META-INF/BC.SF"
    , mkDep "META-INF/BC.DSA"
    , mkDep "META-INF/x.RSA"
    , mkDep "META-INF/y.EC"
    , mkDep "META-INF/e.sf"
    , mkDep "META-INF/SIG-FOO"
    , mkDep "docs/NOTES.txt"
    ]
  kept <- expectRight "dep filter keeps" (depRaws depBytes)
  assert "dep filter keeps classes, versioned classes and services"
    (sort (map zerPath kept) ==
      [ "META-INF/services/java.security.Provider"
      , "META-INF/versions/9/org/bouncycastle/asn1/DERFactory.class"
      , "org/bouncycastle/crypto/Digest.class"
      ])
  -- MEDIUM 2 / LOW 5: class placement mirrors
  -- @JarAsm.checkClassPlacement@ with module descriptors refused
  -- anywhere.
  expectLeft "module-info placement refuses" (checkClassPlacement "module-info.class")
  expectLeft "nested module-info placement refuses" (checkClassPlacement "a/module-info.class")
  expectLeft "versioned module-info placement refuses"
    (checkClassPlacement "META-INF/versions/9/module-info.class")
  expectLeft "META-INF class placement refuses" (checkClassPlacement "META-INF/Foo.class")
  expectLeft "NATIVE class placement refuses" (checkClassPlacement "NATIVE/Foo.class")
  expectLeft "old versioned class placement refuses"
    (checkClassPlacement "META-INF/versions/8/dep/Sub.class")
  expectLeft "overflowing versioned class placement refuses"
    (checkClassPlacement "META-INF/versions/18446744073709551625/dep/Sub.class")
  expectRight "rooted class placement admits" (checkClassPlacement "hs/main/Main.class")
  expectRight "versioned class placement admits"
    (checkClassPlacement "META-INF/versions/9/org/bouncycastle/asn1/DERFactory.class")
  expectRight "service file placement admits"
    (checkClassPlacement "META-INF/services/java.security.Provider")
  where
    manifestRawEntry =
      let bytes = BS.pack (map (fromIntegral . ord) "manifest")
      in ZipEntryRaw "META-INF/MANIFEST.MF" 0 (crc32 bytes)
        (fromIntegral (BS.length bytes)) bytes

-- | Run an action with @PATH@ restricted to failing bare-name tool
-- shims (@python@, @python3@, @java@, @javac@, @jar@), proving the
-- step under test invokes no bare-name external tool: any bare-name
-- execution would hit a shim, which records the invocation and exits
-- 127. Assembly legs spawn no process at all, so the log must stay
-- empty; the source-to-JAR leg runs only the pinned frontend binary
-- by absolute path with the pinned tools directory first on its
-- @PATH@, followed by the shims (which catch any bare-name
-- @python@/@python3@/@java@/@javac@/@jar@ call the tools directory
-- cannot serve). Mirrors the practical no-Python evidence in
-- @tests/e2e/practical_no_python_evidence.py@ for the Haskell lane.
withFailingToolPath :: IO a -> IO a
withFailingToolPath action = do
  tmp <- getTemporaryDirectory
  let shimDir = tmp </> "ghc-jvm-no-tools-shims"
      logFile = shimDir </> "invocations.log"
  createDirectoryIfMissing True shimDir
  writeFile logFile ""
  forM_ ["python", "python3", "java", "javac", "jar"] $ \tool -> do
    let shim = shimDir </> tool
    writeFile shim ("#!/bin/sh\necho \"" ++ tool ++ "\" >> \"" ++ logFile
      ++ "\"\necho \"ghc-jvm-native: " ++ tool ++ " is unavailable\" >&2\nexit 127\n")
    perms <- getPermissions shim
    setPermissions shim (perms { executable = True })
  oldPath <- lookupEnv "PATH"
  setEnv "PATH" shimDir
  result <- action `finally` case oldPath of
    Just path -> setEnv "PATH" path
    Nothing -> unsetEnv "PATH"
  logBytes <- BS.readFile logFile
  assert "no bare-name tool was invoked during pure assembly" (BS.null logBytes)
  pure result

-- | Standalone executable assembly (Goal 0030 Steps 7-8): package the
-- real Hello envelope with the pinned boot archive, RTS classes,
-- @bcprov@ dependency, native assets and licenses into
-- @HelloStandalonePure.jar@ with no @python@, @java@, @javac@ or
-- @jar@ call, and pin the emitted layout the JVM leg executes.
testExecutableJarAssembler :: FilePath -> IO ()
testExecutableJarAssembler dir = do
  env <- helloEnvelope
  let spec = ExecutableJarSpec
        { ejsBootArchiveJar = ".build/boot-archive/boot-archive.jar"
        , ejsEnvelopes = [env]
        , ejsEntryModuleName = "Main"
        , ejsEntrySymbol = "main"
        , ejsRtsClassesDir = ".build/jvm/rts"
        , ejsBcprovJar = ".build/deps/bcprov-jdk18on-1.83.jar"
        , ejsNativeDir = Just ".build/boot-archive/native"
        , ejsLicensesDir = Just ".build/boot-archive/licenses"
        }
  first <- withFailingToolPath (expectRightIO "standalone assembles" (assembleExecutableJarBytes spec))
  second <- withFailingToolPath (expectRightIO "standalone reassembles" (assembleExecutableJarBytes spec))
  assert "standalone assembly is deterministic" (first == second)
  assert "standalone jar is nontrivial" (BS.length first > 1000000)
  parsed <- expectRight "standalone jar parses" (readZipEntriesRaw first)
  assert "standalone jar is nontrivial in entries" (length parsed > 500)
  (manifestEntry, rest) <- case parsed of
    (m : ms) -> pure (m, ms)
    [] -> ioError (userError "standalone jar has no entries")
  let paths = map zerPath parsed
  assert "standalone manifest leads" (zerPath manifestEntry == "META-INF/MANIFEST.MF")
  assert "standalone manifest is STORED" (zerMethod manifestEntry == 0)
  assert "standalone entries sort by path after the manifest"
    (map zerPath rest == sort (map zerPath rest))
  assert "standalone manifest is unique" (length (filter (== "META-INF/MANIFEST.MF") paths) == 1)
  let manifestBytes = zerPayload manifestEntry
  assert "standalone manifest carries JarMain"
    (BS.pack (map (fromIntegral . ord) "Main-Class: ghcjvm.rts.JarMain") `BS.isInfixOf` manifestBytes)
  assert "standalone manifest carries native access"
    (BS.pack (map (fromIntegral . ord) "Enable-Native-Access: ALL-UNNAMED") `BS.isInfixOf` manifestBytes)
  assert "standalone jar carries the entry record" ("META-INF/ghcjvm/entry.json" `elem` paths)
  entryBytes <- lookupRaw "META-INF/ghcjvm/entry.json" parsed
  assert "standalone entry record is the pinned Hello record"
    (BS.unpack entryBytes == map (fromIntegral . ord) expectedEntryJson)
  assert "standalone jar carries the user class" ("hs/main/Main.class" `elem` paths)
  classBytes <- lookupRaw "hs/main/Main.class" parsed
  rows <- expectRight "hello envelope packages" (packageEnvelope env)
  expected <- lookupRow "hs/main/Main.class" rows
  assert "standalone user class equals the envelope class" (classBytes == expected)
  assert "standalone jar carries the user link manifest" ("hs/main/Main.link.json" `elem` paths)
  assert "standalone jar carries JarMain" ("ghcjvm/rts/JarMain.class" `elem` paths)
  assert "standalone jar carries bcprov classes"
    (any ("org/bouncycastle/" `isPrefixOf`) paths)
  assert "standalone jar carries multi-release versioned classes"
    (any ("META-INF/versions/" `isPrefixOf`) paths)
  assert "standalone jar splices DEFLATED entries"
    (any (\e -> zerMethod e == 8) parsed)
  assert "standalone jar carries the native manifest" ("META-INF/ghcjvm/native.json" `elem` paths)
  assert "standalone jar carries native assets" (any ("NATIVE/" `isPrefixOf`) paths)
  assert "standalone jar carries licenses" (any ("META-INF/ghcjvm/licenses/" `isPrefixOf`) paths)
  assert "standalone jar carries the security provider services file"
    ("META-INF/services/java.security.Provider" `elem` paths)
  assert "standalone jar carries no module descriptor anywhere"
    (all (\p -> p /= "module-info.class" && not ("/module-info.class" `isSuffixOf` p)) paths)
  let outJar = dir </> "HelloStandalonePure.jar"
  BS.writeFile outJar first
  putStrLn ("ClassFileWriterCheck: wrote " ++ outJar)
  checkPrunedBootLinksMismatch spec
  where
    expectRightIO label action = action >>= expectRight label
    lookupRaw name entries = case [zerPayload e | e <- entries, zerPath e == name] of
      [bytes] -> pure bytes
      _ -> ioError (userError ("standalone entry missing or duplicated: " ++ name))

-- | Pruned assembly refuses a boot-links archive whose @.link.json@
-- path/CRC/size set disagrees with @boot-archive.jar@: the first
-- stored payload is extended by one byte (with its CRC and size
-- repaired, so the tampered archive itself stays well-formed) and the
-- pruned assembly must refuse the mismatch.
checkPrunedBootLinksMismatch :: ExecutableJarSpec -> IO ()
checkPrunedBootLinksMismatch spec = do
  storedBytes <- BS.readFile ".build/boot-archive/boot-links-stored.jar"
  storedEntries <- expectRight "stored links parse" (readZipEntriesRaw storedBytes)
  first <- case storedEntries of
    [] -> ioError (userError "stored links are empty")
    (entry : _) -> pure entry
  let badPayload = BS.snoc (zerPayload first) 0x00
      badEntry = first
        { zerPayload = badPayload
        , zerCrc32 = crc32 badPayload
        , zerUncompSize = fromIntegral (BS.length badPayload)
        }
      rest = [entry | entry <- storedEntries, zerPath entry /= zerPath first]
  tampered <- expectRight "tampered stored jar writes" (writeJarRaw (badEntry : rest))
  bracket mintSourceDir removeDirectoryRecursive $ \tmpDir -> do
    let tamperedJar = tmpDir </> "boot-links-tampered.jar"
    BS.writeFile tamperedJar tampered
    result <- assembleExecutableJarPrunedBytes tamperedJar spec
    expectLeft "pruned assembly refuses mismatched boot links" result

-- | Fresh source greeting compiled twice, plus the changed greeting
-- (Goal 0030 Step 9): the exact @Main.hs@ bytes the acceptance
-- criterion names.
freshGreeting :: String
freshGreeting = "module Main where\nmain :: IO ()\nmain = putStrLn \"Hello JVM!\"\n"

-- | The changed greeting proving fresh source use (Goal 0030
-- Criterion 3): recompiling after overwriting @Main.hs@ must change
-- the standalone JAR.
changedGreeting :: String
changedGreeting = "module Main where\nmain :: IO ()\nmain = putStrLn \"Hello Pure Haskell JVM!\"\n"

-- | Strip leading and trailing whitespace (for example the trailing
-- newline of @frontend-tools-path.txt@).
trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- | A fresh unique source directory under the temporary directory.
mintSourceDir :: IO FilePath
mintSourceDir = do
  tmp <- getTemporaryDirectory
  (path, handle) <- openTempFile tmp "ghc-jvm-pure-src-check"
  hClose handle
  removeFile path
  createDirectory path
  pure path

-- | Fresh source-to-JAR compilation (Goal 0030 Step 9): compile a
-- fresh @Main.hs@ twice through 'compileSourceToJarPureBytes' (the
-- JARs must be byte-identical), overwrite it with a changed greeting
-- (the JAR must change, proving fresh source use), and pin the two
-- negative refusals (missing source file, invalid Haskell syntax).
-- The frontend runs by absolute path with the pinned tools directory
-- first on its @PATH@, followed by the failing shims; only @PATH@
-- is passed to the child. The invalid-syntax leg additionally pins
-- that the fresh staging directory is removed.
testPureSourceToJar :: FilePath -> IO ()
testPureSourceToJar dir = do
  rawTools <- readFile ".build/boot-archive/frontend-tools-path.txt"
  let toolsDir = trim rawTools
  assert "frontend tools dir is non-empty" (not (null toolsDir))
  forM_ ["python", "python3", "java", "javac", "jar"] $ \t -> do
    ex <- doesFileExist (toolsDir </> t)
    assert ("tools dir carries no " ++ t) (not ex)
  withFailingToolPath $
    bracket mintSourceDir removeDirectoryRecursive $ \srcDir -> do
      let srcHs = srcDir </> "Main.hs"
          spec = PureSourceToJarSpec
            { pstjFrontendExe = ".build/boot-archive/frontend/bin/ghc-jvm-frontend"
            , pstjFrontendToolsDir = toolsDir
            , pstjBootArchiveJar = ".build/boot-archive/boot-archive.jar"
            , pstjRtsClassesDir = ".build/jvm/rts"
            , pstjBcprovJar = ".build/deps/bcprov-jdk18on-1.83.jar"
            , pstjNativeDir = Just ".build/boot-archive/native"
            , pstjLicensesDir = Just ".build/boot-archive/licenses"
            , pstjDocHash = helloDocHash
            , pstjSrcHash = helloSrcHash
            }
      writeFile srcHs freshGreeting
      jar1 <- expectRightIO "fresh source compiles" (compileSourceToJarPureBytes spec srcHs)
      jar2 <- expectRightIO "fresh source recompiles" (compileSourceToJarPureBytes spec srcHs)
      assert "fresh source compilation is deterministic" (jar1 == jar2)
      let outFresh = dir </> "HelloFromSourcePure.jar"
      BS.writeFile outFresh jar1
      putStrLn ("ClassFileWriterCheck: wrote " ++ outFresh)
      testInMemoryAstHandoff spec jar1
      writeFile srcHs changedGreeting
      jarChanged <- expectRightIO "changed greeting compiles" (compileSourceToJarPureBytes spec srcHs)
      assert "changed greeting uses fresh source" (jarChanged /= jar1)
      let outChanged = dir </> "HelloChangedFromSourcePure.jar"
      BS.writeFile outChanged jarChanged
      putStrLn ("ClassFileWriterCheck: wrote " ++ outChanged)
      expectLeft "missing source refuses" =<< compileSourceToJarPureBytes spec (srcDir </> "Missing.hs")
      tmp <- getTemporaryDirectory
      stagesBefore <- stagedDirs tmp
      writeFile srcHs "module Main where\nthis is not haskell {{{\n"
      badResult <- compileSourceToJarPureBytes spec srcHs
      badMsg <- case badResult of
        Left why -> pure why
        Right _ -> ioError (userError "negative control passed unexpectedly: invalid Haskell refuses")
      assert "invalid Haskell reports frontend failure"
        ("pure source-to-jar: frontend failed:" `isPrefixOf` badMsg)
      stagesAfter <- stagedDirs tmp
      assert "failed compilation cleans up staging" (stagesAfter == stagesBefore)
  where
    expectRightIO label action = action >>= expectRight label
    stagedDirs parent = do
      names <- listDirectory parent
      pure (sort (filter ("ghc-jvm-pure-src-stage" `isPrefixOf`) names))

-- | Direct in-memory @AstDoc -> PackagedEnvelope -> JarBytes@ handoff
-- and warm boot-archive cache equivalence (Goal 0032 H1/H3 & Goal 0034
-- H2): prove that 'preloadBootCache' plus 'compileAstDocInMemoryPureBytes'
-- and 'assembleExecutableJarPrunedCachedBytes' produce @.jar@ bytes
-- 100% byte-identical to 'compileSourceToJarPureBytes' and
-- 'assembleExecutableJarPrunedBytes' with zero intermediate
-- @.jstg.json@ or @.env.json@ staging files.
testInMemoryAstHandoff :: PureSourceToJarSpec -> BS.ByteString -> IO ()
testInMemoryAstHandoff spec expectedSourceJar = do
  cacheResult <- preloadBootCache
    (pstjBootArchiveJar spec)
    (Just ".build/boot-archive/boot-links-stored.jar")
    (pstjBcprovJar spec)
    (pstjRtsClassesDir spec)
    (pstjNativeDir spec)
    (pstjLicensesDir spec)
  cache <- expectRight "preloadBootCache succeeds" cacheResult
  assert "preloaded boot cache carries >200 boot entries"
    (length (pbcBootEntries cache) > 200)
  assert "preloaded boot cache carries >200 stored link entries"
    (length (pbcStoredLinks cache) > 200)
  doc <- readHelloDoc
  tmp <- getTemporaryDirectory
  beforeNames <- listDirectory tmp
  let stagesBefore = sort (filter ("ghc-jvm-pure-src-stage" `isPrefixOf`) beforeNames)
  inMemCached <- expectRight "compileAstDocInMemoryPureBytes (cached)"
    =<< compileAstDocInMemoryPureBytes spec (Just cache) doc
  inMemUncached <- expectRight "compileAstDocInMemoryPureBytes (uncached)"
    =<< compileAstDocInMemoryPureBytes spec Nothing doc
  afterNames <- listDirectory tmp
  let stagesAfter = sort (filter ("ghc-jvm-pure-src-stage" `isPrefixOf`) afterNames)
  assert "in-memory AstDoc handoff creates zero staging directories"
    (stagesAfter == stagesBefore)
  assert "in-memory cached JAR matches uncached JAR byte-for-byte"
    (inMemCached == inMemUncached)
  assert "in-memory AstDoc handoff matches compileSourceToJarPureBytes byte-for-byte"
    (inMemCached == expectedSourceJar)
  env <- helloEnvelope
  let execSpec = ExecutableJarSpec
        { ejsBootArchiveJar = pstjBootArchiveJar spec
        , ejsEnvelopes = [env]
        , ejsEntryModuleName = "Main"
        , ejsEntrySymbol = "main"
        , ejsRtsClassesDir = pstjRtsClassesDir spec
        , ejsBcprovJar = pstjBcprovJar spec
        , ejsNativeDir = pstjNativeDir spec
        , ejsLicensesDir = pstjLicensesDir spec
        }
  unprunedCached <- expectRight "assembleExecutableJarCachedBytes"
    (assembleExecutableJarCachedBytes cache execSpec)
  assert "cached unpruned assembly is byte-identical to compileSourceToJarPureBytes"
    (unprunedCached == expectedSourceJar)
  bracket mintSourceDir removeDirectoryRecursive $ \synthDir -> do
    helperRows <- expectRight "pureHelperEnv packages" (packageEnvelope pureHelperEnv)
    let toStoredRaw (p, b) = ZipEntryRaw p 0 (crc32 b) (fromIntegral (BS.length b)) b
        synthBootRaws = map toStoredRaw helperRows
        synthLinkRaws = [toStoredRaw (p, b) | (p, b) <- helperRows, ".link.json" `isSuffixOf` p]
    synthBootBytes <- expectRight "synth boot jar writes" (writeJarRaw synthBootRaws)
    synthLinksBytes <- expectRight "synth boot links jar writes" (writeJarRaw synthLinkRaws)
    let synthBootJar = synthDir </> "synth-boot.jar"
        synthLinksJar = synthDir </> "synth-boot-links.jar"
    BS.writeFile synthBootJar synthBootBytes
    BS.writeFile synthLinksJar synthLinksBytes
    synthCacheRes <- preloadBootCache
      synthBootJar
      (Just synthLinksJar)
      (pstjBcprovJar spec)
      (pstjRtsClassesDir spec)
      (pstjNativeDir spec)
      (pstjLicensesDir spec)
    synthCache <- expectRight "synth preloadBootCache succeeds" synthCacheRes
    assert "synth preloaded boot cache parses link values"
      (length (pbcStoredLinkVals synthCache) == 1)
    let mainRootIdent = LM.Identity "binding" "main" ":Main" "main" "v" Nothing Nothing
        synthMainEnv = pureMainEnv
          { peModule = "Main"
          , peOwner = "hs/main/Main"
          , peMethods = [pureMainEntry { fmOwner = "hs/main/Main", fmBinding = mainRootIdent }]
          , peBindings =
            [ LM.Binding
                mainRootIdent
                [pureStepIdent]
                LM.KindFunction
                (Just 0)
                (Just 1)
                (Just ["int"])
                (Just ["int"])
                Nothing
                Nothing
            ]
          , peEntry = Just ("Main", mainRootIdent, 0)
          }
        synthExecSpec = ExecutableJarSpec
          { ejsBootArchiveJar = synthBootJar
          , ejsEnvelopes = [synthMainEnv]
          , ejsEntryModuleName = "Main"
          , ejsEntrySymbol = "main"
          , ejsRtsClassesDir = pstjRtsClassesDir spec
          , ejsBcprovJar = pstjBcprovJar spec
          , ejsNativeDir = pstjNativeDir spec
          , ejsLicensesDir = pstjLicensesDir spec
          }
    prunedDisk <- expectRight "assembleExecutableJarPrunedBytes"
      =<< assembleExecutableJarPrunedBytes synthLinksJar synthExecSpec
    prunedCached <- expectRight "assembleExecutableJarPrunedCachedBytes"
      (assembleExecutableJarPrunedCachedBytes synthCache synthExecSpec)
    assert "cached pruned assembly is byte-identical to disk pruned assembly"
      (prunedCached == prunedDisk)

-- Note [B3 Narrowed Daemon Exceptions]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The daemon-client 'try' sites below catch only 'IOException'
-- (See Note [B3 Narrowed Daemon Exceptions]): 'runBoundCli' fails
-- exclusively via 'ioError'/'userError' (an 'IOException') or the
-- narrowed 'IOException' spawn guard, so a broad 'SomeException'
-- catch would mask async and logic failures. Narrowing keeps the
-- -Werror build honest and preserves the fail-closed 'ioError'
-- behaviour on every caught path.
-- | Run one CLI invocation, refusing non-zero exits.
runBoundCli :: FilePath -> FilePath -> [String] -> IO ()
runBoundCli cliExe cwd args = do
  let cp = (Process.proc cliExe args)
        { Process.cwd = Just cwd
        , Process.close_fds = True
        }
  result <- try (Process.readCreateProcessWithExitCode cp "") ::
    IO (Either IOException (ExitCode, String, String))
  case result of
    Left err -> ioError (userError ("bound CLI spawn failed: " ++ show err))
    Right (exitCode, _stdoutText, stderrText) -> case exitCode of
      ExitSuccess -> pure ()
      _ -> ioError (userError ("bound CLI failed: " ++ stderrText))

-- | Bound-corpus CLI leg (Goal 0030 Phase 14): drive the built
-- @jvm-unknown-java25-ghc@ binary under failing tool shims over the
-- fresh greeting (plain and pruned), the changed greeting, the
-- parked stdin-wakeup fixture and the two-module catch-stm fixture.
testPureBoundCorpusAndCli :: FilePath -> IO ()
testPureBoundCorpusAndCli dir = do
  cliResult <- try (makeAbsolute ".build/native-cli/bin/jvm-unknown-java25-ghc") ::
    IO (Either IOException FilePath)
  cliExe <- case cliResult of
    Left err -> ioError (userError ("cannot resolve CLI path: " ++ show err))
    Right path -> pure path
  withFailingToolPath $
    bracket mintSourceDir removeDirectoryRecursive $ \srcDir -> do
      let srcHs = srcDir </> "Main.hs"
          defaultJar = srcDir </> "Main.jar"
      writeFile srcHs freshGreeting
      runBoundCli cliExe srcDir [srcHs]
      defaultExists <- doesFileExist defaultJar
      assert "CLI default output Main.jar is created" defaultExists
      cliBytes <- BS.readFile defaultJar
      let outCli = dir </> "HelloCliPure.jar"
      BS.writeFile outCli cliBytes
      putStrLn ("ClassFileWriterCheck: wrote " ++ outCli)
      let outPruned = dir </> "HelloPrunedPure.jar"
      runBoundCli cliExe srcDir ["--prune", "-o", outPruned, srcHs]
      prunedExists <- doesFileExist outPruned
      assert "CLI pruned output is created" prunedExists
      prunedBytes <- BS.readFile outPruned
      unprunedBytes <- BS.readFile outCli
      -- Whole-program metadata pruning drops unreachable boot
      -- bindings: the pruned link payloads (uncompressed
      -- @.link.json@ bytes) are far smaller than the unpruned ones
      -- (47M to 3.5M for the Hello greeting). The jar file itself is
      -- larger when pruned links travel STORED while unpruned boot
      -- links travel DEFLATED, so the file-size comparison cannot
      -- measure pruning; the link-payload comparison below measures
      -- exactly what the parenthetical claims.
      prunedEntries <- case readZipEntriesRaw prunedBytes of
        Left why -> ioError (userError ("pruned jar unreadable: " ++ why))
        Right entries -> pure entries
      unprunedEntries <- case readZipEntriesRaw unprunedBytes of
        Left why -> ioError (userError ("unpruned jar unreadable: " ++ why))
        Right entries -> pure entries
      let linkUncomp entries =
            sum [fromIntegral (zerUncompSize entry) :: Integer | entry <- entries, ".link.json" `isSuffixOf` zerPath entry]
          prunedLinkTotal = linkUncomp prunedEntries
          unprunedLinkTotal = linkUncomp unprunedEntries
      assert "pruned links drop unreachable boot bindings"
        (prunedLinkTotal < unprunedLinkTotal)
      writeFile srcHs changedGreeting
      runBoundCli cliExe srcDir [srcHs]
      changedBytes <- BS.readFile defaultJar
      assert "changed greeting uses fresh source" (changedBytes /= cliBytes)
      let outChanged = dir </> "HelloChangedCliPure.jar"
      BS.writeFile outChanged changedBytes
      putStrLn ("ClassFileWriterCheck: wrote " ++ outChanged)
      parkedResult <- try (makeAbsolute "tests/e2e/fixtures/source-to-jar-demo/stdin-wakeup/Main.hs") ::
        IO (Either IOException FilePath)
      parkedSrc <- case parkedResult of
        Left err -> ioError (userError ("cannot resolve parked source: " ++ show err))
        Right path -> pure path
      let outParked = dir </> "ParkedPure.jar"
      runBoundCli cliExe srcDir ["-o", outParked, parkedSrc]
      parkedExists <- doesFileExist outParked
      assert "CLI parked output is created" parkedExists
      putStrLn ("ClassFileWriterCheck: wrote " ++ outParked)
      includeResult <- try (makeAbsolute "tests/primops/fixtures/catch-stm") ::
        IO (Either IOException FilePath)
      includeDir <- case includeResult of
        Left err -> ioError (userError ("cannot resolve catch-stm include: " ++ show err))
        Right path -> pure path
      entryResult <- try (makeAbsolute "tests/primops/fixtures/catch-stm/CatchStmEntry.hs") ::
        IO (Either IOException FilePath)
      entrySrc <- case entryResult of
        Left err -> ioError (userError ("cannot resolve catch-stm entry: " ++ show err))
        Right path -> pure path
      mainResult <- try (makeAbsolute "tests/primops/fixtures/catch-stm/CatchStmNativeMain.hs") ::
        IO (Either IOException FilePath)
      catchMain <- case mainResult of
        Left err -> ioError (userError ("cannot resolve catch-stm main: " ++ show err))
        Right path -> pure path
      let outCatch = dir </> "CatchStmPure.jar"
      runBoundCli cliExe srcDir ["-i" ++ includeDir, "-o", outCatch, entrySrc, catchMain]
      catchExists <- doesFileExist outCatch
      assert "CLI catch-stm output is created" catchExists
      putStrLn ("ClassFileWriterCheck: wrote " ++ outCatch)
      let cgrunSrc = "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/testsuite/tests/codeGen/should_run/cgrun001.hs"
      cgrunSrcExists <- doesFileExist cgrunSrc
      assert "pinned cgrun001 source exists" cgrunSrcExists
      let outCgrun = dir </> "Cgrun001Pure.jar"
      runBoundCli cliExe srcDir ["-O0", "-o", outCgrun, cgrunSrc]
      cgrunExists <- doesFileExist outCgrun
      assert "CLI cgrun001 -O0 output is created" cgrunExists
      putStrLn ("ClassFileWriterCheck: wrote " ++ outCgrun)
      rawToolsCli <- readFile ".build/boot-archive/frontend-tools-path.txt"
      rawShaCli <- readFile ".build/boot-archive/sha256sum-path.txt"
      let goodEnvelopeSpec = PureEnvelopeToJarSpec
            { petjFrontendExe = ".build/boot-archive/frontend/bin/ghc-jvm-frontend"
            , petjFrontendToolsDir = trim rawToolsCli
            , petjModuleEnvelopeExe = ".build/boot-archive/module-envelope"
            , petjSha256SumExe = trim rawShaCli
            , petjBootArchiveJar = ".build/boot-archive/boot-archive.jar"
            , petjBootLinksStoredJar = Just ".build/boot-archive/boot-links-stored.jar"
            , petjRtsClassesDir = ".build/jvm/rts"
            , petjBcprovJar = ".build/deps/bcprov-jdk18on-1.83.jar"
            , petjNativeDir = Just ".build/boot-archive/native"
            , petjLicensesDir = Just ".build/boot-archive/licenses"
            , petjPrune = False
            , petjIncludeDirs = []
            , petjOptLevel = "-O1"
            , petjExtraFrontendArgs = []
            }
          badEnvelopeSpec = goodEnvelopeSpec { petjOptLevel = "-O3" }
      badFirst <- compileSourcesViaModuleEnvelopePureBytes badEnvelopeSpec [cgrunSrc]
      badSecond <- compileSourcesViaModuleEnvelopePureBytes badEnvelopeSpec [cgrunSrc]
      case (badFirst, badSecond) of
        (Left why1, Left why2) -> do
          assert "unsupported optimization flag is refused"
            ("pure envelope-to-jar: unsupported optimization flag: " `isPrefixOf` why1)
          assert "unsupported optimization refusal is deterministic" (why1 == why2)
        _ -> ioError (userError "negative control passed unexpectedly: -O3 refuses")
      catchBytes <- BS.readFile outCatch
      testJstgRoundTripAndPipeCli dir cliExe includeDir entrySrc catchMain cliBytes prunedBytes catchBytes

-- | Run one CLI invocation capturing stdout, refusing non-zero exits.
runCliCapture :: FilePath -> FilePath -> [String] -> IO BS.ByteString
runCliCapture cliExe cwd args = do
  let cp = (Process.proc cliExe args)
        { Process.cwd = Just cwd
        , Process.close_fds = True
        , Process.std_out = Process.CreatePipe
        , Process.std_err = Process.CreatePipe
        }
  (mbHin, mbHout, mbHerr, ph) <- Process.createProcess cp
  case (mbHin, mbHout, mbHerr) of
    (_, Just hout, Just herr) -> do
      out <- BS.hGetContents hout
      errText <- hGetContents herr
      _ <- evaluate (BS.length out)
      _ <- evaluate (length errText)
      code <- Process.waitForProcess ph
      case code of
        ExitSuccess -> pure out
        _ -> ioError (userError ("bound CLI failed: " ++ errText))
    _ -> ioError (userError "bound CLI pipes unavailable")

-- | Run one CLI invocation feeding stdin bytes, refusing non-zero exits.
runCliWithStdin :: FilePath -> FilePath -> BS.ByteString -> [String] -> IO ()
runCliWithStdin cliExe cwd stdinBytes args = do
  let cp = (Process.proc cliExe args)
        { Process.cwd = Just cwd
        , Process.close_fds = True
        , Process.std_in = Process.CreatePipe
        , Process.std_err = Process.CreatePipe
        }
  (mbHin, _, mbHerr, ph) <- Process.createProcess cp
  case (mbHin, mbHerr) of
    (Just hin, Just herr) -> do
      BS.hPut hin stdinBytes
      hClose hin
      errText <- hGetContents herr
      _ <- evaluate (length errText)
      code <- Process.waitForProcess ph
      case code of
        ExitSuccess -> pure ()
        _ -> ioError (userError ("bound CLI failed: " ++ errText))
    _ -> ioError (userError "bound CLI pipes unavailable")

-- | Run one CLI invocation that must fail, returning its stderr.
runCliExpectFail :: FilePath -> FilePath -> Maybe BS.ByteString -> [String] -> IO String
runCliExpectFail cliExe cwd mStdin args = do
  let cp = (Process.proc cliExe args)
        { Process.cwd = Just cwd
        , Process.close_fds = True
        , Process.std_in = Process.CreatePipe
        , Process.std_err = Process.CreatePipe
        }
  (mbHin, _, mbHerr, ph) <- Process.createProcess cp
  case (mbHin, mbHerr) of
    (Just hin, Just herr) -> do
      case mStdin of
        Just stdinBytes -> BS.hPut hin stdinBytes
        Nothing -> pure ()
      hClose hin
      errText <- hGetContents herr
      _ <- evaluate (length errText)
      code <- Process.waitForProcess ph
      case code of
        ExitSuccess -> ioError (userError "negative control passed unexpectedly: malformed JSTG accepted")
        _ -> pure errText
    _ -> ioError (userError "bound CLI pipes unavailable")

-- | Replace every occurrence of @needle@ with @repl@ (Fable test
-- helper: rewrites the valid @Main@ JSTG module name to evil names).
replaceAll :: String -> String -> String -> String
replaceAll [] _ hay = hay
replaceAll _ _ [] = []
replaceAll needle repl hay@(c : cs)
  | needle `isPrefixOf` hay = repl ++ replaceAll needle repl (drop (length needle) hay)
  | otherwise = c : replaceAll needle repl cs

-- | JSTG round-trip and pipe CLI legs (Goal 0032): @--jstg-out
-- \<dir\>@ plus @.jstg.json@ file round-trip, the UNIX pipe
-- (@--jstg-out - \| jvm-unknown-java25-ghc -o ... -@) plain and
-- pruned, the multi-module catch-stm pipe, @-ddump-jstg@, the
-- malformed @.jstg.json@ / stdin negative controls, the Fable B1
-- path-traversal and absolute-path module name refusals, the Fable B2
-- library-only @--jstg-out@ plus mixed @.hs@ + @.jstg.json@
-- compilation, and the duplicate-module, missing-@Main@, empty /
-- truncated stdin, @.jstg@ extension and default-output naming checks.
testJstgRoundTripAndPipeCli
  :: FilePath -> FilePath -> FilePath -> FilePath -> FilePath
  -> BS.ByteString -> BS.ByteString -> BS.ByteString -> IO ()
testJstgRoundTripAndPipeCli dir cliExe includeDir entrySrc catchMain cliBytes prunedBytes catchBytes =
  bracket mintSourceDir removeDirectoryRecursive $ \work -> do
    let srcHs = work </> "Main.hs"
    writeFile srcHs freshGreeting
    let jstgDir = work </> "jstg-out"
        defaultJar = work </> "Main.jar"
        fromFileJar = dir </> "HelloFromJstgFilePure.jar"
    runBoundCli cliExe work ["--jstg-out", jstgDir, srcHs]
    jstgExists <- doesFileExist (jstgDir </> "Main.jstg.json")
    assert "jstg-out dir emits Main.jstg.json" jstgExists
    defaultAbsent <- fmap not (doesFileExist defaultJar)
    assert "jstg-out-only mode writes no default Main.jar" defaultAbsent
    runBoundCli cliExe work ["-o", fromFileJar, jstgDir </> "Main.jstg.json"]
    fromFileBytes <- BS.readFile fromFileJar
    assert "jstg file round-trip is byte-identical" (fromFileBytes == cliBytes)
    putStrLn ("ClassFileWriterCheck: wrote " ++ fromFileJar)
    piped <- runCliCapture cliExe work ["--jstg-out", "-", srcHs]
    assert "jstg-out - emits nonempty stdout" (not (BS.null piped))
    defaultAbsent2 <- fmap not (doesFileExist defaultJar)
    assert "jstg-out - mode writes no default Main.jar" defaultAbsent2
    let fromPipeJar = dir </> "HelloFromPipePure.jar"
    runCliWithStdin cliExe work piped ["-o", fromPipeJar, "-"]
    fromPipeBytes <- BS.readFile fromPipeJar
    assert "piped JSTG round-trip is byte-identical" (fromPipeBytes == cliBytes)
    putStrLn ("ClassFileWriterCheck: wrote " ++ fromPipeJar)
    let fromPipePrunedJar = dir </> "HelloFromPipePrunedPure.jar"
    runCliWithStdin cliExe work piped ["--prune", "-o", fromPipePrunedJar, "-"]
    fromPipePrunedBytes <- BS.readFile fromPipePrunedJar
    assert "piped pruned JSTG round-trip is byte-identical" (fromPipePrunedBytes == prunedBytes)
    putStrLn ("ClassFileWriterCheck: wrote " ++ fromPipePrunedJar)
    catchPiped <- runCliCapture cliExe work ["-i" ++ includeDir, "--jstg-out", "-", entrySrc, catchMain]
    assert "multi-module jstg-out - emits nonempty stdout" (not (BS.null catchPiped))
    let catchFromPipeJar = dir </> "CatchStmFromPipePure.jar"
    runCliWithStdin cliExe work catchPiped ["-o", catchFromPipeJar, "-"]
    catchFromPipeBytes <- BS.readFile catchFromPipeJar
    assert "multi-module piped JSTG round-trip is byte-identical" (catchFromPipeBytes == catchBytes)
    putStrLn ("ClassFileWriterCheck: wrote " ++ catchFromPipeJar)
    let dumpJar = work </> "Dump.jar"
    runBoundCli cliExe work ["-ddump-jstg", "-o", dumpJar, srcHs]
    dumpBytes <- BS.readFile dumpJar
    assert "ddump jar matches direct compilation" (dumpBytes == cliBytes)
    dumpJstgExists <- doesFileExist (work </> "Main.jstg.json")
    assert "ddump writes Main.jstg.json alongside the jar" dumpJstgExists
    let outDump = dir </> "HelloDumpPure.jar"
    BS.writeFile outDump dumpBytes
    putStrLn ("ClassFileWriterCheck: wrote " ++ outDump)
    let badJstg = work </> "Bad.jstg.json"
    writeFile badJstg "{not valid json"
    badErr <- runCliExpectFail cliExe work Nothing ["-o", work </> "Bad.jar", badJstg]
    assert "malformed jstg file refusal names jstg-to-jar" ("pure jstg-to-jar:" `isInfixOf` badErr)
    let badStdin = BS.pack (map (fromIntegral . ord) "{\"schema\": \"wrong\"}")
    badStdinErr <- runCliExpectFail cliExe work (Just badStdin) ["-o", work </> "Bad2.jar", "-"]
    assert "malformed stdin refusal names jstg-to-jar" ("pure jstg-to-jar:" `isInfixOf` badStdinErr)
    -- Fable B1: path-traversal and absolute-path module names refuse
    -- before any file path is constructed or written.
    let stdoutStr = map (chr . fromIntegral) (BS.unpack piped)
        evilEscaped = replaceAll "\"name\":\"Main\"" "\"name\":\"../Escaped\""
          (replaceAll "\"name\": \"Main\"" "\"name\": \"../Escaped\"" stdoutStr)
        evilAbs = replaceAll "\"name\":\"Main\"" "\"name\":\"/tmp/AbsLeak\""
          (replaceAll "\"name\": \"Main\"" "\"name\": \"/tmp/AbsLeak\"" stdoutStr)
        packStr = BS.pack . map (fromIntegral . ord)
    assert "evil fixtures actually rewrite the module name"
      (evilEscaped /= stdoutStr && evilAbs /= stdoutStr)
    tmpDir <- getTemporaryDirectory
    evilErr1 <- runCliExpectFail cliExe work (Just (packStr evilEscaped)) ["-o", work </> "Bad.jar", "-"]
    assert "traversal module refusal names invalid module name"
      ("invalid module name" `isInfixOf` evilErr1)
    evilErr2 <- runCliExpectFail cliExe work (Just (packStr evilAbs)) ["-o", work </> "Bad2.jar", "-"]
    assert "absolute module refusal names invalid module name"
      ("invalid module name" `isInfixOf` evilErr2)
    let evilDir = work </> "evil-jstg-out"
    evilErr3 <- runCliExpectFail cliExe work (Just (packStr evilEscaped)) ["--jstg-out", evilDir, "-"]
    assert "jstg-out traversal refusal names invalid module name"
      ("invalid module name" `isInfixOf` evilErr3)
    escapedInWork <- doesFileExist (work </> "Escaped.jstg.json")
    assert "no Escaped.jstg.json escapes into the work dir" (not escapedInWork)
    escapedInTmp <- doesFileExist (tmpDir </> "Escaped.jstg.json")
    assert "no ../Escaped.jstg.json escapes into the temp dir" (not escapedInTmp)
    absLeakJson <- doesFileExist "/tmp/AbsLeak.jstg.json"
    assert "no /tmp/AbsLeak.jstg.json is written" (not absLeakJson)
    absLeakHs <- doesFileExist "/tmp/AbsLeak.hs"
    assert "no /tmp/AbsLeak.hs is written" (not absLeakHs)
    -- Fable B2: library-only --jstg-out succeeds for a non-Main helper
    -- module, and mixed .hs + .jstg.json compilation is byte-identical
    -- to the full .hs compilation.
    entryOnly <- runCliCapture cliExe work ["--jstg-out", "-", entrySrc]
    assert "library-only jstg-out emits nonempty stdout" (not (BS.null entryOnly))
    let entryOnlyStr = map (chr . fromIntegral) (BS.unpack entryOnly)
    assert "library-only jstg-out emits CatchStmEntry"
      ("CatchStmEntry" `isInfixOf` entryOnlyStr)
    let mixDir = work </> "jstg-mix"
    runBoundCli cliExe work ["-i" ++ includeDir, "--jstg-out", mixDir, entrySrc, catchMain]
    mixEntryExists <- doesFileExist (mixDir </> "CatchStmEntry.jstg.json")
    assert "mixed emit writes CatchStmEntry.jstg.json" mixEntryExists
    mixMainExists <- doesFileExist (mixDir </> "Main.jstg.json")
    assert "mixed emit writes Main.jstg.json" mixMainExists
    let mixedJar = dir </> "CatchStmMixedPure.jar"
    runBoundCli cliExe work ["-o", mixedJar, entrySrc, mixDir </> "Main.jstg.json"]
    mixedBytes <- BS.readFile mixedJar
    assert "mixed .hs + .jstg.json is byte-identical" (mixedBytes == catchBytes)
    putStrLn ("ClassFileWriterCheck: wrote " ++ mixedJar)
    -- Duplicate module, missing Main, empty and truncated stdin.
    dupErr <- runCliExpectFail cliExe work (Just (piped <> piped)) ["-o", work </> "Dup.jar", "-"]
    assert "duplicate module refusal" ("duplicate module" `isInfixOf` dupErr)
    noMainErr <- runCliExpectFail cliExe work (Just entryOnly) ["-o", work </> "NoMain.jar", "-"]
    assert "missing Main refusal names entry module Main is missing"
      ("entry module Main is missing" `isInfixOf` noMainErr)
    emptyErr <- runCliExpectFail cliExe work (Just BS.empty) ["-o", work </> "Trunc.jar", "-"]
    assert "empty stdin refusal names jstg-to-jar" ("pure jstg-to-jar:" `isInfixOf` emptyErr)
    let truncBytes = packStr "{\"schema\":"
    truncErr1 <- runCliExpectFail cliExe work (Just truncBytes) ["-o", work </> "Trunc.jar", "-"]
    assert "truncated stdin refusal names jstg-to-jar" ("pure jstg-to-jar:" `isInfixOf` truncErr1)
    truncErr2 <- runCliExpectFail cliExe work (Just truncBytes) ["-o", work </> "Trunc.jar", "-"]
    assert "truncated refusal is deterministic" (truncErr1 == truncErr2)
    -- .jstg extension and default output naming.
    BS.writeFile (work </> "Foo.jstg") piped
    runBoundCli cliExe work [work </> "Foo.jstg"]
    fooBytes <- BS.readFile (work </> "Foo.jar")
    assert ".jstg default output is byte-identical" (fooBytes == cliBytes)
    BS.writeFile (work </> "Bar.jstg.json") piped
    runBoundCli cliExe work [work </> "Bar.jstg.json"]
    barBytes <- BS.readFile (work </> "Bar.jar")
    assert ".jstg.json default output is byte-identical" (barBytes == cliBytes)
    bracket mintSourceDir removeDirectoryRecursive $ \pipeWork -> do
      runCliWithStdin cliExe pipeWork piped ["-"]
      stdinJarExists <- doesFileExist (pipeWork </> "Main.jar")
      assert "stdin default output Main.jar is created" stdinJarExists
      stdinJarBytes <- BS.readFile (pipeWork </> "Main.jar")
      assert "stdin default output is byte-identical" (stdinJarBytes == cliBytes)
    testZeroPythonNativeGhcdDaemon dir cliExe cliBytes

-- | Zero-Python native Haskell/C @ghcd@ daemon and thin @ghc@ client
-- check (Goal 0034 Stage B, @INV-COMP-006@): runs inside
-- 'withFailingToolPath' (where @python@, @python3@, @java@, @javac@
-- and @jar@ on @PATH@ are failing shims), auto-spawns the native
-- @jvm-unknown-java25-ghc@ daemon (@--daemon --socket \<sock\>
-- --daemon-cores 2@) on a cold socket, fires 6 concurrent client
-- processes with nested @-j8@ flags, verifies all 6 succeed and emit
-- @.jar@ files byte-identical to @--no-daemon@, inspects
-- @--daemon-status@ (@peak_active_jobs <= 2@, @completed_jobs >= 6@,
-- @cache_hits >= 6@, @warm_boot_entries > 200@), verifies piped stdin
-- compilation through the daemon, and stops the daemon cleanly with
-- @--daemon-stop@.
testZeroPythonNativeGhcdDaemon :: FilePath -> FilePath -> BS.ByteString -> IO ()
testZeroPythonNativeGhcdDaemon dir cliExe cliBytes = do
  assert "normalizeDaemonArgv strips nested -j/--jobs/-jsem and daemon flags"
    (normalizeDaemonArgv
      [ "--daemon"
      , "--socket", "/tmp/ghcd.sock"
      , "--daemon-cores", "2"
      , "--idle-timeout-ms=5000"
      , "-j8"
      , "-j", "4"
      , "--jobs", "16"
      , "--jobs=32"
      , "-jsem", "semA"
      , "-jsem=semB"
      , "-O1"
      , "Main.hs"
      ] == ["-O1", "Main.hs"])
  bracket mintSourceDir removeDirectoryRecursive $ \work -> do
    let sockPath = work </> "ghcd.sock"
        srcHs = work </> "Main.hs"
    writeFile srcHs freshGreeting
    let stopDaemon = do
          -- See Note [B3 Narrowed Daemon Exceptions].
          _ <- try (runBoundCli cliExe work ["--daemon-stop", "--socket", sockPath])
            :: IO (Either IOException ())
          pure ()
    (`finally` stopDaemon) $ do
      let indices = [1 .. 6] :: [Int]
      mvars <- forM indices $ \i -> do
        mv <- newEmptyMVar
        let outJar = work </> ("Out" ++ show i ++ ".jar")
        _ <- forkIO $ do
          -- See Note [B3 Narrowed Daemon Exceptions].
          res <- try (runBoundCli cliExe work
            [ "--daemon"
            , "--socket", sockPath
            , "--daemon-cores", "2"
            , "-j8"
            , "-o", outJar
            , srcHs
            ]) :: IO (Either IOException ())
          putMVar mv (i, outJar, res)
        pure mv
      results <- forM mvars takeMVar
      forM_ results $ \(i, outJar, res) -> do
        case res of
          Left ex -> ioError (userError ("daemon client " ++ show i ++ " failed: " ++ show ex))
          Right () -> do
            exists <- doesFileExist outJar
            assert ("daemon client " ++ show i ++ " wrote jar") exists
            jarBytes <- BS.readFile outJar
            assert ("daemon client " ++ show i ++ " jar is byte-identical to --no-daemon")
              (jarBytes == cliBytes)
      statusBytes <- runCliCapture cliExe work ["--daemon-status", "--socket", sockPath]
      let statusText = trim (map (chr . fromIntegral) (BS.unpack statusBytes))
      statusVal <- expectRight "daemon status JSON parses" (LM.parseCanonical statusText)
      statusMap <- case statusVal of
        LM.JObj m -> pure m
        _ -> ioError (userError ("daemon status is not a JSON object: " ++ statusText))
      let lookupInt key = case lookup key statusMap of
            Just (LM.JNum n) -> pure n
            _ -> ioError (userError ("missing integer key " ++ key ++ " in daemon status: " ++ statusText))
      assert "daemon status reports ok"
        (lookup "status" statusMap == Just (LM.JStr "ok"))
      maxJobs <- lookupInt "max_jobs"
      peakActive <- lookupInt "peak_active_jobs"
      completedJobs <- lookupInt "completed_jobs"
      cacheHits <- lookupInt "cache_hits"
      warmEntries <- lookupInt "warm_boot_entries"
      assert "daemon max_jobs is 2" (maxJobs == 2)
      assert "daemon peak_active_jobs respects K=2 bound (Goal 0034 H3)"
        (peakActive >= 1 && peakActive <= 2)
      assert "daemon completed_jobs >= 6" (completedJobs >= 6)
      assert "daemon cache_hits >= 6 (Goal 0034 H2 warm boot cache)" (cacheHits >= 6)
      assert "daemon warm_boot_entries > 200 (Goal 0034 H2)" (warmEntries > 200)
      piped <- runCliCapture cliExe work
        ["--daemon", "--socket", sockPath, "--jstg-out", "-", srcHs]
      assert "daemon --jstg-out - emits nonempty stdout" (not (BS.null piped))
      let outDaemonPipe = dir </> "HelloFromDaemonPipePure.jar"
      runCliWithStdin cliExe work piped
        ["--daemon", "--socket", sockPath, "-o", outDaemonPipe, "-"]
      daemonPipeBytes <- BS.readFile outDaemonPipe
      assert "daemon piped stdin compilation is byte-identical"
        (daemonPipeBytes == cliBytes)
      putStrLn ("ClassFileWriterCheck: wrote " ++ outDaemonPipe)
      runBoundCli cliExe work ["--daemon-stop", "--socket", sockPath]
      statusAfterStop <- runCliExpectFail cliExe work Nothing
        ["--daemon-status", "--socket", sockPath]
      assert "daemon status fails after stop"
        ("daemon is not running" `isInfixOf` statusAfterStop)

runChecks :: IO ()
runChecks = do
  bytes <- sampleBytes
  cls <- parseOrDie bytes
  checkStructure cls
  checkDeterminism
  checkNegatives
  checkDescriptors
  checkLocals
  checkNewArrays
  checkControlFlow
  checkLongShifts
  checkGotoElision
  checkSameFrame
  checkSameFrameBoundary
  checkUninitGotoElision
  checkScaling
  checkRich
  checkModule
  checkJar
  checkJarRaw
  checkEnvelopePackager
  checkSrcLocNormalize
  checkGeneralEnvelopeSrcLocParity
  checkAlgDefaultOnlySkipsConCheckcast
  checkStockHcFhpcRefused
  checkStockHcStderrPassthrough
  checkLinkingContract
  checkPureJvmKernels
  checkPureJvmMultiModule
  checkBootArchiveProbe
  checkRtsSelfCheckGate
  putStrLn "ClassFileWriterCheck: focused checks passed"

-- | Wave 22B linking contract: the shared CafBootstrap / LinkerCondyBootstrap
-- owner+method+descriptor constants and the direct-worker shapes agree with
-- the Java side (Loader allowlist, CafBootstrap.BOOTSTRAP_DESC,
-- LinkerCondyBootstrap.BOOTSTRAP_DESC). Drift refuses here, not at link time.
checkLinkingContract :: IO ()
checkLinkingContract = assert "wave22b linking contract" wave22bLinkingContract

-- ------------------------------------------------- pure JVM backend kernels

-- | Kernel fixture kit: global @test/PureJvm@ identities plus the
-- strict-int @let@ sequencing shared by every kernel below. The
-- scalar fixtures stay inside the backend's integer subset (integer
-- literals, @Int#@ primops, integer and constructor @case@,
-- strict @let@ locals, top-level recursion), so the oracle, the
-- driver pipeline and the JVM emitter must agree on every entry.
-- The two beyond-oracle fixtures (@pjOap@, @pjCatch@) additionally
-- use recursive locals with parameters, a closure-valued
-- application head and @catch#@; the integer oracle must refuse
-- them with pinned reasons while both live runs agree.
pjG :: String -> MstgIdent
pjG name = MstgIdent (Just "test") (Just "PureJvm") "v" name Nothing Nothing

pjL :: String -> Integer -> MstgIdent
pjL name ordNum = MstgIdent Nothing Nothing "v" name Nothing (Just ordNum)

pjIntR, pjLiftedR :: MstgRep
pjIntR = MstgRep "int"
pjLiftedR = MstgRep "lifted"

pjIntB :: String -> Integer -> MstgBinder
pjIntB name ordNum = MstgBinder (pjL name ordNum) [pjIntR] Nothing

pjLiftedB :: String -> Integer -> MstgBinder
pjLiftedB name ordNum = MstgBinder (pjL name ordNum) [pjLiftedR] Nothing

pjLit :: Integer -> MstgArg
pjLit n = MLitArg (NumberLit "int" (show n))

pjIntLit :: Integer -> MstgExpr
pjIntLit n = MLit (NumberLit "int" (show n))

pjLitAlt :: Integer -> MstgAltCon
pjLitAlt n = MLitAlt (NumberLit "int" (show n))

pjOp :: String -> MstgArg -> MstgArg -> MstgExpr
pjOp op x y = MOp (MPrimOp op) [x, y] [pjIntR] Nothing

-- | Strict unboxed sequencing: @case rhs of b { __DEFAULT -> body }@.
pjSeqInt :: MstgExpr -> MstgBinder -> MstgExpr -> MstgExpr
pjSeqInt rhs binder body =
  MCase rhs binder (MPrimAlt pjIntR) [MstgAlt MDefaultAlt [] body]

pjCaseInt :: MstgExpr -> MstgBinder -> [MstgAlt] -> MstgExpr
pjCaseInt scrut binder alts = MCase scrut binder (MPrimAlt pjIntR) alts

pjClosure :: [MstgBinder] -> MstgExpr -> MstgRhs
pjClosure params body =
  MClosure "reentrant" "current" [] params body (Just [pjIntR]) Nothing

-- | Top-level integer function (saturated at every call site).
pjFun :: String -> [MstgBinder] -> MstgExpr -> MstgBind
pjFun name params body =
  MstgBind (MstgBinder (pjG name) [pjIntR] (Just False)) (pjClosure params body)

-- | Top-level lifted function (list-shaped results).
pjFunLifted :: String -> [MstgBinder] -> MstgExpr -> MstgBind
pjFunLifted name params body =
  MstgBind
    (MstgBinder (pjG name) [pjLiftedR] (Just False))
    (MClosure "reentrant" "current" [] params body (Just [pjLiftedR]) Nothing)

-- | Top-level nullary entry.
pjIntEntry :: String -> MstgExpr -> MstgBind
pjIntEntry name body = pjFun name [] body

pjNilC, pjConsC, pjPairC, pjBoxC, pjListT, pjPairT, pjBoxT :: MstgIdent
pjNilC = MstgIdent (Just "test") (Just "PureJvm") "d" "Nil" Nothing Nothing
pjConsC = MstgIdent (Just "test") (Just "PureJvm") "d" "Cons" Nothing Nothing
pjPairC = MstgIdent (Just "test") (Just "PureJvm") "d" "Pair" Nothing Nothing
pjBoxC = MstgIdent (Just "test") (Just "PureJvm") "d" "Box" Nothing Nothing
pjListT = MstgIdent (Just "test") (Just "PureJvm") "t" "List" Nothing Nothing
pjPairT = MstgIdent (Just "test") (Just "PureJvm") "t" "PairT" Nothing Nothing
pjBoxT = MstgIdent (Just "test") (Just "PureJvm") "t" "BoxT" Nothing Nothing

pjTables :: ([MstgDataCon], [MstgTyCon])
pjTables =
  ( [ MstgDataCon pjNilC pjListT 1 0 (FieldReps [])
    , MstgDataCon pjConsC pjListT 2 2 (FieldReps [pjIntR, pjLiftedR])
    , MstgDataCon pjPairC pjPairT 1 2 (FieldReps [pjIntR, pjIntR])
    , MstgDataCon pjBoxC pjBoxT 1 1 (FieldReps [pjIntR])
    ]
  , [ MstgTyCon pjListT [(pjNilC, 1), (pjConsC, 2)]
    , MstgTyCon pjPairT [(pjPairC, 1)]
    , MstgTyCon pjBoxT [(pjBoxC, 1)]
    ]
  )

pjModule :: String -> [MstgItem] -> MstgModule
pjModule name items =
  MstgModule "test" name "jvm25" "2.2-draft" [] [] datacons tycons [] items
  where
    (datacons, tycons) = pjTables

-- | Minimal smoke kernel: @kHello = 42@.
pjHello :: MstgModule
pjHello = pjModule "Hello" [MBindGroup False [pjIntEntry "kHello" (pjIntLit 42)]]

-- | @kFib = fib 20 = 6765@.
pjFib :: MstgModule
pjFib = pjModule "Fib" [MBindGroup True [fun, entry]]
  where
    nB = pjIntB "n" 0
    scrutB = pjIntB "scrut" 1
    aB = pjIntB "a" 2
    bB = pjIntB "b" 3
    t1B = pjIntB "t1" 4
    t2B = pjIntB "t2" 5
    fun =
      pjFun "fib" [nB]
        (pjCaseInt (MVar (binderIdent nB)) scrutB
          [ MstgAlt (pjLitAlt 0) [] (pjIntLit 0)
          , MstgAlt (pjLitAlt 1) [] (pjIntLit 1)
          , MstgAlt MDefaultAlt []
              (pjSeqInt (pjOp "-#" (MVarArg (binderIdent nB)) (pjLit 1)) aB
                (pjSeqInt (pjOp "-#" (MVarArg (binderIdent nB)) (pjLit 2)) bB
                  (pjSeqInt (MApp (pjG "fib") [MVarArg (binderIdent aB)]) t1B
                    (pjSeqInt (MApp (pjG "fib") [MVarArg (binderIdent bB)]) t2B
                      (pjOp "+#" (MVarArg (binderIdent t1B)) (MVarArg (binderIdent t2B)))))))
          ])
    entry = pjIntEntry "kFib" (MApp (pjG "fib") [pjLit 20])

-- | @kTak = tak 18 12 6 = 7@.
pjTak :: MstgModule
pjTak = pjModule "Tak" [MBindGroup True [fun, entry]]
  where
    xB = pjIntB "x" 0
    yB = pjIntB "y" 1
    zB = pjIntB "z" 2
    cB = pjIntB "c" 3
    x1B = pjIntB "x1" 4
    y1B = pjIntB "y1" 5
    z1B = pjIntB "z1" 6
    r1B = pjIntB "r1" 7
    r2B = pjIntB "r2" 8
    r3B = pjIntB "r3" 9
    fun =
      pjFun "tak" [xB, yB, zB]
        (pjCaseInt (pjOp "<=#" (MVarArg (binderIdent xB)) (MVarArg (binderIdent yB))) cB
          [ MstgAlt (pjLitAlt 1) [] (MVar (binderIdent zB))
          , MstgAlt MDefaultAlt []
              (pjSeqInt (pjOp "-#" (MVarArg (binderIdent xB)) (pjLit 1)) x1B
                (pjSeqInt (pjOp "-#" (MVarArg (binderIdent yB)) (pjLit 1)) y1B
                  (pjSeqInt (pjOp "-#" (MVarArg (binderIdent zB)) (pjLit 1)) z1B
                    (pjSeqInt (MApp (pjG "tak") [MVarArg (binderIdent x1B), MVarArg (binderIdent yB), MVarArg (binderIdent zB)]) r1B
                      (pjSeqInt (MApp (pjG "tak") [MVarArg (binderIdent y1B), MVarArg (binderIdent zB), MVarArg (binderIdent xB)]) r2B
                        (pjSeqInt (MApp (pjG "tak") [MVarArg (binderIdent z1B), MVarArg (binderIdent xB), MVarArg (binderIdent yB)]) r3B
                          (MApp (pjG "tak") [MVarArg (binderIdent r1B), MVarArg (binderIdent r2B), MVarArg (binderIdent r3B)])))))))
          ])
    entry = pjIntEntry "kTak" (MApp (pjG "tak") [pjLit 18, pjLit 12, pjLit 6])

-- | Collatz steps for 27: @kCollatz = 111@ (the total stopping time
-- of 27). Evenness and halving loop on subtraction alone, so both
-- the oracle and the emitter stay inside the integer subset.
pjCollatz :: MstgModule
pjCollatz = pjModule "Collatz" [MBindGroup True [isEven, halve, collatz, entry]]
  where
    isEven =
      let nB = pjIntB "n" 0
          sB = pjIntB "s" 1
          mB = pjIntB "m" 2
      in pjFun "isEven" [nB]
           (pjCaseInt (MVar (binderIdent nB)) sB
             [ MstgAlt (pjLitAlt 0) [] (pjIntLit 1)
             , MstgAlt (pjLitAlt 1) [] (pjIntLit 0)
             , MstgAlt MDefaultAlt []
                 (pjSeqInt (pjOp "-#" (MVarArg (binderIdent nB)) (pjLit 2)) mB
                   (MApp (pjG "isEven") [MVarArg (binderIdent mB)]))
             ])
    halve =
      let nB = pjIntB "n" 10
          aB = pjIntB "a" 11
          sB = pjIntB "s" 12
          n1B = pjIntB "n1" 13
          a1B = pjIntB "a1" 14
      in pjFun "halve" [nB, aB]
           (pjCaseInt (MVar (binderIdent nB)) sB
             [ MstgAlt (pjLitAlt 0) [] (MVar (binderIdent aB))
             , MstgAlt MDefaultAlt []
                 (pjSeqInt (pjOp "-#" (MVarArg (binderIdent nB)) (pjLit 2)) n1B
                   (pjSeqInt (pjOp "+#" (MVarArg (binderIdent aB)) (pjLit 1)) a1B
                     (MApp (pjG "halve") [MVarArg (binderIdent n1B), MVarArg (binderIdent a1B)])))
             ])
    collatz =
      let nB = pjIntB "n" 20
          aB = pjIntB "a" 21
          sB = pjIntB "s" 22
          eB = pjIntB "e" 23
          hB = pjIntB "h" 24
          a1B = pjIntB "a1" 25
          tB = pjIntB "t" 26
          uB = pjIntB "u" 27
          a2B = pjIntB "a2" 28
      in pjFun "collatz" [nB, aB]
           (pjCaseInt (MVar (binderIdent nB)) sB
             [ MstgAlt (pjLitAlt 1) [] (MVar (binderIdent aB))
             , MstgAlt MDefaultAlt []
                 (pjCaseInt (MApp (pjG "isEven") [MVarArg (binderIdent nB)]) eB
                   [ MstgAlt (pjLitAlt 1) []
                       (pjSeqInt (MApp (pjG "halve") [MVarArg (binderIdent nB), pjLit 0]) hB
                         (pjSeqInt (pjOp "+#" (MVarArg (binderIdent aB)) (pjLit 1)) a1B
                           (MApp (pjG "collatz") [MVarArg (binderIdent hB), MVarArg (binderIdent a1B)])))
                   , MstgAlt MDefaultAlt []
                       (pjSeqInt (pjOp "*#" (pjLit 3) (MVarArg (binderIdent nB))) tB
                         (pjSeqInt (pjOp "+#" (MVarArg (binderIdent tB)) (pjLit 1)) uB
                           (pjSeqInt (pjOp "+#" (MVarArg (binderIdent aB)) (pjLit 1)) a2B
                             (MApp (pjG "collatz") [MVarArg (binderIdent uB), MVarArg (binderIdent a2B)]))))
                   ])
             ])
    entry = pjIntEntry "kCollatz" (MApp (pjG "collatz") [pjLit 27, pjLit 0])

-- | Mutually recursive tail sum: @ts 10000 0 = 50005000@.
pjTailSum :: MstgModule
pjTailSum = pjModule "TailSum" [MBindGroup True [step 0 "ts" "tsAux", step 10 "tsAux" "ts", entry]]
  where
    step base self partner =
      let nB = pjIntB "n" base
          accB = pjIntB "acc" (base + 1)
          scrutB = pjIntB "scrut" (base + 2)
          n1B = pjIntB "n1" (base + 3)
          acc1B = pjIntB "acc1" (base + 4)
      in pjFun self [nB, accB]
           (pjCaseInt (MVar (binderIdent nB)) scrutB
             [ MstgAlt (pjLitAlt 0) [] (MVar (binderIdent accB))
             , MstgAlt MDefaultAlt []
                 (pjSeqInt (pjOp "-#" (MVarArg (binderIdent nB)) (pjLit 1)) n1B
                   (pjSeqInt (pjOp "+#" (MVarArg (binderIdent accB)) (MVarArg (binderIdent nB))) acc1B
                     (MApp (pjG partner) [MVarArg (binderIdent n1B), MVarArg (binderIdent acc1B)])))
             ])
    entry = pjIntEntry "kTailSum" (MApp (pjG "ts") [pjLit 10000, pjLit 0])

-- | Diamond sharing: @let x = Box (21*2) in unbox x + unbox x = 84@,
-- forced exactly once.
pjDiamond :: MstgModule
pjDiamond = pjModule "Diamond" [MBindGroup False [bind]]
  where
    xB = pjLiftedB "x" 0
    vB = pjIntB "v" 1
    s1B = pjLiftedB "s1" 2
    aB = pjIntB "a" 3
    s2B = pjLiftedB "s2" 4
    bB = pjIntB "b" 5
    bind =
      pjIntEntry "kDiamond"
        (MLet False [MstgBind xB (MThunk (pjSeqInt (pjOp "*#" (pjLit 21) (pjLit 2)) vB (MCon pjBoxC [MVarArg (binderIdent vB)])))]
          (MCase (MVar (binderIdent xB)) s1B (MAlgAlt pjBoxT)
            [MstgAlt (MDataAlt pjBoxC) [aB]
              (MCase (MVar (binderIdent xB)) s2B (MAlgAlt pjBoxT)
                [MstgAlt (MDataAlt pjBoxC) [bB]
                  (pjOp "+#" (MVarArg (binderIdent aB)) (MVarArg (binderIdent bB)))])]))

-- | Higher-order map/fold projection: @sum (map (+1) [3..12]) = 85@.
pjMapFold :: MstgModule
pjMapFold = pjModule "MapFold" [MBindGroup True [mapFun, sumFun, entry]]
  where
    xsB = pjLiftedB "xs" 0
    scrutB = pjLiftedB "scrut" 1
    yB = pjIntB "y" 2
    ysB = pjLiftedB "ys" 3
    eB = pjIntB "e" 4
    tB = pjLiftedB "t" 5
    mapFun =
      pjFunLifted "mapInc" [xsB]
        (MCase (MVar (binderIdent xsB)) scrutB (MAlgAlt pjListT)
          [ MstgAlt (MDataAlt pjNilC) [] (MCon pjNilC [])
          , MstgAlt (MDataAlt pjConsC) [yB, ysB]
              (pjSeqInt (pjOp "+#" (MVarArg (binderIdent yB)) (pjLit 1)) eB
                (MLet False [MstgBind tB (MThunk (MApp (pjG "mapInc") [MVarArg (binderIdent ysB)]))]
                  (MCon pjConsC [MVarArg (binderIdent eB), MVarArg (binderIdent tB)])))
          ])
    sXsB = pjLiftedB "sxs" 10
    sScrB = pjLiftedB "sscr" 11
    sYB = pjIntB "sy" 12
    sYsB = pjLiftedB "sys" 13
    sTB = pjIntB "st" 14
    sumFun =
      pjFun "sumList" [sXsB]
        (MCase (MVar (binderIdent sXsB)) sScrB (MAlgAlt pjListT)
          [ MstgAlt (MDataAlt pjNilC) [] (pjIntLit 0)
          , MstgAlt (MDataAlt pjConsC) [sYB, sYsB]
              (pjSeqInt (MApp (pjG "sumList") [MVarArg (binderIdent sYsB)]) sTB
                (pjOp "+#" (MVarArg (binderIdent sYB)) (MVarArg (binderIdent sTB))))
          ])
    n0B = pjLiftedB "n0" 20
    d12B = pjLiftedB "d12" 21
    d11B = pjLiftedB "d11" 22
    d10B = pjLiftedB "d10" 23
    d9B = pjLiftedB "d9" 24
    d8B = pjLiftedB "d8" 25
    d7B = pjLiftedB "d7" 26
    d6B = pjLiftedB "d6" 27
    d5B = pjLiftedB "d5" 28
    d4B = pjLiftedB "d4" 29
    d3B = pjLiftedB "d3" 30
    mB = pjLiftedB "m" 31
    cell targetB elt tailB body =
      MLet False [MstgBind targetB (MThunk (MCon pjConsC [pjLit elt, MVarArg (binderIdent tailB)]))] body
    entry =
      pjIntEntry "kMapFoldSum"
        (MLet False [MstgBind n0B (MThunk (MCon pjNilC []))]
          (cell d12B 12 n0B
            (cell d11B 11 d12B
              (cell d10B 10 d11B
                (cell d9B 9 d10B
                  (cell d8B 8 d9B
                    (cell d7B 7 d8B
                      (cell d6B 6 d7B
                        (cell d5B 5 d6B
                          (cell d4B 4 d5B
                            (cell d3B 3 d4B
                              (MLet False [MstgBind mB (MThunk (MApp (pjG "mapInc") [MVarArg (binderIdent d3B)]))]
                                (MApp (pjG "sumList") [MVarArg (binderIdent mB)])))))))))))))

-- | Lifted-result closure: the worker returns a @Fun@ object instead
-- of an unboxed scalar, so applying it (possibly over-applied)
-- threads through @Fun.apply@. The free-variable list is
-- load-bearing: the backend captures exactly those enclosing
-- locals, so nested closures must name every variable they close
-- over.
pjClosureRef :: [MstgIdent] -> [MstgBinder] -> MstgExpr -> MstgRhs
pjClosureRef free params body =
  MClosure "reentrant" "current" free params body (Just [pjLiftedR]) Nothing

-- | Over-applied partial application: @addC2 20 12@ answers the @go@
-- closure over @x + y@, so applying the @Pap(addC2, [20])@ node to
-- @[12, 10]@ takes the over-application path (the backend applies
-- the wrapped function to the first two arguments, forces the
-- resulting @Fun@, and applies it to the rest):
-- @(20 + 12) + 10 = 42@. The integer oracle has no partial
-- applications and must refuse; both live runs still print @42@.
pjOap :: MstgModule
pjOap = pjModule "Oap" [MBindGroup True [entry]]
  where
    xB = pjIntB "x" 0
    yB = pjIntB "y" 1
    zB = pjIntB "z" 2
    goB = pjLiftedB "go" 3
    addC2B = MstgBinder (pjL "addC2" 4) [pjLiftedR] (Just False)
    pB = pjLiftedB "p" 5
    t1B = pjIntB "t1" 6
    goBody =
      pjSeqInt (pjOp "+#" (MVarArg (binderIdent xB)) (MVarArg (binderIdent yB))) t1B
        (pjOp "+#" (MVarArg (binderIdent t1B)) (MVarArg (binderIdent zB)))
    entry =
      pjIntEntry "kOap"
        (MLet True [MstgBind addC2B (pjClosureRef [] [xB, yB]
                      (MLet True [MstgBind goB (pjClosureRef [binderIdent xB, binderIdent yB] [zB] goBody)]
                        (MVar (binderIdent goB))))]
          (MLet False [MstgBind pB (MThunk (MApp (binderIdent addC2B) [pjLit 20]))]
            (MApp (binderIdent pB) [pjLit 12, pjLit 10])))

-- | Mutual recursion: @isEven 100 = 1@.
pjEvenOdd :: MstgModule
pjEvenOdd = pjModule "EvenOdd" [MBindGroup True [evenF, oddF, entry]]
  where
    evenF =
      let nB = pjIntB "n" 0
          sB = pjIntB "s" 1
          mB = pjIntB "m" 2
      in pjFun "isEven" [nB]
           (pjCaseInt (MVar (binderIdent nB)) sB
             [ MstgAlt (pjLitAlt 0) [] (pjIntLit 1)
             , MstgAlt MDefaultAlt []
                 (pjSeqInt (pjOp "-#" (MVarArg (binderIdent nB)) (pjLit 1)) mB
                   (MApp (pjG "isOdd") [MVarArg (binderIdent mB)]))
             ])
    oddF =
      let nB = pjIntB "n" 10
          sB = pjIntB "s" 11
          mB = pjIntB "m" 12
      in pjFun "isOdd" [nB]
           (pjCaseInt (MVar (binderIdent nB)) sB
             [ MstgAlt (pjLitAlt 0) [] (pjIntLit 0)
             , MstgAlt MDefaultAlt []
                 (pjSeqInt (pjOp "-#" (MVarArg (binderIdent nB)) (pjLit 1)) mB
                   (MApp (pjG "isEven") [MVarArg (binderIdent mB)]))
             ])
    entry = pjIntEntry "kEvenOdd" (MApp (pjG "isEven") [pjLit 100])

-- | 8-queens count: @kQueens = 92@. Boards are @Int@ column lists
-- (head holds the most recent row); the attack test is spelled
-- with @+#@/@==#@ only, so the emitter never leaves its subset.
pjQueens :: MstgModule
pjQueens = pjModule "Queens" [MBindGroup True [safe, tri, sol, entry]]
  where
    safe =
      let cB = pjIntB "c" 0
          dB = pjIntB "d" 1
          psB = pjLiftedB "ps" 2
          sB = pjLiftedB "s" 3
          pB = pjIntB "p" 4
          ps2B = pjLiftedB "ps2" 5
          t1B = pjIntB "t1" 6
          u1B = pjIntB "u1" 7
          t2B = pjIntB "t2" 8
          t3B = pjIntB "t3" 9
          u2B = pjIntB "u2" 10
          t4B = pjIntB "t4" 11
          t5B = pjIntB "t5" 12
          u3B = pjIntB "u3" 13
          d1B = pjIntB "d1" 14
          c = binderIdent cB
          d = binderIdent dB
          p = binderIdent pB
      in pjFun "safe" [cB, dB, psB]
           (MCase (MVar (binderIdent psB)) sB (MAlgAlt pjListT)
             [ MstgAlt (MDataAlt pjNilC) [] (pjIntLit 1)
             , MstgAlt (MDataAlt pjConsC) [pB, ps2B]
                 (pjSeqInt (pjOp "==#" (MVarArg c) (MVarArg p)) t1B
                   (pjCaseInt (MVar (binderIdent t1B)) u1B
                     [ MstgAlt (pjLitAlt 1) [] (pjIntLit 0)
                     , MstgAlt MDefaultAlt []
                         (pjSeqInt (pjOp "+#" (MVarArg c) (MVarArg d)) t2B
                           (pjSeqInt (pjOp "==#" (MVarArg (binderIdent t2B)) (MVarArg p)) t3B
                             (pjCaseInt (MVar (binderIdent t3B)) u2B
                               [ MstgAlt (pjLitAlt 1) [] (pjIntLit 0)
                               , MstgAlt MDefaultAlt []
                                   (pjSeqInt (pjOp "+#" (MVarArg p) (MVarArg d)) t4B
                                     (pjSeqInt (pjOp "==#" (MVarArg c) (MVarArg (binderIdent t4B))) t5B
                                       (pjCaseInt (MVar (binderIdent t5B)) u3B
                                         [ MstgAlt (pjLitAlt 1) [] (pjIntLit 0)
                                         , MstgAlt MDefaultAlt []
                                             (pjSeqInt (pjOp "+#" (MVarArg d) (pjLit 1)) d1B
                                               (MApp (pjG "safe") [MVarArg c, MVarArg (binderIdent d1B), MVarArg (binderIdent ps2B)]))
                                         ])))
                               ])))
                     ]))
             ])
    tri =
      let rB = pjIntB "r" 20
          cB = pjIntB "c" 21
          psB = pjLiftedB "ps" 22
          eB = pjIntB "e" 23
          uB = pjIntB "u" 24
          sB = pjIntB "s" 25
          u2B = pjIntB "u2" 26
          cellB = pjLiftedB "cell" 27
          r1B = pjIntB "r1" 28
          s1B = pjIntB "s1" 29
          c1B = pjIntB "c1" 30
          t1B = pjIntB "t1" 31
          r = binderIdent rB
          c = binderIdent cB
          ps = binderIdent psB
      in pjFun "tri" [rB, cB, psB]
           (pjSeqInt (pjOp "==#" (MVarArg c) (pjLit 8)) eB
             (pjCaseInt (MVar (binderIdent eB)) uB
               [ MstgAlt (pjLitAlt 1) [] (pjIntLit 0)
               , MstgAlt MDefaultAlt []
                   (pjSeqInt (MApp (pjG "safe") [MVarArg c, pjLit 1, MVarArg ps]) sB
                     (pjCaseInt (MVar (binderIdent sB)) u2B
                       [ MstgAlt (pjLitAlt 1) []
                           (MLet False [MstgBind cellB (MThunk (MCon pjConsC [MVarArg c, MVarArg ps]))]
                             (pjSeqInt (pjOp "+#" (MVarArg r) (pjLit 1)) r1B
                               (pjSeqInt (MApp (pjG "sol") [MVarArg (binderIdent r1B), MVarArg (binderIdent cellB)]) s1B
                                 (pjSeqInt (pjOp "+#" (MVarArg c) (pjLit 1)) c1B
                                   (pjSeqInt (MApp (pjG "tri") [MVarArg r, MVarArg (binderIdent c1B), MVarArg ps]) t1B
                                     (pjOp "+#" (MVarArg (binderIdent s1B)) (MVarArg (binderIdent t1B))))))))
                       , MstgAlt MDefaultAlt []
                           (pjSeqInt (pjOp "+#" (MVarArg c) (pjLit 1)) c1B
                             (MApp (pjG "tri") [MVarArg r, MVarArg (binderIdent c1B), MVarArg ps]))
                       ]))
               ]))
    sol =
      let rB = pjIntB "r" 40
          psB = pjLiftedB "ps" 41
          eB = pjIntB "e" 42
          uB = pjIntB "u" 43
      in pjFun "sol" [rB, psB]
           (pjSeqInt (pjOp "==#" (MVarArg (binderIdent rB)) (pjLit 8)) eB
             (pjCaseInt (MVar (binderIdent eB)) uB
               [ MstgAlt (pjLitAlt 1) [] (pjIntLit 1)
               , MstgAlt MDefaultAlt [] (MApp (pjG "tri") [MVarArg (binderIdent rB), pjLit 0, MVarArg (binderIdent psB)])
               ]))
    entry =
      pjIntEntry "kQueens"
        (MLet False [MstgBind (pjLiftedB "n0" 50) (MThunk (MCon pjNilC []))]
          (MApp (pjG "sol") [pjLit 0, MVarArg (pjL "n0" 50)]))

-- | Sorted association-list map over a flat @Int@ cell spine:
-- keys sit at even positions, values right behind them, so every
-- constructor field keeps its declared integer representation.
-- Insert 2\/1\/3 then replace key 1, and
-- @lookup 1 + lookup 2 + lookup 3 = 30 + 20 + 30 = 80@.
pjAssocMap :: MstgModule
pjAssocMap = pjModule "AssocMap" [MBindGroup True [insert, lookupF, entry]]
  where
    insert =
      let kB = pjIntB "k" 0
          vB = pjIntB "v" 1
          mB = pjLiftedB "m" 2
          sB = pjLiftedB "s" 3
          hB = pjIntB "h" 4
          ttB = pjLiftedB "tt" 5
          s2B = pjLiftedB "s2" 6
          ltB = pjIntB "lt" 7
          luB = pjIntB "lu" 8
          eqB = pjIntB "eq" 9
          euB = pjIntB "eu" 10
          s3B = pjLiftedB "s3" 11
          vhB = pjIntB "vh" 12
          t2B = pjLiftedB "t2" 13
          vh2B = pjIntB "vh2" 15
          t3B = pjLiftedB "t3" 16
          subB = pjLiftedB "sub" 17
          eB = pjLiftedB "e" 18
          kvB = pjLiftedB "kv" 19
          khB = pjLiftedB "kh" 20
          kv2B = pjLiftedB "kv2" 21
          kh2B = pjLiftedB "kh2" 22
          kv3B = pjLiftedB "kv3" 23
          kh3B = pjLiftedB "kh3" 24
          kv4B = pjLiftedB "kv4" 25
          kh4B = pjLiftedB "kh4" 26
          k = binderIdent kB
          v = binderIdent vB
          m = binderIdent mB
          h = binderIdent hB
          tt = binderIdent ttB
      in pjFunLifted "insert" [kB, vB, mB]
           (MCase (MVar m) sB (MAlgAlt pjListT)
             [ MstgAlt (MDataAlt pjNilC) []
                 (MLet False [MstgBind eB (MThunk (MCon pjNilC []))]
                   (pjConsInt kvB (MVarArg v) (binderIdent eB)
                     (pjConsInt khB (MVarArg k) (binderIdent kvB) (MVar (binderIdent khB)))))
             , MstgAlt (MDataAlt pjConsC) [hB, ttB]
                 (pjSeqInt (pjOp "<#" (MVarArg k) (MVarArg h)) ltB
                   (pjCaseInt (MVar (binderIdent ltB)) luB
                     [ MstgAlt (pjLitAlt 1) []
                         (pjConsInt kv2B (MVarArg v) m
                           (pjConsInt kh2B (MVarArg k) (binderIdent kv2B) (MVar (binderIdent kh2B))))
                     , MstgAlt MDefaultAlt []
                         (pjSeqInt (pjOp "==#" (MVarArg k) (MVarArg h)) eqB
                           (pjCaseInt (MVar (binderIdent eqB)) euB
                             [ MstgAlt (pjLitAlt 1) []
                                 (MCase (MVar tt) s2B (MAlgAlt pjListT)
                                   [MstgAlt (MDataAlt pjConsC) [vhB, t2B]
                                     (pjConsInt kv3B (MVarArg v) (binderIdent t2B)
                                       (pjConsInt kh3B (MVarArg k) (binderIdent kv3B) (MVar (binderIdent kh3B))))])
                             , MstgAlt MDefaultAlt []
                                 (MCase (MVar tt) s3B (MAlgAlt pjListT)
                                   [MstgAlt (MDataAlt pjConsC) [vh2B, t3B]
                                     (MLet False [MstgBind subB (MThunk (MApp (pjG "insert") [MVarArg k, MVarArg v, MVarArg (binderIdent t3B)]))]
                                       (pjConsInt kv4B (MVarArg (binderIdent vh2B)) (binderIdent subB)
                                         (pjConsInt kh4B (MVarArg h) (binderIdent kv4B) (MVar (binderIdent kh4B)))))])
                             ]))
                     ]))
             ])
    lookupF =
      let kB = pjIntB "k" 30
          mB = pjLiftedB "m" 31
          sB = pjLiftedB "s" 32
          hB = pjIntB "h" 33
          ttB = pjLiftedB "tt" 34
          eqB = pjIntB "eq" 35
          euB = pjIntB "eu" 36
          s2B = pjLiftedB "s2" 37
          vhB = pjIntB "vh" 38
          t2B = pjLiftedB "t2" 39
          s3B = pjLiftedB "s3" 40
          vh2B = pjIntB "vh2" 41
          t3B = pjLiftedB "t3" 42
          k = binderIdent kB
      in pjFun "lookup" [kB, mB]
           (MCase (MVar (binderIdent mB)) sB (MAlgAlt pjListT)
             [ MstgAlt (MDataAlt pjNilC) [] (pjIntLit 0)
             , MstgAlt (MDataAlt pjConsC) [hB, ttB]
                 (pjSeqInt (pjOp "==#" (MVarArg k) (MVarArg (binderIdent hB))) eqB
                   (pjCaseInt (MVar (binderIdent eqB)) euB
                     [ MstgAlt (pjLitAlt 1) []
                         (MCase (MVar (binderIdent ttB)) s2B (MAlgAlt pjListT)
                           [MstgAlt (MDataAlt pjConsC) [vhB, t2B] (MVar (binderIdent vhB))])
                     , MstgAlt MDefaultAlt []
                         (MCase (MVar (binderIdent ttB)) s3B (MAlgAlt pjListT)
                           [MstgAlt (MDataAlt pjConsC) [vh2B, t3B]
                             (MApp (pjG "lookup") [MVarArg k, MVarArg (binderIdent t3B)])])
                     ]))
             ])
    entry =
      let n0B = pjLiftedB "n0" 50
          m1B = pjLiftedB "m1" 51
          m2B = pjLiftedB "m2" 52
          m3B = pjLiftedB "m3" 53
          m4B = pjLiftedB "m4" 54
          l1B = pjIntB "l1" 55
          l2B = pjIntB "l2" 56
          l3B = pjIntB "l3" 57
          s1B = pjIntB "s1" 58
      in pjIntEntry "kAssocSum"
           (MLet False [MstgBind n0B (MThunk (MCon pjNilC []))]
             (MLet False [MstgBind m1B (MThunk (MApp (pjG "insert") [pjLit 2, pjLit 20, MVarArg (binderIdent n0B)]))]
               (MLet False [MstgBind m2B (MThunk (MApp (pjG "insert") [pjLit 1, pjLit 10, MVarArg (binderIdent m1B)]))]
                 (MLet False [MstgBind m3B (MThunk (MApp (pjG "insert") [pjLit 3, pjLit 30, MVarArg (binderIdent m2B)]))]
                   (MLet False [MstgBind m4B (MThunk (MApp (pjG "insert") [pjLit 1, pjLit 30, MVarArg (binderIdent m3B)]))]
                     (pjSeqInt (MApp (pjG "lookup") [pjLit 1, MVarArg (binderIdent m4B)]) l1B
                       (pjSeqInt (MApp (pjG "lookup") [pjLit 2, MVarArg (binderIdent m4B)]) l2B
                         (pjSeqInt (MApp (pjG "lookup") [pjLit 3, MVarArg (binderIdent m4B)]) l3B
                           (pjSeqInt (pjOp "+#" (MVarArg (binderIdent l1B)) (MVarArg (binderIdent l2B))) s1B
                             (pjOp "+#" (MVarArg (binderIdent s1B)) (MVarArg (binderIdent l3B))))))))))))

-- | Cons one integer head onto a tail list through a shared thunk.
pjConsInt :: MstgBinder -> MstgArg -> MstgIdent -> MstgExpr -> MstgExpr
pjConsInt cellB ha tailVar body =
  MLet False [MstgBind cellB (MThunk (MCon pjConsC [ha, MVarArg tailVar]))] body

-- | Trial-division prime count below 1000: @kSieve = 168@.
-- Divisibility loops on subtraction alone, so @rem#@ never appears.
pjSieve :: MstgModule
pjSieve = pjModule "Sieve" [MBindGroup True [divides, hasDiv, cntPrimes, entry]]
  where
    divides =
      let dB = pjIntB "d" 0
          nB = pjIntB "n" 1
          sB = pjIntB "s" 2
          tB = pjIntB "t" 3
          uB = pjIntB "u" 4
          n1B = pjIntB "n1" 5
          d = binderIdent dB
          n = binderIdent nB
      in pjFun "divides" [dB, nB]
           (pjCaseInt (MVar n) sB
             [ MstgAlt (pjLitAlt 0) [] (pjIntLit 1)
             , MstgAlt MDefaultAlt []
                 (pjSeqInt (pjOp "<#" (MVarArg n) (MVarArg d)) tB
                   (pjCaseInt (MVar (binderIdent tB)) uB
                     [ MstgAlt (pjLitAlt 1) [] (pjIntLit 0)
                     , MstgAlt MDefaultAlt []
                         (pjSeqInt (pjOp "-#" (MVarArg n) (MVarArg d)) n1B
                           (MApp (pjG "divides") [MVarArg d, MVarArg (binderIdent n1B)]))
                     ]))
             ])
    hasDiv =
      let mB = pjIntB "m" 10
          dB = pjIntB "d" 11
          sB = pjIntB "s" 12
          qB = pjIntB "q" 13
          uB = pjIntB "u" 14
          hB = pjIntB "h" 15
          u2B = pjIntB "u2" 16
          d1B = pjIntB "d1" 17
          m = binderIdent mB
          d = binderIdent dB
      in pjFun "hasDiv" [mB, dB]
           (pjSeqInt (pjOp "*#" (MVarArg d) (MVarArg d)) qB
             (pjSeqInt (pjOp ">#" (MVarArg (binderIdent qB)) (MVarArg m)) sB
               (pjCaseInt (MVar (binderIdent sB)) uB
                 [ MstgAlt (pjLitAlt 1) [] (pjIntLit 0)
                 , MstgAlt MDefaultAlt []
                     (pjSeqInt (MApp (pjG "divides") [MVarArg d, MVarArg m]) hB
                       (pjCaseInt (MVar (binderIdent hB)) u2B
                         [ MstgAlt (pjLitAlt 1) [] (pjIntLit 1)
                         , MstgAlt MDefaultAlt []
                             (pjSeqInt (pjOp "+#" (MVarArg d) (pjLit 1)) d1B
                               (MApp (pjG "hasDiv") [MVarArg m, MVarArg (binderIdent d1B)]))
                         ]))
                 ])))
    cntPrimes =
      let mB = pjIntB "m" 20
          accB = pjIntB "acc" 21
          sB = pjIntB "s" 22
          hB = pjIntB "h" 23
          oB = pjIntB "o" 24
          m1B = pjIntB "m1" 25
          a1B = pjIntB "a1" 26
          uB = pjIntB "u" 27
          m = binderIdent mB
          acc = binderIdent accB
      in pjFun "cntPrimes" [mB, accB]
           (pjSeqInt (pjOp ">#" (MVarArg m) (pjLit 1000)) sB
             (pjCaseInt (MVar (binderIdent sB)) uB
               [ MstgAlt (pjLitAlt 1) [] (MVar acc)
               , MstgAlt MDefaultAlt []
                   (pjSeqInt (MApp (pjG "hasDiv") [MVarArg m, pjLit 2]) hB
                     (pjSeqInt (pjOp "-#" (pjLit 1) (MVarArg (binderIdent hB))) oB
                       (pjSeqInt (pjOp "+#" (MVarArg m) (pjLit 1)) m1B
                         (pjSeqInt (pjOp "+#" (MVarArg acc) (MVarArg (binderIdent oB))) a1B
                           (MApp (pjG "cntPrimes") [MVarArg (binderIdent m1B), MVarArg (binderIdent a1B)])))))
               ]))
    entry = pjIntEntry "kSieve" (MApp (pjG "cntPrimes") [pjLit 2, pjLit 0])

-- | Strict left fold over @[1..10]@: @kAccum = 55@.
pjAccum :: MstgModule
pjAccum = pjModule "Accum" [MBindGroup True [acc, entry]]
  where
    acc =
      let nB = pjIntB "n" 0
          sB = pjIntB "s" 1
          scrutB = pjIntB "scrut" 2
          n1B = pjIntB "n1" 3
          s1B = pjIntB "s1" 4
      in pjFun "acc" [nB, sB]
           (pjCaseInt (MVar (binderIdent nB)) scrutB
             [ MstgAlt (pjLitAlt 0) [] (MVar (binderIdent sB))
             , MstgAlt MDefaultAlt []
                 (pjSeqInt (pjOp "-#" (MVarArg (binderIdent nB)) (pjLit 1)) n1B
                   (pjSeqInt (pjOp "+#" (MVarArg (binderIdent sB)) (MVarArg (binderIdent nB))) s1B
                     (MApp (pjG "acc") [MVarArg (binderIdent n1B), MVarArg (binderIdent s1B)])))
             ])
    entry = pjIntEntry "kAccum" (MApp (pjG "acc") [pjLit 10, pjLit 0])

-- | Division algorithm over @100 \`divMod\` 7 = (14, 2)@:
-- @kQr = 14 * 10 + 2 = 142@.
pjQr :: MstgModule
pjQr = pjModule "QuotRem" [MBindGroup True [qr, entry]]
  where
    qr =
      let nB = pjIntB "n" 0
          dB = pjIntB "d" 1
          qB = pjIntB "q" 2
          tB = pjIntB "t" 3
          uB = pjIntB "u" 4
          t2B = pjIntB "t2" 5
          n1B = pjIntB "n1" 6
          q1B = pjIntB "q1" 7
          n = binderIdent nB
          d = binderIdent dB
          q = binderIdent qB
      in pjFun "qr" [nB, dB, qB]
           (pjSeqInt (pjOp "<#" (MVarArg n) (MVarArg d)) tB
             (pjCaseInt (MVar (binderIdent tB)) uB
               [ MstgAlt (pjLitAlt 1) []
                   (pjSeqInt (pjOp "*#" (MVarArg q) (pjLit 10)) t2B
                     (pjOp "+#" (MVarArg (binderIdent t2B)) (MVarArg n)))
               , MstgAlt MDefaultAlt []
                   (pjSeqInt (pjOp "-#" (MVarArg n) (MVarArg d)) n1B
                     (pjSeqInt (pjOp "+#" (MVarArg q) (pjLit 1)) q1B
                       (MApp (pjG "qr") [MVarArg (binderIdent n1B), MVarArg d, MVarArg (binderIdent q1B)])))
               ]))
    entry = pjIntEntry "kQr" (MApp (pjG "qr") [pjLit 100, pjLit 7, pjLit 0])

-- | Exception recovery: the @act@ thunk raises a boxed payload and
-- @catch#@ forces it under the @handler@ @Fun@, so both live runs
-- print @77@. The handler takes the exception object (hence a lifted
-- parameter) and ignores it. The integer oracle has no exception
-- semantics and must refuse with the unsupported-primop reason.
pjCatch :: MstgModule
pjCatch = pjModule "Catch" [MBindGroup True [entry]]
  where
    payB = pjLiftedB "pay" 0
    actB = pjLiftedB "act" 1
    eB = pjLiftedB "e" 2
    hB = pjLiftedB "h" 3
    entry =
      pjIntEntry "kCatch"
        (MLet False [MstgBind payB (MThunk (MCon pjBoxC [pjLit 7]))]
          (MLet True
            [ MstgBind actB (MThunk (MOp (MPrimOp "raise#") [MVarArg (binderIdent payB)] [pjLiftedR] Nothing))
            , MstgBind hB (MClosure "reentrant" "current" [] [eB] (pjIntLit 77) (Just [pjIntR]) Nothing)
            ]
            (MOp (MPrimOp "catch#") [MVarArg (binderIdent actB), MVarArg (binderIdent hB)] [pjIntR] Nothing)))

-- | Refusal-shaped kernel: a zero-argument @raise#@ sits outside the
-- runnable subset (a well-formed @raise#@ takes exactly one reference
-- argument), so the oracle and the emitter must both refuse with a
-- named reason instead of running anything.
pjRaise :: MstgModule
pjRaise = pjModule "Raise" [MBindGroup False [pjFun "kRaise" [] (MOp (MPrimOp "raise#") [] [pjIntR] Nothing)]]

-- | Multi-module Lib: @kLib = unbox (Box 40) + 2 = 42@.
pjLibBox :: MstgModule
pjLibBox = pjModule "Lib" [MBindGroup False [bind]]
  where
    bB = pjLiftedB "b" 0
    sB = pjLiftedB "s" 1
    fB = pjIntB "f" 2
    bind =
      pjIntEntry "kLib"
        (MLet False [MstgBind bB (MThunk (MCon pjBoxC [pjLit 40]))]
          (MCase (MVar (binderIdent bB)) sB (MAlgAlt pjBoxT)
            [MstgAlt (MDataAlt pjBoxC) [fB]
              (pjOp "+#" (MVarArg (binderIdent fB)) (pjLit 2))]))

-- | Multi-module Main: @kMain = unbox (Box 41) + 1 = 42@.
pjMainBox :: MstgModule
pjMainBox = pjModule "Main" [MBindGroup False [bind]]
  where
    bB = pjLiftedB "b" 0
    sB = pjLiftedB "s" 1
    fB = pjIntB "f" 2
    bind =
      pjIntEntry "kMain"
        (MLet False [MstgBind bB (MThunk (MCon pjBoxC [pjLit 41]))]
          (MCase (MVar (binderIdent bB)) sB (MAlgAlt pjBoxT)
            [MstgAlt (MDataAlt pjBoxC) [fB]
              (pjOp "+#" (MVarArg (binderIdent fB)) (pjLit 1))]))

-- | Kernel table: label, module, nullary entry, expected scalar result.
pjKernels :: [(String, MstgModule, String, Integer)]
pjKernels =
  [ ("hello", pjHello, "kHello", 42)
  , ("fib20", pjFib, "kFib", 6765)
  , ("tak", pjTak, "kTak", 7)
  , ("collatz", pjCollatz, "kCollatz", 111)
  , ("tailSum", pjTailSum, "kTailSum", 50005000)
  , ("diamondSharing", pjDiamond, "kDiamond", 84)
  , ("higherOrderMapFold", pjMapFold, "kMapFoldSum", 85)
  , ("letRecMutual", pjEvenOdd, "kEvenOdd", 1)
  , ("nqueens", pjQueens, "kQueens", 92)
  , ("rbTreeMap", pjAssocMap, "kAssocSum", 80)
  , ("byteArraySieve", pjSieve, "kSieve", 168)
  , ("mutVarAccum", pjAccum, "kAccum", 55)
  , ("unboxedQuotRem", pjQr, "kQr", 142)
  ]

-- | Binary-name dot form for manifest comparison.
pjDotMain :: String -> String
pjDotMain = map (\c -> if c == '/' then '.' else c)

-- | Look up the entry main class bytes inside a linked program.
pjMainBytes :: String -> JvmProgram -> IO BS.ByteString
pjMainBytes label prog = case lookup (jvmMainClass prog) (jvmClasses prog) of
  Just bytes -> return bytes
  Nothing -> ioError (userError (label ++ ": entry main class missing"))

-- | Pin the v69 class-file magic plus version.
pjCheckHeader :: String -> BS.ByteString -> IO ()
pjCheckHeader label bytes =
  assert (label ++ " v69 class header")
    (take 8 (BS.unpack bytes) == [0xCA, 0xFE, 0xBA, 0xBE, 0, 0, 0, 69])

-- | Pin the executable-jar manifest entry and its @Main-Class@.
pjManifestMain :: String -> String -> BS.ByteString -> IO ()
pjManifestMain label dotMain jar = do
  rows <- expectRight (label ++ " jar entries") (readZipEntriesRaw jar)
  manBytes <- case [payload | ZipEntryRaw p _ _ _ payload <- rows, p == "META-INF/MANIFEST.MF"] of
    [payload] -> return payload
    _ -> ioError (userError (label ++ ": manifest missing"))
  manText <- case decodeNameBytes manBytes of
    Right text -> return text
    Left why -> ioError (userError (label ++ ": manifest not UTF-8: " ++ why))
  assert (label ++ " manifest Main-Class") (("Main-Class: " ++ dotMain) `isInfixOf` manText)

-- | Run one @java -jar@ program and read back its printed integer.
pjRunJar :: String -> FilePath -> FilePath -> IO Integer
pjRunJar label java jar = do
  (code, out, err) <- Process.readProcessWithExitCode java ["-jar", jar] ""
  assert (label ++ " live exit 0") (code == ExitSuccess)
  case reads out :: [(Integer, String)] of
    [(n, rest)] | all isSpace rest -> return n
    _ -> ioError (userError (label ++ " live output unparseable: " ++ take 100 (out ++ err)))

-- | Drive one kernel through the pure backend: oracle pins the
-- fixture, the identity and 6-pass drives must agree, the 6-pass
-- module stays on the oracle value across both codecs, the linked
-- program is structurally sound, and both pass counts print the
-- oracle value when a JVM is configured (@GHC_JVM_JAVA@).
pjKernel :: Maybe FilePath -> (String, MstgModule, String, Integer) -> IO ()
pjKernel mJava (label, mm, entry, want) = do
  case evalModule mm (pjG entry) [] of
    Right (VInt n) -> assert (label ++ " oracle == " ++ show want) (n == want)
    Right other -> ioError (userError (label ++ " oracle non-scalar: " ++ show other))
    Left err -> ioError (userError (label ++ " oracle failed: " ++ show err))
  case lintModule mm of
    Right () -> assert (label ++ " lint clean") True
    Left errs -> ioError (userError (label ++ " lint: " ++ show (take 3 errs)))
  let bytes = freezeText mm
      req0 = defaultMstgDriverRequest
      req6 = defaultMstgDriverRequest { mdrOptPasses = Just Nothing, mdrMstgOut = Just ".", mdrBmstgOut = Just "." }
  link0 <- expectRight (label ++ " identity drive+link") (compilePureJvmBackend req0 [(label ++ ".mstg", bytes, InMstg)])
  link0b <- expectRight (label ++ " identity redrive+link") (compilePureJvmBackend req0 [(label ++ ".mstg", bytes, InMstg)])
  assert (label ++ " identity deterministic") (pjblJar link0 == pjblJar link0b)
  link6 <- expectRight (label ++ " 6-pass drive+link") (compilePureJvmBackend req6 [(label ++ ".mstg", bytes, InMstg)])
  case driveMstgLabeled req0 [(label ++ ".mstg", bytes, InMstg)] of
    Left why -> ioError (userError (label ++ " envelope drive: " ++ why))
    Right _ -> assert (label ++ " envelope drive agrees") True
  case resolvePureJvmEntry mm of
    Right got -> assert (label ++ " entry") (got == entry)
    Left why -> ioError (userError (label ++ " entry: " ++ why))
  post6 <- case [b | (_, b) <- mdvMstgTextFiles (pjblDrive link6)] of
    [b] -> case thawText b of
      Right m -> return m
      Left why -> ioError (userError (label ++ " post thaw: " ++ why))
    _ -> ioError (userError (label ++ ": 6-pass text artifact missing"))
  case evalModule post6 (pjG entry) [] of
    Right (VInt n) -> assert (label ++ " 6-pass stable") (n == want)
    Right other -> ioError (userError (label ++ " 6-pass oracle non-scalar: " ++ show other))
    Left err -> ioError (userError (label ++ " 6-pass oracle failed: " ++ show err))
  resumed <- case thawBinary (freezeBinary post6) of
    Right m -> return m
    Left why -> ioError (userError (label ++ " binary resume: " ++ why))
  case evalModule resumed (pjG entry) [] of
    Right (VInt n) -> assert (label ++ " commutes over .bmstg") (n == want)
    Right other -> ioError (userError (label ++ " resume oracle non-scalar: " ++ show other))
    Left err -> ioError (userError (label ++ " resume oracle failed: " ++ show err))
  prog <- expectRight (label ++ " jvm compile") (jvmLinkDrivenModules [(post6, entry, [])])
  mainBytes <- pjMainBytes label prog
  pjCheckHeader label mainBytes
  assert (label ++ " StackMapTable") (hasStackMapTable mainBytes)
  jar <- expectRight (label ++ " jar") (jvmAssembleJar prog)
  assert (label ++ " jar magic") (take 4 (BS.unpack jar) == [0x50, 0x4B, 0x03, 0x04])
  assert (label ++ " jar non-empty") (not (BS.null jar))
  pjManifestMain label (pjDotMain (jvmMainClass prog)) jar
  assert (label ++ " link jar magic") (take 4 (BS.unpack (pjblJar link6)) == [0x50, 0x4B, 0x03, 0x04])
  case mJava of
    Nothing -> putStrLn ("SKIP live " ++ label ++ " (set GHC_JVM_JAVA)")
    Just java -> do
      tmp <- getTemporaryDirectory
      let dir = tmp </> ("ghc-jvm-pure-" ++ label)
      createDirectoryIfMissing True dir
      let jar0 = dir </> (label ++ "-0.jar")
          jar6 = dir </> (label ++ "-6.jar")
      BS.writeFile jar0 (pjblJar link0)
      BS.writeFile jar6 (pjblJar link6)
      got0 <- pjRunJar (label ++ " 0-pass") java jar0
      got6 <- pjRunJar (label ++ " 6-pass") java jar6
      assert (label ++ " jvm 0-pass == oracle") (got0 == want)
      assert (label ++ " jvm 6-pass == oracle") (got6 == want)
      assert (label ++ " jvm 0-pass == 6-pass") (got0 == got6)

-- | Beyond-oracle kernel table: label, module, nullary entry,
-- expected live result, the runtime mechanism the linked program
-- must reference (so the feature is exercised, not optimized away),
-- and the oracle refusal reason pinning the subset boundary.
pjBeyondKernels :: [(String, MstgModule, String, Integer, String, String)]
pjBeyondKernels =
  [ ("overAppliedPap", pjOap, "kOap", 42, "bridge/rt/Pap", "thunk applied to arguments")
  , ("catchRaiseRecovery", pjCatch, "kCatch", 77, "bridge/rt/HsExn", "unsupported primop or operand: raise#")
  ]

-- | Raw byte substring over class bytes (ASCII needle).
bytesInfix :: String -> BS.ByteString -> Bool
bytesInfix needle hay =
  BS.isInfixOf (BS.pack (map (fromIntegral . fromEnum) needle)) hay

-- | Runtime classes carry no kernel signal: the mechanism
-- discriminator only scans kernel-owned classes.
isRtsClass :: String -> Bool
isRtsClass name = "bridge/rt/" `isPrefixOf` name

-- | Beyond-oracle kernel driver: for kernels whose primops the
-- integer oracle must refuse (a closure-valued head applied through
-- @Fun.apply@, @catch#@ over an exception table). Lint stays clean,
-- the identity and 6-pass drives must agree byte-for-byte, the 6-pass
-- module keeps its entry, the linked program is structurally sound
-- (v69 header, @StackMapTable@, manifest, nonempty jar), it
-- references the expected runtime mechanism outside the runtime
-- classes themselves, and both pass counts print the expected value
-- when a JVM is configured. The oracle refusal is asserted with its
-- pinned reason, not skipped, so the subset boundary stays visible.
pjBeyondKernel :: Maybe FilePath -> (String, MstgModule, String, Integer, String, String) -> IO ()
pjBeyondKernel mJava (label, mm, entry, want, mech, reason) = do
  case evalModule mm (pjG entry) [] of
    Left err -> assert (label ++ " oracle refuses with subset reason") (reason `isInfixOf` show err)
    Right val -> ioError (userError (label ++ " oracle unexpectedly succeeds: " ++ show val))
  case lintModule mm of
    Right () -> assert (label ++ " lint clean") True
    Left errs -> ioError (userError (label ++ " lint: " ++ show (take 3 errs)))
  let bytes = freezeText mm
      req0 = defaultMstgDriverRequest
      req6 = defaultMstgDriverRequest { mdrOptPasses = Just Nothing, mdrMstgOut = Just ".", mdrBmstgOut = Just "." }
  link0 <- expectRight (label ++ " identity drive+link") (compilePureJvmBackend req0 [(label ++ ".mstg", bytes, InMstg)])
  link0b <- expectRight (label ++ " identity redrive+link") (compilePureJvmBackend req0 [(label ++ ".mstg", bytes, InMstg)])
  assert (label ++ " identity deterministic") (pjblJar link0 == pjblJar link0b)
  link6 <- expectRight (label ++ " 6-pass drive+link") (compilePureJvmBackend req6 [(label ++ ".mstg", bytes, InMstg)])
  link6b <- expectRight (label ++ " 6-pass redrive+link") (compilePureJvmBackend req6 [(label ++ ".mstg", bytes, InMstg)])
  assert (label ++ " 6-pass deterministic") (pjblJar link6 == pjblJar link6b)
  case driveMstgLabeled req0 [(label ++ ".mstg", bytes, InMstg)] of
    Left why -> ioError (userError (label ++ " envelope drive: " ++ why))
    Right _ -> assert (label ++ " envelope drive agrees") True
  case resolvePureJvmEntry mm of
    Right got -> assert (label ++ " entry") (got == entry)
    Left why -> ioError (userError (label ++ " entry: " ++ why))
  post6 <- case [b | (_, b) <- mdvMstgTextFiles (pjblDrive link6)] of
    [b] -> case thawText b of
      Right m -> return m
      Left why -> ioError (userError (label ++ " post thaw: " ++ why))
    _ -> ioError (userError (label ++ ": 6-pass text artifact missing"))
  case resolvePureJvmEntry post6 of
    Right got -> assert (label ++ " 6-pass keeps entry") (got == entry)
    Left why -> ioError (userError (label ++ " 6-pass entry: " ++ why))
  prog <- expectRight (label ++ " jvm compile") (jvmLinkDrivenModules [(post6, entry, [])])
  mainBytes <- pjMainBytes label prog
  pjCheckHeader label mainBytes
  assert (label ++ " StackMapTable") (hasStackMapTable mainBytes)
  assert (label ++ " references " ++ mech)
    (any (bytesInfix mech . snd) (filter (not . isRtsClass . fst) (jvmClasses prog)))
  jar <- expectRight (label ++ " jar") (jvmAssembleJar prog)
  assert (label ++ " jar magic") (take 4 (BS.unpack jar) == [0x50, 0x4B, 0x03, 0x04])
  assert (label ++ " jar non-empty") (not (BS.null jar))
  pjManifestMain label (pjDotMain (jvmMainClass prog)) jar
  assert (label ++ " link jar magic") (take 4 (BS.unpack (pjblJar link6)) == [0x50, 0x4B, 0x03, 0x04])
  case mJava of
    Nothing -> putStrLn ("SKIP live " ++ label ++ " (set GHC_JVM_JAVA)")
    Just java -> do
      tmp <- getTemporaryDirectory
      let dir = tmp </> ("ghc-jvm-pure-" ++ label)
      createDirectoryIfMissing True dir
      let jar0 = dir </> (label ++ "-0.jar")
          jar6 = dir </> (label ++ "-6.jar")
      BS.writeFile jar0 (pjblJar link0)
      BS.writeFile jar6 (pjblJar link6)
      got0 <- pjRunJar (label ++ " 0-pass") java jar0
      got6 <- pjRunJar (label ++ " 6-pass") java jar6
      assert (label ++ " jvm 0-pass == want") (got0 == want)
      assert (label ++ " jvm 6-pass == want") (got6 == want)
      assert (label ++ " jvm 0-pass == 6-pass") (got0 == got6)

-- | Run every kernel group, then pin the diamond sharing count.
checkPureJvmKernels :: IO ()
checkPureJvmKernels = do
  mJava <- lookupEnv "GHC_JVM_JAVA"
  forM_ pjKernels (pjKernel mJava)
  forM_ pjBeyondKernels (pjBeyondKernel mJava)
  case evalModuleCount pjDiamond (pjG "kDiamond") [] of
    Right (VInt n, forces) -> do
      assert "diamondSharing value" (n == 84)
      assert "diamondSharing forceCount == 1" (forces == 1)
    Right (other, _) -> ioError (userError ("diamondSharing oracle non-scalar: " ++ show other))
    Left err -> ioError (userError ("diamondSharing oracle failed: " ++ show err))
  pjRefusal

-- | Refusal-shaped kernel: a zero-argument @raise#@ is decoded and
-- linted, the oracle refuses it, entry resolution still succeeds,
-- and the emitter refuses with the arity reason. (@raise#@ itself
-- is a supported primop since the general-STG backend: it takes
-- exactly one reference argument, so this malformed use stays
-- fail-closed with @raise# needs an exception argument@ rather than
-- the old @unknown primop raise#@. The @raise# arity mismatch@
-- spelling pinned here before the WO-Q5 island fold no longer names
-- the emitter diagnostic; the fail-closed refusal itself is unchanged.)
pjRefusal :: IO ()
pjRefusal = do
  decoded <- case decodeDriverInput jvm25Profile InMstg (freezeText pjRaise) of
    Right mm -> return mm
    Left why -> ioError (userError ("raise decode: " ++ why))
  case lintModule decoded of
    Right () -> assert "raise lint clean" True
    Left errs -> ioError (userError ("raise lint: " ++ show (take 3 errs)))
  case evalModule decoded (pjG "kRaise") [] of
    Left _ -> assert "raise refused by oracle" True
    Right _ -> ioError (userError "raise evaluated unexpectedly")
  case resolvePureJvmEntry decoded of
    Right got -> assert "raise entry" (got == "kRaise")
    Left why -> ioError (userError ("raise entry: " ++ why))
  case jvmLinkDrivenModules [(decoded, "kRaise", [])] of
    Left why -> assert "raise refused by backend" ("raise# needs an exception argument" `isInfixOf` why)
    Right _ -> ioError (userError "raise compiled unexpectedly")

-- | Multi-module Lib+Main link: both entries link into one jar,
-- the manifest selects @Main@, live execution prints both values,
-- and duplicate modules are refused.
checkPureJvmMultiModule :: IO ()
checkPureJvmMultiModule = do
  mJava <- lookupEnv "GHC_JVM_JAVA"
  link <- expectRight "lib+main drive+link"
    (compilePureJvmBackend defaultMstgDriverRequest [("Lib.mstg", freezeText pjLibBox, InMstg), ("Main.mstg", freezeText pjMainBox, InMstg)])
  assert "lib+main order" (pjblModules link == ["Main", "Lib"])
  assert "lib+main manifest main" (pjblMainClass link == "bridge/MainMain")
  prog <- expectRight "lib+main program" (jvmLinkDrivenModules [(pjMainBox, "kMain", []), (pjLibBox, "kLib", [])])
  mainBytes <- pjMainBytes "lib+main Main" prog
  libBytes <- case lookup "bridge/LibMain" (jvmClasses prog) of
    Just bytes -> return bytes
    Nothing -> ioError (userError "lib+main: Lib main class missing")
  pjCheckHeader "lib+main Main" mainBytes
  pjCheckHeader "lib+main Lib" libBytes
  assert "lib+main StackMapTable" (hasStackMapTable mainBytes && hasStackMapTable libBytes)
  jar <- expectRight "lib+main jar" (jvmAssembleJar prog)
  assert "lib+main jar magic" (take 4 (BS.unpack jar) == [0x50, 0x4B, 0x03, 0x04])
  assert "lib+main link jar magic" (take 4 (BS.unpack (pjblJar link)) == [0x50, 0x4B, 0x03, 0x04])
  pjManifestMain "lib+main" "bridge.MainMain" jar
  pjManifestMain "lib+main link" "bridge.MainMain" (pjblJar link)
  case compilePureJvmBackend defaultMstgDriverRequest [("A.mstg", freezeText pjMainBox, InMstg), ("B.mstg", freezeText pjMainBox, InMstg)] of
    Left _ -> assert "duplicate module refused" True
    Right _ -> ioError (userError "duplicate module linked unexpectedly")
  case mJava of
    Nothing -> putStrLn "SKIP live lib+main (set GHC_JVM_JAVA)"
    Just java -> do
      tmp <- getTemporaryDirectory
      let dir = tmp </> "ghc-jvm-pure-libmain"
      createDirectoryIfMissing True dir
      BS.writeFile (dir </> "multi.jar") (pjblJar link)
      gotMain <- pjRunJar "lib+main Main" java (dir </> "multi.jar")
      assert "lib+main Main == 42" (gotMain == 42)
      libProg <- expectRight "lib program" (jvmLinkDrivenModules [(pjLibBox, "kLib", [])])
      libJar <- expectRight "lib jar" (jvmAssembleJar libProg)
      BS.writeFile (dir </> "lib.jar") libJar
      gotLib <- pjRunJar "lib+main Lib" java (dir </> "lib.jar")
      assert "lib+main Lib == 42" (gotLib == 42)

-- | Boot-archive probe report: per-stage pass counts over every
-- real @.jstg.json@ module plus the failures that broke the chain.
data BootDirProbe = BootDirProbe
  { prTotal :: !Int
  , prParsed :: !Int
  , prLifted :: !Int
  , prLintClean :: !Int
  , prOptOk :: !Int
  , prLowered :: !Int
  , prFailures :: ![(String, String)]
  } deriving (Show, Eq)

-- | Probe every boot-archive JSTG document through parse, lift,
-- lint, the full 6-pass pipeline and lowering. The stage counter
-- records how far each module got; only stage-5 modules are
-- failure-free.
probeBootArchiveDir :: FilePath -> IO BootDirProbe
probeBootArchiveDir dir = do
  entries <- listDirectory dir
  let docs = sort [dir </> entry | entry <- entries, ".jstg.json" `isSuffixOf` entry]
  outs <- mapM probeOne docs
  let counted (stage :: Int) = length [() | (reached, _) <- outs, reached >= stage]
      bad = [(name, why) | (_, Just (name, why)) <- outs]
  return
    ( BootDirProbe
        (length docs)
        (counted 1)
        (counted 2)
        (counted 3)
        (counted 4)
        (counted 5)
        bad
    )
  where
    probeOne path = do
      eBytes <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
      case eBytes of
        Left err -> return (0, Just (name, "unreadable: " ++ show err))
        Right bytes -> case decodeNameBytes bytes of
          Left why -> return (0, Just (name, "not UTF-8: " ++ why))
          Right text -> case parseJson text of
            Left why -> return (0, Just (name, "JSON refused: " ++ why))
            Right val -> case readAstDocWithEnvelope bootArchiveAstEnvelope val of
              Left why -> return (0, Just (name, "AST refused: " ++ why))
              Right doc
                | astModule doc /= pjModuleNameOfFile (takeFileName path) ->
                    return (1, Just (name, "module mismatch"))
                | otherwise -> case fromJstgDoc jvm25Profile doc of
                    Left why -> return (1, Just (name, "lift refused: " ++ why))
                    Right mm -> case lintModule mm of
                      Left errs -> return (2, Just (name, "lint: " ++ show (take 2 errs)))
                      Right () ->
                        case runMstgPipeline (defaultOptEnv jvm25Profile) defaultPipeline mm of
                          Left errs -> return (3, Just (name, "opt: " ++ show (take 2 errs)))
                          Right opt6 -> case toJstgDoc opt6 of
                            Left why -> return (4, Just (name, "lower refused: " ++ why))
                            Right _ -> return (5, Nothing)
      where
        name = takeFileName path

-- | Module name carried by a @.jstg.json@ (or @.jstg@) file name.
pjModuleNameOfFile :: FilePath -> String
pjModuleNameOfFile name
  | ".jstg.json" `isSuffixOf` name = take (length name - length ".jstg.json") name
  | ".jstg" `isSuffixOf` name = take (length name - length ".jstg") name
  | otherwise = name

-- | Boot-archive probe gate: every real module must clear all
-- five stages with zero failures. Skipped loudly without
-- @GHC_JVM_BOOT_DOCS@.
checkBootArchiveProbe :: IO ()
checkBootArchiveProbe = do
  mDocs <- lookupEnv "GHC_JVM_BOOT_DOCS"
  case mDocs of
    Nothing -> putStrLn "SKIP boot-archive probe (set GHC_JVM_BOOT_DOCS)"
    Just dir -> do
      report <- probeBootArchiveDir dir
      assert "boot probe sees modules" (prTotal report > 0)
      assert "boot probe parses all" (prParsed report == prTotal report)
      assert "boot probe lifts all" (prLifted report == prTotal report)
      assert "boot probe lint-clean all" (prLintClean report == prTotal report)
      assert "boot probe opts all" (prOptOk report == prTotal report)
      assert "boot probe lowers all" (prLowered report == prTotal report)
      forM_ (prFailures report) (\(name, why) -> putStrLn ("PROBE-FAIL " ++ name ++ ": " ++ why))
      assert "boot probe zero failures" (null (prFailures report))

-- | RTS self-check over the Haskell-side boot cache: preload
-- succeeds, the boot and RTS rows are non-empty, and a second
-- preload observes identical row counts. Skipped loudly without
-- the boot-archive paths.
rtsPreloadCheck :: FilePath -> FilePath -> FilePath -> IO ()
rtsPreloadCheck bootJar bcprovJar rtsClassesDir = do
  cache <- expectRight "rtsPreloadCheck preload"
    =<< preloadBootCache bootJar Nothing bcprovJar rtsClassesDir Nothing Nothing
  assert "rts boot entries non-empty" (not (null (pbcBootEntries cache)))
  assert "rts class entries non-empty" (not (null (pbcRtsEntries cache)))
  cache2 <- expectRight "rtsPreloadCheck re-preload"
    =<< preloadBootCache bootJar Nothing bcprovJar rtsClassesDir Nothing Nothing
  assert "rts preload deterministic (boot)"
    (length (pbcBootEntries cache) == length (pbcBootEntries cache2))
  assert "rts preload deterministic (rts)"
    (length (pbcRtsEntries cache) == length (pbcRtsEntries cache2))

-- | RTS self-check gate: resolves the boot-archive paths from the
-- environment.
checkRtsSelfCheckGate :: IO ()
checkRtsSelfCheckGate = do
  mBoot <- lookupEnv "GHC_JVM_BOOT_ARCHIVE_JAR"
  mBcprov <- lookupEnv "GHC_JVM_BCPROV_JAR"
  mRts <- lookupEnv "GHC_JVM_RTS_CLASSES_DIR"
  case (mBoot, mBcprov, mRts) of
    (Just bootJar, Just bcprovJar, Just rtsDir) -> rtsPreloadCheck bootJar bcprovJar rtsDir
    _ -> putStrLn "SKIP RTS self-check (set GHC_JVM_BOOT_ARCHIVE_JAR GHC_JVM_BCPROV_JAR GHC_JVM_RTS_CLASSES_DIR)"

-- ------------------------------------------------------------ SrcLoc file rewrite

-- | Synthetic fixtures for the @SrcLoc@ 3rd-argument normalization:
-- @srcFile@ carries a @/nix/store/.../libraries/...@ path,
-- @srcThunk@ unpacks it, and @useLoc@ names it in @SrcLoc@ 3rd
-- position. The raw paths pin 'normalizeNixStoreLibraryPath'
-- directly; the hex forms below are what 'readAstDoc' produces, so
-- every 'rewriteSrcLocFileArgs' fixture uses the encoded form.
srclocStoreBytes :: String
srclocStoreBytes =
  "/nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-probe/libraries/base/Probe.hs"

srclocNormBytes :: String
srclocNormBytes = "libraries/base/Probe.hs"

-- | Hex-encode a raw string the way @bytes@ fields arrive from
-- 'readAstDoc': even-length lowercase hex.
srclocHexEncode :: String -> String
srclocHexEncode = concatMap encodeChar
  where
    encodeChar c = pad (go (fromEnum c) "")
    go 0 acc = acc
    -- Total hex digit: 'n `mod` 16' is always 0..15, and 'atMay'
    -- fails closed to '0' instead of throwing. See Note [Total List Indexing].
    go n acc = go (n `div` 16) (hexDigit (n `mod` 16) : acc)
    hexDigit i = case atMay "0123456789abcdef" i of
      Just d -> d
      Nothing -> '0'
    pad digits = case digits of
      [] -> "00"
      [d] -> ['0', d]
      _ | even (length digits) -> digits
        | otherwise -> '0' : digits

srclocStoreHexBytes :: String
srclocStoreHexBytes = srclocHexEncode srclocStoreBytes

srclocNormHexBytes :: String
srclocNormHexBytes = srclocHexEncode srclocNormBytes

srclocIdent :: String -> AstIdent
srclocIdent name =
  AstIdent BindingEntity (Just "u") (Just "M") "v" name Nothing Nothing

srclocStringBinder :: String -> Bool -> AstBinder
srclocStringBinder name exported =
  AstBinder (srclocIdent name) [AstRep "addr"] (Just exported)

srclocCodeBinder :: String -> AstBinder
srclocCodeBinder name =
  AstBinder (srclocIdent name) [AstRep "lifted"] (Just False)

srclocConIdent :: AstIdent
srclocConIdent =
  AstIdent ConstructorEntity (Just "ghc-internal")
    (Just "GHC.Internal.Stack.Types") "d" "SrcLoc" Nothing Nothing

srclocUnpackIdent :: AstIdent
srclocUnpackIdent =
  AstIdent BindingEntity (Just "ghc-internal")
    (Just "GHC.Internal.CString") "v" "unpackCString#" Nothing Nothing

srclocLit :: AstArg
srclocLit = AstLitArg (CharLiteral "x")

srclocThunk :: String -> String -> AstBind
srclocThunk thunkName stringName =
  AstBind (srclocCodeBinder thunkName)
    (AstClosure "updatable" "" [] []
      (AstApp srclocUnpackIdent [AstVar (srclocIdent stringName)])
      Nothing Nothing)

srclocUser :: String -> String -> AstBind
srclocUser bindName fileName =
  AstBind (srclocCodeBinder bindName)
    (AstConRhs "" srclocConIdent
      [ srclocLit, srclocLit, AstVar (srclocIdent fileName)
      , srclocLit, srclocLit, srclocLit, srclocLit
      ]
      Nothing)

srclocOtherUser :: String -> String -> AstBind
srclocOtherUser bindName stringName =
  AstBind (srclocCodeBinder bindName)
    (AstClosure "updatable" "" [] []
      (AstApp (srclocIdent "useString") [AstVar (srclocIdent stringName)])
      Nothing Nothing)

srclocDoc :: [(AstBinder, String)] -> [AstBind] -> AstDoc
srclocDoc strings binds =
  AstDoc "2.2-draft" "u" "M" []
    ([AstString binder bytes | (binder, bytes) <- strings]
      ++ [AstBindGroup False binds])
    [] [] []

srclocStringBytes :: AstDoc -> String -> Maybe String
srclocStringBytes doc name =
  case concatMap fromItem (astItems doc) of
    [bytes] -> Just bytes
    _ -> Nothing
  where
    fromItem (AstString binder bytes)
      | identName (AstA.binderIdent binder) == name = [bytes]
    fromItem _ = []

srclocConArgs :: AstDoc -> String -> Maybe [AstArg]
srclocConArgs doc name =
  case concatMap fromItem (astItems doc) of
    [args] -> Just args
    _ -> Nothing
  where
    fromItem (AstBindGroup _ group) = concatMap fromBind group
    fromItem _ = []
    fromBind (AstBind binder (AstConRhs _ _ args _))
      | identName (AstA.binderIdent binder) == name = [args]
    fromBind _ = []

srclocClosureBody :: AstDoc -> String -> Maybe AstExpr
srclocClosureBody doc name =
  case concatMap fromItem (astItems doc) of
    [body] -> Just body
    _ -> Nothing
  where
    fromItem (AstBindGroup _ group) = concatMap fromBind group
    fromItem _ = []
    fromBind (AstBind binder (AstClosure _ _ _ _ body _ _))
      | identName (AstA.binderIdent binder) == name = [body]
    fromBind _ = []

srclocTopBinder :: AstDoc -> String -> Maybe AstBinder
srclocTopBinder doc name =
  case concatMap fromItem (astItems doc) of
    [binder] -> Just binder
    _ -> Nothing
  where
    fromItem (AstString binder _)
      | identName (AstA.binderIdent binder) == name = [binder]
    fromItem (AstBindGroup _ group) = concatMap fromBind group
    fromItem _ = []
    fromBind (AstBind binder _)
      | identName (AstA.binderIdent binder) == name = [binder]
    fromBind _ = []

srclocArg2Name :: [AstArg] -> Maybe String
srclocArg2Name [_, _, AstVar var, _, _, _, _] =
  Just (identName var)
srclocArg2Name _ = Nothing

checkSrcLocNormalize :: IO ()
checkSrcLocNormalize = do
  assert "nix store library path normalizes"
    (normalizeNixStoreLibraryPath srclocStoreBytes == srclocNormBytes)
  assert "relative library path is untouched"
    (normalizeNixStoreLibraryPath srclocNormBytes == srclocNormBytes)
  assert "nix store path without libraries is untouched"
    (normalizeNixStoreLibraryPath "/nix/store/eeee-other/x.hs"
      == "/nix/store/eeee-other/x.hs")
  assert "empty path is untouched" (normalizeNixStoreLibraryPath "" == "")
  checkSrclocPrivateDirect
  checkSrclocPrivateThunk
  checkSrclocExportedShared
  checkSrclocOrdinaryShared
  checkSrclocArg0Shared

checkSrclocPrivateDirect :: IO ()
checkSrclocPrivateDirect = do
  let doc = srclocDoc [(srclocStringBinder "srcFile" False, srclocStoreHexBytes)]
              [srclocUser "useLoc" "srcFile"]
      fixed = rewriteSrcLocFileArgs doc
  assert "private direct file normalizes in place"
    (srclocStringBytes fixed "srcFile" == Just srclocNormHexBytes)
  assert "private direct rewrite adds no items"
    (length (astItems fixed) == length (astItems doc))
  assert "private direct rewrite is idempotent"
    (rewriteSrcLocFileArgs fixed == fixed)
  case srclocConArgs fixed "useLoc" >>= srclocArg2Name of
    Just "srcFile" -> pure ()
    other -> ioError (userError ("private direct arg2 moved: " ++ show other))

checkSrclocPrivateThunk :: IO ()
checkSrclocPrivateThunk = do
  let doc = srclocDoc [(srclocStringBinder "srcFile" False, srclocStoreHexBytes)]
              [srclocThunk "srcThunk" "srcFile", srclocUser "useLoc" "srcThunk"]
      fixed = rewriteSrcLocFileArgs doc
  assert "private thunk file normalizes in place"
    (srclocStringBytes fixed "srcFile" == Just srclocNormHexBytes)
  assert "private thunk rewrite adds no items"
    (length (astItems fixed) == length (astItems doc))
  assert "private thunk rewrite is idempotent"
    (rewriteSrcLocFileArgs fixed == fixed)
  case srclocConArgs fixed "useLoc" >>= srclocArg2Name of
    Just "srcThunk" -> pure ()
    other -> ioError (userError ("private thunk arg2 moved: " ++ show other))
  assert "private thunk body is untouched"
    (srclocClosureBody fixed "srcThunk"
      == Just (AstApp srclocUnpackIdent [AstVar (srclocIdent "srcFile")]))

checkSrclocExportedShared :: IO ()
checkSrclocExportedShared = do
  let doc = srclocDoc [(srclocStringBinder "srcFile" True, srclocStoreHexBytes)]
              [srclocThunk "srcThunk" "srcFile", srclocUser "useLoc" "srcThunk"]
      fixed = rewriteSrcLocFileArgs doc
  assert "exported string bytes stay untouched"
    (srclocStringBytes fixed "srcFile" == Just srclocStoreHexBytes)
  assert "exported thunk body stays untouched"
    (srclocClosureBody fixed "srcThunk"
      == Just (AstApp srclocUnpackIdent [AstVar (srclocIdent "srcFile")]))
  addrName <- case srclocSynthAddrs fixed of
    [name] -> pure name
    names -> ioError (userError ("exported rewrite mints one addr: " ++ show names))
  assert "exported rewrite mints a normalized addr"
    (srclocStringBytes fixed addrName == Just srclocNormHexBytes)
  case srclocTopBinder fixed addrName of
    Just binder -> assert "synthetic addr is not exported"
      (AstA.binderExported binder == Just False)
    Nothing -> ioError (userError "synthetic addr binder is missing")
  thunkName <- case srclocSynthThunks fixed of
    [name] -> pure name
    names -> ioError (userError ("exported rewrite mints one thunk: " ++ show names))
  case srclocTopBinder fixed thunkName of
    Just binder -> assert "synthetic thunk is not exported"
      (AstA.binderExported binder == Just False)
    Nothing -> ioError (userError "synthetic thunk binder is missing")
  assert "synthetic thunk unpacks the synthetic addr"
    (srclocClosureBody fixed thunkName
      == Just (AstApp srclocUnpackIdent [AstVar (srclocIdent addrName)]))
  case srclocConArgs fixed "useLoc" >>= srclocArg2Name of
    Just name | name == thunkName -> pure ()
    other -> ioError (userError ("exported arg2 mispointed: " ++ show other))
  assert "exported rewrite adds addr plus one thunk group"
    (length (astItems fixed) == length (astItems doc) + 2)
  assert "exported rewrite is idempotent"
    (rewriteSrcLocFileArgs fixed == fixed)

checkSrclocOrdinaryShared :: IO ()
checkSrclocOrdinaryShared = do
  let doc = srclocDoc [(srclocStringBinder "srcFile" False, srclocStoreHexBytes)]
              [ srclocThunk "srcThunk" "srcFile"
              , srclocUser "useLoc" "srcThunk"
              , srclocOtherUser "ordinaryString" "srcFile"
              ]
      fixed = rewriteSrcLocFileArgs doc
  assert "shared string bytes stay untouched"
    (srclocStringBytes fixed "srcFile" == Just srclocStoreHexBytes)
  assert "shared thunk body stays untouched"
    (srclocClosureBody fixed "srcThunk"
      == Just (AstApp srclocUnpackIdent [AstVar (srclocIdent "srcFile")]))
  addrName <- case srclocSynthAddrs fixed of
    [name] -> pure name
    names -> ioError (userError ("shared rewrite mints one addr: " ++ show names))
  assert "shared rewrite mints a normalized addr"
    (srclocStringBytes fixed addrName == Just srclocNormHexBytes)
  thunkName <- case srclocSynthThunks fixed of
    [name] -> pure name
    names -> ioError (userError ("shared rewrite mints one thunk: " ++ show names))
  case srclocConArgs fixed "useLoc" >>= srclocArg2Name of
    Just name | name == thunkName -> pure ()
    other -> ioError (userError ("shared arg2 mispointed: " ++ show other))
  assert "ordinary user still references the original string"
    (srclocClosureBody fixed "ordinaryString"
      == Just (AstApp (srclocIdent "useString") [AstVar (srclocIdent "srcFile")]))
  assert "shared rewrite is idempotent"
    (rewriteSrcLocFileArgs fixed == fixed)

checkSrclocArg0Shared :: IO ()
checkSrclocArg0Shared = do
  let user = AstBind (srclocCodeBinder "useLoc")
        (AstConRhs "" srclocConIdent
          [ AstVar (srclocIdent "srcFile"), srclocLit
          , AstVar (srclocIdent "srcFile")
          , srclocLit, srclocLit, srclocLit, srclocLit
          ]
          Nothing)
      doc = srclocDoc [(srclocStringBinder "srcFile" False, srclocStoreHexBytes)]
              [user]
      fixed = rewriteSrcLocFileArgs doc
  assert "arg0-shared string bytes stay untouched"
    (srclocStringBytes fixed "srcFile" == Just srclocStoreHexBytes)
  addrName <- case srclocSynthAddrs fixed of
    [name] -> pure name
    names -> ioError (userError ("arg0 rewrite mints one addr: " ++ show names))
  assert "arg0 rewrite mints no thunk"
    (null (srclocSynthThunks fixed))
  assert "arg0 rewrite mints a normalized addr"
    (srclocStringBytes fixed addrName == Just srclocNormHexBytes)
  case srclocConArgs fixed "useLoc" of
    Just [AstVar arg0, _, AstVar arg2, _, _, _, _] -> do
      assert "arg0 still references the original string"
        (identName arg0 == "srcFile")
      assert "only arg2 is repointed at the synthetic addr"
        (identName arg2 == addrName)
    other -> ioError (userError ("arg0 rewrite mispointed: " ++ show other))
  assert "arg0 rewrite is idempotent"
    (rewriteSrcLocFileArgs fixed == fixed)

srclocSynthAddrs :: AstDoc -> [String]
srclocSynthAddrs doc = concatMap fromItem (astItems doc)
  where
    fromItem (AstString binder _)
      | "$srclocFile" `isSuffixOf` identName (AstA.binderIdent binder) =
          [identName (AstA.binderIdent binder)]
    fromItem _ = []

srclocSynthThunks :: AstDoc -> [String]
srclocSynthThunks doc = concatMap fromItem (astItems doc)
  where
    fromItem (AstBindGroup _ group) = concatMap fromBind group
    fromItem _ = []
    fromBind (AstBind binder _)
      | "$srclocThunk" `isSuffixOf` identName (AstA.binderIdent binder) =
          [identName (AstA.binderIdent binder)]
    fromBind _ = []

generalSrcLocFixture :: FilePath
generalSrcLocFixture =
  "tests/e2e/fixtures-finished-method/native-user-error/Main.jstg.json"

generalSrcLocStorePath :: String
generalSrcLocStorePath =
  "/nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-probe/libraries/base/Main.hs"

-- | Point the fixture's @main8@ SrcLoc file string at a store path,
-- keeping or dropping the exported marks for the shared/private
-- shapes. Byte and flag edits never change admission (identities and
-- shapes are untouched).
generalSrcLocSwap :: AstDoc -> Bool -> AstDoc
generalSrcLocSwap doc exported = doc { astItems = map swap (astItems doc) }
  where
    storeHex = srclocHexEncode generalSrcLocStorePath
    swap item = case item of
      AstString binder _
        | identName (AstA.binderIdent binder) == "main8" ->
            AstString (binder { AstA.binderExported = Just exported }) storeHex
      AstBindGroup rec group ->
        AstBindGroup rec (map debind group)
      _ -> item
    debind bind@(AstBind binder rhs)
      | identName (AstA.binderIdent binder) == "main7" =
          AstBind (binder { AstA.binderExported = Just exported }) rhs
      | otherwise = bind

-- | End-to-end @SrcLoc@ normalization through the general native
-- compiler path: the @native-user-error@ fixture document is admitted
-- by 'produceEnvelopeNative' (the module-envelope producer the
-- @jvm-unknown-java25-ghc@ CLI drives for every non-Hello module), so
-- a store-path @SrcLoc@ file string exercises the general lowering
-- with both the exported (shared) and the privatized shape. The
-- emitted envelope must reference the normalized @libraries/...@
-- bytes at every @SrcLoc@ position; the private shape must carry no
-- store-path bytes at all, while the shared shape keeps the
-- original binding untouched (a synthetic copy carries the
-- normalized bytes).
checkGeneralEnvelopeSrcLocParity :: IO ()
checkGeneralEnvelopeSrcLocParity = do
  text <- readFile generalSrcLocFixture
  jval <- case parseJson text of
    Left why -> ioError (userError ("general envelope fixture is not JSON: " ++ why))
    Right v -> pure v
  doc <- case readAstDoc jval of
    Left why -> ioError (userError ("general envelope fixture is not JSTG: " ++ why))
    Right d -> pure d
  let hex64 c = replicate 64 c
      storeHex = srclocHexEncode generalSrcLocStorePath
      normHex = srclocHexEncode "libraries/base/Main.hs"
      runFixture label input =
        case produceEnvelopeNative (hex64 'e') (hex64 'f') jval input of
          Left refusal -> ioError
            (userError ("general envelope declined " ++ label ++ ": " ++ show refusal))
          Right env -> pure (show env)
  sharedShown <- runFixture "shared" (generalSrcLocSwap doc True)
  assert "shared shape keeps the original string untouched"
    (storeHex `isInfixOf` sharedShown)
  assert "shared shape mints a normalized synthetic copy"
    (normHex `isInfixOf` sharedShown && "$srclocFile" `isInfixOf` sharedShown)
  privateShown <- runFixture "private" (generalSrcLocSwap doc False)
  assert "private shape carries no store-path bytes"
    (not (storeHex `isInfixOf` privateShown))
  assert "private shape carries the normalized bytes"
    (normHex `isInfixOf` privateShown)

-- ------------------------------------------------------------ DEFAULT-only alg guard (T5913/T7126)

-- | A DEFAULT-only algebraic case dispatches nothing: the scrutinee is
-- already WHNF, but WHNF is not necessarily a Con — GHC leaves a
-- single-method dictionary as a bare function Pap forced and bound as-is
-- here (T5913/T7126 superclass selection). A checkcast would fault on such
-- values. This pins the mirror of the @Codegen.java@ alg guard
-- (@if (!alts.isEmpty())@ over non-DEFAULT alts): with zero data alts the
-- tag dispatch (and its @checkcast Con@) is absent; with data alts present
-- the dispatch carries exactly one @checkcast Con@. The native List lane
-- (@ModuleRefCaseLower@: only the exact two-data-alt lane dispatches,
-- otherwise @Right []@) and the algebraic lane (refuses anything but exact
-- Leaf/Branch data arms) both satisfy this.
-- Synthetic @[List]@ scrutinee fixtures for the production
-- @lowerRefCaseMethods@ guard under test. Both fixtures case on
-- @(mkList [])@ and print @[]@; the DEFAULT-only fixture has no data
-- alternatives while the control has the @[]@/@:@ data alternatives.
algLifted :: AstRep
algLifted = AstRep "lifted"

algListTc :: AstIdent
algListTc = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "List" Nothing Nothing

algNilCon :: AstIdent
algNilCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "[]" Nothing Nothing

algConsCon :: AstIdent
algConsCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" ":" Nothing Nothing

algLocalBinder :: String -> AstBinder
algLocalBinder name =
  AstBinder (AstIdent BindingEntity Nothing Nothing "v" name Nothing Nothing) [algLifted] Nothing

algTopLM :: String -> LM.Identity
algTopLM name = LM.Identity "binding" "main" "Main" name "v" Nothing Nothing

-- | Lower one synthetic @List@ case fixture through production
-- @lowerRefCaseMethods@ and report whether any emitted method carries
-- the @FCheckCast "ghcjvm.rts.Con"@ tag dispatch. The alternative
-- shapes are @(constructor, binders)@ pairs sharing one @putStrLn []@
-- right-hand side.
algLowerConCheckcasts :: String -> [(AstAltCon, [AstBinder])] -> IO [Bool]
algLowerConCheckcasts name altSpecs = do
  let putStrLnI = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.System.IO") "v" "putStrLn" Nothing Nothing
      nilWorkerI = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "v" "[]" Nothing Nothing
      mkListI = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.List") "v" "mkList" Nothing Nothing
      rhs = AstApp putStrLnI [AstVar nilWorkerI]
      alts = [AstAlt con binders rhs | (con, binders) <- altSpecs]
      body = AstCase
        (AstApp mkListI [AstVar nilWorkerI])
        (algLocalBinder "wild")
        (AlgAlt algListTc)
        alts
      clo = AstClosure "reentrant" "dont-care" [] [algLocalBinder "xs"] body (Just [algLifted]) Nothing
      bind = AstBind
        (AstBinder (AstIdent BindingEntity (Just "main") (Just "Main") "v" name Nothing Nothing) [algLifted] (Just True))
        clo
      doc = AstDoc
        { astVersion = "2.2-draft"
        , astUnit = "main"
        , astModule = "Main"
        , astHeader = []
        , astItems = [AstBindGroup False [bind]]
        , astConstructors =
            [ AstConstructor algNilCon algListTc 1 0 (AstA.FieldReps [])
            , AstConstructor algConsCon algListTc 2 2 (AstA.FieldReps [algLifted, algLifted])
            ]
        , astTycons = [AstTycon algListTc [(algNilCon, 1), (algConsCon, 2)]]
        , astExternals =
            [ AstExternal putStrLnI 0 "absent" "other" (Just [algLifted]) Nothing
            , AstExternal mkListI 1 "absent" "other" (Just [algLifted]) Nothing
            , AstExternal nilWorkerI 0 "constructor" "con-worker" (Just [algLifted]) Nothing
            ]
        }
      ident = algTopLM name
      mkListLM = LM.Identity "binding" "ghc-internal" "GHC.Internal.List" "mkList" "v" Nothing Nothing
      putStrLnLM = LM.Identity "binding" "ghc-internal" "GHC.Internal.System.IO" "putStrLn" "v" Nothing Nothing
      nilLM = LM.Identity "binding" "ghc-internal" "GHC.Internal.Types" "[]" "v" Nothing Nothing
      req = ModuleRequest
        { mrUnit = "main"
        , mrModule = "Main"
        , mrDocHash = replicate 64 'e'
        , mrSrcHash = replicate 64 'f'
        , mrBlockEntries = []
        , mrProgramEntry = Nothing
        , mrImports = []
        , mrStatics =
            [ LM.StaticEntry putStrLnLM "closure"
            , LM.StaticEntry nilLM "static"
            , LM.StaticEntry mkListLM "closure"
            ]
        , mrStaticDefs = []
        , mrConstructors = []
        , mrLiterals = []
        , mrBindings = []
        , mrInventory = []
        , mrRefusedBindings = []
        , mrRefusedRefs = []
        , mrBodyAlts = []
        }
  expectedLabel <- case sourceLabel doc ident of
    Left why -> ioError (userError ("alg fixture label refused: " ++ take 200 why))
    Right v -> pure v
  assert "alg fixture binds at label 0" (expectedLabel == 0)
  layout <- case caseResumeLayout doc ident of
    Left why -> ioError (userError ("alg fixture layout refused: " ++ take 200 why))
    Right v -> pure v
  assert "alg fixture resume layout is derived" (layout == [(1, 0, 0)])
  let alt = RefCaseBodyAlt
        { rbaIdent = ident
        , rbaLabel = expectedLabel
        , rbaKind = entryKind clo
        , rbaArity = 1
        , rbaInfoIndex = fromInteger expectedLabel
        , rbaRefs = caseGlobalRefs body
        , rbaCaptures = []
        , rbaArgSpells = ["lifted"]
        , rbaResultReps = ["lifted"]
        , rbaResumes = [CaseResume (expectedLabel + 1) 1 0]
        }
  methods <- case lowerRefCaseMethods doc req alt of
    Left why -> ioError (userError ("alg fixture lowering refused: " ++ take 200 why))
    Right v -> pure v
  assert "alg fixture lowers to at least one method" (not (null methods))
  pure (map (any (== FCheckCast "ghcjvm.rts.Con") . fmCode) methods)

checkAlgDefaultOnlySkipsConCheckcast :: IO ()
checkAlgDefaultOnlySkipsConCheckcast = do
  defaultOnly <- algLowerConCheckcasts "consumeD" [(DefaultAlt, [])]
  assert "DEFAULT-only alg emits at least one method" (not (null defaultOnly))
  assert "DEFAULT-only alg emits no Con checkcast" (not (or defaultOnly))
  withData <- algLowerConCheckcasts "consumeC"
    [ (DataAlt algNilCon, [])
    , (DataAlt algConsCon, [algLocalBinder "f1", algLocalBinder "f2"])
    ]
  assert "data-alternative control emits at least one method" (not (null withData))
  assert "data-alternative control carries its Con checkcast" (or withData)

-- ------------------------------------------------------------ Stock $HC adapter normalizations (T19667/T3731)

-- | @-fhpc@ is never silently stripped (ADR 0010 §1, T19667): it is
-- forwarded to @ghc-jvm-frontend@, which refuses it loudly. Mirrors
-- @parse_invocation@ in @scripts/ghc_testsuite_hc_wrapper.py@.
checkStockHcFhpcRefused :: IO ()
checkStockHcFhpcRefused = do
  res <- parseStockInvocation "." ["-O0", "-fhpc", "Main.hs", "-o", "prog"]
  case res of
    Left why -> ioError (userError ("-fhpc parse refused: " ++ why))
    Right inv -> do
      assert "-fhpc is forwarded, never silently stripped" ("-fhpc" `elem` siForward inv)
      assert "source still forwarded" ("Main.hs" `elem` siSources inv)
      assert "other flags still forwarded" ("-O0" `elem` siForward inv)

-- | Frontend stderr passes through byte-for-byte except the internal
-- hook line (INV-TEST-003). The T3731 duplicate was fixed at its source
-- (probe depanal silenced in @ghc-jvm-frontend@), never here: the
-- doubled @GHC-52083@ errors of @polykinds/T22743.stderr@ must survive
-- untouched. Mirrors @clean_frontend_stderr@ in
-- @scripts/ghc_testsuite_hc_wrapper.py@.
checkStockHcStderrPassthrough :: IO ()
checkStockHcStderrPassthrough = do
  let hook = "ghc-jvm-frontend: wrote 2 documents: Main Util\n"
      warn = "T3731.hs:4:15: warning: [GHC-53692]\n    -XOverlappingInstances is deprecated\n"
  assert "hook line is stripped, diagnostics untouched"
    (cleanFrontendStderr (hook ++ warn) == warn)
  let block = "T22743.hs:10:1: error: [GHC-52083]\n    The binder 'x'\n    cannot be assigned a fixed runtime representation.\n"
      doubled = "\n" ++ block ++ "\n" ++ block
  assert "repeated legitimate errors preserved byte-for-byte"
    (cleanFrontendStderr doubled == doubled)

-- | CLI emission mode: write the sample classes plus a sample bundle
-- so a JVM harness can load @hs.main.ArithSample@,
-- @hs.main.RichSample@ and @hs.main.ModuleSample@, instantiate each
-- with @Info@, @Object@ and @Info@ arrays (the module sample needs
-- one statics slot for its CAF), execute the terminating @run@ arms
-- on the real RTS @Fiber@, and open @SampleBundle.jar@ through
-- @JarFile@. The envelope legs additionally write @HelloPure.jar@
-- and @PureMultiModule.jar@ for the end-to-end JVM legs, plus
-- @HelloStandalonePure.jar@ (the Step 7-8 standalone executable the
-- JVM harness runs with @java -jar@), plus @HelloFromSourcePure.jar@
-- and @HelloChangedFromSourcePure.jar@ (the Step 9 fresh and changed
-- greeting source-to-JAR executables the JVM harness runs with
-- @java -jar@).
emitArithmetic :: FilePath -> IO ()
emitArithmetic dir = do
  bytes <- sampleBytes
  cls <- parseOrDie bytes
  checkStructure cls
  checkRich
  checkModule
  checkJar
  checkEnvelopePackager
  rich <- richBytes
  modul <- moduleBytes
  bundle <- sampleJar
  longBundle <- case writeJar (Just longMainClass) [("hs/main/ArithSample.class", bytes)] of
    Left why -> ioError (userError ("long manifest jar refused: " ++ why))
    Right jar -> pure jar
  env <- helloEnvelope
  helloJar <- case packageEnvelopesToJar (Just "ghcjvm.rts.JarMain") [env] of
    Left why -> ioError (userError ("hello jar refused: " ++ why))
    Right jar -> pure jar
  multiJar <- case packageEnvelopesToJar Nothing [pureHelperEnv, pureMainEnv] of
    Left why -> ioError (userError ("pure multi-module jar refused: " ++ why))
    Right jar -> pure jar
  let outDir = dir </> "hs" </> "main"
      arithFile = outDir </> "ArithSample.class"
      richFile = outDir </> "RichSample.class"
      moduleFile = outDir </> "ModuleSample.class"
      bundleFile = dir </> "SampleBundle.jar"
      longFile = dir </> "SampleLongManifest.jar"
      helloFile = dir </> "HelloPure.jar"
      multiFile = dir </> "PureMultiModule.jar"
  createDirectoryIfMissing True outDir
  BS.writeFile arithFile bytes
  putStrLn ("ClassFileWriterCheck: wrote " ++ arithFile)
  BS.writeFile richFile rich
  putStrLn ("ClassFileWriterCheck: wrote " ++ richFile)
  BS.writeFile moduleFile modul
  putStrLn ("ClassFileWriterCheck: wrote " ++ moduleFile)
  BS.writeFile bundleFile bundle
  putStrLn ("ClassFileWriterCheck: wrote " ++ bundleFile)
  BS.writeFile longFile longBundle
  putStrLn ("ClassFileWriterCheck: wrote " ++ longFile)
  BS.writeFile helloFile helloJar
  putStrLn ("ClassFileWriterCheck: wrote " ++ helloFile)
  BS.writeFile multiFile multiJar
  putStrLn ("ClassFileWriterCheck: wrote " ++ multiFile)
  writeLooseClasses dir [env, pureHelperEnv, pureMainEnv]
  testExecutableJarAssembler dir
  testPureSourceToJar dir
  testPureBoundCorpusAndCli dir
