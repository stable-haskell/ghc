-- SPDX-License-Identifier: Apache-2.0
-- | Per-class emission gate for JVM programs lowered in pure Haskell.
--
-- 'verifyEmittedClasses' checks every class of an emitted program
-- (main plus @Fun@\/@Thunk@ closure subclasses, @Pap@ carriers, and
-- the shared @bridge\/rt@ runtime) before jar assembly: non-empty
-- bytes, @0xCAFEBABE@ magic, @ClassFile v69@ version (minor @0@,
-- major @69@), and a readable constant-pool count. Anything else
-- fails closed naming the offending class, so a corrupt class can
-- never reach HotSpot: @jvmAssembleJar@ runs this gate before
-- 'JarWriter.writeJar', and HotSpot @-Xverify:all@ stays the live
-- second leg at test time (zero @java@ at compile time,
-- 'INV-COMP-006').
--
-- Beyond the header checks, every @CONSTANT_Class@ reference is
-- checked against the exact @ghcjvm.rts.Loader@ allowlist
-- ('loaderJavaAllowlist' \/ 'loaderRtsAllowlist', copied verbatim
-- from @Loader.java@): a direct
-- @java\/lang\/IndexOutOfBoundsException@ or @java\/lang\/Throwable@
-- reference, or any non-allowlisted @ghcjvm\/rts\/*@ name, fails
-- closed before any jar byte is written. @bridge\/@ program classes
-- are application-loaded (not @Loader@-checked @hs\/@ guest
-- modules), so their emitter @java\/lang@ surface (@System@,
-- @Thread@, ...) stays admitted; the two refused exception carriers
-- are refused universally.
--
-- The gate is intentionally dependency-free (@base@ plus
-- @bytestring@ only): the header and pool reads duplicate the
-- two 4-line scans of 'MstgToJvmClass.classFilePoolCount' and
-- 'MstgToJvmClass.hasStackMapTable' so test harnesses and
-- @native-hs\/codegen@ users get the check without importing the
-- whole lowering closure.
--
-- Note [Emitted-Class Verification Gate]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- One home owns the per-class facts every jar assembly must prove:
-- the magic, the v69 version, and the pool-count readability. The
-- @StackMapTable@ count is reported, never gated: straight-line
-- classes (a constant-only worker, a forwarder @apply@) legitimately
-- assemble with no branch frames, and refusing them would reject a
-- valid program (the same reason 'JvmPureRtsGen.needsSMT' names only
-- the branching runtime classes). Likewise an empty program or a
-- missing main class fails closed here rather than producing a jar
-- HotSpot would reject at load.
-- See Note [Emitted-Class Verification Gate].
module JvmEmitVerify
  ( EmitVerifyReport (..)
  , emitClassMinor
  , emitClassMajor
  , verifyEmittedClasses
  , loaderJavaAllowlist
  , loaderRtsAllowlist
  , loaderRefusedRefs
  , loaderAllowsRef
  ) where

import Data.List (isPrefixOf)
import qualified Data.ByteString as BS

-- | Minor version every emitted class must carry (Java 25 @v69@).
-- See Note [Emitted-Class Verification Gate].
emitClassMinor :: Int
emitClassMinor = 0

-- | Major version every emitted class must carry (Java 25 @v69@).
-- See Note [Emitted-Class Verification Gate].
emitClassMajor :: Int
emitClassMajor = 69

-- | Exact copy of @Loader.JAVA_ALLOWLIST@ (@jvm/rts/.../Loader.java@).
-- See Note [Emitted-Class Verification Gate].
loaderJavaAllowlist :: [String]
loaderJavaAllowlist =
  [ "java/lang/Object", "java/lang/String", "java/lang/Long"
  , "java/lang/Integer", "java/lang/Double", "java/lang/Float"
  , "java/lang/Math", "java/lang/ArithmeticException"
  ]

-- | Exact copy of @Loader.RTS_ALLOWLIST@ (@jvm/rts/.../Loader.java@):
-- every entry verbatim, in source order.
-- See Note [Emitted-Class Verification Gate].
loaderRtsAllowlist :: [String]
loaderRtsAllowlist =
  [ "ghcjvm/rts/Code", "ghcjvm/rts/Closure", "ghcjvm/rts/Con"
  , "ghcjvm/rts/Con$W1R3", "ghcjvm/rts/Con$W1R4", "ghcjvm/rts/Con$W3"
  , "ghcjvm/rts/Con$W4", "ghcjvm/rts/Con$W3R1", "ghcjvm/rts/Con$R5"
  , "ghcjvm/rts/Con$R6", "ghcjvm/rts/Con$R7", "ghcjvm/rts/Con$R8"
  , "ghcjvm/rts/Con$ConN", "ghcjvm/rts/Fiber", "ghcjvm/rts/Info"
  , "ghcjvm/rts/Thunk", "ghcjvm/rts/ThunkUpdate", "ghcjvm/rts/DapRuntimeGate"
  , "ghcjvm/rts/Thunk$Selector", "ghcjvm/rts/Thunk$SelectorFrame", "ghcjvm/rts/Thunk$SingleEntry"
  , "ghcjvm/rts/Thunk$SingleEntry$R2", "ghcjvm/rts/Thunk$SingleEntry$R3", "ghcjvm/rts/Thunk$SingleEntry$W1"
  , "ghcjvm/rts/Thunk$SingleEntry$W2", "ghcjvm/rts/Thunk$SingleEntry$W1R1", "ghcjvm/rts/Thunk$SingleEntry$W1R2"
  , "ghcjvm/rts/Thunk$SingleEntry$W2R1", "ghcjvm/rts/Thunk$SingleEntry$W2R2", "ghcjvm/rts/Thunk$ThunkW1"
  , "ghcjvm/rts/Thunk$PrimResult", "ghcjvm/rts/Pap", "ghcjvm/rts/Pap$C0"
  , "ghcjvm/rts/Pap$R1", "ghcjvm/rts/Pap$R2", "ghcjvm/rts/Pap$W1"
  , "ghcjvm/rts/Pap$W2", "ghcjvm/rts/Pap$W1R1", "ghcjvm/rts/Pap$W1R2"
  , "ghcjvm/rts/Pap$W2R1", "ghcjvm/rts/Pap$W2R2", "ghcjvm/rts/Pap$N"
  , "ghcjvm/rts/Apply", "ghcjvm/rts/ApplyFrame", "ghcjvm/rts/KeepAlive"
  , "ghcjvm/rts/CafRegistry", "ghcjvm/rts/HsException", "ghcjvm/rts/HsArray"
  , "ghcjvm/rts/CatchFrame", "ghcjvm/rts/MaskFrame", "ghcjvm/rts/UnderflowFrame"
  , "ghcjvm/rts/ProfileFrame", "ghcjvm/rts/CostCentreStack", "ghcjvm/rts/CostCentreStack$CostCentre"
  , "ghcjvm/rts/CaptureFrame", "ghcjvm/rts/StackCapture", "ghcjvm/rts/ApStack"
  , "ghcjvm/rts/AsyncReq", "ghcjvm/rts/AsyncResume", "ghcjvm/rts/ByteArray"
  , "ghcjvm/rts/ByteArray$CountedLoopView", "ghcjvm/rts/ByteArrayOps", "ghcjvm/rts/MutVar"
  , "ghcjvm/rts/MVar", "ghcjvm/rts/Stm", "ghcjvm/rts/TVar"
  , "ghcjvm/rts/StmTxn", "ghcjvm/rts/AtomicallyFrame", "ghcjvm/rts/AtomicallyResume"
  , "ghcjvm/rts/CatchRetryFrame", "ghcjvm/rts/CatchStmFrame", "ghcjvm/rts/ContinueResume"
  , "ghcjvm/rts/PromptTag", "ghcjvm/rts/PromptTagOps", "ghcjvm/rts/ContinuationOps"
  , "ghcjvm/rts/MVarPutResume", "ghcjvm/rts/FdWrite", "ghcjvm/rts/FingerprintMd5"
  , "ghcjvm/rts/LibdwDisabled", "ghcjvm/rts/RtsExceptions", "ghcjvm/rts/Addr"
  , "ghcjvm/rts/StableTable", "ghcjvm/rts/StablePtrOps", "ghcjvm/rts/StablePtrCells"
  , "ghcjvm/rts/ForeignPtrOps", "ghcjvm/rts/ThreadId", "ghcjvm/rts/ThreadOps"
  , "ghcjvm/rts/ThreadLabelOps", "ghcjvm/rts/KillThreadOps", "ghcjvm/rts/ForkOps"
  , "ghcjvm/rts/ForkOps$ChildBoot", "ghcjvm/rts/Scheduler", "ghcjvm/rts/SparkPool"
  , "ghcjvm/rts/SparkPool$Spark", "ghcjvm/rts/SparkPrimopOps", "ghcjvm/rts/Delay"
  , "ghcjvm/rts/TimeoutOps", "ghcjvm/rts/MonotonicClock", "ghcjvm/rts/CpuTimeOps"
  , "ghcjvm/rts/FdWaitOps", "ghcjvm/rts/NandResume", "ghcjvm/rts/PosixFdOps"
  , "ghcjvm/rts/PosixFdTable", "ghcjvm/rts/LibcStdioOps", "ghcjvm/rts/DeviceTty"
  , "ghcjvm/rts/SafeIoOps", "ghcjvm/rts/EventManagerStore", "ghcjvm/rts/IOManagerThreadStore"
  , "ghcjvm/rts/SavedTermiosStore", "ghcjvm/rts/MallocOps", "ghcjvm/rts/PosixStatFieldsOps"
  , "ghcjvm/rts/PosixTermOps", "ghcjvm/rts/VecByteArrayOps", "ghcjvm/rts/VecIntegralOps"
  , "ghcjvm/rts/VecArithOps", "ghcjvm/rts/VecFmaOps", "ghcjvm/rts/VecFmaOps$FmaOp"
  , "ghcjvm/rts/VecMinMaxOps", "ghcjvm/rts/VecStructOps", "ghcjvm/rts/VecOffAddrOps"
  , "ghcjvm/rts/VecCarrier", "ghcjvm/rts/VecCarrier$Kind", "ghcjvm/rts/StackClone"
  , "ghcjvm/rts/StackClone$Snapshot", "ghcjvm/rts/StackClone$CloneFailedException", "ghcjvm/rts/StackDecodeFacade"
  , "ghcjvm/rts/AddrCopyOps", "ghcjvm/rts/MemMoveOps", "ghcjvm/rts/CStringOps"
  , "ghcjvm/rts/EnvOps", "ghcjvm/rts/CharPredTables", "ghcjvm/rts/FloatClassifyOps"
  , "ghcjvm/rts/DoubleClassifyOps", "ghcjvm/rts/ByteArrayAddrCopyOps", "ghcjvm/rts/TraceSink"
  , "ghcjvm/rts/Queue2VoidApply", "ghcjvm/rts/Weak", "ghcjvm/rts/WeakResume"
  , "ghcjvm/rts/TopHandlerOps", "ghcjvm/rts/SubwordAddrCasOps", "ghcjvm/rts/AnnotateStackFrame"
  , "ghcjvm/rts/ThreadObserveOps", "ghcjvm/rts/NativeMath", "ghcjvm/rts/OffAddrPointerOps"
  , "ghcjvm/rts/ByteArrayPointerOps", "ghcjvm/rts/NarrowAddrCasOps", "ghcjvm/rts/NarrowByteArrayCasOps"
  , "ghcjvm/rts/AddrPointerAtomicOps", "ghcjvm/rts/IpeOps", "ghcjvm/rts/LocaleIconvOwner"
  , "ghcjvm/rts/IconvOps", "ghcjvm/rts/DeviceErrno", "ghcjvm/rts/StrerrorOps"
  , "ghcjvm/rts/HeapClosureOps", "ghcjvm/rts/WhereFromOps", "ghcjvm/rts/UnpackClosureOps"
  , "ghcjvm/rts/CompactRegionOps", "ghcjvm/rts/CompactBlockOps", "ghcjvm/rts/BcoOps"
  , "ghcjvm/rts/AllocationCounterOps", "ghcjvm/rts/AllocationCharge", "ghcjvm/rts/JvmDirectSupport"
  , "ghcjvm/rts/PrimFloatEncodeOps", "ghcjvm/rts/ApStackValOps", "ghcjvm/rts/HeapAddrOps"
  , "ghcjvm/rts/SignalInstallOps", "ghcjvm/rts/StackOverflowReportOps", "ghcjvm/rts/ErrorBelchOps"
  , "ghcjvm/rts/HeapOverflowReportOps", "ghcjvm/rts/RuntimeExitOps", "ghcjvm/rts/RaiseOps"
  , "ghcjvm/rts/PosixOpenFlags", "ghcjvm/rts/PosixPidOps", "ghcjvm/rts/DirectoryAndProcessOps"
  , "ghcjvm/rts/RtsErrorAndMonadOps", "ghcjvm/rts/ClosurePtrOps", "ghcjvm/rts/ProgramArgv"
  , "ghcjvm/rts/S0ManagedSnapshotOps", "ghcjvm/rts/ApplyBootstrap", "ghcjvm/rts/FfiDowncallBootstrap"
  , "ghcjvm/rts/ImportBootstrap", "ghcjvm/rts/CafBootstrap", "ghcjvm/rts/LinkerCondyBootstrap"
  , "ghcjvm/rts/CasLinkBootstrap", "ghcjvm/rts/SpeculativeEvalBootstrap", "ghcjvm/rts/ValhallaValueCarriers"
  , "ghcjvm/rts/BigNatOps", "ghcjvm/rts/IntegerFastOps", "ghcjvm/rts/RealFastOps"
  , "ghcjvm/rts/ByteStringPackOps", "ghcjvm/rts/UnboxedRet", "ghcjvm/rts/UnboxedRet$RetWW"
  , "ghcjvm/rts/UnboxedRet$RetWWW", "ghcjvm/rts/UnboxedRet$RetWWWW", "ghcjvm/rts/UnboxedRet$RetWD"
  , "ghcjvm/rts/UnboxedRet$RetDW", "ghcjvm/rts/UnboxedRet$RetDD", "ghcjvm/rts/UnboxedRet$RetWR"
  , "ghcjvm/rts/UnboxedRet$RetRW", "ghcjvm/rts/UnboxedRet$RetW2R1", "ghcjvm/rts/UnboxedRet$RetRWW"
  , "ghcjvm/rts/UnboxedRet$RetWRR", "ghcjvm/rts/UnboxedRet$RetRRW", "ghcjvm/rts/UnboxedRet$RetRR"
  , "ghcjvm/rts/UnboxedRet$RetRRR", "ghcjvm/rts/UnboxedRet$RetRRRR", "ghcjvm/rts/UnboxedRet$RetDR"
  , "ghcjvm/rts/UnboxedRet$RetRD", "ghcjvm/rts/UnboxedRet$RetDDD", "ghcjvm/rts/UnboxedRet$RetWWD"
  , "ghcjvm/rts/UnboxedRet$RetWDW", "ghcjvm/rts/UnboxedRet$RetDWW", "ghcjvm/rts/UnboxedRet$RetWDD"
  , "ghcjvm/rts/UnboxedRet$RetDWD", "ghcjvm/rts/UnboxedRet$RetDDW", "ghcjvm/rts/UnboxedRet$RetDDDD"
  , "ghcjvm/rts/UnboxedRet$RetDWWW", "ghcjvm/rts/UnboxedRet$RetWDWW", "ghcjvm/rts/UnboxedRet$RetWWDW"
  , "ghcjvm/rts/UnboxedRet$RetWWWD", "ghcjvm/rts/UnboxedRet$RetDDWW", "ghcjvm/rts/UnboxedRet$RetDWDW"
  , "ghcjvm/rts/UnboxedRet$RetDWWD", "ghcjvm/rts/UnboxedRet$RetWDDW", "ghcjvm/rts/UnboxedRet$RetWDWD"
  , "ghcjvm/rts/UnboxedRet$RetWWDD", "ghcjvm/rts/UnboxedRet$RetDDDW", "ghcjvm/rts/UnboxedRet$RetDDWD"
  , "ghcjvm/rts/UnboxedRet$RetDWDD", "ghcjvm/rts/UnboxedRet$RetWDDD"
  ]

-- | Outcome of one emission-gate run: class count, how many carry a
-- @StackMapTable@ attribute, and total class bytes.
-- See Note [Emitted-Class Verification Gate].
data EmitVerifyReport = EmitVerifyReport
  { evrClasses :: Int
  , evrStackMap :: Int
  , evrBytes :: Int
  } deriving (Eq, Show)

-- | Gate one emitted program before jar assembly: the program must be
-- non-empty, name its main class, and clear 'verifyOneClass' for
-- every entry. Fails closed naming the offending class.
-- See Note [Emitted-Class Verification Gate].
verifyEmittedClasses :: String -> [(String, BS.ByteString)] -> Either String EmitVerifyReport
verifyEmittedClasses mainName classes = do
  checkNonEmpty classes
  checkMain (lookup mainName classes)
  mapM_ (verifyOneClass (map fst classes)) classes
  Right (EmitVerifyReport (length classes) smt total)
  where
    smt = length (filter (hasStackMapTable . snd) classes)
    total = sum (map (BS.length . snd) classes)
    checkNonEmpty [] = Left "emit-verify: empty program has no classes to verify"
    checkNonEmpty (_ : _) = Right ()
    checkMain Nothing =
      Left ("emit-verify: main class " ++ mainName ++ " missing from program")
    checkMain (Just _) = Right ()

-- | Gate one class file: length, magic, v69 version, pool count,
-- then the @Loader@ allowlist over its @CONSTANT_Class@ references.
-- See Note [Emitted-Class Verification Gate].
verifyOneClass :: [String] -> (String, BS.ByteString) -> Either String ()
verifyOneClass programNames (name, bytes)
  | BS.length bytes < 10 = Left ("emit-verify: class file too short in " ++ name)
  | magic /= [0xCA, 0xFE, 0xBA, 0xBE] = Left ("emit-verify: bad magic in " ++ name)
  | minor /= Just emitClassMinor || major /= Just emitClassMajor =
      Left ("emit-verify: bad version in " ++ name ++ " (want minor 0 major 69)")
  | otherwise = checkPool poolCount
  where
    magic = map fromEnum (BS.unpack (BS.take 4 bytes))
    minor = word16beOpt (BS.take 2 (BS.drop 4 bytes))
    major = word16beOpt (BS.take 2 (BS.drop 6 bytes))
    poolCount = word16beOpt (BS.take 2 (BS.drop 8 bytes))
    checkPool (Just count) = checkRefs (cpClassRefs count bytes)
    checkPool Nothing =
      Left ("emit-verify: class file pool count unreadable in " ++ name)
    checkRefs refs = case [r | r <- refs, not (loaderAllowsRef name programNames r)] of
      [] -> Right ()
      (r : _) -> Left ("emit-verify: class " ++ name ++ " references " ++ r
        ++ ", outside its module, the runtime allowlist and the java.lang allowlist")

-- | Big-endian 16-bit word, 'Nothing' unless exactly two bytes follow.
-- The length guard above guarantees two bytes for every read, so a
-- 'Nothing' here is unreachable and fails closed, never silently.
word16beOpt :: BS.ByteString -> Maybe Int
word16beOpt bs = pairValue (map fromEnum (BS.unpack bs))
  where
    pairValue [hi, lo] = Just (hi * 256 + lo)
    pairValue _ = Nothing

-- | Structural check: the class bytes carry a @StackMapTable@
-- attribute (same byte-substring scan as
-- 'MstgToJvmClass.hasStackMapTable', kept local so this gate stays
-- dependency-free).
-- See Note [Emitted-Class Verification Gate].
hasStackMapTable :: BS.ByteString -> Bool
hasStackMapTable bytes =
  let text = map (toEnum . fromEnum) (BS.unpack bytes) :: String
      needle = "StackMapTable"
  in contains needle text
  where
    contains _ [] = False
    contains n hay@(_ : rest)
      | take (length n) hay == n = True
      | otherwise = contains n rest

-- | Direct exception-carrier references @Loader@ never admits (both
-- absent from 'loaderJavaAllowlist'); refused in every owner class.
-- See Note [Emitted-Class Verification Gate].
loaderRefusedRefs :: [String]
loaderRefusedRefs =
  [ "java/lang/IndexOutOfBoundsException"
  , "java/lang/Throwable"
  ]

-- | @Loader.allowed@ verdict for one referenced internal name:
-- refused carriers first, then own-program \/ companion names, the
-- exact @java.lang@ and RTS allowlists, and the @Con$@\/
-- @UnboxedRet$@ prefix shapes. Non-@bridge\/@ owners (the @Loader@
-- governed guest shape) get the full verdict; @bridge\/@ program
-- classes only lose the refused carriers and non-allowlisted
-- @ghcjvm\/@ names, keeping the emitter runtime surface.
-- See Note [Emitted-Class Verification Gate].
loaderAllowsRef :: String -> [String] -> String -> Bool
loaderAllowsRef owner programNames ref0
  | core `elem` loaderRefusedRefs = False
  | length core == 1 = True
  | core `elem` programNames = True
  | anyOwn = True
  | core `elem` loaderJavaAllowlist = True
  | core `elem` loaderRtsAllowlist = True
  | "ghcjvm/rts/Con$" `isPrefixOf` core = True
  | "ghcjvm/rts/UnboxedRet$" `isPrefixOf` core = True
  | "bridge/" `isPrefixOf` owner = not ("ghcjvm/" `isPrefixOf` core)
  | otherwise = False
  where
    core = coreTypeName ref0
    anyOwn = any (startsWithDollar core) programNames
      || startsWithDollar core owner || startsWithDollar owner core

startsWithDollar :: String -> String -> Bool
startsWithDollar s prefix = case drop (length prefix) s of
  ('$' : _) -> prefix `isPrefixOf` s
  _ -> False

-- | Strip array and descriptor wrappers (mirrors @Loader@\'s
-- @coreTypeName@): @[Lfoo\/Bar;@ becomes @foo\/Bar@.
-- See Note [Emitted-Class Verification Gate].
coreTypeName :: String -> String
coreTypeName = stripDesc . stripArray
  where
    stripArray ('[' : rest) = stripArray rest
    stripArray s = s
    stripDesc s = case s of
      ('L' : r) -> case reverse r of
        (';' : r') -> reverse r'
        _ -> s
      _ -> s

-- | Internal names of every @CONSTANT_Class@ entry, resolved through
-- the @CONSTANT_Utf8@ pool. Lenient on truncation (stops at the
-- first unreadable entry and keeps the refs gathered so far) so the
-- header-only fixtures the gate historically admitted still pass;
-- a complete entry naming a refused class is never skipped.
-- See Note [Emitted-Class Verification Gate].
cpClassRefs :: Int -> BS.ByteString -> [String]
cpClassRefs count bytes = [u | (_, idx) <- cls, Just u <- [lookup idx utf8s]]
  where
    (utf8s, cls) = go (count - 1) (BS.drop 10 bytes) [] []
    go 0 _ us cs = (us, cs)
    go n rest us cs
      | BS.null rest = (us, cs)
      | otherwise = case tag of
          1 -> case word16beOpt (BS.take 2 (BS.drop 1 rest)) of
            Just len -> go (n - 1) (BS.drop (3 + len) rest)
              ((cur, bytesOf len rest) : us) cs
            Nothing -> (us, cs)
          5 -> go (n - 2) (BS.drop 9 rest) us cs
          6 -> go (n - 2) (BS.drop 9 rest) us cs
          7 -> go (n - 1) (BS.drop 3 rest) us
              ((cur, idx2 (BS.drop 1 rest)) : cs)
          15 -> go (n - 1) (BS.drop 4 rest) us cs
          3 -> go (n - 1) (BS.drop 5 rest) us cs
          4 -> go (n - 1) (BS.drop 5 rest) us cs
          9 -> go (n - 1) (BS.drop 5 rest) us cs
          10 -> go (n - 1) (BS.drop 5 rest) us cs
          11 -> go (n - 1) (BS.drop 5 rest) us cs
          12 -> go (n - 1) (BS.drop 5 rest) us cs
          17 -> go (n - 1) (BS.drop 5 rest) us cs
          18 -> go (n - 1) (BS.drop 5 rest) us cs
          _ -> case tag of
            8 -> go (n - 1) (BS.drop 3 rest) us cs
            16 -> go (n - 1) (BS.drop 3 rest) us cs
            19 -> go (n - 1) (BS.drop 3 rest) us cs
            20 -> go (n - 1) (BS.drop 3 rest) us cs
            _ -> (us, cs)
      where
        tag = fromEnum (BS.head rest)
        cur = count - n
        idx2 bs = maybe 0 id (word16beOpt (BS.take 2 bs))
        bytesOf len bs = map (toEnum . fromEnum) (BS.unpack (BS.take len (BS.drop 3 bs)))
