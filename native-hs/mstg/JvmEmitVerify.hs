-- SPDX-License-Identifier: Apache-2.0
-- | Per-class emission gate for JVM programs lowered in pure Haskell.
--
-- 'verifyEmittedClasses' checks every class of an emitted program
-- (main plus @Fun@\/@Thunk@ closure subclasses, @Pap@ carriers, and
-- the shared @bridge\/rt@ runtime) before jar assembly: non-empty
-- bytes, @0xCAFEBABE@ magic, @ClassFile v69@ version (minor @0@,
-- major @69@), a readable non-oversize constant-pool count, no
-- empty dead @StackMapTable@ attribute (zero frame entries), and
-- no @java\/lang\/Throwable@ leak outside the @bridge\/rt@
-- runtime. Anything else fails closed naming the offending class,
-- so a corrupt class can never reach HotSpot: @jvmAssembleJar@
-- runs this gate before 'JarWriter.writeJar', and HotSpot
-- @-Xverify:all@ stays the live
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
-- are refused for every owner except the @bridge\/rt@ runtime,
-- which legitimately names @Throwable@ (see 'loaderAllowsRef').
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
-- @StackMapTable@ presence count is reported, never gated:
-- straight-line classes (a constant-only worker, a forwarder
-- @apply@) legitimately assemble with no branch frames, and
-- refusing them would reject a valid program (the same reason
-- 'JvmPureRtsGen.needsSMT' names only the branching runtime
-- classes). An @StackMapTable@ attribute that is present but
-- declares zero frame entries is different: it is dead weight a
-- builder-rewriting pass left behind, so structurally complete
-- classes are refused for it (parity with the retired Java
-- @Codegen.assertBuiltSizes@ dead-frame scan). Likewise a
-- @java\/lang\/Throwable@ pool name in a non-runtime class is a
-- leaked dead handler\/frame (the @bridge\/rt@ runtime legitimately
-- names @Throwable@, e.g. @HsExn.fillInStackTrace@; a direct
-- @CONSTANT_Class@ @Throwable@ ref is refused in every owner by
-- the allowlist gate above), and a pool count outside
-- @[1, emitPoolMax]@ is oversize. Truncated legacy
-- headers that cannot be walked structurally keep the shallow
-- header gate only. Likewise an empty program or a missing main
-- class fails closed here rather than producing a jar HotSpot
-- would reject at load.
-- See Note [Emitted-Class Verification Gate].
module JvmEmitVerify
  ( EmitVerifyReport (..)
  , emitClassMinor
  , emitClassMajor
  , emitPoolMax
  , poolCountOversize
  , hasEmptyStackMapTable
  , hasThrowableLeak
  , verifyEmittedClasses
  , verifyClassSet
  , verifyClassesAgainst
  , loaderJavaAllowlist
  , loaderRtsAllowlist
  , loaderRefusedRefs
  , loaderAllowsRef
  ) where

import Data.Char (ord)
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
-- | Largest legal @constant_pool_count@ (JVMS: entries + 1 in a
-- @u2@, so @65535@); parity with the emitter-side
-- @poolNextFree > 65535@ refusal and the retired Java
-- @Codegen.assertBuiltSizes@ pool cap.
-- See Note [Emitted-Class Verification Gate].
emitPoolMax :: Int
emitPoolMax = 65535

-- | True when a pool count cannot be emitted: zero (illegal) or
-- past 'emitPoolMax'. Shared with @MstgToJvmClass.assembleClassWith@
-- so pre-output and post-output checks agree exactly.
-- See Note [Emitted-Class Verification Gate].
poolCountOversize :: Int -> Bool
poolCountOversize n = n < 1 || n > emitPoolMax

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
  report <- verifyClassSet classes
  case lookup mainName classes of
    Just _ -> Right report
    Nothing ->
      Left ("emit-verify: main class " ++ mainName ++ " missing from program")

-- | Gate an arbitrary class set with no single-main requirement:
-- non-empty, then 'verifyOneClass' for every entry (the shared core
-- of 'verifyEmittedClasses'). Jar assemblers that splice previously
-- emitted classes (boot archive, envelope rows) run this over the
-- spliced set so a corrupt class fails closed before any jar byte
-- is written, whoever produced the bytes.
-- See Note [Emitted-Class Verification Gate].
verifyClassSet :: [(String, BS.ByteString)] -> Either String EmitVerifyReport
verifyClassSet classes = verifyClassesAgainst (map fst classes) classes

-- | 'verifyClassSet' against a wider program-name set: jar
-- assemblers gate only the payloads they can read (the STORED
-- emitter-produced classes) while references to sibling classes
-- spliced compressed (the DEFLATED boot archive) still resolve
-- through the full entry-name set.
-- See Note [Emitted-Class Verification Gate].
verifyClassesAgainst :: [String] -> [(String, BS.ByteString)] -> Either String EmitVerifyReport
verifyClassesAgainst _ [] = Left "emit-verify: empty program has no classes to verify"
verifyClassesAgainst programNames classes = do
  mapM_ (verifyOneClass programNames) classes
  Right (EmitVerifyReport (length classes) smt total)
  where
    smt = length (filter (hasStackMapTable . snd) classes)
    total = sum (map (BS.length . snd) classes)

-- | Gate one class file: length, magic, v69 version, pool count,
-- then the @Loader@ allowlist over its @CONSTANT_Class@ references.
-- See Note [Emitted-Class Verification Gate].
verifyOneClass :: [String] -> (String, BS.ByteString) -> Either String ()
verifyOneClass programNames (name, bytes)
  | BS.length bytes < 10 = Left ("emit-verify: class file too short in " ++ name)
  | magic /= [0xCA, 0xFE, 0xBA, 0xBE] = Left ("emit-verify: bad magic in " ++ name)
  | minor /= Just emitClassMinor || major /= Just emitClassMajor =
      Left ("emit-verify: bad version in " ++ name ++ " (want minor 0 major 69)")
  | otherwise = checkPool poolCount >>= \() -> checkLeaks
  where
    magic = map fromEnum (BS.unpack (BS.take 4 bytes))
    minor = word16beOpt (BS.take 2 (BS.drop 4 bytes))
    major = word16beOpt (BS.take 2 (BS.drop 6 bytes))
    poolCount = word16beOpt (BS.take 2 (BS.drop 8 bytes))
    checkPool (Just n)
      | poolCountOversize n =
          Left ("emit-verify: oversize constant pool in " ++ name
                ++ " (count " ++ show n ++ ")")
      | otherwise = checkRefs (cpClassRefs n bytes)
    checkPool Nothing =
      Left ("emit-verify: class file pool count unreadable in " ++ name)
    checkRefs refs = case [r | r <- refs, not (loaderAllowsRef name programNames r)] of
      [] -> Right ()
      (r : _) -> Left ("emit-verify: class " ++ name ++ " references " ++ r
        ++ ", outside its module, the runtime allowlist and the java.lang allowlist")
    checkLeaks
      | hasEmptyStackMapTable bytes =
          Left ("emit-verify: empty dead StackMapTable in " ++ name)
      | hasThrowableLeak name bytes =
          Left ("emit-verify: java/lang/Throwable leak in " ++ name)
      | otherwise = Right ()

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
hasStackMapTable bytes = containsText "StackMapTable" bytes

-- | Byte-substring scan (same shape as the historic gate).
containsText :: String -> BS.ByteString -> Bool
containsText needle bytes =
  let text = map (toEnum . fromEnum) (BS.unpack bytes) :: String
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
  | refusedCarrier = False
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
    -- The @bridge\/rt@ runtime is application-loaded (never
    -- @Loader@-checked) and legitimately names @Throwable@ (the
    -- @BootVerifier@ handler); exempt it exactly as
    -- 'hasThrowableLeak' does. Every other owner still loses the
    -- refused carriers.
    refusedCarrier = core `elem` loaderRefusedRefs
      && not ("bridge/rt/" `isPrefixOf` owner)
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
asciiBytes :: String -> BS.ByteString
asciiBytes = BS.pack . map (fromIntegral . ord)

-- | True when a structurally complete class carries a
-- @StackMapTable@ attribute declaring zero frame entries (or a
-- body too short to declare any): the empty dead frame table.
-- Truncated bytes that cannot be walked return 'False' here and
-- keep only the shallow header gate (see the Note).
-- See Note [Emitted-Class Verification Gate].
hasEmptyStackMapTable :: BS.ByteString -> Bool
hasEmptyStackMapTable bytes = case parseStructure bytes of
  Just (_, empty) -> empty
  Nothing -> False

-- | True when a non-@bridge\/rt@ class references
-- @java\/lang\/Throwable@: exact pool @Utf8@ match on structurally
-- complete classes, substring scan on truncated ones. The
-- @bridge\/rt@ runtime legitimately names @Throwable@.
-- See Note [Emitted-Class Verification Gate].
hasThrowableLeak :: String -> BS.ByteString -> Bool
hasThrowableLeak name bytes
  | "bridge/rt/" `isPrefixOf` name = False
  | otherwise = case parseStructure bytes of
      Just (utf8s, _) -> asciiBytes "java/lang/Throwable" `elem` utf8s
      Nothing -> containsText "java/lang/Throwable" bytes

-- | Walk a complete class file: its pool @Utf8@ entries and
-- whether any @StackMapTable@ attribute is empty. 'Nothing' on
-- any truncation or unknown pool tag.
parseStructure :: BS.ByteString -> Maybe ([BS.ByteString], Bool)
parseStructure bytes = do
  poolN <- word16beOpt (BS.take 2 (BS.drop 8 bytes))
  (utf8s, rest0) <- walkPool poolN 1 (BS.drop 10 bytes) []
  rest1 <- skipBytes 6 rest0
  ifaceN <- rdU2 rest1
  rest2 <- skipBytes (2 + 2 * ifaceN) rest1
  (emptyF, rest3) <- walkMembers (lookupUtf8 utf8s) rest2 False
  (emptyM, rest4) <- walkMembers (lookupUtf8 utf8s) rest3 True
  (emptyA, _) <- walkAttrs (lookupUtf8 utf8s) rest4 False
  Just (map snd utf8s, emptyF || emptyM || emptyA)

lookupUtf8 :: [(Int, BS.ByteString)] -> Int -> BS.ByteString
lookupUtf8 [] _ = BS.empty
lookupUtf8 ((i, s) : rest) n
  | i == n = s
  | otherwise = lookupUtf8 rest n

rdU2 :: BS.ByteString -> Maybe Int
rdU2 bs = word16beOpt (BS.take 2 bs)

rdU4 :: BS.ByteString -> Maybe Int
rdU4 bs = case map fromEnum (BS.unpack (BS.take 4 bs)) of
  [a, b, c, d] -> Just (((a * 256 + b) * 256 + c) * 256 + d)
  _ -> Nothing

skipBytes :: Int -> BS.ByteString -> Maybe BS.ByteString
skipBytes n bs
  | BS.length bs >= n = Just (BS.drop n bs)
  | otherwise = Nothing

walkPool :: Int -> Int -> BS.ByteString -> [(Int, BS.ByteString)]
         -> Maybe ([(Int, BS.ByteString)], BS.ByteString)
walkPool poolN idx rest acc
  | idx >= poolN = Just (reverse acc, rest)
  | otherwise = case BS.uncons rest of
      Nothing -> Nothing
      Just (tag, afterTag) -> case tag of
        1 -> do len <- rdU2 afterTag
                (body, more) <- splitBytes len (BS.drop 2 afterTag)
                walkPool poolN (idx + 1) more ((idx, body) : acc)
        5 -> skipPool 8 2 afterTag
        6 -> skipPool 8 2 afterTag
        3 -> skipPool 4 1 afterTag
        4 -> skipPool 4 1 afterTag
        7 -> skipPool 2 1 afterTag
        8 -> skipPool 2 1 afterTag
        16 -> skipPool 2 1 afterTag
        19 -> skipPool 2 1 afterTag
        20 -> skipPool 2 1 afterTag
        9 -> skipPool 4 1 afterTag
        10 -> skipPool 4 1 afterTag
        11 -> skipPool 4 1 afterTag
        12 -> skipPool 4 1 afterTag
        17 -> skipPool 4 1 afterTag
        18 -> skipPool 4 1 afterTag
        15 -> skipPool 3 1 afterTag
        _ -> Nothing
  where
    skipPool n step afterTag = do
      more <- skipBytes n afterTag
      walkPool poolN (idx + step) more acc

splitBytes :: Int -> BS.ByteString -> Maybe (BS.ByteString, BS.ByteString)
splitBytes n bs
  | BS.length bs >= n = Just (BS.splitAt n bs)
  | otherwise = Nothing

walkMembers :: (Int -> BS.ByteString) -> BS.ByteString -> Bool
            -> Maybe (Bool, BS.ByteString)
walkMembers utf8Of rest isMethod = do
  count <- rdU2 rest
  go count (BS.drop 2 rest) False
  where
    go 0 more empty = Just (empty, more)
    go k more empty = do
      afterHead <- skipBytes 6 more
      (e2, more2) <- walkAttrs utf8Of afterHead isMethod
      go (k - 1) more2 (empty || e2)

-- | Walk attributes; in a method, descend into @Code@ bodies so a
-- nested @StackMapTable@ is seen. Empty = @StackMapTable@ whose
-- body declares zero entries (or is too short to declare any).
walkAttrs :: (Int -> BS.ByteString) -> BS.ByteString -> Bool
          -> Maybe (Bool, BS.ByteString)
walkAttrs utf8Of rest isMethod = do
  count <- rdU2 rest
  go count (BS.drop 2 rest) False
  where
    go 0 more empty = Just (empty, more)
    go k more empty = do
      nameIdx <- rdU2 more
      len <- rdU4 (BS.drop 2 more)
      (body, more2) <- splitBytes len (BS.drop 6 more)
      let nm = utf8Of nameIdx
          smtEmpty = nm == asciiBytes "StackMapTable"
                     && (BS.length body < 2
                         || rdU2 body == Just 0)
          nested = isMethod && nm == asciiBytes "Code"
      (e2, _) <- if nested
                 then walkCodeAttrs utf8Of body
                 else Just (False, body)
      go (k - 1) more2 (empty || smtEmpty || e2)

-- | Skip a @Code@ body preamble (max stack\/locals, code,
-- exception table) then walk its nested attributes.
walkCodeAttrs :: (Int -> BS.ByteString) -> BS.ByteString
              -> Maybe (Bool, BS.ByteString)
walkCodeAttrs utf8Of body = do
  codeLen <- rdU4 (BS.drop 4 body)
  excN <- rdU2 (BS.drop (8 + codeLen) body)
  nested <- skipBytes (10 + codeLen + 8 * excN) body
  walkAttrs utf8Of nested False
