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
-- ('loaderJavaAllowlist' \/ 'loaderRtsAllowlist', including owners
-- whose exact methods are checked by @PosixGuestCalls@): a direct
-- @java\/lang\/IndexOutOfBoundsException@ or @java\/lang\/Throwable@
-- reference, or any non-allowlisted @ghcjvm\/rts\/*@ name, fails
-- closed before any jar byte is written. @bridge\/@ program classes
-- are application-loaded (not @Loader@-checked @hs\/@ guest
-- modules), so their emitter @java\/lang@ surface (@System@,
-- @Thread@, ...) stays admitted; the two refused exception carriers
-- are refused for every owner except the @bridge\/rt@ runtime,
-- which legitimately names @Throwable@ (see 'loaderAllowsRef').
--
-- The gate is intentionally dependency-light (@base@ plus
-- @bytestring@ and @containers@ only): the header and pool reads
-- duplicate the two 4-line scans of
-- 'MstgToJvmClass.classFilePoolCount' and
-- 'MstgToJvmClass.hasStackMapTable' so test harnesses and
-- @native-hs\/codegen@ users get the check without importing the
-- whole lowering closure. Membership tests run against
-- 'Data.Set.Set' snapshots built once per gate run (see
-- Note [W298 Set-Membership Emission Gate] below), never against
-- the raw program-name or allowlist lists.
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
--
-- Note [Exact StackMapTable Verification]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The empty-table refusal above is only the shallow half: a table
-- that declares a frame HotSpot cannot parse (a @full_frame@ whose
-- locals overrun the attribute, a reserved @frame_type@, a bad
-- @verification_type_info@ tag, trailing bytes) or a branching
-- method with no table at all also fails HotSpot load, yet passed
-- the gate and reached the jar. 'stackMapTableDefect' closes that
-- half structurally, per method, in pure Haskell: every frame is
-- decoded by its JVMS 4.10.1.9 tag (same \/ same-locals-1 \/ chop \/
-- append \/ full, extended forms included), verification-type tags
-- must be @0..8@ (@Object@ \/ @Uninitialized@ carry their @u2@),
-- frames must consume the attribute body exactly, and every frame
-- offset must land on an instruction boundary of its @Code@ array
-- (found by a total bytecode-length walk, switches and @wide@
-- included). A method whose code branches (any @goto@ \/ @if@ \/
-- @jsr@ \/ switch) or whose exception table is non-empty must carry
-- a non-empty table; straight-line methods keep the documented
-- no-table exemption. Classes that cannot be walked structurally
-- keep the shallow header gate only (legacy truncated headers).
-- See Note [Emitted-Class Verification Gate].
--
-- Note [W293 Exact Class-Set Shape]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The gate also pins the class-set shape itself, not only per-class
-- bytes: an empty class name or a duplicate binary name refuses
-- (a jar cannot carry two entries under one path, and a lookup by
-- name would silently pick one), and every structurally complete
-- class must declare (@this_class@ through its @CONSTANT_Class@ pool
-- entry) exactly the internal name it is gated under. HotSpot
-- resolves a jar entry by that declared name, so gating bytes under
-- a different name proved nothing about the class that would load.
-- Classes that cannot be walked structurally keep the documented
-- shallow header gate only (legacy truncated headers), where no
-- declared name exists to compare.
-- See Note [W293 Exact Class-Set Shape].
--
-- Note [W298 Set-Membership Emission Gate]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The boot-archive gate runs over every emitted class (@72,836@),
-- so membership must never rescan a list: the program-name set and
-- the three allowlist sets are built once per gate run and shared
-- by every class, and the own-program companion test enumerates
-- only the @\$@-prefixes of the referenced name (there is exactly
-- one candidate program name per @\$@ in the reference) instead of
-- scanning every program name. Pool-index resolution likewise uses
-- 'Data.Map.Strict' snapshots. The allowlists, verdict order,
-- refusal order and diagnostics are unchanged from the list form.
-- See Note [W298 Set-Membership Emission Gate].
--
-- Note [Production ABI Preflight]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'verifyProductionAbiClasses' is a separate, narrower gate for
-- @--rts-abi=production@ programs, run before jar packaging. The
-- bridge gate above deliberately admits @bridge\/@ program classes
-- and @mstg\/prod\/@ production-contract owners under their own
-- shapes; this preflight admits neither by prefix. A class is a
-- host launcher only when its exact internal name appears in the
-- caller-supplied host list (there is no @$Host@-suffix or package
-- guessing, and a listed host that is absent from the program
-- refuses); a host must extend @java\/lang\/Object@ and its
-- references are host references, never presented to
-- @ghcjvm.rts.Loader.check@. Every other class is a guest: it must
-- be structurally complete, declare exactly its entry name, extend
-- @ghcjvm\/rts\/Code@ (or @ghcjvm\/rts\/Con@, the wide-Con companion
-- shape @Loader.check@ routes to its strict companion rule), and
-- every @CONSTANT_Class@ and descriptor type reference must satisfy
-- the default-profile @Loader.allowed@ contract copied from
-- production @Loader.java@ (own-module prefix derived from the
-- declared name, the exact @java.lang@ and RTS allowlists, the
-- @Con$@\/@UnboxedRet$@ prefix shapes, the exact bootstrap
-- descriptors, direct-worker owners, and the wide-Con bounds
-- carrier). This gate predicts @Loader.check@ on identity,
-- superclass and references only: the real @Loader.check@ (verifier,
-- @\<clinit\>@ ban, wide-Con body rule, bootstrap validation) stays
-- required externally and is not replaced here. Pool facts
-- (identity, superclass, class\/member\/descriptor refs) are
-- resolved from the one strict 'walkPoolFull' snapshot, taken only
-- after 'scanClass' has refused structurally incomplete bytes; the
-- lenient bridge-gate pool scans are not re-run on this path, and
-- no equivalence beyond @scanClass@-complete inputs is claimed.
-- Coverage limit: identity\/superclass\/references only, not
-- bytecode verifiability, @StackMapTable@, @\<clinit\>@, or
-- bootstrap validation.
-- See Note [Production ABI Preflight].
--
-- Note [Class-Bound Forwarding Evidence]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'checkClassForwardingEvidence' is the narrow archive-consumption
-- check: a producer stamps a class-level @GhcForwarders@ attribute
-- iff its manifest carries a marked forwarding binding, with the
-- attribute body the SHA-256 digest of the entire canonical manifest.
-- Validating the marked rows alone would allow changing a tail-call
-- target via the import table. This check assumes trusted class bytes,
-- and does not authenticate a replacement of both files.
-- The check reads that attribute through
-- the one structural 'scanClass'\/'scanAttrs' walk (never a
-- substring scan) and refuses missing, extra, duplicate,
-- truncated, stale or forged payloads; legacy classes and
-- manifests with both sides absent pass unchanged.
-- See Note [Class-Bound Forwarding Evidence].
module JvmEmitVerify
  ( EmitVerifyReport (..)
  , emitClassMinor
  , emitClassMajor
  , emitPoolMax
  , poolCountOversize
  , hasStackMapTable
  , hasEmptyStackMapTable
  , stackMapTableDefect
  , hasThrowableLeak
  , verifyEmittedClasses
  , verifyClassSet
  , verifyClassesAgainst
  , loaderJavaAllowlist
  , loaderRtsAllowlist
  , productionContractOwners
  , loaderRefusedRefs
  , loaderAllowsRef
  , cpMemberRefs
  , verifyProductionAbiClasses
  , productionGuestSuperclasses
  , productionHostSuperclass
  , classFileDeclaredName
  , classFileSuperclassName
  , loaderAllowsGuestRef
  , checkClassForwardingEvidence
  ) where

import Data.Char (ord)
import Data.List (isPrefixOf, sort)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Set (Set)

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

-- | Runtime class owners referenced by generated code. This is the union
-- of @Loader.RTS_ALLOWLIST@ and the restricted owners in @PosixGuestCalls@.
-- The latter may only be used by the exact static calls checked by Loader.
-- This class-reference pass does not grant access to every member.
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
  , "ghcjvm/rts/TimeClockOps", "ghcjvm/rts/PosixTimesOps", "ghcjvm/rts/TermiosSpeedOps"
  , "ghcjvm/rts/PosixSigsetOps", "ghcjvm/rts/WaitStatusOps", "ghcjvm/rts/PosixIdentityOps"
  , "ghcjvm/rts/ByteStringPrimitives", "ghcjvm/rts/TextPrimitives", "ghcjvm/rts/Utf8Primitives"
  , "ghcjvm/rts/StaticPtrOps", "ghcjvm/rts/BoundEntryOps", "ghcjvm/rts/PosixCredentialOps"
  , "ghcjvm/rts/PosixCwdOps", "ghcjvm/rts/PosixDelayOps", "ghcjvm/rts/PosixDirOps"
  , "ghcjvm/rts/PosixDlOps", "ghcjvm/rts/PosixExecOps", "ghcjvm/rts/PosixFileChangeOps"
  , "ghcjvm/rts/PosixGroupsOps", "ghcjvm/rts/PosixLimitOps", "ghcjvm/rts/PosixNodeOps"
  , "ghcjvm/rts/PosixOwnershipOps", "ghcjvm/rts/PosixPathConfigOps", "ghcjvm/rts/PosixPathOps"
  , "ghcjvm/rts/PosixPendingOps", "ghcjvm/rts/PosixPriorityOps", "ghcjvm/rts/PosixReadlinkOps"
  , "ghcjvm/rts/PosixSemaphoreOps", "ghcjvm/rts/PosixSessionOps", "ghcjvm/rts/PosixShmOps"
  , "ghcjvm/rts/PosixSignalOps", "ghcjvm/rts/PosixSignalSendOps", "ghcjvm/rts/PosixSpawnOps"
  , "ghcjvm/rts/PosixSuspendOps", "ghcjvm/rts/PosixTempOps", "ghcjvm/rts/PosixTerminalControlOps"
  , "ghcjvm/rts/PosixTerminalNameOps", "ghcjvm/rts/PosixTickerOps", "ghcjvm/rts/PosixUnameOps"
  , "ghcjvm/rts/PosixUserDbOps", "ghcjvm/rts/ProcessWaitOps", "ghcjvm/rts/FdWaitOps"
  , "ghcjvm/rts/OfdWaitOps", "ghcjvm/rts/OpenRequestOps", "ghcjvm/rts/NandResume"
  , "ghcjvm/rts/PosixFdOps", "ghcjvm/rts/PosixFdTable", "ghcjvm/rts/LibcStdioOps"
  , "ghcjvm/rts/DeviceTty", "ghcjvm/rts/SafeIoOps", "ghcjvm/rts/EventManagerStore"
  , "ghcjvm/rts/HsVarsStore"
  , "ghcjvm/rts/IOManagerThreadStore", "ghcjvm/rts/SavedTermiosStore", "ghcjvm/rts/MallocOps"
  , "ghcjvm/rts/PosixStatFieldsOps", "ghcjvm/rts/PosixTermOps", "ghcjvm/rts/VecByteArrayOps"
  , "ghcjvm/rts/VecIntegralOps", "ghcjvm/rts/VecArithOps", "ghcjvm/rts/VecFmaOps"
  , "ghcjvm/rts/VecFmaOps$FmaOp", "ghcjvm/rts/VecMinMaxOps", "ghcjvm/rts/VecStructOps"
  , "ghcjvm/rts/VecOffAddrOps", "ghcjvm/rts/VecCarrier", "ghcjvm/rts/VecCarrier$Kind"
  , "ghcjvm/rts/StackClone", "ghcjvm/rts/StackClone$Snapshot", "ghcjvm/rts/StackClone$CloneFailedException"
  , "ghcjvm/rts/StackDecodeFacade", "ghcjvm/rts/AddrCopyOps", "ghcjvm/rts/MemMoveOps"
  , "ghcjvm/rts/PrimitiveFillOps"
  , "ghcjvm/rts/CStringOps", "ghcjvm/rts/EnvOps", "ghcjvm/rts/CharPredTables"
  , "ghcjvm/rts/FloatClassifyOps", "ghcjvm/rts/DoubleClassifyOps", "ghcjvm/rts/ByteArrayAddrCopyOps"
  , "ghcjvm/rts/TraceSink", "ghcjvm/rts/Queue2VoidApply", "ghcjvm/rts/Weak"
  , "ghcjvm/rts/WeakResume", "ghcjvm/rts/TopHandlerOps", "ghcjvm/rts/SubwordAddrCasOps"
  , "ghcjvm/rts/AnnotateStackFrame", "ghcjvm/rts/ThreadObserveOps", "ghcjvm/rts/NativeMath"
  , "ghcjvm/rts/OffAddrPointerOps", "ghcjvm/rts/ByteArrayPointerOps", "ghcjvm/rts/NarrowAddrCasOps"
  , "ghcjvm/rts/NarrowByteArrayCasOps", "ghcjvm/rts/AddrPointerAtomicOps", "ghcjvm/rts/IpeOps"
  , "ghcjvm/rts/LocaleIconvOwner", "ghcjvm/rts/IconvOps", "ghcjvm/rts/DeviceErrno"
  , "ghcjvm/rts/StrerrorOps", "ghcjvm/rts/HeapClosureOps", "ghcjvm/rts/WhereFromOps"
  , "ghcjvm/rts/UnpackClosureOps", "ghcjvm/rts/CompactRegionOps", "ghcjvm/rts/CompactBlockOps"
  , "ghcjvm/rts/BcoOps", "ghcjvm/rts/AllocationCounterOps", "ghcjvm/rts/AllocationCharge"
  , "ghcjvm/rts/JvmDirectSupport", "ghcjvm/rts/PrimFloatEncodeOps", "ghcjvm/rts/ApStackValOps"
  , "ghcjvm/rts/HeapAddrOps", "ghcjvm/rts/SignalInstallOps", "ghcjvm/rts/StackOverflowReportOps"
  , "ghcjvm/rts/ErrorBelchOps", "ghcjvm/rts/HeapOverflowReportOps", "ghcjvm/rts/RuntimeExitOps"
  , "ghcjvm/rts/RaiseOps", "ghcjvm/rts/PosixOpenFlags", "ghcjvm/rts/PosixPidOps"
  , "ghcjvm/rts/DirectoryAndProcessOps", "ghcjvm/rts/RtsErrorAndMonadOps", "ghcjvm/rts/ClosurePtrOps"
  , "ghcjvm/rts/ProgramArgv", "ghcjvm/rts/S0ManagedSnapshotOps", "ghcjvm/rts/ApplyBootstrap"
  , "ghcjvm/rts/FfiDowncallBootstrap", "ghcjvm/rts/ImportBootstrap", "ghcjvm/rts/CafBootstrap"
  , "ghcjvm/rts/LinkerCondyBootstrap", "ghcjvm/rts/CasLinkBootstrap", "ghcjvm/rts/SpeculativeEvalBootstrap"
  , "ghcjvm/rts/ValhallaValueCarriers", "ghcjvm/rts/BigNatOps", "ghcjvm/rts/IntegerFastOps"
  , "ghcjvm/rts/RealFastOps", "ghcjvm/rts/ByteStringPackOps", "ghcjvm/rts/UnboxedRet"
  , "ghcjvm/rts/UnboxedRet$RetWW", "ghcjvm/rts/UnboxedRet$RetWWW", "ghcjvm/rts/UnboxedRet$RetWWWW"
  , "ghcjvm/rts/UnboxedRet$RetWD", "ghcjvm/rts/UnboxedRet$RetDW", "ghcjvm/rts/UnboxedRet$RetDD"
  , "ghcjvm/rts/UnboxedRet$RetWR", "ghcjvm/rts/UnboxedRet$RetRW", "ghcjvm/rts/UnboxedRet$RetW2R1"
  , "ghcjvm/rts/UnboxedRet$RetRWW", "ghcjvm/rts/UnboxedRet$RetWRR", "ghcjvm/rts/UnboxedRet$RetRRW"
  , "ghcjvm/rts/UnboxedRet$RetRR", "ghcjvm/rts/UnboxedRet$RetRRR", "ghcjvm/rts/UnboxedRet$RetRRRR"
  , "ghcjvm/rts/UnboxedRet$RetDR", "ghcjvm/rts/UnboxedRet$RetRD", "ghcjvm/rts/UnboxedRet$RetDDD"
  , "ghcjvm/rts/UnboxedRet$RetWWD", "ghcjvm/rts/UnboxedRet$RetWDW", "ghcjvm/rts/UnboxedRet$RetDWW"
  , "ghcjvm/rts/UnboxedRet$RetWDD", "ghcjvm/rts/UnboxedRet$RetDWD", "ghcjvm/rts/UnboxedRet$RetDDW"
  , "ghcjvm/rts/UnboxedRet$RetDDDD", "ghcjvm/rts/UnboxedRet$RetDWWW", "ghcjvm/rts/UnboxedRet$RetWDWW"
  , "ghcjvm/rts/UnboxedRet$RetWWDW", "ghcjvm/rts/UnboxedRet$RetWWWD", "ghcjvm/rts/UnboxedRet$RetDDWW"
  , "ghcjvm/rts/UnboxedRet$RetDWDW", "ghcjvm/rts/UnboxedRet$RetDWWD", "ghcjvm/rts/UnboxedRet$RetWDDW"
  , "ghcjvm/rts/UnboxedRet$RetWDWD", "ghcjvm/rts/UnboxedRet$RetWWDD", "ghcjvm/rts/UnboxedRet$RetDDDW"
  , "ghcjvm/rts/UnboxedRet$RetDDWD", "ghcjvm/rts/UnboxedRet$RetDWDD", "ghcjvm/rts/UnboxedRet$RetWDDD"
  ]

-- | Canonical production-contract owners admitted for production
-- (@mstg\/prod\/@) owner classes, mirroring
-- @JvmRtsAbi.productionRtsOwners@ (the canonical home; duplicated
-- here because this gate is dependency-free,
-- @base@+@bytestring@ only). Three entries (@Capability@,
-- @Dispatcher@, @Abi@) are real @jvm\/rts@ classes the production
-- emitter references but @Loader@\'s guest allowlist never admits,
-- so without this production-shaped admission a valid production
-- class failed this gate on its @Dispatcher.run@ reference.
-- @JvmRtsAbi.contractAlignmentDefects@ asserts the two lists agree.
-- See Note [Production Member Alignment] in 'JvmRtsAbi'.
productionContractOwners :: [String]
productionContractOwners =
  [ "ghcjvm/rts/Closure", "ghcjvm/rts/Con", "ghcjvm/rts/Thunk"
  , "ghcjvm/rts/Pap", "ghcjvm/rts/Info", "ghcjvm/rts/Fiber"
  , "ghcjvm/rts/Capability", "ghcjvm/rts/Dispatcher", "ghcjvm/rts/Abi"
  , "ghcjvm/rts/ApplyBootstrap", "ghcjvm/rts/ImportBootstrap"
  , "ghcjvm/rts/Code"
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
  if Set.member mainName (Set.fromList (map fst classes))
    then Right report
    else Left ("emit-verify: main class " ++ mainName ++ " missing from program")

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
  checkClassSetShape classes
  smts <- mapM (verifyOneClass programSet) classes
  Right (EmitVerifyReport (length classes) (length (filter id smts)) total)
  where
    -- One set snapshot per gate run, shared by every class
    -- (see Note [W298 Set-Membership Emission Gate]).
    programSet = Set.fromList programNames
    total = sum (map (BS.length . snd) classes)

-- | Class-set shape gate (see Note [W293 Exact Class-Set Shape]):
-- no empty binary name and no duplicate binary name, wherever the
-- bytes came from. Sorted-adjacent scan: 'O(n log n)', 'base' only
-- (this gate stays dependency-free).
-- See Note [W293 Exact Class-Set Shape].
checkClassSetShape :: [(String, BS.ByteString)] -> Either String ()
checkClassSetShape classes
  | any (null . fst) classes =
      Left "emit-verify: class with empty name in program"
  | otherwise = case firstDuplicate (map fst classes) of
      Just dup -> Left ("emit-verify: duplicate class name " ++ dup)
      Nothing -> Right ()

-- | First duplicated name in a list, by sorting and scanning
-- adjacent pairs; 'Nothing' when every name is unique.
firstDuplicate :: [String] -> Maybe String
firstDuplicate names = go (sort names)
  where
    go (a : b : rest)
      | a == b = Just a
      | otherwise = go (b : rest)
    go _ = Nothing

-- | Gate one class file: length, magic, v69 version, pool count,
-- then the @Loader@ allowlist over its @CONSTANT_Class@ references.
-- Returns whether the class carries a @StackMapTable@ (the report
-- count), computed from the single structural scan shared by the
-- declared-name, leak and defect checks below.
-- See Note [Emitted-Class Verification Gate].
verifyOneClass :: Set String -> (String, BS.ByteString) -> Either String Bool
verifyOneClass programSet (name, bytes)
  | BS.length bytes < 10 = Left ("emit-verify: class file too short in " ++ name)
  | magic /= [0xCA, 0xFE, 0xBA, 0xBE] = Left ("emit-verify: bad magic in " ++ name)
  | minor /= Just emitClassMinor || major /= Just emitClassMajor =
      Left ("emit-verify: bad version in " ++ name ++ " (want minor 0 major 69)")
  | otherwise = checkPool poolCount >>= \() -> checkDeclared >>= \() -> checkLeaks
  where
    magic = map fromEnum (BS.unpack (BS.take 4 bytes))
    minor = word16beOpt (BS.take 2 (BS.drop 4 bytes))
    major = word16beOpt (BS.take 2 (BS.drop 6 bytes))
    poolCount = word16beOpt (BS.take 2 (BS.drop 8 bytes))
    -- One structural scan per class, demanded only past the header
    -- and pool gates (laziness keeps the refusal order identical).
    scan = scanClass bytes
    hasSmt = case scan of
      Just (_, _, methods) -> any (\(_, _, smts) -> not (null smts)) methods
      Nothing -> containsText "StackMapTable" bytes
    checkPool (Just n)
      | poolCountOversize n =
          Left ("emit-verify: oversize constant pool in " ++ name
                ++ " (count " ++ show n ++ ")")
      | otherwise = checkRefs (cpClassRefs n bytes)
    checkPool Nothing =
      Left ("emit-verify: class file pool count unreadable in " ++ name)
    checkRefs refs = case [r | r <- refs, not (loaderAllowsRefSet name programSet r)] of
      [] -> Right ()
      (r : _) -> Left ("emit-verify: class " ++ name ++ " references " ++ r
        ++ ", outside its module, the runtime allowlist and the java.lang allowlist")
    -- Declared-name gate (see Note [W293 Exact Class-Set Shape]):
    -- a structurally complete class must declare this_class equal
    -- to the name it is gated under; an unresolved this_class
    -- (zero, or naming no CONSTANT_Class/Utf8 pool entry) refuses.
    -- Truncated bytes keep the shallow header gate only.
    checkDeclared = case scan of
      Just (_, declared, _) -> case declared of
        Just d
          | d == name -> Right ()
          | otherwise -> Left ("emit-verify: class " ++ name
              ++ " declares this_class " ++ d ++ " (entry-name mismatch)")
        Nothing -> Left ("emit-verify: class " ++ name
          ++ " has unresolved this_class")
      Nothing -> Right ()
    checkLeaks
      | emptySmt =
          Left ("emit-verify: empty dead StackMapTable in " ++ name)
      | throwableLeak =
          Left ("emit-verify: java/lang/Throwable leak in " ++ name)
      | otherwise = case smtDefect of
          Just why -> Left ("emit-verify: " ++ why ++ " in " ++ name)
          Nothing -> Right hasSmt
    emptySmt = case scan of
      Just (_, _, methods) -> any (\(_, _, ss) -> any smtBodyEmpty ss) methods
      Nothing -> False
    throwableLeak
      | "bridge/rt/" `isPrefixOf` name = False
      | otherwise = case scan of
          Just (utf8s, _, _) -> asciiBytes "java/lang/Throwable" `elem` utf8s
          Nothing -> containsText "java/lang/Throwable" bytes
    smtDefect = case scan of
      Just (_, _, methods) -> defectOfMethods methods
      Nothing -> Nothing

-- | Big-endian 16-bit word, 'Nothing' unless exactly two bytes follow.
-- The length guard above guarantees two bytes for every read, so a
-- 'Nothing' here is unreachable and fails closed, never silently.
word16beOpt :: BS.ByteString -> Maybe Int
word16beOpt bs = pairValue (map fromEnum (BS.unpack bs))
  where
    pairValue [hi, lo] = Just (hi * 256 + lo)
    pairValue _ = Nothing

-- | Structural check: a structurally complete class carries a
-- @StackMapTable@ attribute in some method's @Code@ (a pool @Utf8@
-- naming the attribute is not enough: the name alone inflated the
-- report count for classes with no table at all). Truncated bytes
-- that cannot be walked keep the byte-substring scan.
-- See Note [Exact StackMapTable Verification].
hasStackMapTable :: BS.ByteString -> Bool
hasStackMapTable bytes = case scanClass bytes of
  Just (_, _, methods) -> any (\(_, _, smts) -> not (null smts)) methods
  Nothing -> containsText "StackMapTable" bytes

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
loaderAllowsRef owner programNames =
  loaderAllowsRefSet owner (Set.fromList programNames)

-- | 'loaderAllowsRef' against a pre-built program-name set: the
-- verdict order is identical, membership is 'Set.member'.
-- See Note [W298 Set-Membership Emission Gate].
loaderAllowsRefSet :: String -> Set String -> String -> Bool
loaderAllowsRefSet owner programSet ref0
  | refusedCarrier = False
  | length core == 1 = True
  | core `Set.member` programSet = True
  | anyOwn = True
  | core `Set.member` loaderJavaSet = True
  | core `Set.member` loaderRtsSet = True
  | isProductionOwner && core `Set.member` productionSet = True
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
    refusedCarrier = core `Set.member` refusedSet
      && not ("bridge/rt/" `isPrefixOf` owner)
    -- Production (@mstg\/prod\/@) classes are application-loaded
    -- against the canonical contract, not @Loader@ guests; guest
    -- (@hs\/@) owners keep the exact allowlist verdict above.
    -- See Note [Production Member Alignment] in 'JvmRtsAbi'.
    isProductionOwner = "mstg/prod/" `isPrefixOf` owner
    -- Companion test without scanning the program: a program name
    -- @p@ satisfies 'startsWithDollar' @core@ exactly when @p@ is
    -- the prefix of @core@ ending at one of its @\$@ characters,
    -- so only those prefixes are membership-tested.
    -- See Note [W298 Set-Membership Emission Gate].
    anyOwn = any (`Set.member` programSet) dollarPrefixes
      || startsWithDollar core owner || startsWithDollar owner core
    dollarPrefixes = [take i core | (i, c) <- zip [0 ..] core, c == '$']

-- | Set snapshot of 'loaderJavaAllowlist', built once.
-- See Note [W298 Set-Membership Emission Gate].
loaderJavaSet :: Set String
loaderJavaSet = Set.fromList loaderJavaAllowlist

-- | Set snapshot of 'loaderRtsAllowlist', built once.
-- See Note [W298 Set-Membership Emission Gate].
loaderRtsSet :: Set String
loaderRtsSet = Set.fromList loaderRtsAllowlist

-- | Set snapshot of 'productionContractOwners', built once.
-- See Note [W298 Set-Membership Emission Gate].
productionSet :: Set String
productionSet = Set.fromList productionContractOwners

-- | Set snapshot of 'loaderRefusedRefs', built once.
-- See Note [W298 Set-Membership Emission Gate].
refusedSet :: Set String
refusedSet = Set.fromList loaderRefusedRefs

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
cpClassRefs count bytes = [u | (_, idx) <- cls, Just u <- [Map.lookup idx utf8Map]]
  where
    (utf8s, cls) = go (count - 1) (BS.drop 10 bytes) [] []
    utf8Map = Map.fromList utf8s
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

-- | @(owner, name, descriptor)@ of every field\/method reference
-- (@CONSTANT_Fieldref@\/@Methodref@\/@InterfaceMethodref@) in the
-- pool, resolved through @CONSTANT_Utf8@. Same lenient truncation
-- contract as 'cpClassRefs': stops at the first unreadable entry
-- and keeps the refs gathered so far; an unreadable pool count
-- yields no refs. This is the member-level companion of the
-- class-level allowlist gate: callers pin the exact production
-- descriptors ('JvmRtsAbi.productionRtsMembers') or bridge members
-- ('JvmPureRtsGen.pureRtsMembers') against these triples.
-- See Note [Production Member Alignment] in 'JvmRtsAbi'.
cpMemberRefs :: BS.ByteString -> [(String, String, String)]
cpMemberRefs bytes
  | total >= 1 = resolve (go (total - 1) (BS.drop 10 bytes) [] [] [] [])
  | otherwise = []
  where
    total = case word16beOpt (BS.take 2 (BS.drop 8 bytes)) of
      Just c -> c
      Nothing -> 0
    resolve (us, cs, ns, ms) =
      [ (o, n, d)
      | (_, (ci, ni)) <- reverse ms
      , Just nameIdx <- [Map.lookup ci csMap]
      , Just o <- [Map.lookup nameIdx usMap]
      , Just (nIdx, dIdx) <- [Map.lookup ni nsMap]
      , Just n <- [Map.lookup nIdx usMap]
      , Just d <- [Map.lookup dIdx usMap]
      ]
      where
        usMap = Map.fromList us
        csMap = Map.fromList cs
        nsMap = Map.fromList ns
    go 0 _ us cs ns ms = (us, cs, ns, ms)
    go n rest us cs ns ms
      | BS.null rest = (us, cs, ns, ms)
      | otherwise = case tag of
          1 -> case word16beOpt (BS.take 2 (BS.drop 1 rest)) of
            Just len -> go (n - 1) (BS.drop (3 + len) rest)
              ((cur, bytesOf len rest) : us) cs ns ms
            Nothing -> (us, cs, ns, ms)
          5 -> go (n - 2) (BS.drop 9 rest) us cs ns ms
          6 -> go (n - 2) (BS.drop 9 rest) us cs ns ms
          7 -> go (n - 1) (BS.drop 3 rest) us
              ((cur, idx2 (BS.drop 1 rest)) : cs) ns ms
          12 -> go (n - 1) (BS.drop 5 rest) us cs
              ((cur, (idx2 (BS.drop 1 rest), idx2 (BS.drop 3 rest))) : ns) ms
          9 -> memberRef
          10 -> memberRef
          11 -> memberRef
          15 -> go (n - 1) (BS.drop 4 rest) us cs ns ms
          3 -> go (n - 1) (BS.drop 5 rest) us cs ns ms
          4 -> go (n - 1) (BS.drop 5 rest) us cs ns ms
          17 -> go (n - 1) (BS.drop 5 rest) us cs ns ms
          18 -> go (n - 1) (BS.drop 5 rest) us cs ns ms
          _ -> case tag of
            8 -> go (n - 1) (BS.drop 3 rest) us cs ns ms
            16 -> go (n - 1) (BS.drop 3 rest) us cs ns ms
            19 -> go (n - 1) (BS.drop 3 rest) us cs ns ms
            20 -> go (n - 1) (BS.drop 3 rest) us cs ns ms
            _ -> (us, cs, ns, ms)
      where
        tag = fromEnum (BS.head rest)
        cur = total - n
        memberRef = go (n - 1) (BS.drop 5 rest) us cs ns
          ((cur, (idx2 (BS.drop 1 rest), idx2 (BS.drop 3 rest))) : ms)
        idx2 bs = maybe 0 id (word16beOpt (BS.take 2 bs))
        bytesOf len bs =
          map (toEnum . fromEnum) (BS.unpack (BS.take len (BS.drop 3 bs)))

asciiBytes :: String -> BS.ByteString
asciiBytes = BS.pack . map (fromIntegral . ord)

-- | True when a structurally complete class carries a
-- @StackMapTable@ attribute declaring zero frame entries (or a
-- body too short to declare any): the empty dead frame table.
-- Truncated bytes that cannot be walked return 'False' here and
-- keep only the shallow header gate (see the Note).
-- See Note [Emitted-Class Verification Gate].
hasEmptyStackMapTable :: BS.ByteString -> Bool
hasEmptyStackMapTable bytes = case scanClass bytes of
  Just (_, _, methods) -> any (\(_, _, smts) -> any smtBodyEmpty smts) methods
  Nothing -> False

-- | One @StackMapTable@ body declares zero frame entries (or is
-- too short to declare any).
smtBodyEmpty :: [Int] -> Bool
smtBodyEmpty [] = True
smtBodyEmpty [_] = True
smtBodyEmpty (hi : lo : _) = hi == 0 && lo == 0

-- | True when a non-@bridge\/rt@ class references
-- @java\/lang\/Throwable@: exact pool @Utf8@ match on structurally
-- complete classes, substring scan on truncated ones. The
-- @bridge\/rt@ runtime legitimately names @Throwable@.
-- See Note [Emitted-Class Verification Gate].
hasThrowableLeak :: String -> BS.ByteString -> Bool
hasThrowableLeak name bytes
  | "bridge/rt/" `isPrefixOf` name = False
  | otherwise = case scanClass bytes of
      Just (utf8s, _, _) -> asciiBytes "java/lang/Throwable" `elem` utf8s
      Nothing -> containsText "java/lang/Throwable" bytes

-- | Per-method scan facts: @Code@ bytes, exception-table entry
-- count, and every @StackMapTable@ body found in the method
-- (@Code@-nested or direct). Byte lists keep the exact frame and
-- bytecode walks total and dependency-free.
-- See Note [Exact StackMapTable Verification].
type MethodScan = ([Int], Int, [[Int]])

-- | Walk a complete class file: its pool @Utf8@ entries, the
-- declared @this_class@ internal name (resolved through its
-- @CONSTANT_Class@ entry; 'Nothing' when the index is zero or
-- names no pool entry), and one 'MethodScan' per @Code@-carrying
-- method. 'Nothing' on any truncation or unknown pool tag.
-- See Note [W293 Exact Class-Set Shape].
scanClass :: BS.ByteString -> Maybe ([BS.ByteString], Maybe String, [MethodScan])
scanClass bytes = case scanClassFull bytes of
  Just (utf8s, declared, methods, _) -> Just (utf8s, declared, methods)
  Nothing -> Nothing

-- | 'scanClass' plus the class-level attributes (name bytes, body
-- bytes) in file order, from the same 'scanAttrs' walk. The
-- narrow forwarding-evidence check below reads only this tail;
-- every pre-existing caller keeps the three-field 'scanClass'.
-- See Note [Class-Bound Forwarding Evidence].
scanClassFull :: BS.ByteString
              -> Maybe ([BS.ByteString], Maybe String, [MethodScan], [(BS.ByteString, BS.ByteString)])
scanClassFull bytes = do
  poolN <- word16beOpt (BS.take 2 (BS.drop 8 bytes))
  (utf8s, classes, _, _, _, rest0) <- walkPoolFull poolN 1 (BS.drop 10 bytes) [] [] [] [] []
  let utf8Map = Map.fromList utf8s
      utf8Of i = Map.findWithDefault BS.empty i utf8Map
  rest1 <- skipBytes 6 rest0
  ifaceN <- rdU2 rest1
  rest2 <- skipBytes (2 + 2 * ifaceN) rest1
  (_, rest3) <- scanMembers utf8Of rest2 False
  (methods, rest4) <- scanMembers utf8Of rest3 True
  (_, _, classAttrs, _) <- scanAttrs utf8Of rest4 False
  Just (map snd utf8s, declaredName utf8Map (Map.fromList classes) rest0, methods, classAttrs)
  where
    declaredName us cs rest = do
      thisIdx <- rdU2 (BS.drop 2 rest)
      nameIdx <- Map.lookup thisIdx cs
      body <- Map.lookup nameIdx us
      Just (map (toEnum . fromEnum) (BS.unpack body))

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

-- | The one strict pool walk: @Utf8@, @Class@, @NameAndType@ and
-- member-ref entries plus @MethodType@ descriptor indices, each in
-- pool order, with the bytes after the pool. 'Nothing' on any
-- truncation or unknown tag. Callers that need only a subset
-- ignore the rest instead of re-walking the pool leniently.
walkPoolFull :: Int -> Int -> BS.ByteString -> [(Int, BS.ByteString)]
             -> [(Int, Int)] -> [(Int, (Int, Int))] -> [(Int, (Int, Int))]
             -> [(Int, Int)]
             -> Maybe ([(Int, BS.ByteString)], [(Int, Int)]
                       , [(Int, (Int, Int))], [(Int, (Int, Int))]
                       , [(Int, Int)], BS.ByteString)
walkPoolFull poolN idx rest accU accC accN accM accD
  | idx >= poolN = Just (reverse accU, reverse accC, reverse accN
                         , reverse accM, reverse accD, rest)
  | otherwise = case BS.uncons rest of
      Nothing -> Nothing
      Just (tag, afterTag) -> case tag of
        1 -> do len <- rdU2 afterTag
                (body, more) <- splitBytes len (BS.drop 2 afterTag)
                walkPoolFull poolN (idx + 1) more ((idx, body) : accU) accC accN accM accD
        5 -> skipPool 8 2 afterTag accC accN accM accD
        6 -> skipPool 8 2 afterTag accC accN accM accD
        3 -> skipPool 4 1 afterTag accC accN accM accD
        4 -> skipPool 4 1 afterTag accC accN accM accD
        7 -> case rdU2 afterTag of
               Just nameIdx -> skipPool 2 1 afterTag ((idx, nameIdx) : accC) accN accM accD
               Nothing -> Nothing
        8 -> skipPool 2 1 afterTag accC accN accM accD
        16 -> case rdU2 afterTag of
                Just d -> skipPool 2 1 afterTag accC accN accM ((idx, d) : accD)
                Nothing -> Nothing
        19 -> skipPool 2 1 afterTag accC accN accM accD
        20 -> skipPool 2 1 afterTag accC accN accM accD
        9 -> memberRef afterTag
        10 -> memberRef afterTag
        11 -> memberRef afterTag
        12 -> case pairU2 afterTag of
                Just nd -> skipPool 4 1 afterTag accC ((idx, nd) : accN) accM accD
                Nothing -> Nothing
        17 -> skipPool 4 1 afterTag accC accN accM accD
        18 -> skipPool 4 1 afterTag accC accN accM accD
        15 -> skipPool 3 1 afterTag accC accN accM accD
        _ -> Nothing
  where
    skipPool n step afterTag accC2 accN2 accM2 accD2 = do
      more <- skipBytes n afterTag
      walkPoolFull poolN (idx + step) more accU accC2 accN2 accM2 accD2
    pairU2 bs = (,) <$> rdU2 bs <*> rdU2 (BS.drop 2 bs)
    memberRef at = case pairU2 at of
      Just p -> skipPool 4 1 at accC accN ((idx, p) : accM) accD
      Nothing -> Nothing

splitBytes :: Int -> BS.ByteString -> Maybe (BS.ByteString, BS.ByteString)
splitBytes n bs
  | BS.length bs >= n = Just (BS.splitAt n bs)
  | otherwise = Nothing

scanMembers :: (Int -> BS.ByteString) -> BS.ByteString -> Bool
            -> Maybe ([MethodScan], BS.ByteString)
scanMembers utf8Of rest isMethod = do
  count <- rdU2 rest
  go count (BS.drop 2 rest) []
  where
    go 0 more acc = Just (reverse acc, more)
    go k more acc = do
      afterHead <- skipBytes 6 more
      (found, direct, _, more2) <- scanAttrs utf8Of afterHead isMethod
      go (k - 1) more2 (reverse (map (\(c, e, ss) -> (c, e, ss ++ direct)) found) ++ acc)

-- | Walk attributes; in a method, descend into @Code@ bodies.
-- Returns the scans found (@Code@ attributes), any direct
-- @StackMapTable@ bodies at this level, every attribute at this
-- level as (name, body) pairs in file order, and the remaining
-- bytes. The pairs tail is what the class-level caller reads;
-- member-level callers ignore it, so verdicts are unchanged.
-- See Note [Class-Bound Forwarding Evidence].
scanAttrs :: (Int -> BS.ByteString) -> BS.ByteString -> Bool
          -> Maybe ([MethodScan], [[Int]], [(BS.ByteString, BS.ByteString)], BS.ByteString)
scanAttrs utf8Of rest isMethod = do
  count <- rdU2 rest
  go count (BS.drop 2 rest) [] [] []
  where
    go 0 more found direct attrs = Just (reverse found, reverse direct, reverse attrs, more)
    go k more found direct attrs = do
      nameIdx <- rdU2 more
      len <- rdU4 (BS.drop 2 more)
      (body, more2) <- splitBytes len (BS.drop 6 more)
      let nm = utf8Of nameIdx
          bytesOf = map fromEnum (BS.unpack body)
      (found2, direct2) <- case nm of
        _ | isMethod && nm == asciiBytes "Code" -> do
              (code, excN, nestedRest) <- splitCodeBody body
              (_, nestedSmt, _, _) <- scanAttrs utf8Of nestedRest False
              Just ([(code, excN, nestedSmt)], [])
          | nm == asciiBytes "StackMapTable" ->
              Just ([], [bytesOf])
          | otherwise -> Just ([], [])
      go (k - 1) more2 (reverse found2 ++ found) (reverse direct2 ++ direct) ((nm, body) : attrs)

-- | Split a @Code@ body: code bytes, exception-table count, and
-- the nested-attribute bytes that follow the exception table.
splitCodeBody :: BS.ByteString -> Maybe ([Int], Int, BS.ByteString)
splitCodeBody body = do
  codeLen <- rdU4 (BS.drop 4 body)
  (code, after) <- splitBytes codeLen (BS.drop 8 body)
  excN <- rdU2 after
  nested <- skipBytes (2 + 8 * excN) after
  Just (map fromEnum (BS.unpack code), excN, nested)

-- | Class-level attribute name carrying forwarding evidence.
-- See Note [Class-Bound Forwarding Evidence].
ghcForwardersAttrName :: BS.ByteString
ghcForwardersAttrName = asciiBytes "GhcForwarders"

-- | Narrow archive-consumption check (see the Note): the named
-- class must carry exactly the expected @GhcForwarders@ payload.
-- @Nothing@ expected admits only no such attribute (the legacy
-- both-absent shape); @Just payload@ admits exactly one attribute
-- whose body is byte-identical to @payload@ (the caller binds it
-- with SHA-256 of the exact manifest bytes).
-- Missing, extra, duplicate, truncated (no structural scan),
-- stale and forged payloads all refuse, naming the class.
checkClassForwardingEvidence :: String -> BS.ByteString -> Maybe BS.ByteString -> Either String ()
checkClassForwardingEvidence name bytes expected = case scanClassFull bytes of
  Nothing -> Left ("emit-verify: class " ++ name
    ++ " is not structurally complete (truncated or corrupt GhcForwarders evidence)")
  Just (_, _, _, classAttrs) -> case (expected, [b | (n, b) <- classAttrs, n == ghcForwardersAttrName]) of
    (Nothing, []) -> Right ()
    (Nothing, _) -> Left ("emit-verify: class " ++ name
      ++ " carries unexpected GhcForwarders attribute (extra forwarding evidence)")
    (Just _, []) -> Left ("emit-verify: class " ++ name
      ++ " is missing required GhcForwarders attribute (forwarding evidence)")
    (Just payload, [body])
      | body == payload -> Right ()
      | otherwise -> Left ("emit-verify: class " ++ name
          ++ " GhcForwarders payload does not match paired manifest (stale or forged forwarding evidence)")
    (Just _, _ : _ : _) -> Left ("emit-verify: class " ++ name
      ++ " carries duplicate GhcForwarders attributes")

-- | Exact @StackMapTable@ defect of a class, if any (see the
-- Note): malformed frame bytes, a frame off an instruction
-- boundary, unwalkable bytecode, or a branching \/ handler-carrying
-- method with no non-empty table. Structurally unwalkable classes
-- keep the shallow gate and report no defect here.
-- See Note [Exact StackMapTable Verification].
stackMapTableDefect :: BS.ByteString -> Maybe String
stackMapTableDefect bytes = case scanClass bytes of
  Nothing -> Nothing
  Just (_, _, methods) -> defectOfMethods methods

-- | 'stackMapTableDefect' over an already-scanned method list.
defectOfMethods :: [MethodScan] -> Maybe String
defectOfMethods methods = firstDefect (map checkMethod methods)
  where
    firstDefect [] = Nothing
    firstDefect (Just why : _) = Just why
    firstDefect (Nothing : rest) = firstDefect rest
    checkMethod (code, excN, smts) = case walkCode code of
      Nothing -> Just "unwalkable bytecode in Code attribute"
      Just (branches, boundaries) -> case traverse parseFrames smts of
        Left why -> Just ("malformed StackMapTable: " ++ why)
        Right frameLists ->
          case firstOffBoundary (Set.fromList boundaries) frameLists of
            Just off ->
              Just ("StackMapTable frame at non-instruction offset " ++ show off)
            Nothing
              | (branches || excN > 0) && all null frameLists ->
                  Just "branching method without StackMapTable"
              | otherwise -> Nothing

-- | First frame offset outside the instruction-boundary set.
firstOffBoundary :: Set Int -> [[Int]] -> Maybe Int
firstOffBoundary boundarySet frameLists =
  case [o | offs <- frameLists, o <- offs, Set.notMember o boundarySet] of
    (off : _) -> Just off
    [] -> Nothing

-- | Decode one @StackMapTable@ body to its frame offsets, exactly:
-- entry count, JVMS 4.10.1.9 frame tags, verification-type tags
-- @0..8@ (@Object@ \/ @Uninitialized@ carry a @u2@), and no trailing
-- bytes. Any deviation is a named refusal, never a partial parse.
parseFrames :: [Int] -> Either String [Int]
parseFrames body = do
  (count, rest) <- takeU2 body "truncated StackMapTable entry count"
  (offsets, rest2) <- goFrames count rest (-1) []
  if null rest2
    then Right (reverse offsets)
    else Left "trailing bytes after StackMapTable frames"
  where
    goFrames 0 rest _ acc = Right (acc, rest)
    goFrames k rest prev acc = do
      (off, rest') <- takeFrame rest prev
      goFrames (k - 1) rest' off (off : acc)
    takeFrame [] _ = Left "truncated StackMapTable frame"
    takeFrame (tag : rest) prev
      | tag <= 63 = Right (prev + tag + 1, rest)
      | tag <= 127 = do
          rest' <- takeVType rest
          Right (prev + (tag - 64) + 1, rest')
      | tag == 247 = do
          (delta, rest1) <- takeU2 rest "truncated same_locals_1_stack_item_extended frame"
          rest2 <- takeVType rest1
          Right (prev + delta + 1, rest2)
      | tag >= 248 && tag <= 251 = do
          (delta, rest1) <- takeU2 rest "truncated chop/same frame"
          Right (prev + delta + 1, rest1)
      | tag >= 252 && tag <= 254 = do
          (delta, rest1) <- takeU2 rest "truncated append_frame"
          rest2 <- takeVTypes (tag - 251) rest1
          Right (prev + delta + 1, rest2)
      | tag == 255 = do
          (delta, rest1) <- takeU2 rest "truncated full_frame"
          (nLoc, rest2) <- takeU2 rest1 "truncated full_frame locals"
          rest3 <- takeVTypes nLoc rest2
          (nStk, rest4) <- takeU2 rest3 "truncated full_frame stack"
          rest5 <- takeVTypes nStk rest4
          Right (prev + delta + 1, rest5)
      | otherwise = Left ("reserved StackMapTable frame_type " ++ show tag)
    takeVTypes 0 rest = Right rest
    takeVTypes k rest = do
      rest' <- takeVType rest
      takeVTypes (k - 1) rest'
    takeVType [] = Left "truncated verification_type_info"
    takeVType (vtag : rest)
      | vtag <= 6 = Right rest
      | vtag == 7 || vtag == 8 = do
          (_, rest') <- takeU2 rest "truncated object verification_type_info"
          Right rest'
      | otherwise = Left ("bad verification_type_info tag " ++ show vtag)

takeU2 :: [Int] -> String -> Either String (Int, [Int])
takeU2 (hi : lo : rest) _ = Right (hi * 256 + lo, rest)
takeU2 _ why = Left why

-- | Total bytecode walk: branch presence and instruction-boundary
-- offsets. Switch padding aligns to the code-array start; @wide@
-- carries its modified opcode. Unwalkable (truncated) code is
-- 'Nothing', which the exact gate refuses.
walkCode :: [Int] -> Maybe (Bool, [Int])
walkCode code = go 0 code False []
  where
    total = length code
    go off [] branches bounds
      | off == total = Just (branches, reverse bounds)
      | otherwise = Nothing
    go off (op : rest) branches bounds = do
      (len, isBr) <- instrLen off op rest
      -- @rest@ holds the @total - off - 1@ bytes after @op@, so
      -- the fit test needs no fresh length walk per instruction.
      rest' <- if total - off >= len then Just (drop (len - 1) rest) else Nothing
      go (off + len) rest' (branches || isBr) (off : bounds)
    instrLen off op rest
      | op == 0xAA = switchLen off rest True
      | op == 0xAB = switchLen off rest False
      | op == 0xC4 = case rest of
          (sub : _) -> Just (if sub == 0x84 then 6 else 4, False)
          [] -> Nothing
      | otherwise = Just (plainLen op, isBranchOp op)
    switchLen off rest isTable =
      let pad = (4 - ((off + 1) `mod` 4)) `mod` 4
          body = drop pad rest
      in case takeU4s (if isTable then 3 else 2) body of
           Nothing -> Nothing
           Just vals -> switchLenOf pad isTable vals
    switchLenOf pad True vals = case vals of
      [_d, low, high]
        | high >= low -> Just (1 + pad + 12 + 4 * (high - low + 1), True)
      _other -> Nothing
    switchLenOf pad False vals = case vals of
      [_d, pairs]
        | pairs >= 0 -> Just (1 + pad + 8 + 8 * pairs, True)
      _other -> Nothing
    takeU4s :: Int -> [Int] -> Maybe [Int]
    takeU4s 0 _ = Just []
    takeU4s k rest = case rest of
      (a : b : c : d : more) -> (s32 a b c d :) <$> takeU4s (k - 1) more
      _other -> Nothing
    s32 a b c d =
      let v = ((a * 256 + b) * 256 + c) * 256 + d
      in if v >= 2147483648 then v - 4294967296 else v
    plainLen op
      | op == 0x10 || op == 0x12 = 2
      | op == 0x11 || op == 0x13 || op == 0x14 || op == 0x84 = 3
      | op >= 0x15 && op <= 0x19 = 2
      | op >= 0x36 && op <= 0x3A = 2
      | op >= 0x99 && op <= 0xA8 = 3
      | op == 0xA9 = 2
      | op >= 0xB2 && op <= 0xB8 = 3
      | op == 0xB9 || op == 0xBA = 5
      | op == 0xBB || op == 0xBD || op == 0xC0 || op == 0xC1 = 3
      | op == 0xBC = 2
      | op == 0xC5 = 4
      | op == 0xC6 || op == 0xC7 = 3
      | op == 0xC8 || op == 0xC9 = 5
      | otherwise = 1
    isBranchOp op =
      (op >= 0x99 && op <= 0xA8) || op == 0xAA || op == 0xAB
        || op == 0xC6 || op == 0xC7 || op == 0xC8 || op == 0xC9

-- ---------------------------------------------------------------------------
-- Production-ABI preflight (see Note [Production ABI Preflight])
-- ---------------------------------------------------------------------------

-- | Superclasses a production guest may declare: @ghcjvm\/rts\/Code@
-- for module classes and @ghcjvm\/rts\/Con@ for the wide-Con
-- companions @Loader.check@ routes to its strict companion rule.
-- Exact production @Loader.java@ superclass rule.
-- See Note [Production ABI Preflight].
productionGuestSuperclasses :: [String]
productionGuestSuperclasses = ["ghcjvm/rts/Code", "ghcjvm/rts/Con"]

-- | The one superclass a declared production host launcher may
-- declare (@java\/lang\/Object@, as @JvmProductionLower@ emits).
-- See Note [Production ABI Preflight].
productionHostSuperclass :: String
productionHostSuperclass = "java/lang/Object"

-- | Declared @this_class@ internal name of a class file, resolved
-- through its @CONSTANT_Class@ pool entry; 'Nothing' when the pool
-- cannot be walked or the index is zero\/unresolved.
-- See Note [Production ABI Preflight].
classFileDeclaredName :: BS.ByteString -> Maybe String
classFileDeclaredName bytes = parseProdPool bytes >>= ppDeclared

-- | Declared @super_class@ internal name of a class file, resolved
-- through its @CONSTANT_Class@ pool entry; 'Nothing' when the pool
-- cannot be walked or the index is zero\/unresolved (an interface,
-- or @super_class@ @0@, which @Loader.check@ refuses as no
-- superclass).
-- See Note [Production ABI Preflight].
classFileSuperclassName :: BS.ByteString -> Maybe String
classFileSuperclassName bytes = parseProdPool bytes >>= ppSuper

-- | Pool facts for the production preflight, resolved once from
-- the single strict 'walkPoolFull' walk: declared this\/super
-- names, every @CONSTANT_Class@ name (in 'cpClassRefs' order,
-- reverse pool order, so the first refused reference named is
-- unchanged), every member reference (pool order, as
-- 'cpMemberRefs'), and every @NameAndType@\/@MethodType@
-- descriptor string (pool order across both entry kinds).
-- Unresolved entries are dropped, exactly as the lenient scans
-- dropped them; the preflight reaches this only on
-- @scanClass@-complete bytes, so an unreadable pool here fails
-- closed as structurally incomplete.
-- See Note [Production ABI Preflight].
data ProdPool = ProdPool
  { ppDeclared :: Maybe String
  , ppSuper :: Maybe String
  , ppClassRefs :: [String]
  , ppMembers :: [(String, String, String)]
  , ppDescs :: [String]
  }

parseProdPool :: BS.ByteString -> Maybe ProdPool
parseProdPool bytes = do
  poolN <- word16beOpt (BS.take 2 (BS.drop 8 bytes))
  (utf8s, classes, nts, members, mtDescs, rest0) <-
    walkPoolFull poolN 1 (BS.drop 10 bytes) [] [] [] [] []
  let utf8Map = Map.fromList utf8s
      classMap = Map.fromList classes
      ntMap = Map.fromList nts
      resolveAt off = do
        idx <- rdU2 (BS.drop off rest0)
        if idx == 0 then Nothing else nameOfClass idx
      nameOfClass idx = do
        nameIdx <- Map.lookup idx classMap
        body <- Map.lookup nameIdx utf8Map
        Just (map (toEnum . fromEnum) (BS.unpack body))
      utf8Of idx = map (toEnum . fromEnum) . BS.unpack <$> Map.lookup idx utf8Map
      descOrder = map snd (sort (mtDescs ++ [(e, d) | (e, (_, d)) <- nts]))
      resolveMember (_, (ci, ni)) = do
        owner <- nameOfClass ci
        (nIdx, dIdx) <- Map.lookup ni ntMap
        member <- utf8Of nIdx
        desc <- utf8Of dIdx
        pure (owner, member, desc)
  -- A class row maps a Class index to a Utf8 index. Resolve the
  -- Class index, never the Utf8 index as if it were a second Class.
  -- Every row must resolve. Dropping a failed lookup would omit a
  -- guest reference from the Loader allowlist check.
  refs <- mapM (nameOfClass . fst) (reverse classes)
  memberRefs <- mapM resolveMember members
  descriptors <- mapM utf8Of descOrder
  Just ProdPool
    { ppDeclared = resolveAt 2
    , ppSuper = resolveAt 4
    , ppClassRefs = refs
    , ppMembers = memberRefs
    , ppDescs = descriptors
    }

-- | @Loader.allowed@ verdict for one guest reference under the
-- default profile (no opt-in host FFI): primitive cores pass, then
-- the own-module prefix (equal or @prefix$@-nested), the exact RTS
-- and @java.lang@ allowlists, and the @Con$@\/@UnboxedRet$@ prefix
-- shapes. Copied from production @Loader.java@ ('allowed').
-- See Note [Production ABI Preflight].
loaderAllowsGuestRef :: String -> String -> Bool
loaderAllowsGuestRef prefix ref0
  | length core == 1 = True
  | core == prefix = True
  | startsWithDollar core prefix = True
  | core `Set.member` loaderRtsSet = True
  | core `Set.member` loaderJavaSet = True
  | "ghcjvm/rts/Con$" `isPrefixOf` core = True
  | "ghcjvm/rts/UnboxedRet$" `isPrefixOf` core = True
  | otherwise = False
  where core = coreTypeName ref0

-- | Exact bootstrap descriptors @Loader.descriptor@ exempts
-- (@BOOTSTRAP_DESCS@, @FFI_BOOTSTRAP_DESCS@, @IMPORT_BOOTSTRAP_DESCS@,
-- @CAF_BOOTSTRAP_DESCS@, @CONDY_BOOTSTRAP_DESCS@,
-- @CAS_BOOTSTRAP_DESCS@, @SPEC_BOOTSTRAP_DESCS@ in @Loader.java@).
-- See Note [Production ABI Preflight].
bootstrapExactDescriptors :: Set String
bootstrapExactDescriptors = Set.fromList
  [ "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;)Ljava/lang/invoke/CallSite;"
  , "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;I)Ljava/lang/invoke/CallSite;"
  , "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;Ljava/lang/String;)Ljava/lang/invoke/CallSite;"
  , "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;I)Ljava/lang/invoke/CallSite;"
  , "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;)Ljava/lang/invoke/CallSite;"
  , "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/Class;Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;)Ljava/lang/Object;"
  , "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/Class;I)Ljava/lang/Object;"
  , "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;I)Ljava/lang/invoke/CallSite;"
  ]

-- | Module prefix of a declared guest name: the name truncated at
-- its first @$@ (companions share their module class's prefix, as
-- @Loader.loadCompanions@ passes the module prefix).
-- See Note [Production ABI Preflight].
guestModulePrefix :: String -> String
guestModulePrefix = takeWhile (/= '$')

-- | True for a statically-bound direct-worker method reference
-- (@Loader.isDirectWorkerRef@): an @hs\/@ owner, a
-- @b\<N\>$direct\/$sdirect\/$pure\/$pureRec\/$unboxed\/$jvmDirect@
-- name, and a @Fiber@-led descriptor.
-- See Note [Production ABI Preflight].
isProductionDirectWorkerRef :: (String, String, String) -> Bool
isProductionDirectWorkerRef (owner, name, desc) =
  "hs/" `isPrefixOf` owner
    && isDirectWorkerName name
    && "(Lghcjvm/rts/Fiber;" `isPrefixOf` desc

-- | @Loader.isDirectWorkerName@: @b\<digits\>$@ plus one of the six
-- worker suffixes, exactly.
-- See Note [Production ABI Preflight].
isDirectWorkerName :: String -> Bool
isDirectWorkerName name = case name of
  ('b' : rest) -> case span isDigit10 rest of
    (digits, '$' : suffix)
      | not (null digits) -> suffix `elem`
          ["direct", "sdirect", "pure", "pureRec", "unboxed", "jvmDirect"]
    _ -> False
  _ -> False
  where isDigit10 c = c >= '0' && c <= '9'

-- | Class types named by one field or method descriptor, in order:
-- @L...;@ cores (array brackets stripped). A malformed descriptor
-- (unterminated @L@, missing return type, empty) yields one
-- @\<malformed-descriptor>@ sentinel core, which no allowlist admits,
-- so it fails closed at the caller.
-- See Note [Production ABI Preflight].
descriptorClassTypes :: String -> [String]
descriptorClassTypes desc
  | desc `Set.member` bootstrapExactDescriptors = []
  | otherwise = case desc of
      ('(' : rest) -> methodTypes rest
      _ -> fst (fieldType desc)
  where
    methodTypes s = case s of
      (')' : ret) -> fst (fieldType ret)
      [] -> ["<malformed-descriptor>"]
      _ -> let (ts, s') = fieldType s in ts ++ methodTypes s'
    fieldType s = case dropWhile (== '[') s of
      ('L' : rest) -> case break (== ';') rest of
        (nm, ';' : more) -> ([nm], more)
        _ -> (["<malformed-descriptor>"], "")
      (_ : more) -> ([], more)
      [] -> (["<malformed-descriptor>"], "")

-- | Production-ABI preflight before jar packaging (see Note
-- [Production ABI Preflight]): 'hostNames' are the exact internal
-- names of the program's host launcher classes (empty for a
-- program launched by an external RTS launcher); every named host
-- must be present. Every unlisted class is a guest and must
-- satisfy the full guest contract. Fails closed naming the first
-- offending class and cause. The real @Loader.check@ remains
-- required externally for every guest.
verifyProductionAbiClasses :: [String] -> [(String, BS.ByteString)]
                            -> Either String EmitVerifyReport
verifyProductionAbiClasses hostNames classes
  | null classes =
      Left "production-abi: empty program has no classes to verify"
  | any null hostNames =
      Left "production-abi: empty host class name in configuration"
  | otherwise = case firstDuplicate (map fst classes) of
      Just dup -> Left ("production-abi: duplicate class name " ++ dup)
      Nothing -> case missingHost of
        Just h -> Left ("production-abi: host class " ++ h
          ++ " missing from program")
        Nothing -> do
          smts <- mapM checkOne classes
          Right (EmitVerifyReport (length classes)
            (length (filter id smts)) totalBytes)
  where
    hostSet = Set.fromList hostNames
    programSet = Set.fromList (map fst classes)
    missingHost = case [h | h <- hostNames, Set.notMember h programSet] of
      (h : _) -> Just h
      [] -> Nothing
    totalBytes = sum (map (BS.length . snd) classes)
    checkOne (name, bytes)
      | BS.length bytes < 10 =
          Left ("production-abi: class file too short in " ++ name)
      | magic /= [0xCA, 0xFE, 0xBA, 0xBE] =
          Left ("production-abi: bad magic in " ++ name)
      | minor /= Just emitClassMinor || major /= Just emitClassMajor =
          Left ("production-abi: bad version in " ++ name
            ++ " (want minor 0 major 69)")
      | poolBad =
          Left ("production-abi: oversize constant pool in " ++ name)
      | otherwise = case scanClass bytes of
          Nothing -> Left ("production-abi: class " ++ name
            ++ " is not structurally complete")
          Just (_, _, methods) -> case parseProdPool bytes of
            Nothing -> Left ("production-abi: class " ++ name
              ++ " is not structurally complete")
            Just pool -> do
              let hasSmt = any (\(_, _, ss) -> not (null ss)) methods
              checkIdentity name pool
              if Set.member name hostSet
                then checkHostSuper name pool >> Right hasSmt
                else checkGuest name pool >> Right hasSmt
      where
        magic = map fromEnum (BS.unpack (BS.take 4 bytes))
        minor = word16beOpt (BS.take 2 (BS.drop 4 bytes))
        major = word16beOpt (BS.take 2 (BS.drop 6 bytes))
        poolBad = case word16beOpt (BS.take 2 (BS.drop 8 bytes)) of
          Just n -> poolCountOversize n
          Nothing -> True

-- | Both roles must declare exactly their entry name.
-- See Note [Production ABI Preflight].
checkIdentity :: String -> ProdPool -> Either String ()
checkIdentity name pool = case ppDeclared pool of
  Just d
    | d == name -> Right ()
    | otherwise -> Left ("production-abi: class " ++ name
        ++ " declares this_class " ++ d ++ " (entry-name mismatch)")
  Nothing -> Left ("production-abi: class " ++ name
    ++ " has unresolved this_class")

-- | A named host launcher must extend @java\/lang\/Object@; its
-- references are host references and are not guest-constrained.
-- See Note [Production ABI Preflight].
checkHostSuper :: String -> ProdPool -> Either String ()
checkHostSuper name pool = case ppSuper pool of
  Just s
    | s == productionHostSuperclass -> Right ()
    | otherwise -> Left ("production-abi: host class " ++ name
        ++ " superclass must be " ++ productionHostSuperclass
        ++ ", got " ++ s)
  Nothing -> Left ("production-abi: host class " ++ name
    ++ " has unresolved superclass")

-- | Guest contract: @Code@\/@Con@ superclass plus every class and
-- descriptor reference @Loader.allowed@-clean (direct-worker and
-- wide-Con bounds-carrier exemptions as in @Loader.check@).
-- See Note [Production ABI Preflight].
checkGuest :: String -> ProdPool -> Either String ()
checkGuest name pool = case ppSuper pool of
  Nothing -> Left ("production-abi: guest class " ++ name
    ++ " has unresolved superclass")
  Just sup
    | sup `notElem` productionGuestSuperclasses ->
        Left ("production-abi: guest class " ++ name
          ++ " superclass must be ghcjvm/rts/Code or ghcjvm/rts/Con, got " ++ sup)
    | otherwise -> checkGuestRefs name sup pool

-- | Guest reference scan over @CONSTANT_Class@ entries, direct
-- workers, and name-and-type\/method-type descriptors.
-- See Note [Production ABI Preflight].
checkGuestRefs :: String -> String -> ProdPool -> Either String ()
checkGuestRefs name sup pool
  | not (null badWorkers) =
      Left ("production-abi: guest class " ++ name
        ++ " references non-worker member " ++ badWorkers)
  | otherwise = case badRefs of
      (r : _) -> Left ("production-abi: guest class " ++ name ++ " references "
        ++ r
        ++ ", outside its module, the runtime allowlist and the java.lang allowlist")
      [] -> case badDesc of
        Just d -> Left ("production-abi: guest class " ++ name
          ++ " descriptor references " ++ d
          ++ ", outside its module, the runtime allowlist and the java.lang allowlist")
        Nothing -> Right ()
  where
    prefix = guestModulePrefix name
    memberRefs = ppMembers pool
    workerOwners = Set.fromList
      -- Loader.directWorkerOwners excludes same-module references.
      -- A module may read its own fields and call its own workers.
      [o | r@(o, _, _) <- memberRefs, isProductionDirectWorkerRef r
         , o /= name, o /= prefix, not (startsWithDollar o prefix)
         , not (startsWithDollar name o), not (startsWithDollar o name)]
    badWorkers = case [show (o, n, d)
                       | r@(o, n, d) <- memberRefs
                       , Set.member o workerOwners
                       , not (isProductionDirectWorkerRef r)] of
      (b : _) -> b
      [] -> ""
    refs = ppClassRefs pool
    badRefs = [r | r <- refs, not (guestRefOk r)]
    guestRefOk r0 =
      let core = coreTypeName r0
      in loaderAllowsGuestRef prefix r0
        || Set.member core workerOwners
        || (sup == "ghcjvm/rts/Con"
            && core == "java/lang/IndexOutOfBoundsException")
    descTypes = [t | d <- ppDescs pool
                   , not (d `Set.member` bootstrapExactDescriptors)
                   , t <- descriptorClassTypes d]
    -- Descriptor types get no direct-worker or wide-Con IOOBE
    -- exemption: @Loader.descriptor@ routes them only through
    -- @allowed@ (those exemptions cover @ClassEntry@ refs only).
    badDesc = case [t | t <- descTypes, not (loaderAllowsGuestRef prefix t)] of
      (t : _) -> Just t
      [] -> Nothing
