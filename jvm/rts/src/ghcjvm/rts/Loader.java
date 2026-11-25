// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.Attributes;
import java.lang.classfile.BootstrapMethodEntry;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.BootstrapMethodsAttribute;
import java.lang.classfile.constantpool.ClassEntry;
import java.lang.classfile.constantpool.DynamicConstantPoolEntry;
import java.lang.classfile.constantpool.FieldRefEntry;
import java.lang.classfile.constantpool.IntegerEntry;
import java.lang.classfile.constantpool.InterfaceMethodRefEntry;
import java.lang.classfile.constantpool.InvokeDynamicEntry;
import java.lang.classfile.constantpool.MethodHandleEntry;
import java.lang.classfile.constantpool.MethodRefEntry;
import java.lang.classfile.constantpool.MethodTypeEntry;
import java.lang.classfile.constantpool.NameAndTypeEntry;
import java.lang.classfile.constantpool.PoolEntry;
import java.lang.classfile.constantpool.StringEntry;
import java.lang.classfile.instruction.ConstantInstruction;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeDynamicInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.MonitorInstruction;
import java.lang.classfile.instruction.NewMultiArrayInstruction;
import java.lang.classfile.instruction.NewObjectInstruction;
import java.lang.classfile.instruction.NewReferenceArrayInstruction;
import java.lang.classfile.instruction.TypeCheckInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * The checked loader for generated classes (ADR 0012 sections 1 and 8).
 *
 * <p>Before a class is defined it must parse, pass the Class-File API
 * verifier, have no {@code <clinit>}, and reference only its own module's
 * classes, the runtime classes generated code uses ({@link #RTS_ALLOWLIST}
 * and the constructor shapes {@code Con$*}) and an allowlist of
 * {@code java.lang} classes. Generated classes never name another module's
 * classes, so the only classes resolved through the parent are the runtime's.
 * The module class itself must live under {@code hs/<unit>/<module>} (RC-16);
 * {@link #load} / {@link #verify} refuse a class outside that prefix. The
 * runtime allowlist keeps the launcher, linker and loader out of reach: a
 * generated class that names {@code ghcjvm.rts.Main} could exit the JVM.
 */
public final class Loader extends ClassLoader {
  /**
   * The java.lang classes generated code may reference. ArithmeticException
   * is the established divide-fault carrier (siblings throw it implicitly
   * via JVM division; the RTS catches it); quotRemWord2# constructs it
   * explicitly only where no implicit throw is reachable (nonzero divisor
   * with high word above it). Instantiating it grants no capability beyond
   * the fault itself. Keep profiles/initial-profile.json in lockstep
   * (test_the_profile_equals_the_runtime_constants).
   */
  public static final Set<String> JAVA_ALLOWLIST =
      Set.of("java/lang/Object", "java/lang/String", "java/lang/Long", "java/lang/Integer", "java/lang/Double", "java/lang/Float", "java/lang/Math", "java/lang/ArithmeticException");

  /** The runtime classes generated code may reference, besides the {@code Con$} shapes. */
  public static final Set<String> RTS_ALLOWLIST = Set.of(
      "ghcjvm/rts/Code",
      // W28: runtime-internal typed fast-apply receiver (Closure is not a
      // public interop surface per INV-COMP-005; RTS-verified module code
      // only, like the other entries here).
      "ghcjvm/rts/Closure",
      "ghcjvm/rts/Con",
      // W21-1 cliff shapes, listed explicitly (the ghcjvm/rts/Con$ prefix
      // rule below already admits every Con$ nested class; these entries
      // pin the codegen-visible contract for Bin-node/Double-vector code).
      "ghcjvm/rts/Con$W1R3",
      "ghcjvm/rts/Con$W1R4",
      "ghcjvm/rts/Con$W3",
      "ghcjvm/rts/Con$W4",
      // W25 wide-flat shapes, listed explicitly for the same reason
      // (3D-plus-child and wide-AST/octree constructors).
      "ghcjvm/rts/Con$W3R1",
      "ghcjvm/rts/Con$R5",
      "ghcjvm/rts/Con$R6",
      "ghcjvm/rts/Con$R7",
      "ghcjvm/rts/Con$R8",
      "ghcjvm/rts/Con$ConN",
      "ghcjvm/rts/Fiber",
      "ghcjvm/rts/Info",
      "ghcjvm/rts/Thunk",
      "ghcjvm/rts/ThunkUpdate",
      // Wave 22A (ISO-03): guest code allocates selectors/single-entry
      // thunks through Thunk factories (owner stays ghcjvm/rts/Thunk),
      // but the shapes are named RTS types; pin them explicitly.
      "ghcjvm/rts/Thunk$Selector",
      "ghcjvm/rts/Thunk$SelectorFrame",
      "ghcjvm/rts/Thunk$SingleEntry",
      "ghcjvm/rts/Thunk$SingleEntry$R2",
      "ghcjvm/rts/Thunk$SingleEntry$R3",
      "ghcjvm/rts/Thunk$SingleEntry$W1",
      "ghcjvm/rts/Thunk$SingleEntry$W2",
      "ghcjvm/rts/Thunk$SingleEntry$W1R1",
      "ghcjvm/rts/Thunk$SingleEntry$W1R2",
      "ghcjvm/rts/Thunk$SingleEntry$W2R1",
      "ghcjvm/rts/Thunk$SingleEntry$W2R2",
      "ghcjvm/rts/Pap",
      "ghcjvm/rts/Pap$C0",
      "ghcjvm/rts/Pap$R1",
      "ghcjvm/rts/Pap$R2",
      "ghcjvm/rts/Pap$W1",
      "ghcjvm/rts/Pap$W2",
      "ghcjvm/rts/Pap$W1R1",
      "ghcjvm/rts/Pap$W1R2",
      "ghcjvm/rts/Pap$W2R1",
      "ghcjvm/rts/Pap$W2R2",
      "ghcjvm/rts/Pap$N",
      "ghcjvm/rts/Apply",
      "ghcjvm/rts/ApplyFrame",
      "ghcjvm/rts/KeepAlive",
      "ghcjvm/rts/CafRegistry",
      "ghcjvm/rts/HsException",
      "ghcjvm/rts/HsArray",
      "ghcjvm/rts/CatchFrame",
      "ghcjvm/rts/MaskFrame",
      "ghcjvm/rts/UnderflowFrame",
      "ghcjvm/rts/ProfileFrame",
      "ghcjvm/rts/CaptureFrame",
      "ghcjvm/rts/StackCapture",
      "ghcjvm/rts/ApStack",
      "ghcjvm/rts/AsyncReq",
      "ghcjvm/rts/AsyncResume",
      "ghcjvm/rts/ByteArray",
      "ghcjvm/rts/ByteArray$CountedLoopView",
      "ghcjvm/rts/ByteArrayOps",
      "ghcjvm/rts/MutVar",
      "ghcjvm/rts/MVar",
      "ghcjvm/rts/Stm",
      "ghcjvm/rts/TVar",
      "ghcjvm/rts/StmTxn",
      "ghcjvm/rts/AtomicallyFrame",
      "ghcjvm/rts/AtomicallyResume",
      "ghcjvm/rts/CatchRetryFrame",
      "ghcjvm/rts/CatchStmFrame",
      "ghcjvm/rts/ContinueResume",
      "ghcjvm/rts/MVarPutResume",
      "ghcjvm/rts/FdWrite",
      "ghcjvm/rts/FingerprintMd5",
      "ghcjvm/rts/LibdwDisabled",
      "ghcjvm/rts/RtsExceptions",
      "ghcjvm/rts/Addr",
      "ghcjvm/rts/StableTable",
      "ghcjvm/rts/StablePtrOps",
      "ghcjvm/rts/StablePtrCells",
      "ghcjvm/rts/ForeignPtrOps",
      "ghcjvm/rts/ThreadId",
      "ghcjvm/rts/ThreadOps",
      "ghcjvm/rts/ThreadLabelOps",
      "ghcjvm/rts/KillThreadOps",
      "ghcjvm/rts/ForkOps",
      "ghcjvm/rts/ForkOps$ChildBoot",
      "ghcjvm/rts/Scheduler",
      "ghcjvm/rts/SparkPool",
      "ghcjvm/rts/SparkPool$Spark",
      "ghcjvm/rts/SparkPrimopOps",
      "ghcjvm/rts/Delay",
      "ghcjvm/rts/TimeoutOps",
      "ghcjvm/rts/MonotonicClock",
      "ghcjvm/rts/FdWaitOps",
      "ghcjvm/rts/NandResume",
      "ghcjvm/rts/PosixFdOps",
      "ghcjvm/rts/PosixFdTable",
      "ghcjvm/rts/LibcStdioOps",
      "ghcjvm/rts/DeviceTty",
      "ghcjvm/rts/SafeIoOps",
      "ghcjvm/rts/EventManagerStore",
      "ghcjvm/rts/IOManagerThreadStore",
      "ghcjvm/rts/SavedTermiosStore",
      "ghcjvm/rts/MallocOps",
      "ghcjvm/rts/PosixStatFieldsOps",
      "ghcjvm/rts/PosixTermOps",
      "ghcjvm/rts/VecByteArrayOps",
      "ghcjvm/rts/VecIntegralOps",
      "ghcjvm/rts/VecArithOps",
      "ghcjvm/rts/VecFmaOps",
      "ghcjvm/rts/VecFmaOps$FmaOp",
      "ghcjvm/rts/VecMinMaxOps",
      "ghcjvm/rts/VecStructOps",
      "ghcjvm/rts/VecOffAddrOps",
      "ghcjvm/rts/VecCarrier",
      "ghcjvm/rts/VecCarrier$Kind",
      "ghcjvm/rts/StackClone",
      "ghcjvm/rts/StackClone$Snapshot",
      "ghcjvm/rts/StackClone$CloneFailedException",
      "ghcjvm/rts/StackDecodeFacade",
      "ghcjvm/rts/AddrCopyOps",
      "ghcjvm/rts/MemMoveOps",
      "ghcjvm/rts/CStringOps",
      "ghcjvm/rts/CharPredTables",
      "ghcjvm/rts/FloatClassifyOps",
      "ghcjvm/rts/DoubleClassifyOps",
      "ghcjvm/rts/ByteArrayAddrCopyOps",
      "ghcjvm/rts/TraceSink",
      "ghcjvm/rts/Queue2VoidApply",
      "ghcjvm/rts/Weak",
      "ghcjvm/rts/WeakResume",
      "ghcjvm/rts/TopHandlerOps",
      "ghcjvm/rts/SubwordAddrCasOps",
      "ghcjvm/rts/AnnotateStackFrame",
      "ghcjvm/rts/ThreadObserveOps",
      "ghcjvm/rts/NativeMath",
      "ghcjvm/rts/OffAddrPointerOps",
      "ghcjvm/rts/ByteArrayPointerOps",
      "ghcjvm/rts/NarrowAddrCasOps",
      "ghcjvm/rts/NarrowByteArrayCasOps",
      "ghcjvm/rts/AddrPointerAtomicOps",
      "ghcjvm/rts/IpeOps",
      "ghcjvm/rts/LocaleIconvOwner",
      "ghcjvm/rts/IconvOps",
      "ghcjvm/rts/DeviceErrno",
      "ghcjvm/rts/StrerrorOps",
      "ghcjvm/rts/HeapClosureOps",
      "ghcjvm/rts/WhereFromOps",
      "ghcjvm/rts/UnpackClosureOps",
      "ghcjvm/rts/CompactRegionOps",
      "ghcjvm/rts/CompactBlockOps",
      "ghcjvm/rts/BcoOps",
      "ghcjvm/rts/AllocationCounterOps",
      "ghcjvm/rts/AllocationCharge",
      // W24b: $jvmDirect workers outlined gates call into the speculation
      // probes (entry shouldEnter, fuel quantumSlowPath).
      "ghcjvm/rts/JvmDirectSupport",
      "ghcjvm/rts/PrimFloatEncodeOps",
      "ghcjvm/rts/ApStackValOps",
      "ghcjvm/rts/HeapAddrOps",
      "ghcjvm/rts/SignalInstallOps",
      "ghcjvm/rts/StackOverflowReportOps",
      "ghcjvm/rts/ErrorBelchOps",
      "ghcjvm/rts/HeapOverflowReportOps",
      "ghcjvm/rts/RuntimeExitOps",
      "ghcjvm/rts/RaiseOps",
      "ghcjvm/rts/ProgramArgv",
      "ghcjvm/rts/S0ManagedSnapshotOps",
      "ghcjvm/rts/ApplyBootstrap",
      "ghcjvm/rts/FfiDowncallBootstrap",
      "ghcjvm/rts/ImportBootstrap",
      "ghcjvm/rts/CafBootstrap",
      "ghcjvm/rts/LinkerCondyBootstrap",
      // Slice 2 (ADR 0031): content-addressed condy/indy cross-SCC linking.
      "ghcjvm/rts/CasLinkBootstrap",
      // Wave 32E: fault-reverting speculative-thunk-elision bootstrap (one
      // int static arg = dense speculation slot, ()Closure call-site type).
      "ghcjvm/rts/SpeculativeEvalBootstrap",
      // Wave 33B: Valhalla value-carrier factories (PEA-friendly final
      // carriers plus preview value-class synthesis; identity-sensitive
      // StableName#-keyed types stay boxed by the carrier guard).
      "ghcjvm/rts/ValhallaValueCarriers",
      "ghcjvm/rts/BigNatOps",
      // Wave 33F: synchronous evaluated-IS/IP/IN helpers called by the
      // emitIntegerCallSite medium path (pure Java, no new capabilities).
      "ghcjvm/rts/IntegerFastOps",
      "ghcjvm/rts/ByteStringPackOps",
      // Wave 23: pure-<init> multi-result return carriers. The outer
      // entry covers exact references; the explicit startsWith rule in
      // allowed() below admits every ghcjvm/rts/UnboxedRet$* nested
      // carrier. The thirty-nine shapes are pinned explicitly here for the
      // same reason as the Con$ shapes above (codegen-visible contract).
      "ghcjvm/rts/UnboxedRet",
      "ghcjvm/rts/UnboxedRet$RetWW",
      "ghcjvm/rts/UnboxedRet$RetWWW",
      "ghcjvm/rts/UnboxedRet$RetWWWW",
      "ghcjvm/rts/UnboxedRet$RetWD",
      "ghcjvm/rts/UnboxedRet$RetDW",
      "ghcjvm/rts/UnboxedRet$RetDD",
      "ghcjvm/rts/UnboxedRet$RetWR",
      "ghcjvm/rts/UnboxedRet$RetRW",
      "ghcjvm/rts/UnboxedRet$RetW2R1",
      "ghcjvm/rts/UnboxedRet$RetRWW",
      "ghcjvm/rts/UnboxedRet$RetWRR",
      "ghcjvm/rts/UnboxedRet$RetRRW",
      "ghcjvm/rts/UnboxedRet$RetRR",
      "ghcjvm/rts/UnboxedRet$RetRRR",
      "ghcjvm/rts/UnboxedRet$RetRRRR",
      "ghcjvm/rts/UnboxedRet$RetDR",
      "ghcjvm/rts/UnboxedRet$RetRD",
      "ghcjvm/rts/UnboxedRet$RetDDD",
      "ghcjvm/rts/UnboxedRet$RetWWD",
      "ghcjvm/rts/UnboxedRet$RetWDW",
      "ghcjvm/rts/UnboxedRet$RetDWW",
      "ghcjvm/rts/UnboxedRet$RetWDD",
      "ghcjvm/rts/UnboxedRet$RetDWD",
      "ghcjvm/rts/UnboxedRet$RetDDW",
      "ghcjvm/rts/UnboxedRet$RetDDDD",
      "ghcjvm/rts/UnboxedRet$RetDWWW",
      "ghcjvm/rts/UnboxedRet$RetWDWW",
      "ghcjvm/rts/UnboxedRet$RetWWDW",
      "ghcjvm/rts/UnboxedRet$RetWWWD",
      "ghcjvm/rts/UnboxedRet$RetDDWW",
      "ghcjvm/rts/UnboxedRet$RetDWDW",
      "ghcjvm/rts/UnboxedRet$RetDWWD",
      "ghcjvm/rts/UnboxedRet$RetWDDW",
      "ghcjvm/rts/UnboxedRet$RetWDWD",
      "ghcjvm/rts/UnboxedRet$RetWWDD",
      "ghcjvm/rts/UnboxedRet$RetDDDW",
      "ghcjvm/rts/UnboxedRet$RetDDWD",
      "ghcjvm/rts/UnboxedRet$RetDWDD",
      "ghcjvm/rts/UnboxedRet$RetWDDD");

  /** A generated class that failed a check. */
  public static final class Rejected extends Exception {
    @java.io.Serial private static final long serialVersionUID = 1L;

    public Rejected(String message) {
      super(message);
    }
  }

  private final Map<String, byte[]> classes;
  private final Set<String> verified = new java.util.HashSet<>();

  /**
   * Test-only observable: executions of {@link #check} in this process.
   * Never gates a decision; reset with {@link #resetCheckCallsForTests}.
   */
  private static int checkCalls = 0;

  /** Executions of {@link #check} since the last {@link #resetCheckCallsForTests}. */
  static int checkCallsForTests() {
    return checkCalls;
  }

  /** Reset {@link #checkCallsForTests} (tests only; never gates a decision). */
  static void resetCheckCallsForTests() {
    checkCalls = 0;
  }

  /** {@code classes} maps internal names ({@code hs/main/M}) to bytes. */
  public Loader(Map<String, byte[]> classes) {
    super(Loader.class.getClassLoader());
    this.classes = Map.copyOf(classes);
  }

  /**
   * Record that {@code internalName} already passed {@link #check} on bytes
   * reference-identical to this loader's copy, so {@link #load} may define
   * without re-parsing (cold-start: the Linker plan phase already ran the
   * identical check on the identical array moments earlier in this process,
   * and re-running it under an unwarmed JVM costs a full parse+verify per
   * class per fork).
   *
   * <p>Sound only when the recorded bytes are the same array the check ran
   * on: callers must establish that (the Linker records only digest-verified
   * fetch-cache hits, never parent bytes or unchecked companions). {@link
   * #load} still enforces {@code underPrefix}, and HotSpot still verifies at
   * {@code defineClass}; bytes that were never checked are still refused by
   * the plan-time check before any define.
   */
  void noteChecked(String internalName, String modulePrefix) {
    verified.add(internalName + "\0" + modulePrefix);
  }

  /** Check one module class without defining it. */
  public void verify(String internalName, String modulePrefix) throws Rejected {
    byte[] bytes = classes.get(internalName);
    if (bytes == null) {
      throw new Rejected("no class " + internalName);
    }
    underPrefix(internalName, modulePrefix);
    String key = internalName + "\0" + modulePrefix;
    if (!verified.contains(key)) {
      check(internalName, modulePrefix, bytes);
      verified.add(key);
    }
  }

  /** Check and define one module class (and nothing it names but itself). */
  public Class<?> load(String internalName, String modulePrefix) throws Rejected {
    byte[] bytes = classes.get(internalName);
    if (bytes == null) {
      throw new Rejected("no class " + internalName);
    }
    underPrefix(internalName, modulePrefix);
    String key = internalName + "\0" + modulePrefix;
    if (!verified.contains(key)) {
      check(internalName, modulePrefix, bytes);
      verified.add(key);
    }
    String binary = internalName.replace('/', '.');
    Class<?> c = findLoadedClass(binary);
    if (c != null) {
      return c;
    }
    try {
      return defineClass(binary, bytes, 0, bytes.length);
    } catch (LinkageError e) {
      // HotSpot can still refuse what the Class-File API accepted (final
      // superclass, missing superclass, …). Map those to Rejected so link
      // stays on the typed exit-5 contract (L20-2).
      throw new Rejected(internalName + ": host linkage failed: " + e);
    }
  }

  /**
   * ISO-05 Part 2: check and define every companion class nested directly
   * under the module namespace (e.g. {@code hs/main/M$Con_w4r4}) before the
   * module is instantiated. Each companion passes the same fail-closed
   * {@link #check} as the module class; defining is side-effect-free
   * because verified wide-{@code Con} companions carry no {@code <clinit>}.
   */
  public void loadCompanions(String modulePrefix) throws Rejected {
    for (String name : classes.keySet()) {
      if (name.equals(modulePrefix) || !name.startsWith(modulePrefix + "$")) {
        continue;
      }
      load(name, modulePrefix);
    }
  }

  /**
   * A module class must live under its unit/module prefix (RC-16 / L-rts-1).
   * Passing the class name as its own prefix previously admitted {@code ghcjvm/rts/*}.
   */
  private static void underPrefix(String internalName, String modulePrefix) throws Rejected {
    if (!internalName.equals(modulePrefix) && !internalName.startsWith(modulePrefix + "$")) {
      throw new Rejected(internalName + ": outside unit/module namespace " + modulePrefix);
    }
  }

  @Override
  protected Class<?> findClass(String name) throws ClassNotFoundException {
    // Never define a class on demand: every generated class is checked first.
    throw new ClassNotFoundException(name);
  }

  /**
   * The checks, separated so tests can run them on planted bytes.
   *
   * <p>Wave 22B: compile-time cross-module static workers plus RTS-owned
   * condy/indy. On-disk {@code .class} bytes stay 100% immutable (no
   * load-time rewrite, {@code -XX:AOTCache}-clean). The compiler may emit,
   * behind flags, (a) direct {@code invokestatic} to another module's static
   * worker ({@code b&lt;N&gt;$direct/$sdirect/$pure/$pureRec/$unboxed/$jvmDirect})
   * when the target is statically bound, (b) {@code CONSTANT_Dynamic} via
   * {@link LinkerCondyBootstrap} for settled immutables only, and (c) {@code
   * invokedynamic} via {@link CafBootstrap} for mutable CAFs. This check
   * allowlists exactly those shapes with integer/String-only static args.
   */
  public static void check(String internalName, String modulePrefix, byte[] bytes) throws Rejected {
    checkCalls++;
    // D-107: only the strict bytecode verifier is gated on allowUserFfi
    // (below). The structure parse, Code superclass rule, <clinit> ban,
    // and namespace allowlist run on every profile.
    ClassModel model;
    try {
      model = ClassFile.of().parse(bytes);
    } catch (IllegalArgumentException e) {
      throw new Rejected(internalName + ": does not parse: " + e.getMessage());
    }
    if (!model.thisClass().asInternalName().equals(internalName)) {
      throw new Rejected(internalName + ": class file names " + model.thisClass().asInternalName());
    }
    // Generated modules always extend Code (Codegen). Refuse any other
    // superclass before defineClass: java.lang.String is allowlisted for
    // references but is final, and absent own-namespace supers blow up as
    // LinkageError at defineClass (L20-2).
    // C7: super_class=0 parses but has no superclass; refuse as Rejected (exit 5),
    // never IllegalStateException.
    ClassEntry superEntry = model.superclass()
        .orElseThrow(() -> new Rejected(internalName + ": no superclass"));
    String superInternal = superEntry.asInternalName();
    if ("ghcjvm/rts/Con".equals(superInternal)) {
      // Iso-05 part 2 (ADR 0012 §1): module-private wide-Con companions take
      // the strict companion rule instead of the Code-module rule.
      checkWideConCompanion(internalName, modulePrefix, model);
      return;
    }
    if (!"ghcjvm/rts/Code".equals(superInternal)) {
      throw new Rejected(internalName + ": superclass must be ghcjvm/rts/Code, got " + superInternal);
    }
    // The verifier must know the class under check, which no class loader can
    // find yet; everything else it resolves from the runtime's own classes.
    if (!Boolean.getBoolean("ghcjvm.allowUserFfi")) {
      ClassDesc self = model.thisClass().asSymbol();
      ClassDesc superclass = superEntry.asSymbol();
      ClassHierarchyResolver resolver =
          ClassHierarchyResolver.of(List.of(), Map.of(self, superclass)).orElse(ClassHierarchyResolver.defaultResolver());
      List<VerifyError> errors = ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(resolver)).verify(model);
      if (!errors.isEmpty()) {
        throw new Rejected(internalName + ": fails verification: " + errors.get(0).getMessage());
      }
    }
    for (MethodModel m : model.methods()) {
      if (m.methodName().equalsString("<clinit>")) {
        throw new Rejected(internalName + ": has a <clinit>");
      }
    }
    // Wave 22B: collect statically-bound cross-module worker targets first,
    // so the ClassEntry allowlist below can exempt exactly those owners.
    // A direct worker is invokestatic to hs/... with a b<N>$worker name and
    // a Fiber-led descriptor; anything else stays refused by allowed().
    // O(CP) constant-pool scan only: no bytecode decode here (cold-start).
    java.util.Set<String> directWorkers = directWorkerOwners(internalName, modulePrefix, model);
    java.util.ArrayList<InvokeDynamicEntry> indys = new java.util.ArrayList<>();
    java.util.ArrayList<DynamicConstantPoolEntry> condys = new java.util.ArrayList<>();
    for (PoolEntry e : model.constantPool()) {
      if (e instanceof InvokeDynamicEntry indy) {
        descriptor(internalName, modulePrefix, indy.nameAndType().type().stringValue());
        indys.add(indy);
      } else if (e instanceof DynamicConstantPoolEntry dyn) {
        // Wave 22B: CONSTANT_Dynamic is allowlisted strictly for
        // LinkerCondyBootstrap settled immutables (validated below).
        condys.add(dyn);
      } else if (e instanceof MethodHandleEntry mh) {
        checkBootstrapHandle(internalName, mh);
      } else if (e instanceof ClassEntry ce) {
        String ref = ce.asInternalName();
        if (directWorkers == null || !directWorkers.contains(ref)) {
          allowed(internalName, modulePrefix, ref);
        }
      } else if (e instanceof FieldRefEntry fre) {
        String owner = fre.owner().asInternalName();
        if (directWorkers != null && directWorkers.contains(owner)) {
          throw new Rejected(internalName + ": field reference to direct-worker owner "
              + owner + " is refused");
        }
        if (isOptInHostOwner(owner, modulePrefix)) {
          hostDescriptor(internalName, fre.type().stringValue());
        }
      } else if (e instanceof InterfaceMethodRefEntry imre) {
        String owner = imre.owner().asInternalName();
        if (directWorkers != null && directWorkers.contains(owner)) {
          throw new Rejected(internalName + ": interface-method reference to direct-worker owner "
              + owner + " is refused");
        }
        if (isOptInHostOwner(owner, modulePrefix)) {
          hostDescriptor(internalName, imre.type().stringValue());
        }
      } else if (e instanceof MethodRefEntry mre) {
        String owner = mre.owner().asInternalName();
        if (directWorkers != null && directWorkers.contains(owner)) {
          String refName = mre.name().stringValue();
          String refDesc = mre.type().stringValue();
          if (!isDirectWorkerRef(owner, refName, refDesc)) {
            throw new Rejected(internalName + ": method reference to direct-worker owner "
                + owner + " must be a b<N>$direct/$sdirect/$pure/$pureRec/$unboxed/$jvmDirect worker, got "
                + owner + "." + refName + refDesc);
          }
        } else if (isOptInHostOwner(owner, modulePrefix)) {
          hostDescriptor(internalName, mre.type().stringValue());
        }
      } else if (e instanceof NameAndTypeEntry nt) {
        descriptor(internalName, modulePrefix, nt.type().stringValue());
      } else if (e instanceof MethodTypeEntry mt) {
        descriptor(internalName, modulePrefix, mt.descriptor().stringValue());
      }
    }
    // Zero-bytecode-decode fast path: without a cross-module hs/* worker
    // MethodRef, no bytecode is decoded at all (O(CP) scan only).
    if (directWorkers != null && !directWorkers.isEmpty()) {
      checkDirectWorkers(internalName, modulePrefix, model, directWorkers);
    }
    java.util.Optional<BootstrapMethodsAttribute> bsmAttr =
        model.findAttribute(Attributes.bootstrapMethods());
    if (!indys.isEmpty() || !condys.isEmpty()) {
      if (bsmAttr.isEmpty()) {
        throw new Rejected(internalName + ": invokedynamic/CONSTANT_Dynamic without BootstrapMethods");
      }
      java.util.List<BootstrapMethodEntry> bsms = bsmAttr.get().bootstrapMethods();
      for (InvokeDynamicEntry indy : indys) {
        int idx = indy.bootstrapMethodIndex();
        if (idx < 0 || idx >= bsms.size()) {
          throw new Rejected(internalName + ": invokedynamic names invalid bootstrap " + idx);
        }
      }
      for (DynamicConstantPoolEntry dyn : condys) {
        int idx = dyn.bootstrapMethodIndex();
        if (idx < 0 || idx >= bsms.size()) {
          throw new Rejected(internalName + ": CONSTANT_Dynamic names invalid bootstrap " + idx);
        }
      }
    }
    if (!condys.isEmpty()) {
      java.util.List<BootstrapMethodEntry> bsms = bsmAttr.get().bootstrapMethods();
      for (DynamicConstantPoolEntry dyn : condys) {
        checkDynamicEntry(internalName, bsms.get(dyn.bootstrapMethodIndex()), dyn);
      }
    }
    if (bsmAttr.isPresent()) {
      for (BootstrapMethodEntry bsm : bsmAttr.get().bootstrapMethods()) {
        checkBootstrapHandle(internalName, bsm.bootstrapMethod());
        String bsmOwner = bsm.bootstrapMethod().reference().owner().asInternalName();
        if ("ghcjvm/rts/FfiDowncallBootstrap".equals(bsmOwner)) {
          // W16-1: FFI downcall bootstraps take exactly one CONSTANT_String
          // (the FFI signature). MethodHandle, MethodType, Class, String (in
          // any other position), and Dynamic bootstrap arguments are refused:
          // no guest-supplied handle constant can reach a bootstrap.
          if (bsm.arguments().size() != 1
              || !(bsm.arguments().get(0) instanceof StringEntry)) {
            throw new Rejected(internalName
                + ": FFI bootstrap argument must be a single CONSTANT_String, got "
                + bsm.arguments().size() + " argument(s)");
          }
        } else if ("ghcjvm/rts/ImportBootstrap".equals(bsmOwner)) {
          // W17-1: import bootstraps take exactly three CONSTANT_String
          // coordinates (unit, module, symbol) plus one CONSTANT_Integer
          // arity, in order. MethodHandle, MethodType, Class, and Dynamic
          // bootstrap arguments are refused: no guest-supplied handle
          // constant can reach a bootstrap.
          var importArgs = bsm.arguments();
          if (importArgs.size() != 4
              || !(importArgs.get(0) instanceof StringEntry)
              || !(importArgs.get(1) instanceof StringEntry)
              || !(importArgs.get(2) instanceof StringEntry)
              || !(importArgs.get(3) instanceof IntegerEntry)) {
            throw new Rejected(internalName
                + ": import bootstrap arguments must be CONSTANT_String, CONSTANT_String,"
                + " CONSTANT_String, CONSTANT_Integer, got "
                + importArgKinds(importArgs));
          }
        } else if ("ghcjvm/rts/CafBootstrap".equals(bsmOwner)) {
          // Wave 22B: CAF bootstraps take exactly (unit, module, symbol) as
          // CONSTANT_String (or CONSTANT_Integer for future label args).
          // MethodHandle, MethodType, Class, and Dynamic static args are
          // refused: no guest-supplied handle or class constant can reach a
          // bootstrap.
          if (bsm.arguments().size() != 3) {
            throw new Rejected(internalName
                + ": CAF bootstrap takes exactly 3 static arguments, got "
                + bsm.arguments().size());
          }
          for (var arg : bsm.arguments()) {
            if (!(arg instanceof StringEntry) && !(arg instanceof IntegerEntry)) {
              throw new Rejected(internalName
                  + ": CAF bootstrap argument must be CONSTANT_String or CONSTANT_Integer, got "
                  + arg.getClass().getSimpleName());
            }
          }
        } else if ("ghcjvm/rts/LinkerCondyBootstrap".equals(bsmOwner)) {
          // Wave 22B: linker-condy bootstraps take exactly (unit, module,
          // symbol) as CONSTANT_String (or CONSTANT_Integer). Same
          // fail-closed static-arg rule as CAF.
          if (bsm.arguments().size() != 3) {
            throw new Rejected(internalName
                + ": linker-condy bootstrap takes exactly 3 static arguments, got "
                + bsm.arguments().size());
          }
          for (var arg : bsm.arguments()) {
            if (!(arg instanceof StringEntry) && !(arg instanceof IntegerEntry)) {
              throw new Rejected(internalName
                  + ": linker-condy bootstrap argument must be CONSTANT_String or CONSTANT_Integer, got "
                  + arg.getClass().getSimpleName());
            }
          }
        } else if ("ghcjvm/rts/CasLinkBootstrap".equals(bsmOwner)) {
          // Slice 2 (ADR 0031): CAS bootstraps take exactly one
          // CONSTANT_Integer (the linkage-table depSlot). MethodHandle,
          // MethodType, Class, String, and Dynamic bootstrap arguments are
          // refused: no guest-supplied handle constant can reach a bootstrap.
          if (bsm.arguments().size() != 1
              || !(bsm.arguments().get(0) instanceof IntegerEntry)) {
            throw new Rejected(internalName
                + ": CAS bootstrap argument must be a single CONSTANT_Integer, got "
                + importArgKinds(bsm.arguments()));
          }
        } else if ("ghcjvm/rts/SpeculativeEvalBootstrap".equals(bsmOwner)) {
          // Wave 32E: speculation bootstraps take exactly one
          // CONSTANT_Integer (the dense speculation slot id). MethodHandle,
          // MethodType, Class, String, and Dynamic bootstrap arguments are
          // refused: no guest-supplied handle constant can reach a bootstrap.
          if (bsm.arguments().size() != 1
              || !(bsm.arguments().get(0) instanceof IntegerEntry)) {
            throw new Rejected(internalName
                + ": speculation bootstrap argument must be a single CONSTANT_Integer, got "
                + importArgKinds(bsm.arguments()));
          }
        } else {
          for (var arg : bsm.arguments()) {
            if (!(arg instanceof IntegerEntry)) {
              throw new Rejected(internalName + ": bootstrap argument must be CONSTANT_Integer, got "
                  + arg.getClass().getSimpleName());
            }
          }
        }
      }
      // Wave 22B: a LinkerCondyBootstrap entry is condy-only and a
      // CafBootstrap entry is invokedynamic-only; cross-use refuses fail-closed.
      // Slice 2 (ADR 0031): CasLinkBootstrap condy*/indyDirect are likewise
      // type-locked per entry (condy-only vs indy-only by bootstrap name).
      for (InvokeDynamicEntry indy : indys) {
        int idx = indy.bootstrapMethodIndex();
        BootstrapMethodEntry bsm = bsmAttr.get().bootstrapMethods().get(idx);
        String bsmOwner = bsm.bootstrapMethod().reference().owner().asInternalName();
        if ("ghcjvm/rts/LinkerCondyBootstrap".equals(bsmOwner)) {
          throw new Rejected(internalName + ": LinkerCondyBootstrap is CONSTANT_Dynamic-only");
        }
        if ("ghcjvm/rts/CafBootstrap".equals(bsmOwner)
            && !"()Ljava/lang/Object;".equals(indy.nameAndType().type().stringValue())) {
          throw new Rejected(internalName + ": CafBootstrap call-site type must be ()Ljava/lang/Object;, got "
              + indy.nameAndType().type().stringValue());
        }
        if ("ghcjvm/rts/SpeculativeEvalBootstrap".equals(bsmOwner)
            && !"()Ljava/lang/Object;".equals(indy.nameAndType().type().stringValue())) {
          throw new Rejected(internalName + ": SpeculativeEvalBootstrap call-site type must be "
              + "()Ljava/lang/Object;, got "
              + indy.nameAndType().type().stringValue());
        }
        if ("ghcjvm/rts/CasLinkBootstrap".equals(bsmOwner)) {
          String bsmName = bsm.bootstrapMethod().reference().name().stringValue();
          if (!"indyDirect".equals(bsmName)) {
            throw new Rejected(internalName + ": CasLinkBootstrap " + bsmName
                + " is CONSTANT_Dynamic-only, not invokedynamic");
          }
          checkCasIndyEntry(internalName, bsm, indy);
        }
      }
    }
  }

  /**
   * Wave 22B: the only accepted {@code CONSTANT_Dynamic} entry resolves
   * through the RTS-owned {@code ghcjvm.rts.LinkerCondyBootstrap.bootstrap}
   * with the exact descriptor, exactly three integer/String static args
   * (unit, module, symbol), and a value type of {@code Object} (manifest
   * non-CAF statics), {@code Con} (nullary singletons), or {@code Info}
   * (descriptors). Mutable CAFs never resolve here (INV-RTS-003): they have
   * no entry and refuse fail-closed instead of caching a sticky failure.
   *
   * <p>Slice 2 (ADR 0031): a {@code CONSTANT_Dynamic} entry may instead
   * resolve through {@code ghcjvm.rts.CasLinkBootstrap} ({@code condyInfo} /
   * {@code condyClosure}, exact {@code (Lookup, String, Class, int) Object}
   * descriptor) with exactly one {@code CONSTANT_Integer} static argument (the
   * linkage-table depSlot) and the same {@code Object} / {@code Con} /
   * {@code Info} value-type gate. Anything else refuses fail-closed.
   */
  private static void checkDynamicEntry(
      String internalName, BootstrapMethodEntry bsm, DynamicConstantPoolEntry dyn)
      throws Rejected {
    checkBootstrapHandle(internalName, bsm.bootstrapMethod());
    String bsmOwner = bsm.bootstrapMethod().reference().owner().asInternalName();
    if ("ghcjvm/rts/CasLinkBootstrap".equals(bsmOwner)) {
      checkCasDynamicEntry(internalName, bsm, dyn);
      return;
    }
    if (!"ghcjvm/rts/LinkerCondyBootstrap".equals(bsmOwner)) {
      throw new Rejected(internalName + ": CONSTANT_Dynamic must resolve through "
          + "ghcjvm/rts/LinkerCondyBootstrap or ghcjvm/rts/CasLinkBootstrap, got " + bsmOwner);
    }
    if (bsm.arguments().size() != 3) {
      throw new Rejected(internalName + ": CONSTANT_Dynamic takes exactly 3 static arguments, got "
          + bsm.arguments().size());
    }
    for (var arg : bsm.arguments()) {
      if (!(arg instanceof StringEntry) && !(arg instanceof IntegerEntry)) {
        throw new Rejected(internalName + ": CONSTANT_Dynamic argument must be CONSTANT_String or "
            + "CONSTANT_Integer, got " + arg.getClass().getSimpleName());
      }
    }
    String type = dyn.nameAndType().type().stringValue();
    if (!"Ljava/lang/Object;".equals(type)
        && !"Lghcjvm/rts/Con;".equals(type)
        && !"Lghcjvm/rts/Info;".equals(type)) {
      throw new Rejected(
          internalName + ": CONSTANT_Dynamic type must be Object, Con, or Info, got " + type);
    }
  }

  /**
   * Slice 2 (ADR 0031): the accepted {@code CONSTANT_Dynamic} entry through
   * {@code ghcjvm.rts.CasLinkBootstrap} ({@code condyInfo} / {@code
   * condyClosure}, exact {@code (Lookup, String, Class, int) Object}
   * descriptor) carries exactly one {@code CONSTANT_Integer} static argument
   * (the linkage-table depSlot) and resolves to {@code Object}, {@code Con},
   * or {@code Info}. {@code indyDirect} is {@code invokedynamic}-only and
   * refuses here; guest {@code MethodHandle} / {@code MethodType} /
   * {@code Class} / {@code String} / nested {@code Dynamic} bootstrap
   * arguments refuse in the shared {@code BootstrapMethods} gate above.
   */
  private static void checkCasDynamicEntry(
      String internalName, BootstrapMethodEntry bsm, DynamicConstantPoolEntry dyn)
      throws Rejected {
    checkBootstrapHandle(internalName, bsm.bootstrapMethod());
    String name = bsm.bootstrapMethod().reference().name().stringValue();
    if (!"condyInfo".equals(name) && !"condyClosure".equals(name)) {
      throw new Rejected(internalName + ": CasLinkBootstrap " + name
          + " is invokedynamic-only, not CONSTANT_Dynamic");
    }
    if (bsm.arguments().size() != 1 || !(bsm.arguments().get(0) instanceof IntegerEntry)) {
      throw new Rejected(internalName + ": CAS CONSTANT_Dynamic takes exactly 1 "
          + "CONSTANT_Integer static argument, got " + importArgKinds(bsm.arguments()));
    }
    String type = dyn.nameAndType().type().stringValue();
    if (!"Ljava/lang/Object;".equals(type)
        && !"Lghcjvm/rts/Con;".equals(type)
        && !"Lghcjvm/rts/Info;".equals(type)) {
      throw new Rejected(
          internalName + ": CAS CONSTANT_Dynamic type must be Object, Con, or Info, got " + type);
    }
  }

  /**
   * Slice 2 (ADR 0031): the accepted {@code invokedynamic} entry through
   * {@code ghcjvm.rts.CasLinkBootstrap.indyDirect} (exact {@code (Lookup,
   * String, MethodType, int) CallSite} descriptor) carries exactly one {@code
   * CONSTANT_Integer} static argument and a {@code Fiber}-led lane call-site
   * descriptor returning {@code int}. The class-level {@link #check} loop
   * already validated the descriptor's classes; this gate pins the lane shape.
   */
  private static void checkCasIndyEntry(
      String internalName, BootstrapMethodEntry bsm, InvokeDynamicEntry indy)
      throws Rejected {
    checkBootstrapHandle(internalName, bsm.bootstrapMethod());
    if (bsm.arguments().size() != 1 || !(bsm.arguments().get(0) instanceof IntegerEntry)) {
      throw new Rejected(internalName + ": CAS invokedynamic takes exactly 1 "
          + "CONSTANT_Integer static argument, got " + importArgKinds(bsm.arguments()));
    }
    String site = indy.nameAndType().type().stringValue();
    if (!site.startsWith("(Lghcjvm/rts/Fiber;") || !site.endsWith(")I")) {
      throw new Rejected(internalName + ": CAS invokedynamic call-site type must be "
          + "(Fiber, long/Object lanes...) int, got " + site);
    }
  }

  /**
   * Wave 22B: owners of direct cross-module static worker calls, discovered
   * in O(CP) directly from the constant pool (no bytecode decode). A worker
   * call is {@code invokestatic} to an {@code hs/...} class with a
   * {@code b&lt;N&gt;$direct/$sdirect/$pure/$pureRec/$unboxed/$jvmDirect} method whose
   * descriptor leads with {@code Fiber}. Collected before the ClassEntry
   * allowlist so exactly those owners are exempt from the same-module rule.
   * Returns {@code null} when no candidate exists so callers keep the
   * zero-bytecode-decode fast path (lazily allocates only on a hit).
   */
  private static java.util.Set<String> directWorkerOwners(
      String internalName, String modulePrefix, ClassModel model) {
    java.util.Set<String> out = null;
    for (PoolEntry e : model.constantPool()) {
      if (!(e instanceof MethodRefEntry mr)) {
        continue;
      }
      String owner = mr.owner().asInternalName();
      if (!owner.startsWith("hs/")) {
        continue;
      }
      if (sameModule(internalName, modulePrefix, owner)) {
        continue;
      }
      String refName = mr.name().stringValue();
      String refDesc = mr.type().stringValue();
      if (!isDirectWorkerRef(owner, refName, refDesc)) {
        continue;
      }
      if (out == null) {
        out = new java.util.HashSet<>();
      }
      out.add(owner);
    }
    return out;
  }

  /**
   * Wave 22B: whether a referenced owner lives in the checked class's own
   * module: the class itself, its module prefix, or either side of a
   * module/companion {@code $} pair. Companions ({@code <module>$*}, loaded
   * and verified with their module) may reference their module and vice
   * versa; only genuinely cross-module references take the direct-worker
   * rules. The trailing {@code $} separator keeps unrelated {@code hs/*}
   * prefixes apart.
   */
  private static boolean sameModule(String internalName, String modulePrefix, String owner) {
    return owner.equals(internalName)
        || owner.equals(modulePrefix)
        || owner.startsWith(modulePrefix + "$")
        || internalName.startsWith(owner + "$")
        || owner.startsWith(internalName + "$");
  }

  /**
   * Wave 22B: single-pass bytecode gate over an already-discovered
   * non-empty {@code directWorkers} set. Streams {@code for (CodeElement el
   * : code)} directly (never {@code code.elementList()}). Verifies both:
   * (a) every cross-module {@code hs/*} {@code InvokeInstruction} is
   * {@code INVOKESTATIC} and satisfies {@link #isDirectWorkerRef}; (b) no
   * non-{@code INVOKESTATIC} instruction smuggles a reference to a
   * {@code directWorkers}-exempted owner ({@code NEW}/{@code ANEWARRAY}/
   * {@code CHECKCAST}/{@code INSTANCEOF}, {@code FieldInstruction},
   * {@code ldc ClassEntry}).
   */
  private static void checkDirectWorkers(
      String internalName, String modulePrefix, ClassModel model,
      java.util.Set<String> directWorkers)
      throws Rejected {
    String self = model.thisClass().asInternalName();
    for (MethodModel mm : model.methods()) {
      var codeOpt = mm.code();
      if (codeOpt.isEmpty()) {
        continue;
      }
      for (CodeElement el : codeOpt.get()) {
        if (el instanceof InvokeInstruction invoke) {
          String owner = invoke.owner().asInternalName();
          if (!owner.startsWith("hs/")) {
            continue;
          }
          if (sameModule(self, modulePrefix, owner)) {
            continue;
          }
          String name = invoke.name().stringValue();
          String desc = invoke.type().stringValue();
          if (invoke.opcode() != Opcode.INVOKESTATIC || !isDirectWorkerRef(owner, name, desc)) {
            throw new Rejected(internalName + ": cross-module invokestatic must target a "
                + "b<N>$direct/$sdirect/$pure/$pureRec/$unboxed/$jvmDirect worker with a Fiber-led descriptor, got "
                + owner + "." + name + desc);
          }
          continue;
        }
        if (el instanceof FieldInstruction fi) {
          String owner = fi.field().owner().asInternalName();
          if (directWorkers.contains(owner)) {
            throw new Rejected(internalName + ": field access to direct-worker owner "
                + owner + " is refused");
          }
          continue;
        }
        if (el instanceof TypeCheckInstruction tci) {
          if (directWorkers.contains(tci.type().asInternalName())) {
            throw new Rejected(internalName + ": type check against direct-worker owner "
                + tci.type().asInternalName() + " is refused");
          }
          continue;
        }
        if (el instanceof NewObjectInstruction noi) {
          if (directWorkers.contains(noi.className().asInternalName())) {
            throw new Rejected(internalName + ": allocation of direct-worker owner "
                + noi.className().asInternalName() + " is refused");
          }
          continue;
        }
        if (el instanceof NewReferenceArrayInstruction nrai) {
          if (directWorkers.contains(nrai.componentType().asInternalName())) {
            throw new Rejected(internalName + ": array of direct-worker owner "
                + nrai.componentType().asInternalName() + " is refused");
          }
          continue;
        }
        if (el instanceof NewMultiArrayInstruction nmai) {
          String t = nmai.arrayType().asInternalName();
          String n = t;
          while (n.startsWith("[")) {
            n = n.substring(1);
          }
          if (n.startsWith("L") && n.endsWith(";")) {
            n = n.substring(1, n.length() - 1);
          }
          if (directWorkers.contains(n)) {
            throw new Rejected(internalName + ": multi-array of direct-worker owner "
                + n + " is refused");
          }
          continue;
        }
        if (el instanceof ConstantInstruction.LoadConstantInstruction lci) {
          if (lci.constantEntry() instanceof ClassEntry ce
              && directWorkers.contains(ce.asInternalName())) {
            throw new Rejected(internalName + ": class constant of direct-worker owner "
                + ce.asInternalName() + " is refused");
          }
        }
      }
    }
  }

  /**
   * Wave 22B: zero-allocation, zero-regex worker-name check ({@code b<N>$worker}).
   *
   * <p>Admits the in-class static forwarder {@code b<N>$sdirect} alongside
   * {@code direct|pure|pureRec|unboxed|jvmDirect}: the forwarder lives
   * directly inside {@code <Mod>.class} (no companion class) and its body
   * tail-delegates via {@code invokevirtual thisClass.b<N>$direct}, which
   * stays same-module and allowlisted.
   */
  private static boolean isDirectWorkerName(String name) {
    if (name == null) {
      return false;
    }
    int n = name.length();
    // Shortest valid name is b0$pure (7 chars).
    if (n < 7) {
      return false;
    }
    if (name.charAt(0) != 'b') {
      return false;
    }
    int i = 1;
    char c = name.charAt(i);
    if (c < '0' || c > '9') {
      return false;
    }
    while (i < n) {
      c = name.charAt(i);
      if (c < '0' || c > '9') {
        break;
      }
      i++;
    }
    if (i >= n || name.charAt(i) != '$') {
      return false;
    }
    i++;
    int rem = n - i;
    if (rem == 6 && name.regionMatches(i, "direct", 0, 6)) {
      return true;
    }
    if (rem == 4 && name.regionMatches(i, "pure", 0, 4)) {
      return true;
    }
    if (rem == 7) {
      if (name.regionMatches(i, "pureRec", 0, 7)) {
        return true;
      }
      if (name.regionMatches(i, "unboxed", 0, 7)) {
        return true;
      }
      // Wave 22B: the in-class static forwarder. Same shape as $direct
      // (Fiber-led descriptor verified in isDirectWorkerRef); its body is
      // same-module (condy load, checkcast this, invokevirtual $direct),
      // so it needs no special smuggling rule beyond the worker itself.
      if (name.regionMatches(i, "sdirect", 0, 7)) {
        return true;
      }
    }
    return rem == 9 && name.regionMatches(i, "jvmDirect", 0, 9);
  }

  /** Wave 22B: whether an invokestatic reference is a statically-bound worker call. */
  private static boolean isDirectWorkerRef(String owner, String name, String desc) {
    if (owner == null || name == null || desc == null) {
      return false;
    }
    if (!owner.startsWith("hs/")) {
      return false;
    }
    if (!isDirectWorkerName(name)) {
      return false;
    }
    // All workers lead with Fiber; the rest is lane-shaped. Reject
    // non-worker descriptors fail-closed without parsing every lane.
    return desc.startsWith("(Lghcjvm/rts/Fiber;");
  }

  /** Render one import-bootstrap argument list for a refusal message. */
  private static String importArgKinds(java.util.List<? extends PoolEntry> args) {
    StringBuilder out = new StringBuilder("[");
    for (int i = 0; i < args.size(); i++) {
      if (i > 0) {
        out.append(", ");
      }
      out.append(args.get(i).getClass().getSimpleName());
    }
    return out.append("]").toString();
  }

  /**
   * Iso-05 part 2 (ADR 0012 §1): strict verification for module-private
   * wide-{@code Con} companions (superclass {@code ghcjvm/rts/Con}). Every
   * deviation is rejected fail-closed:
   *
   * <ol>
   *   <li>{@code ACC_FINAL} class, zero interfaces,
   *   <li>every declared field is a non-static, non-volatile, non-transient
   *       {@code ACC_FINAL} instance field of type {@code J} (named {@code
   *       w0..}) or {@code Lghcjvm/rts/Closure;}/{@code Ljava/lang/Object;}
   *       (named {@code r0..}),
   *   <li>zero {@code <clinit>}, and only the single {@code <init>} plus the
   *       four {@code Con} accessor overrides ({@code wordCount}, {@code
   *       refCount}, {@code word}, {@code ref}),
   *   <li>method bodies touch exclusively this-fields, the
   *       {@code Con.<init>(Info)} super call, the {@code
   *       IndexOutOfBoundsException.<init>} bounds-failure (the {@code Con}
   *       contract requires the throw), and constants — no allocations
   *       beyond the bounds failure, no casts, no arrays, no other calls,
   *       no monitors, no exception tables.
   * </ol>
   */
  private static void checkWideConCompanion(
      String internalName, String modulePrefix, ClassModel model) throws Rejected {
    // Same fail-closed verifier gate as Code modules: the class under check
    // is not loadable yet, so resolve it to its declared superclass.
    if (!Boolean.getBoolean("ghcjvm.allowUserFfi")) {
      ClassDesc self = model.thisClass().asSymbol();
      ClassDesc superclass = model.superclass().orElseThrow().asSymbol();
      ClassHierarchyResolver resolver =
          ClassHierarchyResolver.of(List.of(), Map.of(self, superclass))
              .orElse(ClassHierarchyResolver.defaultResolver());
      List<VerifyError> errors =
          ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(resolver)).verify(model);
      if (!errors.isEmpty()) {
        throw new Rejected(internalName + ": fails verification: " + errors.get(0).getMessage());
      }
    }
    int flags = model.flags().flagsMask();
    if ((flags & ClassFile.ACC_FINAL) == 0) {
      throw new Rejected(internalName + ": wide Con companion must be ACC_FINAL");
    }
    if (!model.interfaces().isEmpty()) {
      throw new Rejected(internalName + ": wide Con companion must implement zero interfaces");
    }
    // 2. Declared fields.
    java.util.List<String> fieldNames = new java.util.ArrayList<>();
    java.util.List<String> fieldTypes = new java.util.ArrayList<>();
    int words = 0;
    int refs = 0;
    for (var f : model.fields()) {
      int ff = f.flags().flagsMask();
      String fn = f.fieldName().stringValue();
      if ((ff & ClassFile.ACC_STATIC) != 0
          || (ff & ClassFile.ACC_FINAL) == 0
          || (ff & ClassFile.ACC_VOLATILE) != 0
          || (ff & ClassFile.ACC_TRANSIENT) != 0) {
        throw new Rejected(
            internalName + ": wide Con field " + fn + " must be non-static final");
      }
      String ft = f.fieldType().stringValue();
      boolean isWord = "J".equals(ft);
      boolean isRef =
          "Ljava/lang/Object;".equals(ft) || "Lghcjvm/rts/Closure;".equals(ft);
      if (!isWord && !isRef) {
        throw new Rejected(
            internalName + ": wide Con field " + fn + " has disallowed type " + ft);
      }
      if (isWord) {
        if (!fn.equals("w" + words)) {
          throw new Rejected(
              internalName + ": wide Con word fields must be w0.. in order, got " + fn);
        }
        words++;
      } else {
        if (!fn.equals("r" + refs)) {
          throw new Rejected(
              internalName + ": wide Con ref fields must be r0.. in order, got " + fn);
        }
        refs++;
      }
      fieldNames.add(fn);
      fieldTypes.add(ft);
    }
    StringBuilder initDesc = new StringBuilder("(Lghcjvm/rts/Info;");
    for (String ft : fieldTypes) {
      initDesc.append(ft);
    }
    initDesc.append(")V");
    String wantInit = initDesc.toString();
    // 3+4. Methods.
    boolean hasInit = false;
    boolean hasWordCount = false;
    boolean hasRefCount = false;
    boolean hasWord = false;
    boolean hasRef = false;
    for (var m : model.methods()) {
      String mn = m.methodName().stringValue();
      String md = m.methodType().stringValue();
      int mf = m.flags().flagsMask();
      if ((mf
              & (ClassFile.ACC_ABSTRACT
                  | ClassFile.ACC_NATIVE
                  | ClassFile.ACC_SYNCHRONIZED))
          != 0) {
        throw new Rejected(
            internalName + ": wide Con method " + mn + " must not be abstract/native/synchronized");
      }
      switch (mn) {
        case "<init>" -> {
          if (!md.equals(wantInit)) {
            throw new Rejected(
                internalName + ": wide Con <init> must be " + wantInit + ", got " + md);
          }
          checkWideConBody(internalName, m, fieldNames, true);
          hasInit = true;
        }
        case "wordCount" -> {
          if (!md.equals("()I")) {
            throw new Rejected(internalName + ": wordCount must be ()I, got " + md);
          }
          checkWideConBody(internalName, m, fieldNames, false);
          hasWordCount = true;
        }
        case "refCount" -> {
          if (!md.equals("()I")) {
            throw new Rejected(internalName + ": refCount must be ()I, got " + md);
          }
          checkWideConBody(internalName, m, fieldNames, false);
          hasRefCount = true;
        }
        case "word" -> {
          if (!md.equals("(I)J")) {
            throw new Rejected(internalName + ": word must be (I)J, got " + md);
          }
          checkWideConBody(internalName, m, fieldNames, false);
          hasWord = true;
        }
        case "ref" -> {
          if (!md.equals("(I)Ljava/lang/Object;")) {
            throw new Rejected(internalName + ": ref must be (I)Ljava/lang/Object;, got " + md);
          }
          checkWideConBody(internalName, m, fieldNames, false);
          hasRef = true;
        }
        case "<clinit>" ->
            throw new Rejected(internalName + ": wide Con companion has a <clinit>");
        default ->
            throw new Rejected(
                internalName + ": wide Con companion allows only <init> and Con accessors, got "
                    + mn);
      }
    }
    if (!hasInit || !hasWordCount || !hasRefCount || !hasWord || !hasRef) {
      throw new Rejected(internalName + ": wide Con companion misses <init> or an accessor");
    }
    // Constant-pool allowlist scan (same confinement as Code modules, plus
    // the IndexOutOfBoundsException bounds-failure admitted above). No
    // invokedynamic/MethodHandle/Dynamic entries may appear at all.
    for (var e : model.constantPool()) {
      if (e instanceof InvokeDynamicEntry) {
        throw new Rejected(internalName + ": CONSTANT_InvokeDynamic is refused");
      } else if (e instanceof DynamicConstantPoolEntry) {
        throw new Rejected(internalName + ": CONSTANT_Dynamic is refused");
      } else if (e instanceof MethodHandleEntry) {
        throw new Rejected(internalName + ": method handles are refused");
      } else if (e instanceof ClassEntry ce) {
        String n = ce.asInternalName();
        if (!"java/lang/IndexOutOfBoundsException".equals(n)) {
          allowed(internalName, modulePrefix, n);
        }
      } else if (e instanceof NameAndTypeEntry nt) {
        descriptor(internalName, modulePrefix, nt.type().stringValue());
      } else if (e instanceof MethodTypeEntry mt) {
        descriptor(internalName, modulePrefix, mt.asSymbol().descriptorString());
      }
    }
    if (model.findAttribute(Attributes.bootstrapMethods()).isPresent()) {
      throw new Rejected(internalName + ": BootstrapMethods is refused");
    }
  }

  /**
   * Body rule for one wide-{@code Con} companion method: only {@code
   * getfield}/{@code putfield} on this-class fields ({@code putfield} in
   * {@code <init>} only), the {@code Con.<init>(Info)} super call (in {@code
   * <init>} only), the {@code IndexOutOfBoundsException.<init>}
   * bounds-failure, and int/long/String constants. No allocations beyond the
   * bounds failure, no casts, no array creation, no monitors, no exception
   * tables, no other calls of any kind.
   */
  private static void checkWideConBody(
      String internalName,
      MethodModel method,
      java.util.List<String> fieldNames,
      boolean isInit)
      throws Rejected {
    String mn = method.methodName().stringValue();
    var code =
        method
            .findAttribute(Attributes.code())
            .orElseThrow(() -> new Rejected(internalName + ": " + mn + " has no code"));
    // Note: exception handlers need no separate rule. Every instruction the
    // handler guards or runs is vetted above, and the verifier (run at the
    // top of checkWideConCompanion) validates handler ranges; a handler can
    // neither reference new capabilities nor smuggle in unvetted code.
    for (var el : code.elementList()) {
      if (el instanceof FieldInstruction fi) {
        var op = fi.opcode();
        boolean isGet = op == Opcode.GETFIELD;
        boolean isPut = op == Opcode.PUTFIELD;
        if ((!isGet && !isPut) || (isPut && !isInit)) {
          throw new Rejected(internalName + ": " + mn + " has a disallowed field access");
        }
        if (!fi.field().owner().asInternalName().equals(internalName)) {
          throw new Rejected(internalName + ": " + mn + " touches a foreign field");
        }
        if (!fieldNames.contains(fi.field().name().stringValue())) {
          throw new Rejected(
              internalName + ": " + mn + " touches undeclared field "
                  + fi.field().name().stringValue());
        }
      } else if (el instanceof InvokeInstruction ii) {
        String owner = ii.method().owner().asInternalName();
        String name = ii.method().name().stringValue();
        boolean superInit =
            ii.opcode() == Opcode.INVOKESPECIAL
                && owner.equals("ghcjvm/rts/Con")
                && name.equals("<init>");
        boolean ioobeInit =
            ii.opcode() == Opcode.INVOKESPECIAL
                && owner.equals("java/lang/IndexOutOfBoundsException")
                && name.equals("<init>");
        if (superInit && isInit) {
          continue;
        }
        if (ioobeInit) {
          continue;
        }
        throw new Rejected(
            internalName + ": " + mn + " calls disallowed " + owner + "." + name);
      } else if (el instanceof NewObjectInstruction noi) {
        if (!noi.className().asInternalName().equals("java/lang/IndexOutOfBoundsException")) {
          throw new Rejected(
              internalName + ": " + mn + " allocates "
                  + noi.className().asInternalName());
        }
      } else if (el instanceof NewMultiArrayInstruction
          || el instanceof TypeCheckInstruction
          || el instanceof InvokeDynamicInstruction
          || el instanceof MonitorInstruction) {
        throw new Rejected(internalName + ": " + mn + " has a disallowed instruction");
      } else if (el instanceof ConstantInstruction ci) {
        Object k = ci.constantValue();
        if (!(k instanceof String)
            && !(k instanceof Integer)
            && !(k instanceof Long)
            && !(k instanceof Float)
            && !(k instanceof Double)) {
          throw new Rejected(internalName + ": " + mn + " loads a disallowed constant");
        }
      } else if (el instanceof Instruction ins) {
        switch (ins.opcode()) {
          case ANEWARRAY, NEWARRAY -> throw new Rejected(
              internalName + ": " + mn + " allocates an array");
          default -> {}
        }
      }
    }
  }

  /**
   * ADR 0012 §1a (W16-1 amendment), §1c (W17-1 amendment), and Wave 22B: the
   * only resolvable method handles are static bootstraps on
   * {@code ghcjvm/rts/ApplyBootstrap} (unknown application PIC),
   * {@code ghcjvm/rts/FfiDowncallBootstrap} (FFM downcalls),
   * {@code ghcjvm/rts/ImportBootstrap} (cross-module {@code $direct} calls),
   * {@code ghcjvm/rts/CafBootstrap} (mutable CAF loads),
   * {@code ghcjvm/rts/LinkerCondyBootstrap} (settled immutable condy), or
   * {@code ghcjvm/rts/CasLinkBootstrap} (CAS cross-SCC condy/indy, ADR 0031),
   * or {@code ghcjvm/rts/SpeculativeEvalBootstrap} (Wave 32E speculative
   * thunk elision indy), each with an allowlisted name and one of the
   * exact bootstrap descriptors. Anything else (LambdaMetafactory, JDK/RTS
   * methods, guest methods, virtual/interface/special kinds) is refused.
   */
  private static void checkBootstrapHandle(String owner, MethodHandleEntry mh) throws Rejected {
    if (mh.kind() != 6) {
      throw new Rejected(owner + ": method handle kind must be REF_invokeStatic (6), got "
          + mh.kind());
    }
    String handleOwner = mh.reference().owner().asInternalName();
    String name = mh.reference().name().stringValue();
    String desc = mh.reference().type().stringValue();
    if ("ghcjvm/rts/ApplyBootstrap".equals(handleOwner)) {
      if (!ApplyBootstrap.ALLOWED_BOOTSTRAPS.contains(name)) {
        throw new Rejected(owner + ": method handle names unknown bootstrap " + name);
      }
      if (!BOOTSTRAP_DESCS.contains(desc)) {
        throw new Rejected(owner + ": method handle has bad bootstrap descriptor " + desc);
      }
      return;
    }
    if ("ghcjvm/rts/FfiDowncallBootstrap".equals(handleOwner)) {
      if (!FfiDowncallBootstrap.ALLOWED_BOOTSTRAPS.contains(name)) {
        throw new Rejected(owner + ": method handle names unknown FFI bootstrap " + name);
      }
      if (!FFI_BOOTSTRAP_DESCS.contains(desc)) {
        throw new Rejected(owner + ": method handle has bad FFI bootstrap descriptor " + desc);
      }
      return;
    }
    if ("ghcjvm/rts/ImportBootstrap".equals(handleOwner)) {
      if (!ImportBootstrap.ALLOWED_BOOTSTRAPS.contains(name)) {
        throw new Rejected(owner + ": method handle names unknown import bootstrap " + name);
      }
      if (!IMPORT_BOOTSTRAP_DESCS.contains(desc)) {
        throw new Rejected(owner + ": method handle has bad import bootstrap descriptor " + desc);
      }
      return;
    }
    if ("ghcjvm/rts/CafBootstrap".equals(handleOwner)) {
      if (!CafBootstrap.ALLOWED_BOOTSTRAPS.contains(name)) {
        throw new Rejected(owner + ": method handle names unknown CAF bootstrap " + name);
      }
      if (!CAF_BOOTSTRAP_DESCS.contains(desc)) {
        throw new Rejected(owner + ": method handle has bad CAF bootstrap descriptor " + desc);
      }
      return;
    }
    if ("ghcjvm/rts/LinkerCondyBootstrap".equals(handleOwner)) {
      if (!LinkerCondyBootstrap.ALLOWED_BOOTSTRAPS.contains(name)) {
        throw new Rejected(owner + ": method handle names unknown linker-condy bootstrap " + name);
      }
      if (!CONDY_BOOTSTRAP_DESCS.contains(desc)) {
        throw new Rejected(owner + ": method handle has bad linker-condy bootstrap descriptor " + desc);
      }
      return;
    }
    if ("ghcjvm/rts/CasLinkBootstrap".equals(handleOwner)) {
      if (!CasLinkBootstrap.ALLOWED_BOOTSTRAPS.contains(name)) {
        throw new Rejected(owner + ": method handle names unknown CAS bootstrap " + name);
      }
      if (!CAS_BOOTSTRAP_DESCS.contains(desc)) {
        throw new Rejected(owner + ": method handle has bad CAS bootstrap descriptor " + desc);
      }
      return;
    }
    if ("ghcjvm/rts/SpeculativeEvalBootstrap".equals(handleOwner)) {
      if (!SpeculativeEvalBootstrap.ALLOWED_BOOTSTRAPS.contains(name)) {
        throw new Rejected(owner + ": method handle names unknown speculation bootstrap " + name);
      }
      if (!SPEC_BOOTSTRAP_DESCS.contains(desc)) {
        throw new Rejected(owner + ": method handle has bad speculation bootstrap descriptor "
            + desc);
      }
      return;
    }
    throw new Rejected(owner + ": method handle owner must be ghcjvm/rts/ApplyBootstrap, "
        + "ghcjvm/rts/FfiDowncallBootstrap, ghcjvm/rts/ImportBootstrap, ghcjvm/rts/CafBootstrap, "
        + "ghcjvm/rts/LinkerCondyBootstrap, ghcjvm/rts/CasLinkBootstrap, "
        + "or ghcjvm/rts/SpeculativeEvalBootstrap, got " + handleOwner);
  }

  /** The two exact bootstrap descriptors (zero or one int shape flag). */
  private static final Set<String> BOOTSTRAP_DESCS = Set.of(
      "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;)Ljava/lang/invoke/CallSite;",
      "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;I)Ljava/lang/invoke/CallSite;");

  /**
   * W16-1: the one exact FFI downcall bootstrap descriptor ({@code
   * (Lookup, String, MethodType, String) CallSite}): the trailing {@code
   * String} is the FFI signature, passed as a single {@code CONSTANT_String}
   * bootstrap argument (validated in {@link #check}).
   */
  private static final Set<String> FFI_BOOTSTRAP_DESCS = Set.of(
      "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;Ljava/lang/String;)Ljava/lang/invoke/CallSite;");

  /**
   * W17-1: the one exact import bootstrap descriptor ({@code (Lookup,
   * String, MethodType, String, String, String, int) CallSite}): the three
   * trailing strings are the callee coordinates {@code (unit, module,
   * symbol)} and the trailing int is the call-site arity, passed as three
   * {@code CONSTANT_String} entries plus one {@code CONSTANT_Integer} entry
   * (validated in {@link #check}). The single source of truth for the string
   * is {@link ImportBootstrap#BOOTSTRAP_DESC}.
   */
  private static final Set<String> IMPORT_BOOTSTRAP_DESCS = Set.of(ImportBootstrap.BOOTSTRAP_DESC);

  /**
   * Wave 22B: the exact CAF bootstrap descriptor ({@code (Lookup, String,
   * MethodType, String, String, String) CallSite}): the trailing triple is
   * the {@code (unit, module, symbol)} static args, each a {@code
   * CONSTANT_String} (or {@code CONSTANT_Integer}) bootstrap argument
   * (validated in {@link #check}).
   */
  private static final Set<String> CAF_BOOTSTRAP_DESCS = Set.of(
      CafBootstrap.BOOTSTRAP_DESC);

  /**
   * Wave 22B: the exact linker-condy bootstrap descriptor ({@code (Lookup,
   * String, Class, String, String, String) Object}): the trailing triple is
   * the {@code (unit, module, symbol)} static args (validated in {@link
   * #check} and {@link #checkDynamicEntry}).
   */
  private static final Set<String> CONDY_BOOTSTRAP_DESCS = Set.of(
      LinkerCondyBootstrap.BOOTSTRAP_DESC);

  /**
   * Slice 2 (ADR 0031): the two exact CAS bootstrap descriptors ({@code
   * (Lookup, String, Class, int) Object} for {@code condyInfo} / {@code
   * condyClosure}, {@code (Lookup, String, MethodType, int) CallSite} for
   * {@code indyDirect}). The single sources of truth are {@link
   * CasLinkBootstrap#CONDY_DESC} and {@link CasLinkBootstrap#INDY_DESC}.
   */
  private static final Set<String> CAS_BOOTSTRAP_DESCS = Set.of(
      CasLinkBootstrap.CONDY_DESC, CasLinkBootstrap.INDY_DESC);

  /**
   * Wave 32E: the one exact speculation bootstrap descriptor ({@code
   * (Lookup, String, MethodType, int) CallSite}): the trailing int is the
   * dense speculation slot, passed as one {@code CONSTANT_Integer} static
   * argument. The single source of truth is {@link
   * SpeculativeEvalBootstrap#BOOTSTRAP_DESC}.
   */
  private static final Set<String> SPEC_BOOTSTRAP_DESCS = Set.of(
      SpeculativeEvalBootstrap.BOOTSTRAP_DESC);

  private static void descriptor(String owner, String prefix, String desc) throws Rejected {
    // ADR 0012 §1a/§1c plus Wave 22B: the exact bootstrap descriptors name
    // only the bootstrap linkage types (Lookup/String/MethodType/int/Class/
    // Object/CallSite). They grant no capability on their own: resolution
    // still needs an allowlisted MethodHandleEntry/InvokeDynamicEntry/
    // BootstrapMethodEntry/DynamicConstantPoolEntry, each checked separately.
    // Exempting the exact strings keeps the emitted ApplyBootstrap,
    // FfiDowncallBootstrap, ImportBootstrap, CafBootstrap, and
    // LinkerCondyBootstrap linkage descriptors loader-clean without
    // allowlisting java/lang/invoke or java/lang/Class.
    if (BOOTSTRAP_DESCS.contains(desc) || FFI_BOOTSTRAP_DESCS.contains(desc)
        || IMPORT_BOOTSTRAP_DESCS.contains(desc) || CAF_BOOTSTRAP_DESCS.contains(desc)
        || CONDY_BOOTSTRAP_DESCS.contains(desc) || CAS_BOOTSTRAP_DESCS.contains(desc)
        || SPEC_BOOTSTRAP_DESCS.contains(desc)) {
      return;
    }
    try {
      if (desc.startsWith("(")) {
        MethodTypeDesc mt = MethodTypeDesc.ofDescriptor(desc);
        classDesc(owner, prefix, mt.returnType());
        for (ClassDesc p : mt.parameterList()) {
          classDesc(owner, prefix, p);
        }
      } else {
        classDesc(owner, prefix, ClassDesc.ofDescriptor(desc));
      }
    } catch (IllegalArgumentException e) {
      throw new Rejected(owner + ": malformed descriptor " + desc);
    }
  }

  private static void classDesc(String owner, String prefix, ClassDesc d) throws Rejected {
    while (d.isArray()) {
      d = d.componentType();
    }
    if (d.isClassOrInterface()) {
      String name = d.descriptorString();
      allowed(owner, prefix, name.substring(1, name.length() - 1));
    }
  }

  private static void allowed(String owner, String prefix, String name) throws Rejected {
    while (name.startsWith("[")) {
      name = name.substring(1);
    }
    if (name.length() == 1) {
      return; // primitive array component
    }
    if (name.startsWith("L") && name.endsWith(";")) {
      name = name.substring(1, name.length() - 1);
    }
    if (name.equals(prefix) || name.startsWith(prefix + "$") || RTS_ALLOWLIST.contains(name) || name.startsWith("ghcjvm/rts/Con$")
        || name.startsWith("ghcjvm/rts/UnboxedRet$") || JAVA_ALLOWLIST.contains(name)) {
      return;
    }
    // ADR 0032 §3: managed host-VM FFI is default-closed. The default
    // path above is unchanged and fail-closed; only with the explicit
    // opt-in -Dghcjvm.ffi.allowJavaFfi=true are authorized host
    // descriptors (optionally scoped by -Dghcjvm.ffi.javaAllowlist)
    // and the two RTS interop value types admitted. Runtime-private
    // closure types (Closure/Thunk/Pap/Con/Fiber/Info) are never
    // admitted through this path even when allowlisted (INV-HEAP-005):
    // a host descriptor mentioning them reaches allowed() via the
    // descriptor decomposition and is refused here.
    if (allowJavaFfi() && isAdmittedHost(name)) {
      return;
    }
    throw new Rejected(owner + ": references " + name + ", outside its module, the runtime allowlist and the java.lang allowlist");
  }

  /**
   * ADR 0032 §3 capability switch: managed host-VM FFI is
   * default-closed. Reads {@code -Dghcjvm.ffi.allowJavaFfi} on every
   * call (never cached) so tests and embeddings can toggle the gate
   * without reloading the runtime.
   */
  static boolean allowJavaFfi() {
    return Boolean.parseBoolean(System.getProperty("ghcjvm.ffi.allowJavaFfi", "false"));
  }

  /**
   * Optional allowlist scoping the opt-in above
   * ({@code -Dghcjvm.ffi.javaAllowlist=com.acme.*,org.example.Foo}):
   * comma-separated, dot or slash spelling, exact or {@code pkg.*}
   * prefix globs. Empty (absent) means every host namespace is
   * authorized once the opt-in flag is on.
   */
  static java.util.List<String> javaAllowlist() {
    String raw = System.getProperty("ghcjvm.ffi.javaAllowlist", "");
    java.util.List<String> out = new java.util.ArrayList<>();
    for (String part : raw.split(",")) {
      String entry = part.trim();
      if (!entry.isEmpty()) {
        out.add(entry);
      }
    }
    return out;
  }

  /** True when {@code owner} (slash spelling) is allowlisted. */
  static boolean javaAllowlistAdmits(String owner) {
    java.util.List<String> allow = javaAllowlist();
    if (allow.isEmpty()) {
      return true;
    }
    String dotted = owner.replace('/', '.');
    for (String entry : allow) {
      String want = entry.replace('/', '.');
      if (want.endsWith(".*")) {
        String prefix = want.substring(0, want.length() - 1);
        if (dotted.startsWith(prefix)) {
          return true;
        }
      } else if (dotted.equals(want)) {
        return true;
      }
    }
    return false;
  }

  /**
   * Admission for the opt-in path: every non-RTS host namespace
   * authorized by {@link #javaAllowlistAdmits}, plus exactly the two
   * RTS interop value types ({@code HostRef}, {@code HsHandle}).
   * {@code jdk/internal/*} stays refused, and every other
   * {@code ghcjvm/rts/*} type — in particular {@code Closure},
   * {@code Thunk}, {@code Pap}, {@code Con}, {@code Fiber}, and
   * {@code Info} — is refused unconditionally (INV-HEAP-005), even
   * when the allowlist would otherwise authorize it.
   */
  static boolean isAdmittedHost(String name) {
    if (name.startsWith("jdk/internal/")) {
      return false;
    }
    if (name.startsWith("ghcjvm/rts/")) {
      return name.equals("ghcjvm/rts/HostRef") || name.equals("ghcjvm/rts/HsHandle");
    }
    return javaAllowlistAdmits(name);
  }

  /**
   * ADR 0032 §3 + INV-HEAP-005: an owner admitted only through the
   * opt-in host path keeps its owner admission, but its member
   * signatures must not leak runtime-private closure state into host
   * code. Owners admitted by the default path (own module, runtime or
   * JDK vocabulary) keep their existing descriptor rules, and
   * RTS-namespace owners are classified by {@link #allowed} instead.
   */
  static boolean isOptInHostOwner(String owner, String prefix) {
    if (!allowJavaFfi() || !javaAllowlistAdmits(owner)) {
      return false;
    }
    if (owner.equals(prefix) || owner.startsWith(prefix + "$")) {
      return false;
    }
    if (owner.startsWith("ghcjvm/rts/")) {
      return false;
    }
    return !JAVA_ALLOWLIST.contains(owner);
  }

  /**
   * Host-context descriptor for a member of an opt-in host owner:
   * primitives, the two RTS interop value types, JDK vocabulary and
   * allowlist-scoped host namespaces pass. Any other RTS namespace
   * type ({@code Closure}/{@code Thunk}/{@code Pap}/{@code Con}/
   * {@code Fiber}/{@code Info}/...) is refused: raw Haskell closure
   * references cannot escape into arbitrary Java code (INV-HEAP-005).
   */
  static void hostDescriptor(String owner, String desc) throws Rejected {
    try {
      if (desc.startsWith("(")) {
        MethodTypeDesc mt = MethodTypeDesc.ofDescriptor(desc);
        hostClassDesc(owner, mt.returnType());
        for (ClassDesc p : mt.parameterList()) {
          hostClassDesc(owner, p);
        }
      } else {
        hostClassDesc(owner, ClassDesc.ofDescriptor(desc));
      }
    } catch (IllegalArgumentException e) {
      throw new Rejected(owner + ": malformed descriptor " + desc);
    }
  }

  static void hostClassDesc(String owner, ClassDesc d) throws Rejected {
    while (d.isArray()) {
      d = d.componentType();
    }
    if (d.isClassOrInterface()) {
      String name = d.descriptorString();
      hostAllowed(owner, name.substring(1, name.length() - 1));
    }
  }

  static void hostAllowed(String owner, String name) throws Rejected {
    while (name.startsWith("[")) {
      name = name.substring(1);
    }
    if (name.length() == 1) {
      return; // primitive array component
    }
    if (name.startsWith("L") && name.endsWith(";")) {
      name = name.substring(1, name.length() - 1);
    }
    if (name.equals("ghcjvm/rts/HostRef") || name.equals("ghcjvm/rts/HsHandle")
        || JAVA_ALLOWLIST.contains(name) || javaAllowlistAdmits(name)) {
      return;
    }
    if (name.startsWith("ghcjvm/rts/")) {
      throw new Rejected(owner + ": host member leaks runtime-private " + name
          + " (INV-HEAP-005)");
    }
    throw new Rejected(owner + ": references " + name
        + ", outside its module, the runtime allowlist and the java.lang allowlist");
  }
}
