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
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.attribute.BootstrapMethodsAttribute;
import java.lang.classfile.constantpool.ClassEntry;
import java.lang.classfile.constantpool.DynamicConstantPoolEntry;
import java.lang.classfile.constantpool.IntegerEntry;
import java.lang.classfile.constantpool.InvokeDynamicEntry;
import java.lang.classfile.constantpool.MethodHandleEntry;
import java.lang.classfile.constantpool.MethodTypeEntry;
import java.lang.classfile.constantpool.NameAndTypeEntry;
import java.lang.classfile.constantpool.PoolEntry;
import java.lang.classfile.constantpool.StringEntry;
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
      "ghcjvm/rts/Pap",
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
      "ghcjvm/rts/BigNatOps",
      "ghcjvm/rts/ByteStringPackOps");

  /** A generated class that failed a check. */
  public static final class Rejected extends Exception {
    @java.io.Serial private static final long serialVersionUID = 1L;

    public Rejected(String message) {
      super(message);
    }
  }

  private final Map<String, byte[]> classes;
  private final Set<String> verified = new java.util.HashSet<>();

  /** {@code classes} maps internal names ({@code hs/main/M}) to bytes. */
  public Loader(Map<String, byte[]> classes) {
    super(Loader.class.getClassLoader());
    this.classes = Map.copyOf(classes);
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
   * worker ({@code b&lt;N&gt;$direct/$pure/$pureRec/$unboxed/$jvmDirect})
   * when the target is statically bound, (b) {@code CONSTANT_Dynamic} via
   * {@link LinkerCondyBootstrap} for settled immutables only, and (c) {@code
   * invokedynamic} via {@link CafBootstrap} for mutable CAFs. This check
   * allowlists exactly those shapes with integer/String-only static args.
   */
  public static void check(String internalName, String modulePrefix, byte[] bytes) throws Rejected {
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
    java.util.Set<String> directWorkers = directWorkerOwners(model);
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
        if (!directWorkers.contains(ref)) {
          allowed(internalName, modulePrefix, ref);
        }
      } else if (e instanceof NameAndTypeEntry nt) {
        descriptor(internalName, modulePrefix, nt.type().stringValue());
      } else if (e instanceof MethodTypeEntry mt) {
        descriptor(internalName, modulePrefix, mt.descriptor().stringValue());
      }
    }
    // Every direct invokestatic to another hs/* class must be a worker call.
    checkDirectWorkers(internalName, model);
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
   */
  private static void checkDynamicEntry(
      String internalName, BootstrapMethodEntry bsm, DynamicConstantPoolEntry dyn)
      throws Rejected {
    checkBootstrapHandle(internalName, bsm.bootstrapMethod());
    String bsmOwner = bsm.bootstrapMethod().reference().owner().asInternalName();
    if (!"ghcjvm/rts/LinkerCondyBootstrap".equals(bsmOwner)) {
      throw new Rejected(internalName + ": CONSTANT_Dynamic must resolve through "
          + "ghcjvm/rts/LinkerCondyBootstrap, got " + bsmOwner);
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
   * Wave 22B: owners of direct cross-module static worker calls. A worker
   * call is {@code invokestatic} to an {@code hs/...} class with a
   * {@code b&lt;N&gt;$direct/$pure/$pureRec/$unboxed/$jvmDirect} method whose
   * descriptor leads with {@code Fiber}. Collected before the ClassEntry
   * allowlist so exactly those owners are exempt from the same-module rule.
   */
  private static java.util.Set<String> directWorkerOwners(ClassModel model) {
    java.util.Set<String> out = new java.util.HashSet<>();
    for (MethodModel mm : model.methods()) {
      var code = mm.code().orElse(null);
      if (code == null) {
        continue;
      }
      for (CodeElement el : code.elementList()) {
        if (el instanceof InvokeInstruction invoke
            && invoke.opcode() == Opcode.INVOKESTATIC) {
          String owner = invoke.owner().asInternalName();
          String name = invoke.name().stringValue();
          String desc = invoke.type().stringValue();
          if (isDirectWorkerRef(owner, name, desc)) {
            out.add(owner);
          }
        }
      }
    }
    return out;
  }

  /**
   * Wave 22B: every direct invokestatic to another {@code hs/...} class must
   * be a statically-bound worker call. Same-module invokestatic (constructors,
   * helpers) and RTS/JDK calls are untouched; only cross-module
   * {@code hs/...} owners are gated here.
   */
  private static void checkDirectWorkers(String internalName, ClassModel model) throws Rejected {
    String self = model.thisClass().asInternalName();
    for (MethodModel mm : model.methods()) {
      var code = mm.code().orElse(null);
      if (code == null) {
        continue;
      }
      for (CodeElement el : code.elementList()) {
        if (!(el instanceof InvokeInstruction invoke)) {
          continue;
        }
        if (invoke.opcode() != Opcode.INVOKESTATIC) {
          continue;
        }
        String owner = invoke.owner().asInternalName();
        if (!owner.startsWith("hs/")) {
          continue;
        }
        if (owner.equals(self)) {
          continue;
        }
        String name = invoke.name().stringValue();
        String desc = invoke.type().stringValue();
        if (!isDirectWorkerRef(owner, name, desc)) {
          throw new Rejected(internalName + ": cross-module invokestatic must target a "
              + "b<N>$direct/$pure/$pureRec/$unboxed/$jvmDirect worker with a Fiber-led descriptor, got "
              + owner + "." + name + desc);
        }
      }
    }
  }

  /** Wave 22B: whether an invokestatic reference is a statically-bound worker call. */
  private static boolean isDirectWorkerRef(String owner, String name, String desc) {
    if (owner == null || name == null || desc == null) {
      return false;
    }
    if (!owner.startsWith("hs/")) {
      return false;
    }
    if (!name.matches("b\\d+\\$(direct|pure|pureRec|unboxed|jvmDirect)")) {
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
   * ADR 0012 §1a (W16-1 amendment), §1c (W17-1 amendment), and Wave 22B: the
   * only resolvable method handles are static bootstraps on
   * {@code ghcjvm/rts/ApplyBootstrap} (unknown application PIC),
   * {@code ghcjvm/rts/FfiDowncallBootstrap} (FFM downcalls),
   * {@code ghcjvm/rts/ImportBootstrap} (cross-module {@code $direct} calls),
   * {@code ghcjvm/rts/CafBootstrap} (mutable CAF loads), or
   * {@code ghcjvm/rts/LinkerCondyBootstrap} (settled immutable condy),
   * each with an allowlisted name and one of the exact bootstrap
   * descriptors. Anything else (LambdaMetafactory, JDK/RTS methods, guest
   * methods, virtual/interface/special kinds) is refused.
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
    throw new Rejected(owner + ": method handle owner must be ghcjvm/rts/ApplyBootstrap, "
        + "ghcjvm/rts/FfiDowncallBootstrap, ghcjvm/rts/ImportBootstrap, ghcjvm/rts/CafBootstrap, or "
        + "ghcjvm/rts/LinkerCondyBootstrap, got " + handleOwner);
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
        || CONDY_BOOTSTRAP_DESCS.contains(desc)) {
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
        || JAVA_ALLOWLIST.contains(name)) {
      return;
    }
    throw new Rejected(owner + ": references " + name + ", outside its module, the runtime allowlist and the java.lang allowlist");
  }
}
