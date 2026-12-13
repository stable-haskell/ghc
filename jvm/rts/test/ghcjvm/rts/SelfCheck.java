// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;
import java.util.jar.JarEntry;
import java.util.jar.JarOutputStream;

/**
 * In-process checks of the runtime kernel, run from a plain main (ADR 0011).
 *
 * <p>Each check pairs a planted violation that must be detected with a control
 * that must pass, so a check that detects nothing cannot pass. Prints one line
 * per check and exits 1 if any fails. Driven by tests/e2e/test_runtime.py.
 */
public final class SelfCheck {
  private SelfCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** A Code whose only block returns DONE. */
  private static final class Done extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return Info.block(this, 0, Abi.FUNCTION, "done", 0, 0, 0, 0);
    }
  }

  public static void main(String[] args) throws Exception {
    liveExtent();
    stackLimit();
    loaderConfinement();
    loaderCheckedDefineSkipsRecheck();
    canonicalJson();
    shapes();
    linkOrder();
    linkHardening();
    linkerLabelStatics();
    linkXStatics();
    linkHolderIdentity();
    checkCafRegistryLinkStageIsolation();
    stableNameIndirectionCycles();
    linkRemediationR9();
    mainExitContract();
    thunkEnter();
    checkNoDuplicateEagerBlackholeMultiCap();
    syncFrames();
    stmEmptyReadSet();
    rtsRaisedValues();
    hsTryPutMvarUnitTag();
    uncaughtHaskellExit();
    if (H2aCStringCheck.run() != 0) {
      FAILURES.add("H2aCStringCheck");
    }
    if (ErrnoCaptureCheck.run() != 0) {
      FAILURES.add("ErrnoCaptureCheck");
    }
    if (MallocProvenanceCheck.run() != 0) {
      FAILURES.add("MallocProvenanceCheck");
    }
    if (EnvOpsCheck.run() != 0) {
      FAILURES.add("EnvOpsCheck");
    }
    if (RtsTier1PerfCheck.run() != 0) {
      FAILURES.add("RtsTier1PerfCheck");
    }
    if (RtsTier2AndDefectsCheck.run() != 0) {
      FAILURES.add("RtsTier2AndDefectsCheck");
    }
    if (HeapByteArrayPerfCheck.run() != 0) {
      FAILURES.add("HeapByteArrayPerfCheck");
    }
    if (RtsIfaceCheck.run() != 0) {
      FAILURES.add("RtsIfaceCheck");
    }
    if (Wave3RtsPerfCheck.run() != 0) {
      FAILURES.add("Wave3RtsPerfCheck");
    }
    try {
      FlatThunkPerfCheck.run();
    } catch (Throwable t) {
      FAILURES.add("FlatThunkPerfCheck: " + t.getMessage());
    }
    SpecializedConPerfCheck.main(new String[0]);
    // WT-1B: run the FFI MethodHandle check when present. Reflection (never
    // a direct call) keeps this file conflict-free for parallel workers;
    // standalone runs via `... ghcjvm.rts.FfiMethodHandlePerfCheck`.
    try {
      Object perfStatus =
          Class.forName("ghcjvm.rts.FfiMethodHandlePerfCheck").getMethod("run").invoke(null);
      if (!(perfStatus instanceof Integer ok) || ok.intValue() != 0) {
        FAILURES.add("FfiMethodHandlePerfCheck");
      }
    } catch (ClassNotFoundException absent) {
      // Standalone-only run; nothing to add.
    } catch (ReflectiveOperationException e) {
      FAILURES.add("FfiMethodHandlePerfCheck");
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static void liveExtent() {
    Done code = new Done();
    Info entry = code.info(0);

    Fiber planted = new Fiber(1, 16, true);
    planted.r[3] = "stale";
    planted.next = entry;
    int s1 = Dispatcher.run(planted);
    check("live extent: a stale reference register is detected",
        s1 == Abi.FAULT && planted.faultMessage() != null && planted.faultMessage().contains("live extent"),
        "status " + s1 + ", message " + planted.faultMessage());

    Fiber clean = new Fiber(1, 16, true);
    clean.next = entry;
    int s2 = Dispatcher.run(clean);
    check("live extent: a clean fiber runs", s2 == Abi.DONE, "status " + s2 + ", message " + clean.faultMessage());

    Fiber popped = new Fiber(1, 16, true);
    popped.reserve(0, 2);
    popped.pushR("value");
    popped.pushInfo(entry);
    popped.popR();
    popped.popR();
    check("live extent: popping clears the reference slots", popped.liveExtentViolation(entry) == null,
        popped.liveExtentViolation(entry));

    Fiber unpopped = new Fiber(1, 16, true);
    unpopped.reserve(0, 1);
    unpopped.pushR("value");
    // Move the stack pointer back without clearing, as a defective pop would.
    check("live extent: a planted stale stack slot is detected", violationAfterUnclearedPop(unpopped, entry),
        "not detected");
  }

  private static boolean violationAfterUnclearedPop(Fiber f, Info entry) {
    // Reserve and push, then take the value with takeR from a register copy
    // instead of popR: simulate by pushing then reading the raw slot.
    try {
      java.lang.reflect.Field rsp = Fiber.class.getDeclaredField("rsp");
      rsp.setAccessible(true);
      rsp.setInt(f, rsp.getInt(f) - 1);
      return f.liveExtentViolation(entry) != null;
    } catch (ReflectiveOperationException e) {
      return false;
    }
  }

  private static void stackLimit() {
    Fiber f = new Fiber(1, 4, false);
    check("stack limit: reserving past the limit fails", !f.reserve(0, 5) && f.faultMessage().startsWith("stack limit exceeded"),
        String.valueOf(f.faultMessage()));
    Fiber g = new Fiber(1, 4, false);
    check("stack limit: reserving up to the limit succeeds", g.reserve(4, 4), String.valueOf(g.faultMessage()));
  }

  private static byte[] planted(String name, boolean clinit, ClassDesc referenced) {
    ClassDesc self = ClassDesc.ofInternalName(name);
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    return ClassFile.of().build(self, clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", MethodTypeDesc.of(ConstantDescs.CD_void), ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.return_();
      });
      clb.withMethodBody("run", MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_int, ClassDesc.of("ghcjvm.rts.Fiber")),
          ClassFile.ACC_PUBLIC, cb -> {
            if (referenced != null) {
              cb.ldc(referenced);
              cb.pop();
            }
            cb.ldc(Abi.DONE);
            cb.ireturn();
          });
      clb.withMethodBody("info", MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Info"), ConstantDescs.CD_int), ClassFile.ACC_PUBLIC, cb -> {
        cb.aconst_null();
        cb.areturn();
      });
      if (clinit) {
        clb.withMethodBody("<clinit>", MethodTypeDesc.of(ConstantDescs.CD_void), ClassFile.ACC_STATIC, cb -> cb.return_());
      }
    });
  }

  private static String rejection(String name, byte[] bytes) {
    try {
      Loader.check(name, name, bytes);
      return null;
    } catch (Loader.Rejected e) {
      return e.getMessage();
    }
  }

  private static void loaderConfinement() {
    String name = "hs/main/Planted";
    String outside = rejection(name, planted(name, false, ClassDesc.of("java.io.File")));
    check("loader: a reference outside the allowlist is rejected", outside != null && outside.contains("java/io/File"),
        String.valueOf(outside));
    String clinit = rejection(name, planted(name, true, null));
    check("loader: a <clinit> is rejected", clinit != null && clinit.contains("<clinit>"), String.valueOf(clinit));
    String allowed = rejection(name, planted(name, false, ClassDesc.of("java.lang.Long")));
    check("loader: a class within the allowlist passes", allowed == null, String.valueOf(allowed));
    String launcher = rejection(name, planted(name, false, ClassDesc.of("ghcjvm.rts.Main")));
    check("loader: a runtime class outside the runtime allowlist is rejected",
        launcher != null && launcher.contains("ghcjvm/rts/Main"), String.valueOf(launcher));
    String fiber = rejection(name, planted(name, false, ClassDesc.of("ghcjvm.rts.Fiber")));
    check("loader: a runtime class within the runtime allowlist passes", fiber == null, String.valueOf(fiber));
    String thunk = rejection(name, planted(name, false, ClassDesc.of("ghcjvm.rts.Thunk")));
    check("loader: Thunk is on the runtime allowlist", thunk == null, String.valueOf(thunk));
    String pap = rejection(name, planted(name, false, ClassDesc.of("ghcjvm.rts.Pap")));
    check("loader: Pap is on the runtime allowlist", pap == null, String.valueOf(pap));
    String apply = rejection(name, planted(name, false, ClassDesc.of("ghcjvm.rts.Apply")));
    check("loader: Apply is on the runtime allowlist", apply == null, String.valueOf(apply));
    String applyFrame = rejection(name, planted(name, false, ClassDesc.of("ghcjvm.rts.ApplyFrame")));
    check("loader: ApplyFrame is on the runtime allowlist", applyFrame == null, String.valueOf(applyFrame));
    String keepAlive = rejection(name, planted(name, false, ClassDesc.of("ghcjvm.rts.KeepAlive")));
    check("loader: KeepAlive is on the runtime allowlist", keepAlive == null, String.valueOf(keepAlive));
    String safeIo = rejection(name, planted(name, false, ClassDesc.of("ghcjvm.rts.SafeIoOps")));
    check("loader: SafeIoOps is on the runtime allowlist", safeIo == null, String.valueOf(safeIo));
    String evStore = rejection(name, planted(name, false, ClassDesc.of("ghcjvm.rts.EventManagerStore")));
    check("loader: EventManagerStore is on the runtime allowlist", evStore == null, String.valueOf(evStore));
    String termOps = rejection(name, planted(name, false, ClassDesc.of("ghcjvm.rts.PosixTermOps")));
    check("loader: PosixTermOps is on the runtime allowlist", termOps == null, String.valueOf(termOps));
    String linker = rejection(name, planted(name, false, ClassDesc.of("ghcjvm.rts.Linker")));
    check("loader: Linker outside the runtime allowlist is rejected",
        linker != null && linker.contains("ghcjvm/rts/Linker"), String.valueOf(linker));
    String loader = rejection(name, planted(name, false, ClassDesc.of("ghcjvm.rts.Loader")));
    check("loader: Loader outside the runtime allowlist is rejected",
        loader != null && loader.contains("ghcjvm/rts/Loader"), String.valueOf(loader));
    String delay = rejection(name, planted(name, false, ClassDesc.of("ghcjvm.rts.Delay")));
    check("loader: Delay is on the runtime allowlist", delay == null, String.valueOf(delay));
    String timerService = rejection(name, planted(name, false, ClassDesc.of("ghcjvm.rts.TimerService")));
    check("loader: TimerService outside the runtime allowlist is rejected",
        timerService != null && timerService.contains("ghcjvm/rts/TimerService"), String.valueOf(timerService));
    boolean framesOk = true;
    StringBuilder bad = new StringBuilder();
    for (String cn : new String[] {
        "HsException", "HsArray", "CatchFrame", "MaskFrame", "UnderflowFrame", "ProfileFrame", "CaptureFrame", "StackCapture"
    }) {
      String rej = rejection(name, planted(name, false, ClassDesc.of("ghcjvm.rts." + cn)));
      if (rej != null) {
        framesOk = false;
        bad.append(cn).append('=').append(rej).append(';');
      }
    }
    check("loader: Goal 0007/0011 frames are on the runtime allowlist", framesOk, bad.toString());
    String mutVar = rejection(name, planted(name, false, ClassDesc.of("ghcjvm.rts.MutVar")));
    check("loader: MutVar is on the runtime allowlist", mutVar == null, String.valueOf(mutVar));
    boolean stmOk = true;
    StringBuilder stmBad = new StringBuilder();
    for (String cn : new String[] {
        "Stm", "TVar", "StmTxn", "AtomicallyFrame", "AtomicallyResume", "CatchRetryFrame", "ContinueResume"
    }) {
      String rej = rejection(name, planted(name, false, ClassDesc.of("ghcjvm.rts." + cn)));
      if (rej != null) {
        stmOk = false;
        stmBad.append(cn).append('=').append(rej).append(';');
      }
    }
    check("loader: W1.4 STM classes are on the runtime allowlist", stmOk, stmBad.toString());
    String fdWrite = rejection(name, planted(name, false, ClassDesc.of("ghcjvm.rts.FdWrite")));
    check("loader: FdWrite is on the runtime allowlist", fdWrite == null, String.valueOf(fdWrite));
    String localeOwner =
        rejection(name, planted(name, false, ClassDesc.of("ghcjvm.rts.LocaleIconvOwner")));
    check(
        "loader: LocaleIconvOwner is on the runtime allowlist",
        localeOwner == null,
        String.valueOf(localeOwner));
    String iconvOps = rejection(name, planted(name, false, ClassDesc.of("ghcjvm.rts.IconvOps")));
    check(
        "loader: IconvOps is on the runtime allowlist",
        iconvOps == null,
        String.valueOf(iconvOps));
    String deviceErrno = rejection(name, planted(name, false, ClassDesc.of("ghcjvm.rts.DeviceErrno")));
    check(
        "loader: DeviceErrno is on the runtime allowlist",
        deviceErrno == null,
        String.valueOf(deviceErrno));
    String strerrorOps = rejection(name, planted(name, false, ClassDesc.of("ghcjvm.rts.StrerrorOps")));
    check(
        "loader: StrerrorOps is on the runtime allowlist",
        strerrorOps == null,
        String.valueOf(strerrorOps));
    String raiseOps = rejection(name, planted(name, false, ClassDesc.of("ghcjvm.rts.RaiseOps")));
    check(
        "loader: RaiseOps is on the runtime allowlist",
        raiseOps == null,
        String.valueOf(raiseOps));
  }

  /**
   * Wave 39 cold-start: the Linker plan phase already runs the static check
   * on the exact bytes it later defines, so the define path skips the
   * redundant re-parse via {@link Loader#noteChecked}. Every defined class
   * still passed the check in this process (verified once, or noted after a
   * check), and never-checked bytes are still refused.
   */
  private static void loaderCheckedDefineSkipsRecheck() {
    String name = "hs/main/PlantedOnce";
    byte[] bytes = planted(name, false, ClassDesc.of("java.lang.Long"));
    Map<String, byte[]> files = new HashMap<>();
    files.put(name, bytes);
    // Baseline contract: verify-then-load runs the static check exactly once.
    Loader.resetCheckCallsForTests();
    Class<?> first = null;
    String firstRefusal = null;
    try {
      Loader once = new Loader(files);
      once.verify(name, name);
      first = once.load(name, name);
    } catch (Loader.Rejected e) {
      firstRefusal = e.getMessage();
    }
    check("loader: verify-then-load checks exactly once",
        firstRefusal == null && first != null && Loader.checkCallsForTests() == 1,
        "refusal=" + firstRefusal + " calls=" + Loader.checkCallsForTests());
    // The new path: a recorded prior check skips the re-parse; the class
    // still defines (HotSpot verification at defineClass is unchanged).
    Loader.resetCheckCallsForTests();
    Class<?> second = null;
    String secondRefusal = null;
    try {
      Loader noted = new Loader(files);
      noted.noteChecked(name, name);
      second = noted.load(name, name);
    } catch (Loader.Rejected e) {
      secondRefusal = e.getMessage();
    }
    check("loader: noteChecked-then-load defines without re-checking",
        secondRefusal == null && second != null && Loader.checkCallsForTests() == 0
            && second.getName().equals("hs.main.PlantedOnce"),
        "refusal=" + secondRefusal + " calls=" + Loader.checkCallsForTests());
    // The trust is explicit: bytes that were never checked and never noted
    // are still refused at load.
    String evilName = "hs/main/PlantedEvil";
    byte[] evil = planted(evilName, false, ClassDesc.of("java.io.File"));
    String evilRefusal = null;
    try {
      new Loader(Map.of(evilName, evil)).load(evilName, evilName);
    } catch (Loader.Rejected e) {
      evilRefusal = e.getMessage();
    }
    check("loader: unchecked untrusted bytes are still refused at load",
        evilRefusal != null && evilRefusal.contains("java/io/File"), String.valueOf(evilRefusal));
  }

  private static boolean refused(String text) {
    try {
      Json.parse(text.getBytes(StandardCharsets.UTF_8));
      return false;
    } catch (Json.Refused e) {
      return true;
    }
  }

  private static void canonicalJson() {
    check("json: canonical input parses", !refused("{\"a\":[1,true,\"x\\u001f\"],\"b\":{}}"), "refused");
    check("json: whitespace is refused", refused("{\"a\": 1}"), "accepted");
    check("json: unsorted keys are refused", refused("{\"b\":1,\"a\":2}"), "accepted");
    check("json: duplicate keys are refused", refused("{\"a\":1,\"a\":2}"), "accepted");
    check("json: a short escape is refused", refused("\"\\n\""), "accepted");
    check("json: an escaped printable character is refused", refused("\"\\u0041\""), "accepted");
    check("json: a leading zero is refused", refused("01"), "accepted");
    check("json: null is refused", refused("null"), "accepted");
    check("json: a trailing newline is refused", refused("1\n"), "accepted");
    check("json: rendering round-trips", Json.render(java.util.Map.of("b", 1, "a", "\u0001")).equals("{\"a\":\"\\u0001\",\"b\":1}"),
        Json.render(java.util.Map.of("b", 1, "a", "\u0001")));
  }

  private static void shapes() {
    Info info = Info.constructor("K", 1, new byte[0]);
    check("con: shapes follow the field counts",
        Con.make(info, new long[0], new Object[0]) instanceof Con.C0
            && Con.make(info, new long[] {1}, new Object[0]) instanceof Con.W1
            && Con.make(info, new long[] {1}, new Object[] {"r"}) instanceof Con.W1R1
            // W21-1 cliff shapes (were ConN before Wave 21).
            && Con.make(info, new long[] {1, 2, 3}, new Object[0]) instanceof Con.W3
            && Con.make(info, new long[] {1, 2, 3, 4}, new Object[0]) instanceof Con.W4
            && Con.make(info, new long[] {1}, new Object[] {"a", "b", "c"})
                instanceof Con.W1R3
            && Con.make(info, new long[] {1}, new Object[] {"a", "b", "c", "d"})
                instanceof Con.W1R4
            && Con.make(info, new long[] {1, 2, 3, 4, 5}, new Object[0])
                instanceof Con.ConN,
        "wrong shape");
  }
  /**
   * A generated class with the linker's constructor shape. {@code throwing}
   * makes the constructor fail after super(), so instantiation is observable.
   */
  private static byte[] module(String name, boolean throwing) {
    return module(name, throwing, ClassDesc.of("ghcjvm.rts.Code"));
  }

  /** {@code Info.blockWithFormal} descriptor, mirroring production codegen (Codegen.MT_INFO_BLOCK_WITH_FORMAL). */
  private static final MethodTypeDesc MT_STUB_INFO_BLOCK_WITH_FORMAL = MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Info"),
      ClassDesc.of("ghcjvm.rts.Code"), ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_String,
      ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int);

  /**
   * Like {@link #module(String, boolean)} but with a chosen superclass. Used to
   * plant final / absent superclasses that HotSpot would refuse at {@code defineClass}.
   */
  private static byte[] module(String name, boolean throwing, ClassDesc superclass) {
    ClassDesc self = ClassDesc.ofInternalName(name);
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void, info.arrayType(), ConstantDescs.CD_Object.arrayType(), info.arrayType());
    return ClassFile.of().build(self, clb -> {
      clb.withSuperclass(superclass);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(superclass, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        if (throwing) {
          cb.aconst_null();
          cb.athrow();
        } else {
          cb.return_();
        }
      });
      clb.withMethodBody("run", MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_int, ClassDesc.of("ghcjvm.rts.Fiber")),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.ldc(Abi.DONE);
            cb.ireturn();
          });
      clb.withMethodBody("info", MethodTypeDesc.of(info, ConstantDescs.CD_int), ClassFile.ACC_PUBLIC, cb -> {
        // VSF-3: a real FUNCTION Info like production codegen emits, so the
        // R-7 formal-arity cross-check exercises this stub. Every function
        // binding in the SelfCheck linker manifests has arity 1.
        cb.aload(0);
        cb.iload(1);
        cb.ldc(Abi.FUNCTION);
        cb.ldc(name);
        cb.iconst_0();
        cb.iconst_0();
        cb.iconst_1();
        cb.iconst_0();
        cb.iconst_0();
        cb.invokestatic(ClassDesc.of("ghcjvm.rts.Info"), "blockWithFormal", MT_STUB_INFO_BLOCK_WITH_FORMAL);
        cb.areturn();
      });
    });
  }

  private static Map<String, Object> id(String module, String bindingName) {
    return Map.of("entity", "binding", "module", module, "name", bindingName, "ns", "v", "unit", "main");
  }

  private static Map<String, Object> function(String module, String bindingName, int label, List<Object> refs) {
    return Map.of("id", id(module, bindingName), "refs", refs, "kind", "function", "label", label, "arity", 1,
        "arg_reps", List.of("int"), "result_reps", List.of("int"));
  }

  private static byte[] manifest(String module, List<Object> bindings, List<Object> imports) {
    return Json.render(Map.ofEntries(Map.entry("format", "ghc-jvm-link"), Map.entry("version", 3), Map.entry("rts_abi", Abi.RTS_ABI),
        Map.entry("unit", "main"), Map.entry("module", module), Map.entry("class", "hs/main/" + module), Map.entry("bindings", bindings),
        Map.entry("imports", imports), Map.entry("statics", List.of()), Map.entry("constructors", List.of()),
        Map.entry("static_defs", List.of()))).getBytes(StandardCharsets.UTF_8);
  }

  private static String linkOutcome(boolean mismatch) {
    Map<String, byte[]> jar = new java.util.HashMap<>();
    List<Object> imports = new ArrayList<>();
    imports.add(Map.of("id", id("B", "f"), "arity", 1, "arg_reps", List.of("int"), "result_reps", List.of("int")));
    if (mismatch) {
      imports.add(Map.of("id", id("B", "g"), "arity", 2, "arg_reps", List.of("int", "int"), "result_reps", List.of("int")));
    }
    List<Object> refs = mismatch ? List.of(id("B", "f"), id("B", "g")) : List.of(id("B", "f"));
    jar.put("hs/main/A.class", module("hs/main/A", false));
    jar.put("hs/main/A.link.json", manifest("A", List.of(function("A", "entry", 0, refs)), imports));
    jar.put("hs/main/B.class", module("hs/main/B", true));
    jar.put("hs/main/B.link.json", manifest("B", List.of(function("B", "f", 0, List.of()), function("B", "g", 1, List.of())), List.of()));
    try {
      new Linker(jar).link("A", "entry", 1, List.of("int"), List.of("int"));
      return "linked";
    } catch (Linker.Refused e) {
      return "refused: " + e.getMessage();
    } catch (Loader.Rejected e) {
      return "rejected: " + e.getMessage();
    } catch (Json.Refused e) {
      return "json: " + e.getMessage();
    }
  }

  private static void linkOrder() {
    String control = linkOutcome(false);
    check("linker: a dependency's constructor runs once linking succeeds (control)",
        control.startsWith("rejected: ") && control.contains("cannot be instantiated"), control);
    String mismatch = linkOutcome(true);
    check("linker: every link check finishes before any class is instantiated",
        mismatch.startsWith("refused: ") && mismatch.contains("B.g") && mismatch.contains("arity"), mismatch);
  }

  private static Map<String, Object> conId(String module, String name) {
    return Map.of("entity", "constructor", "module", module, "name", name, "ns", "d", "unit", "main");
  }

  private static String linkerCaught(Map<String, byte[]> jar, String module, String entry) {
    try {
      new Linker(jar).link(module, entry, 1, List.of("int"), List.of("int"));
      return "linked";
    } catch (Linker.Refused e) {
      return "refused: " + e.getMessage();
    } catch (Loader.Rejected e) {
      return "rejected: " + e.getMessage();
    } catch (Json.Refused e) {
      return "json: " + e.getMessage();
    } catch (StackOverflowError e) {
      return "soe";
    } catch (LinkageError e) {
      return "linkage: " + e;
    } catch (RuntimeException e) {
      return "rte: " + e;
    }
  }

  private static Map<String, byte[]> singleModuleJar(String classInternal, String manifestClass, List<Object> constructors,
      List<Object> statics, List<Object> staticDefs, List<Object> bindings) {
    return singleModuleJar(classInternal, manifestClass, constructors, statics, staticDefs, bindings,
        module(classInternal, false));
  }

  private static Map<String, byte[]> singleModuleJar(String classInternal, String manifestClass, List<Object> constructors,
      List<Object> statics, List<Object> staticDefs, List<Object> bindings, byte[] classBytes) {
    Map<String, byte[]> jar = new HashMap<>();
    jar.put(classInternal + ".class", classBytes);
    jar.put("hs/main/A.link.json", Json.render(Map.ofEntries(
        Map.entry("format", "ghc-jvm-link"), Map.entry("version", 3), Map.entry("rts_abi", Abi.RTS_ABI),
        Map.entry("unit", "main"), Map.entry("module", "A"), Map.entry("class", manifestClass),
        Map.entry("bindings", bindings), Map.entry("imports", List.of()), Map.entry("statics", statics),
        Map.entry("constructors", constructors), Map.entry("static_defs", staticDefs))).getBytes(StandardCharsets.UTF_8));
    return jar;
  }

  /**
   * ADR 0015 v5: static-constructor label literals materialize to their
   * token addresses by strict name; unknown labels and labels in value
   * fields are refused. Token identity per name is proven in
   * LibdwDisabledCheck; here the Linker routing itself is pinned (a
   * labelValue throw would surface, not link).
   */
  private static void linkerLabelStatics() {
    Map<String, Object> ptrCon =
        Map.of("id", conId("A", "FunPtr"), "tag", 1, "field_reps", List.of("addr"));
    Map<String, Object> ptrBind =
        Map.of("id", id("A", "fp"), "refs", List.of(), "kind", "static", "label", 0);
    Map<String, Object> ptrDef = Map.of("id", id("A", "fp"), "con", conId("A", "FunPtr"), "args",
        List.of(Map.of("label", "libdwPoolRelease")));
    Map<String, byte[]> ok = singleModuleJar("hs/main/A", "hs/main/A", List.of(ptrCon),
        List.of(Map.of("id", id("A", "fp"), "kind", "binding")), List.of(ptrDef),
        List.of(function("A", "entry", 0, List.of(id("A", "fp"))), ptrBind));
    String okOut = linkerCaught(ok, "A", "entry");
    check("linker: static label literal links (v5)", okOut.equals("linked"), okOut);

    Map<String, Object> badDef = Map.of("id", id("A", "fp"), "con", conId("A", "FunPtr"), "args",
        List.of(Map.of("label", "libdwBogus")));
    Map<String, byte[]> badName = singleModuleJar("hs/main/A", "hs/main/A", List.of(ptrCon),
        List.of(Map.of("id", id("A", "fp"), "kind", "binding")), List.of(badDef),
        List.of(function("A", "entry", 0, List.of(id("A", "fp"))), ptrBind));
    String badNameOut = linkerCaught(badName, "A", "entry");
    check("linker: static unknown label is refused (v5)",
        badNameOut.startsWith("refused: ") && badNameOut.contains("unknown label"), badNameOut);

    Map<String, Object> wordCon =
        Map.of("id", conId("A", "W"), "tag", 1, "field_reps", List.of("int"));
    Map<String, Object> wordDef = Map.of("id", id("A", "w"), "con", conId("A", "W"), "args",
        List.of(Map.of("label", "libdwPoolRelease")));
    Map<String, Object> wordBind =
        Map.of("id", id("A", "w"), "refs", List.of(), "kind", "static", "label", 0);
    Map<String, byte[]> badField = singleModuleJar("hs/main/A", "hs/main/A", List.of(wordCon),
        List.of(Map.of("id", id("A", "w"), "kind", "binding")), List.of(wordDef),
        List.of(function("A", "entry", 0, List.of(id("A", "w"))), wordBind));
    String badFieldOut = linkerCaught(badField, "A", "entry");
    check("linker: static label in a value field is refused (v5)",
        badFieldOut.startsWith("refused: ") && badFieldOut.contains("value field"), badFieldOut);
  }

  private static void linkHardening() {
    // RC-9: unknown representation is a typed refusal, not IllegalArgumentException.
    Map<String, Object> badCon = Map.of("id", conId("A", "K"), "tag", 1, "field_reps", List.of("NOT-A-REP"));
    Map<String, byte[]> badRep = singleModuleJar("hs/main/A", "hs/main/A", List.of(badCon), List.of(), List.of(),
        List.of(function("A", "entry", 0, List.of())));
    String badRepOut = linkerCaught(badRep, "A", "entry");
    check("linker: unknown representation is refused (RC-9)",
        badRepOut.startsWith("refused: ") && badRepOut.contains("representation NOT-A-REP"), badRepOut);

    // RC-9: bad static word literal.
    Map<String, Object> wordCon = Map.of("id", conId("A", "W"), "tag", 1, "field_reps", List.of("int"));
    Map<String, Object> wordBind = Map.of("id", id("A", "w"), "refs", List.of(), "kind", "static", "label", 0);
    Map<String, Object> wordDef = Map.of("id", id("A", "w"), "con", conId("A", "W"),
        "args", List.of(Map.of("word", "not-a-number")));
    Map<String, Object> entryRefsWord = function("A", "entry", 0, List.of(id("A", "w")));
    Map<String, byte[]> badWord = singleModuleJar("hs/main/A", "hs/main/A", List.of(wordCon),
        List.of(Map.of("id", id("A", "w"), "kind", "binding")), List.of(wordDef), List.of(entryRefsWord, wordBind));
    String badWordOut = linkerCaught(badWord, "A", "entry");
    check("linker: malformed static word is refused (RC-9)",
        badWordOut.startsWith("refused: ") && badWordOut.contains("word "), badWordOut);

    // RC-9: static_def names an unknown constructor.
    Map<String, Object> knownCon = Map.of("id", conId("A", "K"), "tag", 1, "field_reps", List.of());
    Map<String, Object> staticBind = Map.of("id", id("A", "s"), "refs", List.of(), "kind", "static", "label", 0);
    Map<String, Object> badDef = Map.of("id", id("A", "s"), "con", conId("A", "Missing"), "args", List.of());
    Map<String, byte[]> badStaticCon = singleModuleJar("hs/main/A", "hs/main/A", List.of(knownCon),
        List.of(Map.of("id", id("A", "s"), "kind", "binding")), List.of(badDef),
        List.of(function("A", "entry", 0, List.of(id("A", "s"))), staticBind));
    String badStaticOut = linkerCaught(badStaticCon, "A", "entry");
    check("linker: static_def with unknown constructor is refused (RC-9)",
        badStaticOut.startsWith("refused: ") && badStaticOut.contains("unknown constructor"), badStaticOut);

    // Control: well-formed single module still links.
    String ok = linkerCaught(
        singleModuleJar("hs/main/A", "hs/main/A", List.of(), List.of(), List.of(), List.of(function("A", "entry", 0, List.of()))),
        "A", "entry");
    check("linker: well-formed module links (RC-9 control)", ok.equals("linked"), ok);

    // RC-16: class outside hs/<unit>/<module> is refused.
    Map<String, byte[]> evil = singleModuleJar("ghcjvm/rts/PlantedMain", "ghcjvm/rts/PlantedMain", List.of(), List.of(), List.of(),
        List.of(function("A", "entry", 0, List.of())));
    String evilOut = linkerCaught(evil, "A", "entry");
    check("linker: module class outside unit/module namespace is refused (RC-16)",
        evilOut.startsWith("refused: ") && evilOut.contains("outside unit/module namespace"), evilOut);

    // L20-2: final allowlisted superclass (java/lang/String) must be a typed refusal,
    // not an escaping IncompatibleClassChangeError from defineClass.
    Map<String, byte[]> finalSuper = singleModuleJar("hs/main/A", "hs/main/A", List.of(), List.of(), List.of(),
        List.of(function("A", "entry", 0, List.of())),
        module("hs/main/A", false, ClassDesc.of("java.lang.String")));
    String finalSuperOut = linkerCaught(finalSuper, "A", "entry");
    check("linker: final java.lang.String superclass is rejected (L20-2)",
        finalSuperOut.startsWith("rejected: ") && finalSuperOut.contains("superclass"), finalSuperOut);

    // L20-2: absent own-namespace superclass must be a typed refusal, not
    // NoClassDefFoundError escaping from defineClass.
    Map<String, byte[]> absentSuper = singleModuleJar("hs/main/A", "hs/main/A", List.of(), List.of(), List.of(),
        List.of(function("A", "entry", 0, List.of())),
        module("hs/main/A", false, ClassDesc.ofInternalName("hs/main/A$Base")));
    String absentSuperOut = linkerCaught(absentSuper, "A", "entry");
    check("linker: absent own-namespace superclass is rejected (L20-2)",
        absentSuperOut.startsWith("rejected: ") && absentSuperOut.contains("superclass"), absentSuperOut);

    // RC-10: deep import chain must not StackOverflowError (review: 50_000).
    String deep = linkerCaught(importChain(50_000), "M0", "entry");
    check("linker: deep module import chain does not overflow (RC-10)", !deep.equals("soe") && !deep.startsWith("rte:"), deep);

    // RC-10 control: short chain links.
    String shortChain = linkerCaught(importChain(3), "M0", "entry");
    check("linker: three-module import chain links (RC-10 control)", shortChain.equals("linked"), shortChain);
    // SCC-D1: a consistent two-module cycle links; the same cycle with an
    // arity mismatch on the back edge still refuses.
    String cycle = linkerCaught(importCycle(), "A", "entry");
    check("linker: two-module import cycle links (SCC-D1)", cycle.equals("linked"), cycle);
    String mismatch = linkerCaught(importCycleMismatch(), "A", "entry");
    check("linker: two-module import cycle with an arity mismatch refuses (SCC-D1 replacement)",
        mismatch.startsWith("refused: ") && mismatch.contains("B imports A.entry") && mismatch.contains("arity 2")
            && mismatch.contains("arity 1"),
        mismatch);
  }

  private static Map<String, byte[]> importChain(int n) {
    Map<String, byte[]> jar = new HashMap<>();
    for (int i = 0; i < n; i++) {
      String m = "M" + i;
      List<Object> refs = new ArrayList<>();
      List<Object> imports = new ArrayList<>();
      if (i + 1 < n) {
        String next = "M" + (i + 1);
        refs.add(id(next, "f"));
        imports.add(Map.of("id", id(next, "f"), "arity", 1, "arg_reps", List.of("int"), "result_reps", List.of("int")));
      }
      String binding = i == 0 ? "entry" : "f";
      jar.put("hs/main/" + m + ".class", module("hs/main/" + m, false));
      jar.put("hs/main/" + m + ".link.json", manifest(m, List.of(function(m, binding, 0, refs)), imports));
    }
    return jar;
  }

  private static Map<String, byte[]> importCycle() {
    Map<String, byte[]> jar = new HashMap<>();
    List<Object> aImports = List.of(Map.of("id", id("B", "f"), "arity", 1, "arg_reps", List.of("int"), "result_reps", List.of("int")));
    List<Object> bImports = List.of(Map.of("id", id("A", "entry"), "arity", 1, "arg_reps", List.of("int"), "result_reps", List.of("int")));
    jar.put("hs/main/A.class", module("hs/main/A", false));
    jar.put("hs/main/A.link.json",
        manifest("A", List.of(function("A", "entry", 0, List.of(id("B", "f")))), aImports));
    jar.put("hs/main/B.class", module("hs/main/B", false));
    jar.put("hs/main/B.link.json",
        manifest("B", List.of(function("B", "f", 0, List.of(id("A", "entry")))), bImports));
    return jar;
  }

  private static byte[] xmanifest(String module, List<Object> bindings, List<Object> statics, List<Object> constructors,
      List<Object> staticDefs) {
    return Json.render(Map.ofEntries(Map.entry("format", "ghc-jvm-link"), Map.entry("version", 3), Map.entry("rts_abi", Abi.RTS_ABI),
        Map.entry("unit", "main"), Map.entry("module", module), Map.entry("class", "hs/main/" + module),
        Map.entry("bindings", bindings), Map.entry("imports", List.of()), Map.entry("statics", statics),
        Map.entry("constructors", constructors), Map.entry("static_defs", staticDefs))).getBytes(StandardCharsets.UTF_8);
  }

  private static void linkXStatics() {
    // XS-3: a `binding` arg naming an addr binding is refused in plan(),
    // before any class is instantiated: the throwing constructor never runs.
    Map<String, Object> kCon = Map.of("id", conId("A", "K"), "tag", 1, "field_reps", List.of("lifted"));
    Map<String, Object> bytesBind = Map.of("id", id("A", "bytes"), "refs", List.of(), "kind", "addr", "bytes", "00");
    Map<String, Object> sBind = Map.of("id", id("A", "s"), "refs", List.of(id("A", "bytes")), "kind", "static");
    Map<String, Object> flavorDef = Map.of("id", id("A", "s"), "con", conId("A", "K"),
        "args", List.of(Map.of("static", id("A", "bytes"), "kind", "binding")));
    Map<String, byte[]> flavorJar = singleModuleJar("hs/main/A", "hs/main/A", List.of(kCon),
        List.of(Map.of("id", id("A", "s"), "kind", "binding")), List.of(flavorDef),
        List.of(function("A", "entry", 0, List.of(id("A", "s"))), sBind, bytesBind), module("hs/main/A", true));
    String flavorOut = linkerCaught(flavorJar, "A", "entry");
    check("linker: static flavor mismatch is refused before instantiation (XS-3)",
        flavorOut.startsWith("refused: ") && flavorOut.contains("binds it as addr"), flavorOut);

    // XS-OD-2/SCC-D3: a cross-module constructor cycle is refused (both
    // constructors throwing: the refusal precedes instantiation).
    Map<String, Object> cycCon = Map.of("id", conId("A", "K"), "tag", 1, "field_reps", List.of("lifted"));
    Map<String, Object> aStat = Map.of("id", id("A", "s"), "refs", List.of(id("B", "t")), "kind", "static");
    Map<String, Object> bStat = Map.of("id", id("B", "t"), "refs", List.of(id("A", "s")), "kind", "static");
    Map<String, byte[]> cycJar = new HashMap<>();
    cycJar.put("hs/main/A.class", module("hs/main/A", true));
    cycJar.put("hs/main/A.link.json", xmanifest("A", List.of(function("A", "entry", 0, List.of(id("A", "s"))), aStat),
        List.of(Map.of("id", id("A", "s"), "kind", "binding")), List.of(cycCon),
        List.of(Map.of("id", id("A", "s"), "con", conId("A", "K"),
            "args", List.of(Map.of("static", id("B", "t"), "kind", "binding"))))));
    cycJar.put("hs/main/B.class", module("hs/main/B", true));
    cycJar.put("hs/main/B.link.json", xmanifest("B", List.of(bStat), List.of(), List.of(cycCon),
        List.of(Map.of("id", id("B", "t"), "con", conId("A", "K"),
            "args", List.of(Map.of("static", id("A", "s"), "kind", "binding"))))));
    String cycOut = linkerCaught(cycJar, "A", "entry");
    check("linker: cross-module static cycle is refused (XS-OD-2/SCC-D3)",
        cycOut.startsWith("refused: ") && cycOut.contains("cyclic top-level constructors: A.s"), cycOut);

    // XS-4: a static function field pulls its owner's instance even with no
    // import edge. VSF-4 repair: stubs now carry real FUNCTION Infos (VSF-3),
    // so the old null-Info residual is gone; instead B.f's manifest arity is
    // skewed to 2 while the stub Info reports formal arity 1. The R-7
    // cross-check skips uninstantiated owners, so its refusal proves B was
    // instantiated (a broken pull refuses "never instantiated" at fill, or
    // links).
    Map<String, Object> boxCon = Map.of("id", conId("B", "Box"), "tag", 1, "field_reps", List.of("lifted"));
    Map<String, Object> boxStat = Map.of("id", id("B", "box"), "refs", List.of(id("B", "f")), "kind", "static");
    Map<String, Object> bFunSkewed = new HashMap<>(function("B", "f", 0, List.of()));
    bFunSkewed.put("arity", 2);
    Map<String, byte[]> edgeJar = new HashMap<>();
    edgeJar.put("hs/main/A.class", module("hs/main/A", false));
    edgeJar.put("hs/main/A.link.json", xmanifest("A", List.of(function("A", "entry", 0, List.of(id("B", "box")))),
        List.of(Map.of("id", id("B", "box"), "kind", "binding")), List.of(), List.of()));
    edgeJar.put("hs/main/B.class", module("hs/main/B", false));
    edgeJar.put("hs/main/B.link.json", xmanifest("B", List.of(bFunSkewed, boxStat), List.of(),
        List.of(boxCon),
        List.of(Map.of("id", id("B", "box"), "con", conId("B", "Box"),
            "args", List.of(Map.of("static", id("B", "f"), "kind", "binding"))))));
    String edgeOut = linkerCaught(edgeJar, "A", "entry");
    check("linker: static function field instantiates its owner (XS-4)",
        edgeOut.startsWith("refused: ") && edgeOut.contains("B.f")
            && edgeOut.contains("formal arity 1 but manifest arity 2"),
        edgeOut);

    // XS-4 control: a word-only cross-module static links.
    Map<String, Object> wCon = Map.of("id", conId("B", "W"), "tag", 1, "field_reps", List.of("int"));
    Map<String, Object> wStat = Map.of("id", id("B", "w"), "refs", List.of(), "kind", "static");
    Map<String, byte[]> wordJar = new HashMap<>();
    wordJar.put("hs/main/A.class", module("hs/main/A", false));
    wordJar.put("hs/main/A.link.json", xmanifest("A", List.of(function("A", "entry", 0, List.of(id("B", "w")))),
        List.of(Map.of("id", id("B", "w"), "kind", "binding")), List.of(), List.of()));
    wordJar.put("hs/main/B.class", module("hs/main/B", false));
    wordJar.put("hs/main/B.link.json", xmanifest("B", List.of(wStat), List.of(), List.of(wCon),
        List.of(Map.of("id", id("B", "w"), "con", conId("B", "W"), "args", List.of(Map.of("word", "5"))))));
    String wordOut = linkerCaught(wordJar, "A", "entry");
    check("linker: word-only cross-module static links (XS-4 control)", wordOut.equals("linked"), wordOut);
  }

  private static void linkHolderIdentity() {
    // XS-OD-3: pointer identity sees through published link holders, and
    // only through them. makeStableName# is compiler-unimplemented, so the
    // stable-name half is pinned here, at the RTS entry point.
    Info kInfo = Info.constructor("K", 1, new byte[] {Abi.REP_INT});
    Con con = Con.make(kInfo, new long[] {1}, new Object[0]);
    Con other = Con.make(kInfo, new long[] {2}, new Object[0]);
    Thunk holder = Thunk.linkHolder();
    check("linker: an unpublished holder passes identity through (XS-OD-3)",
        Thunk.isLinkHolder(holder) && Thunk.derefLinkHolder(holder) == holder, "resolved early");
    holder.publish(con);
    check("linker: a published holder resolves to its constructor (XS-OD-3)",
        holder.stateAcquire() == Thunk.INDIRECTION && Thunk.derefLinkHolder(holder) == con, "unresolved");
    Thunk user = new Thunk(Info.block(new Done(), 0, Abi.THUNK, "t", 0, 0, 0, 0));
    check("linker: ordinary thunks and constructors pass identity through (XS-OD-3)",
        !Thunk.isLinkHolder(user) && Thunk.derefLinkHolder(user) == user && Thunk.derefLinkHolder(con) == con
            && Thunk.derefLinkHolder("s") == (Object) "s",
        "over-resolved");
    StableTable names = new StableTable();
    check("linker: stable names see through holders (XS-OD-3)",
        names.mkName(holder).equals(names.mkName(con)) && !names.mkName(holder).equals(names.mkName(other))
            && !names.mkName(user).equals(names.mkName(con)),
        "split identity");
  }

  /**
   * D-009: {@code StableTable.mkName} must terminate on INDIRECTION cycles.
   * A 1-thunk self-cycle and a 2-thunk mutual cycle previously spun the
   * calling capability forever (no safe point inside the chase loop); the
   * bounded chase names the cycle entry point deterministically instead.
   * The acyclic control pins that a settled indirection still chases to
   * the indirectee (native {@code removeIndirections} behavior).
   */
  private static void stableNameIndirectionCycles() {
    Info info = Info.block(new Done(), 0, Abi.THUNK, "sname-cycle", 0, 0, 0, 0);
    Thunk self = new Thunk(info);
    self.publish(self);
    StableTable.StableName selfA = StableTable.RUNTIME.mkName(self);
    StableTable.StableName selfB = StableTable.RUNTIME.mkName(self);
    check("stable names: a 1-thunk self-indirection cycle terminates with a consistent name",
        selfA != null && selfA.equals(selfB) && selfA == selfB,
        "no stable name for self cycle");
    Thunk left = new Thunk(info);
    Thunk right = new Thunk(info);
    left.publish(right);
    right.publish(left);
    StableTable.StableName pairA = StableTable.RUNTIME.mkName(left);
    StableTable.StableName pairB = StableTable.RUNTIME.mkName(left);
    check("stable names: a 2-thunk mutual-indirection cycle terminates with a consistent name",
        pairA != null && pairA.equals(pairB) && pairA == pairB,
        "no stable name for mutual cycle");
    Thunk chain = new Thunk(info);
    Object value = new Object();
    chain.publish(value);
    check("stable names: an acyclic indirection still chases to the indirectee (control)",
        StableTable.RUNTIME.mkName(chain).equals(StableTable.RUNTIME.mkName(value)),
        "acyclic chase changed");
  }

  /** The importCycle shape with an arity mismatch on the B-to-A back edge. */
  private static Map<String, byte[]> importCycleMismatch() {
    Map<String, byte[]> jar = new HashMap<>();
    List<Object> aImports = List.of(Map.of("id", id("B", "f"), "arity", 1, "arg_reps", List.of("int"), "result_reps", List.of("int")));
    List<Object> bImports = List.of(
        Map.of("id", id("A", "entry"), "arity", 2, "arg_reps", List.of("int", "int"), "result_reps", List.of("int")));
    jar.put("hs/main/A.class", module("hs/main/A", false));
    jar.put("hs/main/A.link.json",
        manifest("A", List.of(function("A", "entry", 0, List.of(id("B", "f")))), aImports));
    jar.put("hs/main/B.class", module("hs/main/B", false));
    jar.put("hs/main/B.link.json",
        manifest("B", List.of(function("B", "f", 0, List.of(id("A", "entry")))), bImports));
    return jar;
  }

  private static Path writeTempJar(Map<String, byte[]> files) throws Exception {
    Path dir = Files.createTempDirectory("ghc-jvm-linkcheck-");
    Path jar = dir.resolve("prog.jar");
    try (JarOutputStream out = new JarOutputStream(Files.newOutputStream(jar))) {
      for (Map.Entry<String, byte[]> e : files.entrySet()) {
        out.putNextEntry(new JarEntry(e.getKey()));
        out.write(e.getValue());
        out.closeEntry();
      }
    }
    return jar;
  }

  private static void mainExitContract() throws Exception {
    Path good = writeTempJar(
        singleModuleJar("hs/main/A", "hs/main/A", List.of(), List.of(), List.of(), List.of(function("A", "entry", 0, List.of()))));
    int ok = Main.run(new String[] {"--link-only", good.toString(), "A.entry", "0"});
    check("main: well-formed jar --link-only exits 0", ok == Abi.EXIT_OK, "exit " + ok);

    Map<String, Object> badCon = Map.of("id", conId("A", "K"), "tag", 1, "field_reps", List.of("NOT-A-REP"));
    Path badRep = writeTempJar(singleModuleJar("hs/main/A", "hs/main/A", List.of(badCon), List.of(), List.of(),
        List.of(function("A", "entry", 0, List.of()))));
    int repExit = Main.run(new String[] {"--link-only", badRep.toString(), "A.entry", "0"});
    check("main: unknown representation exits 3 not 1 (RC-9 exit contract)",
        repExit == Abi.EXIT_LINK, "exit " + repExit);

    Path evil = writeTempJar(singleModuleJar("ghcjvm/rts/PlantedMain", "ghcjvm/rts/PlantedMain", List.of(), List.of(), List.of(),
        List.of(function("A", "entry", 0, List.of()))));
    int nsExit = Main.run(new String[] {"--link-only", evil.toString(), "A.entry", "0"});
    check("main: unnamespaced module class exits 3 (RC-16 exit contract)",
        nsExit == Abi.EXIT_LINK, "exit " + nsExit);

    Path finalSuper = writeTempJar(singleModuleJar("hs/main/A", "hs/main/A", List.of(), List.of(), List.of(),
        List.of(function("A", "entry", 0, List.of())),
        module("hs/main/A", false, ClassDesc.of("java.lang.String"))));
    int finalExit = Main.run(new String[] {"--link-only", finalSuper.toString(), "A.entry", "0"});
    check("main: final String superclass exits 5 not 1 (L20-2 exit contract)",
        finalExit == Abi.EXIT_LOAD, "exit " + finalExit);

    Path absentSuper = writeTempJar(singleModuleJar("hs/main/A", "hs/main/A", List.of(), List.of(), List.of(),
        List.of(function("A", "entry", 0, List.of())),
        module("hs/main/A", false, ClassDesc.ofInternalName("hs/main/A$Base"))));
    int absentExit = Main.run(new String[] {"--link-only", absentSuper.toString(), "A.entry", "0"});
    check("main: absent superclass exits 5 not 1 (L20-2 exit contract)",
        absentExit == Abi.EXIT_LOAD, "exit " + absentExit);

    int usage = Main.run(new String[] {"--bogus"});
    check("main: bad usage exits 2", usage == Abi.EXIT_USAGE, "exit " + usage);

    int missing = Main.run(new String[] {"--link-only", good.resolveSibling("missing.jar").toString(), "A.entry", "0"});
    check("main: missing jar exits 5", missing == Abi.EXIT_LOAD, "exit " + missing);
  }

  /** Zero the super_class u2 (audit C7 reproducer). */
  private static byte[] zeroSuper(byte[] b) {
    int n = ((b[8] & 0xff) << 8) | (b[9] & 0xff);
    int p = 10;
    for (int i = 1; i < n; i++) {
      int tag = b[p] & 0xff;
      switch (tag) {
        case 1 -> p += 3 + (((b[p + 1] & 0xff) << 8) | (b[p + 2] & 0xff));
        case 3, 4, 9, 10, 11, 12, 17, 18 -> p += 5;
        case 5, 6 -> {
          p += 9;
          i++;
        }
        case 7, 8, 16, 19, 20 -> p += 3;
        case 15 -> p += 4;
        default -> throw new IllegalStateException("tag " + tag);
      }
    }
    byte[] c = b.clone();
    c[p + 4] = 0;
    c[p + 5] = 0;
    return c;
  }

  private static byte[] fullManifest(String module, List<Object> cons, List<Object> statics, List<Object> defs,
      List<Object> bindings, List<Object> imports) {
    return Json.render(Map.ofEntries(
        Map.entry("format", "ghc-jvm-link"), Map.entry("version", 3), Map.entry("rts_abi", Abi.RTS_ABI),
        Map.entry("unit", "main"), Map.entry("module", module), Map.entry("class", "hs/main/" + module),
        Map.entry("bindings", bindings), Map.entry("imports", imports), Map.entry("statics", statics),
        Map.entry("constructors", cons), Map.entry("static_defs", defs))).getBytes(StandardCharsets.UTF_8);
  }

  /** Single-module static constructor jar (audit C1 Repro.staticJar). */
  private static Map<String, byte[]> staticJar(List<Object> reps, List<Object> args) {
    Map<String, byte[]> jar = new HashMap<>();
    jar.put("hs/main/A.class", module("hs/main/A", false));
    jar.put("hs/main/A.link.json", fullManifest("A",
        List.of(Map.of("id", conId("A", "K"), "tag", 1, "field_reps", reps)),
        List.of(Map.of("id", id("A", "s"), "kind", "binding")),
        List.of(Map.of("id", id("A", "s"), "con", conId("A", "K"), "args", args)),
        List.of(function("A", "entry", 0, List.of(id("A", "s"))),
            Map.of("id", id("A", "s"), "refs", List.of(), "kind", "static", "label", 0)),
        List.of()));
    return jar;
  }

  /**
   * R-9: C1/C7/C8/FE-08/N1–N3 linker hardening (AUDIT-2026-09-23-VERIFY-LINKER Repro cases).
   * Typed {@link Linker.Refused} → exit 3; {@link Loader.Rejected} → exit 5.
   */
  private static void linkRemediationR9() throws Exception {
    String control = linkerCaught(staticJar(List.of("int"), List.of(Map.of("word", "7"))), "A", "entry");
    check("R-9 C1-control: word into int links", control.equals("linked"), control);

    String c1a = linkerCaught(staticJar(List.of("lifted"), List.of(Map.of("word", "7"))), "A", "entry");
    check("R-9 C1a: word into lifted is refused",
        c1a.startsWith("refused: ") && c1a.contains("word in a reference field"), c1a);

    String c1b = linkerCaught(staticJar(List.of("int", "int"), List.of(Map.of("word", "1"))), "A", "entry");
    check("R-9 C1b: undersized args refused",
        c1b.startsWith("refused: ") && c1b.contains("args for"), c1b);

    String c1c = linkerCaught(staticJar(List.of("int"), List.of(Map.of("word", "1"), Map.of("word", "2"))), "A", "entry");
    check("R-9 C1c: oversized args refused (not unchecked)",
        c1c.startsWith("refused: ") && c1c.contains("args for") && !c1c.startsWith("rte:"), c1c);

    String c1d = linkerCaught(
        staticJar(List.of("int", "lifted", "int"), List.of(Map.of("word", "1"), Map.of("word", "2"), Map.of("word", "3"))),
        "A", "entry");
    check("R-9 C1d: ConN word-into-ref shift refused",
        c1d.startsWith("refused: ") && c1d.contains("word in a reference field"), c1d);

    String c1e = linkerCaught(staticJar(List.of("word8"), List.of(Map.of("word", "300"))), "A", "entry");
    check("R-9 N2/C1e: word8 out of range refused",
        c1e.startsWith("refused: ") && c1e.contains("out of range"), c1e);

    Map<String, byte[]> c7 = staticJar(List.of(), List.of());
    c7.put("hs/main/A.class", zeroSuper(module("hs/main/A", false)));
    String c7Out = linkerCaught(c7, "A", "entry");
    check("R-9 C7: super_class 0 is Rejected (not IllegalStateException)",
        c7Out.startsWith("rejected: ") && c7Out.contains("no superclass") && !c7Out.startsWith("rte:"), c7Out);
    Path c7Jar = writeTempJar(c7);
    int c7Exit = Main.run(new String[] {"--link-only", c7Jar.toString(), "A.entry", "0"});
    check("R-9 C7: Main exit 5 (EXIT_LOAD)", c7Exit == Abi.EXIT_LOAD, "exit " + c7Exit);

    Map<String, byte[]> c8 = new HashMap<>();
    c8.put("hs/main/A.class", module("hs/main/A", false));
    c8.put("hs/main/B.class", module("hs/main/B", false));
    c8.put("hs/main/A.link.json", fullManifest("A", List.of(), List.of(), List.of(),
        List.of(function("A", "entry", 0, List.of(id("B", "f")))),
        List.of(Map.of("id", id("B", "f"), "arity", 1, "arg_reps", List.of("int")))));
    c8.put("hs/main/B.link.json", fullManifest("B", List.of(), List.of(), List.of(),
        List.of(Map.of("id", id("B", "f"), "refs", List.of(), "kind", "function", "label", 0,
            "arity", 1, "arg_reps", List.of("int"), "result_reps", List.of("double"))), List.of()));
    String c8Out = linkerCaught(c8, "A", "entry");
    check("R-9 C8: import result_reps mismatch refused",
        c8Out.startsWith("refused: ") && c8Out.contains("result representations"), c8Out);
    Path c8Jar = writeTempJar(c8);
    int c8Exit = Main.run(new String[] {"--link-only", c8Jar.toString(), "A.entry", "0"});
    check("R-9 C8: Main exit 3 (EXIT_LINK)", c8Exit == Abi.EXIT_LINK, "exit " + c8Exit);

    // LR-1: both sides empty result_reps must link (void / (# #) callee).
    Map<String, byte[]> c8Empty = new HashMap<>();
    c8Empty.put("hs/main/A.class", module("hs/main/A", false));
    c8Empty.put("hs/main/B.class", module("hs/main/B", false));
    c8Empty.put("hs/main/A.link.json", fullManifest("A", List.of(), List.of(), List.of(),
        List.of(function("A", "entry", 0, List.of(id("B", "f")))),
        List.of(Map.of("id", id("B", "f"), "arity", 1, "arg_reps", List.of("int"), "result_reps", List.of()))));
    c8Empty.put("hs/main/B.link.json", fullManifest("B", List.of(), List.of(), List.of(),
        List.of(Map.of("id", id("B", "f"), "refs", List.of(), "kind", "function", "label", 0,
            "arity", 1, "arg_reps", List.of("int"), "result_reps", List.of())), List.of()));
    String c8EmptyOut = linkerCaught(c8Empty, "A", "entry");
    check("R-9 LR-1: empty result_reps on both sides links", c8EmptyOut.equals("linked"), c8EmptyOut);

    // LR-1: present-but-different lists (import [] vs binding [int]) refused.
    Map<String, byte[]> c8Mismatch = new HashMap<>();
    c8Mismatch.put("hs/main/A.class", module("hs/main/A", false));
    c8Mismatch.put("hs/main/B.class", module("hs/main/B", false));
    c8Mismatch.put("hs/main/A.link.json", fullManifest("A", List.of(), List.of(), List.of(),
        List.of(function("A", "entry", 0, List.of(id("B", "f")))),
        List.of(Map.of("id", id("B", "f"), "arity", 1, "arg_reps", List.of("int"), "result_reps", List.of()))));
    c8Mismatch.put("hs/main/B.link.json", fullManifest("B", List.of(), List.of(), List.of(),
        List.of(Map.of("id", id("B", "f"), "refs", List.of(), "kind", "function", "label", 0,
            "arity", 1, "arg_reps", List.of("int"), "result_reps", List.of("int"))), List.of()));
    String c8MismatchOut = linkerCaught(c8Mismatch, "A", "entry");
    check("R-9 LR-1: import [] vs binding [int] refused",
        c8MismatchOut.startsWith("refused: ") && c8MismatchOut.contains("result representations"), c8MismatchOut);

    // LR-2: version-1 manifests are refused with a clear format message.
    Map<String, byte[]> v1 = new HashMap<>();
    v1.put("hs/main/A.class", module("hs/main/A", false));
    byte[] v1Manifest = Json.render(Map.ofEntries(
        Map.entry("format", "ghc-jvm-link"), Map.entry("version", 1), Map.entry("rts_abi", Abi.RTS_ABI),
        Map.entry("unit", "main"), Map.entry("module", "A"), Map.entry("class", "hs/main/A"),
        Map.entry("bindings", List.of(function("A", "entry", 0, List.of()))),
        Map.entry("imports", List.of()), Map.entry("statics", List.of()),
        Map.entry("constructors", List.of()), Map.entry("static_defs", List.of())))
        .getBytes(StandardCharsets.UTF_8);
    v1.put("hs/main/A.link.json", v1Manifest);
    String v1Out = linkerCaught(v1, "A", "entry");
    check("R-9 LR-2: version 1 manifest refused",
        v1Out.startsWith("refused: ") && v1Out.contains("not a version 3 link manifest"), v1Out);

    Map<String, byte[]> fe08 = new HashMap<>();
    fe08.put("hs/main/A.class", module("hs/main/A", false));
    fe08.put("hs/main/A.link.json", fullManifest("A", List.of(), List.of(), List.of(),
        List.of(Map.of("id", id("A", "entry"), "refs", List.of(), "kind", "refused", "refusal", "planted")), List.of()));
    fe08.put("zz/A.link.json", fullManifest("A", List.of(), List.of(), List.of(),
        List.of(function("A", "entry", 0, List.of())), List.of()));
    String fe08Out = linkerCaught(fe08, "A", "entry");
    check("R-9 FE-08: duplicate module manifest refused",
        fe08Out.startsWith("refused: ") && fe08Out.contains("duplicate manifest"), fe08Out);

    Map<String, byte[]> n1 = new HashMap<>();
    n1.put("hs/main/A.class", module("hs/main/A", false));
    n1.put("hs/main/B.class", module("hs/main/B", false));
    n1.put("hs/main/C.class", module("hs/main/C", false));
    // No home declaration for A.entry: two conflicting foreign copies must
    // refuse via N1. (A home declaration would win per the per-module
    // manifest constant-copy rule and its planted refusal would surface at
    // reachability instead, so the old home+foreign fixture no longer
    // exercises N1.)
    n1.put("hs/main/A.link.json", fullManifest("A", List.of(), List.of(), List.of(), List.of(), List.of()));
    n1.put("hs/main/B.link.json", fullManifest("B", List.of(), List.of(), List.of(),
        List.of(function("A", "entry", 0, List.of())), List.of()));
    n1.put("hs/main/C.link.json", fullManifest("C", List.of(), List.of(), List.of(),
        List.of(function("A", "entry", 0, List.of(id("B", "f")))), List.of()));
    String n1Out = linkerCaught(n1, "A", "entry");
    check("R-9 N1: foreign binding id in other manifest refused",
        n1Out.startsWith("refused: ") && (n1Out.contains("declared in module") || n1Out.contains("names module")), n1Out);
    // Control: a home-planted refusal still fails closed when a foreign copy
    // is present (home wins, planted refusal surfaces at reachability).
    Map<String, byte[]> n1c = new HashMap<>();
    n1c.put("hs/main/A.class", module("hs/main/A", false));
    n1c.put("hs/main/B.class", module("hs/main/B", false));
    n1c.put("hs/main/A.link.json", fullManifest("A", List.of(), List.of(), List.of(),
        List.of(Map.of("id", id("A", "entry"), "refs", List.of(), "kind", "refused", "refusal", "planted")), List.of()));
    n1c.put("hs/main/B.link.json", fullManifest("B", List.of(), List.of(), List.of(),
        List.of(function("A", "entry", 0, List.of())), List.of()));
    String n1cOut = linkerCaught(n1c, "A", "entry");
    check("R-9 N1-control: home-planted refusal still fails closed with a foreign copy present",
        n1cOut.startsWith("refused: ") && n1cOut.contains("planted"), n1cOut);

    Map<String, byte[]> fe08c = new HashMap<>();
    fe08c.put("hs/main/A.class", module("hs/main/A", false));
    fe08c.put("hs/main/A.link.json", fullManifest("A", List.of(), List.of(), List.of(),
        List.of(Map.of("id", id("A", "entry"), "refs", List.of(), "kind", "refused", "refusal", "planted"),
            function("A", "entry", 0, List.of())), List.of()));
    String fe08cOut = linkerCaught(fe08c, "A", "entry");
    check("R-9 FE-08c: duplicate binding in one manifest refused",
        fe08cOut.startsWith("refused: ") && fe08cOut.contains("duplicate binding"), fe08cOut);

    Map<String, byte[]> n3 = new HashMap<>();
    n3.put("hs/main/A.class", module("hs/main/A", false));
    n3.put("hs/main/B.class", module("hs/main/B", false));
    n3.put("hs/main/A.link.json", fullManifest("A", List.of(), List.of(), List.of(),
        List.of(function("A", "entry", 0, List.of(id("B", "f")))),
        List.of(Map.of("id", id("B", "f"), "arg_reps", List.of("int"), "result_reps", List.of("int")))));
    n3.put("hs/main/B.link.json", fullManifest("B", List.of(), List.of(), List.of(),
        List.of(function("B", "f", 0, List.of())), List.of()));
    String n3Out = linkerCaught(n3, "A", "entry");
    check("R-9 N3: import missing arity is Refused (not NPE)",
        n3Out.startsWith("refused: ") && n3Out.contains("missing arity") && !n3Out.startsWith("rte:"), n3Out);

    Map<String, byte[]> n3id = singleModuleJar("hs/main/A", "hs/main/A", List.of(), List.of(), List.of(),
        List.of(Map.of("refs", List.of(), "kind", "function", "label", 0, "arity", 1,
            "arg_reps", List.of("int"), "result_reps", List.of("int"))));
    String n3idOut = linkerCaught(n3id, "A", "entry");
    check("R-9 N3: binding missing id is Refused",
        n3idOut.startsWith("refused: ") && n3idOut.contains("missing id") && !n3idOut.startsWith("rte:"), n3idOut);
  }

  /** A thunk body that yields a fixed constructor in {@code r[0]}. */
  private static final class ConstBody extends Code {
    private final Con value;
    private final Info self;

    ConstBody(Con value) {
      this.value = value;
      this.self = Info.thunk(this, 0, "const-thunk");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Puts a thunk in {@code r[0]} and returns {@link Abi#ENTER}. */
  private static final class EnterThunk extends Code {
    private final Thunk thunk;
    private final Info self;

    EnterThunk(Thunk thunk) {
      this.thunk = thunk;
      this.self = Info.block(this, 0, Abi.FUNCTION, "enter-thunk", 0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = thunk;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void thunkEnter() {
    Info conInfo = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    Con value = Con.make(conInfo, new long[] {42}, new Object[0]);
    ConstBody body = new ConstBody(value);
    Thunk thunk = new Thunk(body.entry());

    Fiber first = new Fiber(1, 64, true);
    first.reserve(0, 1);
    first.pushInfo(Stop.frame(0, 1));
    first.next = new EnterThunk(thunk).entry();
    int s1 = Dispatcher.run(first);
    check("thunk: first enter evaluates and shares the result",
        s1 == Abi.DONE && first.r[0] == value && thunk.stateAcquire() == Thunk.INDIRECTION,
        "status " + s1 + ", result " + first.r[0] + ", state " + thunk.stateAcquire() + ", fault " + first.faultMessage());

    Fiber second = new Fiber(1, 64, true);
    second.reserve(0, 1);
    second.pushInfo(Stop.frame(0, 1));
    second.next = new EnterThunk(thunk).entry();
    int s2 = Dispatcher.run(second);
    check("thunk: second enter returns the same indirectee without re-running the body",
        s2 == Abi.DONE && second.r[0] == value && second.r[0] == first.r[0],
        "status " + s2 + ", result " + second.r[0] + ", fault " + second.faultMessage());

    // Contending waiter: owner holds BLACKHOLE; waiter BLOCKs; publish wakes.
    ConstBody body2 = new ConstBody(value);
    Thunk contested = new Thunk(body2.entry());
    Fiber owner = new Fiber(1, 64, true);
    owner.reserve(0, 2);
    owner.pushInfo(Stop.frame(0, 1));
    if (!contested.tryClaimForTest()) {
      check("thunk: black-hole waiter setup claim", false, "claim failed");
      return;
    }
    contested.installUpdateFrameForTest(owner);
    owner.next = contested.info;

    Fiber waiter = new Fiber(1, 64, true);
    waiter.reserve(0, 1);
    waiter.pushInfo(Stop.frame(0, 1));
    waiter.next = new EnterThunk(contested).entry();
    int wb = Dispatcher.run(waiter);
    check("thunk: contending enter parks on the black hole",
        wb == Abi.BLOCK && waiter.blockedOn == contested,
        "status " + wb + ", blockedOn " + waiter.blockedOn + ", fault " + waiter.faultMessage());

    int os = Dispatcher.run(owner);
    check("thunk: owner publish completes and wakes waiters",
        os == Abi.DONE && contested.stateAcquire() == Thunk.INDIRECTION && waiter.blockedOn == null,
        "status " + os + ", state " + contested.stateAcquire() + ", blockedOn " + waiter.blockedOn
            + ", fault " + owner.faultMessage());

    waiter.next = new JustEnter().entry();
    int wr = Dispatcher.run(waiter);
    check("thunk: woken waiter obtains the shared indirectee",
        wr == Abi.DONE && waiter.r[0] == value,
        "status " + wr + ", result " + waiter.r[0] + ", fault " + waiter.faultMessage());

    papApply();
    voidApply();
    cafRegistry();
  }

  private static void cafRegistry() {
    CafRegistry reg = new CafRegistry();
    Info conInfo = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    Con value = Con.make(conInfo, new long[] {7}, new Object[0]);
    ConstBody body = new ConstBody(value);
    Thunk caf = new Thunk(body.entry());
    Object first = reg.putIfAbsent("Main.x", caf);
    Object second = reg.putIfAbsent("Main.x", new Thunk(body.entry()));
    check("caf: registry shares one cell per key",
        first == caf && second == caf && reg.size() == 1,
        "first=" + first + " second=" + second + " size=" + reg.size());

    Fiber f = new Fiber(1, 64, true);
    f.reserve(0, 1);
    f.pushInfo(Stop.frame(0, 1));
    f.next = new EnterThunk((Thunk) reg.get("Main.x")).entry();
    int s = Dispatcher.run(f);
    check("caf: registered thunk evaluates without <clinit>",
        s == Abi.DONE && f.r[0] == value && ((Thunk) reg.get("Main.x")).stateAcquire() == Thunk.INDIRECTION,
        "status " + s + ", result " + f.r[0] + ", fault " + f.faultMessage());
  }

  private static void papApply() {
    Info fun = Info.block(new Done(), 0, Abi.FUNCTION, "f", 2, 0, 0, 0);
    Pap p0 = Pap.ofN(Pap.descriptor("f/pap"), fun, new long[0], new Object[0], new byte[0], 2);
    Object p1 = p0.applyWord(1);
    check("pap: undersaturation yields another PAP",
        p1 instanceof Pap pap1 && pap1.arityLeft == 1 && pap1.wordCount() == 1 && pap1.wordAt(0) == 1,
        String.valueOf(p1));
    Object sat = ((Pap) p1).applyWord(2);
    check("pap: saturation returns words and the function Info",
        sat instanceof Pap.Saturated s
            && s.fun() == fun
            && s.words().length == 2
            && s.words()[0] == 1
            && s.words()[1] == 2
            && s.refs().length == 0,
        String.valueOf(sat));
    Pap withRef = Pap.ofN(Pap.descriptor("g/pap"), fun, new long[0], new Object[0], new byte[0], 1);
    Object afterRef = withRef.applyRef("x");
    check("pap: reference-argument capture saturates when arityLeft is 1",
        afterRef instanceof Pap.Saturated s2 && s2.fun() == fun && s2.refs().length == 1 && s2.refs()[0].equals("x"),
        String.valueOf(afterRef));
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
    int st = Apply.applyWord(f, Pap.ofFunction(Info.block(new Done(), 0, Abi.FUNCTION, "one", 1, 0, 0, 0)), 9);
    check("apply: saturating a unary function enters it",
        st == Abi.CONTINUE && f.w[0] == 9 && f.next != null && f.next.name.equals("one"),
        "status " + st + " w0=" + f.w[0] + " next=" + f.next);
    Con fortyTwo = Con.make(Info.constructor("I#", 1, new byte[] {Abi.REP_INT}), new long[] {42}, new Object[0]);
    Thunk thunk = new Thunk(Info.block(new ConstBody(fortyTwo), 0, Abi.THUNK, "t", 0, 0, 0, 0));
    Fiber g = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
    g.pushInfo(Stop.frame(0, 1));
    int enterApply = Apply.applyWord(g, thunk, 7);
    check("apply: unevaluated thunk ENTER then APPLY frame",
        enterApply == Abi.ENTER && g.r[0] == thunk,
        "status " + enterApply + " r0=" + g.r[0]);
    check("apply: ApplyFrame.word exists",
        ApplyFrame.word() != null && ApplyFrame.word().kind == Abi.RETURN_POINT,
        String.valueOf(ApplyFrame.word()));
  }

  /**
   * S1 void step (ADR 0018 §1/§3): the marker-only void frame, {@link Pap#applyVoid},
   * {@link Apply#applyVoid} on every target kind, the structural {@code arityLeft >= 1}
   * invariant (R-7), and the retired {@code enterSaturated}.
   */
  private static void voidApply() {
    // The void frame is ABI: (0,1,0,0) after reserve(0,1); never REF_FRAME's (0,1,0,1).
    Info vf = ApplyFrame.voidFrame();
    check("void: frame tuple is (0,1,0,0) <apply/v>",
        vf != null && vf.kind == Abi.RETURN_POINT && vf.name.equals("<apply/v>")
            && vf.wordArgs == 0 && vf.refArgs == 1 && vf.wordSlots == 0 && vf.refSlots == 0,
        String.valueOf(vf) + " " + vf.wordArgs + "," + vf.refArgs + "," + vf.wordSlots + "," + vf.refSlots);
    check("void: frame is not REF_FRAME (refSlots 1 would corrupt unwind)",
        vf != ApplyFrame.ref() && ApplyFrame.ref().refSlots == 1 && vf.refSlots == 0,
        "void refSlots=" + vf.refSlots + " ref refSlots=" + ApplyFrame.ref().refSlots);

    // Pap.applyVoid: single void saturates, multi-void decrements without entering.
    Info kFun = Info.blockWithFormal(new Done(), 0, Abi.FUNCTION, "k", 1, 0, 2, 0, 0);
    Pap k1 = Pap.ofN(Pap.descriptor("k/pap"), kFun, new long[] {7}, new Object[0], new byte[] {Abi.REP_INT}, 1);
    Object kSat = k1.applyVoid();
    check("void: Pap.applyVoid on arityLeft 1 saturates with lane payload kept",
        kSat instanceof Pap.Saturated s && s.fun() == kFun && s.words().length == 1 && s.words()[0] == 7,
        String.valueOf(kSat));
    Pap k2 = Pap.ofN(Pap.descriptor("k2/pap"), kFun, new long[] {7}, new Object[0], new byte[] {Abi.REP_INT}, 2);
    Object kPap = k2.applyVoid();
    check("void: Pap.applyVoid on arityLeft 2 decrements once without entering",
        kPap instanceof Pap p && p.arityLeft == 1 && p.wordCount() == 1 && p.wordAt(0) == 7,
        String.valueOf(kPap));

    // Structural arityLeft >= 1 (R-7): the constructor faults on 0.
    boolean ctorFault = false;
    try {
      Pap.ofN(Pap.descriptor("z/pap"), kFun, new long[0], new Object[0], new byte[0], 0);
    } catch (IllegalArgumentException e) {
      ctorFault = e.getMessage().contains("arityLeft >= 1");
    }
    check("void: Pap constructor faults unless arityLeft >= 1", ctorFault, "no fault");
    boolean shareFault = false;
    try {
      Pap.unsafeSharingEnv(Pap.descriptor("z2/pap"), kFun, new long[0], new Object[0], new byte[0], 0);
    } catch (IllegalArgumentException e) {
      shareFault = e.getMessage().contains("arityLeft >= 1");
    }
    check("void: unsafeSharingEnv faults unless arityLeft >= 1", shareFault, "no fault");

    // ofFunction uses the formal arity and faults on formal 0 (entered, never a value).
    Pap kVal = Pap.ofFunction(kFun);
    check("void: ofFunction uses formal arity (2, not lanes 1)",
        kVal.arityLeft == 2, "arityLeft=" + kVal.arityLeft);
    Info zeroFun = Info.block(new Done(), 0, Abi.FUNCTION, "z", 0, 0, 0, 0);
    boolean zeroFault = false;
    try {
      Pap.ofFunction(zeroFun);
    } catch (IllegalArgumentException e) {
      zeroFault = e.getMessage().contains("formal arity >= 1");
    }
    check("void: ofFunction faults on formal 0", zeroFault, "no fault");

    // Apply.applyVoid on Pap: saturating enters, undersaturated returns a Pap.
    Fiber f1 = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
    int s1 = Apply.applyVoid(f1, k1);
    check("void: applyVoid on 1-void Pap enters",
        s1 == Abi.CONTINUE && f1.next == kFun && f1.w[0] == 7,
        "status " + s1 + " next=" + f1.next + " w0=" + f1.w[0]);
    Fiber f2 = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
    int s2 = Apply.applyVoid(f2, k2);
    check("void: applyVoid on 2-void Pap returns a 1-void Pap",
        s2 == Abi.RETURN && f2.r[0] instanceof Pap p2 && p2.arityLeft == 1,
        "status " + s2 + " r0=" + f2.r[0]);

    // Apply.applyVoid on FUNCTION Info: formal 1 enters, formal 2 yields a Pap.
    Info oneFun = Info.blockWithFormal(new Done(), 0, Abi.FUNCTION, "one", 0, 0, 1, 0, 0);
    Fiber f3 = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
    int s3 = Apply.applyVoid(f3, oneFun);
    check("void: applyVoid on formal-1 Info enters",
        s3 == Abi.CONTINUE && f3.next == oneFun, "status " + s3 + " next=" + f3.next);
    Fiber f4 = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
    int s4 = Apply.applyVoid(f4, kFun);
    check("void: applyVoid on formal-2 Info returns a 1-void Pap",
        s4 == Abi.RETURN && f4.r[0] instanceof Pap p4 && p4.arityLeft == 1,
        "status " + s4 + " r0=" + f4.r[0]);

    // Formal-0 FUNCTION: push the void frame, then enter (like THUNK).
    Fiber f5 = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
    int s5 = Apply.applyVoid(f5, zeroFun);
    check("void: applyVoid on formal-0 Info pushes the void frame and enters",
        s5 == Abi.CONTINUE && f5.next == zeroFun && f5.topInfo() == ApplyFrame.voidFrame(),
        "status " + s5 + " next=" + f5.next);

    // Thunk path: push the void frame, then ENTER (VD-2 case (a)).
    Con v = Con.make(Info.constructor("I#", 1, new byte[] {Abi.REP_INT}), new long[] {7}, new Object[0]);
    Thunk th = new Thunk(Info.block(new ConstBody(v), 0, Abi.THUNK, "t", 0, 0, 0, 0));
    Fiber f6 = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
    int s6 = Apply.applyVoid(f6, th);
    check("void: applyVoid on a thunk pushes the void frame and ENTERs",
        s6 == Abi.ENTER && f6.r[0] == th && f6.topInfo() == ApplyFrame.voidFrame(),
        "status " + s6 + " r0=" + f6.r[0]);

    // Named fault on evaluated data (target-defined, unreachable from admitted output).
    Fiber f7 = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
    int s7 = Apply.applyVoid(f7, v);
    check("void: applyVoid on data faults with the named reason",
        s7 == Abi.FAULT && f7.faultMessage() != null
            && f7.faultMessage().contains("apply of void# to a non-function value"),
        "status " + s7 + " fault=" + f7.faultMessage());

    // The void frame runs applyVoid on r[0] and pops only its Info (no payload slots).
    Fiber f8 = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
    f8.reserve(0, 1);
    f8.pushInfo(ApplyFrame.voidFrame());
    int depthBefore = f8.stackDepthRefs();
    f8.r[0] = k1;
    int s8 = ApplyFrame.voidFrame().code.run(0, f8);
    check("void: the void frame delivers the void to r[0]",
        s8 == Abi.CONTINUE && f8.next == kFun, "status " + s8 + " next=" + f8.next);
    check("void: the void frame pops exactly one ref slot (its Info)",
        f8.stackDepthRefs() == depthBefore - 1, "depth " + f8.stackDepthRefs() + " was " + depthBefore);

    // Synchronous unwind pops the void frame by its (0,0) slot counts.
    Fiber f9 = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
    f9.reserve(0, 1);
    f9.pushInfo(ApplyFrame.voidFrame());
    int uw = f9.stackDepthWords();
    int ur = f9.stackDepthRefs();
    int su = ApplyFrame.voidFrame().code.unwind(f9);
    check("void: unwind pops the void frame and keeps unwinding",
        su == Abi.RAISE && f9.stackDepthWords() == uw && f9.stackDepthRefs() == ur - 1,
        "status " + su);

    // enterSaturated is retired: it always faults.
    Fiber f10 = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
    int s10 = Pap.enterSaturated(f10, k1);
    check("void: enterSaturated faults (retired under void arity)",
        s10 == Abi.FAULT && f10.faultMessage() != null && f10.faultMessage().contains("retired"),
        "status " + s10 + " fault=" + f10.faultMessage());

    // No-0 regression: saturating lane applies return Saturated, never a 0-arity Pap.
    Pap one = Pap.ofN(Pap.descriptor("o/pap"), oneFun, new long[0], new Object[0], new byte[0], 1);
    Object laneSat = one.applyVoid();
    check("void: no Pap ever has arityLeft == 0 (void saturation yields Saturated)",
        laneSat instanceof Pap.Saturated, String.valueOf(laneSat));
  }

  private static void syncFrames() {
    String payload = new String("payload");
    ReturningCatch handler = new ReturningCatch();
    Fiber caught = new Fiber(Abi.DEFAULT_FUEL, 64, true);
    caught.pushInfo(Stop.frame(0, 1));
    caught.pushInfo(handler.caller);
    if (!MaskFrame.push(caught, Abi.UNMASKED)) {
      throw new AssertionError("catch outer mask push failed: " + caught.faultMessage());
    }
    // Preserve the original raise-mask 1 / saved-mask 0 regression. The
    // raise context controls handler entry; the outer frame restores 0.
    caught.mask = Abi.MASKED_UNINTERRUPTIBLE;
    if (!CatchFrame.push(caught, handler.entry, Abi.UNMASKED)) {
      throw new AssertionError("catch push failed: " + caught.faultMessage());
    }
    caught.next = new Raiser(new HsException(HsException.USER, payload)).self;
    int caughtStatus = Dispatcher.run(caught);
    check("catch: unwind delivers the USER payload and returns through mask restoration",
        caughtStatus == Abi.DONE
            && handler.handlerCalls == 1
            && handler.seen == payload
            && "payload".equals(handler.seen)
            && !(handler.seen instanceof HsException)
            && handler.handlerMask == Abi.MASKED_UNINTERRUPTIBLE
            && handler.callerCalls == 1
            && handler.result == payload
            && handler.callerMask == Abi.UNMASKED
            && handler.callerWords == 0
            && handler.callerRefs == 2 // Only this caller and Stop remain.
            && caught.r[0] == payload
            && caught.raised == null
            && caught.mask == Abi.UNMASKED
            && caught.stackDepthWords() == 0
            && caught.stackDepthRefs() == 0,
        "status " + caughtStatus + " handlerCalls=" + handler.handlerCalls
            + " seen=" + handler.seen + " handlerMask=" + handler.handlerMask
            + " callerCalls=" + handler.callerCalls + " callerMask=" + handler.callerMask
            + " callerStack=" + handler.callerWords + "/" + handler.callerRefs
            + " finalMask=" + caught.mask + " finalStack=" + caught.stackDepthWords()
            + "/" + caught.stackDepthRefs() + " fault=" + caught.faultMessage());

    Fiber retry = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    retry.pushInfo(Stop.frame(0, 0));
    TakesException retryHandler = new TakesException();
    retryHandler.self = Info.block(retryHandler, 0, Abi.FUNCTION, "retry-handler", 0, 1, 0, 0);
    CatchFrame.push(retry, retryHandler.self, 0);
    retry.next = new Raiser(new HsException(HsException.STM_RETRY, "nope")).self;
    int retryStatus = Dispatcher.run(retry);
    check("catch: STM_RETRY propagates and does not install the handler",
        retryStatus == Abi.FAULT
            && !retryHandler.ran
            && retry.raised != null
            && HsException.STM_RETRY.equals(retry.raised.tag())
            && String.valueOf(retry.faultMessage()).contains("uncaught stmRetry"),
        "status " + retryStatus + " ran=" + retryHandler.ran + " raised=" + retry.raised
            + " fault=" + retry.faultMessage());

    Fiber masked = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    masked.pushInfo(Stop.frame(0, 0));
    masked.mask = 1;
    MaskFrame.push(masked, 0);
    masked.next = new Raiser(new HsException(HsException.USER, null)).self;
    int maskStatus = Dispatcher.run(masked);
    check("mask: unwind restores the previous mask",
        maskStatus == Abi.FAULT && masked.mask == 0 && masked.faultMessage().contains("uncaught user"),
        "status " + maskStatus + " mask=" + masked.mask + " " + masked.faultMessage());

    Thunk thunk = new Thunk(Info.block(new Done(), 0, Abi.THUNK, "t", 0, 0, 0, 0));
    check("update: claim succeeds", thunk.tryClaimForTest(), "claim");
    Fiber update = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    update.pushInfo(Stop.frame(0, 0));
    update.reserve(0, 2);
    update.pushR(thunk);
    update.pushInfo(ThunkUpdate.frame());
    update.next = new Raiser(new HsException(HsException.USER, null)).self;
    int updateStatus = Dispatcher.run(update);
    check("update: unwind publishes a re-raise closure",
        updateStatus == Abi.FAULT
            && thunk.stateAcquire() == Thunk.INDIRECTION
            && thunk.payload() instanceof Thunk.RaiseClosure,
        "status " + updateStatus + " state=" + thunk.stateAcquire() + " payload=" + thunk.payload());

    Fiber overflow = new Fiber(Abi.DEFAULT_FUEL, 4, false);
    overflow.pushInfo(Stop.frame(0, 0));
    TakesException ovHandler = new TakesException();
    ovHandler.expectUserPayload(RtsExceptions.stackOverflow());
    ovHandler.self = Info.block(ovHandler, 0, Abi.FUNCTION, "ov-handler", 0, 1, 0, 0);
    CatchFrame.push(overflow, ovHandler.self, 0);
    overflow.next = new Reserver(8).self;
    int overflowStatus = Dispatcher.run(overflow);
    check("overflow: seq observes the stackOverflow placeholder at WHNF",
        overflowStatus == Abi.DONE
            && ovHandler.ran
            && ovHandler.saw
            && ovHandler.seen == RtsExceptions.stackOverflow()
            && !(ovHandler.seen instanceof HsException)
            && overflow.raised == null,
        "status " + overflowStatus + " ran=" + ovHandler.ran + " saw=" + ovHandler.saw
            + " seen=" + ovHandler.seen + " raised=" + overflow.raised);

    Fiber uncaughtOv = new Fiber(Abi.DEFAULT_FUEL, 4, false);
    uncaughtOv.pushInfo(Stop.frame(0, 0));
    uncaughtOv.next = new Reserver(8).self;
    int uncaughtStatus = Dispatcher.run(uncaughtOv);
    String uncaughtMsg = String.valueOf(uncaughtOv.faultMessage());
    String ovErr = captureErr(() -> Main.classify(uncaughtOv, uncaughtStatus, "prog"));
    check("overflow: uncaught stackOverflow keeps the stack-limit message",
        uncaughtStatus == Abi.FAULT
            && uncaughtMsg.contains("stack limit exceeded")
            && uncaughtMsg.contains("uncaught stackOverflow")
            && ovErr.contains("ghc-jvm: fault:")
            && !ovErr.contains("Uncaught exception"),
        uncaughtMsg + " / " + ovErr);

    Fiber bypass = new Fiber(Abi.DEFAULT_FUEL, 4, false);
    bypass.disableLimitForTest();
    check("overflow negative: disabling the limit allows growth past it (host SO remains Main's fault path)",
        bypass.reserve(0, 64) && bypass.raised == null,
        bypass.faultMessage());

    Fiber throughSeg = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
    throughSeg.pushInfo(Stop.frame(0, 0));
    TakesException segHandler = new TakesException();
    segHandler.expectUserPayload(null);
    segHandler.self = Info.block(segHandler, 0, Abi.FUNCTION, "seg-handler", 0, 1, 0, 0);
    CatchFrame.push(throughSeg, segHandler.self, 0);
    boolean spilledForRaise = false;
    for (int i = 0; i < Abi.INITIAL_STACK; i++) {
      long fp = throughSeg.framesPushed;
      if (!ProfileFrame.push(throughSeg, "pad")) {
        check("segment raise: unexpected overflow while spilling", false, throughSeg.faultMessage());
        break;
      }
      if (throughSeg.framesPushed > fp + 1) {
        spilledForRaise = true;
        break;
      }
    }
    check("segment raise: spill before raise", spilledForRaise, "spilled=" + spilledForRaise);
    throughSeg.next = new Raiser(new HsException(HsException.USER, null)).self;
    int throughStatus = Dispatcher.run(throughSeg);
    check("segment: RAISE through underflow reaches catch with a null USER payload",
        throughStatus == Abi.DONE
            && segHandler.ran
            && segHandler.saw
            && segHandler.seen == null
            && throughSeg.raised == null,
        "status " + throughStatus + " ran=" + segHandler.ran + " saw=" + segHandler.saw
            + " seen=" + segHandler.seen);

    Fiber segments = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
    segments.pushInfo(Stop.frame(0, 0));
    boolean spilled = false;
    for (int i = 0; i < Abi.INITIAL_STACK + 8; i++) {
      long framesBefore = segments.framesPushed;
      if (!segments.reserve(0, 1)) {
        check("segment: fill without overflow", false, segments.faultMessage());
        break;
      }
      if (segments.framesPushed > framesBefore) {
        spilled = true;
        break;
      }
      segments.pushR("pad");
    }
    check("segment: filling spills into a second segment",
        spilled && segments.segmentCount() >= 2,
        "spilled=" + spilled + " count=" + segments.segmentCount());
    int restored = UnderflowFrame.frame().code.run(0, segments);
    check("segment: underflow restores the previous segment",
        restored == Abi.RETURN && segments.segmentCount() == 1,
        "status " + restored + " count=" + segments.segmentCount());

    Fiber trace = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    trace.pushInfo(Stop.frame(0, 1));
    CaptureFrame.push(trace);
    ProfileFrame.push(trace, "Main.hs:1");
    String first = StackCapture.format(trace);
    String second = StackCapture.format(trace);
    check("capture: two walks are identical and name the frames",
        first.equals(second)
            && first.contains("<profile> 0w1r\n")
            && first.contains("<capture> 0w0r\n")
            && first.contains("<stop> 0w0r\n")
            && !first.contains("@"),
        first);

    Fiber apply = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    apply.pushInfo(Stop.frame(0, 0));
    apply.reserve(1, 1);
    apply.pushW(99);
    apply.pushInfo(ApplyFrame.word());
    apply.next = new Raiser(new HsException(HsException.USER, null)).self;
    int applyStatus = Dispatcher.run(apply);
    check("apply: unwind pops the surplus argument and does not apply it",
        applyStatus == Abi.FAULT && apply.stackDepthWords() == 0 && apply.w[0] == 0,
        "status " + applyStatus + " words=" + apply.stackDepthWords() + " w0=" + apply.w[0]);
  }

  /** Returns {@link Abi#RAISE}. */
  private static final class Raiser extends Code {
    private final HsException ex;
    private final Info self;

    Raiser(HsException ex) {
      this.ex = ex;
      this.self = Info.block(this, 0, Abi.FUNCTION, "raise", 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return f.raise(ex);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Returns normally so the catch's restore, outer restore, and caller all run. */
  private static final class ReturningCatch extends Code {
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "returning-handler", 0, 1, 0, 0);
    final Info caller = Info.block(this, 1, Abi.RETURN_POINT, "after-catch", 0, 1, 0, 0);
    int handlerCalls;
    int callerCalls;
    Object seen;
    Object result;
    int handlerMask = -1;
    int callerMask = -1;
    int callerWords = -1;
    int callerRefs = -1;

    @Override
    public int run(int label, Fiber f) {
      if (label == 0) {
        handlerCalls++;
        seen = f.r[0];
        handlerMask = f.mask;
      } else {
        callerCalls++;
        result = f.r[0];
        callerMask = f.mask;
        callerWords = f.stackDepthWords();
        callerRefs = f.stackDepthRefs();
        f.popR();
      }
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return label == 0 ? entry : caller;
    }
  }

  /**
   * Observes the {@code catch#} handler argument.
   *
   * <p>USER, and any tag that carries a Haskell payload: {@code r[0]} is that
   * payload, never the wrapper. A tag with a null payload
   * ({@link HsException#RESOURCE_CLOSED}) still presents the wrapper.
   */
  private static final class TakesException extends Code {
    Info self;
    boolean ran;
    boolean saw;
    Object seen;
    int maskSeen = -1;
    String expectTag = HsException.USER;
    boolean checkPayload;
    Object expectPayload;

    void expectUserPayload(Object payload) {
      expectTag = HsException.USER;
      checkPayload = true;
      expectPayload = payload;
    }

    @Override
    public int run(int label, Fiber f) {
      ran = true;
      seen = f.r[0];
      maskSeen = f.mask;
      if (HsException.USER.equals(expectTag)) {
        boolean notWrapper = !(seen instanceof HsException);
        saw = notWrapper && (!checkPayload || java.util.Objects.equals(expectPayload, seen));
      } else {
        saw = seen instanceof HsException ex
            && expectTag.equals(ex.tag())
            && ex.payload() == null;
      }
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Empty-read-set {@code retry#} delivers the blockedIndefinitelyOnSTM placeholder. */
  private static void stmEmptyReadSet() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    TakesException handler = new TakesException();
    handler.expectUserPayload(RtsExceptions.blockedIndefinitelyOnSTM());
    handler.self = Info.block(handler, 0, Abi.FUNCTION, "stm-empty-handler", 0, 1, 0, 0);
    check("stm-empty: catch push", CatchFrame.push(f, handler.self, 0), f.faultMessage());
    Raiser retry = new Raiser(new HsException(HsException.STM_RETRY, null));
    check("stm-empty: atomically push", AtomicallyFrame.push(f, retry.self), f.faultMessage());
    f.next = retry.self;
    int status = Dispatcher.run(f);
    check("stm-empty: seq observes the blockedIndefinitelyOnSTM placeholder at WHNF",
        status == Abi.DONE
            && handler.ran
            && handler.saw
            && handler.seen == RtsExceptions.blockedIndefinitelyOnSTM()
            && !(handler.seen instanceof HsException),
        "status " + status + " ran=" + handler.ran + " saw=" + handler.saw
            + " seen=" + handler.seen + " fault=" + f.faultMessage());
  }

  /**
   * {@code hs_try_putmvar} deposits {@code ()} with the RTS constructor
   * tag 1 (TAG_CLOSURE(1, Unit_closure)), so generated {@code dataToTag#}
   * ({@code info.tag - 1}) delivers 0.
   */
  private static void hsTryPutMvarUnitTag() {
    MVar mvar = new MVar();
    StableTable.StablePtr sp = StableTable.RUNTIME.mkPtr(mvar);
    MallocOps.hsTryPutMvarUpcall(0, sp.id);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    mvar.tryTake(f);
    Object v = f.r[0];
    check("hs_try_putmvar deposits () with constructor tag 1",
        v instanceof Con.C0 && ((Con) v).tag() == 1,
        "took " + (v == null ? "null" : v.getClass().getName()));
  }

  /** {@code nonTermination} and {@code blockedIndefinitelyOnMVar} placeholders are at WHNF. */
  private static void rtsRaisedValues() {
    caughtValue("nonTermination", RtsExceptions.nonTermination());
    caughtValue("blockedIndefinitelyOnMVar", RtsExceptions.blockedIndefinitelyOnMVar());
  }

  private static void caughtValue(String label, Object value) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    TakesException handler = new TakesException();
    handler.expectUserPayload(value);
    handler.self = Info.block(handler, 0, Abi.FUNCTION, label + "-handler", 0, 1, 0, 0);
    CatchFrame.push(f, handler.self, 0);
    f.next = new Raiser(new HsException(HsException.USER, value)).self;
    int status = Dispatcher.run(f);
    check(label + ": seq observes the placeholder at WHNF",
        status == Abi.DONE && handler.ran && handler.saw && handler.seen == value,
        "status " + status + " seen=" + handler.seen);
  }

  /** Uncaught USER exits 1 with the top-handler line. A plain fault stays 4. */
  private static void uncaughtHaskellExit() {
    Fiber user = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    user.pushInfo(Stop.frame(0, 0));
    user.next = new Raiser(new HsException(HsException.USER, RtsExceptions.blockedIndefinitelyOnSTM())).self;
    int status = Dispatcher.run(user);
    String[] err = new String[1];
    int exit = captureExit(err, () -> Main.classify(user, status, "prog"));
    String expected =
        "prog: Uncaught exception ghc-internal:GHC.Internal.IO.Exception.BlockedIndefinitelyOnSTM:\n"
            + "\nthread blocked indefinitely in an STM transaction\n";
    check("uncaught haskell exits 1 with GHC's BlockedIndefinitelyOnSTM message",
        status == Abi.FAULT && exit == Abi.EXIT_UNCAUGHT && expected.equals(err[0]),
        "status " + status + " exit " + exit + " err=" + err[0]);

    checkUncaught(
        "uncaught nonTermination exits 1 with <<loop>>",
        RtsExceptions.nonTermination(),
        "prog: Uncaught exception ghc-internal:GHC.Internal.Control.Exception.Base.NonTermination:\n"
            + "\n<<loop>>\n");
    checkUncaught(
        "uncaught blockedIndefinitelyOnMVar exits 1",
        RtsExceptions.blockedIndefinitelyOnMVar(),
        "prog: Uncaught exception ghc-internal:GHC.Internal.IO.Exception.BlockedIndefinitelyOnMVar:\n"
            + "\nthread blocked indefinitely in an MVar operation\n");

    Fiber bare = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    bare.pushInfo(Stop.frame(0, 0));
    bare.next = new Raiser(new HsException(HsException.USER, "payload")).self;
    int bareStatus = Dispatcher.run(bare);
    String[] bareErr = new String[1];
    int bareExit = captureExit(bareErr, () -> Main.classify(bare, bareStatus, "prog"));
    check("uncaught user payload exits 1, not fault 4",
        bareStatus == Abi.FAULT
            && bareExit == Abi.EXIT_UNCAUGHT
            && bareErr[0].startsWith("prog: Uncaught exception ")
            && !bareErr[0].contains("ghc-jvm: fault:"),
        "exit " + bareExit + " err=" + bareErr[0]);

    Fiber fault = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    fault.fault("rts boom");
    String[] faultErr = new String[1];
    int faultExit = captureExit(faultErr, () -> Main.classify(fault, Abi.FAULT, "prog"));
    check("genuine RTS fault stays exit 4",
        faultExit == Abi.EXIT_FAULT && faultErr[0].contains("ghc-jvm: fault: rts boom"),
        "exit " + faultExit + " err=" + faultErr[0]);

    Fiber closed = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    closed.pushInfo(Stop.frame(0, 0));
    TakesException closedHandler = new TakesException();
    closedHandler.expectTag = HsException.RESOURCE_CLOSED;
    closedHandler.self = Info.block(closedHandler, 0, Abi.FUNCTION, "closed-handler", 0, 1, 0, 0);
    CatchFrame.push(closed, closedHandler.self, 0);
    closed.next = new Raiser(new HsException(HsException.RESOURCE_CLOSED, null)).self;
    int closedStatus = Dispatcher.run(closed);
    check("resourceClosed: handler still sees the tag wrapper",
        closedStatus == Abi.DONE && closedHandler.ran && closedHandler.saw,
        "status " + closedStatus + " seen=" + closedHandler.seen);
  }

  private static void checkUncaught(String label, Object value, String expected) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 0));
    f.next = new Raiser(new HsException(HsException.USER, value)).self;
    int status = Dispatcher.run(f);
    String[] err = new String[1];
    int exit = captureExit(err, () -> Main.classify(f, status, "prog"));
    check(label,
        status == Abi.FAULT && exit == Abi.EXIT_UNCAUGHT && expected.equals(err[0]),
        "status " + status + " exit " + exit + " err=" + err[0]);
  }

  private static int captureExit(String[] err, java.util.function.IntSupplier body) {
    ByteArrayOutputStream buf = new ByteArrayOutputStream();
    PrintStream prev = System.err;
    System.setErr(new PrintStream(buf, true, StandardCharsets.UTF_8));
    try {
      return body.getAsInt();
    } finally {
      System.setErr(prev);
      err[0] = buf.toString(StandardCharsets.UTF_8);
    }
  }

  private static String captureErr(Runnable body) {
    ByteArrayOutputStream buf = new ByteArrayOutputStream();
    PrintStream prev = System.err;
    System.setErr(new PrintStream(buf, true, StandardCharsets.UTF_8));
    try {
      body.run();
      return buf.toString(StandardCharsets.UTF_8);
    } finally {
      System.setErr(prev);
    }
  }

  /** Calls {@link Fiber#reserve} for {@code refs} slots and returns the failure status. */
  private static final class Reserver extends Code {
    private final int refs;
    private final Info self;

    Reserver(int refs) {
      this.refs = refs;
      this.self = Info.block(this, 0, Abi.FUNCTION, "reserve", 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      if (f.reserve(0, refs)) {
        return f.fault("reserve unexpectedly succeeded");
      }
      return f.reserveFailed();
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * D-047: a CAF thunk registered while {@link Linker} is still
   * constructing modules and filling static slots must be neither
   * visible nor enterable off the linking thread until {@code fillCafs}
   * commits. Link stages hold registrations thread-locally: commit
   * publishes, abort discards, and a refused link leaves nothing behind.
   */
  private static void checkCafRegistryLinkStageIsolation() throws Exception {
    // (1) Staged registrations stay invisible off the linking thread.
    // The committed cell is a real heap value (a W1 Con, per the registry
    // contract that cells are thunks or evaluated values): a raw
    // java.lang.Object would abort every later in-JVM census fail-closed
    // as an unclassifiable root.
    String isoKey = "D047.iso";
    Object cell = Con.make(Info.constructor("I#", 1, new byte[] {Abi.REP_INT}),
        new long[] {42}, new Object[0]);
    CafRegistry.beginLinkStage();
    try {
      check("caf stage: registering stages the cell for the linking thread",
          CafRegistry.register(isoKey, cell) == cell && CafRegistry.lookup(isoKey) == cell,
          "staged cell not visible on the linking thread");
      check("caf stage: identical re-registration returns the staged cell",
          CafRegistry.register(isoKey, cell) == cell, "identity changed");
      Object rival = new Object();
      check("caf stage: re-registration keeps the first staged cell (putIfAbsent resident semantics)",
          CafRegistry.register(isoKey, rival) == cell, "aliased");
      AtomicReference<Object> offThread = new AtomicReference<>(cell);
      Thread probe = new Thread(() -> offThread.set(CafRegistry.lookup(isoKey)));
      probe.setDaemon(true);
      probe.start();
      probe.join(10000);
      check("caf stage: staged cell invisible off-thread until commit",
          !probe.isAlive() && offThread.get() == null, "leaked: " + offThread.get());
      CafRegistry.commitLinkStage();
    } catch (Throwable t) {
      try {
        CafRegistry.abortLinkStage();
      } catch (IllegalStateException ignored) {
        // Already ended by a failed commit; the original failure stands.
      }
      throw t;
    }
    check("caf stage: commit publishes the staged cell",
        CafRegistry.lookup(isoKey) == cell, "missing after commit");

    // (2) Abort discards staged registrations.
    String abortKey = "D047.abort";
    CafRegistry.beginLinkStage();
    CafRegistry.register(abortKey, new Object());
    CafRegistry.abortLinkStage();
    check("caf stage: abort discards the staged cell",
        CafRegistry.lookup(abortKey) == null, "published despite abort");

    // (3) A refused link publishes nothing: the module constructor
    // registers a CAF and then fails, so instance() throws and the
    // stage aborts instead of leaking a half-wired cell.
    String leakKey = Linker.cafKey("A", Json.render(id("A", "k")));
    Map<String, byte[]> failJar = new HashMap<>();
    failJar.put("hs/main/A.class", cafRegisterModule("hs/main/A", leakKey, true));
    failJar.put("hs/main/A.link.json", cafLinkManifest("A"));
    String failOut = linkerCaught(failJar, "A", "entry");
    check("caf stage: throwing constructor refuses the link", !failOut.equals("linked"), failOut);
    check("caf stage: refused link publishes no CAF",
        CafRegistry.lookup(leakKey) == null, "leaked: " + CafRegistry.lookup(leakKey));

    // (4) Control: a linked own-CAF module exposes its cell only after
    // fillCafs commits — visible here, after link() returned.
    String cafKey = Linker.cafKey("B", Json.render(id("B", "k")));
    Map<String, byte[]> okJar = new HashMap<>();
    okJar.put("hs/main/B.class", cafRegisterModule("hs/main/B", cafKey, false));
    okJar.put("hs/main/B.link.json", cafLinkManifest("B"));
    String okOut = linkerCaught(okJar, "B", "entry");
    check("caf stage: own-CAF module links (control)", okOut.equals("linked"), okOut);
    check("caf stage: committed CAF visible after link returns",
        CafRegistry.lookup(cafKey) != null, "missing after commit");

    // (5) Commit-conflict rollback: two staged keys where a concurrent
    // publisher wins the race on the second key. The commit refuses on
    // that key and unpublishes the first key instead of leaking a
    // half-committed stage.
    // Heap values only (see (1)): the raced rival commits into RUNTIME.
    Object c1 = Con.make(Info.constructor("I#", 1, new byte[] {Abi.REP_INT}),
        new long[] {1}, new Object[0]);
    Object c2 = Con.make(Info.constructor("I#", 1, new byte[] {Abi.REP_INT}),
        new long[] {2}, new Object[0]);
    Object rival = Con.make(Info.constructor("I#", 1, new byte[] {Abi.REP_INT}),
        new long[] {3}, new Object[0]);
    CafRegistry.beginLinkStage();
    CafRegistry.register("D047.c1", c1);
    CafRegistry.register("D047.c2", c2);
    Thread racer = new Thread(() -> CafRegistry.RUNTIME.putIfAbsent("D047.c2", rival));
    racer.setDaemon(true);
    racer.start();
    racer.join(10000);
    check("caf stage: the racing publisher finished", !racer.isAlive(), "racer stuck");
    String conflict = null;
    try {
      CafRegistry.commitLinkStage();
    } catch (IllegalStateException e) {
      conflict = e.getMessage();
    }
    check("caf stage: conflicting commit refuses",
        conflict != null && conflict.contains("CAF link commit conflicts on"),
        String.valueOf(conflict));
    check("caf stage: conflicting commit names the raced key",
        conflict != null && conflict.contains("D047.c2"), String.valueOf(conflict));
    check("caf stage: conflicting commit rolls back the earlier key",
        CafRegistry.lookup("D047.c1") == null, "leaked: " + CafRegistry.lookup("D047.c1"));
    check("caf stage: the rival cell wins the raced key",
        CafRegistry.lookup("D047.c2") == rival, "missing rival");

    // (6) A separate registry instance never touches thread-local
    // staging: its registrations publish into its own cells even while
    // a RUNTIME stage is active, and the stage still commits empty.
    CafRegistry fresh = new CafRegistry();
    Object freshCell = new Object();
    CafRegistry.beginLinkStage();
    check("caf stage: a fresh registry publishes outside the stage",
        fresh.putIfAbsent("D047.fresh", freshCell) == freshCell
            && fresh.get("D047.fresh") == freshCell,
        "staged by a foreign instance");
    CafRegistry.commitLinkStage();
    check("caf stage: a fresh registry does not publish into RUNTIME",
        CafRegistry.lookup("D047.fresh") == null, "leaked into RUNTIME");
    check("caf stage: the fresh cell survives the stage commit",
        fresh.get("D047.fresh") == freshCell, "lost");
  }

  /**
   * Manifest for a single own-CAF module: the entry function references
   * the CAF so it is reachable, and the statics table declares the CAF
   * slot that the generated constructor fills.
   */
  private static byte[] cafLinkManifest(String module) {
    return Json.render(Map.ofEntries(Map.entry("format", "ghc-jvm-link"), Map.entry("version", 3),
        Map.entry("rts_abi", Abi.RTS_ABI), Map.entry("unit", "main"), Map.entry("module", module),
        Map.entry("class", "hs/main/" + module),
        Map.entry("bindings", List.of(function(module, "entry", 1, List.of(id(module, "k"))),
            Map.of("id", id(module, "k"), "refs", List.of(), "kind", "caf", "label", 0))),
        Map.entry("imports", List.of()),
        Map.entry("statics", List.of(Map.of("id", id(module, "k"), "kind", "caf"))),
        Map.entry("constructors", List.of()), Map.entry("static_defs", List.of())))
        .getBytes(StandardCharsets.UTF_8);
  }

  /**
   * A generated class with the linker's constructor shape whose
   * constructor registers {@code cafKey} via {@link
   * CafRegistry#RUNTIME} exactly like production codegen, then either
   * stores the resident in {@code statics[0]} (the own-CAF slot) or
   * throws, to exercise the link-stage abort. Label 0 answers a THUNK
   * info; every other label answers a real FUNCTION info.
   */
  private static byte[] cafRegisterModule(String name, String cafKey, boolean throwing) {
    ClassDesc self = ClassDesc.ofInternalName(name);
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc thunk = ClassDesc.of("ghcjvm.rts.Thunk");
    ClassDesc registry = ClassDesc.of("ghcjvm.rts.CafRegistry");
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void, info.arrayType(),
        ConstantDescs.CD_Object.arrayType(), info.arrayType());
    MethodTypeDesc thunkInfo =
        MethodTypeDesc.of(info, code, ConstantDescs.CD_int, ConstantDescs.CD_String);
    return ClassFile.of().build(self, clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.aload(2);
        cb.ldc(0);
        cb.getstatic(registry, "RUNTIME", registry);
        cb.ldc(cafKey);
        cb.new_(thunk);
        cb.dup();
        cb.aload(0);
        cb.ldc(0);
        cb.ldc("caf");
        cb.invokestatic(info, "thunk", thunkInfo);
        cb.invokespecial(thunk, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void, info));
        cb.invokevirtual(registry, "putIfAbsent",
            MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_String, ConstantDescs.CD_Object));
        if (throwing) {
          cb.pop();
          cb.aconst_null();
          cb.athrow();
        } else {
          cb.aastore();
          cb.return_();
        }
      });
      clb.withMethodBody("run",
          MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_int, ClassDesc.of("ghcjvm.rts.Fiber")),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.ldc(Abi.DONE);
            cb.ireturn();
          });
      clb.withMethodBody("info", MethodTypeDesc.of(info, ConstantDescs.CD_int), ClassFile.ACC_PUBLIC, cb -> {
        Label fun = cb.newLabel();
        cb.iload(1);
        cb.ifne(fun);
        cb.aload(0);
        cb.ldc(0);
        cb.ldc("caf");
        cb.invokestatic(info, "thunk", thunkInfo);
        cb.areturn();
        cb.labelBinding(fun);
        cb.aload(0);
        cb.iload(1);
        cb.ldc(Abi.FUNCTION);
        cb.ldc(name);
        cb.iconst_0();
        cb.iconst_0();
        cb.iconst_1();
        cb.iconst_0();
        cb.iconst_0();
        cb.invokestatic(ClassDesc.of("ghcjvm.rts.Info"), "blockWithFormal", MT_STUB_INFO_BLOCK_WITH_FORMAL);
        cb.areturn();
      });
    });
  }

  /**
   * D-010: {@code noDuplicate#} compiles to an empty body (pinned by
   * {@code tests/primops/s2b_golden.json}, which forbids touching the
   * emitter), so its multi-capability soundness rests on the RTS claim
   * path: {@link Thunk#enter} CASes {@code UNEVALUATED} to {@code
   * BLACKHOLE} eagerly on entry, and {@link SparkPool#turn} claims the
   * spark under the capability deque lock before any {@code <update>}
   * frame is pushed. Racing two capabilities on one shared sparked thunk
   * must therefore evaluate the body at most once; a lazy (non-eager)
   * claim would let both carriers run the body.
   */
  private static void checkNoDuplicateEagerBlackholeMultiCap() throws Exception {
    AtomicInteger evalCount = new AtomicInteger();
    Con value = Con.make(Info.constructor("I#", 1, new byte[] {Abi.REP_INT}), new long[] {42}, new Object[0]);
    Thunk shared = new Thunk(new CountingBody(evalCount, value).entry());
    Scheduler s = new Scheduler(2);
    s.sparks.create(0, shared);
    Fiber f0 = unqueuedCap(s, 0);
    Fiber f1 = unqueuedCap(s, 1);
    CountDownLatch start = new CountDownLatch(1);
    CountDownLatch done = new CountDownLatch(2);
    AtomicReference<Throwable> failure = new AtomicReference<>();
    AtomicReference<SparkPool.Spark> claim0 = new AtomicReference<>();
    AtomicReference<SparkPool.Spark> claim1 = new AtomicReference<>();
    Thread t0 = new Thread(raceEnter(shared, s.sparks, 0, 1, f0, start, done, failure, claim0));
    Thread t1 = new Thread(raceEnter(shared, s.sparks, 1, 0, f1, start, done, failure, claim1));
    t0.setDaemon(true);
    t1.setDaemon(true);
    t0.start();
    t1.start();
    start.countDown();
    boolean finished = done.await(15, TimeUnit.SECONDS);
    if (failure.get() != null) {
      throw new AssertionError("noDuplicate race worker failed", failure.get());
    }
    check("noDuplicate: both capabilities finish the race", finished, "timeout");
    if (!finished) {
      return;
    }
    boolean claimedOnce = (claim0.get() == null) != (claim1.get() == null);
    check("noDuplicate: the spark is claimed exactly once under the deque lock",
        claimedOnce, "claim0=" + claim0.get() + " claim1=" + claim1.get());
    check("noDuplicate: the shared thunk body evaluates at most once (evalCount == 1)",
        evalCount.get() == 1, "evalCount=" + evalCount.get());
    check("noDuplicate: the shared thunk publishes its value",
        shared.stateAcquire() == Thunk.INDIRECTION, "state=" + shared.stateAcquire());
  }

  /** A scheduler-owned fiber removed from its run queue for manual driving. */
  private static Fiber unqueuedCap(Scheduler s, int cap) {
    Fiber f = s.newFiber(cap);
    synchronized (RtsLock.LOCK) {
      s.caps.get(cap).runq.remove(f);
    }
    f.yieldToScheduler = false;
    return f;
  }

  /** One racer: claim the spark for {@code cap}, then enter the shared thunk. */
  private static Runnable raceEnter(Thunk shared, SparkPool sparks, int cap, int victim, Fiber f,
      CountDownLatch start, CountDownLatch done, AtomicReference<Throwable> failure,
      AtomicReference<SparkPool.Spark> claim) {
    return () -> {
      try {
        if (!start.await(10, TimeUnit.SECONDS)) {
          throw new AssertionError("race start timed out");
        }
        claim.set(sparks.turn(cap, victim, false));
        f.r[0] = shared;
        int st = shared.enter(f);
        while (st == Abi.ENTER) {
          Object target = f.r[0];
          if (!(target instanceof Thunk next)) {
            break;
          }
          st = next.enter(f);
        }
        if (st == Abi.CONTINUE) {
          Dispatcher.run(f);
        }
      } catch (Throwable problem) {
        failure.compareAndSet(null, problem);
      } finally {
        done.countDown();
      }
    };
  }

  /** A thunk body that counts evaluations and returns a constant. */
  private static final class CountingBody extends Code {
    private final AtomicInteger evalCount;
    private final Con value;
    private final Info self;

    CountingBody(AtomicInteger evalCount, Con value) {
      this.evalCount = evalCount;
      this.value = value;
      this.self = Info.thunk(this, 0, "noduplicate-race");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      evalCount.incrementAndGet();
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Returns {@link Abi#ENTER}; {@code r[0]} already holds the target. */
  private static final class JustEnter extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "just-enter", 0, 1, 0, 0);

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }
}
