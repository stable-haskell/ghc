// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.MVar;
import ghcjvm.rts.Pap;
import ghcjvm.rts.RootSnapshot;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Weak;
import ghcjvm.rts.WeakTrace;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.management.ManagementFactory;
import java.lang.reflect.Field;
import java.lang.reflect.Modifier;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Iso-05 isolated verification: sealed flat {@code Pap} split plus generated
 * specialized wide {@code Con} subclasses.
 *
 * <p>Part 1 pins the sealed {@code Pap} hierarchy: exact object sizes under
 * {@code -XX:+UseCompactObjectHeaders} ({@code C0}/{@code R1} = 24B,
 * {@code R2}/{@code W1} = 32B, {@code W1R1} = 40B, down from the 64B
 * monolithic baseline), factory/apply/enter behavior across every subclass,
 * and GC reachability.
 *
 * <p>Part 2 pins the wide-{@code Con} companions: single-object allocation
 * for wide constructors (a {@code W4R4} node is 1 object instead of 3),
 * strict {@link Loader} verification (rejects {@code <clinit>}, non-final or
 * static fields, and disallowed method calls fail-closed), reachability, and
 * the {@code -Dghcjvm.codegen.wideConSubclasses} emission gate (default off).
 *
 * <p>Finally the check reports standalone wall-clock + allocation A/B numbers
 * for pap-exact-over-under / higher-order-pap and wide-AST traversal.
 */
public final class WaveIso05FlatPapAndWideConCheck {
  private static int checks;
  private static int failures;
  private static final List<String> AB_LINES = new ArrayList<>();

  private WaveIso05FlatPapAndWideConCheck() {}

  private static void check(String name, boolean ok, String detail) {
    checks++;
    if (!ok) {
      failures++;
      System.out.println("FAIL " + name + " :: " + detail);
    } else {
      System.out.println("ok " + name);
    }
  }

  // ------------------------------------------------------------ entry point

  public static void main(String[] args) throws Throwable {
    if (!useCompactObjectHeaders()
        && !"1".equals(System.getProperty("waveiso05.reexec"))) {
      reexecWithCompactHeaders();
    }
    int n = run();
    System.out.println("wave-iso05-flat-pap-and-wide-con checks=" + n + " failures=" + failures);
    for (String line : AB_LINES) {
      System.out.println("AB " + line);
    }
    if (failures != 0) {
      throw new AssertionError("WaveIso05FlatPapAndWideConCheck: " + failures + " failures");
    }
  }

  public static int run() throws Throwable {
    checks = 0;
    failures = 0;
    AB_LINES.clear();
    papSizePins();
    papBehaviorPins();
    wideConSingleAlloc();
    loaderCompanionGate();
    weakReachability();
    codegenWideEndToEnd();
    abBenchmarks();
    return checks;
  }

  private static boolean useCompactObjectHeaders() throws Exception {
    com.sun.management.HotSpotDiagnosticMXBean diag =
        ManagementFactory.getPlatformMXBean(com.sun.management.HotSpotDiagnosticMXBean.class);
    return Boolean.parseBoolean(diag.getVMOption("UseCompactObjectHeaders").getValue());
  }

  private static void reexecWithCompactHeaders() throws Exception {
    String javaBin = System.getProperty("java.home") + java.io.File.separator + "bin"
        + java.io.File.separator + "java";
    List<String> cmd = new ArrayList<>();
    cmd.add(javaBin);
    cmd.add("--enable-native-access=ALL-UNNAMED");
    cmd.add("-XX:+UseCompactObjectHeaders");
    cmd.add("-Xmx1g");
    cmd.add("-Dwaveiso05.reexec=1");
    cmd.add("-cp");
    cmd.add(System.getProperty("java.class.path"));
    cmd.add("ghcjvm.compiler.WaveIso05FlatPapAndWideConCheck");
    System.exit(new ProcessBuilder(cmd).inheritIO().start().waitFor());
    throw new IllegalStateException("re-exec did not transfer");
  }

  // ------------------------------------------------------------ size helpers

  private static long align8(long v) {
    return (v + 7) & ~7L;
  }

  private static long fieldBytes(Class<?> t, boolean compressedOops) {
    if (t == boolean.class || t == byte.class) {
      return 1;
    }
    if (t == char.class || t == short.class) {
      return 2;
    }
    if (t == int.class || t == float.class) {
      return 4;
    }
    if (t == long.class || t == double.class) {
      return 8;
    }
    return compressedOops ? 4 : 8;
  }

  /** Reflective shallow-size model: header + all instance fields, align 8. */
  private static long layoutSize(Class<?> cls, long header, boolean compressedOops) {
    long payload = 0;
    for (Class<?> k = cls; k != null; k = k.getSuperclass()) {
      for (Field f : k.getDeclaredFields()) {
        if (Modifier.isStatic(f.getModifiers())) {
          continue;
        }
        payload += fieldBytes(f.getType(), compressedOops);
      }
    }
    return align8(header + payload);
  }

  private static final class AllocationBean {
    static final com.sun.management.ThreadMXBean HOLDER =
        ManagementFactory.getPlatformMXBean(com.sun.management.ThreadMXBean.class);
  }

  /** Cached: resolving the MXBean allocates, which would pollute every delta. */
  private static long allocatedNow() {
    return AllocationBean.HOLDER.getCurrentThreadAllocatedBytes();
  }

  private static boolean compressedOops() throws Exception {
    com.sun.management.HotSpotDiagnosticMXBean diag =
        ManagementFactory.getPlatformMXBean(com.sun.management.HotSpotDiagnosticMXBean.class);
    return Boolean.parseBoolean(diag.getVMOption("UseCompressedOops").getValue());
  }

  // ------------------------------------------------------------ Pap fixtures

  private static Info funInfo(String name, int formalArity) {
    return Info.blockWithFormal(
        new DoneCode(name), 0, Abi.FUNCTION, name, 0, 0, formalArity, 0, 0);
  }

  private static Info papInfo(String name) {
    return Pap.descriptor(name);
  }

  // ------------------------------------------------------------ part 1 sizes

  private static void papSizePins() throws Exception {
    boolean compact = useCompactObjectHeaders();
    boolean coops = compressedOops();
    check("iso05.compact-headers", compact, "compact=" + compact + " coops=" + coops);
    long header = compact ? 8L : (coops ? 12L : 16L);
    long c0 = layoutSize(Pap.C0.class, header, coops);
    long r1 = layoutSize(Pap.R1.class, header, coops);
    long r2 = layoutSize(Pap.R2.class, header, coops);
    long w1 = layoutSize(Pap.W1.class, header, coops);
    long w1r1 = layoutSize(Pap.W1R1.class, header, coops);
    // Reconciled Wave 26A sizes: the sealed base carries fun + arityLeft plus
    // the final byte shapeTag that Apply/Pap dispatch on via tableswitch
    // (added after the pre-shapeTag 16/24/24/24/32 pins). Flat shapes remain
    // far below the 64B monolithic baseline.
    check("iso05.pap-c0-24", !compact || c0 == 24L, "c0=" + c0);
    check("iso05.pap-r1-24", !compact || r1 == 24L, "r1=" + r1);
    check("iso05.pap-r2-32", !compact || r2 == 32L, "r2=" + r2);
    check("iso05.pap-w1-32", !compact || w1 == 32L, "w1=" + w1);
    check("iso05.pap-w1r1-40", !compact || w1r1 == 40L, "w1r1=" + w1r1);
    // Allocation deltas agree with the layout model (single object each).
    // Every per-call input is hoisted: the measured loop must allocate only
    // the Pap itself.
    Info sF2 = funInfo("s", 2);
    Info sF3 = funInfo("s", 3);
    Object sBox = new Object();
    Object sBox2 = new Object();
    byte[] sRepR = new byte[] {Abi.REP_REF};
    byte[] sRepRR = new byte[] {Abi.REP_REF, Abi.REP_REF};
    byte[] sRepI = new byte[] {Abi.REP_INT};
    byte[] sRepIR = new byte[] {Abi.REP_INT, Abi.REP_REF};
    settlePap();
    allocPapPin("iso05.alloc-r1", r1, () -> Pap.ofR1(papInfo("s/r1"), sF2, sBox, sRepR, 2));
    allocPapPin("iso05.alloc-r2", r2,
        () -> Pap.ofR2(papInfo("s/r2"), sF3, sBox, sBox2, sRepRR, 3));
    allocPapPin("iso05.alloc-w1", w1, () -> Pap.ofW1(papInfo("s/w1"), sF2, 7L, sRepI, 2));
    allocPapPin("iso05.alloc-w1r1", w1r1,
        () -> Pap.ofW1R1(papInfo("s/w1r1"), sF3, 7L, sBox, sRepIR, 3));
  }

  private interface PapMaker {
    Pap make();
  }

  private static byte[] reps(int mask, int len) {
    return Pap.canonicalReps(mask, len);
  }

  // ------------------------------------------------------------ part 1 behavior

  private static void papBehaviorPins() {
    Info f2 = funInfo("b2", 2);
    Info f3 = funInfo("b3", 3);
    Info f4 = funInfo("b4", 4);
    Object k1 = new Object();
    Object k2 = new Object();
    // Factory subclass selection, counts, canonical reps, derived info.
    Pap c0 = Pap.of0(papInfo("b2/pap"), f2, 2);
    check("iso05.c0-shape", c0 instanceof Pap.C0 && c0.wordCount() == 0 && c0.refCount() == 0
        && c0.argReps() == Pap.canonicalReps(0, 0) && c0.info() == papInfo("b2/pap")
        && c0.arityLeft == 2 && !(c0 instanceof Pap.N), String.valueOf(c0.getClass()));
    Pap r1 = Pap.ofR1(papInfo("b2/pap"), f2, k1, reps(1, 1), 2);
    check("iso05.r1-shape", r1 instanceof Pap.R1 && r1.wordCount() == 0 && r1.refCount() == 1
        && r1.refAt(0) == k1 && r1.argReps() == Pap.canonicalReps(1, 1)
        && r1.info() == papInfo("b2/pap") && !(r1 instanceof Pap.N), String.valueOf(r1.getClass()));
    Pap r2 = Pap.ofR2(papInfo("b3x/pap"), funInfo("b3x", 3), k1, k2, reps(3, 2), 3);
    check("iso05.r2-shape", r2 instanceof Pap.R2 && r2.refAt(1) == k2
        && r2.argReps() == Pap.canonicalReps(3, 2) && !(r2 instanceof Pap.N), String.valueOf(r2.getClass()));
    Pap w1 = Pap.ofW1(papInfo("b2/pap"), f2, 11L, reps(0, 1), 2);
    check("iso05.w1-shape", w1 instanceof Pap.W1 && w1.wordAt(0) == 11L
        && w1.argReps() == Pap.canonicalReps(0, 1) && !(w1 instanceof Pap.N), String.valueOf(w1.getClass()));
    Pap w2 = Pap.ofW2(papInfo("b3x/pap"), funInfo("b3x", 3), 11L, 22L, reps(0, 2), 3);
    check("iso05.w2-shape",
        w2 instanceof Pap.W2 && w2.wordAt(1) == 22L
            && w2.argReps() == Pap.canonicalReps(0, 2) && !(w2 instanceof Pap.N),
        String.valueOf(w2.getClass()));
    Pap w1r1a = Pap.ofW1R1(papInfo("b3/pap"), f3, 11L, k1, reps(2, 2), 3);
    Pap w1r1b = Pap.ofW1R1(papInfo("b3/pap"), f3, 11L, k1, reps(1, 2), 3);
    check("iso05.w1r1-order", w1r1a instanceof Pap.W1R1 && w1r1b instanceof Pap.W1R1
        && w1r1a.argReps() == Pap.canonicalReps(2, 2) && w1r1b.argReps() == Pap.canonicalReps(1, 2)
        && w1r1a.wordAt(0) == 11L && w1r1a.refAt(0) == k1, "?");
    Pap w1r2 = Pap.ofW1R2(papInfo("b4/pap"), f4, 11L, k1, k2, reps(6, 3), 4);
    Pap w2r1 = Pap.ofW2R1(papInfo("b4/pap"), f4, 11L, 22L, k1, reps(3, 3), 4);
    Pap w2r2 = Pap.ofW2R2(papInfo("b4/pap"), f4, 11L, 22L, k1, k2, reps(11, 4), 4);
    check("iso05.wide-flat-shapes", w1r2 instanceof Pap.W1R2 && w2r1 instanceof Pap.W2R1
        && w2r2 instanceof Pap.W2R2 && w1r2.refAt(1) == k2 && w2r1.wordAt(1) == 22L
        && w2r2.argReps() == Pap.canonicalReps(11, 4)
         && !(w1r2 instanceof Pap.N) && !(w2r1 instanceof Pap.N) && !(w2r2 instanceof Pap.N), "?");
    // ofN clones; N stores exotic reps verbatim and is never flat.
    long[] ws = new long[] {11L};
    Object[] rs = new Object[] {k1};
    byte[] exotic = new byte[] {(byte) 0x7F, (byte) 0x7F};
    Info pi = papInfo("exotic/pap");
    Info fi = funInfo("exotic", 3);
    Pap n = Pap.ofN(pi, fi, ws, rs, exotic, 3);
    ws[0] = 99L;
    rs[0] = k2;
    exotic[0] = 0;
    check("iso05.ofn-clone", n instanceof Pap.N && n.wordAt(0) == 11L
        && n.refAt(0) == k1 && n.argReps().length == 2 && n.argReps()[0] == (byte) 0x7F
        && n.info() == pi, String.valueOf(n.getClass()));
    // unsafeSharingEnv shares references, fills post-construction, seals.
    long[] sws = new long[1];
    Object[] srs = new Object[1];
    byte[] sreps = new byte[] {Abi.REP_INT, Abi.REP_REF};
    Pap shared = Pap.unsafeSharingEnv(papInfo("sh/pap"), funInfo("sh", 2), sws, srs, sreps, 2);
    check("iso05.share-shape", shared instanceof Pap.N && shared.wordCount() == 1
        && shared.refCount() == 1, String.valueOf(shared.getClass()));
    sws[0] = 5L;
    srs[0] = k1;
    Pap.seal();
    check("iso05.share-fill", shared.wordAt(0) == 5L && shared.refAt(0) == k1, "?");
    // Undersaturated extension of a flat source stays flat: W1R1 + ref lands
    // in W1R2 via the flat-preserving adopt (wider/exotic shapes land in N).
    Object ext = Pap.ofW1R1(papInfo("b3/pap"), f3, 11L, k1, reps(2, 2), 2).applyRef(k2);
    check("iso05.flat-extend-w1r2", ext instanceof Pap.W1R2 && ((Pap) ext).wordCount() == 1
        && ((Pap) ext).refCount() == 2 && ((Pap) ext).refAt(1) == k2, String.valueOf(ext));
    // Saturating apply installs and returns Saturated.
    Object sat = Pap.ofW1(papInfo("b1/pap"), funInfo("b1", 1), 11L, reps(0, 1), 1).applyWord(22L);
    check("iso05.saturate", sat instanceof Pap.Saturated s && s.words().length == 2
        && s.words()[0] == 11L && s.words()[1] == 22L, String.valueOf(sat));
    // Validation parity with the retired constructors.
    boolean bad = false;
    try {
      Pap.ofW1(papInfo("b/pap"), funInfo("b", 1), 1L, new byte[] {Abi.REP_INT, Abi.REP_INT}, 1);
    } catch (IllegalArgumentException expected) {
      bad = true;
    }
    check("iso05.reps-length-validated", bad, "no throw");
  }

  // ------------------------------------------------------------ part 2 allocation

  private static void wideConSingleAlloc() throws Throwable {
    boolean compact = useCompactObjectHeaders();
    boolean coops = compressedOops();
    long header = compact ? 8L : (coops ? 12L : 16L);
    Info tag = Info.constructor("W05Manifest", 99, laneBytes(4, 4), laneReps(4, 4));
    byte[] companionBytes = WideConSubclass.emit("u/WideM$Con_w4r4", 4, 4);
    Loader loader = new Loader(Map.of("u/WideM$Con_w4r4", companionBytes));
    Class<?> companion = loader.load("u/WideM$Con_w4r4", "u/WideM");
    long shell = layoutSize(companion, header, coops);
    check("iso05.companion-64", !compact || shell == 64L, "shell=" + shell);
    Object k1 = new Object();
    Object k2 = new Object();
    Object k3 = new Object();
    Object k4 = new Object();
    // Allocation-free constructor handle: reflection would charge its own
    // varargs/boxing traffic to the measured loop.
    java.lang.invoke.MethodHandle ctorMH = java.lang.invoke.MethodHandles.publicLookup()
        .findConstructor(companion,
            java.lang.invoke.MethodType.methodType(void.class, Info.class, long.class, long.class,
                long.class, long.class, Object.class, Object.class, Object.class, Object.class));
    java.lang.invoke.MethodHandle newWide = ctorMH.asType(java.lang.invoke.MethodType.methodType(
        Con.class, Info.class, long.class, long.class, long.class, long.class, Object.class,
        Object.class, Object.class, Object.class));
    // Single-object allocation: bytes/op == the shell, no lane arrays.
    for (int round = 0; round < 3; round++) {
      Object[] warm = new Object[4096];
      for (int i = 0; i < warm.length; i++) {
        warm[i] = (Con) newWide.invokeExact(tag, 1L, 2L, 3L, 4L, k1, k2, k3, k4);
      }
    }
    int n = 200_000;
    Object[] sink = new Object[n];
    allocatedNow();
    long before = allocatedNow();
    for (int i = 0; i < n; i++) {
      sink[i] = (Con) newWide.invokeExact(tag, 1L, 2L, 3L, 4L, k1, k2, k3, k4);
    }
    long companionDelta = allocatedNow() - before;
    long csum = 0;
    for (int i = 0; i < n; i += 1024) {
      csum += System.identityHashCode(sink[i]);
    }
    check("iso05.alloc-companion-single", companionDelta == (long) n * shell,
        "delta=" + companionDelta + " expected=" + ((long) n * shell) + " chk=" + csum);
    // ConN baseline: shell + long[4] + Object[4] = 3 objects per node.
    for (int round = 0; round < 3; round++) {
      Object[] warm = new Object[4096];
      for (int i = 0; i < warm.length; i++) {
        warm[i] = Con.make(tag, new long[] {1L, 2L, 3L, 4L}, new Object[] {k1, k2, k3, k4});
      }
    }
    allocatedNow();
    before = allocatedNow();
    for (int i = 0; i < n; i++) {
      sink[i] = Con.make(tag, new long[] {1L, 2L, 3L, 4L}, new Object[] {k1, k2, k3, k4});
    }
    long conNDelta = allocatedNow() - before;
    csum = 0;
    for (int i = 0; i < n; i += 1024) {
      csum += System.identityHashCode(sink[i]);
    }
    AB_LINES.add("wide-con: companion bytes/op=" + (companionDelta / n) + " conN bytes/op="
        + (conNDelta / n));
    check("iso05.alloc-companion-wins", conNDelta > companionDelta,
        "conN=" + conNDelta + " companion=" + companionDelta);
    // Behavioral parity through the Con contract.
    Con c = (Con) newWide.invokeExact(tag, 11L, 22L, 33L, 44L, k1, k2, k3, k4);
    check("iso05.companion-contract", c.wordCount() == 4 && c.refCount() == 4 && c.word(0) == 11L
        && c.word(3) == 44L && c.ref(0) == k1 && c.ref(3) == k4, String.valueOf(c));
    boolean oob = false;
    try {
      c.word(4);
    } catch (IndexOutOfBoundsException expected) {
      oob = true;
    }
    check("iso05.companion-oob", oob, "no throw");
  }

  private static byte[] laneBytes(int words, int refs) {
    byte[] out = new byte[words + refs];
    for (int i = 0; i < words; i++) {
      out[i] = Abi.REP_INT;
    }
    for (int i = 0; i < refs; i++) {
      out[words + i] = Abi.REP_REF;
    }
    return out;
  }

  private static String[] laneReps(int words, int refs) {
    String[] out = new String[words + refs];
    for (int i = 0; i < words; i++) {
      out[i] = "int";
    }
    for (int i = 0; i < refs; i++) {
      out[words + i] = "lifted";
    }
    return out;
  }

  private static void settlePap() {
    Pap[] sink = new Pap[50_000];
    Info pi = papInfo("settle/pap");
    Info fi = funInfo("settle", 2);
    for (int i = 0; i < sink.length; i++) {
      sink[i] = Pap.ofW1(pi, fi, i, new byte[] {Abi.REP_INT}, 2);
    }
    long checksum = 0;
    for (int i = 0; i < sink.length; i += 1024) {
      checksum += System.identityHashCode(sink[i]);
    }
    if (checksum == 0x12345678L) {
      System.out.println("unreachable");
    }
  }

  private static void allocPapPin(String name, long perObject, PapMaker maker) {
    for (int round = 0; round < 3; round++) {
      Pap[] warm = new Pap[4096];
      for (int i = 0; i < warm.length; i++) {
        warm[i] = maker.make();
      }
    }
    int n = 200_000;
    Pap[] sink = new Pap[n];
    allocatedNow();
    long before = allocatedNow();
    for (int i = 0; i < n; i++) {
      sink[i] = maker.make();
    }
    long delta = allocatedNow() - before;
    long checksum = 0;
    for (int i = 0; i < n; i += 1024) {
      checksum += System.identityHashCode(sink[i]);
    }
    check(name, delta == (long) n * perObject,
        "delta=" + delta + " expected=" + ((long) n * perObject) + " chk=" + checksum);
  }

  // ------------------------------------------------------------ loader gate

  private static void loaderCompanionGate() throws Exception {
    byte[] good = WideConSubclass.emit("u/WideM$Con_w4r4", 4, 4);
    try {
      Loader.check("u/WideM$Con_w4r4", "u/WideM", good);
      check("iso05.loader-positive", true, "");
    } catch (Loader.Rejected r) {
      check("iso05.loader-positive", false, r.getMessage());
    }
    // The positive case also passes through the real define path.
    try {
      new Loader(Map.of("u/WideM$Con_w4r4", good)).load("u/WideM$Con_w4r4", "u/WideM");
      check("iso05.loader-define", true, "");
    } catch (Throwable t) {
      check("iso05.loader-define", false, String.valueOf(t));
    }
    expectRejected("iso05.loader-no-clinit", badCompanion("clinit"));
    expectRejected("iso05.loader-no-nonfinal", badCompanion("nonfinal"));
    expectRejected("iso05.loader-no-static", badCompanion("static"));
    expectRejected("iso05.loader-no-badcall", badCompanion("badcall"));
    expectRejected("iso05.loader-no-missing", badCompanion("missing"));
    expectRejected("iso05.loader-no-baddesc", badCompanion("baddesc"));
    expectRejected("iso05.loader-no-badfield", badCompanion("badfield"));
  }

  private static void expectRejected(String name, byte[] bytes) {
    try {
      Loader.check("u/WideM$Con_w4r4", "u/WideM", bytes);
      check(name, false, "admitted");
    } catch (Loader.Rejected expected) {
      check(name, true, expected.getMessage());
    } catch (Throwable t) {
      check(name, false, "wrong failure: " + t);
    }
  }

  /**
   * Minimal companion-shaped classes, each carrying exactly one sandbox
   * violation: a {@code <clinit>}, a non-final field, a static field, a
   * disallowed call, a missing accessor, a wrong {@code <init>} descriptor,
   * or a disallowed field type.
   */
  private static byte[] badCompanion(String kind) {
    ClassDesc self = ClassDesc.ofInternalName("u/WideM$Con_w4r4");
    ClassDesc con = ClassDesc.of("ghcjvm.rts.Con");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    ClassDesc obj = ConstantDescs.CD_Object;
    int ff = "nonfinal".equals(kind)
        ? ClassFile.ACC_PUBLIC
        : (ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL);
    int wf = "static".equals(kind)
        ? (ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC | ClassFile.ACC_FINAL)
        : (ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL);
    return ClassFile.of()
        .build(
            self,
            clb -> {
              clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
              clb.withSuperclass(con);
              for (int i = 0; i < 4; i++) {
                clb.withField("w" + i, ConstantDescs.CD_long, wf);
              }
              if ("badfield".equals(kind)) {
                clb.withField("x0", ConstantDescs.CD_int,
                    ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL);
              }
              for (int i = 0; i < 4; i++) {
                clb.withField("r" + i, obj, ff);
              }
              if ("clinit".equals(kind)) {
                clb.withMethodBody("<clinit>", MethodTypeDesc.of(ConstantDescs.CD_void),
                    ClassFile.ACC_STATIC, cob -> cob.return_());
              }
              List<ClassDesc> params = new ArrayList<>();
              params.add(info);
              for (int i = 0; i < 4; i++) {
                params.add(ConstantDescs.CD_long);
              }
              if ("badfield".equals(kind)) {
                params.add(ConstantDescs.CD_int);
              }
              for (int i = 0; i < 4; i++) {
                params.add(obj);
              }
              MethodTypeDesc initMt = "baddesc".equals(kind)
                  ? MethodTypeDesc.of(ConstantDescs.CD_void, info)
                  : MethodTypeDesc.of(ConstantDescs.CD_void, params.toArray(new ClassDesc[0]));
              clb.withMethodBody(
                  "<init>",
                  initMt,
                  ClassFile.ACC_PUBLIC,
                  cob -> {
                    cob.aload(0);
                    cob.aload(1);
                    cob.invokespecial(con, "<init>",
                        MethodTypeDesc.of(ConstantDescs.CD_void, info));
                    if (!"baddesc".equals(kind)) {
                      int slot = 2;
                      for (int i = 0; i < 4; i++) {
                        if ("static".equals(kind) && i == 0) {
                          // Leave the static field untouched: verifier-clean,
                          // so the field rule itself must fire.
                          slot += 2;
                          continue;
                        }
                        cob.aload(0);
                        cob.lload(slot);
                        cob.putfield(self, "w" + i, ConstantDescs.CD_long);
                        slot += 2;
                      }
                      if ("badfield".equals(kind)) {
                        cob.aload(0);
                        cob.iload(slot);
                        cob.putfield(self, "x0", ConstantDescs.CD_int);
                        slot += 1;
                      }
                      for (int i = 0; i < 4; i++) {
                        cob.aload(0);
                        cob.aload(slot);
                        cob.putfield(self, "r" + i, obj);
                        slot += 1;
                      }
                    }
                    cob.return_();
                  });
              clb.withMethodBody("wordCount", MethodTypeDesc.of(ConstantDescs.CD_int),
                  ClassFile.ACC_PUBLIC, cob -> {
                    cob.ldc(4);
                    cob.ireturn();
                  });
              clb.withMethodBody("refCount", MethodTypeDesc.of(ConstantDescs.CD_int),
                  ClassFile.ACC_PUBLIC, cob -> {
                    cob.ldc(4);
                    cob.ireturn();
                  });
              clb.withMethodBody("word",
                  MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_int),
                  ClassFile.ACC_PUBLIC, cob -> {
                    if ("badcall".equals(kind)) {
                      cob.aload(0);
                      cob.invokevirtual(con, "wordCount",
                          MethodTypeDesc.of(ConstantDescs.CD_int));
                      cob.pop();
                    }
                    cob.aload(0);
                    cob.getfield(self, "w0", ConstantDescs.CD_long);
                    cob.lreturn();
                  });
              if (!"missing".equals(kind)) {
                clb.withMethodBody("ref", MethodTypeDesc.of(obj, ConstantDescs.CD_int),
                    ClassFile.ACC_PUBLIC, cob -> {
                      cob.aload(0);
                      cob.getfield(self, "r0", obj);
                      cob.areturn();
                    });
              }
            });
  }

  // ------------------------------------------------------------ reachability

  private static final Info BOX_INFO =
      Info.constructor("WaveIso05Check.Box", 1, new byte[] {Abi.REP_REF});

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static Pap doneAct() {
    return Pap.ofFunction(
        Info.blockWithFormal(new DoneCode("iso05-act"), 0, Abi.FUNCTION, "iso05-act", 0, 0, 1, 0, 0));
  }

  private static final class DoneCode extends ghcjvm.rts.Code {
    final String name;

    DoneCode(String name) {
      this.name = name;
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return funInfo(name, 1);
    }
  }

  private static Fiber fresh() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static Fiber parkOn(MVar m) {
    Fiber f = fresh();
    f.next = ghcjvm.rts.ReEnter.frame();
    int st = m.take(f);
    if (st != Abi.BLOCK || f.state != ghcjvm.rts.FiberState.BLOCKED) {
      throw new AssertionError("park setup status=" + st + " state=" + f.state);
    }
    return f;
  }

  /**
   * GC reachability across every Pap shape and the wide companion: per-shape
   * trace-only probes (no registry interaction, so no cross-probe state),
   * one combined keep-alive probe (all roots in one pass with registered
   * weaks), and null-capture abort probes.
   */
  private static void weakReachability() throws Exception {
    Info f2 = funInfo("wr2", 2);
    Info f3 = funInfo("wr3", 3);
    Info f4 = funInfo("wr4", 4);
    Object a = box("a");
    Object b = box("b");
    Pap c0 = Pap.of0(papInfo("wr2/pap"), f2, 2);
    Pap r1 = Pap.ofR1(papInfo("wr2/pap"), f2, a, reps(1, 1), 2);
    Pap r2 = Pap.ofR2(papInfo("wr3x/pap"), funInfo("wr3x", 3), a, b, reps(3, 2), 3);
    Pap w1 = Pap.ofW1(papInfo("wr2/pap"), f2, 1L, reps(0, 1), 2);
    Pap w2 = Pap.ofW2(papInfo("wr3x/pap"), funInfo("wr3x", 3), 1L, 2L, reps(0, 2), 3);
    Pap w1r1 = Pap.ofW1R1(papInfo("wr3/pap"), f3, 1L, a, reps(2, 2), 3);
    Pap w1r2 = Pap.ofW1R2(papInfo("wr4/pap"), f4, 1L, a, b, reps(6, 3), 4);
    Pap w2r1 = Pap.ofW2R1(papInfo("wr4/pap"), f4, 1L, 2L, a, reps(3, 3), 4);
    Pap w2r2 = Pap.ofW2R2(papInfo("wr4/pap"), f4, 1L, 2L, a, b, reps(11, 4), 4);
    Pap n = Pap.ofN(papInfo("wrn/pap"), funInfo("wrn", 6), new long[] {1L, 2L, 3L},
        new Object[] {a, b},
        new byte[] {Abi.REP_INT, Abi.REP_INT, Abi.REP_INT, Abi.REP_REF, Abi.REP_REF}, 6);
    Info tag = Info.constructor("W05Manifest", 99, laneBytes(4, 4), laneReps(4, 4));
    Con companion = newCompanion(tag, new Object[] {a, b, box("c"), box("d")});
    probeTraceOnly("iso05.weak-c0", c0);
    probeTraceOnly("iso05.weak-r1", r1);
    probeTraceOnly("iso05.weak-r2", r2);
    probeTraceOnly("iso05.weak-w1", w1);
    probeTraceOnly("iso05.weak-w2", w2);
    probeTraceOnly("iso05.weak-w1r1", w1r1);
    probeTraceOnly("iso05.weak-w1r2", w1r2);
    probeTraceOnly("iso05.weak-w2r1", w2r1);
    probeTraceOnly("iso05.weak-w2r2", w2r2);
    probeTraceOnly("iso05.weak-n", n);
    probeTraceOnly("iso05.weak-widecon", companion);
    // Combined keep-alive: every root in one pass with registered weaks.
    probeKeepAlive("iso05.weak-keepalive",
        List.of(c0, r1, r2, w1, w2, w1r1, w1r2, w2r1, w2r2, n, companion), List.of(a, b));
    // Null captures abort the pass, flat and wide alike.
    probeNull("iso05.weak-null-r1",
        Pap.ofR1(papInfo("wrn/pap"), funInfo("wrn", 2), null, reps(1, 1), 2));
    Con badWide = newCompanion(tag, new Object[] {a, null, b, box("d")});
    probeNull("iso05.weak-null-widecon", badWide);
  }

  private static Con newCompanion(Info tag, Object[] refs) throws Exception {
    byte[] bytes = WideConSubclass.emit("u/WideM$Con_w4r4", 4, 4);
    Class<?> cls =
        new Loader(Map.of("u/WideM$Con_w4r4", bytes)).load("u/WideM$Con_w4r4", "u/WideM");
    var ctor = cls.getConstructor(Info.class, long.class, long.class, long.class, long.class,
        Object.class, Object.class, Object.class, Object.class);
    return (Con) ctor.newInstance(tag, 11L, 22L, 33L, 44L, refs[0], refs[1], refs[2], refs[3]);
  }

  private static void probeTraceOnly(String name, Object root) throws Exception {
    Fiber parked = parkOn(new MVar());
    RootSnapshot snap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(root)).build();
    WeakTrace.PassResult res = WeakTrace.runPass(parked, snap);
    check(name, !res.aborted && res.deaths == 0, "aborted=" + res.aborted + " deaths=" + res.deaths);
  }

  private static void probeKeepAlive(String name, List<Object> roots, List<Object> refs)
      throws Exception {
    Fiber mut = fresh();
    for (Object r : refs) {
      Weak.mk(mut, r, box("v"), doneAct());
    }
    Fiber parked = parkOn(new MVar());
    RootSnapshot snap =
        new RootSnapshot.Builder().addFiber(parked).statics(roots).build();
    WeakTrace.PassResult res = WeakTrace.runPass(parked, snap);
    check(name, !res.aborted && res.deaths == 0, "aborted=" + res.aborted + " deaths=" + res.deaths);
  }

  private static void probeNull(String name, Object root) throws Exception {
    Fiber parked = parkOn(new MVar());
    RootSnapshot snap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(root)).build();
    WeakTrace.PassResult res = WeakTrace.runPass(parked, snap);
    check(name, res.aborted && res.deaths == 0, "aborted=" + res.aborted + " deaths=" + res.deaths);
  }

  // ------------------------------------------------------------ end to end

  private static void codegenWideEndToEnd() throws Exception {
    String prev = System.getProperty("ghcjvm.codegen.wideConSubclasses");
    try {
      System.setProperty("ghcjvm.codegen.wideConSubclasses", "true");
      wideModuleLeg(true);
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.codegen.wideConSubclasses");
      } else {
        System.setProperty("ghcjvm.codegen.wideConSubclasses", prev);
      }
    }
    wideModuleLeg(false);
  }

  private static final List<String> WIDE_FIELDS =
      List.of("int", "int", "int", "int", "lifted", "lifted", "lifted", "lifted");

  private static void wideModuleLeg(boolean gateOn) throws Exception {
    String tag = gateOn ? "on" : "off";
    Map<String, Object> doc = wideDocument();
    String sysTmp = System.getProperty("java.io.tmpdir");
    if (sysTmp != null) {
      Files.createDirectories(Path.of(sysTmp));
    }
    Path work = Files.createTempDirectory("iso05-wide-" + tag + "-");
    Path path = work.resolve("W05Wide.json");
    Files.writeString(path, Json.render(doc), StandardCharsets.UTF_8);
    Map<String, byte[]> files;
    try {
      files = Main.compile(List.of(path));
    } catch (Throwable t) {
      check("iso05.codegen-" + tag + "-compiles", false, String.valueOf(t));
      return;
    }
    check("iso05.codegen-" + tag + "-compiles", true, "");
    String moduleInternal = "hs/main/W05Wide";
    String companionInternal = moduleInternal + "$Con_w4r4";
    boolean hasCompanion = files.containsKey(companionInternal + ".class");
    check("iso05.codegen-" + tag + "-companion", hasCompanion == gateOn,
        "keys=" + files.keySet());
    byte[] moduleBytes = files.get(moduleInternal + ".class");
    check("iso05.codegen-" + tag + "-module", moduleBytes != null, String.valueOf(files.keySet()));
    if (moduleBytes == null) {
      return;
    }
    // Loader verification (the strict companion rule when gated on).
    Map<String, byte[]> classesOnly = new LinkedHashMap<>();
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      if (e.getKey().endsWith(".class")) {
        classesOnly.put(
            e.getKey().substring(0, e.getKey().length() - ".class".length()), e.getValue());
      }
    }
    try {
      new Loader(classesOnly).verify(moduleInternal, moduleInternal);
      check("iso05.codegen-" + tag + "-verify-module", true, "");
    } catch (Throwable t) {
      check("iso05.codegen-" + tag + "-verify-module", false, String.valueOf(t));
    }
    if (gateOn && files.get(companionInternal + ".class") != null) {
      try {
        Loader.check(companionInternal, moduleInternal,
            files.get(companionInternal + ".class"));
        check("iso05.codegen-on-verify-companion", true, "");
      } catch (Throwable t) {
        check("iso05.codegen-on-verify-companion", false, String.valueOf(t));
      }
    }
    // Read path: the case over the wide con reads through Con virtuals when
    // gated on, Con$ConN short names when off.
    ReadCalls reads = readCalls(moduleBytes);
    if (gateOn) {
      check("iso05.codegen-on-read-virtual",
          reads.conRef >= 1 && reads.conNShort == 0, reads.toString());
      check("iso05.codegen-on-read-checkcast", reads.checkcastCon >= 1, reads.toString());
    } else {
      check("iso05.codegen-off-read-shorts", reads.conNShort >= 1, reads.toString());
    }
    // Link + run both entries.
    Info entry;
    Info getR0;
    try {
      Linker linker = new Linker(files);
      List<String> formals = new ArrayList<>(List.of("int", "int", "int", "int"));
      formals.addAll(List.of("lifted", "lifted", "lifted", "lifted"));
      entry = linker.link("W05Wide", "entry", 8, formals, List.of("lifted"));
      getR0 = linker.link("W05Wide", "getR0", 1, List.of("lifted"), List.of("lifted"));
    } catch (Throwable t) {
      check("iso05.codegen-" + tag + "-link", false, String.valueOf(t));
      return;
    }
    check("iso05.codegen-" + tag + "-link", true, "");
    Object o0 = new Object();
    Object o1 = new Object();
    Object o2 = new Object();
    Object o3 = new Object();
    RunOutcome built =
        runEntry(entry, new Object[] {o0, o1, o2, o3}, new long[] {11L, 22L, 33L, 44L});
    check("iso05.codegen-" + tag + "-build-done", built.status == Abi.DONE,
        "status=" + built.status);
    Object node = built.value;
    if (gateOn) {
      boolean shape = node != null && node.getClass().getName().contains("$Con_w4r4")
          && node instanceof Con c && c.wordCount() == 4 && c.refCount() == 4 && c.word(3) == 44L
          && c.ref(0) == o0 && c.ref(3) == o3;
      check("iso05.codegen-on-build-companion", shape, String.valueOf(node));
    } else {
      boolean shape = node instanceof Con.ConN c && c.wordCount() == 4 && c.refCount() == 4
          && c.word(3) == 44L && c.ref(0) == o0 && c.ref(3) == o3;
      check("iso05.codegen-off-build-conn", shape, String.valueOf(node));
    }
    if (node == null) {
      return;
    }
    RunOutcome read = runEntry(getR0, new Object[] {node}, new long[0]);
    check("iso05.codegen-" + tag + "-read-r0",
        read.status == Abi.DONE && read.value == o0,
        "status=" + read.status + " value=" + read.value);
  }

  private static final class ReadCalls {
    int conRef;
    int conWord;
    int conNShort;
    int checkcastCon;

    @Override
    public String toString() {
      return "conRef=" + conRef + " conWord=" + conWord + " conNShort=" + conNShort
          + " checkcastCon=" + checkcastCon;
    }
  }

  private static ReadCalls readCalls(byte[] bytes) throws Exception {
    ReadCalls out = new ReadCalls();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      var code = m.code().orElse(null);
      if (code == null) {
        continue;
      }
      for (var el : code.elementList()) {
        if (el instanceof InvokeInstruction ii) {
          String owner = ii.method().owner().asInternalName();
          String name = ii.method().name().stringValue();
          if (owner.equals("ghcjvm/rts/Con") && name.equals("ref")) {
            out.conRef++;
          } else if (owner.equals("ghcjvm/rts/Con") && name.equals("word")) {
            out.conWord++;
          } else if (owner.equals("ghcjvm/rts/Con$ConN") && (name.equals("r") || name.equals("w"))) {
            out.conNShort++;
          }
        } else if (el instanceof java.lang.classfile.instruction.TypeCheckInstruction tc) {
          if (tc.opcode() == Opcode.CHECKCAST
              && tc.type().asInternalName().equals("ghcjvm/rts/Con")) {
            out.checkcastCon++;
          }
        }
      }
    }
    return out;
  }

  private record RunOutcome(Object value, Fiber fiber, int status) {}

  private static RunOutcome runEntry(Info entry, Object[] refs, long[] words) {
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.pushInfo(Stop.frame(0, 1));
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    f.next = entry;
    int status = Dispatcher.run(f);
    return new RunOutcome(f.r[0], f, status);
  }

  // ------------------------------------------------------------ doc harness

  private static Map<String, Object> lid(String name) {
    return Map.of("entity", "binding", "ns", "v", "name", name, "ord", 0);
  }

  private static Map<String, Object> gid(String module, String entity, String ns, String name) {
    return Map.of("entity", entity, "unit", "main", "module", module, "ns", ns, "name", name);
  }

  private static Map<String, Object> var(String name) {
    return Map.of("var", lid(name));
  }

  /** A bare variable in expression position is an empty application. */
  private static Map<String, Object> varE(String name) {
    return Map.of("e", "app", "fun", lid(name), "args", List.of());
  }

  private static Map<String, Object> kone(String module, String name, List<?> args) {
    return Map.of("e", "con", "con", gid(module, "constructor", "d", name), "args", args,
        "arg_reps", List.of());
  }

  private static Map<String, Object> formal(String name, List<String> reps) {
    return Map.of("id", lid(name), "reps", reps);
  }

  private static Map<String, Object> closure(
      String update, List<?> formals, Object body, List<String> results) {
    Map<String, Object> rhs = new LinkedHashMap<>();
    rhs.put("kind", "closure");
    rhs.put("update", update);
    rhs.put("ccs", "dont-care");
    rhs.put("args", formals);
    rhs.put("free", List.of());
    rhs.put("body", body);
    rhs.put("type_reps", results);
    return rhs;
  }

  private static Map<String, Object> topBind(
      String module, String name, List<?> formals, Object body, List<String> results) {
    return Map.of("kind", "bind", "rec", false, "binds",
        List.of(Map.of("binder",
            Map.of("id", gid(module, "binding", "v", name), "reps", List.of("lifted"),
                "exported", true),
            "rhs", closure("reentrant", formals, body, results))));
  }

  private static Map<String, Object> docConstructor(String module, String name, List<String> fields) {
    Map<String, Object> con = new LinkedHashMap<>();
    con.put("id", gid(module, "constructor", "d", name));
    con.put("tycon", gid(module, "tycon", "t", name + "Type"));
    con.put("tag", 1);
    con.put("rep_arity", fields.size());
    con.put("field_reps", fields);
    return con;
  }

  private static Map<String, Object> wideDocument() {
    String module = "W05Wide";
    List<Object> formals = new ArrayList<>();
    List<Object> args = new ArrayList<>();
    for (int i = 0; i < 4; i++) {
      formals.add(formal("w" + i, List.of("int")));
      args.add(var("w" + i));
    }
    for (int i = 0; i < 4; i++) {
      formals.add(formal("r" + i, List.of("lifted")));
      args.add(var("r" + i));
    }
    Object build = kone(module, "MkW", args);
    // Reader: case on the wide con, bind all 8 lanes, return the first ref.
    List<Object> binders = new ArrayList<>();
    for (int i = 0; i < 4; i++) {
      binders.add(Map.of("id", lid("bw" + i), "reps", List.of("int")));
    }
    for (int i = 0; i < 4; i++) {
      binders.add(Map.of("id", lid("br" + i), "reps", List.of("lifted")));
    }
    Map<String, Object> dataHead =
        Map.of("c", "data", "con", gid(module, "constructor", "d", "MkW"));
    Object read = Map.of("e", "case", "scrut", varE("c"),
        "binder", Map.of("id", lid("caseValue"), "reps", List.of("lifted")),
        "alt_type", Map.of("t", "alg", "tycon", gid(module, "tycon", "t", "MkWType")),
        "alts", List.of(Map.of("con", dataHead, "binders", binders, "rhs", varE("br0"))));
    List<Object> bindings = List.of(
        topBind(module, "entry", formals, build, List.of("lifted")),
        topBind(module, "getR0", List.of(formal("c", List.of("lifted"))), read,
            List.of("lifted")));
    List<Object> tycons = List.of(Map.of("id", gid(module, "tycon", "t", "MkWType"),
        "constructors", List.of(Map.of("id", gid(module, "constructor", "d", "MkW"), "tag", 1))));
    return Map.ofEntries(Map.entry("format", "jstg"), Map.entry("version", "2.0-draft"),
        Map.entry("module", Map.of("unit", "main", "name", module)),
        Map.entry("producer", Map.of("ghc", "9.14", "frontend", "wave-iso05-check")),
        Map.entry("profile",
            Map.of("profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14",
                "jstg_abi", "jstg-2.0-draft", "machine_model", "jvm64", "word_bits", 64)),
        Map.entry("interface",
            Map.of("hash", "cccccccccccccccccccccccccccccccc", "imports", List.of())),
        Map.entry("opt", "-O0"), Map.entry("opt_flags", List.of()),
        Map.entry("requires", List.of()), Map.entry("bindings", bindings),
        Map.entry("constructors", List.of(docConstructor(module, "MkW", WIDE_FIELDS))),
        Map.entry("tycons", tycons), Map.entry("externals", List.of()));
  }

  // ------------------------------------------------------------ A/B numbers

  private static void abBenchmarks() throws Throwable {
    Info f1 = funInfo("ab1", 1);
    Info f3 = funInfo("ab3", 3);
    Info pi = papInfo("ab/pap");
    byte[] r1 = reps(0, 1);
    // pap-exact: saturating word apply, flat vs array-backed source.
    Pap flatExact = Pap.ofW1(pi, f1, 11L, r1, 1);
    Pap nExact = Pap.ofN(pi, f1, new long[] {11L}, new Object[0], new byte[] {Abi.REP_INT}, 1);
    abLeg("pap-exact", () -> flatExact.applyWord(22L), () -> nExact.applyWord(22L), 200_000);
    // pap-under: undersaturated word apply, flat vs array-backed source.
    Pap flatUnder = Pap.ofW2R2(pi, f3, 11L, 22L, new Object(), new Object(), reps(11, 4), 3);
    Pap nUnder = Pap.ofN(pi, f3, new long[] {11L, 22L}, new Object[] {new Object(), new Object()},
        reps(11, 4), 3);
    abLeg("pap-under", () -> flatUnder.applyWord(33L), () -> nUnder.applyWord(33L), 200_000);
    // higher-order-pap: a Pap captured as a reference, then extended.
    Pap inner = Pap.ofW1(pi, funInfo("ab-in", 1), 5L, r1, 1);
    Pap flatHigher = Pap.ofR1(pi, f1, inner, reps(1, 1), 1);
    Pap nHigher =
        Pap.ofN(pi, f1, new long[0], new Object[] {inner}, new byte[] {Abi.REP_REF}, 1);
    abLeg("higher-order-pap", () -> flatHigher.applyRef(new Object()),
        () -> nHigher.applyRef(new Object()), 200_000);
    // wide-ast: construct + traverse a W4R4 node, companion vs ConN.
    // The companion handle is an asType'd invokeExact: reflection would
    // charge its own traffic to the measured loop.
    Info tag = Info.constructor("W05Manifest", 99, laneBytes(4, 4), laneReps(4, 4));
    Object[] refs = new Object[] {new Object(), new Object(), new Object(), new Object()};
    Class<?> wideCls = new Loader(
        Map.of("u/WideM$Con_w4r4", WideConSubclass.emit("u/WideM$Con_w4r4", 4, 4)))
        .load("u/WideM$Con_w4r4", "u/WideM");
    java.lang.invoke.MethodHandle wideMh = java.lang.invoke.MethodHandles.publicLookup()
        .findConstructor(wideCls,
            java.lang.invoke.MethodType.methodType(void.class, Info.class, long.class, long.class,
                long.class, long.class, Object.class, Object.class, Object.class, Object.class))
        .asType(java.lang.invoke.MethodType.methodType(Con.class, Info.class, long.class,
            long.class, long.class, long.class, Object.class, Object.class, Object.class,
            Object.class));
    abLeg("wide-ast", () -> {
      try {
        Con c = (Con) wideMh.invokeExact(tag, 11L, 22L, 33L, 44L, refs[0], refs[1], refs[2], refs[3]);
        long sum = c.word(0) + c.word(1) + c.word(2) + c.word(3);
        return c.ref(0) == refs[0] && sum == 110L ? c : null;
      } catch (Throwable t) {
        throw new RuntimeException(t);
      }
    }, () -> {
      Con c = Con.make(tag, new long[] {11L, 22L, 33L, 44L}, refs.clone());
      long sum = c.word(0) + c.word(1) + c.word(2) + c.word(3);
      return c.ref(0) == refs[0] && sum == 110L ? c : null;
    }, 100_000);
  }

  private interface Thunk {
    Object run();
  }

  private static void abLeg(String name, Thunk a, Thunk b, int n) {
    for (int round = 0; round < 5; round++) {
      for (int i = 0; i < 10_000; i++) {
        a.run();
        b.run();
      }
    }
    long t0 = System.nanoTime();
    allocatedNow();
    long m0 = allocatedNow();
    Object sink = null;
    for (int i = 0; i < n; i++) {
      sink = a.run();
    }
    long ma = allocatedNow() - m0;
    long ta = System.nanoTime() - t0;
    if (sink == null && n == -1) {
      System.out.println("unreachable");
    }
    t0 = System.nanoTime();
    allocatedNow();
    m0 = allocatedNow();
    for (int i = 0; i < n; i++) {
      sink = b.run();
    }
    long mb = allocatedNow() - m0;
    long tb = System.nanoTime() - t0;
    if (sink == null && n == -1) {
      System.out.println("unreachable");
    }
    AB_LINES.add(name + ": flat/companion ns/op=" + (ta / n) + " bytes/op=" + (ma / n)
        + " | array/conN ns/op=" + (tb / n) + " bytes/op=" + (mb / n));
    check("iso05.ab-" + name + "-runs", ta > 0 && tb > 0 && ma >= 0 && mb >= 0,
        "ta=" + ta + " tb=" + tb + " ma=" + ma + " mb=" + mb);
  }
}
