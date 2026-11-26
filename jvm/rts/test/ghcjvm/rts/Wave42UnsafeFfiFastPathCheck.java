// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.DataInputStream;
import java.io.InputStream;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * Lane 5E {@code WO-RTS-FFI-UNSAFE-DIRECT}: {@code ccall unsafe} pre-bound
 * {@code critical(false)} fast path plus ForeignPtr fast-path install/drain
 * (Track #7 {@code jvm-performance}, INV-FFI-001/002, INV-QUAL-007).
 *
 * <p>Complete {@code +} / {@code -} / regression triad over {@link
 * UnsafeFfiFastPath}:
 *
 * <ul>
 *   <li>{@code +}: allowlisted shapes are eligible, pre-bound handles agree
 *       with the {@link MallocOps} boxed plan path and the Java reference,
 *       {@link MallocOps#checkPostCall} still delivers post-call, and the
 *       ForeignPtr fast install accumulates LIFO with a drain-once
 *       idempotent drain.</li>
 *   <li>{@code -}: unallowlisted, missing, dynamic, wrapper, non-unsafe, and
 *       pointer-lane shapes fail closed (never eligible, never linked), and
 *       ForeignPtr shape doubts decline with {@link
 *       ForeignPtrOps#FALLBACK}.</li>
 *   <li>regression: a substring allowlist would admit {@code
 *       abs_extra_callback} and a safety-agnostic gate would admit {@code
 *       safe} {@code abs}; both stay refused here (failing-first before the
 *       exact-match gate).</li>
 * </ul>
 *
 * <p>Run with {@code --enable-native-access=ALL-UNNAMED} like the other RTS
 * FFI checks. Output contract: every line printed by {@link #run} starts
 * with {@code ok } on success; a failure prints {@code FAIL ...} and {@link
 * #run} returns nonzero.
 */
@SuppressWarnings("restricted")
public final class Wave42UnsafeFfiFastPathCheck {
  private Wave42UnsafeFfiFastPathCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + (ok ? "" : ": " + detail)));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  /** Runs every section; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    passed = 0;
    try {
      positiveEligible();
    } catch (Throwable t) {
      check("unsafe5e-pos-ran", false, t.toString());
    }
    try {
      positiveAgreesBoxed();
    } catch (Throwable t) {
      check("unsafe5e-agree-ran", false, t.toString());
    }
    try {
      positivePostCallParity();
    } catch (Throwable t) {
      check("unsafe5e-postcall-ran", false, t.toString());
    }
    try {
      positiveForeignPtrInstallAndDrain();
    } catch (Throwable t) {
      check("unsafe5e-fptr-ran", false, t.toString());
    }
    try {
      negativeRefusals();
    } catch (Throwable t) {
      check("unsafe5e-neg-ran", false, t.toString());
    }
    try {
      negativeMissingSymbol();
    } catch (Throwable t) {
      check("unsafe5e-missing-ran", false, t.toString());
    }
    try {
      negativeForeignPtrRefusals();
    } catch (Throwable t) {
      check("unsafe5e-fptrneg-ran", false, t.toString());
    }
    try {
      regressionSubstringBypass();
    } catch (Throwable t) {
      check("unsafe5e-regsub-ran", false, t.toString());
    }
    try {
      regressionSafeDowngrade();
    } catch (Throwable t) {
      check("unsafe5e-regsafe-ran", false, t.toString());
    }
    try {
      checkBytecodeBudgets();
    } catch (Throwable t) {
      check("unsafe5e-budget-ran", false, t.toString());
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println("wave42-unsafe-ffi-fast-path-cases " + passed);
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  // ---------------------------------------------------------- (+) eligible shapes

  private static void positiveEligible() {
    check("unsafe5e-elig-abs",
        UnsafeFfiFastPath.isUnsafeFastEligible("abs", "int32->int32", "unsafe", false, false),
        "abs not eligible");
    check("unsafe5e-elig-labs",
        UnsafeFfiFastPath.isUnsafeFastEligible("labs", "int64->int64", "unsafe", false, false),
        "labs not eligible");
    check("unsafe5e-elig-llabs",
        UnsafeFfiFastPath.isUnsafeFastEligible("llabs", "int64->int64", "unsafe", false, false),
        "llabs not eligible");
    check("unsafe5e-elig-fabs",
        UnsafeFfiFastPath.isUnsafeFastEligible("fabs", "double->double", "unsafe", false, false),
        "fabs not eligible");
    check("unsafe5e-prebound-abs",
        UnsafeFfiFastPath.preboundHandle("abs") != null, "abs handle null");
    check("unsafe5e-prebound-labs",
        UnsafeFfiFastPath.preboundHandle("labs") != null, "labs handle null");
    check("unsafe5e-prebound-llabs",
        UnsafeFfiFastPath.preboundHandle("llabs") != null, "llabs handle null");
    check("unsafe5e-prebound-fabs",
        UnsafeFfiFastPath.preboundHandle("fabs") != null, "fabs handle null");
    check("unsafe5e-prebound-type-abs",
        java.lang.invoke.MethodType.methodType(int.class, int.class)
            .equals(UnsafeFfiFastPath.preboundType("abs")),
        "abs type=" + UnsafeFfiFastPath.preboundType("abs"));
    check("unsafe5e-prebound-type-fabs",
        java.lang.invoke.MethodType.methodType(double.class, double.class)
            .equals(UnsafeFfiFastPath.preboundType("fabs")),
        "fabs type=" + UnsafeFfiFastPath.preboundType("fabs"));
  }

  private static long boxed(String symbol, String sig, Object[] args) {
    Object res = MallocOps.invokeForeign(symbol, sig, args);
    if (res == null) {
      return 0L;
    }
    return ((Number) res).longValue();
  }

  private static void positiveAgreesBoxed() {
    long hitsBefore = UnsafeFfiFastPath.fastHits();
    int absFast = UnsafeFfiFastPath.absFast(-12345);
    long absBoxed = boxed("abs", "int32->int32", new Object[] {-12345L});
    check("unsafe5e-agree-abs",
        absFast == 12345 && absBoxed == 12345L, "fast=" + absFast + " boxed=" + absBoxed);
    long labsFast = UnsafeFfiFastPath.labsFast(-9876543210L);
    long labsBoxed = boxed("labs", "int64->int64", new Object[] {-9876543210L});
    check("unsafe5e-agree-labs",
        labsFast == 9876543210L && labsBoxed == 9876543210L,
        "fast=" + labsFast + " boxed=" + labsBoxed);
    long llabsFast = UnsafeFfiFastPath.llabsFast(-7777777777L);
    long llabsBoxed = boxed("llabs", "int64->int64", new Object[] {-7777777777L});
    check("unsafe5e-agree-llabs",
        llabsFast == 7777777777L && llabsBoxed == 7777777777L,
        "fast=" + llabsFast + " boxed=" + llabsBoxed);
    double fabsFast = UnsafeFfiFastPath.fabsFast(-2.5);
    // Boxed-path double convention (convertArgForRep/convertResultForRep):
    // args and results ride as raw IEEE long bits.
    Object fabsBoxed = MallocOps.invokeForeign(
        "fabs", "double->double", new Object[] {Double.doubleToRawLongBits(-2.5)});
    double fabsBoxedD =
        fabsBoxed == null ? Double.NaN : Double.longBitsToDouble(((Number) fabsBoxed).longValue());
    check("unsafe5e-agree-fabs",
        fabsFast == 2.5 && fabsBoxedD == 2.5, "fast=" + fabsFast + " boxed=" + fabsBoxed);
    check("unsafe5e-hits-bump",
        UnsafeFfiFastPath.fastHits() == hitsBefore + 4,
        "hits=" + UnsafeFfiFastPath.fastHits() + " before=" + hitsBefore);
  }

  private static void positivePostCallParity() {
    Fiber fresh = freshFiber();
    check("unsafe5e-postcall-quiet",
        UnsafeFfiFastPath.absFast(-7) == 7 && MallocOps.checkPostCall(fresh) == 0,
        "quiet fiber did not clear");
    Fiber raised = freshFiber();
    raised.raised = new HsException(HsException.USER, "unsafe5e-probe");
    UnsafeFfiFastPath.labsFast(-9L);
    check("unsafe5e-postcall-raise",
        MallocOps.checkPostCall(raised) == Abi.RAISE, "raised fiber not delivered");
    // Masking is untouched by the leaf: the caller's mask word survives the call.
    Fiber masked = freshFiber();
    masked.mask = Abi.MASKED_UNINTERRUPTIBLE;
    UnsafeFfiFastPath.fabsFast(-1.25);
    check("unsafe5e-postcall-mask",
        masked.mask == Abi.MASKED_UNINTERRUPTIBLE && MallocOps.checkPostCall(masked) == 0,
        "mask=" + masked.mask);
  }

  // ---------------------------------------------------------- (+) ForeignPtr fast install/drain

  private static final Info PLAIN_INFO =
      Info.constructor("<test-PlainForeignPtr>", 3, new byte[] {Abi.REP_REF});
  private static final Info MALLOC_INFO =
      Info.constructor("<test-MallocPtr>", 4, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info HASK_INFO =
      Info.constructor("<test-HaskellFinalizers>", 5, new byte[] {Abi.REP_REF});
  private static final Info NOFIN_INFO = Info.constructor("<test-NoFinalizers>", 6, new byte[0]);
  private static final Info CFIN_INFO =
      Info.constructor("<test-CFinalizers>", 7, new byte[] {Abi.REP_REF});
  private static final Info CONS_INFO =
      Info.constructor("<test-:>", 8, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info FP_INFO =
      Info.constructor("<test-ForeignPtr>", 9, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info IHASH_INFO = Info.constructor("<test-I#>", 10, new byte[] {Abi.REP_REF});
  private static final Info UNIT_INFO = Info.constructor("<test-()>", 11, new byte[0]);
  private static final Info NIL_INFO = Info.constructor("<test-[]>", 12, new byte[0]);

  private static final Con NIL = new Con.C0(NIL_INFO);
  private static final Con NOFIN = new Con.C0(NOFIN_INFO);
  private static final Con UNIT = new Con.C0(UNIT_INFO);

  private static Fiber freshFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static final class LogAction extends Code {
    final List<Integer> log;
    final int id;
    final Info fun =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "<test-log-action>", 0, 0, 1, 0, 0);

    LogAction(List<Integer> log, int id) {
      this.log = log;
      this.id = id;
    }

    Pap pap() {
      return Pap.ofFunction(fun);
    }

    @Override
    public int run(int label, Fiber f) {
      log.add(id);
      f.r[0] = UNIT;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return label == 0 ? fun : null;
    }
  }

  private static int addConcFast(Fiber f, Object contents, Object fin) {
    return UnsafeFfiFastPath.addConcFinalizerFast(
        f, contents, fin, FP_INFO, PLAIN_INFO, MALLOC_INFO, HASK_INFO, NOFIN_INFO, CFIN_INFO,
        CONS_INFO, NIL, UNIT, NOFIN);
  }

  private static List<Object> readFinList(Object cell) {
    List<Object> out = new ArrayList<>();
    if (!(cell instanceof Con.R1 r1) || r1.r0 == null) {
      return out;
    }
    Object list = r1.r0;
    while (list != NIL) {
      if (!(list instanceof Con.R2 c)) {
        return out;
      }
      out.add(c.r0);
      list = c.r1;
    }
    return out;
  }

  private static void positiveForeignPtrInstallAndDrain() {
    UnsafeFfiFastPath.resetForeignPtrCountersForTest();
    List<Integer> log = new ArrayList<>();
    Fiber f = freshFiber();
    MutVar mv = new MutVar(NOFIN);
    Con contents = new Con.R1(PLAIN_INFO, mv);
    LogAction a1 = new LogAction(log, 1);
    LogAction a2 = new LogAction(log, 2);
    LogAction a3 = new LogAction(log, 3);
    check("unsafe5e-fptr-install-1", addConcFast(f, contents, a1.pap()) == Abi.RETURN, "status");
    check("unsafe5e-fptr-install-2", addConcFast(f, contents, a2.pap()) == Abi.RETURN, "status");
    check("unsafe5e-fptr-install-3", addConcFast(f, contents, a3.pap()) == Abi.RETURN, "status");
    // MallocPtr branch installs through the same fast counter.
    MutVar mv2 = new MutVar(NOFIN);
    Object key = new Con.W1(IHASH_INFO, 0x1234L);
    Con mallocContents = new Con.R2(MALLOC_INFO, key, mv2);
    check("unsafe5e-fptr-install-malloc",
        addConcFast(f, mallocContents, a1.pap()) == Abi.RETURN, "status");
    check("unsafe5e-fptr-hits",
        UnsafeFfiFastPath.foreignPtrFastHits() == 4
            && UnsafeFfiFastPath.foreignPtrFastMisses() == 0,
        "hits=" + UnsafeFfiFastPath.foreignPtrFastHits()
            + " misses=" + UnsafeFfiFastPath.foreignPtrFastMisses());
    ForeignPtrOps.DrainEnv env =
        new ForeignPtrOps.DrainEnv(HASK_INFO, NOFIN_INFO, CFIN_INFO, NIL, UNIT, NOFIN);
    int st = runDrain(freshFiber(), env, mv);
    check("unsafe5e-fptr-drain", st == Abi.DONE, "status=" + st);
    check("unsafe5e-fptr-drain-lifo", log.equals(List.of(3, 2, 1)), "log=" + log);
    check("unsafe5e-fptr-drain-swaps", mv.read() == NOFIN, "cell=" + mv.read());
    int st2 = runDrain(freshFiber(), env, mv);
    check("unsafe5e-fptr-drain-idempotent",
        st2 == Abi.DONE && log.equals(List.of(3, 2, 1)), "log=" + log);
  }

  private static Pap drainPap(ForeignPtrOps.DrainEnv env, MutVar mv) {
    return Pap.ofR2(
        ForeignPtrOps.DRAIN_PAP_DESC,
        ForeignPtrOps.DRAIN_FUN,
        env,
        mv,
        new byte[] {Abi.REP_REF, Abi.REP_REF},
        1);
  }

  private static int runDrain(Fiber f, ForeignPtrOps.DrainEnv env, MutVar mv) {
    Pap drain = drainPap(env, mv);
    int first = Apply.applyVoid(f, drain);
    if (first != Abi.RETURN && first != Abi.ENTER && first != Abi.CONTINUE) {
      return first;
    }
    return Dispatcher.run(f);
  }

  // ---------------------------------------------------------- (-) fail-closed refusals

  private static void negativeRefusals() {
    String[] denied = {
      "printf", "fprintf", "malloc", "free", "calloc", "realloc", "memcpy", "memmove", "memset",
      "memcmp", "strlen", "strcmp", "read", "write", "open", "close", "sleep", "qsort", "socket",
      "bench_call_cb", "bench_transform", "fork", "execve", "kill", "abort", "exit"
    };
    boolean allDenied = true;
    StringBuilder bad = new StringBuilder();
    for (String s : denied) {
      if (UnsafeFfiFastPath.isUnsafeFastEligible(s, "int32->int32", "unsafe", false, false)
          || UnsafeFfiFastPath.isUnsafeFastEligible(s, "int64->int64", "unsafe", false, false)
          || UnsafeFfiFastPath.isUnsafeFastEligible(s, "double->double", "unsafe", false, false)
          || UnsafeFfiFastPath.preboundHandle(s) != null) {
        allDenied = false;
        bad.append(s).append(',');
      }
    }
    check("unsafe5e-neg-denied", allDenied, bad.toString());
    check("unsafe5e-neg-dynamic",
        !UnsafeFfiFastPath.isUnsafeFastEligible("abs", SIG_ABS, "unsafe", true, false),
        "dynamic abs eligible");
    check("unsafe5e-neg-wrapper",
        !UnsafeFfiFastPath.isUnsafeFastEligible("abs", SIG_ABS, "unsafe", false, true),
        "wrapper abs eligible");
    check("unsafe5e-neg-safe",
        !UnsafeFfiFastPath.isUnsafeFastEligible("abs", SIG_ABS, "safe", false, false),
        "safe abs eligible");
    check("unsafe5e-neg-interruptible",
        !UnsafeFfiFastPath.isUnsafeFastEligible("abs", SIG_ABS, "interruptible", false, false),
        "interruptible abs eligible");
    check("unsafe5e-neg-ptr-sig",
        !UnsafeFfiFastPath.isUnsafeFastEligible("abs", "addr->int32", "unsafe", false, false),
        "pointer lane eligible");
    check("unsafe5e-neg-wrong-sig",
        !UnsafeFfiFastPath.isUnsafeFastEligible("abs", "int64->int64", "unsafe", false, false),
        "wrong sig eligible");
    check("unsafe5e-neg-null",
        !UnsafeFfiFastPath.isUnsafeFastEligible(null, SIG_ABS, "unsafe", false, false)
            && !UnsafeFfiFastPath.isUnsafeFastEligible("abs", null, "unsafe", false, false)
            && !UnsafeFfiFastPath.isUnsafeFastEligible("abs", SIG_ABS, null, false, false),
        "null eligible");
    check("unsafe5e-neg-empty",
        !UnsafeFfiFastPath.isUnsafeFastEligible("", SIG_ABS, "unsafe", false, false),
        "empty eligible");
  }

  private static final String SIG_ABS = "int32->int32";

  private static void negativeMissingSymbol() {
    String missing = "wo5e_no_such_symbol_xyz";
    check("unsafe5e-missing-ineligible",
        !UnsafeFfiFastPath.isUnsafeFastEligible(missing, SIG_ABS, "unsafe", false, false),
        "missing eligible");
    check("unsafe5e-missing-no-handle",
        UnsafeFfiFastPath.preboundHandle(missing) == null
            && UnsafeFfiFastPath.preboundType(missing) == null,
        "missing linked");
    check("unsafe5e-missing-no-plan",
        MallocOps.resolveDowncallPlan(missing, SIG_ABS) == null, "missing resolved");
  }

  private static void negativeForeignPtrRefusals() {
    long missesBefore = UnsafeFfiFastPath.foreignPtrFastMisses();
    Fiber f = freshFiber();
    Object fin = new Con.W1(IHASH_INFO, 1);
    check("unsafe5e-fptrneg-noncon",
        addConcFast(f, new Con.W1(IHASH_INFO, 5), fin) == ForeignPtrOps.FALLBACK, "answered");
    check("unsafe5e-fptrneg-wronginfo",
        addConcFast(f, new Con.R1(FP_INFO, new Con.W1(IHASH_INFO, 6)), fin)
            == ForeignPtrOps.FALLBACK,
        "answered");
    MutVar thunkCell = new MutVar(UNIT);
    thunkCell.write(Thunk.ofRef2(MutVar.AtomicApply.APP_INFO, UNIT, UNIT));
    check("unsafe5e-fptrneg-thunk",
        addConcFast(f, new Con.R1(PLAIN_INFO, thunkCell), fin) == ForeignPtrOps.FALLBACK,
        "answered");
    MutVar cfinCell = new MutVar(new Con.R1(CFIN_INFO, UNIT));
    check("unsafe5e-fptrneg-cfinalizers",
        addConcFast(f, new Con.R1(PLAIN_INFO, cfinCell), fin) == ForeignPtrOps.FALLBACK,
        "answered");
    check("unsafe5e-fptrneg-misses",
        UnsafeFfiFastPath.foreignPtrFastMisses() == missesBefore + 4,
        "misses=" + UnsafeFfiFastPath.foreignPtrFastMisses());
  }

  // ---------------------------------------------------------- regression (defect triad)

  /**
   * A substring allowlist ({@code symbol.contains("abs")}) admits {@code
   * abs_extra_callback}: a callback-taking symbol on the {@code critical}
   * path, which crashes HotSpot. The exact-match gate refuses it. Failing
   * first before the fix, passing after.
   */
  private static void regressionSubstringBypass() {
    String[] bypasses = {"abs_extra_callback", "myfabs_hook", "labs_wrapper", "fabs_upcall"};
    boolean allRefused = true;
    StringBuilder bad = new StringBuilder();
    for (String s : bypasses) {
      if (UnsafeFfiFastPath.isUnsafeFastEligible(s, "int32->int32", "unsafe", false, false)
          || UnsafeFfiFastPath.isUnsafeFastEligible(s, "int64->int64", "unsafe", false, false)
          || UnsafeFfiFastPath.isUnsafeFastEligible(s, "double->double", "unsafe", false, false)
          || UnsafeFfiFastPath.preboundHandle(s) != null) {
        allRefused = false;
        bad.append(s).append(',');
      }
    }
    check("unsafe5e-reg-substring", allRefused, bad.toString());
  }

  /**
   * A safety-agnostic gate lowers {@code safe abs} onto the unsafe leaf,
   * dropping the scheduler coordination its masking contract requires
   * (INV-FFI-002). The gate keys on {@code "unsafe"} exactly.
   */
  private static void regressionSafeDowngrade() {
    check("unsafe5e-reg-safe-abs",
        !UnsafeFfiFastPath.isUnsafeFastEligible("abs", SIG_ABS, "safe", false, false),
        "safe abs admitted");
    check("unsafe5e-reg-interruptible-fabs",
        !UnsafeFfiFastPath.isUnsafeFastEligible("fabs", "double->double", "interruptible", false,
            false),
        "interruptible fabs admitted");
  }

  // ---------------------------------------------------------- bytecode budgets

  private static void checkBytecodeBudgets() {
    Map<String, Integer> lens;
    try {
      lens = codeLengths(Class.forName("ghcjvm.rts.UnsafeFfiFastPath"));
    } catch (Exception e) {
      check("unsafe5e-budget-load", false, e.toString());
      return;
    }
    budget(lens, "absFast", 325);
    budget(lens, "labsFast", 325);
    budget(lens, "llabsFast", 325);
    budget(lens, "fabsFast", 325);
    budget(lens, "isUnsafeFastEligible", 325);
    budget(lens, "addConcFinalizerFast", 325);
  }

  private static void budget(Map<String, Integer> lens, String method, int max) {
    Integer len = lens.get(method);
    check("unsafe5e-budget-" + method + " <" + max, len != null && len < max,
        method + "=" + len);
  }

  /**
   * Minimal classfile parser: maps each outermost method name to its {@code
   * Code} {@code code_length} (absence means native/abstract).
   */
  private static Map<String, Integer> codeLengths(Class<?> c) throws Exception {
    Map<String, Integer> out = new HashMap<>();
    String res = c.getSimpleName() + ".class";
    try (InputStream raw = c.getResourceAsStream(res)) {
      if (raw == null) {
        throw new AssertionError("no class resource " + res);
      }
      DataInputStream in = new DataInputStream(raw);
      if (in.readInt() != 0xCAFEBABE) {
        throw new AssertionError("bad class magic");
      }
      in.readUnsignedShort();
      in.readUnsignedShort();
      int cpCount = in.readUnsignedShort();
      String[] utf8 = new String[cpCount];
      for (int i = 1; i < cpCount; i++) {
        int tag = in.readUnsignedByte();
        switch (tag) {
          case 1 -> {
            int len = in.readUnsignedShort();
            byte[] b = new byte[len];
            in.readFully(b);
            utf8[i] = new String(b, java.nio.charset.StandardCharsets.UTF_8);
          }
          case 7, 8, 16, 19, 20 -> in.skipBytes(2);
          case 15 -> in.skipBytes(3);
          case 3, 4, 9, 10, 11, 12, 17, 18 -> in.skipBytes(4);
          case 5, 6 -> {
            in.skipBytes(8);
            i++;
          }
          default -> throw new AssertionError("bad cp tag " + tag);
        }
      }
      in.skipBytes(6);
      int ifaces = in.readUnsignedShort();
      in.skipBytes(ifaces * 2);
      int fields = in.readUnsignedShort();
      for (int fi = 0; fi < fields; fi++) {
        in.skipBytes(6);
        int attrs = in.readUnsignedShort();
        for (int a = 0; a < attrs; a++) {
          in.skipBytes(2);
          int len = in.readInt();
          in.skipBytes(len);
        }
      }
      int methods = in.readUnsignedShort();
      for (int mi = 0; mi < methods; mi++) {
        in.skipBytes(2);
        String name = utf8[in.readUnsignedShort()];
        in.skipBytes(2);
        int attrs = in.readUnsignedShort();
        Integer codeLen = null;
        for (int a = 0; a < attrs; a++) {
          String aname = utf8[in.readUnsignedShort()];
          int len = in.readInt();
          if ("Code".equals(aname)) {
            in.skipBytes(4);
            codeLen = in.readInt();
            in.skipBytes(len - 8);
          } else {
            in.skipBytes(len);
          }
        }
        if (codeLen != null) {
          out.merge(name, codeLen, Math::max);
        }
      }
    }
    return out;
  }
}
