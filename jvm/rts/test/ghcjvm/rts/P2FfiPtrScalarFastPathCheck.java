// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * P2 remediation check for the general zero-alloc pointer+scalar downcall
 * entries ({@link MallocOps#invokeForeignPlanP1L} / {@link
 * MallocOps#invokeForeignPlanP2L}).
 *
 * <p>Sections: real host-compiled C ({@code cc -O2}) positives/negatives
 * loaded through {@code ghcjvm.user.libs}, exercising the (addr, word)
 * and (addr, word, word) house shapes the compiler now emits (callback
 * trampolines, fd/buffer downcalls) plus void results, errno parity, and
 * every fail-closed miss branch.
 *
 * <p>Legibility contract (INV-QUAL-007 triad mapping, markers {@code
 * p2p1-*}):
 *
 * <ul>
 *   <li>regression: on the pre-fix tree {@code invokeForeignPlanP1L/P2L}
 *       do not exist, so this check does not compile; post-fix every leg
 *       pins the hit contract (P1L/P2L == boxed plan path bit-for-bit) and
 *       the miss contract (identical legacy errors, never silent wrong
 *       results). The differential grids are the exact failing-first
 *       reproducers: they fail pre-fix (no such method) and pass post-fix.</li>
 *   <li>positive (+): valid general shapes — owned {@code Addr} cells,
 *       C NULL (null and {@code nullAddr()}), u32/u64 boundaries (0, 1,
 *       MAX, wrap), void stores with read-back, and errno preservation —
 *       all agreeing with the boxed plan path.</li>
 *   <li>negative (-): closed owners, non-{@code Addr} lane-0 values,
 *       float-lane signatures, unresolvable symbols, and null plans miss
 *       to the boxed fallback with byte-identical errors or values.</li>
 * </ul>
 *
 * <p>Rep-driven only: no benchmark, symbol, or constant is special-cased
 * anywhere in the product entries or in this check (the helper names are
 * {@code p2_*}, never bench names). Zero new CLI flags.
 */
public final class P2FfiPtrScalarFastPathCheck {
  private P2FfiPtrScalarFastPathCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static final String C_SOURCE =
      "#include <stdint.h>\n"
          + "uint32_t p2_load_u32(uint32_t *p, uint32_t scale) {\n"
          + "  return (uint32_t)((*p) * scale + 7u);\n"
          + "}\n"
          + "void p2_store_u32(uint32_t *p, uint32_t v) {\n"
          + "  *p = (uint32_t)(v ^ 0x9e3779b9u);\n"
          + "}\n"
          + "uint64_t p2_sum2_u64(uint64_t *p, uint64_t a, uint64_t b) {\n"
          + "  return (*p) + a + b;\n"
          + "}\n"
          + "uint32_t p2_call_u32(uint32_t (*f)(uint32_t), uint32_t x) {\n"
          + "  if (f == 0) {\n"
          + "    return (uint32_t)(x ^ 0x9e3779b9u);\n"
          + "  }\n"
          + "  return f(x);\n"
          + "}\n"
          + "float p2_id_float(float x) {\n"
          + "  return x;\n"
          + "}\n"
          + "double p2_id_double(double x) {\n"
          + "  return x;\n"
          + "}\n";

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
    String lib = null;
    try {
      lib = compileHelperLib();
      check("p2p1-cc-compiled", lib != null, "no compiler?");
    } catch (Throwable t) {
      check("p2p1-cc-compiled", false, String.valueOf(t));
    }
    if (lib != null) {
      try {
        positiveHits(lib);
      } catch (Throwable t) {
        check("p2p1-pos-ran", false, String.valueOf(t));
      }
      try {
        negativeMisses(lib);
      } catch (Throwable t) {
        check("p2p1-neg-ran", false, String.valueOf(t));
      }
      try {
        regressionPins(lib);
      } catch (Throwable t) {
        check("p2p1-reg-ran", false, String.valueOf(t));
      }
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println("p2-ffi-ptr-scalar-fast-path-cases " + passed);
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static String compileHelperLib() throws Exception {
    String cc = findCompiler();
    check("p2p1-cc-found", cc != null, "need cc/clang/gcc on PATH");
    if (cc == null) {
      throw new IllegalStateException("no C compiler on PATH");
    }
    boolean darwin =
        System.getProperty("os.name", "").toLowerCase(java.util.Locale.ROOT).contains("mac");
    java.nio.file.Path dir = java.nio.file.Files.createTempDirectory("p2p1ptr-");
    java.nio.file.Path src = dir.resolve("p2ptr.c");
    java.nio.file.Files.writeString(src, C_SOURCE);
    String libName = darwin ? "libp2ptr.dylib" : "libp2ptr.so";
    java.nio.file.Path lib = dir.resolve(libName);
    List<String> cmd = new ArrayList<>();
    cmd.add(cc);
    if (darwin) {
      cmd.addAll(List.of("-dynamiclib", "-O2", "-o", lib.toString(), src.toString()));
    } else {
      cmd.addAll(List.of("-shared", "-fPIC", "-O2", "-o", lib.toString(), src.toString()));
    }
    Process p = new ProcessBuilder(cmd).redirectErrorStream(true).start();
    String out = new String(p.getInputStream().readAllBytes());
    int rc = p.waitFor();
    check("p2p1-cc-rc", rc == 0, "rc=" + rc + " out=" + out);
    if (rc != 0) {
      throw new IllegalStateException("C compile failed: " + out);
    }
    check("p2p1-cc-output", java.nio.file.Files.size(lib) > 0, "empty lib");
    System.setProperty("ghcjvm.user.libs", lib.toString());
    System.setProperty("ghcjvm.allowUserFfi", "true");
    return lib.toString();
  }

  private static String findCompiler() {
    for (String cand : new String[] {"cc", "clang", "gcc"}) {
      for (String dir : System.getenv("PATH").split(java.io.File.pathSeparator)) {
        java.nio.file.Path p = java.nio.file.Path.of(dir, cand);
        if (java.nio.file.Files.isExecutable(p)) {
          return p.toString();
        }
      }
    }
    return null;
  }

  /** Fresh malloc cell holding {@code v} as a little-endian u32/u64. */
  private static Addr uwordCell(long v) {
    Addr cell = MallocOps.malloc(8);
    Object owner = cell.owner;
    if (!(owner instanceof NativeSegment ns)) {
      throw new IllegalStateException("malloc cell is not NativeSegment-backed");
    }
    ns.segment().set(java.lang.foreign.ValueLayout.JAVA_LONG_UNALIGNED, 0L, v);
    return cell;
  }

  private static long u32Of(Addr cell) {
    Object owner = cell.owner;
    if (!(owner instanceof NativeSegment ns)) {
      throw new IllegalStateException("cell is not NativeSegment-backed");
    }
    return Integer.toUnsignedLong(
        ns.segment().get(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0L));
  }

  private static Object boxed(Object plan, String sym, String sig, Object... args) {
    return MallocOps.invokeForeignPlan(plan, sym, sig, args);
  }

  private static long boxedLong(Object plan, String sym, String sig, Object... args) {
    Object res = boxed(plan, sym, sig, args);
    if (res == null) {
      return 0L;
    }
    return ((Number) res).longValue();
  }

  private static String thrownOf(Runnable r) {
    try {
      r.run();
      return "no-throw";
    } catch (Throwable t) {
      return t.getClass().getName() + ": " + t.getMessage();
    }
  }

  // ---------------------------------------------------------- (+) hit shapes

  private static void positiveHits(String lib) {
    Object loadPlan = MallocOps.resolveDowncallPlan("p2_load_u32", "addr,word32->word32");
    check("p2p1-plan-load", loadPlan != null, "no plan for p2_load_u32");
    Object storePlan = MallocOps.resolveDowncallPlan("p2_store_u32", "addr,word32->void");
    check("p2p1-plan-store", storePlan != null, "no plan for p2_store_u32");
    Object sumPlan = MallocOps.resolveDowncallPlan("p2_sum2_u64", "addr,word64,word64->word64");
    check("p2p1-plan-sum", sumPlan != null, "no plan for p2_sum2_u64");
    Object callPlan = MallocOps.resolveDowncallPlan("p2_call_u32", "addr,word32->word32");
    check("p2p1-plan-call", callPlan != null, "no plan for p2_call_u32");

    // (addr, u32): cell * scale + 7 mod 2^32.
    Addr cell = uwordCell(0x12345678L);
    long got = MallocOps.invokeForeignPlanP1L(loadPlan, "p2_load_u32", "addr,word32->word32",
        cell, 3L);
    long want = (0x12345678L * 3L + 7L) & 0xffffffffL;
    check("p2p1-p1-hit-u32", got == want, "got=" + got + " want=" + want);
    check("p2p1-p1-boxed-agree",
        got == boxedLong(loadPlan, "p2_load_u32", "addr,word32->word32", cell, 3L),
        "P1L != boxed");

    // C-NULL funptr house shape (never dereferences): null and nullAddr().
    long nullWant = (0xABCDEF01L ^ 0x9e3779b9L) & 0xffffffffL;
    long nullGot =
        MallocOps.invokeForeignPlanP1L(callPlan, "p2_call_u32", "addr,word32->word32", null,
            0xABCDEF01L);
    check("p2p1-p1-null-callback-shape", nullGot == nullWant,
        "got=" + nullGot + " want=" + nullWant);
    long nullAddrGot = MallocOps.invokeForeignPlanP1L(callPlan, "p2_call_u32",
        "addr,word32->word32", Addr.nullAddr(), 0xABCDEF01L);
    check("p2p1-p1-nulladdr-callback-shape", nullAddrGot == nullWant,
        "got=" + nullAddrGot + " want=" + nullWant);
    check("p2p1-p1-null-boxed-agree",
        nullGot == boxedLong(callPlan, "p2_call_u32", "addr,word32->word32", null, 0xABCDEF01L),
        "P1L null != boxed");

    // void store with read-back through the hit path; P1L answers 0L.
    long storeRet = MallocOps.invokeForeignPlanP1L(storePlan, "p2_store_u32",
        "addr,word32->void", cell, 0x1234L);
    check("p2p1-p1-void-zero", storeRet == 0L, "void answered " + storeRet);
    long stored = u32Of(cell);
    long storedWant = (0x1234L ^ 0x9e3779b9L) & 0xffffffffL;
    check("p2p1-p1-void-store", stored == storedWant,
        "stored=" + stored + " want=" + storedWant);
    check("p2p1-p1-void-boxed-agree",
        boxed(storePlan, "p2_store_u32", "addr,word32->void", cell, 0x1234L) == null,
        "boxed void != null");

    // (addr, u64, u64) with 64-bit wrap.
    Addr cell64 = uwordCell(-1L);
    long sumGot = MallocOps.invokeForeignPlanP2L(sumPlan, "p2_sum2_u64",
        "addr,word64,word64->word64", cell64, 1L, 2L);
    check("p2p1-p2-hit-u64-wrap", sumGot == 2L, "got=" + sumGot);
    check("p2p1-p2-boxed-agree",
        sumGot == boxedLong(sumPlan, "p2_sum2_u64", "addr,word64,word64->word64", cell64, 1L, 2L),
        "P2L != boxed");

    // Boundaries: scale 0 over a zero cell; max cell with max scale.
    Addr zero = uwordCell(0L);
    long b0 = MallocOps.invokeForeignPlanP1L(loadPlan, "p2_load_u32", "addr,word32->word32",
        zero, 0L);
    check("p2p1-boundary-zero", b0 == 7L, "got=" + b0);
    Addr maxc = uwordCell(0xffffffffL);
    long bmax = MallocOps.invokeForeignPlanP1L(loadPlan, "p2_load_u32", "addr,word32->word32",
        maxc, 0xffffffffL);
    long bmaxWant = (0xffffffffL * 0xffffffffL + 7L) & 0xffffffffL;
    check("p2p1-boundary-max", bmax == bmaxWant, "got=" + bmax + " want=" + bmaxWant);

    // Errno parity: the helper never touches errno, so the pre-call value
    // must survive both entries bit-for-bit.
    DeviceErrno.set(33);
    MallocOps.invokeForeignPlanP1L(loadPlan, "p2_load_u32", "addr,word32->word32", cell, 1L);
    int afterP1 = DeviceErrno.get();
    DeviceErrno.set(33);
    boxedLong(loadPlan, "p2_load_u32", "addr,word32->word32", cell, 1L);
    int afterBoxed = DeviceErrno.get();
    check("p2p1-errno-preserved", afterP1 == 33 && afterBoxed == 33,
        "p1=" + afterP1 + " boxed=" + afterBoxed);
  }

  // ---------------------------------------------------------- (-) fail closed

  private static void negativeMisses(String lib) {
    Object loadPlan = MallocOps.resolveDowncallPlan("p2_load_u32", "addr,word32->word32");

    // Closed owner: identical legacy refusal on both entries.
    Addr cell = uwordCell(0xdeadbeefL);
    MallocOps.free(cell);
    Object[] boxArgs = new Object[] {cell, 1L};
    String p1Err =
        thrownOf(() -> MallocOps.invokeForeignPlanP1L(loadPlan, "p2_load_u32",
            "addr,word32->word32", cell, 1L));
    String boxedErr =
        thrownOf(() -> MallocOps.invokeForeignPlan(loadPlan, "p2_load_u32",
            "addr,word32->word32", boxArgs));
    check("p2p1-neg-closed", !p1Err.equals("no-throw") && p1Err.equals(boxedErr),
        "p1=" + p1Err + " boxed=" + boxedErr);

    // Non-Addr lane 0: identical legacy refusal.
    String numErr =
        thrownOf(() -> MallocOps.invokeForeignPlanP1L(loadPlan, "p2_load_u32",
            "addr,word32->word32", Long.valueOf(123L), 1L));
    String numBoxedErr =
        thrownOf(() -> MallocOps.invokeForeignPlan(loadPlan, "p2_load_u32",
            "addr,word32->word32", new Object[] {Long.valueOf(123L), 1L}));
    check("p2p1-neg-nonaddr", !numErr.equals("no-throw") && numErr.equals(numBoxedErr),
        "p1=" + numErr + " boxed=" + numBoxedErr);

    // Float/double lanes: no raw-addr handle exists for these shapes, so
    // P1L/P2L miss to the boxed path; both observe the identical bit-exact
    // round-trip (dedicated float/double identities keep the assertion
    // deterministic: no cross-lane register garbage is ever compared).
    Object floatPlan = MallocOps.resolveDowncallPlan("p2_id_float", "float->float");
    check("p2p1-neg-float-plan", floatPlan != null, "no plan for p2_id_float");
    // The boxed float lane carries raw int bits as a long (see
    // convertArgForRep/convertResultForRep). An arity-1 float plan can never
    // engage P1L (the shape gate requires arity 2 with an addr lane), so
    // both entries must fail with the byte-identical legacy error for the
    // same argument vector — never a silent wrong result. The positive
    // control proves the plan itself round-trips through the boxed path.
    long fbits = Integer.toUnsignedLong(Float.floatToRawIntBits(1.5f));
    long fcontrol = boxedLong(floatPlan, "p2_id_float", "float->float", Long.valueOf(fbits));
    check("p2p1-neg-float-control", fcontrol == fbits, "control=" + fcontrol);
    final Object fp = floatPlan;
    String p1fErr = thrownOf(() -> MallocOps.invokeForeignPlanP1L(fp, "p2_id_float",
        "float->float", null, fbits));
    String bfErr = thrownOf(() -> MallocOps.invokeForeignPlan(fp, "p2_id_float", "float->float",
        new Object[] {null, Long.valueOf(fbits)}));
    check("p2p1-neg-float-miss-agrees", !p1fErr.equals("no-throw") && p1fErr.equals(bfErr),
        "p1=" + p1fErr + " boxed=" + bfErr);
    Object doublePlan = MallocOps.resolveDowncallPlan("p2_id_double", "double->double");
    check("p2p1-neg-double-plan", doublePlan != null, "no plan for p2_id_double");
    long dbits = Double.doubleToRawLongBits(2.75);
    long dcontrol =
        boxedLong(doublePlan, "p2_id_double", "double->double", Long.valueOf(dbits));
    check("p2p1-neg-double-control", dcontrol == dbits, "control=" + dcontrol);
    final Object dp = doublePlan;
    String p1dErr = thrownOf(() -> MallocOps.invokeForeignPlanP1L(dp, "p2_id_double",
        "double->double", null, dbits));
    String bdErr = thrownOf(() -> MallocOps.invokeForeignPlan(dp, "p2_id_double",
        "double->double", new Object[] {null, Long.valueOf(dbits)}));
    check("p2p1-neg-double-miss-agrees", !p1dErr.equals("no-throw") && p1dErr.equals(bdErr),
        "p1=" + p1dErr + " boxed=" + bdErr);

    // Unresolvable symbol: identical loud refusal on both entries.
    Object missing = MallocOps.resolveDowncallPlan("p2_no_such_fn_xyz", "addr,word32->word32");
    Addr mcell = uwordCell(1L);
    String missErr =
        thrownOf(() -> MallocOps.invokeForeignPlanP1L(missing, "p2_no_such_fn_xyz",
            "addr,word32->word32", mcell, 1L));
    String missBoxedErr =
        thrownOf(() -> MallocOps.invokeForeignPlan(missing, "p2_no_such_fn_xyz",
            "addr,word32->word32", new Object[] {mcell, 1L}));
    check("p2p1-neg-unresolved", !missErr.equals("no-throw") && missErr.equals(missBoxedErr),
        "p1=" + missErr + " boxed=" + missBoxedErr);

    // Null plan: both delegate to invokeForeign and agree bit-for-bit.
    long nullPlanP1 = MallocOps.invokeForeignPlanP1L(null, "p2_load_u32",
        "addr,word32->word32", mcell, 2L);
    long nullPlanBoxed = boxedLong(null, "p2_load_u32", "addr,word32->word32", mcell, 2L);
    check("p2p1-neg-nullplan-agrees", nullPlanP1 == nullPlanBoxed,
        "p1=" + nullPlanP1 + " boxed=" + nullPlanBoxed);
  }

  // --------------------------------------------- (regression) differential pins

  private static void regressionPins(String lib) {
    // Entry descriptors are pinned: a signature drift breaks the compiler
    // emission contract (exact arities the code generator targets).
    try {
      java.lang.reflect.Method p1 =
          MallocOps.class.getMethod("invokeForeignPlanP1L", Object.class, String.class,
              String.class, Object.class, long.class);
      check("p2p1-reg-p1-desc",
          p1.getReturnType() == long.class && p1.getParameterCount() == 5, "drift");
      java.lang.reflect.Method p2 =
          MallocOps.class.getMethod("invokeForeignPlanP2L", Object.class, String.class,
              String.class, Object.class, long.class, long.class);
      check("p2p1-reg-p2-desc",
          p2.getReturnType() == long.class && p2.getParameterCount() == 6, "drift");
    } catch (NoSuchMethodException e) {
      check("p2p1-reg-desc", false, String.valueOf(e));
    }

    // Differential grids: P1L/P2L == boxed across cells x scales (the exact
    // failing-first shape: pre-fix these methods do not exist).
    Object loadPlan = MallocOps.resolveDowncallPlan("p2_load_u32", "addr,word32->word32");
    Object sumPlan = MallocOps.resolveDowncallPlan("p2_sum2_u64", "addr,word64,word64->word64");
    long[] cells = {0L, 1L, 7L, 0x12345678L, 0x80000000L, 0xffffffffL};
    long[] scales = {0L, 1L, 2L, 100L, 0xFFFFFFFFL};
    boolean p1ok = true;
    String p1detail = "";
    outer:
    for (long c : cells) {
      Addr cell = uwordCell(c);
      for (long s : scales) {
        long a = MallocOps.invokeForeignPlanP1L(loadPlan, "p2_load_u32",
            "addr,word32->word32", cell, s);
        long b = boxedLong(loadPlan, "p2_load_u32", "addr,word32->word32", cell, s);
        if (a != b) {
          p1ok = false;
          p1detail = "cell=" + c + " scale=" + s + " p1=" + a + " boxed=" + b;
          break outer;
        }
      }
    }
    check("p2p1-reg-p1-differential", p1ok, p1detail);

    long[] cells64 = {0L, 1L, -1L, Long.MAX_VALUE, Long.MIN_VALUE, 0x123456789abcdef0L};
    long[] adds = {0L, 1L, -1L, Long.MAX_VALUE, 5L};
    boolean p2ok = true;
    String p2detail = "";
    outer2:
    for (long c : cells64) {
      Addr cell = uwordCell(c);
      for (long a : adds) {
        long x = MallocOps.invokeForeignPlanP2L(sumPlan, "p2_sum2_u64",
            "addr,word64,word64->word64", cell, a, 3L);
        long y = boxedLong(sumPlan, "p2_sum2_u64", "addr,word64,word64->word64", cell, a, 3L);
        if (x != y) {
          p2ok = false;
          p2detail = "cell=" + c + " a=" + a + " p2=" + x + " boxed=" + y;
          break outer2;
        }
      }
    }
    check("p2p1-reg-p2-differential", p2ok, p2detail);

    // Miss identity across the whole grid: closed owners refuse identically.
    boolean missOk = true;
    String missDetail = "";
    for (long c : cells) {
      Addr cell = uwordCell(c);
      MallocOps.free(cell);
      final Addr closed = cell;
      String e1 = thrownOf(() -> MallocOps.invokeForeignPlanP1L(loadPlan, "p2_load_u32",
          "addr,word32->word32", closed, 9L));
      String e2 = thrownOf(() -> MallocOps.invokeForeignPlan(loadPlan, "p2_load_u32",
          "addr,word32->word32", new Object[] {closed, 9L}));
      if (e1.equals("no-throw") || !e1.equals(e2)) {
        missOk = false;
        missDetail = "cell=" + c + " p1=" + e1 + " boxed=" + e2;
        break;
      }
    }
    check("p2p1-reg-miss-identical", missOk, missDetail);
  }
}
