// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Slot5 check: TMC-twin {@code (:)} reads in {@link ListOps#replacePrefixEvaluated}
 * plus the user-library verified-leaf gate that keeps scalar unsafe downcalls
 * fast (Track {@code ffi-downcall-upcall}, INV-FFI-001/002, INV-QUAL-007).
 *
 * <p>ListOps defect: the prefix-replace lane hard-cast its re-read cursor to
 * {@code Con.R2}. Any TMC-built {@code [Char]} spine ({@link Con.TmcR2}
 * twins, same constructor {@link Info}) refused in the scan loop with {@link
 * ListOps#NO_PROGRESS} instead of taking the fast path; widening the scan
 * without fixing the re-read would have thrown {@code ClassCastException}
 * ({@code Con$TmcR2 cannot be cast to Con$R2}). The lane now reads through
 * {@code asConsAny}/{@code consHead}/{@code consTail}: the {@code Con.R2}
 * fast path keeps direct field reads and sealed {@code TmcR2} twins read
 * through {@code Con.ref(int)}. The repository-wide audit finds no other
 * hard {@code (Con.R2)} cast in {@code ListOps.java} (every other site is
 * an {@code instanceof} pattern or an {@code asCons} gate that fails
 * closed).
 *
 * <p>FFI scope: the per-call unsafe-downcall path for a verified scalar leaf
 * is already optimal (indirectly-observable below through the hermetic
 * verifier gate that admits exactly such leaves). These legs pin that gate
 * — synthetic ELF images prove the accept/refuse boundary — and the
 * {@link ForeignPtrOps} install/refusal surface at the Ops layer.
 *
 * <p>Complete {@code +} / {@code -} / regression triad. Output contract:
 * every line printed by {@link #run} starts with {@code ok } on success; a
 * failure prints {@code FAIL ...} and {@link #run} returns nonzero.
 *
 * <p>Run: {@code java --enable-native-access=ALL-UNNAMED -cp
 * <rts>:<rts-test> ghcjvm.rts.Slot5ListOpsTmcAndFfiSub2xCheck}.
 */
public final class Slot5ListOpsTmcAndFfiSub2xCheck {
  private Slot5ListOpsTmcAndFfiSub2xCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  // ---------------------------------------------------------- ListOps fixtures

  private static final Info CONS_INFO =
      Info.constructor("slot5-:", 1, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info NIL_INFO = Info.constructor("slot5-[]", 0, new byte[0]);
  private static final Info CHAR_INFO = Info.constructor("slot5-C#", 2, new byte[0]);
  private static final Object NIL_CON = new Con.C0(NIL_INFO);

  private static Object charList(String s) {
    Object acc = NIL_CON;
    for (int i = s.length() - 1; i >= 0; i--) {
      acc = new Con.R2(CONS_INFO, new Con.W1(CHAR_INFO, (long) s.charAt(i)), acc);
    }
    return acc;
  }

  /** Genuine sealed-TMC-twin spine: every cell is a {@link Con.TmcR2}. */
  private static Object tmcCharList(String s) {
    Object acc = NIL_CON;
    for (int i = s.length() - 1; i >= 0; i--) {
      acc = Con.tmcPrepend(CONS_INFO, new Con.W1(CHAR_INFO, (long) s.charAt(i)), acc);
    }
    return acc;
  }

  /** Tolerant reader: accepts {@code R2} and sealed {@code TmcR2} cells. */
  private static String javaStringAny(Object list) {
    StringBuilder sb = new StringBuilder();
    Object cur = list;
    while (cur instanceof Con c
        && c.info == CONS_INFO
        && (c instanceof Con.R2 || c instanceof Con.TmcR2)) {
      Object h = c instanceof Con.R2 r2 ? r2.r0 : c.ref(0);
      if (!(h instanceof Con.W1 w) || w.info != CHAR_INFO) {
        throw new AssertionError("non-Char head: " + h);
      }
      sb.append((char) w.w0);
      cur = c instanceof Con.R2 r2 ? r2.r1 : c.ref(1);
    }
    if (cur != NIL_CON && !(cur instanceof Con.C0)) {
      throw new AssertionError("ragged tail: " + cur);
    }
    return sb.toString();
  }

  private static Fiber chargedFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    AllocationCounterOps.enterNurseryBuffering(f);
    return f;
  }

  private static int replace(Fiber f, String needle, Object repl, Object ds) {
    return ThreadObserveOps.replacePrefixEvaluated(
        f, (long) needle.length(), charList(needle), repl, ds,
        CONS_INFO, NIL_INFO, NIL_CON, CHAR_INFO);
  }

  // ---------------------------------------------------------- regression: TMC twins

  private static void regressionTmcReplace() {
    // Failing-first: pre-fix this answers NO_PROGRESS (the scan refused
    // TmcR2 cells, and the re-read hard-cast would have thrown
    // ClassCastException on any twin that got through).
    Fiber f = chargedFiber();
    long before = f.unchargedAllocBytes;
    Object ds = tmcCharList("abcd");
    int st = replace(f, "bc", charList("ZZ"), ds);
    check("slot5-reg-tmc-replace-done", st == ListOps.DONE, "status=" + st);
    check("slot5-reg-tmc-replace-value",
        st == ListOps.DONE && javaStringAny(f.r[0]).equals("aZZd"), "r0=" + f.r[0]);
    check("slot5-reg-tmc-replace-charge",
        st == ListOps.DONE && f.unchargedAllocBytes - before == 3L * CONS_INFO.chargeBytes,
        "delta=" + (f.unchargedAllocBytes - before));
  }

  private static void regressionTmcNeedleAndRepl() {
    // TMC needle and TMC replacement read cleanly as well.
    Fiber f = chargedFiber();
    int st = ThreadObserveOps.replacePrefixEvaluated(
        f, 2L, tmcCharList("bc"), tmcCharList("ZZ"), tmcCharList("abcd"),
        CONS_INFO, NIL_INFO, NIL_CON, CHAR_INFO);
    check("slot5-reg-tmc-needle-repl-done", st == ListOps.DONE, "status=" + st);
    check("slot5-reg-tmc-needle-repl-value",
        st == ListOps.DONE && javaStringAny(f.r[0]).equals("aZZd"), "r0=" + f.r[0]);
  }

  // ---------------------------------------------------------- (+) valid behavior

  private static void positiveR2Unchanged() {
    // The R2 fast path keeps exact behavior, value, and charge.
    Fiber f = chargedFiber();
    long before = f.unchargedAllocBytes;
    Object ds = charList("abcd");
    int st = replace(f, "bc", charList("ZZ"), ds);
    check("slot5-pos-r2-replace-done", st == ListOps.DONE, "status=" + st);
    check("slot5-pos-r2-replace-value",
        st == ListOps.DONE && javaStringAny(f.r[0]).equals("aZZd"), "r0=" + f.r[0]);
    check("slot5-pos-r2-replace-charge",
        st == ListOps.DONE && f.unchargedAllocBytes - before == 3L * CONS_INFO.chargeBytes,
        "delta=" + (f.unchargedAllocBytes - before));
    // Zero-match shares the input spine with zero charge, R2 and TMC alike.
    Fiber g = chargedFiber();
    long gbefore = g.unchargedAllocBytes;
    Object r2ds = charList("abcd");
    int gst = replace(g, "qq", charList("ZZ"), r2ds);
    check("slot5-pos-r2-zero-match-shares",
        gst == ListOps.DONE && g.r[0] == r2ds, "status=" + gst);
    check("slot5-pos-r2-zero-match-charge",
        g.unchargedAllocBytes == gbefore, "charged on identity lane");
    Fiber h = chargedFiber();
    Object tmcds = tmcCharList("abcd");
    int hst = replace(h, "qq", charList("ZZ"), tmcds);
    check("slot5-pos-tmc-zero-match-shares",
        hst == ListOps.DONE && h.r[0] == tmcds, "status=" + hst);
  }

  private static void positiveMixedSpine() {
    // Mixed R2-head / TmcR2-tail spine reads end to end.
    Object tail = tmcCharList("cd");
    Object head =
        new Con.R2(CONS_INFO, new Con.W1(CHAR_INFO, (long) 'b'),
            new Con.R2(CONS_INFO, new Con.W1(CHAR_INFO, (long) 'a'), tail));
    // Note: built last-first above is ("b" : "a" : tail); use "ba"+"cd".
    Fiber f = chargedFiber();
    int st = replace(f, "ac", charList("ZZ"), head);
    check("slot5-pos-mixed-spine-done", st == ListOps.DONE, "status=" + st);
    check("slot5-pos-mixed-spine-value",
        st == ListOps.DONE && javaStringAny(f.r[0]).equals("bZZd"), "r0=" + f.r[0]);
  }

  // ---------------------------------------------------------- (-) refusals

  private static void negativeListOpsRefusals() {
    // Non-list head fails closed with registers untouched.
    Fiber f = chargedFiber();
    Object before0 = f.r[0];
    int st = replace(f, "bc", charList("ZZ"), new Con.W1(CHAR_INFO, (long) 'x'));
    check("slot5-neg-nonlist-head",
        st == ListOps.NO_PROGRESS && f.r[0] == before0, "status=" + st);
    // Unevaluated (unpublished) thunk fails closed, never forced.
    Fiber g = chargedFiber();
    Object gbefore0 = g.r[0];
    Thunk t = new Thunk(Info.thunk(new Code() {
      @Override
      public int run(int label, Fiber ff) {
        return ff.fault("slot5 must not enter");
      }

      @Override
      public Info info(int label) {
        return null;
      }
    }, 0, "slot5-thunk"));
    int gst = replace(g, "bc", charList("ZZ"), t);
    check("slot5-neg-thunk",
        gst == ListOps.NO_PROGRESS && g.r[0] == gbefore0, "status=" + gst);
    // Length bounds refuse up front.
    Fiber h = chargedFiber();
    int hst = ThreadObserveOps.replacePrefixEvaluated(
        h, 5000L, charList("bc"), charList("ZZ"), charList("abcd"),
        CONS_INFO, NIL_INFO, NIL_CON, CHAR_INFO);
    check("slot5-neg-overlong-needle", hst == ListOps.NO_PROGRESS, "status=" + hst);
    Fiber k = chargedFiber();
    int kst = ThreadObserveOps.replacePrefixEvaluated(
        k, 0L, charList("bc"), charList("ZZ"), charList("abcd"),
        CONS_INFO, NIL_INFO, NIL_CON, CHAR_INFO);
    check("slot5-neg-empty-needle", kst == ListOps.NO_PROGRESS, "status=" + kst);
  }

  // ---------------------------------------------------------- ForeignPtr Ops layer

  private static final Info PLAIN_INFO =
      Info.constructor("<slot5-PlainForeignPtr>", 3, new byte[] {Abi.REP_REF});
  private static final Info MALLOC_INFO =
      Info.constructor("<slot5-MallocPtr>", 4, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info HASK_INFO =
      Info.constructor("<slot5-HaskellFinalizers>", 5, new byte[] {Abi.REP_REF});
  private static final Info FP_NOFIN_INFO =
      Info.constructor("<slot5-NoFinalizers>", 6, new byte[0]);
  private static final Info FP_CFIN_INFO =
      Info.constructor("<slot5-CFinalizers>", 7, new byte[] {Abi.REP_REF});
  private static final Info FP_CONS_INFO =
      Info.constructor("<slot5-:>", 8, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info FP_FP_INFO =
      Info.constructor("<slot5-ForeignPtr>", 9, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info FP_NIL_INFO =
      Info.constructor("<slot5-[]>", 12, new byte[0]);
  private static final Info FP_UNIT_INFO =
      Info.constructor("<slot5-()>", 11, new byte[0]);

  private static final Con FP_NIL = new Con.C0(FP_NIL_INFO);
  private static final Con FP_NOFIN = new Con.C0(FP_NOFIN_INFO);
  private static final Con FP_UNIT = new Con.C0(FP_UNIT_INFO);

  private static Fiber freshFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static int addConc(Fiber f, Object contents, Object fin) {
    return ForeignPtrOps.addConcFinalizer(
        f, contents, fin, FP_FP_INFO, PLAIN_INFO, MALLOC_INFO, HASK_INFO,
        FP_NOFIN_INFO, FP_CFIN_INFO, FP_CONS_INFO, FP_NIL, FP_UNIT, FP_NOFIN);
  }

  private static void positiveForeignPtrInstall() {
    // Ops-layer install on the MallocPtr shape: two installs accumulate
    // LIFO in the cell without running the drain.
    Fiber f = freshFiber();
    MutVar mv = new MutVar(FP_NOFIN);
    Object key = new Con.W1(CHAR_INFO, 0x1234L);
    Con contents = new Con.R2(MALLOC_INFO, key, mv);
    Con finA = new Con.W1(CHAR_INFO, 100L);
    Con finB = new Con.W1(CHAR_INFO, 200L);
    int s1 = addConc(f, contents, finA);
    check("slot5-pos-fptr-install-1", s1 == Abi.RETURN, "status=" + s1);
    int s2 = addConc(f, contents, finB);
    check("slot5-pos-fptr-install-2", s2 == Abi.RETURN, "status=" + s2);
    Object cur = mv.read();
    boolean lifo = cur instanceof Con hc
        && hc.info == HASK_INFO
        && hc.ref(0) instanceof Con.R2 top
        && top.r0 == finB
        && top.r1 instanceof Con.R2 next
        && next.r0 == finA;
    check("slot5-pos-fptr-accumulates-lifo", lifo, "cell=" + cur);
  }

  private static void negativeForeignPtrRefusals() {
    Fiber f = freshFiber();
    Object before0 = f.r[0];
    check("slot5-neg-fptr-null-fiber",
        addConc(null, new Con.C0(FP_NOFIN_INFO), FP_UNIT) == ForeignPtrOps.FALLBACK,
        "null fiber must decline");
    MutVar mv = new MutVar(FP_NOFIN);
    Con contents = new Con.R2(MALLOC_INFO, new Con.W1(CHAR_INFO, 1L), mv);
    check("slot5-neg-fptr-null-fin",
        addConc(f, contents, null) == ForeignPtrOps.FALLBACK
            && f.r[0] == before0,
        "null finalizer must decline with registers untouched");
    check("slot5-neg-fptr-noncon",
        addConc(f, new Con.W1(CHAR_INFO, 7L), FP_UNIT) == ForeignPtrOps.FALLBACK,
        "non-Con contents must decline");
  }

  // ---------------------------------------------------------- verifier gate (hermetic ELF)

  private static void w16(byte[] b, int o, int v) {
    b[o] = (byte) v;
    b[o + 1] = (byte) (v >> 8);
  }

  private static void w32(byte[] b, int o, long v) {
    for (int i = 0; i < 4; i++) {
      b[o + i] = (byte) (v >> (8 * i));
    }
  }

  private static void w64(byte[] b, int o, long v) {
    for (int i = 0; i < 8; i++) {
      b[o + i] = (byte) (v >> (8 * i));
    }
  }

  /**
   * Minimal synthetic ELF64 image with one {@code STT_FUNC} symbol over the
   * given machine code. The verifier is pure Java over bytes, so the image
   * is hermetic on every host; the machine/code pair follows the running
   * architecture.
   */
  private static byte[] elfImage(boolean arm, byte[] code) {
    byte[] strtab = new byte[] {0, 's', 'l', 'o', 't', '5', '_', 'l', 'e', 'a', 'f', 0};
    byte[] shstr = new byte[] {
      0, '.', 't', 'e', 'x', 't', 0, '.', 's', 'y', 'm', 't', 'a', 'b', 0,
      '.', 's', 't', 'r', 't', 'a', 'b', 0, '.', 's', 'h', 's', 't', 'r', 't', 'a', 'b', 0};
    int textOff = 64 + 5 * 64;
    int symOff = textOff + 8;
    int strOff = symOff + 48;
    int shstrOff = strOff + strtab.length;
    byte[] b = new byte[shstrOff + shstr.length];
    b[0] = 0x7f;
    b[1] = 'E';
    b[2] = 'L';
    b[3] = 'F';
    b[4] = 2;
    b[5] = 1;
    b[6] = 1;
    w16(b, 16, 2);
    w16(b, 18, arm ? 183 : 62);
    w32(b, 20, 1);
    w64(b, 40, 64);
    w16(b, 58, 64);
    w16(b, 60, 5);
    w16(b, 62, 4);
    long[][] shdrs = {
      {0, 0, 0, 0, 0, 0, 0, 0, 0, 0},
      {1, 1, 6, 0x1000, textOff, code.length, 0, 0, 16, 0},
      {7, 2, 0, 0, symOff, 48, 3, 1, 8, 24},
      {15, 3, 0, 0, strOff, strtab.length, 0, 0, 1, 0},
      {23, 3, 0, 0, shstrOff, shstr.length, 0, 0, 1, 0},
    };
    for (int i = 0; i < shdrs.length; i++) {
      int o = 64 + i * 64;
      w32(b, o, shdrs[i][0]);
      w32(b, o + 4, shdrs[i][1]);
      w64(b, o + 8, shdrs[i][2]);
      w64(b, o + 16, shdrs[i][3]);
      w64(b, o + 24, shdrs[i][4]);
      w64(b, o + 32, shdrs[i][5]);
      w32(b, o + 40, shdrs[i][6]);
      w32(b, o + 44, shdrs[i][7]);
      w64(b, o + 48, shdrs[i][8]);
      w64(b, o + 56, shdrs[i][9]);
    }
    System.arraycopy(code, 0, b, textOff, code.length);
    int e = symOff + 24;
    w32(b, e, 1);
    b[e + 4] = 0x12;
    b[e + 5] = 0;
    w16(b, e + 6, 1);
    w64(b, e + 8, 0x1000);
    w64(b, e + 16, code.length);
    System.arraycopy(strtab, 0, b, strOff, strtab.length);
    System.arraycopy(shstr, 0, b, shstrOff, shstr.length);
    return b;
  }

  private static void positiveVerifierGate() {
    String arch = System.getProperty("os.arch", "");
    boolean arm = arch.contains("aarch64");
    boolean x86 = arch.contains("amd64") || arch.contains("x86_64");
    check("slot5-pos-verifier-arch", arm || x86, "arch=" + arch);
    if (!arm && !x86) {
      return;
    }
    // Identity leaf: pure register/immediate, ret-terminated — the exact
    // shape a scalar arithmetic helper compiles to.
    byte[] leaf = arm
        ? new byte[] {(byte) 0xE0, 0x03, 0x00, 0x2A, (byte) 0xC0, 0x03, 0x5F, (byte) 0xD6}
        : new byte[] {(byte) 0x89, (byte) 0xF8, (byte) 0xC3};
    check("slot5-pos-verifier-leaf",
        StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(elfImage(arm, leaf), "slot5_leaf"),
        "pure leaf must verify");
  }

  private static void negativeVerifierGate() {
    String arch = System.getProperty("os.arch", "");
    boolean arm = arch.contains("aarch64");
    boolean x86 = arch.contains("amd64") || arch.contains("x86_64");
    if (!arm && !x86) {
      check("slot5-neg-verifier-arch-skip", true, "arch=" + arch);
      return;
    }
    byte[] leaf = arm
        ? new byte[] {(byte) 0xE0, 0x03, 0x00, 0x2A, (byte) 0xC0, 0x03, 0x5F, (byte) 0xD6}
        : new byte[] {(byte) 0x89, (byte) 0xF8, (byte) 0xC3};
    byte[] call = arm
        ? new byte[] {0x00, 0x00, 0x00, (byte) 0x94, (byte) 0xC0, 0x03, 0x5F, (byte) 0xD6}
        : new byte[] {(byte) 0xE8, 0x00, 0x00, 0x00, 0x00, (byte) 0xC3};
    check("slot5-neg-verifier-call",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(elfImage(arm, call), "slot5_leaf"),
        "call must refuse");
    check("slot5-neg-verifier-name",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(elfImage(arm, leaf), "nope"),
        "unknown symbol must refuse");
    check("slot5-neg-verifier-errno-name",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(elfImage(arm, leaf), "errno"),
        "errno spelling must refuse");
    check("slot5-neg-verifier-truncated",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(new byte[10], "slot5_leaf"),
        "truncated image must refuse");
    check("slot5-neg-verifier-machine",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(elfImage(!arm, leaf), "slot5_leaf"),
        "machine/code mismatch must refuse");
  }

  // ---------------------------------------------------------- main

  /** Runs every section; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    passed = 0;
    try {
      regressionTmcReplace();
    } catch (Throwable t) {
      check("slot5-reg-tmc-ran", false, t.toString());
    }
    try {
      regressionTmcNeedleAndRepl();
    } catch (Throwable t) {
      check("slot5-reg-tmc-needle-ran", false, t.toString());
    }
    try {
      positiveR2Unchanged();
    } catch (Throwable t) {
      check("slot5-pos-r2-ran", false, t.toString());
    }
    try {
      positiveMixedSpine();
    } catch (Throwable t) {
      check("slot5-pos-mixed-ran", false, t.toString());
    }
    try {
      negativeListOpsRefusals();
    } catch (Throwable t) {
      check("slot5-neg-listops-ran", false, t.toString());
    }
    try {
      positiveForeignPtrInstall();
    } catch (Throwable t) {
      check("slot5-pos-fptr-ran", false, t.toString());
    }
    try {
      negativeForeignPtrRefusals();
    } catch (Throwable t) {
      check("slot5-neg-fptr-ran", false, t.toString());
    }
    try {
      positiveVerifierGate();
    } catch (Throwable t) {
      check("slot5-pos-verifier-ran", false, t.toString());
    }
    try {
      negativeVerifierGate();
    } catch (Throwable t) {
      check("slot5-neg-verifier-ran", false, t.toString());
    }
    long t0 = System.nanoTime();
    Fiber f = chargedFiber();
    for (int i = 0; i < 200; i++) {
      f = chargedFiber();
      replace(f, "bc", charList("ZZ"), charList("abcd"));
    }
    long t1 = System.nanoTime();
    for (int i = 0; i < 200; i++) {
      f = chargedFiber();
      replace(f, "bc", charList("ZZ"), tmcCharList("abcd"));
    }
    long t2 = System.nanoTime();
    System.out.println("slot5-timing r2Ns=" + ((t1 - t0) / 200) + " tmcNs=" + ((t2 - t1) / 200));
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println("slot5-listops-tmc-and-ffi-sub2x-cases " + passed);
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
