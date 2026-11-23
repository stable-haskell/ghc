// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * Wave 34AJ focused check: the remaining half of the real/eff/CSD regression.
 *
 * <p>WO-W34AH proved the hot dictionary-passing loop enters through a {@link
 * Pap} holding a lazy import proxy {@link Info} (millions of applies per
 * second) and cached the resolved {@code Code} on first enter. That still
 * leaves every call on the register path: the proxy {@code Info} exposes no
 * compiled {@code $direct} entry, so {@link Apply} saturating paths and the
 * {@link ApplyBootstrap} PIC keep missing the scalar direct fast path that
 * the pre-regression link hit. This check pins the full unwrap contract:
 *
 * <ul>
 *   <li>{@code patchLazyProxies} records the winning owner entry on every
 *       proxy for a materialized owner, patches import arrays to it, and
 *       drains the proxy map.</li>
 *   <li>The first enter through a proxy {@code Code} records the same entry
 *       even when the proxy was never registered for patching.</li>
 *   <li>Post-materialization {@link Pap#ofFunction} over a proxy immediately
 *       returns a Pap over the real entry (sharing the real entry's cache).</li>
 *   <li>A pre-materialization Pap upgrades {@link Pap#fun} to the real entry
 *       in place on its next apply and thereafter dispatches through the
 *       real entry's compiled direct handle with identical results across
 *       arities 1..6, for exact, under-saturated, and over-saturated
 *       application.</li>
 * </ul>
 *
 * <p>Run: java -cp &lt;rts&gt;:&lt;rts-test&gt;
 * ghcjvm.rts.Wave34AJCsdProxyUnwrapCheck. Exits nonzero on any failure.
 */
public final class Wave34AJCsdProxyUnwrapCheck {
  private Wave34AJCsdProxyUnwrapCheck() {}

  private static int passed;
  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(boolean cond, String name, String detail) {
    if (cond) {
      passed++;
      System.out.println("ok " + name);
    } else {
      FAILURES.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  /**
   * One module serving word-only functions of arity 1..6 (label == arity),
   * with a compiled scalar {@code $direct} body for arities 1..3. Separate
   * counters distinguish the direct body from the register {@link #run}
   * path while both compute the identical value.
   */
  public static final class AjCode extends Code {
    int runsRun;
    int runsDirect;
    private final Info[] entries = new Info[7];

    @Override
    public Info info(int label) {
      Info e = entries[label];
      if (e == null) {
        e = Info.blockWithFormal(this, label, Abi.FUNCTION, "w34aj-f" + label, label, 0, label,
            0, 0);
        entries[label] = e;
      }
      return e;
    }

    @Override
    public int run(int label, Fiber f) {
      runsRun++;
      f.w[0] = laneSum(f, label) + 1000;
      return Abi.RETURN;
    }

    static long laneSum(Fiber f, int n) {
      long sum = 0;
      for (int i = 0; i < n; i++) {
        sum += f.w[i];
      }
      return sum;
    }

    /** Label 1, shape (1 word, 0 refs). */
    public int b1$direct(Fiber f, long w0) {
      runsDirect++;
      f.w[0] = w0 + 1000;
      return Abi.RETURN;
    }

    /** Label 2, shape (2 words, 0 refs). */
    public int b2$direct(Fiber f, long w0, long w1) {
      runsDirect++;
      f.w[0] = w0 + w1 + 1000;
      return Abi.RETURN;
    }

    /** Label 3, shape (3 words, 0 refs). */
    public int b3$direct(Fiber f, long w0, long w1, long w2) {
      runsDirect++;
      f.w[0] = w0 + w1 + w2 + 1000;
      return Abi.RETURN;
    }

    @Override
    public int runDirectW1(int label, Fiber f, long w0) {
      if (label == 1) {
        return b1$direct(f, w0);
      }
      return super.runDirectW1(label, f, w0);
    }

    @Override
    public int runDirectW2(int label, Fiber f, long w0, long w1) {
      if (label == 2) {
        return b2$direct(f, w0, w1);
      }
      return super.runDirectW2(label, f, w0, w1);
    }

    @Override
    public int runDirectW3(int label, Fiber f, long w0, long w1, long w2) {
      if (label == 3) {
        return b3$direct(f, w0, w1, w2);
      }
      return super.runDirectW3(label, f, w0, w1, w2);
    }
  }

  /** One lazy proxy {@link Info} bound to a fresh LazyImportCode, mirroring the linker shape. */
  private static final class Proxy {
    final Object lazy;
    final Info info;

    Proxy(Linker link, int ownerIdx, int label, String name, int arity) throws Exception {
      Class<?> lazyCls = Class.forName("ghcjvm.rts.Linker$LazyImportCode");
      Constructor<?> ctor =
          lazyCls.getDeclaredConstructor(Linker.class, int.class, int.class);
      ctor.setAccessible(true);
      this.lazy = ctor.newInstance(link, ownerIdx, label);
      this.info =
          Info.blockWithFormal((Code) this.lazy, label, Abi.FUNCTION, name, arity, 0, arity, 0, 0);
      java.lang.reflect.Method bind = lazyCls.getDeclaredMethod("bind", Info.class);
      bind.setAccessible(true);
      bind.invoke(this.lazy, this.info);
    }
  }

  private static Linker freshLinker() throws Exception {
    Linker link = new Linker(Map.of());
    Field fastTableF = Linker.class.getDeclaredField("fastTable");
    fastTableF.setAccessible(true);
    fastTableF.set(link, List.of("M"));
    return link;
  }

  private static void setFastCode(Linker link, Code[] table) throws Exception {
    Field fastCodeF = Linker.class.getDeclaredField("fastCode");
    fastCodeF.setAccessible(true);
    fastCodeF.set(link, table);
  }

  @SuppressWarnings("unchecked")
  private static Map<Info, Object> proxyMap(Linker link) throws Exception {
    Field f = Linker.class.getDeclaredField("lazyImportProxies");
    f.setAccessible(true);
    return (Map<Info, Object>) f.get(link);
  }

  private static Object lazyTarget(int ownerIdx, int label) throws Exception {
    Class<?> cls = Class.forName("ghcjvm.rts.Linker$LazyImportTarget");
    Constructor<?> ctor = cls.getDeclaredConstructor(int.class, int.class);
    ctor.setAccessible(true);
    return ctor.newInstance(ownerIdx, label);
  }

  private static Info[][] importTables(Linker link) throws Exception {
    Field f = Linker.class.getDeclaredField("fastImportTables");
    f.setAccessible(true);
    return (Info[][]) f.get(link);
  }

  private static void setImportTables(Linker link, Info[][] tables) throws Exception {
    Field f = Linker.class.getDeclaredField("fastImportTables");
    f.setAccessible(true);
    f.set(link, tables);
  }

  public static void main(String[] args) throws Exception {
    patchRecordsEntryAndPatchesArrays();
    firstEnterRecordsEntryWithoutRegistration();
    preMaterializationPapUpgradesOnFirstApply();
    aritiesExactUnderOverWithIdenticalResults();
    System.out.println(
        "Wave34AJCsdProxyUnwrapCheck: " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }

  /**
   * {@code patchLazyProxies} records the winning entry on the proxy, patches
   * import arrays, and drains the map; post-patch {@code ofFunction} over the
   * proxy immediately unwraps to the real entry.
   */
  private static void patchRecordsEntryAndPatchesArrays() throws Exception {
    Linker link = freshLinker();
    AjCode real = new AjCode();
    setFastCode(link, new Code[] {real});
    Proxy proxy = new Proxy(link, 0, 2, "w34aj-f2", 2);
    Info proxyInfo = proxy.info;
    Info entry = real.info(2);
    proxyMap(link).put(proxyInfo, lazyTarget(0, 2));
    setImportTables(link, new Info[][] {new Info[] {proxyInfo}});
    java.lang.reflect.Method patch =
        Linker.class.getDeclaredMethod("patchLazyProxies", int.class);
    patch.setAccessible(true);
    patch.invoke(link, 0);
    check(importTables(link)[0][0] == entry, "w34aj-patch-array",
        "import array still holds the proxy");
    check(proxyMap(link).isEmpty(), "w34aj-patch-drain", "proxy map not drained");
    check(Linker.resolvedImportTarget(proxyInfo) == entry, "w34aj-patch-record",
        "resolved entry not recorded on the proxy");
    PapfromProxyUnwraps("w34aj-patch-offunction", proxyInfo, entry);
    check(proxyInfo.directEntry() == null, "w34aj-proxy-no-direct",
        "proxy unexpectedly exposes a direct entry");
    check(entry.directEntry() != null, "w34aj-entry-direct",
        "real entry exposes no direct entry");
  }

  /**
   * The first enter through an unregistered proxy records the same entry, so
   * loops that enter through the proxy {@code Code} (rather than a patched
   * array) still converge.
   */
  private static void firstEnterRecordsEntryWithoutRegistration() throws Exception {
    Linker link = freshLinker();
    AjCode real = new AjCode();
    setFastCode(link, new Code[] {real});
    Proxy proxy = new Proxy(link, 0, 3, "w34aj-f3", 3);
    Info entry = real.info(3);
    Fiber f = freshFiber();
    int st = ((Code) proxy.lazy).run(3, f);
    check(st == Abi.RETURN && real.runsRun == 1, "w34aj-enter-runs",
        "status=" + st + " runs=" + real.runsRun);
    check(Linker.resolvedImportTarget(proxy.info) == entry, "w34aj-enter-record",
        "enter did not record the winning entry");
    PapfromProxyUnwraps("w34aj-enter-offunction", proxy.info, entry);
  }

  /**
   * A Pap born over an unresolved proxy keeps proxy identity, then upgrades
   * {@code fun} to the real entry in place on its next apply.
   */
  private static void preMaterializationPapUpgradesOnFirstApply() throws Exception {
    Linker link = freshLinker();
    AjCode real = new AjCode();
    setFastCode(link, new Code[] {null});
    Proxy proxy = new Proxy(link, 0, 1, "w34aj-f1", 1);
    Pap p = Pap.ofFunction(proxy.info);
    check(p.fun == proxy.info, "w34aj-premat-proxy-identity",
        "pre-materialization Pap should keep the proxy");
    setFastCode(link, new Code[] {real});
    proxyMap(link).put(proxy.info, lazyTarget(0, 1));
    Fiber f = freshFiber();
    int st = ((Code) proxy.lazy).run(1, f);
    check(st == Abi.RETURN, "w34aj-premat-enter", "status=" + st);
    Info entry = real.info(1);
    check(Linker.resolvedImportTarget(proxy.info) == entry, "w34aj-premat-record",
        "linker did not record the winning entry");
    check(p.fun == proxy.info, "w34aj-premat-still-proxy",
        "Pap should keep the proxy until its next apply");
    // The next apply through the stale Pap upgrades fun in place (inside the
    // direct-entry probe) and immediately hits b1$direct (Abi.RETURN, 1041L).
    int beforeDirect = real.runsDirect;
    Fiber af = freshFiber();
    int ast = Apply.apply1W(af, p, 41L);
    check(ast == Abi.RETURN && af.w[0] == 1041L && real.runsDirect > beforeDirect
            && p.fun == entry && p.fun.code == real,
        "w34aj-premat-upgrade",
        "status=" + ast + " w0=" + af.w[0] + " Pap.fun did not upgrade to $direct on first apply");
  }

  private static void PapfromProxyUnwraps(String prefix, Info proxy, Info entry) {
    check(proxy.name.equals(entry.name)
        && proxy.wordArgs == entry.wordArgs
        && proxy.refArgs == entry.refArgs
        && proxy.formalArity == entry.formalArity, prefix + "-shape",
        "proxy shape differs from the recorded entry");
    Pap p = Pap.ofFunction(proxy);
    check(p.fun == entry, prefix + "-unwrap",
        "ofFunction(proxy) did not unwrap to the real entry");
    check(Pap.ofFunction(entry) == p, prefix + "-cache",
        "proxy and entry do not share the function cache");
  }

  /**
   * Arity 1..6: exact saturation enters the real entry with exact lanes,
   * under-saturation extends a Pap that keeps the real entry, over-saturation
   * pushes the surplus frame and still enters the real entry, and arities
   * 1..3 additionally run the compiled {@code $direct} body with the
   * identical value the register path computes.
   */
  private static void aritiesExactUnderOverWithIdenticalResults() throws Exception {
    Linker link = freshLinker();
    AjCode real = new AjCode();
    setFastCode(link, new Code[] {real});
    for (int arity = 1; arity <= 6; arity++) {
      Proxy proxy = new Proxy(link, 0, arity, "w34aj-f" + arity, arity);
      proxyMap(link).put(proxy.info, lazyTarget(0, arity));
      ((Code) proxy.lazy).run(arity, freshFiber());
      Info entry = real.info(arity);
      check(Linker.resolvedImportTarget(proxy.info) == entry,
          "w34aj-arity" + arity + "-resolved", "proxy did not resolve");
      Pap base = Pap.ofFunction(proxy.info);
      check(base.fun == entry, "w34aj-arity" + arity + "-unwrap",
          "ofFunction(proxy) did not unwrap");
      exactSaturation(arity, entry, base, real);
      underSaturation(arity, entry, base);
      overSaturation(arity, entry, base);
      if (arity <= 3) {
        directBodyIdentical(arity, entry, real);
      }
    }
  }

  private static long[] argv(int arity) {
    long[] v = new long[arity];
    for (int i = 0; i < arity; i++) {
      v[i] = 11 + i;
    }
    return v;
  }

  private static long expected(int arity) {
    long sum = 0;
    for (long v : argv(arity)) {
      sum += v;
    }
    return sum + 1000;
  }

  private static Pap extendAll(Pap base, long[] v, int n, String tag, Info entry) {
    Pap p = base;
    for (int i = 0; i < n; i++) {
      Object r = p.applyWord(v[i]);
      if (!(r instanceof Pap next)) {
        check(false, tag, "extension " + i + " did not yield a Pap");
        return p;
      }
      check(next.fun == entry, tag + "-fun" + i, "extended Pap lost the real entry");
      p = next;
    }
    return p;
  }

  private static void exactSaturation(int arity, Info entry, Pap base, AjCode real) {
    String tag = "w34aj-arity" + arity + "-exact";
    long[] v = argv(arity);
    Fiber f = freshFiber();
    int beforeDirect = real.runsDirect;
    if (arity == 1) {
      int st = Apply.apply1W(f, base, v[0]);
      check(st == Abi.RETURN && f.w[0] == expected(arity) && real.runsDirect > beforeDirect, tag,
          "status=" + st + " next=" + f.next + " w0=" + f.w[0]);
      return;
    }
    Pap tail = extendAll(base, v, arity - 1, tag, entry);
    if (tail.arityLeft != 1) {
      check(false, tag, "tail arityLeft=" + tail.arityLeft);
      return;
    }
    int st = Apply.apply1W(f, tail, v[arity - 1]);
    if (arity <= 3) {
      check(st == Abi.RETURN && f.w[0] == expected(arity) && real.runsDirect > beforeDirect, tag,
          "status=" + st + " w0=" + f.w[0] + " direct=" + (real.runsDirect - beforeDirect));
      return;
    }
    boolean lanes = true;
    for (int i = 0; i < arity; i++) {
      lanes &= f.w[i] == v[i];
    }
    check(st == Abi.CONTINUE && f.next == entry && lanes, tag,
        "status=" + st + " next=" + f.next);
  }

  private static void underSaturation(int arity, Info entry, Pap base) {
    String tag = "w34aj-arity" + arity + "-under";
    if (arity == 1) {
      check(base.arityLeft == 1 && base.fun == entry, tag, "arity-1 base is not exact-ready");
      return;
    }
    Fiber f = freshFiber();
    int st = Apply.apply1W(f, base, argv(arity)[0]);
    Object held = f.r[0];
    check(st == Abi.RETURN && held instanceof Pap next
        && next.fun == entry && next.arityLeft == arity - 1, tag,
        "status=" + st + " held=" + held);
  }

  private static void overSaturation(int arity, Info entry, Pap base) {
    String tag = "w34aj-arity" + arity + "-over";
    long[] v = argv(arity);
    Pap tail = arity == 1 ? base : extendAll(base, v, arity - 1, tag, entry);
    if (tail.arityLeft != 1) {
      check(false, tag, "tail arityLeft=" + tail.arityLeft);
      return;
    }
    Fiber f = freshFiber();
    int st = Apply.apply2WW(f, tail, 101L, 102L);
    boolean lanes = f.w[arity - 1] == 101L;
    for (int i = 0; i < arity - 1; i++) {
      lanes &= f.w[i] == v[i];
    }
    check(st == Abi.CONTINUE && f.next == entry && lanes, tag,
        "status=" + st + " next=" + f.next + " w0=" + f.w[0]);
  }

  private static void directBodyIdentical(int arity, Info entry, AjCode real) {
    String tag = "w34aj-arity" + arity + "-direct";
    check(entry.directEntry() != null, tag + "-entry", "no direct entry on the real Info");
    long[] v = argv(arity);
    Fiber fDirect = freshFiber();
    Fiber fRun = freshFiber();
    for (int i = 0; i < arity; i++) {
      fRun.w[i] = v[i];
    }
    int dst;
    if (arity == 1) {
      dst = entry.invokeDirectW1(fDirect, v[0]);
    } else if (arity == 2) {
      dst = entry.invokeDirectW2(fDirect, v[0], v[1]);
    } else {
      dst = entry.invokeDirectW3(fDirect, v[0], v[1], v[2]);
    }
    int rst = real.run(arity, fRun);
    check(dst == Abi.RETURN && rst == Abi.RETURN
        && fDirect.w[0] == expected(arity) && fRun.w[0] == expected(arity)
        && real.runsDirect >= 1, tag,
        "direct=" + dst + " run=" + rst + " w0=" + fDirect.w[0] + " expect=" + expected(arity));
  }
}
