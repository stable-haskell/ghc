// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.util.ArrayList;
import java.util.List;
import java.util.Set;

/**
 * Wave 33E cold-start gate: packed {@code Info} descriptor tables and lazy
 * FFM downcall selection.
 *
 * <p>Legs: (1) {@code AotWarmupMain.trainPackedInfos(PACKED_INFO_WARMUP_ROUNDS)
 * == 1}; (2) block-mode {@code Info.initPackedInfos} decode exactness
 * (FUNCTION arity/name/label, THUNK full-width proof bit, RETURN_POINT,
 * JOIN, nonzero-base fill, name alignment); (3) PAP-descriptor mode
 * exactness; (4) empty-names no-op; (5) truncated-packed and
 * out-of-range-base fail-closed refusals; (6) {@code Loader.RTS_ALLOWLIST}
 * still carries {@code ghcjvm/rts/Info} (generated {@code <init>} stays on
 * the sole allowlisted owner — no widening); (7) after {@code
 * NativeBootstrap.selectNative()} every owned lane's downcall handles are
 * still unlinked (all null); (8) one side-effect-free {@code fstat}
 * links exactly the FSTAT handle and nothing else.
 *
 * <p>No timing assertions, no network. The native legs need the exact JVM
 * argv {@code java -Xmx1g --enable-native-access=ALL-UNNAMED -cp <classes>
 * ghcjvm.rts.Wave33EColdPackedInfosAndLazySelectCheck} (the FFM downcall
 * link refuses without the access grant). Exits nonzero on any failure.
 */
public final class Wave33EColdPackedInfosAndLazySelectCheck {
  private Wave33EColdPackedInfosAndLazySelectCheck() {}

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

  public static void main(String[] args) throws Exception {
    try {
      packedTrainTurn();
      packedBlockExact();
      packedPapExact();
      packedEmptyNoop();
      packedRefuses();
      allowlistOwner();
      lazyHandlesDeferred();
      lazyFstatLinksOne();
    } finally {
      CafBootstrap.resetForTest();
    }
    System.out.println(
        "Wave33EColdPackedInfosAndLazySelectCheck: " + passed + " passed, " + FAILURES.size()
            + " failed");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }

  // ---- leg 1: packed decode training turn ----

  private static void packedTrainTurn() throws Exception {
    Method train;
    Field rounds;
    try {
      train = AotWarmupMain.class.getDeclaredMethod("trainPackedInfos", int.class);
      rounds = AotWarmupMain.class.getDeclaredField("PACKED_INFO_WARMUP_ROUNDS");
    } catch (NoSuchMethodException | NoSuchFieldException e) {
      check("packed/train-turn-present", false, "absent (production API regressed): " + e);
      return;
    }
    check("packed/train-turn-present",
        Modifier.isStatic(train.getModifiers()) && train.getReturnType() == int.class
            && Modifier.isStatic(rounds.getModifiers()) && rounds.getType() == int.class,
        "unexpected shape: " + train + " / " + rounds);
    train.setAccessible(true);
    rounds.setAccessible(true);
    int want = rounds.getInt(null);
    check("packed/train-turn-rounds", want >= 10000, "rounds=" + want);
    Object got = train.invoke(null, want);
    check("packed/train-turn-one", Integer.valueOf(1).equals(got), "got=" + got);
  }

  /** Minimal DONE-returning code for packed block-mode decode. */
  private static final class DoneCode extends Code {
    Info self;

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // ---- leg 2: block-mode exactness ----
  // kinds: 1=FUNCTION 6=THUNK 2=RETURN_POINT 3=JOIN (mirrors Abi).

  private static void packedBlockExact() {
    DoneCode code = new DoneCode();
    String packed = "10,1,2,1,2,0,1,0;" + "11,6,1,1,0,1,1,1;" + "12,2,1,1,0,1,1,0;"
        + "13,3,0,2,0,0,2,0;";
    String names = "T.fn\0T.th\0T.ret\0T.join\0";
    Info[] dst = new Info[4];
    Info.initPackedInfos(code, dst, packed, names, 0);
    Info fn = dst[0];
    check("packed/fn-kind", fn.kind == Abi.FUNCTION, "kind=" + fn.kind);
    check("packed/fn-shape",
        fn.label == 10 && fn.formalArity == 2 && "T.fn".equals(fn.name), "label=" + fn.label
            + " arity=" + fn.formalArity + " name=" + fn.name);
    Info th = dst[1];
    check("packed/thunk-proof", th.kind == Abi.THUNK && th.captureWordsFullWidth,
        "kind=" + th.kind + " fullWidth=" + th.captureWordsFullWidth);
    check("packed/frame-kinds",
        dst[2].kind == Abi.RETURN_POINT && dst[3].kind == Abi.JOIN
            && "T.ret".equals(dst[2].name) && "T.join".equals(dst[3].name),
        "kinds=" + dst[2].kind + "," + dst[3].kind);
    // Nonzero base fills at offset without touching earlier slots.
    Info[] shifted = new Info[6];
    Info.initPackedInfos(code, shifted, packed, names, 2);
    boolean headNull = shifted[0] == null && shifted[1] == null;
    check("packed/base-fill",
        headNull && shifted[2].label == 10 && shifted[5].kind == Abi.JOIN
            && "T.join".equals(shifted[5].name),
        "headNull=" + headNull);
  }

  // ---- leg 3: PAP-descriptor mode exactness ----

  private static void packedPapExact() {
    Info[] paps = new Info[2];
    Info.initPackedInfos(null, paps, "", "P.a\0P.b\0", 0);
    check("packed/pap-kind",
        paps[0] != null && paps[0].kind == Abi.PAP && paps[1] != null
            && paps[1].kind == Abi.PAP,
        "kinds=" + (paps[0] == null ? "null" : paps[0].kind) + ","
            + (paps[1] == null ? "null" : paps[1].kind));
    check("packed/pap-names",
        paps[0] != null && "P.a".equals(paps[0].name) && paps[1] != null
            && "P.b".equals(paps[1].name),
        "names=" + (paps[0] == null ? "null" : paps[0].name) + ","
            + (paps[1] == null ? "null" : paps[1].name));
  }

  // ---- leg 4: empty-names no-op ----

  private static void packedEmptyNoop() {
    DoneCode code = new DoneCode();
    Info[] dst = new Info[2];
    boolean threw = false;
    try {
      Info.initPackedInfos(code, dst, "0,1,0,0,0,0,0,0;", "", 0);
    } catch (RuntimeException e) {
      threw = true;
    }
    check("packed/empty-noop", !threw && dst[0] == null && dst[1] == null,
        "threw=" + threw);
  }

  // ---- leg 5: fail-closed refusals ----

  private static void packedRefuses() {
    DoneCode code = new DoneCode();
    boolean truncated = false;
    try {
      Info.initPackedInfos(code, new Info[1], "0,1,2", "X\0", 0);
    } catch (IllegalArgumentException expected) {
      truncated = true;
    }
    check("packed/truncated-refuses", truncated, "truncated packed accepted");
    boolean negBase = false;
    try {
      Info.initPackedInfos(code, new Info[1], "0,1,0,0,0,0,0,0;", "X\0", -1);
    } catch (IllegalArgumentException expected) {
      negBase = true;
    }
    check("packed/neg-base-refuses", negBase, "negative base accepted");
    boolean overrun = false;
    try {
      Info.initPackedInfos(code, new Info[1], "0,1,0,0,0,0,0,0;1,1,0,0,0,0,0,0;", "X\0Y\0",
          0);
    } catch (IllegalArgumentException expected) {
      overrun = true;
    }
    check("packed/overrun-refuses", overrun, "dst overrun accepted");
  }

  // ---- leg 6: generated <init> stays on the allowlisted Info owner ----

  private static void allowlistOwner() {
    boolean carries;
    try {
      java.lang.reflect.Field allow =
          Loader.class.getDeclaredField("RTS_ALLOWLIST");
      allow.setAccessible(true);
      @SuppressWarnings("unchecked")
      Set<String> set = (Set<String>) allow.get(null);
      carries = set.contains("ghcjvm/rts/Info");
    } catch (ReflectiveOperationException e) {
      carries = false;
    }
    check("allowlist/info-owner", carries, "RTS_ALLOWLIST lost ghcjvm/rts/Info");
  }

  private static Object[] readHandles(Class<?> ops) throws Exception {
    Field bindingF = ops.getDeclaredField("nativeBinding");
    bindingF.setAccessible(true);
    Object binding = bindingF.get(null);
    if (binding == null) {
      return null;
    }
    Field handlesF = binding.getClass().getDeclaredField("handles");
    handlesF.setAccessible(true);
    return (Object[]) handlesF.get(binding);
  }

  private static int countLinked(Object[] handles) {
    int n = 0;
    if (handles != null) {
      for (Object h : handles) {
        if (h != null) {
          n++;
        }
      }
    }
    return n;
  }

  // ---- leg 7: selection binds symbols but links no handles ----

  private static void lazyHandlesDeferred() throws Exception {
    try {
      NativeBootstrap.selectNative();
    } catch (Throwable t) {
      check("lazy/select", false, String.valueOf(t));
      return;
    }
    check("lazy/select", true, "");
    Class<?>[] lanes = {PosixFdOps.class, LibcStdioOps.class, PosixTermOps.class};
    boolean allNull = true;
    StringBuilder detail = new StringBuilder();
    for (Class<?> lane : lanes) {
      Object[] handles = readHandles(lane);
      int linked = countLinked(handles);
      if (linked != 0) {
        allNull = false;
        detail.append(lane.getSimpleName()).append("=").append(linked).append(" ");
      }
    }
    check("lazy/handles-deferred", allNull, detail.toString());
  }

  // ---- leg 8: one side-effect-free fstat links exactly one handle ----

  private static void lazyFstatLinksOne() throws Exception {
    int rc;
    try (NativeSegment seg = new NativeSegment(PosixTermOps.statStructSize())) {
      Addr buf = seg.addr(0);
      rc = PosixTermOps.fstat(1L, buf);
    }
    check("lazy/fstat-ok", rc == 0, "rc=" + rc);
    Object[] termHandles = readHandles(PosixTermOps.class);
    int termLinked = countLinked(termHandles);
    int fdLinked = countLinked(readHandles(PosixFdOps.class));
    int stdioLinked = countLinked(readHandles(LibcStdioOps.class));
    check("lazy/fstat-links-one",
        termLinked == 1 && fdLinked == 0 && stdioLinked == 0,
        "term=" + termLinked + " fd=" + fdLinked + " stdio=" + stdioLinked);
  }
}
