// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.DataInputStream;
import java.io.InputStream;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.util.HashMap;
import java.util.Map;

/**
 * Wave 29L: fiber special side-stack pooling/growth and guarded result-bank
 * clearing ({@link Fiber}).
 *
 * <p>Covers the two JFR hotspots on {@code exception-catch-unwind}: the
 * {@code noteSpecialPushSlow} cold outline plus per-thread exact-16 bundle
 * recycling (deep catch+mask chains past 16 entries force 16-&gt;32 growth,
 * equal-depth re-push replaces instead of duplicating, teardown pools the
 * bundle with zero stale {@link Info} leaks, and {@code lowestCatchRsp}
 * resets), and the {@code clearResultBank} guarded scrub (sparse high slots
 * such as {@code r[255]} clear exactly, the unboxed-Addr triple clears,
 * {@code w[]} is preserved, and every slot {@code 0..255} reads null
 * afterwards — the exact INV-HEAP-002 post-state with no barrier on
 * already-null slots). The range-unwind pre-pass ({@code unwindRangeFast})
 * is driven end-to-end over a catch+mask+continuation stack, and the
 * classfile {@code Code} lengths of {@code noteSpecialPushSlow} and {@code
 * clearResultBank} are asserted under HotSpot C2 {@code FreqInlineSize}
 * (325B).
 *
 * <p>Pure in-process RTS check, mode-agnostic: passes in default mode and
 * with {@code -Dghcjvm.fastRuntime=true}.
 */
public final class Wave29LFiberSpecialAndResultBankCheck {
  private Wave29LFiberSpecialAndResultBankCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave29LFiberSpecialAndResultBankCheck: " + name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  /** Plain default-unwind frame (never recorded specially on its own). */
  private static final class PlainCode extends Code {
    static final PlainCode CODE = new PlainCode();
    static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<w29l-plain>", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w29l plain ran on the raise path");
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }

  public static void main(String[] args) throws Exception {
    checkKindPreconditions();
    checkResultBankSparseClear();
    checkResultBankIdempotent();
    checkReleaseDoneStorageZeroRetention();
    checkUpcallPoolReuseRetains();
    checkSpecialDeepGrowth();
    checkSpecialEqualDepthReplaceAndDrop();
    checkSpecialClearAndPoolReuse();
    checkUnwindRangeFastBulk();
    checkBytecodeBudget();
    System.out.println("wave29l-fiber-special-resultbank " + checks);
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  private static Field fiberField(String name) throws Exception {
    Field f = Fiber.class.getDeclaredField(name);
    f.setAccessible(true);
    return f;
  }

  // ------------------------------------------------------- kind preconditions

  private static void checkKindPreconditions() {
    check("w29l-kind-catch", CatchFrame.frame().unwindKind == Info.UNWIND_CATCH);
    check(
        "w29l-kind-compiled-catch",
        CatchFrame.compiledFrame().unwindKind == Info.UNWIND_CATCH);
    check("w29l-kind-mask-special", MaskFrame.frame().unwindKind != Info.UNWIND_NORMAL);
    check("w29l-kind-plain-normal", PlainCode.FRAME.unwindKind == Info.UNWIND_NORMAL);
    check("w29l-kind-capacity-256", Abi.REGISTER_CAPACITY == 256);
  }

  // ------------------------------------------------------------- result bank

  private static void checkResultBankSparseClear() {
    Fiber f = fiber();
    Object a = new Object();
    Object b = new Object();
    Object c = new Object();
    f.r[0] = a;
    f.r[7] = b;
    f.r[255] = c;
    f.w[1] = 0x1111111111111111L;
    f.w[255] = 0x2222222222222222L;
    Object owner = new Object();
    // Note: the $addr2 stage writes r[0]/w[0] (canonical owner+offset
    // lanes), so the w[] sentinels avoid slot 0.
    f.produceUnboxedAddrReturn(owner, 8L);
    check("w29l-bank-staged", f.hasUnboxedAddrReturn && f.retAddrOwner == owner);

    f.clearResultBank();

    check("w29l-bank-0-clear", f.r[0] == null);
    check("w29l-bank-7-clear", f.r[7] == null);
    check("w29l-bank-255-clear", f.r[255] == null);
    boolean allNull = true;
    for (int i = 0; i < f.r.length; i++) {
      if (f.r[i] != null) {
        allNull = false;
        break;
      }
    }
    check("w29l-bank-all-256-null", allNull && f.r.length == 256);
    check("w29l-bank-owner-clear", f.retAddrOwner == null);
    check("w29l-bank-offset-clear", f.retAddrOffset == 0L);
    check("w29l-bank-flag-clear", !f.hasUnboxedAddrReturn);
    // The staged $addr2 offset in w[0] survives: clearResultBank never
    // touches the word lane.
    check("w29l-bank-w0-staged-offset", f.w[0] == 8L);
    check("w29l-bank-w1-kept", f.w[1] == 0x1111111111111111L);
    check("w29l-bank-w255-kept", f.w[255] == 0x2222222222222222L);
  }

  private static void checkResultBankIdempotent() {
    Fiber f = fiber();
    // Clearing an already-clear bank is a no-op with identical post-state.
    f.clearResultBank();
    check("w29l-bank-idem-owner", f.retAddrOwner == null);
    check("w29l-bank-idem-flag", !f.hasUnboxedAddrReturn);
    f.w[3] = 77L;
    f.clearResultBank();
    check("w29l-bank-idem-w", f.w[3] == 77L);
  }

  private static void checkReleaseDoneStorageZeroRetention() throws Exception {
    Fiber f = fiber();
    f.r[0] = new Object();
    f.r[128] = new Object();
    f.r[255] = new Object();
    f.w[0] = 5L;
    f.pushInfo(CatchFrame.frame());
    f.pushInfo(MaskFrame.frame());
    f.produceUnboxedAddrReturn(new Object(), 16L);
    check("w29l-release-staged", f.specialTop == 2);

    f.releaseDoneStorage();

    boolean allNull = true;
    for (int i = 0; i < f.r.length; i++) {
      if (f.r[i] != null) {
        allNull = false;
        break;
      }
    }
    check("w29l-release-r-null", allNull);
    boolean wZero = true;
    for (long v : f.w) {
      if (v != 0L) {
        wZero = false;
        break;
      }
    }
    check("w29l-release-w-zero", wZero);
    check("w29l-release-top-zero", f.specialTop == 0);
    // Exact-16 teardown pools the scrubbed bundle: the fiber retains no
    // array at all (zero stale Info refs either way).
    check("w29l-release-infos-pooled", f.specialInfo == null);
    check("w29l-release-triple", f.retAddrOwner == null && !f.hasUnboxedAddrReturn);
    check("w29l-release-park", f.parkR0 == null && f.parkR1 == null && f.savedR == null);
    Field low = fiberField("lowestCatchRsp");
    check("w29l-release-lowest-reset", low.getInt(f) == Integer.MAX_VALUE);
  }

  private static void checkUpcallPoolReuseRetains() throws Exception {
    Fiber f = fiber();
    f.r[1] = new Object();
    f.r[200] = new Object();
    f.produceUnboxedAddrReturn(new Object(), 24L);
    f.pushInfo(CatchFrame.frame());
    Field sw = fiberField("specialWsp");
    int[] before = (int[]) sw.get(f);
    check("w29l-upcall-staged", before != null && before.length == 16);
    // The reuse gate needs an empty explicit stack: pop the probe frame
    // (the side-stack bundle stays allocated).
    f.popR();
    f.dropTopSpecialIf(CatchFrame.frame());
    check("w29l-upcall-drained", f.specialTop == 0);

    check("w29l-upcall-reuse", f.resetForUpcallPoolReuse());

    boolean allNull = true;
    for (int i = 0; i < f.r.length; i++) {
      if (f.r[i] != null) {
        allNull = false;
        break;
      }
    }
    check("w29l-upcall-r-null", allNull);
    check("w29l-upcall-triple", f.retAddrOwner == null && !f.hasUnboxedAddrReturn);
    check("w29l-upcall-top-zero", f.specialTop == 0);
    // Hot reuse path: the side-stack banks stay fiber-private (no pool
    // round-trip), so the next pooled upcall records with zero allocation.
    check("w29l-upcall-banks-retained", sw.get(f) == before);
    Field low = fiberField("lowestCatchRsp");
    check("w29l-upcall-lowest-reset", low.getInt(f) == Integer.MAX_VALUE);
    f.pushInfo(CatchFrame.frame());
    check("w29l-upcall-repush", f.specialTop == 1 && f.specialInfo[0] == CatchFrame.frame());
  }

  // ------------------------------------------------------------ side stack

  private static void checkSpecialDeepGrowth() throws Exception {
    Fiber f = fiber();
    for (int k = 0; k < 10; k++) {
      f.pushInfo(CatchFrame.frame());
      f.pushW(k);
      f.pushInfo(MaskFrame.frame());
    }
    check("w29l-deep-top-20", f.specialTop == 20);
    check("w29l-deep-grown-32", f.specialInfo.length == 32);
    boolean kindsOk = true;
    boolean increasing = true;
    for (int i = 0; i < 20; i++) {
      Info want = (i % 2 == 0) ? CatchFrame.frame() : MaskFrame.frame();
      if (f.specialInfo[i] != want) {
        kindsOk = false;
      }
      if (i > 0 && f.specialRsp[i] <= f.specialRsp[i - 1]) {
        increasing = false;
      }
    }
    check("w29l-deep-alternation", kindsOk);
    check("w29l-deep-rsp-increasing", increasing);
    Field low = fiberField("lowestCatchRsp");
    check("w29l-deep-lowest-first-catch", low.getInt(f) == 1);
    // Grown bundles stay fiber-private (never pooled): teardown keeps the
    // cleared 32-slot banks on the dead fiber for GC, exactly as before.
    Field sw = fiberField("specialWsp");
    f.releaseDoneStorage();
    check("w29l-deep-grown-retained", sw.get(f) != null && ((int[]) sw.get(f)).length == 32);
    check("w29l-deep-lowest-reset", low.getInt(f) == Integer.MAX_VALUE);
  }

  private static void checkSpecialEqualDepthReplaceAndDrop() {
    Fiber f = fiber();
    for (int k = 0; k < 5; k++) {
      f.pushInfo(CatchFrame.frame());
    }
    check("w29l-repush-top-5", f.specialTop == 5);
    // Pop the top frame, then re-push at the same depth: the stale entry is
    // dropped first, so the re-push replaces instead of duplicating.
    f.popR();
    f.pushInfo(CatchFrame.frame());
    check("w29l-repush-replaced", f.specialTop == 5);
    check("w29l-repush-top-catch", f.specialInfo[4] == CatchFrame.frame());
    // A live top entry is never dropped: without a pop, the drop is a no-op.
    f.dropTopSpecialIf(CatchFrame.frame());
    check("w29l-drop-live-noop", f.specialTop == 5);
    // A foreign expectation is never dropped either.
    f.popR();
    f.dropTopSpecialIf(MaskFrame.frame());
    check("w29l-drop-foreign-noop", f.specialTop == 5);
    // The stale top entry drops exactly once.
    f.dropTopSpecialIf(CatchFrame.frame());
    check("w29l-drop-stale", f.specialTop == 4 && f.specialInfo[4] == null);
  }

  private static void checkSpecialClearAndPoolReuse() throws Exception {
    Field sw = fiberField("specialWsp");
    Field low = fiberField("lowestCatchRsp");

    Fiber a = fiber();
    a.pushInfo(CatchFrame.frame());
    a.pushInfo(CatchFrame.frame());
    a.pushInfo(CatchFrame.frame());
    check("w29l-pool-a-top-3", a.specialTop == 3);
    a.releaseDoneStorage();
    // Exact-16 teardown returns the scrubbed bundle to the per-thread pool.
    check("w29l-pool-a-returned", sw.get(a) == null);
    check("w29l-pool-a-lowest", low.getInt(a) == Integer.MAX_VALUE);

    Fiber b = fiber();
    b.pushInfo(CatchFrame.frame());
    int[] reused = (int[]) sw.get(b);
    check("w29l-pool-b-acquired", reused != null && reused.length == 16);
    check("w29l-pool-b-top-1", b.specialTop == 1);
    // Zero stale Info leaks: every slot above the new top is null.
    boolean scrubbed = true;
    for (int i = 1; i < b.specialInfo.length; i++) {
      if (b.specialInfo[i] != null) {
        scrubbed = false;
        break;
      }
    }
    check("w29l-pool-b-scrubbed", scrubbed && b.specialInfo[0] == CatchFrame.frame());
    check("w29l-pool-b-lowest", low.getInt(b) == 1);

    // Direct clearSpecials keeps the banks fiber-private for immediate reuse.
    Method clear = Fiber.class.getDeclaredMethod("clearSpecials");
    clear.setAccessible(true);
    Object[] infoBefore = b.specialInfo;
    clear.invoke(b);
    check("w29l-clear-top-zero", b.specialTop == 0);
    check("w29l-clear-retains-banks", b.specialInfo == infoBefore);
    check("w29l-clear-lowest", low.getInt(b) == Integer.MAX_VALUE);
    boolean cleared = true;
    for (Info si : b.specialInfo) {
      if (si != null) {
        cleared = false;
        break;
      }
    }
    check("w29l-clear-infos-null", cleared);
    b.pushInfo(CatchFrame.frame());
    check("w29l-clear-repush", b.specialTop == 1 && b.specialInfo[0] == CatchFrame.frame());
  }

  // -------------------------------------------------------- unwind pre-pass

  private static void checkUnwindRangeFastBulk() {
    Fiber f = fiber();
    f.pushInfo(Stop.frame(0, 0));
    f.pushInfo(CatchFrame.frame());
    int catchRsp = 2;
    int savedMask = f.mask;
    f.pushW(savedMask);
    f.pushInfo(MaskFrame.frame());
    for (int k = 0; k < 5; k++) {
      f.pushContinuation(PlainCode.FRAME);
    }
    int depthBefore = 8; // stop + catch + maskInfo + 5 normals (ref slots)
    check("w29l-unwind-can-index", f.canUseSpecialUnwindIndex());
    // Perturb the live mask so the inline mask restore is observable.
    f.mask = savedMask == 0 ? 1 : 0;

    Object payload = new Object();
    int status = f.raiseUser(payload);

    check("w29l-unwind-raise", status == Abi.RAISE);
    check("w29l-unwind-jumps-1", f.unwindFastJumps == 1);
    check("w29l-unwind-rewound", f.specialTop == 1);
    check("w29l-unwind-mask-restored", f.mask == savedMask);
    check("w29l-unwind-depth", rspOf(f) == catchRsp);
    boolean tailNull = true;
    for (int i = catchRsp; i < depthBefore; i++) {
      if (refSlot(f, i) != null) {
        tailNull = false;
        break;
      }
    }
    check("w29l-unwind-tail-nulled", tailNull);
    check("w29l-unwind-catch-on-top", refSlot(f, catchRsp - 1) == CatchFrame.frame());
  }

  private static int rspOf(Fiber f) {
    try {
      Field rsp = fiberField("rsp");
      return rsp.getInt(f);
    } catch (Exception e) {
      throw new AssertionError(e);
    }
  }

  private static Object refSlot(Fiber f, int i) {
    try {
      Field rs = fiberField("rs");
      return ((Object[]) rs.get(f))[i];
    } catch (Exception e) {
      throw new AssertionError(e);
    }
  }

  // -------------------------------------------------------- bytecode budget

  private static void checkBytecodeBudget() throws Exception {
    Map<String, Integer> lens = codeLengths(Fiber.class);
    Integer slow = lens.get("noteSpecialPushSlow");
    Integer bank = lens.get("clearResultBank");
    check("w29l-bytecode-slow-present", slow != null);
    check("w29l-bytecode-bank-present", bank != null);
    check("w29l-bytecode-slow-budget", slow != null && slow < 325);
    check("w29l-bytecode-bank-budget", bank != null && bank < 325);
    System.out.println(
        "w29l-bytecode noteSpecialPushSlow="
            + slow
            + " clearResultBank="
            + bank
            + " ensureSpecialCapacity="
            + lens.get("ensureSpecialCapacity")
            + " clearRefsGuarded="
            + lens.get("clearRefsGuarded"));
  }

  /**
   * Minimal classfile parser: maps each method name to its {@code Code}
   * {@code code_length} (absence means native/abstract). No external tools.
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
            utf8[i] = new String(b, StandardCharsets.UTF_8);
          }
          case 3, 4 -> in.skipBytes(4);
          case 5, 6 -> {
            in.skipBytes(8);
            i++;
          }
          case 7, 8, 16, 19, 20 -> in.skipBytes(2);
          case 9, 10, 11, 12, 17, 18 -> in.skipBytes(4);
          case 15 -> in.skipBytes(3);
          default -> throw new AssertionError("bad cp tag " + tag);
        }
      }
      in.skipBytes(6);
      int ifaces = in.readUnsignedShort();
      in.skipBytes(2 * ifaces);
      int fields = in.readUnsignedShort();
      for (int k = 0; k < fields; k++) {
        in.skipBytes(6);
        int attrs = in.readUnsignedShort();
        for (int a = 0; a < attrs; a++) {
          in.skipBytes(2);
          skipFully(in, in.readInt());
        }
      }
      int methods = in.readUnsignedShort();
      for (int k = 0; k < methods; k++) {
        in.skipBytes(2);
        int nameIdx = in.readUnsignedShort();
        in.skipBytes(2);
        int attrs = in.readUnsignedShort();
        String name = utf8[nameIdx];
        Integer codeLen = null;
        for (int a = 0; a < attrs; a++) {
          int attrName = in.readUnsignedShort();
          int len = in.readInt();
          if ("Code".equals(utf8[attrName])) {
            in.skipBytes(4);
            codeLen = in.readInt();
            skipFully(in, len - 8);
          } else {
            skipFully(in, len);
          }
        }
        if (codeLen != null) {
          out.putIfAbsent(name, codeLen);
        }
      }
    }
    return out;
  }

  private static void skipFully(DataInputStream in, int n) throws Exception {
    int left = n;
    while (left > 0) {
      int skipped = in.skipBytes(left);
      if (skipped <= 0) {
        // skipBytes may refuse near EOF; fall back to a bounded read.
        int step = Math.min(left, 4096);
        byte[] buf = new byte[step];
        in.readFully(buf);
        left -= step;
      } else {
        left -= skipped;
      }
    }
  }
}
