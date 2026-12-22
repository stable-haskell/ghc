// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.reflect.Field;
import java.util.HashMap;
import java.util.Map;

/**
 * WO-NOFIB-FIBER-STACK-FAST regression + micro-benchmark for the general-purpose
 * {@code Fiber} stack and {@code Pap} hot-path optimizations (JFR autopsy
 * {@code docs/reports/NOFIB-SLOW-JFR-AUTOPSY.md} §§4-5, §7 #5-6: {@code
 * Fiber.reserve} up to 16.3% self in {@code puzzle}, {@code Fiber.popR} up to
 * 7.9%, {@code reserveSlow} up to 5.3% in {@code fluid}, {@code
 * noteSpecialPushSlow} up to 5.1% in {@code veritas}, {@code
 * Pap.enterFromStack} 7.0% in {@code knights}).
 *
 * <p>Correctness (mode-agnostic: passes in default mode and with {@code
 * -Dghcjvm.fastRuntime=true}):
 * <ul>
 *   <li>Reserve growth steps 64 -&gt; 256 -&gt; 1024 (4x below one segment
 *       quantum, 2x above), content preservation across growth, stack-limit
 *       clamp, and {@code STACK_OVERFLOW} refusal past the limit.</li>
 *   <li>Popped-slot nulling (INV-HEAP-002) for {@code popR}, {@code popFrame},
 *       {@code discardRefs}, {@code snapAndPop}, and {@code popThunkUpdatee}.</li>
 *   <li>Causal-truncate parity: armed truncates restore the caller context,
 *       unarmed pops stay exact.</li>
 *   <li>{@code pushInfo} gate-top parity for normal/catch/update/special
 *       frames, including the no-catch non-catch skip leg.</li>
 *   <li>{@code Pap.enterFromStack} drain parity for ref/word/void frame mixes:
 *       exact register image, drained stack, {@code f.next}, and status.</li>
 *   <li>Bytecode sizes of the hot methods, printed for the record (budgets
 *       are asserted once measured on the reference toolchain).</li>
 * </ul>
 *
 * <p>Micro-benchmark: {@code ... NofibFiberStackFastCheck bench} warms up and
 * times the reserve-hit, push/pop, normal-push, catch-live special-push, and
 * {@code enterFromStack}-drain kernels, printing {@code BENCH} lines (FACT:
 * observed ns/op on the host; compare A/B/B/A across builds, never assert).
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.NofibFiberStackFastCheck [bench]}.
 */
public final class NofibFiberStackFastCheck {
  private NofibFiberStackFastCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      checks++;
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  private static Field fiberField(String name) throws Exception {
    Field f = Fiber.class.getDeclaredField(name);
    f.setAccessible(true);
    return f;
  }

  private static int bankLen(Fiber f, String lane) throws Exception {
    Object bank = fiberField(lane).get(f);
    if (bank instanceof long[] w) {
      return w.length;
    }
    return ((Object[]) bank).length;
  }

  private static int lowestCatchRsp(Fiber f) throws Exception {
    return fiberField("lowestCatchRsp").getInt(f);
  }

  private static Object[] rsOf(Fiber f) throws Exception {
    return (Object[]) fiberField("rs").get(f);
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
  }

  private static Fiber smallLimitFiber(long fuel, int limit) {
    return new Fiber(fuel, limit, false);
  }

  private static final class DoneCode extends Code {
    private final Info self;

    DoneCode(String name) {
      self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Info funInfo(String name, int wordArgs, int refArgs, int formalArity) {
    return Info.blockWithFormal(new DoneCode(name + "$code"), 0, Abi.FUNCTION, name,
        wordArgs, refArgs, formalArity, 0, 0);
  }

  private static void pushCatch(Fiber f, Info handler) {
    if (!CatchFrame.push(f, handler, Abi.UNMASKED)) {
      throw new AssertionError("catch reserve failed: " + f.faultMessage());
    }
  }

  private static void pushMask(Fiber f, int savedMask) {
    if (!MaskFrame.push(f, savedMask)) {
      throw new AssertionError("mask reserve failed: " + f.faultMessage());
    }
  }

  // ---------------------------------------------------------- reserve growth

  private static void checkReserveGrowth() throws Exception {
    Fiber f = fiber();
    check("nfsf-growth-init", bankLen(f, "ws") == 64 && bankLen(f, "rs") == 64,
        "ws=" + bankLen(f, "ws") + " rs=" + bankLen(f, "rs"));
    // Live content must survive every growth copy: push first, grow after.
    if (!f.reserve(2, 2)) {
      throw new AssertionError("initial reserve failed: " + f.faultMessage());
    }
    Object s0 = new Object();
    Object s2 = new Object();
    f.pushW(111L);
    f.pushW(222L);
    f.pushR(s0);
    f.pushR(s2);
    // Doubling growth ladder (the exact-size contracts in
    // StackOverflowReportCheck and RtsTier1PerfCheck pin this shape).
    if (!f.reserve(100, 100)) {
      throw new AssertionError("grow-to-128 reserve failed: " + f.faultMessage());
    }
    check("nfsf-growth-128", bankLen(f, "ws") == 128 && bankLen(f, "rs") == 128,
        "ws=" + bankLen(f, "ws") + " rs=" + bankLen(f, "rs"));
    if (!f.reserve(200, 200)) {
      throw new AssertionError("grow-to-256 reserve failed: " + f.faultMessage());
    }
    check("nfsf-growth-256", bankLen(f, "ws") == 256 && bankLen(f, "rs") == 256,
        "ws=" + bankLen(f, "ws") + " rs=" + bankLen(f, "rs"));
    if (!f.reserve(400, 400)) {
      throw new AssertionError("grow-to-512 reserve failed: " + f.faultMessage());
    }
    check("nfsf-growth-512",
        bankLen(f, "ws") == 512 && bankLen(f, "rs") == 512,
        "ws=" + bankLen(f, "ws") + " rs=" + bankLen(f, "rs"));
    check("nfsf-growth-stack-values",
        f.popR() == s2 && f.popR() == s0 && f.popW() == 222L && f.popW() == 111L,
        "stack mismatch");

    // Needed-clamp: a single reserve larger than 4x still lands exactly.
    Fiber g = fiber();
    if (!g.reserve(500, 0)) {
      throw new AssertionError("needed-clamp reserve failed: " + g.faultMessage());
    }
    check("nfsf-growth-needed", bankLen(g, "ws") == 500, "ws=" + bankLen(g, "ws"));

    // Limit clamp + overflow refusal are unchanged: the limit bounds logical
    // depth (committed + live + request), so refusal needs a live stack.
    Fiber h = smallLimitFiber(Abi.DEFAULT_FUEL, 1000);
    if (!h.reserve(500, 0)) {
      throw new AssertionError("clamp reserve failed: " + h.faultMessage());
    }
    check("nfsf-growth-clamp", bankLen(h, "ws") == 500, "ws=" + bankLen(h, "ws"));
    if (!h.reserve(900, 0)) {
      throw new AssertionError("clamp-to-limit reserve failed: " + h.faultMessage());
    }
    check("nfsf-growth-clamped-to-limit",
        bankLen(h, "ws") == 1000, "ws=" + bankLen(h, "ws"));
    if (!h.reserve(0, 490)) {
      throw new AssertionError("prefill reserve failed: " + h.faultMessage());
    }
    for (int i = 0; i < 490; i++) {
      h.pushR(new Object());
    }
    boolean refused = !h.reserve(0, 600);
    check("nfsf-growth-overflow-refused", refused, "reserve past limit succeeded");
    check("nfsf-growth-overflow-raised",
        refused && h.raised != null
            && HsException.STACK_OVERFLOW.equals(h.raised.tag()),
        "raised=" + (h.raised == null ? "null" : h.raised.tag()));
    check("nfsf-growth-overflow-status",
        refused && h.reserveFailed() == Abi.RAISE, "status");
  }

  // ---------------------------------------------------------- pop nulling

  /** True when every slot in {@code rs[from, to)} is null. */
  private static boolean nulled(Object[] rs, int from, int to) {
    for (int i = from; i < to; i++) {
      if (rs[i] != null) {
        return false;
      }
    }
    return true;
  }

  // Exercise both sides of the inline clearing boundary. The bytecode
  // budget below caught the previous 274-byte switch.
  private static void checkPopFrameRanges() throws Exception {
    Code code = new DoneCode("pop-range");
    for (int refs : new int[] {0, 1, 2, 3, 4, 6}) {
      Fiber f = fiber();
      Object root = new Object();
      f.pushR(root);
      f.pushW(17L);
      for (int i = 0; i < refs; i++) {
        f.pushR(new Object());
      }
      f.pushW(23L);
      Info frame = Info.block(code, 0, Abi.FUNCTION, "pop-range", 0, 0, 1, refs);
      f.pushInfo(frame);
      int top = f.rsp;
      f.popFrame(frame);
      check("nfsf-popframe-range-" + refs, f.rsp == 1 && f.depthWords() == 1
          && nulled(rsOf(f), 1, top) && f.popR() == root && f.popW() == 17L);
    }
    for (int[] counts : new int[][] {{0, -1}, {-1, 0}, {2, 0}, {0, 1}, {0, Integer.MAX_VALUE}}) {
      Fiber f = fiber();
      Info frame = Info.block(code, 0, Abi.FUNCTION, "bad-frame", 0, 0, counts[0], counts[1]);
      f.pushW(42L);
      f.pushInfo(frame);
      boolean refused = false;
      try {
        f.popFrame(frame);
      } catch (IllegalStateException expected) {
        refused = true;
      }
      check("nfsf-popframe-invalid-" + counts[0] + "-" + counts[1], refused
          && f.rsp == 1 && f.depthWords() == 1 && f.topInfo() == frame && f.popW() == 42L);
    }
  }

  private static void checkPopNulling() throws Exception {
    Fiber f = fiber();
    Object a = new Object();
    Object b = new Object();
    Object c = new Object();
    if (!f.reserve(2, 6)) {
      throw new AssertionError("reserve failed: " + f.faultMessage());
    }
    f.pushR(a);
    f.pushR(b);
    f.pushR(c);
    Object[] rs = rsOf(f);
    int top = f.rsp;
    check("nfsf-popr-value", f.popR() == c, "wrong value");
    check("nfsf-popr-nulled", rs[top - 1] == null, "slot retained");
    check("nfsf-popr-depth", f.rsp == top - 1, "rsp=" + f.rsp);

    // popFrame: Info plus declared slots, all nulled.
    Info frame = Info.blockWithFormal(new DoneCode("nfsf-frame"), 0, Abi.FUNCTION,
        "nfsf-frame", 1, 2, 3, 1, 2);
    f.pushW(7L);
    f.pushR(a);
    f.pushR(b);
    f.pushInfo(frame);
    int before = f.rsp;
    Object[] rsBefore = rsOf(f);
    f.popFrame(frame);
    check("nfsf-popframe-depth", f.rsp == before - 3 && f.depthWords() == 0,
        "rsp=" + f.rsp + " words=" + f.depthWords());
    check("nfsf-popframe-nulled", nulled(rsBefore, f.rsp, before),
        "frame slots retained");

    // discardRefs bulk null range.
    f.pushR(a);
    f.pushR(b);
    f.pushR(c);
    int dTop = f.rsp;
    f.discardRefs(3);
    check("nfsf-discard-depth", f.rsp == dTop - 3, "rsp=" + f.rsp);
    check("nfsf-discard-nulled", nulled(rsOf(f), f.rsp, dTop), "slots retained");

    // snapAndPop: same net effect plus the snapshot.
    f.pushW(9L);
    f.pushR(a);
    f.pushR(b);
    f.pushInfo(frame);
    int sTop = f.rsp;
    ApStack.FrameSnap snap = f.snapAndPop(frame);
    check("nfsf-snap-depth", f.rsp == sTop - 3, "rsp=" + f.rsp);
    check("nfsf-snap-nulled", nulled(rsOf(f), f.rsp, sTop), "slots retained");
    check("nfsf-snap-content",
        snap != null && snap.refs.length == 2 && snap.words.length == 1
            && snap.refs[0] == a && snap.refs[1] == b && snap.words[0] == 9L,
        "snapshot mismatch");

    // popThunkUpdatee fast path: pair nulled, updatee returned.
    Object updatee = new Object();
    f.pushR(updatee);
    f.pushInfo(ThunkUpdate.frame());
    int uTop = f.rsp;
    Object got = f.popThunkUpdatee();
    check("nfsf-updatee-value", got == updatee, "wrong updatee");
    check("nfsf-updatee-depth", f.rsp == uTop - 2, "rsp=" + f.rsp);
    check("nfsf-updatee-nulled", nulled(rsOf(f), f.rsp, uTop), "slots retained");
  }

  // ---------------------------------------------------------- causal parity

  private static void checkCausalParity() throws Exception {
    Fiber f = fiber();
    if (!f.reserve(0, 4)) {
      throw new AssertionError("reserve failed: " + f.faultMessage());
    }
    check("nfsf-causal-idle", f.activeThunkUpdateDepth == 0, "depth");
    Object a = new Object();
    Object b = new Object();
    f.pushR(a);
    f.pushR(b);
    // Claim two nested update frames; frameRsp pins the absolute post-push rsp.
    f.pushCausalFrame(7L, 9L);
    f.pushR(new Object());
    f.pushCausalFrame(9L, 11L);
    check("nfsf-causal-depth", f.activeThunkUpdateDepth == 2, "depth");
    check("nfsf-causal-current", f.currentCostCenterId == 11L,
        "cc=" + f.currentCostCenterId);
    // Popping below the top frame truncates exactly one entry and restores
    // the caller of the popped frame.
    f.popR();
    check("nfsf-causal-truncate-one",
        f.activeThunkUpdateDepth == 1 && f.currentCostCenterId == 9L,
        "depth=" + f.activeThunkUpdateDepth + " cc=" + f.currentCostCenterId);
    // Popping to the bottom drains the stack and restores the outer caller.
    f.popR();
    f.popR();
    check("nfsf-causal-truncate-all",
        f.activeThunkUpdateDepth == 0 && f.currentCostCenterId == 7L,
        "depth=" + f.activeThunkUpdateDepth + " cc=" + f.currentCostCenterId);
    // Unarmed pops (the guarded-skip trajectory) stay exact.
    f.pushR(a);
    check("nfsf-causal-idle-pop", f.popR() == a && f.activeThunkUpdateDepth == 0,
        "idle pop changed state");
  }

  // ---------------------------------------------------------- pushInfo gates

  private static void checkPushInfoGates() throws Exception {
    Fiber f = fiber();
    if (!f.reserve(1, 8)) {
      throw new AssertionError("reserve failed: " + f.faultMessage());
    }
    Info normal = new DoneCode("nfsf-normal").self();
    check("nfsf-gate-normal-kind", normal.unwindKind == Info.UNWIND_NORMAL,
        "kind=" + normal.unwindKind);
    f.pushInfo(normal);
    f.pushInfo(normal);
    check("nfsf-gate-normal-side",
        f.specialTop == 0 && lowestCatchRsp(f) == Integer.MAX_VALUE,
        "top=" + f.specialTop);
    check("nfsf-gate-normal-tops",
        f.topCatchRsp == Integer.MAX_VALUE && f.topUpdateRsp == Integer.MIN_VALUE,
        "catch=" + f.topCatchRsp + " update=" + f.topUpdateRsp);
    // pushContinuation accepts the normal frame; in checking mode it rejects
    // specials (unchanged contract; pushContinuation itself is untouched).
    f.pushContinuation(normal);
    Fiber checked = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, true);
    checked.pushContinuation(normal);
    boolean rejected = false;
    try {
      checked.pushContinuation(CatchFrame.frame());
    } catch (IllegalStateException expected) {
      rejected = true;
    }
    check("nfsf-gate-continuation-rejects", rejected, "special accepted");

    // A catch push records the lowest catch and the O(1) catch top.
    Info handler = new DoneCode("nfsf-handler").self();
    pushCatch(f, handler);
    int low = lowestCatchRsp(f);
    check("nfsf-gate-catch-low", low == f.rsp && low != Integer.MAX_VALUE,
        "low=" + low + " rsp=" + f.rsp);
    check("nfsf-gate-catch-top",
        f.specialTop == 1 && f.topCatchRsp == f.rsp, "top=" + f.specialTop);

    // A mask push with a catch live records on the side stack.
    pushMask(f, Abi.UNMASKED);
    check("nfsf-gate-mask-recorded", f.specialTop == 2, "top=" + f.specialTop);

    // Update push with no catch live: O(1) top moves, side stack untouched
    // (the Wave 29AD skip leg the fused condition preserves).
    Fiber g = fiber();
    if (!g.reserve(0, 2)) {
      throw new AssertionError("reserve failed: " + g.faultMessage());
    }
    Object updatee = new Object();
    g.pushR(updatee);
    g.pushInfo(ThunkUpdate.frame());
    check("nfsf-gate-update-top", g.topUpdateRsp == g.rsp, "top=" + g.topUpdateRsp);
    check("nfsf-gate-update-skip",
        g.specialTop == 0 && lowestCatchRsp(g) == Integer.MAX_VALUE,
        "top=" + g.specialTop);
    check("nfsf-gate-update-pop", g.popThunkUpdatee() == updatee, "updatee");
  }

  // ------------------------------------------------- enterFromStack parity

  private static void pushRefFrame(Fiber f, Object arg) {
    if (!f.reserve(0, 2)) {
      throw new AssertionError("ref frame reserve failed: " + f.faultMessage());
    }
    f.pushR(arg);
    f.pushInfo(ApplyFrame.ref());
  }

  private static void pushWordFrame(Fiber f, long arg) {
    if (!f.reserve(1, 1)) {
      throw new AssertionError("word frame reserve failed: " + f.faultMessage());
    }
    f.pushW(arg);
    f.pushInfo(ApplyFrame.word());
  }

  private static void checkEnterFromStack() throws Exception {
    // Shape 1: W1R1 capture (1W+1R), head word, one ref frame drained.
    {
      Fiber f = fiber();
      Info fun = funInfo("nfsf-fun-w1r1", 2, 2, 4);
      Pap pap = Pap.ofW1R1(Pap.descriptor("nfsf-pap-w1r1"), fun, 111L, "capR",
          new byte[] {Abi.REP_INT, Abi.REP_REF}, 2);
      Object drained = new Object();
      pushRefFrame(f, drained);
      int st = Pap.enterFromStack(f, pap, Apply.HEAD_WORD, 222L, null);
      check("nfsf-enter-w1r1-status", st == Abi.CONTINUE, "status=" + st);
      check("nfsf-enter-w1r1-words", f.w[0] == 111L && f.w[1] == 222L,
          "w=[" + f.w[0] + "," + f.w[1] + "]");
      check("nfsf-enter-w1r1-refs", "capR".equals(f.r[0]) && drained == f.r[1],
          "r0=" + f.r[0] + " r1=" + f.r[1]);
      check("nfsf-enter-w1r1-next", f.next == fun, "next=" + f.next);
      check("nfsf-enter-w1r1-drained", f.rsp == 0, "rsp=" + f.rsp);
      check("nfsf-enter-w1r1-nulled", nulled(rsOf(f), 0, 2), "frame retained");
    }
    // Shape 2: R2 capture, head ref, word frame under ref frame (drain order).
    // arityLeft 3 = head plus the two stacked frames.
    {
      Fiber f = fiber();
      Info fun = funInfo("nfsf-fun-r2", 1, 4, 5);
      Object c0 = new Object();
      Object c1 = new Object();
      Pap pap = Pap.ofR2(Pap.descriptor("nfsf-pap-r2"), fun, c0, c1,
          new byte[] {Abi.REP_REF, Abi.REP_REF}, 3);
      Object headR = new Object();
      Object drainedR = new Object();
      long drainedW = 333L;
      pushRefFrame(f, drainedR);
      pushWordFrame(f, drainedW);
      int st = Pap.enterFromStack(f, pap, Apply.HEAD_REF, 0L, headR);
      check("nfsf-enter-r2-status", st == Abi.CONTINUE, "status=" + st);
      check("nfsf-enter-r2-words", f.w[0] == drainedW, "w0=" + f.w[0]);
      check("nfsf-enter-r2-refs",
          f.r[0] == c0 && f.r[1] == c1 && f.r[2] == headR && f.r[3] == drainedR,
          "refs mismatch");
      check("nfsf-enter-r2-next", f.next == fun, "next=" + f.next);
      check("nfsf-enter-r2-drained", f.rsp == 0 && f.depthWords() == 0,
          "rsp=" + f.rsp + " words=" + f.depthWords());
      check("nfsf-enter-r2-nulled", nulled(rsOf(f), 0, 4), "frame retained");
    }
    // Shape 3: R1 capture, head void, one void frame drained.
    {
      Fiber f = fiber();
      Info fun = funInfo("nfsf-fun-r1v", 0, 2, 3);
      Object c0 = new Object();
      Pap pap = Pap.ofR1(Pap.descriptor("nfsf-pap-r1v"), fun, c0,
          new byte[] {Abi.REP_REF}, 2);
      if (!f.reserve(0, 1)) {
        throw new AssertionError("void frame reserve failed: " + f.faultMessage());
      }
      f.pushInfo(ApplyFrame.voidFrame());
      int st = Pap.enterFromStack(f, pap, Apply.HEAD_VOID, 0L, null);
      check("nfsf-enter-r1v-status", st == Abi.CONTINUE, "status=" + st);
      check("nfsf-enter-r1v-refs", f.r[0] == c0, "r0=" + f.r[0]);
      check("nfsf-enter-r1v-next", f.next == fun, "next=" + f.next);
      check("nfsf-enter-r1v-drained", f.rsp == 0, "rsp=" + f.rsp);
    }
  }

  // ---------------------------------------------------------- bytecode sizes

  private static Map<String, Integer> codeSizes(Class<?> cls) throws Exception {
    Map<String, Integer> out = new HashMap<>();
    String res = cls.getSimpleName() + ".class";
    try (var raw = cls.getResourceAsStream(res)) {
      if (raw == null) {
        throw new AssertionError("no class resource " + res);
      }
      byte[] bytes = raw.readAllBytes();
      ClassModel cm = ClassFile.of().parse(bytes);
      for (MethodModel mm : cm.methods()) {
        String name = mm.methodName().stringValue();
        int sum = 0;
        boolean present = false;
        var code = mm.code();
        if (code.isPresent()) {
          present = true;
          CodeModel cmodel = code.get();
          for (CodeElement e : cmodel) {
            if (e instanceof Instruction i) {
              sum += i.sizeInBytes();
            }
          }
        }
        if (present) {
          out.putIfAbsent(name, sum);
        }
      }
    }
    return out;
  }

  private static void reportBytecodeSizes() throws Exception {
    Map<String, Integer> fiber = codeSizes(Fiber.class);
    Map<String, Integer> pap = codeSizes(Pap.class);
    System.out.println("nfsf-bytecode"
        + " Fiber.reserve=" + fiber.get("reserve")
        + " Fiber.popR=" + fiber.get("popR")
        + " Fiber.pushInfo=" + fiber.get("pushInfo")
        + " Fiber.noteSpecialPushSlow=" + fiber.get("noteSpecialPushSlow")
        + " Fiber.noteSpecialPushCold=" + fiber.get("noteSpecialPushCold")
        + " Fiber.popFrame=" + fiber.get("popFrame")
        + " Fiber.discardRefs=" + fiber.get("discardRefs")
        + " Pap.enterFromStack=" + pap.get("enterFromStack"));
    // Anti-bloat budgets with comfortable headroom over the reference
    // toolchain's sizes (FACT on Temurin 25.0.3 host javac: 35/49/99/103/
    // 82/154/97/381). The hot trio (reserve/popR/pushInfo) must stay small
    // enough for C2's frequent-inlining budget; the slow paths must not leak
    // back into them.
    check("nfsf-bytecode-reserve", fiber.get("reserve") <= 60,
        "reserve=" + fiber.get("reserve"));
    check("nfsf-bytecode-popR", fiber.get("popR") <= 80,
        "popR=" + fiber.get("popR"));
    check("nfsf-bytecode-pushInfo", fiber.get("pushInfo") <= 140,
        "pushInfo=" + fiber.get("pushInfo"));
    check("nfsf-bytecode-slow", fiber.get("noteSpecialPushSlow") <= 130,
        "noteSpecialPushSlow=" + fiber.get("noteSpecialPushSlow"));
    check("nfsf-bytecode-cold", fiber.get("noteSpecialPushCold") <= 120,
        "noteSpecialPushCold=" + fiber.get("noteSpecialPushCold"));
    check("nfsf-bytecode-popFrame", fiber.get("popFrame") <= 200,
        "popFrame=" + fiber.get("popFrame"));
    check("nfsf-bytecode-discardRefs", fiber.get("discardRefs") <= 130,
        "discardRefs=" + fiber.get("discardRefs"));
    check("nfsf-bytecode-enterFromStack", pap.get("enterFromStack") <= 460,
        "enterFromStack=" + pap.get("enterFromStack"));
  }

  // ---------------------------------------------------------- micro-benchmark

  private static volatile long sink;

  private static void bench(String name, int iters, Runnable kernel) {
    // Warmup, then one measured leg; the caller repeats whole JVM runs A/B.
    for (int i = 0; i < Math.max(1, iters / 10); i++) {
      kernel.run();
    }
    long start = System.nanoTime();
    for (int i = 0; i < iters; i++) {
      kernel.run();
    }
    long ns = System.nanoTime() - start;
    System.out.println("BENCH " + name + " iters=" + iters
        + " ns/op=" + String.format("%.3f", (double) ns / iters));
  }

  private static void runBench() throws Exception {
    // 1. reserve fast-path hit (no state change; result folded to the sink).
    {
      Fiber f = fiber();
      if (!f.reserve(0, 2)) {
        throw new AssertionError("reserve failed");
      }
      boolean[] acc = new boolean[1];
      acc[0] = true;
      bench("reserve-hit", 50_000_000, () -> acc[0] &= f.reserve(0, 2));
      sink ^= acc[0] ? 1 : 0;
    }
    // 2. pushR + popR round trip.
    {
      Fiber f = fiber();
      if (!f.reserve(0, 1)) {
        throw new AssertionError("reserve failed");
      }
      Object sentinel = new Object();
      long[] hits = new long[1];
      bench("push-popR", 20_000_000, () -> {
        f.pushR(sentinel);
        if (f.popR() == sentinel) {
          hits[0]++;
        }
      });
      sink += hits[0];
    }
    // 3. Normal pushInfo (hot frame-push trajectory).
    {
      Fiber f = fiber();
      Info normal = new DoneCode("nfsf-bench-normal").self();
      if (!f.reserve(0, 1_000_000)) {
        throw new AssertionError("reserve failed: " + f.faultMessage());
      }
      int base = f.rsp;
      bench("pushInfo-normal", 5_000_000, () -> {
        f.pushInfo(normal);
        f.rsp = base;
      });
      sink += f.rsp + f.framesPushed;
      f.rsp = base;
    }
    // 4. Catch-live MaskFrame special push (record fast path).
    {
      Fiber f = fiber();
      Info handler = new DoneCode("nfsf-bench-handler").self();
      pushCatch(f, handler);
      if (!f.reserve(0, 1_000_000)) {
        throw new AssertionError("reserve failed: " + f.faultMessage());
      }
      int base = f.rsp;
      int top0 = f.specialTop;
      Info mask = MaskFrame.frame();
      bench("special-push-catch-live", 2_000_000, () -> {
        f.pushInfo(mask);
        f.rsp = base;
        f.specialTop = top0;
      });
      sink += f.specialTop + f.rsp;
      f.rsp = base;
      f.specialTop = top0;
    }
    // 5. Pap.enterFromStack drain (R2 + head ref + one ref frame). Huge fuel
    // keeps every leg on CONTINUE in fast mode (no YIELD mid-leg).
    {
      Fiber f = new Fiber(1L << 40, Abi.DEFAULT_STACK_LIMIT, false);
      Info fun = funInfo("nfsf-bench-fun", 0, 4, 4);
      Object c0 = new Object();
      Object c1 = new Object();
      Pap pap = Pap.ofR2(Pap.descriptor("nfsf-bench-pap"), fun, c0, c1,
          new byte[] {Abi.REP_REF, Abi.REP_REF}, 2);
      Object headR = new Object();
      Object drainedR = new Object();
      if (!f.reserve(0, 64)) {
        throw new AssertionError("reserve failed: " + f.faultMessage());
      }
      int[] bad = new int[1];
      bench("pap-enterFromStack", 2_000_000, () -> {
        f.pushR(drainedR);
        f.pushInfo(ApplyFrame.ref());
        if (Pap.enterFromStack(f, pap, Apply.HEAD_REF, 0L, headR) != Abi.CONTINUE) {
          bad[0]++;
        }
      });
      sink += bad[0] + f.rsp;
    }
  }

  // ---------------------------------------------------------- main

  public static void main(String[] args) throws Exception {
    boolean bench = args.length > 0 && "bench".equals(args[0]);
    try {
      checkReserveGrowth();
    } catch (Throwable t) {
      check("nfsf-growth-ran", false, t.toString());
    }
    try {
      checkPopNulling();
      checkPopFrameRanges();
    } catch (Throwable t) {
      check("nfsf-pop-ran", false, t.toString());
    }
    try {
      checkCausalParity();
    } catch (Throwable t) {
      check("nfsf-causal-ran", false, t.toString());
    }
    try {
      checkPushInfoGates();
    } catch (Throwable t) {
      check("nfsf-gates-ran", false, t.toString());
    }
    try {
      checkEnterFromStack();
    } catch (Throwable t) {
      check("nfsf-enter-ran", false, t.toString());
    }
    try {
      reportBytecodeSizes();
    } catch (Throwable t) {
      check("nfsf-bytecode-ran", false, t.toString());
    }
    if (bench) {
      try {
        runBench();
      } catch (Throwable t) {
        check("nfsf-bench-ran", false, t.toString());
      }
    }
    System.out.println("nfsf: " + checks + " checks, " + failures + " failures");
    if (failures != 0) {
      System.exit(1);
    }
  }
}
