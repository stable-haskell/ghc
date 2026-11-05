// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Focused pins for the partial {@code getApStackVal#} ({@link ApStackValOps}):
 * the miss arm (Con/thunk/Int-box/raw-object inputs echo {@code (0, input)}
 * identically for offsets {@code {0, 1, -1, huge}}, the offset never read,
 * the input never entered — including a thunk in {@link Thunk#INDIRECTION}
 * over a real {@link ApStack}, which echoes because its header is THUNK),
 * the hit arm over a real {@link AsyncUnwind}-built capture (flag {@code
 * (1, value)} at the mapping-pinned ref slots, loud {@code REFUSED} faults
 * for header/word-lane/null/Info/out-of-bounds/negative slots), the empty
 * capture, the entered miss (a formerly-valid slot, the header slot, and
 * invalid offsets all echo {@code (0, ap)} after entry — pinned native
 * header semantics, never a post-entry hit), the unlifted-carrier battery
 * over a second real capture (precise {@code REFUSED} for {@code Addr#},
 * vectors, and {@code MutVar#} in the resume bank, a preserved {@code
 * (1, fun)} hit for a valid FUNCTION Info, refusal for a THUNK Info) plus
 * hand-built single-payload refusals for every other classified carrier and
 * the unclassified arm, and bank/stack preservation on every path (a {@code
 * RETURN} writes exactly {@code w[0]}/{@code r[0]}, a {@code FAULT} only the
 * fault record).
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.ApStackValCheck}. Prints one deterministic summary line.
 */
public final class ApStackValCheck {
  private ApStackValCheck() {}

  private static int checks;
  private static final long SENTINEL = 0x123456789abcdef0L;
  private static final long[] ECHO_OFFSETS = {0, 1, -1, Long.MAX_VALUE, Long.MIN_VALUE};
  /**
   * Register-bank width under test. All flat slot offsets derive from this
   * (resume snap: header + bank + bank+1 refs), never from a literal width.
   */
  private static final int REG = Abi.REGISTER_CAPACITY;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("ApStackValCheck: " + name);
    }
    checks++;
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, false);
  }

  /** Thunk/body code that fails loud if the probe ever enters it. */
  private static final class NeverEntered extends Code {
    private final Info self;

    NeverEntered(String name) {
      this.self = Info.thunk(this, 0, name);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("ApStackValCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("ApStackValCheck: thunk info read");
    }
  }

  /** Benign continuation for the unwind fiber's {@code next} (never runs). */
  private static final class Nop extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "<apstack-val-next>", 0, 0, 0, 0);

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Con intBox(long value) {
    Info info = Info.constructor("ApStackVal.IntBox", 1, new byte[] {Abi.REP_INT});
    return Con.make(info, new long[] {value}, new Object[0]);
  }

  private static Con pairCon(Object fst, Object snd) {
    Info info = Info.constructor("ApStackVal.Pair", 1, new byte[] {Abi.REP_REF, Abi.REP_REF});
    return Con.make(info, new long[0], new Object[] {fst, snd});
  }

  private static void expectEcho(String name, Object value) {
    for (long offset : ECHO_OFFSETS) {
      Fiber f = fiber();
      Object marker = new Object();
      f.w[0] = SENTINEL;
      f.w[1] = SENTINEL;
      f.r[0] = marker;
      f.r[1] = marker;
      int status = ApStackValOps.get(f, value, offset);
      String at = name + " @" + offset;
      check(at + " status", status == Abi.RETURN);
      check(at + " flag", f.w[0] == 0);
      check(at + " identical echo", f.r[0] == value);
      check(at + " preserves w1", f.w[1] == SENTINEL);
      check(at + " preserves r1", f.r[1] == marker);
      check(at + " stack untouched",
          f.stackDepthWords() == 0 && f.stackDepthRefs() == 0 && f.faultMessage() == null);
    }
  }

  private static void expectNullRefusals() {
    Fiber f = fiber();
    try {
      ApStackValOps.get(f, null, 0);
      throw new AssertionError("ApStackValCheck: null closure accepted");
    } catch (NullPointerException expected) {
      check("null closure names the primop",
          expected.getMessage() != null && expected.getMessage().contains("getApStackVal#"));
    }
    try {
      ApStackValOps.get(null, intBox(1), 0);
      throw new AssertionError("ApStackValCheck: null fiber accepted");
    } catch (NullPointerException expected) {
      check("null fiber names the primop",
          expected.getMessage() != null && expected.getMessage().contains("getApStackVal#"));
    }
  }

  /** A real async-unwind capture plus the guest values it must expose. */
  private record RealCapture(ApStack ap, Con regA, Con regB, Con shower) {}

  /**
   * Build a genuine {@link AsyncUnwind} capture: one claimed updatee with a
   * mask frame, an apply/ref frame carrying a known constructor, and an
   * apply/word frame above the update, plus two known live ref registers and
   * one nonzero word register feeding the resume snap.
   */
  private static RealCapture buildReal() {
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = s.newFiber(0);
      f.pushInfo(Stop.frame(0, 0));
      Thunk t = new Thunk(new NeverEntered("apstack-val-updatee").entry());
      check("real: claim", t.tryClaimForTest());
      t.installUpdateFrameForTest(f);
      f.mask = Abi.UNMASKED;
      check("real: mask push", MaskFrame.push(f, 0x5a5a));
      Con shower = intBox(0x5eED);
      if (!f.reserve(0, 2)) {
        throw new AssertionError("ApStackValCheck: real ref reserve: " + f.faultMessage());
      }
      f.pushR(shower);
      f.pushInfo(ApplyFrame.ref());
      if (!f.reserve(1, 1)) {
        throw new AssertionError("ApStackValCheck: real word reserve: " + f.faultMessage());
      }
      f.pushW(0xC0FFEEL);
      f.pushInfo(ApplyFrame.word());
      Con regA = intBox(0xA1);
      Con regB = pairCon(intBox(1), intBox(2));
      f.next = new Nop().entry();
      f.r[0] = regA;
      f.r[1] = regB;
      f.w[0] = 0xBEEFL;
      f.raised = new HsException(HsException.USER, "apstack-val-probe");
      f.deliveringAsync = true;
      AsyncUnwind.run(f);
      check("real: updatee indirect", t.stateAcquire() == Thunk.INDIRECTION);
      check("real: payload is ApStack", t.payload() instanceof ApStack);
      ApStack ap = (ApStack) t.payload();
      check("real: four frames", ap.frameCount() == 4);
      check("real: not entered", !ap.isEntered());
      return new RealCapture(ap, regA, regB, shower);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (IllegalStateException ignored) {
        // Never bound; directly-driven unwind path.
      }
    }
  }

  /** Pin the bottom-first capture shape the flat offsets assume. */
  private static void pinCaptureShape(RealCapture real) {
    List<ApStack.FrameSnap> frames = real.ap.frames();
    ApStack.FrameSnap bottom = frames.get(0);
    ApStack.FrameSnap ref = frames.get(1);
    ApStack.FrameSnap word = frames.get(2);
    ApStack.FrameSnap resume = frames.get(3);
    check("shape: bottom is mask",
        bottom.info == MaskFrame.frame() && bottom.words.length == 1 && bottom.refs.length == 0
            && bottom.words[0] == 0x5a5a);
    check("shape: ref frame",
        ref.info == ApplyFrame.ref() && ref.words.length == 0 && ref.refs.length == 1
            && ref.refs[0] == real.shower);
    check("shape: word frame",
        word.info == ApplyFrame.word() && word.words.length == 1 && word.refs.length == 0
            && word.words[0] == 0xC0FFEE);
    check("shape: top is resume",
        resume.info == AsyncResume.frame()
            && resume.words.length == Abi.REGISTER_CAPACITY
            && resume.refs.length == Abi.REGISTER_CAPACITY + 1
            && resume.words[0] == 0xBEEFL
            && resume.refs[0] == real.regA && resume.refs[1] == real.regB
            && resume.refs[2] == null && resume.refs[Abi.REGISTER_CAPACITY] instanceof Info);
  }

  private static void expectHit(String name, ApStack ap, long offset, Object expected) {
    Fiber f = fiber();
    Object marker = new Object();
    f.w[0] = SENTINEL;
    f.w[1] = SENTINEL;
    f.r[0] = marker;
    f.r[1] = marker;
    int status = ApStackValOps.get(f, ap, offset);
    check(name + " status", status == Abi.RETURN);
    check(name + " flag", f.w[0] == 1);
    check(name + " identical value", f.r[0] == expected);
    check(name + " preserves w1", f.w[1] == SENTINEL);
    check(name + " preserves r1", f.r[1] == marker);
    check(name + " stack untouched",
        f.stackDepthWords() == 0 && f.stackDepthRefs() == 0 && f.faultMessage() == null);
  }

  private static void expectFault(String name, ApStack ap, long offset, String needle) {
    Fiber f = fiber();
    Object marker = new Object();
    f.w[0] = SENTINEL;
    f.r[0] = marker;
    int status = ApStackValOps.get(f, ap, offset);
    check(name + " status", status == Abi.FAULT);
    check(name + " needle",
        f.faultMessage() != null && f.faultMessage().contains("getApStackVal#")
            && f.faultMessage().contains("REFUSED") && f.faultMessage().contains(needle));
    check(name + " never flag zero", f.w[0] == SENTINEL);
    check(name + " never value", f.r[0] == marker);
    check(name + " stack untouched",
        f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
  }

  /**
   * Top-first runs over the real capture: resume {@code 1+REG+(REG+1)} slots
   * at 0, apply/word {@code 1+1+0 = 2} at {@code 2*REG+2}, apply/ref {@code
   * 1+0+1 = 2} at {@code 2*REG+4}, mask {@code 1+1+0 = 2} at {@code
   * 2*REG+6}; extent {@code 2*REG+8}.
   */
  private static void hitBattery(RealCapture real) {
    expectHit("hit regA", real.ap, REG + 1, real.regA);
    expectHit("hit regB", real.ap, REG + 2, real.regB);
    expectHit("hit shower", real.ap, 2 * REG + 5, real.shower);
  }

  private static void faultBattery(RealCapture real) {
    expectFault("fault negative", real.ap, -1, "negative");
    expectFault("fault min", real.ap, Long.MIN_VALUE, "negative");
    expectFault("fault resume header", real.ap, 0, "header slot");
    expectFault("fault resume word0", real.ap, 1, "word-lane slot");
    expectFault("fault resume word-top", real.ap, REG, "word-lane slot");
    expectFault("fault null reg", real.ap, REG + 3, "null ref slot");
    expectFault("fault receiver info", real.ap, 2 * REG + 1, "Info ref slot");
    expectFault("fault word header", real.ap, 2 * REG + 2, "header slot");
    expectFault("fault word lane", real.ap, 2 * REG + 3, "word-lane slot");
    expectFault("fault ref header", real.ap, 2 * REG + 4, "header slot");
    expectFault("fault mask header", real.ap, 2 * REG + 6, "header slot");
    expectFault("fault mask word", real.ap, 2 * REG + 7, "word-lane slot");
    expectFault("fault past end", real.ap, 2 * REG + 8, "out of bounds");
    expectFault("fault huge", real.ap, Long.MAX_VALUE, "out of bounds");
  }

  private static void emptyCapture() {
    ApStack ap = new ApStack(List.of());
    expectFault("empty zero", ap, 0, "out of bounds");
    expectFault("empty negative", ap, -1, "negative");
    expectFault("empty positive", ap, 42, "out of bounds");
  }

  private static void expectEnteredEcho(String name, ApStack ap, long offset) {
    Fiber f = fiber();
    Object marker = new Object();
    f.w[0] = SENTINEL;
    f.w[1] = SENTINEL;
    f.r[0] = marker;
    f.r[1] = marker;
    int status = ApStackValOps.get(f, ap, offset);
    check(name + " status", status == Abi.RETURN);
    check(name + " flag", f.w[0] == 0);
    check(name + " identical echo", f.r[0] == ap);
    check(name + " preserves w1", f.w[1] == SENTINEL);
    check(name + " preserves r1", f.r[1] == marker);
    check(name + " stack untouched",
        f.stackDepthWords() == 0 && f.stackDepthRefs() == 0 && f.faultMessage() == null);
  }

  /**
   * Pinned native header semantics (entry whiteholes/blackholes the AP_STACK
   * header, pinned {@code Apply.cmm:690-698}; the header check then takes the
   * miss arm, pinned {@code PrimOps.cmm:2486-2490}): once entered, every query
   * misses with {@code (0, ap)} and the offset is never read — a
   * formerly-valid slot, the header slot, an out-of-bounds offset, a negative
   * offset, and a huge offset all echo identically. Never a post-entry hit.
   */
  private static void enteredMisses(RealCapture real) {
    check("entered: pre-entry seam", !real.ap.isEntered());
    Fiber g = fiber();
    int entered = real.ap.entry().code.run(0, g);
    check("entered: restore runs", entered == Abi.RETURN);
    check("entered: seam observes entry", real.ap.isEntered());
    expectEnteredEcho("entered: formerly-valid slot", real.ap, 2 * REG + 5);
    expectEnteredEcho("entered: header slot", real.ap, 0);
    expectEnteredEcho("entered: past end", real.ap, 2 * REG + 8);
    expectEnteredEcho("entered: negative", real.ap, -1);
    expectEnteredEcho("entered: huge", real.ap, Long.MAX_VALUE);
  }

  /** A real async-unwind capture with unlifted carriers in the resume bank. */
  private record CarrierCapture(
      ApStack ap, Addr addr, VecCarrier vec, MutVar cell, Info fun, Info thunkInfo) {}

  /** A saturated function value: FUNCTION Info with positive formal arity. */
  private static Info funInfo() {
    return Info.blockWithFormal(
        new Nop(), 0, Abi.FUNCTION, "<apstack-val-fun>", 0, 1, 2, 0, 1);
  }

  /**
   * Build a genuine {@link AsyncUnwind} capture like {@link #buildReal} (same
   * frames-above-update stack, same live registers in {@code r[0..1]}), plus
   * an {@code Addr#}, a SIMD vector, and a {@code MutVar#} cell in {@code
   * r[2..4]}, a valid FUNCTION Info in {@code r[5]}, and a THUNK Info in
   * {@code r[6]}. The mapped slots are offsets {@code REG+3..REG+7}.
   */
  private static CarrierCapture buildRealWithCarriers() {
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = s.newFiber(0);
      f.pushInfo(Stop.frame(0, 0));
      Thunk t = new Thunk(new NeverEntered("apstack-val-carrier-updatee").entry());
      check("carrier: claim", t.tryClaimForTest());
      t.installUpdateFrameForTest(f);
      f.mask = Abi.UNMASKED;
      check("carrier: mask push", MaskFrame.push(f, 0x5a5a));
      Con shower = intBox(0x5eED);
      if (!f.reserve(0, 2)) {
        throw new AssertionError("ApStackValCheck: carrier ref reserve: " + f.faultMessage());
      }
      f.pushR(shower);
      f.pushInfo(ApplyFrame.ref());
      if (!f.reserve(1, 1)) {
        throw new AssertionError("ApStackValCheck: carrier word reserve: " + f.faultMessage());
      }
      f.pushW(0xC0FFEEL);
      f.pushInfo(ApplyFrame.word());
      f.next = new Nop().entry();
      f.r[0] = intBox(0xA1);
      f.r[1] = pairCon(intBox(1), intBox(2));
      Addr addr = Addr.pure(0xAD1L);
      VecCarrier vec = VecCarrier.of(VecCarrier.Kind.I32x4, new long[] {1, 2, 3, 4});
      MutVar cell = new MutVar(intBox(5));
      Info fun = funInfo();
      Info thunkInfo =
          Info.thunk(new NeverEntered("apstack-val-thunkinfo"), 0, "ApStackVal.ThunkInfo");
      f.r[2] = addr;
      f.r[3] = vec;
      f.r[4] = cell;
      f.r[5] = fun;
      f.r[6] = thunkInfo;
      f.w[0] = 0xBEEFL;
      f.raised = new HsException(HsException.USER, "apstack-val-carrier-probe");
      f.deliveringAsync = true;
      AsyncUnwind.run(f);
      check("carrier: updatee indirect", t.stateAcquire() == Thunk.INDIRECTION);
      check("carrier: payload is ApStack", t.payload() instanceof ApStack);
      ApStack ap = (ApStack) t.payload();
      check("carrier: four frames", ap.frameCount() == 4);
      check("carrier: not entered", !ap.isEntered());
      return new CarrierCapture(ap, addr, vec, cell, fun, thunkInfo);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (IllegalStateException ignored) {
        // Never bound; directly-driven unwind path.
      }
    }
  }

  /** Pin the carrier capture shape the carrier offsets assume. */
  private static void pinCarrierShape(CarrierCapture carrier) {
    List<ApStack.FrameSnap> frames = carrier.ap.frames();
    ApStack.FrameSnap resume = frames.get(3);
    check("carrier shape: four frames", frames.size() == 4);
    check("carrier shape: top is resume",
        resume.info == AsyncResume.frame()
            && resume.words.length == Abi.REGISTER_CAPACITY
            && resume.refs.length == Abi.REGISTER_CAPACITY + 1);
    check("carrier shape: addr in bank", resume.refs[2] == carrier.addr);
    check("carrier shape: vector in bank", resume.refs[3] == carrier.vec);
    check("carrier shape: mutvar in bank", resume.refs[4] == carrier.cell);
    check("carrier shape: fun in bank", resume.refs[5] == carrier.fun);
    check("carrier shape: thunk-info in bank", resume.refs[6] == carrier.thunkInfo);
  }

  /**
   * The resume bank copies whole registers, so unlifted carriers captured
   * there refuse precisely — never {@code (1, Addr)}. The valid FUNCTION
   * Info is preserved as a real value; the THUNK Info refuses as metadata.
   */
  private static void carrierBattery(CarrierCapture carrier) {
    expectFault("carrier addr", carrier.ap, REG + 3, "Addr#");
    expectFault("carrier vector", carrier.ap, REG + 4, "vector");
    expectFault("carrier mutvar", carrier.ap, REG + 5, "MutVar#");
    expectHit("carrier fun", carrier.ap, REG + 6, carrier.fun);
    expectFault("carrier thunk-info", carrier.ap, REG + 7, "Info ref slot");
  }

  /** Minimal single-frame carrier: one apply/ref frame, payload at index 1. */
  private static ApStack singlePayload(Object payload) {
    return new ApStack(List.of(
        new ApStack.FrameSnap(ApplyFrame.ref(), new long[0], new Object[] {payload})));
  }

  /**
   * Hand-built single-payload refusals for every remaining classified carrier,
   * the suspended-ApStack arm, and the unclassified fail-closed arm — plus the
   * Thunk/Pap positive arms (a fresh thunk and a PAP read as themselves).
   */
  private static void handCarrierBattery() {
    expectFault("hand bytearray", singlePayload(new ByteArray(8)), 1, "ByteArray#");
    expectFault("hand hsarray",
        singlePayload(HsArray.newFilled(1, intBox(3))), 1, "Array#");
    expectFault("hand mvar", singlePayload(new MVar()), 1, "MVar#");
    expectFault("hand tvar",
        singlePayload(new TVar(intBox(4), new ArrayList<String>())), 1, "TVar#");
    Fiber wf = fiber();
    int weakStatus = Weak.mkNoFinalizer(wf, intBox(1), intBox(2));
    check("hand: weak builds", weakStatus != Abi.FAULT && wf.r[0] instanceof Weak);
    expectFault("hand weak", singlePayload(wf.r[0]), 1, "Weak#");
    ByteArray instrs = new ByteArray(6);
    byte[] program = {11, 0, 0, 0, 58, 0};
    for (int i = 0; i < program.length; i++) {
      instrs.writeInt8(i, program[i]);
    }
    Bco bco = new Bco(
        instrs, new ByteArray(0), HsArray.newFilled(1, intBox(9)), 0L, new long[] {0L});
    expectFault("hand bco", singlePayload(bco), 1, "BCO#");
    expectFault("hand threadid", singlePayload(schedulerThreadId()), 1, "ThreadId#");
    expectFault("hand prompttag", singlePayload(PromptTag.fresh()), 1, "PromptTag#");
    CompactBlockAccounting.Region region = CompactBlockAccounting.newRegion(4096);
    CompactRegion compact =
        new CompactRegion(new byte[(int) region.totalGroupAllocatorBytes()], region);
    expectFault("hand compact", singlePayload(compact), 1, "Compact#");
    expectFault("hand stableptr",
        singlePayload(new StableTable().mkPtr(intBox(6))), 1, "StablePtr#");
    expectFault("hand apstack", singlePayload(new ApStack(List.of())), 1, "suspended ApStack");
    expectFault("hand foreign", singlePayload(new Object()), 1, "unclassified");
    Thunk fresh = new Thunk(new NeverEntered("apstack-val-payload").entry());
    expectHit("hand thunk", singlePayload(fresh), 1, fresh);
    Info papInfo = Info.block(new Nop(), 0, Abi.PAP, "<apstack-val-pap>", 0, 0, 0, 0);
    Pap pap = new Pap(papInfo, funInfo(), new long[0], new Object[0], new byte[0], 1);
    expectHit("hand pap", singlePayload(pap), 1, pap);
  }

  /** A scheduler-owned {@code ThreadId#} holder for the carrier battery. */
  private static ThreadId schedulerThreadId() {
    Scheduler s = new Scheduler(1);
    try {
      return ThreadId.forFiber(s.newFiber(0));
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (IllegalStateException ignored) {
        // Never bound; holder survives the unbind.
      }
    }
  }

  public static void main(String[] args) {
    RealCapture real = buildReal();
    pinCaptureShape(real);
    expectEcho("echo c0", Con.make(
        Info.constructor("ApStackVal.Unit", 1, new byte[0]), new long[0], new Object[0]));
    expectEcho("echo int-box", intBox(41));
    expectEcho("echo pair", pairCon(intBox(1), intBox(2)));
    expectEcho("echo unevaluated", new Thunk(new NeverEntered("apstack-val-fresh").entry()));
    Thunk claimed = new Thunk(new NeverEntered("apstack-val-hole").entry());
    check("echo: hole claim", claimed.tryClaimForTest());
    expectEcho("echo blackhole", claimed);
    Thunk indirect = new Thunk(new NeverEntered("apstack-val-ind").entry());
    check("echo: value claim", indirect.tryClaimForTest());
    Con target = intBox(7);
    indirect.publish(target);
    expectEcho("echo indirection", indirect);
    Thunk suspended = new Thunk(new NeverEntered("apstack-val-susp").entry());
    check("echo: suspension claim", suspended.tryClaimForTest());
    suspended.publishApStack(real.ap);
    expectEcho("echo thunk-over-apstack", suspended);
    expectEcho("echo foreign object", new Object());
    expectNullRefusals();
    hitBattery(real);
    faultBattery(real);
    emptyCapture();
    CarrierCapture carrier = buildRealWithCarriers();
    pinCarrierShape(carrier);
    carrierBattery(carrier);
    handCarrierBattery();
    enteredMisses(real);
    System.out.println("apstack-val-checks " + checks);
  }
}
