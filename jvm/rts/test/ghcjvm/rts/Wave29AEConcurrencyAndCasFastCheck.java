// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;

/**
 * Wave 29AE zero-stack-tax concurrency + catch checks: the three approved
 * allocation/call cuts that keep every stack push/pop body, guard shape, and
 * frame geometry untouched (no {@code pushR}/{@code popR}/{@code pushW}
 * change, no {@code pushInfo} guard reshape, no new flags).
 *
 * <ul>
 *   <li>Atomic CAS inline {@code VarHandle.compareAndExchange} + unboxed
 *       status: {@code MutVar.casStatus} reports the GHC flag ({@code 0}
 *       swapped, {@code 1} no swap) as an unboxed {@code int} with the exact
 *       holder-transparent match of {@code compareAndExchange}; the
 *       {@code casMutVar#} emitter keeps the same verdict with a
 *       raw-identity fast path that skips both {@code derefLinkHolder}
 *       resolves on the uncontended hit ({@code derefLinkHolder} is pure, so
 *       raw identity proves the transparent match).</li>
 *   <li>MVar/thread-ring handoff fusion: {@code writeHandoffRefs01} stages
 *       slots 0+1 with one mount check and two plain stores — the same
 *       post-state as the sequential pair on mounted (array lane) and parked
 *       (fields + overflow mirror) fibers, structurally allocation-free
 *       (slots 0/1 never touch the overflow bank). The uncontended
 *       single-CAS {@code put}/{@code take} and the contended park/wake
 *       hand-off keep exact payload delivery.</li>
 *   <li>Catch-unwind per-iteration cut: {@code unwindRangeFastScanCatch}
 *       skips the hinted slot in its top-down scan — the slot just proved
 *       non-catch on the same array with no interleaving write — so hinted
 *       raises skip one probe pair per scan; hinted and unhinted raises
 *       reach identical handler verdicts on on-top and below-top shapes.</li>
 * </ul>
 *
 * <p>Pure in-process RTS check, mode-agnostic. Reads no system properties, so
 * it adds no flag-sprawl registry entries.
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave29AEConcurrencyAndCasFastCheck}.
 */
public final class Wave29AEConcurrencyAndCasFastCheck {
  private Wave29AEConcurrencyAndCasFastCheck() {}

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

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  // -------------------------------------------------------- bytecode budget

  private static int codeSize(Class<?> c, String method) throws Exception {
    String res = c.getSimpleName() + ".class";
    try (var raw = c.getResourceAsStream(res)) {
      if (raw == null) {
        throw new AssertionError("no class resource " + res);
      }
      byte[] bytes = raw.readAllBytes();
      ClassModel cm = ClassFile.of().parse(bytes);
      for (MethodModel mm : cm.methods()) {
        if (!mm.methodName().stringValue().equals(method)) {
          continue;
        }
        var code = mm.code();
        if (code.isEmpty()) {
          return -1;
        }
        CodeModel cmodel = code.get();
        int sum = 0;
        for (CodeElement e : cmodel) {
          if (e instanceof Instruction i) {
            sum += i.sizeInBytes();
          }
        }
        return sum;
      }
    }
    return -1;
  }

  private static void budgets() throws Exception {
    // All three hot entries stay well under HotSpot C2 FreqInlineSize (325B)
    // so the JIT can inline them at every call site.
    int cas = codeSize(MutVar.class, "casStatus");
    check("ae-cas-present", cas >= 0, "missing");
    check("ae-cas-tiny", cas >= 0 && cas <= 325, "casStatus=" + cas);
    System.out.println("ae-bytecode casStatus=" + cas);
    int handoff = codeSize(Fiber.class, "writeHandoffRefs01");
    check("ae-handoff-present", handoff >= 0, "missing");
    check("ae-handoff-tiny", handoff >= 0 && handoff <= 325, "writeHandoffRefs01=" + handoff);
    System.out.println("ae-bytecode writeHandoffRefs01=" + handoff);
    int scan = codeSize(Fiber.class, "unwindRangeFastScanCatch");
    check("ae-scan-present", scan >= 0, "missing");
    check("ae-scan-tiny", scan >= 0 && scan <= 325, "unwindRangeFastScanCatch=" + scan);
    System.out.println("ae-bytecode unwindRangeFastScanCatch=" + scan);
  }

  // ------------------------------------------------------- casStatus

  private static void casStatus() {
    MutVar mv = new MutVar(new Object());
    Object expect = new Object();
    Object update = new Object();
    mv.write(expect);

    // Uncontended hit: flag 0, cell updated, no witness escapes.
    check("ae-cas-hit", mv.casStatus(expect, update) == 0);
    check("ae-cas-hit-cell", mv.read() == update, String.valueOf(mv.read()));

    // Mismatch: flag 1, cell untouched.
    Object other = new Object();
    check("ae-cas-miss", mv.casStatus(expect, update) == 1);
    check("ae-cas-miss-cell", mv.read() == update, String.valueOf(mv.read()));
    check("ae-cas-miss-other", mv.casStatus(other, expect) == 1);

    // Verdict parity with compareAndExchange over a hit/miss matrix: the
    // unboxed flag matches (prev == expect) on every shape.
    Object[] cells = {new Object(), new Object(), new Object()};
    Object[] expects = {cells[0], new Object(), cells[2]};
    Object fresh = new Object();
    for (int i = 0; i < cells.length; i++) {
      MutVar a = new MutVar(cells[i]);
      MutVar b = new MutVar(cells[i]);
      Object prev = a.compareAndExchange(expects[i], fresh);
      int flag = b.casStatus(expects[i], fresh);
      boolean expectHit = (prev == Thunk.derefLinkHolder(expects[i]));
      check("ae-cas-parity-" + i, (flag == 0) == expectHit,
          "flag=" + flag + " expectHit=" + expectHit);
      check("ae-cas-parity-cell-" + i, a.read() == b.read());
    }

    // derefLinkHolder reflexivity: the pure-function premise the emitter's
    // raw-identity fast path relies on (same input, same output, no entry).
    for (int i = 0; i < cells.length; i++) {
      Object x = cells[i];
      check("ae-cas-pure-" + i,
          Thunk.derefLinkHolder(x) == Thunk.derefLinkHolder(x));
    }
  }

  // ------------------------------------------------------- handoff fusion

  private static void handoffFusion() {
    // Parked fiber: fused write matches the sequential pair exactly,
    // including the overflow mirror when present.
    Fiber parked = fiber();
    Object v = new Object();
    parked.writeHandoffRef(0, v);
    parked.writeHandoffRef(1, null);
    Object e0 = parked.readHandoffRef(0);
    Object e1 = parked.readHandoffRef(1);
    Fiber fused = fiber();
    fused.writeHandoffRefs01(v, null);
    check("ae-handoff-parked-0", fused.readHandoffRef(0) == e0);
    check("ae-handoff-parked-1", fused.readHandoffRef(1) == e1);
    check("ae-handoff-parked-payload", fused.readHandoffRef(0) == v);
    fused.writeHandoffRefs01(null, null);
    check("ae-handoff-parked-clear",
        fused.readHandoffRef(0) == null && fused.readHandoffRef(1) == null);

    // Unmounted (scheduled, parked-lane) fibers: fused write matches the
    // sequential pair on the parkR fields, with and without an overflow
    // mirror present (slot-2 staging grows the bank first).
    Fiber u1 = Fiber.newScheduledFiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    Fiber u2 = Fiber.newScheduledFiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    Object w = new Object();
    u1.writeHandoffRef(0, w);
    u1.writeHandoffRef(1, null);
    u2.writeHandoffRefs01(w, null);
    check("ae-handoff-unmounted-0", u2.readHandoffRef(0) == u1.readHandoffRef(0));
    check("ae-handoff-unmounted-1", u2.readHandoffRef(1) == u1.readHandoffRef(1));
    Object spill = new Object();
    u1.writeHandoffRef(2, spill);
    u2.writeHandoffRef(2, spill);
    u1.writeHandoffRef(0, w);
    u1.writeHandoffRef(1, spill);
    u2.writeHandoffRefs01(w, spill);
    check("ae-handoff-mirror-0", u2.readHandoffRef(0) == u1.readHandoffRef(0));
    check("ae-handoff-mirror-1", u2.readHandoffRef(1) == u1.readHandoffRef(1));
    check("ae-handoff-mirror-2", u2.readHandoffRef(2) == spill);

    // Uncontended MVar put/take round trip exercises the fused consumePut
    // path and keeps exact payload delivery with cleared registers.
    MVar m = new MVar();
    Fiber f = fiber();
    f.r[1] = v;
    check("ae-handoff-put", m.put(f) == Abi.CONTINUE, "st=" + f.state);
    Fiber g = fiber();
    check("ae-handoff-take", m.take(g) == Abi.CONTINUE, "st=" + g.state);
    check("ae-handoff-payload", g.r[0] == v);
    check("ae-handoff-take-clears", g.r[1] == null);
  }

  private static Fiber mounted(Scheduler s, Capability cap) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
    f.scheduler = s;
    f.capId = 0;
    f.mountedCap = cap;
    f.pushInfo(Stop.frame(0, 1));
    f.next = ContinueResume.frame();
    return f;
  }

  private static void enterRunning(Fiber f) {
    if (f.state == FiberState.READY) {
      f.state = FiberState.RUNNING;
    }
  }

  private static void contendedHandoff() {
    RtsSwitchPoints.resetForTests();
    try {
      Scheduler s = new Scheduler(1);
      Capability cap = s.caps.get(0);
      MVar m = new MVar();
      Fiber taker = mounted(s, cap);
      enterRunning(taker);
      check("ae-handoff-park", m.take(taker) == Abi.BLOCK, String.valueOf(taker.state));
      Object payload = new Object();
      Fiber putter = mounted(s, cap);
      enterRunning(putter);
      putter.r[1] = payload;
      check("ae-handoff-wake-put", m.put(putter) == Abi.CONTINUE);
      cap.drainInbox();
      check("ae-handoff-woke", taker.state == FiberState.READY, String.valueOf(taker.state));
      check("ae-handoff-woke-payload", taker.r[0] == payload,
          String.valueOf(taker.r[0]));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------- unwind scan hint

  /** Default-unwind pop-catch return point (never overrides unwind). */
  private static final class PopCode extends Code {
    static final PopCode CODE = new PopCode();
    static final Info POP = Info.block(CODE, 0, Abi.RETURN_POINT, "<ae-pop>", 0, 0, 0, 1);

    @Override
    public int run(int label, Fiber f) {
      return f.fault("RETURN into <ae-pop>");
    }

    @Override
    public Info info(int label) {
      return POP;
    }
  }

  private static Fiber catchNest(boolean withAboveMask) {
    Fiber f = fiber();
    f.pushInfo(Stop.frame(0, 0));
    if (!MaskFrame.push(f, Abi.UNMASKED)) {
      throw new AssertionError("mask reserve failed");
    }
    if (!CatchFrame.pushCompiledWithPop(f, CatchFrame.standardTrampoline(), new Object(),
        Abi.MASKED_INTERRUPTIBLE, PopCode.POP)) {
      throw new AssertionError("catch reserve failed");
    }
    if (withAboveMask) {
      if (!MaskFrame.push(f, Abi.UNMASKED)) {
        throw new AssertionError("above-mask reserve failed");
      }
    }
    return f;
  }

  private static void unwindScanHint() {
    // On-top handler: hinted and unhinted raises agree.
    Object p1 = new Object();
    Fiber hinted = catchNest(false);
    check("ae-scan-hint-live", hinted.syncCatchHint >= 0, "hint=" + hinted.syncCatchHint);
    int s1 = hinted.raiseUser(p1);
    Object p2 = new Object();
    Fiber unhinted = catchNest(false);
    unhinted.syncCatchHint = -1;
    int s2 = unhinted.raiseUser(p2);
    check("ae-scan-ontop-status", s1 == Abi.RAISE && s2 == Abi.RAISE, s1 + "/" + s2);
    check("ae-scan-ontop-top",
        hinted.topInfo() == CatchFrame.compiledFrame()
            && unhinted.topInfo() == CatchFrame.compiledFrame(),
        hinted.topInfo() + "/" + unhinted.topInfo());
    check("ae-scan-ontop-payload",
        hinted.raised != null && hinted.raised.payload() == p1
            && unhinted.raised != null && unhinted.raised.payload() == p2,
        "payload mismatch");

    // Below-top handler (properly pushed MaskFrame above the catch): hinted
    // and unhinted raises agree on topInfo, rsp, mask, and payload (and reach
    // CatchFrame directly when fastRuntime unwindRangeFast is active).
    Object q1 = new Object();
    Fiber wh = catchNest(true);
    int w1 = wh.raiseUser(q1);
    Object q2 = new Object();
    Fiber wu = catchNest(true);
    wu.syncCatchHint = -1;
    int w2 = wu.raiseUser(q2);
    check("ae-scan-walk-status", w1 == Abi.RAISE && w2 == Abi.RAISE, w1 + "/" + w2);
    check("ae-scan-walk-top",
        wh.topInfo() == wu.topInfo() && wh.rsp == wu.rsp && wh.mask == wu.mask,
        wh.topInfo() + " vs " + wu.topInfo());
    check("ae-scan-walk-payload",
        wh.raised != null && wh.raised.payload() == q1
            && wu.raised != null && wu.raised.payload() == q2,
        "walk payload mismatch");
  }

  // ------------------------------------------------------------------ main

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      throw new IllegalArgumentException("no args");
    }
    System.out.println("w29ae-mode");
    budgets();
    casStatus();
    handoffFusion();
    contendedHandoff();
    unwindScanHint();
    System.out.println("wave29ae-concurrency-and-cas-fast " + checks + " checks failures "
        + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
