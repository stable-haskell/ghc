// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * {@link ThreadLabelOps} units (Lane A thread-labels): L1 alias set/get
 * roundtrips, unset reads, relabel, cross-fiber isolation, DONE retention,
 * the affinity/binding split over scheduler-owned fibers posed directly,
 * and the null tripwires.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -Xverify:all -cp <classes>
 * ghcjvm.rts.ThreadLabelOpsCheck}.
 */
public final class ThreadLabelOpsCheck {
  private ThreadLabelOpsCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static final class NeverCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during threadlabel check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final NeverCode NEVER = new NeverCode();
  private static final Info DUMMY =
      Info.blockWithFormal(NEVER, 0, Abi.FUNCTION, "threadlabel-dummy", 0, 0, 0, 0, 0);

  private static Fiber root(Scheduler s) {
    return s.newRoot(0, 1000, 64, false, DUMMY, false);
  }

  private static void expectThrow(String name, Class<? extends Throwable> want, Runnable body) {
    try {
      body.run();
    } catch (Throwable t) {
      check(name, want.isInstance(t));
      return;
    }
    check(name, false);
  }

  private static void unsetReadsNull(Scheduler s) {
    Fiber f = root(s);
    check("unset-label-null", ThreadLabelOps.label(ThreadId.forFiber(f)) == null);
    check("unset-field-null", f.label == null);
  }

  private static void roundtrip(Scheduler s) {
    Fiber f = root(s);
    ThreadId h = ThreadId.forFiber(f);
    ByteArray b = new ByteArray(4);
    b.writeInt8(0, (byte) 0x41);
    ThreadLabelOps.setLabel(h, b);
    check("roundtrip-identity", ThreadLabelOps.label(h) == b);
    check("roundtrip-field-identity", f.label == b);
    check("roundtrip-bytes", ThreadLabelOps.label(h).readInt8(0) == (byte) 0x41);
  }

  private static void aliasMutation(Scheduler s) {
    Fiber f = root(s);
    ThreadId h = ThreadId.forFiber(f);
    ByteArray b = new ByteArray(4);
    ThreadLabelOps.setLabel(h, b);
    // Pinned L1 aliasing (ThreadLabels.c:24-61): caller-side mutation after
    // set is visible through get. Native-faithful, not a defect.
    b.writeInt8(1, (byte) 0x42);
    check("alias-post-mutation-visible",
        ThreadLabelOps.label(h).readInt8(1) == (byte) 0x42);
  }

  private static void relabel(Scheduler s) {
    Fiber f = root(s);
    ThreadId h = ThreadId.forFiber(f);
    ByteArray first = new ByteArray(2);
    ByteArray second = new ByteArray(8);
    ThreadLabelOps.setLabel(h, first);
    ThreadLabelOps.setLabel(h, second);
    check("relabel-replaces", ThreadLabelOps.label(h) == second);
  }

  private static void crossFiber(Scheduler s) {
    Fiber a = root(s);
    Fiber b = root(s);
    ByteArray label = new ByteArray(3);
    ThreadLabelOps.setLabel(ThreadId.forFiber(b), label);
    check("cross-fiber-target", ThreadLabelOps.label(ThreadId.forFiber(b)) == label);
    check("cross-fiber-isolated", ThreadLabelOps.label(ThreadId.forFiber(a)) == null);
  }

  private static void doneRetainsLabel(Scheduler s) {
    Fiber clean = root(s);
    ThreadId cleanHolder = ThreadId.forFiber(clean);
    ByteArray b = new ByteArray(2);
    ThreadLabelOps.setLabel(cleanHolder, b);
    clean.state = FiberState.DONE;
    check("done-keeps-label", ThreadLabelOps.label(cleanHolder) == b);
    Fiber faulted = root(s);
    faulted.fault("boom");
    faulted.state = FiberState.DONE;
    check("done-unset-stays-null", ThreadLabelOps.label(ThreadId.forFiber(faulted)) == null);
  }

  private static void boundRows(Scheduler s) {
    Fiber plain = root(s);
    check("bound-default-false", ThreadLabelOps.isCurrentThreadBound(plain) == 0L);
    Fiber bound = s.newRoot(0, 1000, 64, false, DUMMY, true);
    check("bound-root-true", ThreadLabelOps.isCurrentThreadBound(bound) == 1L);
    // Affinity/binding split (ADR 0023 decision 5): forkOn-style affinity
    // must never make a thread report OS-bound.
    plain.capabilityLocked = true;
    check("affinity-is-not-binding", ThreadLabelOps.isCurrentThreadBound(plain) == 0L);
    // The bound read is a plain field load, not state-gated.
    bound.state = FiberState.BLOCKED;
    check("bound-survives-blocked", ThreadLabelOps.isCurrentThreadBound(bound) == 1L);
    bound.state = FiberState.DONE;
    check("bound-survives-done", ThreadLabelOps.isCurrentThreadBound(bound) == 1L);
  }

  private static void tripwires(Scheduler s) {
    Fiber f = root(s);
    ThreadId h = ThreadId.forFiber(f);
    ByteArray b = new ByteArray(1);
    expectThrow("tripwire-set-null-holder", NullPointerException.class,
        () -> ThreadLabelOps.setLabel(null, b));
    expectThrow("tripwire-set-null-label", NullPointerException.class,
        () -> ThreadLabelOps.setLabel(h, null));
    expectThrow("tripwire-get-null-holder", NullPointerException.class,
        () -> ThreadLabelOps.label(null));
    expectThrow("tripwire-bound-null-fiber", NullPointerException.class,
        () -> ThreadLabelOps.isCurrentThreadBound(null));
  }

  private static void memoStable(Scheduler s) {
    Fiber f = root(s);
    check("memo-null-before-label", f.threadId == null);
    ThreadId h = ThreadId.forFiber(f);
    ThreadLabelOps.setLabel(h, new ByteArray(2));
    ThreadLabelOps.label(h);
    check("memo-stable", f.threadId == h);
  }

  private static void noMutation(Scheduler s) {
    Fiber f = root(s);
    ThreadId h = ThreadId.forFiber(f);
    int cap = f.capId;
    int mask = f.mask;
    FiberState st = f.state;
    ThreadLabelOps.setLabel(h, new ByteArray(1));
    ThreadLabelOps.label(h);
    ThreadLabelOps.isCurrentThreadBound(f);
    check("no-state-mutation", f.state == st && f.capId == cap && f.mask == mask
        && f.faultMessage() == null && !f.capabilityLocked && !f.osBound);
  }

  private static void run() {
    Scheduler s = new Scheduler(1);
    unsetReadsNull(s);
    roundtrip(s);
    aliasMutation(s);
    relabel(s);
    crossFiber(s);
    doneRetainsLabel(s);
    boundRows(s);
    tripwires(s);
    memoStable(s);
    noMutation(s);
    System.out.println("threadlabel-checks " + checks);
  }

  public static void main(String[] args) {
    run();
  }
}
