// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.util.ArrayList;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.locks.LockSupport;
/** SafeIoOps.submitNative checks (slot nativejob61): package-private NativeJob on the safe-io lane; distinct result/errno, Addr handoff incl. nullAddr on -1, structural/death/detach/capacity release-once. Death last (pool-global). No file writes. */
public final class NativeJob61Check {
  private NativeJob61Check() {}
  private static int passed, failed; private static Scheduler s; private static NativeSegment seg;
  private interface Case { void run() throws Throwable; }
  public static void main(String[] args) throws Throwable {
    s = new Scheduler(1); seg = new NativeSegment(4096);
    try {
      run("regression.distinct-success-noaddr", NativeJob61Check::distinctSuccess);
      run("positive.addr-handoff-success", NativeJob61Check::addrSuccess);
      run("positive.nulladdr-on-errno", NativeJob61Check::nullAddrOnErrno);
      run("negative.run-throws-structural", NativeJob61Check::runThrows);
      run("negative.null-resultaddr-override", NativeJob61Check::nullResultOverride);
      run("negative.null-job-and-null-fiber", NativeJob61Check::nulls);
      run("negative.no-scheduler-fault", NativeJob61Check::noScheduler);
      run("regression.scheduler-apply", NativeJob61Check::schedulerApply);
      run("negative.detach-releases-once", NativeJob61Check::detachReleases);
      run("negative.capacity-refusal", NativeJob61Check::capacity);
      run("negative.death-releases-once", NativeJob61Check::deathLast);
    } finally { seg.close(); s.shutdown(); }
    System.out.println("nativejob61 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
  }
  private static void run(String n, Case b) { try { b.run(); passed++; System.out.println("ok " + n); } catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); } }
  private static void req(boolean c, String d) { if (!c) throw new AssertionError(d); }
  private static Fiber parkable() { Fiber f = s.newFiber(0); f.next = ContinueResume.frame(); return f; }
  private static void queued(int rc, Fiber f) { req(rc == Abi.BLOCK && f.state == FiberState.BLOCKED && f.blockedOn == SafeIoOps.LANE, "rc=" + rc + " fault=" + f.faultMessage()); }
  private static void clearInbox() { synchronized (RtsLock.LOCK) { s.caps.get(0).inbox.removeIf(m -> m instanceof MessageSafeIoComplete); } }
  private static void noPending() { req(NativeOpLease.leasedCount(seg) == 0, "lease stuck=" + NativeOpLease.leasedCount(seg)); }
  private static MessageSafeIoComplete await(Fiber f) {
    long deadline = System.nanoTime() + 5_000_000_000L; MessageSafeIoComplete c = null;
    while (c == null) {
      synchronized (RtsLock.LOCK) { for (Message m : s.caps.get(0).inbox) if (m instanceof MessageSafeIoComplete x && x.target() == f) c = x; }
      if (c == null) { req(System.nanoTime() - deadline < 0L, "no completion in 5s"); LockSupport.parkNanos(5_000_000L); }
    }
    req(c.token() == f.waitToken, "token mismatch"); SafeIoOps.detach(s); clearInbox(); noPending(); return c;
  }
  private static void waitUntil(java.util.function.BooleanSupplier p, String what) {
    long deadline = System.nanoTime() + 5_000_000_000L;
    while (!p.getAsBoolean()) { req(System.nanoTime() - deadline < 0L, "timeout: " + what); LockSupport.parkNanos(5_000_000L); } }
  /** Job carrying its pre-submit span lease; release() drops it and counts. */
  private static class Job implements SafeIoOps.NativeJob {
    final NativeOpLease lease; final long rc; final int errno; final CountDownLatch gate; final boolean boom;
    final AtomicInteger runs = new AtomicInteger(), releases = new AtomicInteger(); volatile String thread;
    Job(Addr buf, long rc, int errno) { this(buf, rc, errno, null, false); }
    Job(Addr buf, long rc, int errno, CountDownLatch gate, boolean boom) { this.lease = NativeOpLease.acquireSpan(buf, 16L); this.rc = rc; this.errno = errno; this.gate = gate; this.boom = boom; }
    @Override public long run() {
      runs.incrementAndGet(); thread = Thread.currentThread().getName();
      if (boom) throw new IllegalStateException("REFUSED: test boom");
      if (gate != null) {
        try { if (!gate.await(10L, TimeUnit.SECONDS)) throw new IllegalStateException("gate timeout"); } catch (InterruptedException e) { Thread.currentThread().interrupt(); throw new IllegalStateException(e); }
      }
      if (errno >= 0) DeviceErrno.set(errno); return rc;
    }
    @Override public void release() { releases.incrementAndGet(); lease.release(); }
  }
  private static final class AddrJob extends Job {
    private final Addr ans; AddrJob(Addr buf, long rc, int errno, Addr ans) { super(buf, rc, errno); this.ans = ans; }
    @Override public Addr resultAddr() { return ans; } }
  private static final class NullAddrJob extends Job {
    NullAddrJob(Addr buf, long rc) { super(buf, rc, -1); } @Override public Addr resultAddr() { return null; } }
  private static Addr buf() { return seg.addr(0); }
  private static void counts(Job j, int runs, int rel) { req(j.runs.get() == runs && j.releases.get() == rel, "runs=" + j.runs.get() + " rel=" + j.releases.get()); }
  private static void distinctSuccess() {
    Job job = new Job(buf(), 4242L, -1); Fiber f = parkable(); queued(SafeIoOps.submitNative(f, job), f);
    MessageSafeIoComplete c = await(f);
    req(c.result() == 4242L && c.errno() == 0 && c.failureText() == null, "c=" + c); counts(job, 1, 1);
    req(job.thread != null && job.thread.startsWith("safeio-"), "thread=" + job.thread); req(f.readHandoffRef0() == null, "ref0=" + f.readHandoffRef0());
  }
  private static void addrSuccess() {
    Addr b = buf(); AddrJob job = new AddrJob(b, 7L, -1, b); Fiber f = parkable(); queued(SafeIoOps.submitNative(f, job), f);
    MessageSafeIoComplete c = await(f);
    req(c.result() == 7L && c.failureText() == null, "c=" + c); counts(job, 1, 1); req(f.readHandoffRef0() == b, "ref0=" + f.readHandoffRef0());
  }
  private static void nullAddrOnErrno() {
    AddrJob job = new AddrJob(buf(), -1L, DeviceErrno.EINVAL, Addr.nullAddr()); Fiber f = parkable(); queued(SafeIoOps.submitNative(f, job), f);
    MessageSafeIoComplete c = await(f);
    req(c.result() == -1L && c.errno() == DeviceErrno.EINVAL && c.failureText() == null, "c=" + c);
    req(f.readHandoffRef0() == Addr.nullAddr(), "ref0=" + f.readHandoffRef0()); counts(job, 1, 1);
  }
  private static void runThrows() {
    Job job = new Job(buf(), 0L, -1, null, true); Fiber f = parkable(); queued(SafeIoOps.submitNative(f, job), f);
    MessageSafeIoComplete c = await(f);
    req(c.result() == -1L && c.failureText() != null && c.failureText().startsWith("SafeIoOps: worker native job failed:") && c.failureText().contains("REFUSED: test boom"), "c=" + c);
    counts(job, 1, 1); req(f.readHandoffRef0() == null, "ref0=" + f.readHandoffRef0());
  }
  private static void nullResultOverride() {
    NullAddrJob job = new NullAddrJob(buf(), 0L); Fiber f = parkable(); queued(SafeIoOps.submitNative(f, job), f);
    MessageSafeIoComplete c = await(f);
    req(c.failureText() != null && c.failureText().contains("resultAddr() overridden"), "c=" + c); counts(job, 1, 1);
  }
  private static void nulls() {
    Fiber f = parkable(); req(SafeIoOps.submitNative(f, null) == Abi.FAULT && f.faultMessage() != null && f.faultMessage().startsWith("REFUSED:") && f.state != FiberState.BLOCKED, "null job");
    Job job = new Job(buf(), 1L, -1); boolean npe = false;
    try { SafeIoOps.submitNative(null, job); } catch (NullPointerException e) { npe = true; }
    req(npe, "null fiber must NPE"); counts(job, 0, 1); noPending();
  }
  private static void noScheduler() {
    Fiber solo = new Fiber(128L, 128, false); Job job = new Job(buf(), 1L, -1); int rc = SafeIoOps.submitNative(solo, job);
    req(rc == Abi.FAULT && solo.faultMessage() != null && solo.faultMessage().contains("scheduler"), "rc=" + rc + " msg=" + solo.faultMessage()); counts(job, 0, 1); noPending();
  }
  private static void schedulerApply() {
    Addr b = buf(); AddrJob job = new AddrJob(b, 77L, -1, b); Fiber f = parkable();
    f.deviceErrno = 12345; queued(SafeIoOps.submitNative(f, job), f);
    long deadline = System.nanoTime() + 5_000_000_000L;
    while (f.state == FiberState.BLOCKED) {
      req(System.nanoTime() - deadline < 0L, "scheduler never applied, state=" + f.state); s.caps.get(0).drainInbox();
      if (f.state == FiberState.BLOCKED) LockSupport.parkNanos(5_000_000L);
    }
    req(f.faultMessage() == null && f.readHandoffWord0() == 77L, "fault/w0");
    req(f.deviceErrno == 12345, "errno cell clobbered on success: " + f.deviceErrno);
    req(f.readHandoffRef0() == b, "ref0=" + f.readHandoffRef0()); counts(job, 1, 1);
    SafeIoOps.detach(s); clearInbox(); noPending();
  }
  private static void detachReleases() {
    CountDownLatch gate = new CountDownLatch(1); Job job = new Job(buf(), 3L, -1, gate, false); Fiber f = parkable(); queued(SafeIoOps.submitNative(f, job), f);
    waitUntil(() -> job.runs.get() == 1, "job never started"); SafeIoOps.detach(s); gate.countDown();
    waitUntil(() -> job.releases.get() == 1 && NativeOpLease.leasedCount(seg) == 0, "detached release");
    LockSupport.parkNanos(50_000_000L); synchronized (RtsLock.LOCK) { for (Message m : s.caps.get(0).inbox) req(!(m instanceof MessageSafeIoComplete x && x.target() == f), "posted after detach"); }
    clearInbox(); counts(job, 1, 1);
  }
  private static void capacity() {
    CountDownLatch gate = new CountDownLatch(1); ArrayList<Job> jobs = new ArrayList<>();
    for (int i = 0; i < SafeIoOps.CAPACITY; i++) {
      Job job = new Job(buf(), 1L, -1, gate, false); jobs.add(job); Fiber fj = parkable(); queued(SafeIoOps.submitNative(fj, job), fj);
    }
    Job extra = new Job(buf(), 1L, -1, gate, false); Fiber f65 = parkable();
    req(SafeIoOps.submitNative(f65, extra) == Abi.FAULT && f65.faultMessage() != null && f65.faultMessage().contains("capacity"), "65th msg=" + f65.faultMessage());
    counts(extra, 0, 1); gate.countDown();
    waitUntil(() -> jobs.stream().allMatch(j -> j.releases.get() == 1), "capacity drain"); SafeIoOps.detach(s); clearInbox(); noPending();
  }
  private static void deathLast() {
    Job job = new Job(buf(), 9L, -1); Fiber f = parkable(); queued(SafeIoOps.submitNative(f, job), f);
    SafeIoOps.dieForTest(new RuntimeException("nativejob61 death")); MessageSafeIoComplete c = await(f);
    boolean died = c.failureText() != null && c.failureText().contains("worker died");
    req(died || (c.failureText() == null && c.result() == 9L), "c=" + c); req(job.releases.get() == 1 && job.runs.get() <= 1, "runs=" + job.runs.get());
    Job late = new Job(buf(), 1L, -1); Fiber g = parkable();
    req(SafeIoOps.submitNative(g, late) == Abi.FAULT, "post-death submit"); counts(late, 0, 1); noPending();
  }
}
