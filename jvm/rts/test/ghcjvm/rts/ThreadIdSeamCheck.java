// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.Collection;
import java.util.HashSet;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Failing-first regression for the frozen ThreadId seam (Goal 0024, Root
 * ThreadId contract review H2/H3/H4): the configured fork allocator
 * ({@link Scheduler#forkConfigured}), the canonical {@link ThreadId}
 * factory, and the typed HRP holder edge. Fails on the parent (missing
 * API aborts the pass / refs do not compile); green after the freeze.
 */
public final class ThreadIdSeamCheck {
  private static int failures;

  private static void check(String name, boolean condition, String detail) {
    if (condition) {
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static final class NeverCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during threadid-seam check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final NeverCode NEVER = new NeverCode();
  private static final Info BOOT_INFO =
      Info.blockWithFormal(NEVER, 0, Abi.FUNCTION, "seam-boot", 0, 1, 0, 0, 0);
  private static final Info DUMMY0 =
      Info.blockWithFormal(NEVER, 0, Abi.FUNCTION, "seam-dummy", 0, 0, 0, 0, 0);
  private static final Info REF2 =
      Info.blockWithFormal(NEVER, 0, Abi.FUNCTION, "seam-ref2", 0, 2, 0, 0, 0);
  private static final Info BOX_INFO =
      Info.constructor("ThreadIdSeamCheck.Box", 1, new byte[] {Abi.REP_REF});

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static Pap act() {
    return Pap.ofFunction(
        Info.blockWithFormal(NEVER, 0, Abi.FUNCTION, "seam-act", 0, 0, 1, 0, 0));
  }

  private static Fiber fresh() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  /** Park a fiber on an empty MVar through the real park path (RC-2 gate). */
  private static Fiber parkOn(MVar m) {
    Fiber f = fresh();
    f.next = ReEnter.frame();
    int st = m.take(f);
    if (st != Abi.BLOCK || f.state != FiberState.BLOCKED) {
      throw new AssertionError("park setup status=" + st + " state=" + f.state);
    }
    return f;
  }

  private static Fiber newRoot(Scheduler s) {
    return s.newRoot(0, 1000, 64, false, DUMMY0, false);
  }

  /** Exact identity occurrences (never {@code equals}-based) of {@code target}. */
  private static int identityCount(Collection<Fiber> fibers, Fiber target) {
    int n = 0;
    for (Fiber f : fibers) {
      if (f == target) {
        n++;
      }
    }
    return n;
  }

  /**
   * A fork child parked (CONDITIONAL) on a private unreached MVar: the pass
   * leaves it unmarked unless the holder edge fires. Without the park the
   * RUNNING child would be STRONG and every label test would pass trivially.
   */
  private static Fiber condChild(Scheduler s, Fiber parent, Object action) {
    Fiber c = s.forkConfigured(parent, BOOT_INFO, action, 0, false);
    if (c.scheduler != s || c.capId != 0 || c.mountedCap != null) {
      throw new AssertionError(
          "condChild precondition scheduler=" + c.scheduler + " cap=" + c.capId
              + " mountedCap=" + c.mountedCap);
    }
    c.next = ReEnter.frame();
    // Scheduled fibers start unmounted (zero-length lanes); the real park
    // path runs mounted, so mount the owning capability for the take and
    // unmount in finally, exactly as dispatch entry/exit does.
    c.mount(s.caps.get(0));
    try {
      int st = new MVar().take(c);
      if (st != Abi.BLOCK || c.state != FiberState.BLOCKED) {
        throw new AssertionError("condChild park status=" + st + " state=" + c.state);
      }
    } finally {
      c.saveAndUnmount();
    }
    return c;
  }

  public static void main(String[] args) throws Exception {
    allocValidation();
    allocExhaustion();
    allocConcurrency();
    allocDequeueProbe();
    factory();
    hrpEdges();
    d1Identity();
    d2Iterative();
    d3KeyLiveness();
    if (failures != 0) {
      System.out.println("threadid-seam-cases FAILED: " + failures);
      System.exit(1);
    }
    System.out.println("threadid-seam-cases PASS");
  }

  // ---- H2: configured allocator validation + configured-before-publish ----

  private static void allocValidation() {
    Scheduler s = new Scheduler(1);
    Fiber parent = newRoot(s);
    Object action = box("act");
    int lastId = parent.id;
    int[] masks = {Abi.UNMASKED, Abi.MASKED_UNINTERRUPTIBLE, Abi.MASKED_INTERRUPTIBLE};
    for (int m : masks) {
      parent.mask = m;
      long epochBefore = s.threadCensusEpochForTest();
      int regBefore = s.fibersSnapshot().size();
      int runqBefore = s.caps.get(0).runq.size();
      Fiber c = s.forkConfigured(parent, BOOT_INFO, action, 0, false);
      check("alloc.id-ordered-" + m, c.id > lastId, "id=" + c.id + " last=" + lastId);
      lastId = c.id;
      check("alloc.mask-" + m, c.mask == m, "mask=" + c.mask);
      check("alloc.cap-" + m, c.capId == 0, "cap=" + c.capId);
      check("alloc.unlocked-" + m, !c.capabilityLocked, "locked");
      check("alloc.unbound-" + m, !c.osBound, "osBound set by fork# path");
      check("alloc.entry-" + m, c.next == BOOT_INFO, "next not installed");
      check("alloc.action-" + m, c.readHandoffRef(0) == action, "r[0] not installed");
      check("alloc.running-" + m, c.state == FiberState.RUNNING, "state=" + c.state);
      check("alloc.owner-" + m, c.scheduler == s, "scheduler not set");
      check("alloc.yield-" + m, c.yieldToScheduler, "no deferred switch");
      check("alloc.labelnull-" + m, c.label == null, "label set");
      check("alloc.errno-" + m, c.deviceErrno == 0, "errno=" + c.deviceErrno);
      check("alloc.tokens-" + m, c.blockedOn == null && c.waitToken == null, "tokens set");
      ThreadId h = c.threadId;
      check("alloc.memo-" + m, h != null && h.fiber == c && h.id == c.id,
          "memo=" + c.threadId);
      check("alloc.registry-" + m, s.fibersSnapshot().contains(c), "not registered");
      check("alloc.runq-" + m, s.caps.get(0).runq.contains(c), "not enqueued");
      // W263b: the trace is always the discarding list, so there is no
      // retained "spawn" line to pin. Pin the exact publication instead:
      // exactly one census-epoch increment, exactly one new registry entry
      // (this fiber, by identity), exactly one new entry on capability 0's
      // run queue (this fiber, by identity, capId 0), the canonical holder
      // pair, and the disabled trace still empty.
      check("alloc.spawn-epoch-" + m, s.threadCensusEpochForTest() == epochBefore + 1,
          "epoch=" + s.threadCensusEpochForTest() + " before=" + epochBefore);
      List<Fiber> reg = s.fibersSnapshot();
      check("alloc.spawn-registry-" + m,
          reg.size() == regBefore + 1 && reg.get(regBefore) == c
              && identityCount(reg, c) == 1 && reg.get(regBefore).id == c.id,
          "regSize=" + reg.size() + " before=" + regBefore);
      check("alloc.spawn-runq-" + m,
          s.caps.get(0).runq.size() == runqBefore + 1
              && identityCount(s.caps.get(0).runq, c) == 1 && c.capId == 0,
          "runqSize=" + s.caps.get(0).runq.size() + " before=" + runqBefore
              + " cap=" + c.capId);
      check("alloc.spawn-holder-" + m,
          c.threadId != null && c.threadId.fiber == c && c.threadId.id == c.id,
          "holder=" + c.threadId);
      check("alloc.spawn-trace-empty-" + m, s.trace.isEmpty(),
          "discarding trace retained entries: size=" + s.trace.size());
    }
    Fiber locked = s.forkConfigured(parent, BOOT_INFO, action, 0, true);
    check("alloc.forkon-locked", locked.capabilityLocked, "capabilityLocked unset");
    check("alloc.forkon-unbound", !locked.osBound, "forkOn set osBound (H1)");

    // Refusals: IAE + zero observable mutation (registry/runq/trace/id/epoch).
    Fiber before = s.forkConfigured(parent, BOOT_INFO, action, 0, false);
    int regSize = s.fibersSnapshot().size();
    int runqSize = s.caps.get(0).runq.size();
    int traceSize = s.trace.size();
    long epochBeforeRefusals = s.threadCensusEpochForTest();
    Fiber detached = fresh();
    Scheduler other = new Scheduler(1);
    Fiber foreign = newRoot(other);
    Object[][] bad = {
      {"null-parent", null, BOOT_INFO, action, 0},
      {"detached-parent", detached, BOOT_INFO, action, 0},
      {"foreign-parent", foreign, BOOT_INFO, action, 0},
      {"null-entry", parent, null, action, 0},
      {"null-action", parent, BOOT_INFO, null, 0},
      {"refargs0-entry", parent, DUMMY0, action, 0},
      {"refargs2-entry", parent, REF2, action, 0},
      {"cap-neg", parent, BOOT_INFO, action, -1},
      {"cap-big", parent, BOOT_INFO, action, 1},
    };
    for (Object[] b : bad) {
      boolean threw = false;
      try {
        s.forkConfigured((Fiber) b[1], (Info) b[2], b[3], (Integer) b[4], false);
      } catch (IllegalArgumentException e) {
        threw = true;
      }
      check("alloc.refuse-" + b[0], threw, "accepted");
    }
    parent.mask = 7;
    boolean masked = false;
    try {
      s.forkConfigured(parent, BOOT_INFO, action, 0, false);
    } catch (IllegalArgumentException e) {
      masked = true;
    }
    check("alloc.refuse-badmask", masked, "accepted mask 7");
    parent.mask = Abi.UNMASKED;
    check("alloc.no-reg-mutation", s.fibersSnapshot().size() == regSize, "registry moved");
    check("alloc.no-runq-mutation", s.caps.get(0).runq.size() == runqSize, "runq moved");
    check("alloc.no-trace-mutation", s.trace.size() == traceSize, "trace moved");
    check("alloc.no-epoch-mutation", s.threadCensusEpochForTest() == epochBeforeRefusals,
        "epoch moved: " + s.threadCensusEpochForTest() + " before=" + epochBeforeRefusals);
    Fiber after = s.forkConfigured(parent, BOOT_INFO, action, 0, false);
    check("alloc.no-id-consumed", after.id == before.id + 1,
        "before=" + before.id + " after=" + after.id);

    // H1-startup honesty: explicit binding on the startup path.
    Fiber bound = s.newRoot(0, 100, 100, false, DUMMY0, true);
    Fiber unbound = s.newRoot(0, 100, 100, false, DUMMY0, false);
    check("alloc.root-bound", bound.osBound, "explicit bound root lost the flag");
    check("alloc.root-unbound", !unbound.osBound, "explicit unbound root gained it");
  }

  // ---- H2: id allocation under the shared guard + exhaustion ----

  private static Field nextIdField() throws Exception {
    Field f = Scheduler.class.getDeclaredField("nextId");
    f.setAccessible(true);
    return f;
  }

  private static void allocExhaustion() throws Exception {
    Scheduler s = new Scheduler(1);
    Field idField = nextIdField();
    idField.setInt(s, Integer.MAX_VALUE - 1);
    Fiber parent = newRoot(s);
    check("alloc.exhaust-parent", parent.id == Integer.MAX_VALUE - 1, "id=" + parent.id);
    boolean forkThrew = false;
    try {
      s.forkConfigured(parent, BOOT_INFO, box("x"), 0, false);
    } catch (IllegalStateException e) {
      forkThrew = e.getMessage() != null && e.getMessage().contains("exhausted");
    }
    check("alloc.exhaust-fork", forkThrew, "fork at MAX did not refuse");
    boolean rootThrew = false;
    try {
      s.newRoot(0, 100, 100, false, DUMMY0, false);
    } catch (IllegalStateException e) {
      rootThrew = true;
    }
    check("alloc.exhaust-root", rootThrew, "newRoot at MAX did not refuse");
    boolean fiberThrew = false;
    try {
      s.newFiber(0);
    } catch (IllegalStateException e) {
      fiberThrew = true;
    }
    check("alloc.exhaust-fiber", fiberThrew, "newFiber at MAX did not refuse");
    check("alloc.exhaust-nowwrap", idField.getInt(s) == Integer.MAX_VALUE,
        "nextId=" + idField.getInt(s));
  }

  private static void allocConcurrency() throws Exception {
    Scheduler s = new Scheduler(1);
    Fiber parent = newRoot(s);
    parent.mask = Abi.MASKED_INTERRUPTIBLE;
    int threads = 8;
    int per = 250;
    List<Integer> ids = java.util.Collections.synchronizedList(new ArrayList<>());
    List<Throwable> forkErrors = java.util.Collections.synchronizedList(new ArrayList<>());
    List<Thread> ts = new ArrayList<>();
    for (int t = 0; t < threads; t++) {
      Thread th = new Thread(() -> {
        try {
          for (int i = 0; i < per; i++) {
            ids.add(s.forkConfigured(parent, BOOT_INFO, box("c"), 0, false).id);
          }
        } catch (Throwable th_) {
          forkErrors.add(th_);
        }
      });
      ts.add(th);
      th.start();
    }
    for (Thread th : ts) {
      th.join(60000);
    }
    boolean joined = true;
    for (Thread th : ts) {
      joined &= !th.isAlive();
    }
    HashSet<Integer> uniq = new HashSet<>(ids);
    check("alloc.race-unique", ids.size() == threads * per && uniq.size() == ids.size(),
        "forks=" + ids.size() + " unique=" + uniq.size());
    check("alloc.race-joined", joined && forkErrors.isEmpty(),
        "joined=" + joined + " errors=" + forkErrors);

    List<Integer> raw = java.util.Collections.synchronizedList(new ArrayList<>());
    List<Throwable> rawErrors = java.util.Collections.synchronizedList(new ArrayList<>());
    List<Thread> us = new ArrayList<>();
    for (int t = 0; t < threads; t++) {
      Thread th = new Thread(() -> {
        try {
          for (int i = 0; i < per; i++) {
            raw.add(s.newFiber(0).id);
          }
        } catch (Throwable th_) {
          rawErrors.add(th_);
        }
      });
      us.add(th);
      th.start();
    }
    for (Thread th : us) {
      th.join(60000);
    }
    boolean rawJoined = true;
    for (Thread th : us) {
      rawJoined &= !th.isAlive();
    }
    check("alloc.race-newfiber", raw.size() == threads * per
        && new HashSet<>(raw).size() == raw.size(),
        "n=" + raw.size() + " dups=" + (raw.size() - new HashSet<>(raw).size()));
    check("alloc.race-newfiber-joined", rawJoined && rawErrors.isEmpty(),
        "joined=" + rawJoined + " errors=" + rawErrors);
  }

  /**
   * H2 causal probe: a consumer dequeuing through the real {@link
   * Scheduler#takeNext} path observes fully configured children (entry,
   * action, inherited mask, id, canonical handle, ownership, RUNNING) on
   * its FIRST observation. Post-publication configuration would surface
   * here as a torn first read.
   */
  private static void allocDequeueProbe() throws Exception {
    Scheduler s = new Scheduler(1);
    Fiber parent = newRoot(s);
    parent.mask = Abi.MASKED_INTERRUPTIBLE;
    Fiber drained = s.takeNext(s.caps.get(0));
    check("alloc.dequeue-drain", drained == parent && parent.next == DUMMY0,
        "startup root not first on its runq");
    int n = 200;
    Con action = box("probe-act");
    List<String> violations = java.util.Collections.synchronizedList(new ArrayList<>());
    AtomicInteger consumed = new AtomicInteger();
    Thread producer = new Thread(() -> {
      try {
        for (int i = 0; i < n; i++) {
          s.forkConfigured(parent, BOOT_INFO, action, 0, false);
        }
      } catch (Throwable th) {
        violations.add("producer: " + th);
      }
    });
    Thread consumer = new Thread(() -> {
      try {
        long deadline = System.nanoTime() + 60_000_000_000L;
        while (consumed.get() < n && System.nanoTime() < deadline) {
          Fiber f = s.takeNext(s.caps.get(0));
          if (f == null) {
            Thread.yield();
            continue;
          }
          if (f.next != BOOT_INFO) {
            violations.add("entry fiber " + f.id);
          }
          if (f.readHandoffRef(0) != action) {
            violations.add("action fiber " + f.id);
          }
          if (f.mask != Abi.MASKED_INTERRUPTIBLE) {
            violations.add("mask fiber " + f.id);
          }
          if (f.id < 1) {
            violations.add("id fiber " + f.id);
          }
          if (f.threadId == null || f.threadId.fiber != f || f.threadId.id != f.id) {
            violations.add("handle fiber " + f.id);
          }
          if (f.scheduler != s) {
            violations.add("owner fiber " + f.id);
          }
          if (f.state != FiberState.RUNNING) {
            violations.add("state fiber " + f.id);
          }
          consumed.incrementAndGet();
        }
      } catch (Throwable th) {
        violations.add("consumer: " + th);
      }
    });
    consumer.start();
    producer.start();
    producer.join(60000);
    consumer.join(60000);
    check("alloc.dequeue-joined", !producer.isAlive() && !consumer.isAlive(),
        "producer/consumer hung");
    check("alloc.dequeue-configured", consumed.get() == n && violations.isEmpty(),
        "consumed=" + consumed.get() + " violations=" + violations);
  }

  // ---- H4: canonical factory, identity, ownership ----

  private static void factory() throws Exception {
    Scheduler s = new Scheduler(1);
    Fiber f1 = s.newFiber(0);
    check("factory.memo-empty", f1.threadId == null, "memo preinstalled");
    ThreadId t1 = ThreadId.forFiber(f1);
    ThreadId t1b = ThreadId.forFiber(f1);
    check("factory.canonical", t1 == t1b && f1.threadId == t1, "second holder escaped");
    check("factory.fields", t1.fiber == f1 && t1.id == f1.id, "fiber/id wrong");
    check("factory.eq", t1.equals(t1b) && t1.equals(t1) && !t1.equals(box("x")),
        "equals wrong");
    check("factory.hash", t1.hashCode() == t1b.hashCode(), "hash differs");
    check("factory.show", t1.toString().equals("ThreadId " + f1.id), t1.toString());
    Fiber f2 = s.newFiber(0);
    ThreadId t2 = ThreadId.forFiber(f2);
    check("factory.unequal", !t1.equals(t2) && !t2.equals(t1), "cross-fiber eq");
    check("factory.ord", t1.compareTo(t2) < 0 && t2.compareTo(t1) > 0
        && t1.compareTo(t1) == 0, "ord wrong");

    boolean nullThrew = false;
    try {
      ThreadId.forFiber(null);
    } catch (NullPointerException e) {
      nullThrew = true;
    }
    check("factory.refuse-null", nullThrew, "accepted null");
    boolean detachedThrew = false;
    try {
      ThreadId.forFiber(fresh());
    } catch (IllegalArgumentException e) {
      detachedThrew = true;
    }
    check("factory.refuse-detached", detachedThrew, "accepted unowned fiber");
    Fiber unregistered = fresh();
    unregistered.scheduler = s;
    boolean idThrew = false;
    try {
      ThreadId.forFiber(unregistered);
    } catch (IllegalArgumentException e) {
      idThrew = true;
    }
    check("factory.refuse-id0", idThrew, "accepted id 0");

    Fiber shared = s.newFiber(0);
    int threads = 8;
    List<ThreadId> got = java.util.Collections.synchronizedList(new ArrayList<>());
    List<Throwable> raceErrors = java.util.Collections.synchronizedList(new ArrayList<>());
    List<Thread> ts = new ArrayList<>();
    for (int t = 0; t < threads; t++) {
      Thread th = new Thread(() -> {
        try {
          got.add(ThreadId.forFiber(shared));
        } catch (Throwable th_) {
          raceErrors.add(th_);
        }
      });
      ts.add(th);
      th.start();
    }
    for (Thread th : ts) {
      th.join(60000);
    }
    boolean raceJoined = true;
    for (Thread th : ts) {
      raceJoined &= !th.isAlive();
    }
    boolean single = got.size() == threads;
    for (ThreadId g : got) {
      single &= g == shared.threadId;
    }
    check("factory.race-single", single, "distinct holders escaped");
    check("factory.race-joined", raceJoined && raceErrors.isEmpty(),
        "joined=" + raceJoined + " errors=" + raceErrors);

    // Label publication litmus (H4): the writer installs the label BEFORE
    // publishing the memo; racing readers spin on the volatile memo (never
    // creating it) and must then observe the label. Memo publication
    // carries label visibility.
    Fiber pub = s.newFiber(0);
    ByteArray pubLabel = new ByteArray(4);
    CountDownLatch gate = new CountDownLatch(1);
    List<ByteArray> seen = java.util.Collections.synchronizedList(new ArrayList<>());
    List<ThreadId> seenHolders = java.util.Collections.synchronizedList(new ArrayList<>());
    List<Throwable> litmusErrors = java.util.Collections.synchronizedList(new ArrayList<>());
    Thread writer = new Thread(() -> {
      try {
        gate.await();
        pub.label = pubLabel;
        ThreadId.forFiber(pub);
      } catch (Throwable lx) {
        litmusErrors.add(lx);
      }
    });
    List<Thread> readers = new ArrayList<>();
    for (int t = 0; t < threads; t++) {
      Thread th = new Thread(() -> {
        try {
          gate.await();
          long deadline = System.nanoTime() + 60_000_000_000L;
          while (pub.threadId == null && System.nanoTime() < deadline) {
            Thread.yield();
          }
          seenHolders.add(ThreadId.forFiber(pub));
          seen.add(pub.label);
        } catch (Throwable lx) {
          litmusErrors.add(lx);
        }
      });
      readers.add(th);
    }
    writer.start();
    for (Thread th : readers) {
      th.start();
    }
    gate.countDown();
    writer.join(60000);
    for (Thread th : readers) {
      th.join(60000);
    }
    boolean litmusJoined = !writer.isAlive();
    for (Thread th : readers) {
      litmusJoined &= !th.isAlive();
    }
    boolean labelsVisible = seen.size() == threads;
    for (ByteArray seenLabel : seen) {
      labelsVisible &= seenLabel == pubLabel;
    }
    boolean holdersCanonical = seenHolders.size() == threads;
    for (ThreadId h : seenHolders) {
      holdersCanonical &= h == pub.threadId;
    }
    check("factory.litmus-label", labelsVisible, "label lost across memo publication");
    check("factory.litmus-canonical", holdersCanonical, "distinct holders escaped");
    check("factory.litmus-joined", litmusJoined && litmusErrors.isEmpty(),
        "joined=" + litmusJoined + " errors=" + litmusErrors);

    // Scoped Ord: numeric ids collide across schedulers; cross-owner
    // ordering is meaningless (documented), same-owner orders hold.
    Scheduler sa = new Scheduler(1);
    Scheduler sb = new Scheduler(1);
    ThreadId ta = ThreadId.forFiber(newRoot(sa));
    ThreadId tb = ThreadId.forFiber(newRoot(sb));
    check("factory.xowner", !ta.equals(tb) && ta.compareTo(tb) == 0,
        "expected numeric-only cross-owner result");
  }

  // ---- H3: typed holder edge, DONE label-only, memo non-root ----

  private static HashSet<Object> deathKeys(WeakTrace.PassResult p) {
    HashSet<Object> keys = new HashSet<>();
    for (WeakTrace.Death d : p.deathRecords) {
      keys.add(d.key);
    }
    return keys;
  }

  private static void hrpEdges() throws Exception {
    // E1: reached holder keeps the fiber's label; control without it dies.
    Weak.resetForTest();
    Scheduler s = new Scheduler(1);
    Fiber parent = newRoot(s);
    Fiber child = condChild(s, parent, box("run"));
    ByteArray label = new ByteArray(8);
    child.label = label;
    ThreadId holder = child.threadId;
    Fiber mut = fresh();
    Fiber parked = parkOn(new MVar());
    check("hrp.mk", Weak.mkNoFinalizer(mut, label, box("v")) == Abi.RETURN, "mk refused");
    RootSnapshot liveSnap = new RootSnapshot.Builder()
        .addFiber(child).addFiber(parked).rtsRoots(List.of(holder)).build();
    WeakTrace.PassResult live = WeakTrace.runPass(parked, liveSnap);
    check("hrp.e1-kept", !live.aborted && live.deaths == 0,
        "aborted=" + live.aborted + " reason=" + live.abortReason + " deaths=" + live.deaths);
    Weak.resetForTest();
    Weak.mkNoFinalizer(mut, label, box("v"));
    RootSnapshot deadSnap =
        new RootSnapshot.Builder().addFiber(child).addFiber(parked).build();
    WeakTrace.PassResult dead = WeakTrace.runPass(parked, deadSnap);
    check("hrp.e1-control", !dead.aborted && dead.deaths == 1
        && deathKeys(dead).contains(label), "aborted=" + dead.aborted + " deaths=" + dead.deaths);

    // E2: transitive reach through a live root fiber's ref lane.
    Weak.resetForTest();
    Fiber root = newRoot(s);
    root.next = BOOT_INFO;
    root.writeHandoffRef(0, holder);
    Weak.mkNoFinalizer(mut, label, box("v"));
    RootSnapshot transSnap = new RootSnapshot.Builder()
        .addFiber(root).addFiber(child).addFiber(parked).build();
    WeakTrace.PassResult trans = WeakTrace.runPass(parked, transSnap);
    check("hrp.e2-transitive", !trans.aborted && trans.deaths == 0,
        "aborted=" + trans.aborted + " deaths=" + trans.deaths);

    // E3: holder frozen-but-unreached in a DONE fiber's lane: pass
    // completes, label dies. Proves conditional (reached-only) activation.
    Weak.resetForTest();
    Fiber shell = fresh();
    shell.state = FiberState.DONE;
    shell.next = BOOT_INFO;
    shell.r[0] = holder;
    Weak.mkNoFinalizer(mut, label, box("v"));
    RootSnapshot shellSnap = new RootSnapshot.Builder()
        .addFiber(shell).addFiber(child).addFiber(parked).build();
    WeakTrace.PassResult shellPass = WeakTrace.runPass(parked, shellSnap);
    check("hrp.e3-unreached", !shellPass.aborted && shellPass.deaths == 1
        && deathKeys(shellPass).contains(label),
        "aborted=" + shellPass.aborted + " deaths=" + shellPass.deaths);

    // E4: retained DONE TSO: label traced, stack + raised not retained,
    // execution not revived.
    Weak.resetForTest();
    Fiber done = s.forkConfigured(parent, BOOT_INFO, box("run"), 0, false);
    ByteArray doneLabel = new ByteArray(4);
    ByteArray payload = new ByteArray(4);
    ByteArray marker = new ByteArray(4);
    done.label = doneLabel;
    done.raised = new HsException("died", payload);
    done.next = BOOT_INFO;
    done.writeHandoffRef(0, marker);
    done.state = FiberState.DONE;
    ThreadId doneHolder = done.threadId;
    Weak.mkNoFinalizer(mut, doneLabel, box("v1"));
    Weak.mkNoFinalizer(mut, payload, box("v2"));
    Weak.mkNoFinalizer(mut, marker, box("v3"));
    RootSnapshot doneSnap = new RootSnapshot.Builder()
        .addFiber(done).addFiber(parked).rtsRoots(List.of(doneHolder)).build();
    WeakTrace.PassResult donePass = WeakTrace.runPass(parked, doneSnap);
    HashSet<Object> doneKeys = deathKeys(donePass);
    check("hrp.e4-done", !donePass.aborted && donePass.deaths == 2
        && doneKeys.contains(payload) && doneKeys.contains(marker)
        && !doneKeys.contains(doneLabel),
        "aborted=" + donePass.aborted + " deaths=" + donePass.deaths);

    // E5: the memo is not a root: unreached holder + memo, label dies.
    Weak.resetForTest();
    Fiber lone = condChild(s, parent, box("run"));
    ByteArray loneLabel = new ByteArray(4);
    lone.label = loneLabel;
    Weak.mkNoFinalizer(mut, loneLabel, box("v"));
    RootSnapshot loneSnap =
        new RootSnapshot.Builder().addFiber(lone).addFiber(parked).build();
    WeakTrace.PassResult lonePass = WeakTrace.runPass(parked, loneSnap);
    check("hrp.e5-memo-nonroot", !lonePass.aborted && lonePass.deaths == 1
        && deathKeys(lonePass).contains(loneLabel),
        "aborted=" + lonePass.aborted + " deaths=" + lonePass.deaths);

    // E6: holder for an uncaptured fiber aborts fail-closed.
    Weak.resetForTest();
    Fiber ghost = s.forkConfigured(parent, BOOT_INFO, box("run"), 0, false);
    RootSnapshot ghostSnap = new RootSnapshot.Builder()
        .addFiber(parked).rtsRoots(List.of(ghost.threadId)).build();
    WeakTrace.PassResult ghostPass = WeakTrace.runPass(parked, ghostSnap);
    check("hrp.e6-uncaptured", ghostPass.aborted && ghostPass.abortReason != null
        && ghostPass.abortReason.contains("uncaptured"),
        "aborted=" + ghostPass.aborted + " reason=" + ghostPass.abortReason);

    // E7: the edge fires during weak activation and joins the fixed point:
    // live label activates a weak whose value box reaches a second holder.
    Weak.resetForTest();
    Fiber child2 = condChild(s, parent, box("run"));
    ByteArray label2 = new ByteArray(4);
    child2.label = label2;
    ThreadId holder2 = child2.threadId;
    Weak.mkNoFinalizer(mut, label, box(holder2));
    Weak.mkNoFinalizer(mut, label2, box("v2"));
    RootSnapshot fixSnap = new RootSnapshot.Builder()
        .addFiber(root).addFiber(child).addFiber(child2).addFiber(parked).build();
    WeakTrace.PassResult fix = WeakTrace.runPass(parked, fixSnap);
    check("hrp.e7-fixedpoint", !fix.aborted && fix.deaths == 0,
        "aborted=" + fix.aborted + " deaths=" + fix.deaths);
  }

  // ---- D1: exact identity resolution (never numeric) ----

  private static void d1Identity() throws Exception {
    Scheduler sa = new Scheduler(1);
    Scheduler sb = new Scheduler(1);
    Fiber parentA = newRoot(sa);
    Fiber parentB = newRoot(sb);
    Fiber a = condChild(sa, parentA, box("a-run"));
    Fiber b = condChild(sb, parentB, box("b-run"));
    check("hrp.e8-ids", a.id == 2 && b.id == 2, "a=" + a.id + " b=" + b.id);
    ByteArray aLabel = new ByteArray(4);
    a.label = aLabel;
    Fiber mut = fresh();
    Fiber parked = parkOn(new MVar());

    // E8a: foreign-scheduler holder (same numeric id, uncaptured fiber)
    // aborts with zero claims, never A-label retention.
    Weak.resetForTest();
    check("hrp.e8a-mk", Weak.mkNoFinalizer(mut, aLabel, box("v")) == Abi.RETURN, "mk refused");
    RootSnapshot foreignSnap = new RootSnapshot.Builder()
        .addFiber(a).addFiber(parked).rtsRoots(List.of(b.threadId)).build();
    WeakTrace.PassResult foreign = WeakTrace.runPass(parked, foreignSnap);
    check("hrp.e8a-foreign-abort", foreign.aborted && foreign.deaths == 0
        && foreign.deathRecords.isEmpty() && foreign.abortReason != null
        && foreign.abortReason.contains("uncaptured"),
        "aborted=" + foreign.aborted + " reason=" + foreign.abortReason
            + " deaths=" + foreign.deaths);

    // E8b: same-owner valid control: A's own holder keeps, no abort.
    Weak.resetForTest();
    Weak.mkNoFinalizer(mut, aLabel, box("v"));
    RootSnapshot ownSnap = new RootSnapshot.Builder()
        .addFiber(a).addFiber(parked).rtsRoots(List.of(a.threadId)).build();
    WeakTrace.PassResult own = WeakTrace.runPass(parked, ownSnap);
    check("hrp.e8b-own", !own.aborted && own.deaths == 0,
        "aborted=" + own.aborted + " deaths=" + own.deaths);

    // E8c: duplicate ids, both captured: exact identity resolution (B kept,
    // A dies). Numeric lookup would invert this (first-captured A wins).
    Weak.resetForTest();
    ByteArray bLabel = new ByteArray(4);
    b.label = bLabel;
    Weak.mkNoFinalizer(mut, aLabel, box("va"));
    Weak.mkNoFinalizer(mut, bLabel, box("vb"));
    RootSnapshot dupSnap = new RootSnapshot.Builder()
        .addFiber(a).addFiber(b).addFiber(parked).rtsRoots(List.of(b.threadId)).build();
    WeakTrace.PassResult dup = WeakTrace.runPass(parked, dupSnap);
    HashSet<Object> dupKeys = deathKeys(dup);
    check("hrp.e8c-exact", !dup.aborted && dup.deaths == 1 && dupKeys.contains(aLabel)
        && !dupKeys.contains(bLabel),
        "aborted=" + dup.aborted + " deaths=" + dup.deaths);

    // E8d: frozen id/identity mismatch aborts fail-closed.
    b.id = 999;
    Weak.resetForTest();
    RootSnapshot mismatchSnap = new RootSnapshot.Builder()
        .addFiber(b).addFiber(parked).rtsRoots(List.of(b.threadId)).build();
    WeakTrace.PassResult mismatch = WeakTrace.runPass(parked, mismatchSnap);
    check("hrp.e8d-mismatch", mismatch.aborted && mismatch.deaths == 0
        && mismatch.abortReason != null && mismatch.abortReason.contains("mismatch"),
        "aborted=" + mismatch.aborted + " reason=" + mismatch.abortReason);
  }

  // ---- D2: iterative holder expansion (Java stack never load-bearing) ----

  private static void d2Iterative() throws Exception {
    Scheduler s = new Scheduler(1);
    Fiber parent = newRoot(s);
    Fiber mut = fresh();
    Fiber parked = parkOn(new MVar());

    // E9: 4,096 conditional fibers holding the next holder in live lane
    // r[0], only the first holder rooted, last label the weak key. The
    // pass runs on a 256 KiB Java stack: recursive per-fiber expansion
    // overflows; the iterative worklist stays flat and retains the key.
    int n = 4096;
    List<Fiber> chain = new ArrayList<>(n);
    for (int i = 0; i < n; i++) {
      Fiber f = condChild(s, parent, box("run"));
      f.label = new ByteArray(4);
      chain.add(f);
    }
    for (int i = 0; i + 1 < n; i++) {
      chain.get(i).writeHandoffRef(0, chain.get(i + 1).threadId);
    }
    chain.get(n - 1).writeHandoffRef(0, box("tail"));
    ByteArray lastLabel = chain.get(n - 1).label;
    Weak.resetForTest();
    Weak.mkNoFinalizer(mut, lastLabel, box("v"));
    RootSnapshot.Builder chainBuilder = new RootSnapshot.Builder().addFiber(parked);
    for (Fiber f : chain) {
      chainBuilder.addFiber(f);
    }
    RootSnapshot chainSnap =
        chainBuilder.rtsRoots(List.of(chain.get(0).threadId)).build();
    AtomicReference<String> outcome = new AtomicReference<>();
    Thread flat = new Thread(null, () -> {
      try {
        WeakTrace.PassResult p = WeakTrace.runPass(parked, chainSnap);
        outcome.set(p.aborted ? "ABORTED " + p.abortReason : "deaths=" + p.deaths);
      } catch (StackOverflowError soe) {
        outcome.set("STACKOVERFLOW");
      } catch (Throwable th) {
        outcome.set("THREW " + th);
      }
    }, "e9-chain", 262144);
    flat.start();
    flat.join(60000);
    check("hrp.e9-joined", !flat.isAlive(), "chain pass hung");
    String got = outcome.get();
    check("hrp.e9-flat", "deaths=0".equals(got), "outcome=" + got);

    // E9b: holder cycle terminates; both labels kept.
    Weak.resetForTest();
    Fiber c1 = condChild(s, parent, box("r"));
    c1.label = new ByteArray(4);
    Fiber c2 = condChild(s, parent, box("r"));
    c2.label = new ByteArray(4);
    c1.writeHandoffRef(0, c2.threadId);
    c2.writeHandoffRef(0, c1.threadId);
    Weak.mkNoFinalizer(mut, c1.label, box("v1"));
    Weak.mkNoFinalizer(mut, c2.label, box("v2"));
    RootSnapshot cycSnap = new RootSnapshot.Builder()
        .addFiber(c1).addFiber(c2).addFiber(parked).rtsRoots(List.of(c1.threadId)).build();
    WeakTrace.PassResult cyc = WeakTrace.runPass(parked, cycSnap);
    check("hrp.e9b-cycle", !cyc.aborted && cyc.deaths == 0,
        "aborted=" + cyc.aborted + " deaths=" + cyc.deaths);

    // E9c: unrooted 64-chain control: nothing retained.
    Weak.resetForTest();
    List<Fiber> loose = new ArrayList<>(64);
    for (int i = 0; i < 64; i++) {
      Fiber f = condChild(s, parent, box("r"));
      f.label = new ByteArray(4);
      loose.add(f);
    }
    for (int i = 0; i + 1 < 64; i++) {
      loose.get(i).writeHandoffRef(0, loose.get(i + 1).threadId);
    }
    loose.get(63).writeHandoffRef(0, box("tail"));
    Weak.mkNoFinalizer(mut, loose.get(63).label, box("v"));
    RootSnapshot.Builder looseBuilder = new RootSnapshot.Builder().addFiber(parked);
    for (Fiber f : loose) {
      looseBuilder.addFiber(f);
    }
    WeakTrace.PassResult loosePass = WeakTrace.runPass(parked, looseBuilder.build());
    check("hrp.e9c-unrooted", !loosePass.aborted && loosePass.deaths == 1
        && deathKeys(loosePass).contains(loose.get(63).label),
        "aborted=" + loosePass.aborted + " deaths=" + loosePass.deaths);
  }

  // ---- D3: ThreadId-key liveness resolves captured-fiber retention ----

  private static void d3KeyLiveness() throws Exception {
    Scheduler s = new Scheduler(1);
    Fiber mut = fresh();
    Fiber parked = parkOn(new MVar());

    // E10a: STRONG fiber, its holder ONLY as a weak key (no strong lane
    // or root) stays alive: the key IS the live TSO pointer.
    Weak.resetForTest();
    Fiber strong = newRoot(s);
    ThreadId strongH = ThreadId.forFiber(strong);
    check("hrp.e10a-mk", Weak.mkNoFinalizer(mut, strongH, box("v")) == Abi.RETURN,
        "ThreadId key refused");
    RootSnapshot strongSnap =
        new RootSnapshot.Builder().addFiber(strong).addFiber(parked).build();
    WeakTrace.PassResult strongPass = WeakTrace.runPass(parked, strongSnap);
    check("hrp.e10a-strong-key", !strongPass.aborted && strongPass.deaths == 0,
        "aborted=" + strongPass.aborted + " deaths=" + strongPass.deaths);

    // E10b: the same fiber CONDITIONAL on a private MVar, with no
    // reachable resource or holder: the key dies.
    Weak.resetForTest();
    if (strong.scheduler != s || strong.capId != 0 || strong.mountedCap != null) {
      throw new AssertionError(
          "e10b precondition scheduler=" + strong.scheduler + " cap=" + strong.capId
              + " mountedCap=" + strong.mountedCap);
    }
    strong.next = ReEnter.frame();
    strong.mount(s.caps.get(0));
    try {
      int st = new MVar().take(strong);
      if (st != Abi.BLOCK || strong.state != FiberState.BLOCKED) {
        throw new AssertionError("e10b park status=" + st + " state=" + strong.state);
      }
    } finally {
      strong.saveAndUnmount();
    }
    Weak.mkNoFinalizer(mut, strongH, box("v"));
    RootSnapshot condSnap =
        new RootSnapshot.Builder().addFiber(strong).addFiber(parked).build();
    WeakTrace.PassResult condPass = WeakTrace.runPass(parked, condSnap);
    check("hrp.e10b-cond-death", !condPass.aborted && condPass.deaths == 1
        && deathKeys(condPass).contains(strongH),
        "aborted=" + condPass.aborted + " deaths=" + condPass.deaths);

    // E10c: external-waker control: an ALWAYS_LIVE timer-parked fiber's
    // holder-key stays alive with no strong holder.
    Weak.resetForTest();
    Scheduler s2 = new Scheduler(1);
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s2.trace);
    s2.attachTimers(ts);
    Fiber timer = s2.newFiber(0);
    if (timer.scheduler != s2 || timer.capId != 0 || timer.mountedCap != null) {
      s2.shutdown();
      throw new AssertionError(
          "e10c precondition scheduler=" + timer.scheduler + " cap=" + timer.capId
              + " mountedCap=" + timer.mountedCap);
    }
    timer.next = ContinueResume.frame();
    int dst;
    timer.mount(s2.caps.get(0));
    try {
      timer.r[0] = box("timer-act");
      dst = Delay.delayUs(timer, 1000);
    } finally {
      timer.saveAndUnmount();
    }
    if (dst != Abi.BLOCK || timer.state != FiberState.BLOCKED) {
      s2.shutdown();
      throw new AssertionError("e10c park status=" + dst + " state=" + timer.state);
    }
    ThreadId timerH = ThreadId.forFiber(timer);
    Weak.mkNoFinalizer(mut, timerH, box("v"));
    RootSnapshot timerSnap =
        new RootSnapshot.Builder().addFiber(timer).addFiber(parked).build();
    WeakTrace.PassResult timerPass = WeakTrace.runPass(parked, timerSnap);
    s2.shutdown();
    check("hrp.e10c-waker-key", !timerPass.aborted && timerPass.deaths == 0,
        "aborted=" + timerPass.aborted + " deaths=" + timerPass.deaths);

    // E10d: retained-DONE behavior pin: a reached DONE holder keeps a weak
    // key to the same TSO alive while stack/raised stay unretained (no
    // execution revival).
    Weak.resetForTest();
    Fiber done = s.forkConfigured(parentOf(s), BOOT_INFO, box("run"), 0, false);
    ByteArray payload = new ByteArray(4);
    done.label = new ByteArray(4);
    done.raised = new HsException("died", payload);
    done.next = BOOT_INFO;
    done.writeHandoffRef(0, box("marker"));
    done.state = FiberState.DONE;
    ThreadId doneH = done.threadId;
    Weak.mkNoFinalizer(mut, doneH, box("v1"));
    Weak.mkNoFinalizer(mut, payload, box("v2"));
    RootSnapshot doneSnap = new RootSnapshot.Builder()
        .addFiber(done).addFiber(parked).rtsRoots(List.of(doneH)).build();
    WeakTrace.PassResult donePass = WeakTrace.runPass(parked, doneSnap);
    HashSet<Object> doneKeys = deathKeys(donePass);
    check("hrp.e10d-done-key", !donePass.aborted && donePass.deaths == 1
        && doneKeys.contains(payload) && !doneKeys.contains(doneH),
        "aborted=" + donePass.aborted + " deaths=" + donePass.deaths);

    // E10e: wait-activated conditional fiber, holder never strongly
    // reached: the holder-key lives exactly when the resource does.
    Weak.resetForTest();
    MVar gate = new MVar();
    Fiber waiter = s.newFiber(0);
    if (waiter.scheduler != s || waiter.capId != 0 || waiter.mountedCap != null) {
      throw new AssertionError(
          "e10e precondition scheduler=" + waiter.scheduler + " cap=" + waiter.capId
              + " mountedCap=" + waiter.mountedCap);
    }
    waiter.next = ReEnter.frame();
    waiter.mount(s.caps.get(0));
    try {
      int wst = gate.take(waiter);
      if (wst != Abi.BLOCK || waiter.state != FiberState.BLOCKED) {
        throw new AssertionError("e10e park status=" + wst + " state=" + waiter.state);
      }
    } finally {
      waiter.saveAndUnmount();
    }
    ThreadId waiterH = ThreadId.forFiber(waiter);
    Weak.mkNoFinalizer(mut, waiterH, box("v"));
    RootSnapshot edgedSnap = new RootSnapshot.Builder()
        .addFiber(waiter).addFiber(parked).statics(List.of(gate)).build();
    WeakTrace.PassResult edged = WeakTrace.runPass(parked, edgedSnap);
    check("hrp.e10e-edged-key", !edged.aborted && edged.deaths == 0,
        "aborted=" + edged.aborted + " deaths=" + edged.deaths);
    Weak.resetForTest();
    Weak.mkNoFinalizer(mut, waiterH, box("v"));
    RootSnapshot unedgedSnap =
        new RootSnapshot.Builder().addFiber(waiter).addFiber(parked).build();
    WeakTrace.PassResult unedged = WeakTrace.runPass(parked, unedgedSnap);
    check("hrp.e10e-unedged-death", !unedged.aborted && unedged.deaths == 1
        && deathKeys(unedged).contains(waiterH),
        "aborted=" + unedged.aborted + " deaths=" + unedged.deaths);
  }

  /** Fresh owned parent for DONE-family legs (allocator-owned, id 1). */
  private static Fiber parentOf(Scheduler s) {
    return newRoot(s);
  }
}
