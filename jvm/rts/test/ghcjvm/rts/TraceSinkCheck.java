// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Field;
import java.lang.reflect.RecordComponent;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashSet;
import java.util.List;
import java.util.Random;
import java.util.Set;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;

/**
 * The Etc trace trio sink proof (Goal 0024): gate-before-read paired
 * negatives, copy-on-emit lifetime, oversize drops, ring-full drops,
 * sequence/kind/capId records, determinism (no clock), a bounded
 * two-thread emit smoke, guest-visibility (controls hidden, trio
 * facades link from a guest package), and large-STATIC bounded reads
 * (no whole-suffix copy).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -Xverify:all -cp <classes>
 * ghcjvm.rts.TraceSinkCheck}. No modes: this is the RTS side only.
 */
public final class TraceSinkCheck {
  private TraceSinkCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok " + name);
    } else {
      System.out.println("FAIL " + name + ": " + detail);
      FAILURES.add(name);
    }
  }

  /** One trio emit; the address/fiber/length close over the case. */
  @FunctionalInterface
  private interface Emit {
    void run();
  }

  private static Fiber fiber(int cap) {
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.capId = cap;
    return f;
  }

  private static NativeSegment filled(int size, byte fill) {
    NativeSegment seg = new NativeSegment(size);
    Addr base = seg.addr(0);
    for (int i = 0; i < size; i++) {
      base.writeInt8Off(i, fill);
    }
    return seg;
  }

  // The boot libraries consult TraceFlags.user before building user messages.
  // Disabling just this class must leave event logging itself enabled.
  private static void traceUserFlag() {
    RtsFlags.resetForTest();
    check("no -l", !TraceSink.userTraceFlag(), "default user flag");
    RtsFlags.parse(List.of("+RTS", "-l-u", "-RTS"));
    check("disabled user class", RtsFlags.eventlogEnabled() &&
        !TraceSink.userTraceFlag() && !TraceSink.isEnabled(), "-l-u");
    RtsFlags.parse(List.of("+RTS", "-l-au", "-RTS"));
    check("re-enable after all", TraceSink.userTraceFlag() &&
        TraceSink.isEnabled(), "-l-au");
    RtsFlags.parse(List.of("+RTS", "-l-a", "-RTS"));
    check("all classes disabled", !TraceSink.userTraceFlag(), "-l-a");
    RtsFlags.parse(List.of("+RTS", "-l", "-RTS"));
    check("fresh defaults", TraceSink.userTraceFlag(), "repeated -l");
    try {
      RtsFlags.parse(List.of("+RTS", "-l-", "-RTS"));
      check("invalid negation", false, "accepted trailing '-'");
    } catch (IllegalStateException expected) {
      check("invalid negation", TraceSink.userTraceFlag(), "flag mutated");
    }
    RtsFlags.resetForTest();
    check("reset user class", !TraceSink.userTraceFlag() &&
        !TraceSink.isEnabled(), "stale trace flags");
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      System.err.println("usage: TraceSinkCheck");
      System.exit(2);
    }
    defaultDisabled();
    traceUserFlag();
    disabledTrioSilent();
    enabledTrioPosts();
    pairedNegatives();
    lifetimeCopy();
    oversizeRejects();
    ringFullDrops();
    seqKindCap();
    determinism();
    twoThreads();
    disableInFlight();
    counterDrains();
    ringFullOrder();
    controlVisibility();
    guestRefusal();
    largeStaticBounded();
    m1OverflowGuard();
    TraceSink.resetForTest();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("TraceSinkCheck: " + passed + " checks passed");
  }

  // (0) Defaults and the basic post. --------------------------------------

  private static void defaultDisabled() {
    check("default disabled", !TraceSink.isEnabled(), "enabled on fresh JVM");
    check("default ring empty", TraceSink.drain().isEmpty(), "stale events");
    check("default drops zero", TraceSink.dropped() == 0, "stale drops");
    check("default rejects zero", TraceSink.rejectedOversize() == 0, "stale rejects");
  }

  private static void disabledTrioSilent() {
    TraceSink.resetForTest();
    Fiber f = fiber(0);
    Addr s = Addr.staticBytes("quiet".getBytes(StandardCharsets.UTF_8));
    TraceSink.traceEvent(f, s);
    TraceSink.traceBinaryEvent(f, s, 5);
    TraceSink.traceMarker(f, s);
    check("disabled trio posts nothing",
        TraceSink.drain().isEmpty() && TraceSink.dropped() == 0
            && TraceSink.rejectedOversize() == 0,
        "ring or counters moved");
  }

  private static void enabledTrioPosts() {
    TraceSink.resetForTest();
    TraceSink.setEnabled(true);
    Fiber f = fiber(2);
    Addr s = Addr.staticBytes("lit".getBytes(StandardCharsets.UTF_8));
    TraceSink.traceEvent(f, s);
    TraceSink.traceBinaryEvent(f, s, 3);
    TraceSink.traceMarker(f, s);
    List<TraceSink.Event> got = TraceSink.drain();
    check("enabled trio drains 3", got.size() == 3, "size=" + got.size());
    if (got.size() == 3) {
      check("enabled trio kinds",
          got.get(0).kind() == TraceSink.Kind.EVENT
              && got.get(1).kind() == TraceSink.Kind.BINARY
              && got.get(2).kind() == TraceSink.Kind.MARKER,
          got.toString());
      check("enabled trio bytes",
          Arrays.equals(got.get(0).bytes(), new byte[] {'l', 'i', 't'})
              && Arrays.equals(got.get(1).bytes(), new byte[] {'l', 'i', 't'})
              && Arrays.equals(got.get(2).bytes(), new byte[] {'l', 'i', 't'}),
          got.toString());
      check("enabled trio caps",
          got.get(0).cap() == 2 && got.get(1).cap() == 2 && got.get(2).cap() == 2,
          got.toString());
    }
    TraceSink.resetForTest();
  }

  // (1) Gate-before-read paired negatives. ---------------------------------

  /**
   * Disabled + invalid input is quiet with zero ring contact; enabled +
   * the same input faults; the sink stays usable after the fault.
   */
  private static void pairedFault(String name, Emit e) {
    TraceSink.resetForTest();
    boolean quiet = true;
    String quietThrow = "";
    try {
      e.run();
    } catch (Throwable t) {
      quiet = false;
      quietThrow = t.toString();
    }
    check(name + " disabled-quiet",
        quiet && TraceSink.drain().isEmpty() && TraceSink.dropped() == 0
            && TraceSink.rejectedOversize() == 0,
        quietThrow);
    TraceSink.setEnabled(true);
    boolean faulted = false;
    String thrown = "";
    try {
      e.run();
    } catch (Throwable t) {
      faulted = true;
      thrown = t.getClass().getName();
    }
    check(name + " enabled-faults", faulted, "silent (" + thrown + ")");
    TraceSink.traceEvent(fiber(0), Addr.staticBytes(new byte[] {'o', 'k'}));
    check(name + " usable-after-fault", TraceSink.drain().size() == 1, thrown);
    TraceSink.resetForTest();
  }

  private static void pairedNegatives() {
    Fiber f = fiber(0);
    Addr pure = Addr.pure(7);
    Addr nullAddr = Addr.nullAddr();
    NativeSegment closed = new NativeSegment(8);
    Addr closedAddr = closed.addr(0);
    closed.close();
    NativeSegment tiny = new NativeSegment(4);
    Addr tinyBase = tiny.addr(0);
    for (int i = 0; i < 4; i++) {
      tinyBase.writeInt8Off(i, (byte) 'z');
    }
    Addr oobScan = tiny.addr(0); // 4 nonzero bytes, scan runs off the end
    Addr oobToken = tiny.addr(9); // token already past the end
    Addr staticOob = Addr.staticBytes(new byte[] {1}).plus(5);
    for (String op : List.of("event", "binary", "marker")) {
      pairedFault(op + " null-addr", () -> emit(op, f, null, 3));
      pairedFault(op + " null-fiber",
          () -> emit(op, null, Addr.staticBytes(new byte[] {'x'}), 1));
      pairedFault(op + " pure-addr", () -> emit(op, f, pure, 3));
      pairedFault(op + " nulladdr-token", () -> emit(op, f, nullAddr, 3));
      pairedFault(op + " closed-native", () -> emit(op, f, closedAddr, 3));
      // The binary length must run past the 4-byte span to fault; len 3
      // is a valid in-span read and stays silent by design.
      pairedFault(op + " oob-scan", () -> emit(op, f, oobScan, op.equals("binary") ? 8 : 3));
      pairedFault(op + " oob-token", () -> emit(op, f, oobToken, 3));
      pairedFault(op + " static-oob-token", () -> emit(op, f, staticOob, 1));
    }
    pairedFault("binary static-past-terminator",
        () -> TraceSink.traceBinaryEvent(f, Addr.staticBytes(new byte[] {'a', 'b'}), 4));
    tiny.close();
    // A null fiber faults uniformly on every enabled path, including the
    // binary length check (fiber validation precedes the reject check).
    TraceSink.resetForTest();
    TraceSink.setEnabled(true);
    boolean nullFiberFaults = false;
    try {
      TraceSink.traceBinaryEvent(null, Addr.staticBytes(new byte[] {'x'}), -1);
    } catch (IllegalStateException expected) {
      nullFiberFaults = true;
    } catch (Throwable t) {
      check("binary null-fiber-oversize faults", false, t.toString());
    }
    check("binary null-fiber-oversize faults", nullFiberFaults, "silent");
    check("binary null-fiber-oversize no reject", TraceSink.rejectedOversize() == 0,
        "rejects=" + TraceSink.rejectedOversize());
    TraceSink.resetForTest();
  }

  private static void emit(String op, Fiber f, Addr a, long len) {
    switch (op) {
      case "event" -> TraceSink.traceEvent(f, a);
      case "binary" -> TraceSink.traceBinaryEvent(f, a, len);
      case "marker" -> TraceSink.traceMarker(f, a);
      default -> throw new IllegalArgumentException(op);
    }
  }

  // (2) Copy-on-emit lifetime. ----------------------------------------------

  private static void lifetimeCopy() {
    TraceSink.resetForTest();
    TraceSink.setEnabled(true);
    Fiber f = fiber(1);
    try (NativeSegment seg = filled(16, (byte) 0)) {
      Addr base = seg.addr(0);
      byte[] hello = {'h', 'e', 'l', 'l', 'o', 0};
      for (int i = 0; i < hello.length; i++) {
        base.writeInt8Off(i, hello[i]);
      }
      TraceSink.traceEvent(f, base);
      TraceSink.traceMarker(f, base);
      byte[] payload = {9, 8, 7, 6, 5, 4, 3, 2};
      for (int i = 0; i < payload.length; i++) {
        base.writeInt8Off(8 + i, payload[i]);
      }
      TraceSink.traceBinaryEvent(f, seg.addr(8), 8);
      // Post-emit guest mutation: clobber the whole segment.
      for (int i = 0; i < 16; i++) {
        base.writeInt8Off(i, (byte) 'X');
      }
      List<TraceSink.Event> got = TraceSink.drain();
      check("lifetime drains 3", got.size() == 3, "size=" + got.size());
      if (got.size() == 3) {
        byte[] want = {'h', 'e', 'l', 'l', 'o'};
        check("lifetime event copy",
            Arrays.equals(got.get(0).bytes(), want), Arrays.toString(got.get(0).bytes()));
        check("lifetime marker copy",
            Arrays.equals(got.get(1).bytes(), want), Arrays.toString(got.get(1).bytes()));
        check("lifetime binary copy",
            Arrays.equals(got.get(2).bytes(), payload), Arrays.toString(got.get(2).bytes()));
      }
      check("lifetime second drain empty", TraceSink.drain().isEmpty(), "stale records");
    }
    TraceSink.resetForTest();
  }

  // (3) Oversize drops: no event, rejection counter +1. --------------------------

  private static void oversizeRejects() {
    TraceSink.resetForTest();
    TraceSink.setEnabled(true);
    Fiber f = fiber(0);
    // String oversize, both profiles and both string ops: no event, +1 each.
    byte[] big = new byte[70000];
    Arrays.fill(big, (byte) 'a');
    TraceSink.traceEvent(f, Addr.staticBytes(big));
    TraceSink.traceMarker(f, Addr.staticBytes(big));
    byte[] capPlusOne = new byte[TraceSink.MAX_PAYLOAD_BYTES + 1];
    Arrays.fill(capPlusOne, (byte) 'b');
    TraceSink.traceEvent(f, Addr.staticBytes(capPlusOne));
    try (NativeSegment seg = filled(70000, (byte) 'd')) {
      TraceSink.traceEvent(f, seg.addr(0));
      TraceSink.traceMarker(f, seg.addr(0));
    }
    check("string oversize no events", TraceSink.drain().isEmpty(), "an event leaked");
    check("string oversize rejects x5", TraceSink.rejectedOversize() == 5,
        "rejects=" + TraceSink.rejectedOversize());
    // String cap boundaries: 65535 emits whole, NUL at 65535 emits 65535.
    byte[] capExact = new byte[TraceSink.MAX_PAYLOAD_BYTES];
    Arrays.fill(capExact, (byte) 'e');
    TraceSink.traceEvent(f, Addr.staticBytes(capExact));
    byte[] nulAtCap = new byte[TraceSink.MAX_PAYLOAD_BYTES + 1];
    Arrays.fill(nulAtCap, (byte) 'c');
    nulAtCap[TraceSink.MAX_PAYLOAD_BYTES] = 0;
    TraceSink.traceMarker(f, Addr.staticBytes(nulAtCap));
    List<TraceSink.Event> bounds = TraceSink.drain();
    check("string cap boundaries drain 2", bounds.size() == 2, "size=" + bounds.size());
    if (bounds.size() == 2) {
      check("string 65535 whole",
          bounds.get(0).bytes().length == TraceSink.MAX_PAYLOAD_BYTES
              && bounds.get(0).bytes()[0] == 'e',
          "len=" + bounds.get(0).bytes().length);
      check("string NUL-at-65535 emits 65535",
          bounds.get(1).bytes().length == TraceSink.MAX_PAYLOAD_BYTES
              && bounds.get(1).kind() == TraceSink.Kind.MARKER,
          "len=" + bounds.get(1).bytes().length);
      check("rejects consume no seq",
          bounds.get(0).seq() == 0 && bounds.get(1).seq() == 1,
          "seqs=" + bounds.get(0).seq() + "," + bounds.get(1).seq());
    }
    // Binary oversize: no event, no Addr contact (null stays quiet), +1 each.
    TraceSink.traceBinaryEvent(f, Addr.staticBytes(new byte[] {'x'}), 70000);
    TraceSink.traceBinaryEvent(f, Addr.staticBytes(new byte[] {'x'}),
        TraceSink.MAX_PAYLOAD_BYTES + 1L);
    TraceSink.traceBinaryEvent(f, Addr.staticBytes(new byte[] {'x'}), Long.MAX_VALUE);
    TraceSink.traceBinaryEvent(f, null, 70000);
    TraceSink.traceBinaryEvent(f, null, -1);
    // Binary negative: rejected like any out-of-range length, never posted.
    TraceSink.traceBinaryEvent(f, Addr.staticBytes(new byte[] {'x'}), -1);
    TraceSink.traceBinaryEvent(f, Addr.staticBytes(new byte[] {'x'}), Long.MIN_VALUE);
    check("binary oversize no events", TraceSink.drain().isEmpty(), "an event leaked");
    check("binary oversize+negative rejects x7", TraceSink.rejectedOversize() == 5 + 7,
        "rejects=" + TraceSink.rejectedOversize());
    // Binary cap boundaries: 65535 and 0 emit, then the drain takes the count.
    try (NativeSegment seg = filled(TraceSink.MAX_PAYLOAD_BYTES, (byte) 'g')) {
      TraceSink.traceBinaryEvent(f, seg.addr(0), TraceSink.MAX_PAYLOAD_BYTES);
      TraceSink.traceBinaryEvent(f, seg.addr(0), 0);
      List<TraceSink.Event> bin = TraceSink.drain();
      check("binary boundaries drain 2", bin.size() == 2, "size=" + bin.size());
      if (bin.size() == 2) {
        check("binary 65535 whole", bin.get(0).bytes().length == TraceSink.MAX_PAYLOAD_BYTES,
            "len=" + bin.get(0).bytes().length);
        check("binary zero empty", bin.get(1).bytes().length == 0,
            "len=" + bin.get(1).bytes().length);
        check("rejects consume no seq (binary)",
            bin.get(0).seq() == 2 && bin.get(1).seq() == 3,
            "seqs=" + bin.get(0).seq() + "," + bin.get(1).seq());
      }
    }
    Addr ab = Addr.staticBytes(new byte[] {'a', 'b'});
    TraceSink.traceBinaryEvent(f, ab, 3);
    List<TraceSink.Event> term = TraceSink.drain();
    check("binary terminator byte",
        term.size() == 1 && Arrays.equals(term.get(0).bytes(), new byte[] {'a', 'b', 0}),
        term.toString());
    check("rejects drain separately", TraceSink.drainRejectedOversize() == 12,
        "take mismatch");
    check("rejects reset after drain", TraceSink.drainRejectedOversize() == 0, "not reset");
    check("rejects leave drops alone", TraceSink.dropped() == 0,
        "dropped=" + TraceSink.dropped());
    TraceSink.resetForTest();
  }

  // (4) Ring-full drops the newest. -------------------------------------------

  private static void ringFullDrops() {
    TraceSink.resetForTest();
    TraceSink.setEnabled(true);
    Fiber f = fiber(4);
    Addr one = Addr.staticBytes(new byte[] {'e'});
    for (int i = 0; i < TraceSink.RING_CAP_EVENTS; i++) {
      TraceSink.traceEvent(f, one);
    }
    check("ring full no drops yet", TraceSink.dropped() == 0, "dropped=" + TraceSink.dropped());
    for (int i = 0; i < 5; i++) {
      TraceSink.traceMarker(f, one);
    }
    check("ring-full drops newest x5", TraceSink.dropped() == 5, "dropped=" + TraceSink.dropped());
    List<TraceSink.Event> got = TraceSink.drain();
    check("ring keeps oldest 4096", got.size() == TraceSink.RING_CAP_EVENTS, "size=" + got.size());
    if (got.size() == TraceSink.RING_CAP_EVENTS) {
      check("ring seqs 0..4095",
          got.get(0).seq() == 0 && got.get(got.size() - 1).seq() == TraceSink.RING_CAP_EVENTS - 1,
          "first=" + got.get(0).seq() + " last=" + got.get(got.size() - 1).seq());
      boolean kinds = true;
      for (TraceSink.Event e : got) {
        kinds &= e.kind() == TraceSink.Kind.EVENT;
      }
      check("ring holds pre-full posts only", kinds, "a dropped marker leaked in");
    }
    check("drain keeps drop count", TraceSink.dropped() == 5, "dropped=" + TraceSink.dropped());
    check("drops drain separately", TraceSink.drainDropped() == 5, "take mismatch");
    check("drops reset after drain", TraceSink.drainDropped() == 0, "not reset");
    TraceSink.traceEvent(f, one);
    List<TraceSink.Event> after = TraceSink.drain();
    check("drops consume no seq",
        after.size() == 1 && after.get(0).seq() == TraceSink.RING_CAP_EVENTS,
        after.toString());
    TraceSink.resetForTest();
  }

  // (5) Sequence, kind and capId. ----------------------------------------------

  private static void seqKindCap() {
    TraceSink.resetForTest();
    TraceSink.setEnabled(true);
    Addr s = Addr.staticBytes(new byte[] {'q'});
    TraceSink.traceEvent(fiber(0), s);
    TraceSink.traceBinaryEvent(fiber(5), s, 1);
    TraceSink.traceMarker(fiber(9), s);
    List<TraceSink.Event> got = TraceSink.drain();
    check("seqkind drains 3", got.size() == 3, "size=" + got.size());
    if (got.size() == 3) {
      check("seq strictly +1",
          got.get(0).seq() + 1 == got.get(1).seq()
              && got.get(1).seq() + 1 == got.get(2).seq(),
          got.toString());
      check("kinds event/binary/marker",
          got.get(0).kind() == TraceSink.Kind.EVENT
              && got.get(1).kind() == TraceSink.Kind.BINARY
              && got.get(2).kind() == TraceSink.Kind.MARKER,
          got.toString());
      check("caps 0/5/9",
          got.get(0).cap() == 0 && got.get(1).cap() == 5 && got.get(2).cap() == 9,
          got.toString());
    }
    TraceSink.resetForTest();
  }

  // (6) Determinism and the no-clock shape. ------------------------------------

  private static void script() {
    Addr a = Addr.staticBytes("alpha".getBytes(StandardCharsets.UTF_8));
    Addr b = Addr.staticBytes("beta".getBytes(StandardCharsets.UTF_8));
    TraceSink.traceEvent(fiber(1), a);
    TraceSink.traceBinaryEvent(fiber(2), b, 4);
    TraceSink.traceMarker(fiber(1), b);
    TraceSink.traceEvent(fiber(2), b);
  }

  private static boolean sameRecord(TraceSink.Event x, TraceSink.Event y) {
    return x.seq() == y.seq()
        && x.kind() == y.kind()
        && x.cap() == y.cap()
        && Arrays.equals(x.bytes(), y.bytes());
  }

  private static void determinism() {
    TraceSink.resetForTest();
    TraceSink.setEnabled(true);
    script();
    List<TraceSink.Event> first = TraceSink.drain();
    TraceSink.resetForTest();
    TraceSink.setEnabled(true);
    script();
    List<TraceSink.Event> second = TraceSink.drain();
    check("determinism same size",
        first.size() == 4 && second.size() == 4,
        first.size() + "/" + second.size());
    boolean same = first.size() == second.size();
    for (int i = 0; same && i < first.size(); i++) {
      same = sameRecord(first.get(i), second.get(i));
    }
    check("determinism same drain", same, first + " vs " + second);
    List<String> components = new ArrayList<>();
    for (RecordComponent c : TraceSink.Event.class.getRecordComponents()) {
      components.add(c.getName());
    }
    check("record shape seq/kind/cap/bytes (no clock)",
        components.equals(List.of("seq", "kind", "cap", "bytes")),
        components.toString());
    Class<?> seqType = null;
    for (RecordComponent c : TraceSink.Event.class.getRecordComponents()) {
      if (c.getName().equals("seq")) {
        seqType = c.getType();
      }
    }
    check("seq is long", seqType == long.class, String.valueOf(seqType));
    TraceSink.resetForTest();
  }

  // (C1) Disable neither fences nor revokes an admitted emit. --------------------

  /**
   * Controlled latch interleaving: the emitter passes the gate and parks
   * in the gate hook; disable plus drain both return (empty); the
   * emitter is released and completes; the second drain shows the
   * record. No quiescence is claimed, and none is observed.
   */
  private static void disableInFlight() {
    TraceSink.resetForTest();
    TraceSink.setEnabled(true);
    CountDownLatch gatePassed = new CountDownLatch(1);
    CountDownLatch release = new CountDownLatch(1);
    List<Throwable> errors = new ArrayList<>();
    TraceSink.gateHookForTest = () -> {
      gatePassed.countDown();
      try {
        if (!release.await(60, TimeUnit.SECONDS)) {
          synchronized (errors) {
            errors.add(new AssertionError("hook release timed out"));
          }
        }
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        synchronized (errors) {
          errors.add(e);
        }
      }
    };
    try {
      Fiber f = fiber(0);
      Addr lit = Addr.staticBytes("in-flight".getBytes(StandardCharsets.UTF_8));
      Thread emitter = new Thread(() -> {
        try {
          TraceSink.traceEvent(f, lit);
        } catch (Throwable t) {
          synchronized (errors) {
            errors.add(t);
          }
        }
      });
      emitter.start();
      boolean passed = false;
      try {
        passed = gatePassed.await(60, TimeUnit.SECONDS);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
      }
      check("in-flight gate passed", passed, "emitter never reached the hook");
      if (!passed) {
        release.countDown();
        return;
      }
      TraceSink.setEnabled(false);
      List<TraceSink.Event> first = TraceSink.drain();
      check("in-flight first drain empty", first.isEmpty(), first.toString());
      release.countDown();
      try {
        emitter.join(60_000);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
      }
      check("in-flight emitter joined", !emitter.isAlive(), "stalled mid-flight");
      List<TraceSink.Event> second = TraceSink.drain();
      check("in-flight second drain shows it",
          second.size() == 1
              && Arrays.equals(second.get(0).bytes(),
                  "in-flight".getBytes(StandardCharsets.UTF_8))
              && second.get(0).kind() == TraceSink.Kind.EVENT
              && second.get(0).seq() == 0,
          second.toString());
      synchronized (errors) {
        check("in-flight threads quiet", errors.isEmpty(), errors.toString());
      }
    } finally {
      TraceSink.resetForTest();
    }
  }

  // (C2a) Event and counter drains are individually atomic. ----------------------

  private static void counterDrains() {
    TraceSink.resetForTest();
    TraceSink.setEnabled(true);
    Fiber f = fiber(0);
    Addr one = Addr.staticBytes(new byte[] {'c'});
    for (int i = 0; i < TraceSink.RING_CAP_EVENTS; i++) {
      TraceSink.traceEvent(f, one);
    }
    TraceSink.traceEvent(f, one);
    TraceSink.traceEvent(f, one);
    TraceSink.traceBinaryEvent(f, one, -1);
    TraceSink.traceBinaryEvent(f, one, 70000);
    TraceSink.traceBinaryEvent(f, one, Long.MIN_VALUE);
    check("counter both nonzero",
        TraceSink.dropped() == 2 && TraceSink.rejectedOversize() == 3,
        "dropped=" + TraceSink.dropped() + " rejects=" + TraceSink.rejectedOversize());
    check("counter drain ring", TraceSink.drain().size() == TraceSink.RING_CAP_EVENTS,
        "ring short");
    check("counter drain touches neither",
        TraceSink.dropped() == 2 && TraceSink.rejectedOversize() == 3,
        "dropped=" + TraceSink.dropped() + " rejects=" + TraceSink.rejectedOversize());
    check("counter drops take", TraceSink.drainDropped() == 2, "take mismatch");
    check("counter drops take keeps rejects", TraceSink.rejectedOversize() == 3,
        "rejects=" + TraceSink.rejectedOversize());
    check("counter rejects take", TraceSink.drainRejectedOversize() == 3, "take mismatch");
    check("counter rejects take keeps drops", TraceSink.dropped() == 0,
        "dropped=" + TraceSink.dropped());
    TraceSink.resetForTest();
  }

  // (C2b) Ring-full order: validate first, then capacity. --------------------------

  private static void ringFullOrder() {
    TraceSink.resetForTest();
    TraceSink.setEnabled(true);
    Fiber f = fiber(0);
    Addr one = Addr.staticBytes(new byte[] {'o'});
    for (int i = 0; i < TraceSink.RING_CAP_EVENTS; i++) {
      TraceSink.traceEvent(f, one);
    }
    // Invalid addresses fault even when full; the drop count stays put.
    boolean pureFaults = false;
    try {
      TraceSink.traceEvent(f, Addr.pure(3));
    } catch (IllegalStateException expected) {
      pureFaults = true;
    }
    check("full invalid faults", pureFaults, "silent under pressure");
    boolean nullFaults = false;
    try {
      TraceSink.traceMarker(f, null);
    } catch (IllegalStateException expected) {
      nullFaults = true;
    }
    check("full null faults", nullFaults, "silent under pressure");
    check("full faults count nothing",
        TraceSink.dropped() == 0 && TraceSink.rejectedOversize() == 0,
        "dropped=" + TraceSink.dropped() + " rejects=" + TraceSink.rejectedOversize());
    // Oversize still rejects (not drops) when full.
    TraceSink.traceBinaryEvent(f, one, 70000);
    TraceSink.traceBinaryEvent(f, one, -1);
    check("full oversize rejects x2", TraceSink.rejectedOversize() == 2,
        "rejects=" + TraceSink.rejectedOversize());
    check("full oversize drops nothing", TraceSink.dropped() == 0,
        "dropped=" + TraceSink.dropped());
    // Only a valid emit past capacity drops the newest and counts.
    TraceSink.traceEvent(f, one);
    check("full valid drops x1", TraceSink.dropped() == 1,
        "dropped=" + TraceSink.dropped());
    List<TraceSink.Event> got = TraceSink.drain();
    check("full ring still oldest", got.size() == TraceSink.RING_CAP_EVENTS
        && got.get(got.size() - 1).seq() == TraceSink.RING_CAP_EVENTS - 1,
        "size=" + got.size());
    TraceSink.resetForTest();
  }

  // (A1) Controls are not public: only the trio facades stay visible. ----------

  private static void controlVisibility() {
    controlHidden("setEnabled", boolean.class);
    controlHidden("isEnabled");
    controlHidden("drain");
    controlHidden("dropped");
    controlHidden("drainDropped");
    controlHidden("rejectedOversize");
    controlHidden("drainRejectedOversize");
    boolean facades = true;
    String detail = "";
    try {
      TraceSink.class.getMethod("traceEvent", Fiber.class, Addr.class);
      TraceSink.class.getMethod("traceBinaryEvent", Fiber.class, Addr.class, long.class);
      TraceSink.class.getMethod("traceMarker", Fiber.class, Addr.class);
    } catch (NoSuchMethodException e) {
      facades = false;
      detail = e.toString();
    }
    check("trio facades stay public", facades, detail);
    capHidden("MAX_PAYLOAD_BYTES");
    capHidden("STRING_SCAN_BYTES");
    capHidden("RING_CAP_EVENTS");
  }

  private static void controlHidden(String name, Class<?>... params) {
    boolean hidden;
    String detail = "";
    try {
      TraceSink.class.getMethod(name, params);
      hidden = false;
      detail = "still public";
    } catch (NoSuchMethodException e) {
      hidden = true;
    }
    check("control hidden: " + name, hidden, detail);
  }

  private static void capHidden(String name) {
    boolean hidden;
    String detail = "";
    try {
      TraceSink.class.getField(name);
      hidden = false;
      detail = "still public";
    } catch (NoSuchFieldException e) {
      hidden = true;
    }
    check("cap hidden: " + name, hidden, detail);
  }

  // (A2) Planted guest probes: controls refuse at linkage, trio links. --------

  /** Defines one guest-packaged probe class. */
  private static final class GuestLoader extends ClassLoader {
    GuestLoader() {
      super(TraceSinkCheck.class.getClassLoader());
    }

    Class<?> define(String binary, byte[] bytes) {
      return defineClass(binary, bytes, 0, bytes.length);
    }
  }

  private static final ClassDesc CD_TRACE_SINK = ClassDesc.of("ghcjvm.rts.TraceSink");
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_VOID_RUN = MethodTypeDesc.of(ConstantDescs.CD_void);
  private static final MethodTypeDesc MT_SET_ENABLED =
      MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_boolean);
  private static final MethodTypeDesc MT_GET_BOOLEAN =
      MethodTypeDesc.of(ConstantDescs.CD_boolean);
  private static final MethodTypeDesc MT_GET_LONG = MethodTypeDesc.of(ConstantDescs.CD_long);
  private static final MethodTypeDesc MT_DRAIN =
      MethodTypeDesc.of(ClassDesc.of("java.util.List"));
  private static final MethodTypeDesc MT_EVENT =
      MethodTypeDesc.of(ConstantDescs.CD_void, CD_FIBER, CD_ADDR);
  private static final MethodTypeDesc MT_BINARY =
      MethodTypeDesc.of(ConstantDescs.CD_void, CD_FIBER, CD_ADDR, ConstantDescs.CD_long);
  private static final MethodTypeDesc MT_TRIO_RUN = MethodTypeDesc.of(ConstantDescs.CD_void,
      CD_FIBER, ConstantDescs.CD_Object, ConstantDescs.CD_long);

  /**
   * Builds {@code guestprobe.<tag>} with {@code public static void run()}
   * performing one sink-control call. The ClassFile API bypasses javac
   * access checks, so the planted bytecode is well-formed (it verifies)
   * and fails closed only at linkage with {@code IllegalAccessError}:
   * exactly what guest bytecode hits once the Loader allowlists {@code
   * ghcjvm/rts/TraceSink} (class-only: the class resolves, the member
   * access does not). {@code shape} 0 pushes {@code true} for a void
   * call, 1 pops a one-slot result, 2 pops a long result.
   */
  private static byte[] controlProbe(String tag, String method, MethodTypeDesc mt, int shape) {
    ClassDesc cd = ClassDesc.of("guestprobe.Probe" + tag);
    return ClassFile.of().build(cd, clb -> {
      clb.withMethodBody("run", MT_VOID_RUN,
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
            if (shape == 0) {
              cb.iconst_1();
            }
            cb.invokestatic(CD_TRACE_SINK, method, mt);
            if (shape == 1) {
              cb.pop();
            } else if (shape == 2) {
              cb.pop2();
            }
            cb.return_();
          });
    });
  }

  /** Builds {@code guestprobe.ProbeTrio} calling all three facades in order. */
  private static byte[] trioProbe() {
    ClassDesc cd = ClassDesc.of("guestprobe.ProbeTrio");
    return ClassFile.of().build(cd, clb -> {
      clb.withMethodBody("run", MT_TRIO_RUN,
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
            cb.aload(0);
            cb.aload(1);
            cb.checkcast(CD_ADDR);
            cb.invokestatic(CD_TRACE_SINK, "traceEvent", MT_EVENT);
            cb.aload(0);
            cb.aload(1);
            cb.checkcast(CD_ADDR);
            cb.lload(2);
            cb.invokestatic(CD_TRACE_SINK, "traceBinaryEvent", MT_BINARY);
            cb.aload(0);
            cb.aload(1);
            cb.checkcast(CD_ADDR);
            cb.invokestatic(CD_TRACE_SINK, "traceMarker", MT_EVENT);
            cb.return_();
          });
    });
  }

  private record ControlProbe(String tag, String method, MethodTypeDesc mt, int shape) {}

  private static void guestRefusal() {
    List<ControlProbe> controls = List.of(
        new ControlProbe("SetEnabled", "setEnabled", MT_SET_ENABLED, 0),
        new ControlProbe("IsEnabled", "isEnabled", MT_GET_BOOLEAN, 1),
        new ControlProbe("Drain", "drain", MT_DRAIN, 1),
        new ControlProbe("Dropped", "dropped", MT_GET_LONG, 2),
        new ControlProbe("DrainDropped", "drainDropped", MT_GET_LONG, 2),
        new ControlProbe("Rejected", "rejectedOversize", MT_GET_LONG, 2),
        new ControlProbe("DrainRejected", "drainRejectedOversize", MT_GET_LONG, 2));
    GuestLoader loader = new GuestLoader();
    boolean allVerify = true;
    String verifyDetail = "";
    for (ControlProbe p : controls) {
      byte[] bytes = controlProbe(p.tag, p.method, p.mt, p.shape);
      if (!ClassFile.of().verify(bytes).isEmpty()) {
        allVerify = false;
        verifyDetail = p.tag;
      }
      boolean refused = false;
      String detail = "";
      try {
        Class<?> probe = loader.define("guestprobe.Probe" + p.tag, bytes);
        probe.getMethod("run").invoke(null);
      } catch (IllegalAccessError e) {
        refused = true;
      } catch (java.lang.reflect.InvocationTargetException e) {
        // Method.invoke wraps the target's linkage error.
        if (e.getCause() instanceof IllegalAccessError) {
          refused = true;
        } else {
          detail = e + " cause=" + e.getCause();
        }
      } catch (Throwable t) {
        detail = t.toString();
      }
      check("guest control refused: " + p.method, refused, detail);
    }
    check("guest control probes verify", allVerify, verifyDetail);
    // The trio facades link from the same guest package: disabled plus
    // nulls stays quiet through the planted probe.
    TraceSink.resetForTest();
    byte[] trio = trioProbe();
    check("guest trio probe verifies", ClassFile.of().verify(trio).isEmpty(), "verify failed");
    boolean linked = false;
    String detail = "";
    try {
      Class<?> probe = loader.define("guestprobe.ProbeTrio", trio);
      probe.getMethod("run", Fiber.class, Object.class, long.class)
          .invoke(null, null, null, 0L);
      linked = TraceSink.drain().isEmpty() && TraceSink.dropped() == 0
          && TraceSink.rejectedOversize() == 0;
      if (!linked) {
        detail = "sink moved";
      }
    } catch (Throwable t) {
      detail = t.toString();
    }
    check("guest trio links quiet", linked, detail);
    TraceSink.resetForTest();
  }

  // (B) Large STATIC payloads: bounded reads, no whole-suffix copy. ----------

  private static void largeStaticBounded() {
    TraceSink.resetForTest();
    TraceSink.setEnabled(true);
    Fiber f = fiber(0);
    byte[] huge = new byte[1 << 20];
    Arrays.fill(huge, (byte) 'A');
    Addr noNul = Addr.staticBytes(huge);
    TraceSink.traceEvent(f, noNul);
    check("large static no-NUL drops", TraceSink.drain().isEmpty(), "an event leaked");
    check("large static no-NUL rejects x1", TraceSink.rejectedOversize() == 1,
        "rejects=" + TraceSink.rejectedOversize());
    check("large static no-NUL reads the window only",
        TraceSink.staticBytesReadForTest == TraceSink.STRING_SCAN_BYTES,
        "reads=" + TraceSink.staticBytesReadForTest);
    // A late NUL past the window changes nothing: the scan never gets there.
    byte[] late = huge.clone();
    late[900_000] = 0;
    TraceSink.traceMarker(f, Addr.staticBytes(late));
    check("large static late-NUL drops", TraceSink.drain().isEmpty(), "an event leaked");
    check("large static late-NUL rejects x2", TraceSink.rejectedOversize() == 2,
        "rejects=" + TraceSink.rejectedOversize());
    check("large static late-NUL reads the window only",
        TraceSink.staticBytesReadForTest == 2L * TraceSink.STRING_SCAN_BYTES,
        "reads=" + TraceSink.staticBytesReadForTest);
    // An early NUL stops the scan at the terminator.
    byte[] early = huge.clone();
    early[100] = 0;
    TraceSink.traceEvent(f, Addr.staticBytes(early));
    List<TraceSink.Event> got = TraceSink.drain();
    check("large static early-NUL emits 100",
        got.size() == 1 && got.get(0).bytes().length == 100
            && got.get(0).bytes()[0] == 'A',
        got.toString());
    check("large static early-NUL reads 101",
        TraceSink.staticBytesReadForTest == 2L * TraceSink.STRING_SCAN_BYTES + 101,
        "reads=" + TraceSink.staticBytesReadForTest);
    // Binary reads at most the requested length, never the suffix.
    long before = TraceSink.staticBytesReadForTest;
    TraceSink.traceBinaryEvent(f, noNul, TraceSink.MAX_PAYLOAD_BYTES);
    List<TraceSink.Event> bin = TraceSink.drain();
    check("large static binary posts cap",
        bin.size() == 1 && bin.get(0).bytes().length == TraceSink.MAX_PAYLOAD_BYTES,
        "size=" + (bin.isEmpty() ? 0 : bin.get(0).bytes().length));
    check("large static binary reads len only",
        TraceSink.staticBytesReadForTest - before == TraceSink.MAX_PAYLOAD_BYTES,
        "reads=" + (TraceSink.staticBytesReadForTest - before));
    before = TraceSink.staticBytesReadForTest;
    TraceSink.traceBinaryEvent(f, noNul, 0);
    List<TraceSink.Event> empty = TraceSink.drain();
    check("large static binary zero reads nothing",
        empty.size() == 1 && empty.get(0).bytes().length == 0
            && TraceSink.staticBytesReadForTest == before,
        "reads=" + (TraceSink.staticBytesReadForTest - before));
    before = TraceSink.staticBytesReadForTest;
    TraceSink.traceBinaryEvent(f, noNul, 70000);
    check("large static binary oversize reads nothing",
        TraceSink.drain().isEmpty() && TraceSink.staticBytesReadForTest == before,
        "reads=" + (TraceSink.staticBytesReadForTest - before));
    noWholeSuffixRef();
    TraceSink.resetForTest();
  }

  /**
   * The sink class never references the whole-suffix copy: its bytes
   * name no {@code staticPayload}, while the bounded static reader is
   * referenced. Together with the exact read counts above, this proves
   * the cap cannot be defeated by a large STATIC payload.
   */
  private static void noWholeSuffixRef() {
    byte[] bytes;
    try (InputStream in = TraceSink.class.getClassLoader()
        .getResourceAsStream("ghcjvm/rts/TraceSink.class")) {
      if (in == null) {
        check("sink class bytes readable", false, "resource missing");
        return;
      }
      bytes = in.readAllBytes();
    } catch (IOException e) {
      check("sink class bytes readable", false, e.toString());
      return;
    }
    String ascii = new String(bytes, StandardCharsets.ISO_8859_1);
    check("sink never references staticPayload", !ascii.contains("staticPayload"),
        "whole-suffix copy reachable");
    check("sink reads static via readCharOff", ascii.contains("readCharOff"),
        "bounded reader missing");
  }

  // (7) Bounded two-thread smoke. ------------------------------------------------

  private static void twoThreads() throws AssertionError {
    TraceSink.resetForTest();
    TraceSink.setEnabled(true);
    Addr one = Addr.staticBytes(new byte[] {'t'});
    List<Throwable> errors = new ArrayList<>();
    Thread t1 = new Thread(() -> {
      try {
        Fiber f = fiber(11);
        for (int i = 0; i < 200; i++) {
          TraceSink.traceEvent(f, one);
        }
      } catch (Throwable t) {
        synchronized (errors) {
          errors.add(t);
        }
      }
    });
    try (NativeSegment seg = filled(16, (byte) 'n')) {
      Addr base = seg.addr(0);
      Thread t2 = new Thread(() -> {
        try {
          Fiber f = fiber(12);
          for (int i = 0; i < 200; i++) {
            TraceSink.traceBinaryEvent(f, base, 16);
          }
        } catch (Throwable t) {
          synchronized (errors) {
            errors.add(t);
          }
        }
      });
      t1.start();
      t2.start();
      try {
        t1.join(60_000);
        t2.join(60_000);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        check("threads join", false, "interrupted");
        return;
      }
      check("threads joined", !t1.isAlive() && !t2.isAlive(), "a thread stalled");
      if (t1.isAlive() || t2.isAlive()) {
        t1.interrupt();
        t2.interrupt();
        return;
      }
    }
    synchronized (errors) {
      check("threads quiet", errors.isEmpty(), errors.toString());
    }
    List<TraceSink.Event> got = TraceSink.drain();
    long drops = TraceSink.drainDropped();
    check("threads no loss beyond drops", got.size() + drops == 400,
        "events=" + got.size() + " drops=" + drops);
    check("threads zero drops (400 < 4096)", drops == 0, "drops=" + drops);
    Set<Long> seqs = new HashSet<>();
    for (TraceSink.Event e : got) {
      seqs.add(e.seq());
    }
    check("threads distinct seqs", seqs.size() == got.size(),
        "distinct=" + seqs.size() + " events=" + got.size());
    TraceSink.resetForTest();
  }

  // (M1) Overflow honesty: seq refuses at MAX, drop/reject saturate. --------
  //
  // Seeded (Random 0x4D31, "M1" in ASCII hex), deterministic, no timing: the
  // seed picks the payload bytes and capId for every overflow emit, so the
  // guard proof is payload-independent; boundaries (MAX-1, MAX) are
  // explicit. Private counters are set via reflection (test-only;
  // single-threaded legs, so program order suffices, no lock needed).
  private static final long M1_SEED = 0x4D31L;

  private static long m1Get(String field) {
    try {
      Field f = TraceSink.class.getDeclaredField(field);
      f.setAccessible(true);
      return f.getLong(null);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("sink counter missing: " + field, e);
    }
  }

  private static void m1Set(String field, long value) {
    try {
      Field f = TraceSink.class.getDeclaredField(field);
      f.setAccessible(true);
      f.setLong(null, value);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("sink counter missing: " + field, e);
    }
  }

  private static void m1OverflowGuard() {
    Random rnd = new Random(M1_SEED);
    byte[] seedBytes = new byte[16];
    rnd.nextBytes(seedBytes);
    int seedCap = rnd.nextInt(1000);
    Fiber f = fiber(seedCap);
    Addr lit = Addr.staticBytes(seedBytes);

    // Seq: MAX-1 admits once, MAX refuses loud, never wraps/duplicates.
    TraceSink.resetForTest();
    TraceSink.setEnabled(true);
    m1Set("nextSeq", Long.MAX_VALUE - 1);
    TraceSink.traceBinaryEvent(f, lit, 16);
    List<TraceSink.Event> one = TraceSink.drain();
    check("M1 seq MAX-1 admits",
        one.size() == 1 && one.get(0).seq() == Long.MAX_VALUE - 1,
        one.toString());
    if (one.size() == 1) {
      check("M1 seeded bytes/cap",
          Arrays.equals(one.get(0).bytes(), seedBytes) && one.get(0).cap() == seedCap,
          one.toString());
    }
    check("M1 seq now MAX", m1Get("nextSeq") == Long.MAX_VALUE,
        "nextSeq=" + m1Get("nextSeq"));
    boolean refused = false;
    String msg = "";
    try {
      TraceSink.traceBinaryEvent(f, lit, 16);
    } catch (IllegalStateException e) {
      refused = true;
      msg = String.valueOf(e.getMessage());
    }
    check("M1 seq MAX refuses", refused && msg.contains("exhausted"), msg);
    check("M1 refused posts nothing", TraceSink.drain().isEmpty(), "an event leaked");
    check("M1 refused counts nothing",
        TraceSink.dropped() == 0 && TraceSink.rejectedOversize() == 0,
        "dropped=" + TraceSink.dropped() + " rejects=" + TraceSink.rejectedOversize());
    check("M1 seq stays MAX (no wrap)", m1Get("nextSeq") == Long.MAX_VALUE,
        "nextSeq=" + m1Get("nextSeq"));
    check("M1 seq never negative", m1Get("nextSeq") >= 0,
        "nextSeq=" + m1Get("nextSeq"));
    boolean refusedAgain = false;
    try {
      TraceSink.traceBinaryEvent(f, lit, 16);
    } catch (IllegalStateException e) {
      refusedAgain = String.valueOf(e.getMessage()).contains("exhausted");
    }
    check("M1 seq refuses again (sticky)", refusedAgain, "second admit slipped");

    // Drops and rejects consume no seq: they still work when exhausted.
    TraceSink.resetForTest();
    TraceSink.setEnabled(true);
    for (int i = 0; i < TraceSink.RING_CAP_EVENTS; i++) {
      TraceSink.traceBinaryEvent(f, lit, 16);
    }
    m1Set("nextSeq", Long.MAX_VALUE);
    boolean dropThrew = false;
    try {
      TraceSink.traceBinaryEvent(f, lit, 16);
    } catch (Throwable t) {
      dropThrew = true;
    }
    check("M1 full drop needs no seq", !dropThrew && TraceSink.dropped() == 1,
        "threw=" + dropThrew + " dropped=" + TraceSink.dropped());
    check("M1 full drop keeps ring",
        TraceSink.drain().size() == TraceSink.RING_CAP_EVENTS, "ring short");
    TraceSink.resetForTest();
    TraceSink.setEnabled(true);
    m1Set("nextSeq", Long.MAX_VALUE);
    TraceSink.traceBinaryEvent(f, lit, 70000);
    check("M1 reject needs no seq",
        TraceSink.rejectedOversize() == 1 && TraceSink.drain().isEmpty(),
        "rejects=" + TraceSink.rejectedOversize());

    // Dropped saturates at MAX.
    TraceSink.resetForTest();
    TraceSink.setEnabled(true);
    for (int i = 0; i < TraceSink.RING_CAP_EVENTS; i++) {
      TraceSink.traceBinaryEvent(f, lit, 16);
    }
    m1Set("dropped", Long.MAX_VALUE - 1);
    TraceSink.traceBinaryEvent(f, lit, 16);
    check("M1 drops MAX-1 -> MAX", TraceSink.dropped() == Long.MAX_VALUE,
        "dropped=" + TraceSink.dropped());
    TraceSink.traceBinaryEvent(f, lit, 16);
    check("M1 drops saturate at MAX", TraceSink.dropped() == Long.MAX_VALUE,
        "dropped=" + TraceSink.dropped());
    check("M1 drops never negative", TraceSink.dropped() >= 0,
        "dropped=" + TraceSink.dropped());
    check("M1 saturated drops keep ring",
        TraceSink.drain().size() == TraceSink.RING_CAP_EVENTS, "ring short");
    check("M1 saturated drops drain MAX",
        TraceSink.drainDropped() == Long.MAX_VALUE, "take mismatch");
    check("M1 drops reset after drain", TraceSink.drainDropped() == 0, "not reset");

    // Rejects saturate at MAX.
    TraceSink.resetForTest();
    TraceSink.setEnabled(true);
    m1Set("rejectedOversize", Long.MAX_VALUE - 1);
    TraceSink.traceBinaryEvent(f, lit, 70000);
    check("M1 rejects MAX-1 -> MAX",
        TraceSink.rejectedOversize() == Long.MAX_VALUE,
        "rejects=" + TraceSink.rejectedOversize());
    TraceSink.traceBinaryEvent(f, lit, -1);
    check("M1 rejects saturate at MAX",
        TraceSink.rejectedOversize() == Long.MAX_VALUE,
        "rejects=" + TraceSink.rejectedOversize());
    check("M1 rejects never negative", TraceSink.rejectedOversize() >= 0,
        "rejects=" + TraceSink.rejectedOversize());
    check("M1 saturated rejects post nothing", TraceSink.drain().isEmpty(),
        "an event leaked");
    check("M1 saturated rejects drain MAX",
        TraceSink.drainRejectedOversize() == Long.MAX_VALUE, "take mismatch");
    check("M1 rejects reset after drain",
        TraceSink.drainRejectedOversize() == 0, "not reset");
    TraceSink.resetForTest();
  }
}
