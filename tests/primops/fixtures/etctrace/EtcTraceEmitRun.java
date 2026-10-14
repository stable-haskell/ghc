// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

// Family-mode emit/run probe for the Etc trace trio: the actual
// EtcTraceFamily emitters lower stub blocks that call the actual
// TraceSink entries, with no Spec registration and no Loader. Live
// Spec/dispatch, full Admission and checked Loader qualification are
// separate (the --registered leg of EtcTraceCheck, coordinator-wired).
import ghcjvm.rts.Addr;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.NativeSegment;
import ghcjvm.rts.TraceSink;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.List;

public final class EtcTraceEmitRun {
  private EtcTraceEmitRun() {}

  private static final EtcTraceFamily FAMILY = new EtcTraceFamily();
  private static int cases;

  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    cases++;
    System.out.println("ok " + name);
  }

  private static Fiber fiber(int cap) {
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.capId = cap;
    return f;
  }

  /**
   * Host-side bridge to the package-private sink controls. The Loader
   * allowlist is class-only, so the controls cannot stay public (guest
   * bytecode would reach them); this probe runs on the host classpath
   * and opens them reflectively instead. Same-package checks call them
   * directly; only the three primop facades stay public for guests.
   */
  private static final Method SINK_SET_ENABLED = sinkMethod("setEnabled", boolean.class);
  private static final Method SINK_DRAIN = sinkMethod("drain");
  private static final Method SINK_DROPPED = sinkMethod("dropped");
  private static final Method SINK_DRAIN_DROPPED = sinkMethod("drainDropped");
  private static final Method SINK_REJECTED = sinkMethod("rejectedOversize");
  private static final Method SINK_DRAIN_REJECTED = sinkMethod("drainRejectedOversize");

  private static Method sinkMethod(String name, Class<?>... params) {
    try {
      Method m = TraceSink.class.getDeclaredMethod(name, params);
      m.setAccessible(true);
      return m;
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("sink control missing: " + name, e);
    }
  }

  private static void sinkSetEnabled(boolean on) {
    try {
      SINK_SET_ENABLED.invoke(null, on);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError(e);
    }
  }

  @SuppressWarnings("unchecked")
  private static List<TraceSink.Event> sinkDrain() {
    try {
      return (List<TraceSink.Event>) SINK_DRAIN.invoke(null);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError(e);
    }
  }

  private static long sinkDropped() {
    try {
      return (long) SINK_DROPPED.invoke(null);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError(e);
    }
  }

  private static long sinkDrainDropped() {
    try {
      return (long) SINK_DRAIN_DROPPED.invoke(null);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError(e);
    }
  }

  private static long sinkRejected() {
    try {
      return (long) SINK_REJECTED.invoke(null);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError(e);
    }
  }

  private static long sinkDrainRejected() {
    try {
      return (long) SINK_DRAIN_REJECTED.invoke(null);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError(e);
    }
  }

  private static void sinkQuiet() {
    sinkSetEnabled(false);
    sinkDrain();
    sinkDrainDropped();
    sinkDrainRejected();
  }

  /**
   * Instance-method stub: the fiber at slot 1, the block-method layout.
   * The reference lane is {@code Object}, exactly as in generated
   * blocks, so the stubs also prove the emitter's {@code checkcast}
   * narrowing verifies.
   */
  private static byte[] stub(String tag, Primops.Emitter emitter, boolean binary) {
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.EtcTraceEmitStub" + tag);
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void);
    MethodTypeDesc mt = binary
        ? MethodTypeDesc.of(ConstantDescs.CD_void, CD_FIBER, ConstantDescs.CD_Object,
            ConstantDescs.CD_long)
        : MethodTypeDesc.of(ConstantDescs.CD_void, CD_FIBER, ConstantDescs.CD_Object);
    int[] args = binary ? new int[] {2, 3} : new int[] {2};
    return ClassFile.of().build(cd, clb -> {
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(ConstantDescs.CD_Object, "<init>", init);
        cb.return_();
      });
      clb.withMethodBody("op", mt, ClassFile.ACC_PUBLIC, cb -> {
        emitter.emit(cb, args, new int[] {});
        cb.return_();
      });
    });
  }

  private static MethodHandle bind(byte[] bytes, boolean binary) throws Throwable {
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    Object recv = lookup.lookupClass().getConstructor().newInstance();
    MethodType mt = binary
        ? MethodType.methodType(void.class, Fiber.class, Object.class, long.class)
        : MethodType.methodType(void.class, Fiber.class, Object.class);
    return lookup.findVirtual(lookup.lookupClass(), "op", mt).bindTo(recv);
  }

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      throw new AssertionError("no arguments");
    }
    byte[] eventBytes = stub("Event", FAMILY.emitters().get("traceEvent#"), false);
    byte[] binaryBytes = stub("Binary", FAMILY.emitters().get("traceBinaryEvent#"), true);
    byte[] markerBytes = stub("Marker", FAMILY.emitters().get("traceMarker#"), false);
    check("stub-event-verifies", ClassFile.of().verify(eventBytes).isEmpty());
    check("stub-binary-verifies", ClassFile.of().verify(binaryBytes).isEmpty());
    check("stub-marker-verifies", ClassFile.of().verify(markerBytes).isEmpty());
    MethodHandle event = bind(eventBytes, false);
    MethodHandle binary = bind(binaryBytes, true);
    MethodHandle marker = bind(markerBytes, false);

    // Disabled gate: invalid addresses stay quiet on all three stubs.
    sinkQuiet();
    NativeSegment closedSeg = new NativeSegment(8);
    Addr closedAddr = closedSeg.addr(0);
    closedSeg.close();
    List<Addr> bads = Arrays.asList(null, Addr.pure(9), Addr.nullAddr(), closedAddr);
    for (Addr bad : bads) {
      event.invoke(fiber(0), bad);
      binary.invoke(fiber(0), bad, 3L);
      marker.invoke(fiber(0), bad);
    }
    check("disabled-gate-quiet",
        sinkDrain().isEmpty() && sinkDropped() == 0);

    // Enabled trio: drained bytes equal the expected literals.
    sinkQuiet();
    sinkSetEnabled(true);
    byte[] wantEvent = "etctrace-event".getBytes(StandardCharsets.UTF_8);
    byte[] wantBinary = {0x45, 0x54, 0x43, 0x00, 0x42, 0x49, 0x4e};
    byte[] wantMarker = "etctrace-marker".getBytes(StandardCharsets.UTF_8);
    event.invoke(fiber(4), Addr.staticBytes(wantEvent));
    try (NativeSegment seg = new NativeSegment(wantBinary.length)) {
      Addr base = seg.addr(0);
      for (int i = 0; i < wantBinary.length; i++) {
        base.writeInt8Off(i, wantBinary[i]);
      }
      binary.invoke(fiber(4), base, (long) wantBinary.length);
    }
    marker.invoke(fiber(4), Addr.staticBytes(wantMarker));
    List<TraceSink.Event> got = sinkDrain();
    check("trio-bytes-equal-literals",
        got.size() == 3
            && Arrays.equals(got.get(0).bytes(), wantEvent)
            && Arrays.equals(got.get(1).bytes(), wantBinary)
            && Arrays.equals(got.get(2).bytes(), wantMarker));
    check("trio-kinds",
        got.get(0).kind() == TraceSink.Kind.EVENT
            && got.get(1).kind() == TraceSink.Kind.BINARY
            && got.get(2).kind() == TraceSink.Kind.MARKER);
    check("trio-caps",
        got.get(0).cap() == 4 && got.get(1).cap() == 4 && got.get(2).cap() == 4);
    check("trio-seqs-consecutive",
        got.get(0).seq() + 1 == got.get(1).seq()
            && got.get(1).seq() + 1 == got.get(2).seq());

    // Copy-on-emit: guest mutation after the emit never reaches the drain.
    try (NativeSegment seg = new NativeSegment(8)) {
      Addr base = seg.addr(0);
      byte[] live = {'l', 'i', 'v', 'e', 0, 0, 0, 0};
      for (int i = 0; i < live.length; i++) {
        base.writeInt8Off(i, live[i]);
      }
      event.invoke(fiber(4), base);
      for (int i = 0; i < 8; i++) {
        base.writeInt8Off(i, (byte) 'Q');
      }
      List<TraceSink.Event> copies = sinkDrain();
      check("copy-on-emit",
          copies.size() == 1
              && Arrays.equals(copies.get(0).bytes(), new byte[] {'l', 'i', 'v', 'e'}));
    }

    // Oversize drops: string (static + native), binary, and negative
    // lengths post no event and bump the rejection counter.
    byte[] big = new byte[70000];
    Arrays.fill(big, (byte) 't');
    event.invoke(fiber(4), Addr.staticBytes(big));
    try (NativeSegment seg = new NativeSegment(70000)) {
      Addr base = seg.addr(0);
      for (int i = 0; i < 70000; i++) {
        base.writeInt8Off(i, (byte) 't');
      }
      marker.invoke(fiber(4), base);
      binary.invoke(fiber(4), base, 70000L);
    }
    binary.invoke(fiber(4), Addr.staticBytes(new byte[] {'x'}), -1L);
    check("oversize-rejects",
        sinkDrain().isEmpty() && sinkRejected() == 4);

    // Enabled faults surface through the compiled stubs.
    boolean faults = true;
    for (Addr bad : bads) {
      for (int i = 0; i < 3; i++) {
        try {
          if (i == 0) {
            event.invoke(fiber(4), bad);
          } else if (i == 1) {
            binary.invoke(fiber(4), bad, 3L);
          } else {
            marker.invoke(fiber(4), bad);
          }
          faults = false;
        } catch (Throwable expected) {
          // Expected.
        }
      }
    }
    check("enabled-faults", faults);
    sinkQuiet();
    System.out.println("etctrace-emitrun-cases " + cases);
  }
}
