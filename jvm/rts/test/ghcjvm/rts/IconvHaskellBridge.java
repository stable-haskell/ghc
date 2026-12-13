// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.TimeUnit;

/** Test-only owner for running the compiled IconvEntry worker on Scheduler. */
public final class IconvHaskellBridge {
  private IconvHaskellBridge() {}

  private record Result(long status, long inLeft, long outLeft, long inAdvanced,
      long outAdvanced) {}

  private static final class Capture extends Code {
    private final Info frame = Info.block(this, 0, Abi.RETURN_POINT,
        "iconv-haskell-capture", 5, 0, 5, 0);
    private Result result;
    private int calls;

    @Override public int run(int label, Fiber fiber) {
      if (calls++ != 0) throw new AssertionError("iconv continuation ran more than once");
      result = new Result(fiber.w[0], fiber.w[1], fiber.w[2], fiber.w[3], fiber.w[4]);
      fiber.popR(); // this capture Info
      for (int i = 0; i < 5; i++) fiber.popW();
      return Abi.RETURN;
    }

    @Override public Info info(int label) { return frame; }
  }

  private static final class Case {
    final String name;
    final byte[] input;
    final int outputCapacity;
    Case(String name, byte[] input, int outputCapacity) {
      this.name = name;
      this.input = input;
      this.outputCapacity = outputCapacity;
    }
  }

  private static final Case[] CASES = {
    new Case("complete", new byte[] {0x41, (byte) 0xc3, (byte) 0xa9}, 8),
    new Case("partial", new byte[] {0x41, (byte) 0xc3, (byte) 0xa9}, 2),
    new Case("invalid", new byte[] {(byte) 0xff}, 8),
  };

  /** Run each conversion as a real compiled worker, returning its five raw results and output bytes. */
  public static List<String> run(Info entry) throws Exception {
    if (entry == null) throw new IllegalArgumentException("missing linked IconvEntry worker");
    IconvOps.selectNativeProfile(); // trusted test code; never reachable from guest code
    ArrayList<String> rows = new ArrayList<>(18);
    for (Case test : CASES) rows.addAll(runCase(entry, test));
    return List.copyOf(rows);
  }

  private static List<String> runCase(Info entry, Case test) throws Exception {
    try (NativeSegment toName = cstring("UTF-16LE");
         NativeSegment fromName = cstring("UTF-8");
         NativeSegment inPtrCell = new NativeSegment(8);
         NativeSegment inLeftCell = new NativeSegment(8);
         NativeSegment outPtrCell = new NativeSegment(8);
         NativeSegment outLeftCell = new NativeSegment(8);
         NativeSegment input = new NativeSegment(test.input.length);
         NativeSegment output = new NativeSegment(test.outputCapacity)) {
      for (int i = 0; i < test.input.length; i++) input.setByte(i, test.input[i]);
      output.fill(0, test.outputCapacity, (byte) 0xa5);

      long descriptor = IconvOps.open(Addr.nativeAddr(toName, 0), Addr.nativeAddr(fromName, 0));
      if (descriptor <= 0L) {
        throw new AssertionError(test.name + " iconv_open failed: errno=" + DeviceErrno.get()
            + ", library=" + IconvOps.boundLibrary());
      }
      try {
        Result result = invoke(entry, descriptor, test.input.length, test.outputCapacity,
            Addr.nativeAddr(inPtrCell, 0), Addr.nativeAddr(inLeftCell, 0),
            Addr.nativeAddr(outPtrCell, 0), Addr.nativeAddr(outLeftCell, 0),
            Addr.nativeAddr(input, 0), Addr.nativeAddr(output, 0));
        if (result.inAdvanced < 0 || result.inAdvanced > test.input.length
            || result.outAdvanced < 0 || result.outAdvanced > test.outputCapacity) {
          throw new AssertionError(test.name + " returned an out-of-span advance: " + result);
        }
        String hex = hex(output, (int) result.outAdvanced);
        return List.of(
            test.name + ".status=" + Long.toUnsignedString(result.status),
            test.name + ".in-left=" + Long.toUnsignedString(result.inLeft),
            test.name + ".out-left=" + Long.toUnsignedString(result.outLeft),
            test.name + ".in-advanced=" + result.inAdvanced,
            test.name + ".out-advanced=" + result.outAdvanced,
            test.name + ".out-hex=" + hex);
      } finally {
        int close = IconvOps.close(descriptor);
        if (close != 0) throw new AssertionError(test.name + " iconv_close returned " + close);
      }
    }
  }

  private static Result invoke(Info entry, long descriptor, int inputLength, int outputCapacity,
      Addr inPtrCell, Addr inLeftCell, Addr outPtrCell, Addr outLeftCell, Addr input, Addr output)
      throws Exception {
    Scheduler scheduler = new Scheduler(1);
    boolean bound = false;
    try {
      Fiber fiber = scheduler.newRoot(0, 100_000, 1024, true, entry, false);
      // Physical banks follow the compiled O1 worker: W=(handle,inputLen,outCapacity),
      // R=(four pointer/count cells,input,output). The logical void argument has no slot.
      fiber.writeHandoffWord(0, descriptor);
      fiber.writeHandoffWord(1, inputLength);
      fiber.writeHandoffWord(2, outputCapacity);
      fiber.writeHandoffRef(0, inPtrCell);
      fiber.writeHandoffRef(1, inLeftCell);
      fiber.writeHandoffRef(2, outPtrCell);
      fiber.writeHandoffRef(3, outLeftCell);
      fiber.writeHandoffRef(4, input);
      fiber.writeHandoffRef(5, output);

      Capture capture = new Capture();
      if (!fiber.reserve(5, 1)) throw new AssertionError("capture frame reserve failed");
      for (int i = 0; i < 5; i++) fiber.pushW(0L);
      fiber.pushInfo(capture.frame);

      long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(10);
      int steps = 0;
      while (fiber.state != FiberState.DONE && System.nanoTime() < deadline && steps < 100_000) {
        boolean dispatched = scheduler.stepCapability(0);
        bound = true;
        if (dispatched) steps++;
        else Thread.sleep(1);
      }
      if (fiber.state != FiberState.DONE) {
        throw new AssertionError("compiled IconvEntry did not finish within scheduler bound");
      }
      if (fiber.faultMessage() != null) {
        throw new AssertionError("compiled IconvEntry fault: " + fiber.faultMessage());
      }
      if (capture.calls != 1 || capture.result == null) {
        throw new AssertionError("compiled IconvEntry return continuation missing");
      }
      return capture.result;
    } finally {
      if (bound) scheduler.unbindCarrier(0);
      scheduler.shutdown();
    }
  }

  private static NativeSegment cstring(String text) {
    byte[] bytes = (text + "\0").getBytes(java.nio.charset.StandardCharsets.UTF_8);
    NativeSegment segment = new NativeSegment(bytes.length);
    for (int i = 0; i < bytes.length; i++) segment.setByte(i, bytes[i]);
    return segment;
  }

  private static String hex(NativeSegment segment, int size) {
    StringBuilder out = new StringBuilder(size * 2);
    for (int i = 0; i < size; i++) out.append(String.format("%02x", segment.getByte(i) & 0xff));
    return out.toString();
  }
}
