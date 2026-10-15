// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

/**
 * FFI-A iconv direct checks (Goal 0024): {@link IconvOps} open/convert/
 * close against real {@code iconv_open/iconv/iconv_close}, with the
 * Haskell {@code with}-cell layout (pointer cells holding absolute
 * machine addresses, count cells holding {@code size_t}) and exact
 * conversion vectors plus E2BIG/EILSEQ/EINVAL pins.
 *
 * <p>ICONV-OWN-001: every conversion setup F-A2-registers its pointer
 * cells through {@link IconvOps#registerCells}; the refusal rows prove
 * that raw unregistered or stale words never reach libc (no call, errno
 * untouched, bytes and cells preserved), the registerCells rows prove a
 * lifted-intersecting cell refuses before either store, the NULL-output
 * row proves a zero output word with positive capacity never reaches
 * libc while the both-NULL row proves the defined zero-capacity reset
 * rides through, the
 * partial-progress rows prove the epilogue publishes and reinstalls on
 * short conversions, and the context rows smoke-test close/convert
 * session serialization.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -cp <classes> ghcjvm.rts.IconvCheck}. Exits nonzero on any failure.
 */
public final class IconvCheck {
  private IconvCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void expectRefused(String name, Runnable r) {
    try {
      r.run();
      check(name, false, "expected REFUSED, returned normally");
    } catch (IllegalStateException e) {
      check(name, e.getMessage() != null && e.getMessage().startsWith("REFUSED"),
          "wrong refusal: " + e.getMessage());
    } catch (Throwable t) {
      check(name, false, "wrong throwable: " + t);
    }
  }

  /**
   * Runs {@code r} for a refusal row that also asserts errno/bytes/cell
   * preservation: the REFUSED message, or a {@code "WRONG ..."}
   * diagnostic when the shape is off (null when it returned normally).
   */
  private static String refusedMessage(Runnable r) {
    try {
      r.run();
    } catch (IllegalStateException e) {
      String msg = e.getMessage();
      return msg != null && msg.startsWith("REFUSED") ? msg : "WRONG REFUSAL: " + msg;
    } catch (Throwable t) {
      return "WRONG THROWABLE: " + t;
    }
    return null;
  }

  /**
   * Strict refusal oracle: a valid refusal starts with {@code REFUSED}
   * AND carries the expected discriminant. A {@code "WRONG ..."}
   * diagnostic (or null) never passes, even when it happens to contain
   * the discriminant substring.
   */
  private static boolean isRefused(String msg, String discriminant) {
    return msg != null && msg.startsWith("REFUSED") && msg.contains(discriminant);
  }

  private static StableTable.StablePtr mkCarrier(Object payload) {
    return StableTable.RUNTIME.mkPtr(payload);
  }

  private static void freeCarrier(StableTable.StablePtr carrier) {
    StableTable.RUNTIME.free(carrier.id);
  }

  /** A NATIVE NUL-terminated codeset string, owned by the caller. */
  private static NativeSegment cstring(String s) {
    byte[] raw = s.getBytes(StandardCharsets.US_ASCII);
    NativeSegment seg = new NativeSegment(raw.length + 1);
    for (int i = 0; i < raw.length; i++) {
      seg.setByte(i, raw[i]);
    }
    seg.setByte(raw.length, (byte) 0);
    return seg;
  }

  private static byte[] readBytes(NativeSegment seg, long at, int len) {
    byte[] out = new byte[len];
    for (int i = 0; i < len; i++) {
      out[i] = seg.getByte(at + i);
    }
    return out;
  }

  /**
   * One conversion setup mirroring Haskell {@code with}: buffer segments
   * plus four 8-byte cells (pointer cells hold absolute machine
   * addresses, count cells hold {@code size_t}). All segments are owned
   * by the setup and closed by {@link #close}. The pointer words are
   * written and F-A2-published by the trusted registration: raw words
   * alone no longer admit a call (ICONV-OWN-001).
   */
  private static final class Conv implements AutoCloseable {
    final NativeSegment inBuf;
    final NativeSegment outBuf;
    final NativeSegment inPtrCell = new NativeSegment(8);
    final NativeSegment inLeftCell = new NativeSegment(8);
    final NativeSegment outPtrCell = new NativeSegment(8);
    final NativeSegment outLeftCell = new NativeSegment(8);

    Conv(byte[] input, int outSize) {
      inBuf = new NativeSegment(Math.max(1, input.length));
      for (int i = 0; i < input.length; i++) {
        inBuf.setByte(i, input[i]);
      }
      outBuf = new NativeSegment(Math.max(1, outSize));
      IconvOps.registerCells(
          Addr.nativeAddr(inPtrCell, 0),
          Addr.nativeAddr(inBuf, 0),
          Addr.nativeAddr(outPtrCell, 0),
          Addr.nativeAddr(outBuf, 0));
      inLeftCell.setLong(0, input.length);
      outLeftCell.setLong(0, outSize);
    }

    Addr inPtr() {
      return Addr.nativeAddr(inPtrCell, 0);
    }

    Addr inLeft() {
      return Addr.nativeAddr(inLeftCell, 0);
    }

    Addr outPtr() {
      return Addr.nativeAddr(outPtrCell, 0);
    }

    Addr outLeft() {
      return Addr.nativeAddr(outLeftCell, 0);
    }

    long inLeftValue() {
      return inLeftCell.getLong(0);
    }

    long outLeftValue() {
      return outLeftCell.getLong(0);
    }

    long inPtrValue() {
      return inPtrCell.getLong(0);
    }

    long outPtrValue() {
      return outPtrCell.getLong(0);
    }

    byte[] outBytes(int len) {
      return readBytes(outBuf, 0, len);
    }

    @Override
    public void close() {
      inBuf.close();
      outBuf.close();
      inPtrCell.close();
      inLeftCell.close();
      outPtrCell.close();
      outLeftCell.close();
    }
  }

  /**
   * Manual conversion setup for the refusal and direction rows:
   * caller-chosen buffers (read-only and lifted-carrying pointees
   * included), caller-chosen counts, optional F-A2 registration. Buffer
   * close ownership is explicit: read-only automatic-scope buffers must
   * NOT be closed (their close refuses).
   */
  private static final class Setup implements AutoCloseable {
    final NativeSegment inBuf;
    final NativeSegment outBuf;
    final boolean closeIn;
    final boolean closeOut;
    final NativeSegment inPtrCell = new NativeSegment(8);
    final NativeSegment inLeftCell = new NativeSegment(8);
    final NativeSegment outPtrCell = new NativeSegment(8);
    final NativeSegment outLeftCell = new NativeSegment(8);

    Setup(
        NativeSegment inBuf,
        long inLeft,
        NativeSegment outBuf,
        long outLeft,
        boolean closeIn,
        boolean closeOut,
        boolean register) {
      this.inBuf = inBuf;
      this.outBuf = outBuf;
      this.closeIn = closeIn;
      this.closeOut = closeOut;
      if (register) {
        IconvOps.registerCells(
            Addr.nativeAddr(inPtrCell, 0),
            Addr.nativeAddr(inBuf, 0),
            Addr.nativeAddr(outPtrCell, 0),
            Addr.nativeAddr(outBuf, 0));
      } else {
        // Raw words only: deliberately NOT F-A2-registered.
        inPtrCell.setLong(0, inBuf.baseAddress());
        outPtrCell.setLong(0, outBuf.baseAddress());
      }
      inLeftCell.setLong(0, inLeft);
      outLeftCell.setLong(0, outLeft);
    }

    /** Both buffers owned and closable; registration caller-chosen. */
    static Setup owned(byte[] input, int outSize, boolean register) {
      NativeSegment inBuf = new NativeSegment(Math.max(1, input.length));
      for (int i = 0; i < input.length; i++) {
        inBuf.setByte(i, input[i]);
      }
      NativeSegment outBuf = new NativeSegment(Math.max(1, outSize));
      return new Setup(inBuf, input.length, outBuf, outSize, true, true, register);
    }

    Addr inPtr() {
      return Addr.nativeAddr(inPtrCell, 0);
    }

    Addr inLeft() {
      return Addr.nativeAddr(inLeftCell, 0);
    }

    Addr outPtr() {
      return Addr.nativeAddr(outPtrCell, 0);
    }

    Addr outLeft() {
      return Addr.nativeAddr(outLeftCell, 0);
    }

    long[] cellWords() {
      return new long[] {
        inPtrCell.getLong(0), inLeftCell.getLong(0), outPtrCell.getLong(0), outLeftCell.getLong(0),
      };
    }

    @Override
    public void close() {
      if (closeIn) {
        inBuf.close();
      }
      if (closeOut) {
        outBuf.close();
      }
      inPtrCell.close();
      inLeftCell.close();
      outPtrCell.close();
      outLeftCell.close();
    }
  }

  private static void profileGate() {
    NativeSegment cs = cstring("UTF-8");
    try {
      expectRefused("profile.open-refuses-unbound",
          () -> IconvOps.open(Addr.nativeAddr(cs, 0), Addr.nativeAddr(cs, 0)));
      expectRefused("profile.convert-refuses-unbound",
          () -> IconvOps.convert(1L, Addr.nullAddr(), Addr.nullAddr(), Addr.nullAddr(),
              Addr.nullAddr()));
      IconvOps.selectNativeProfile();
      IconvOps.selectNativeProfile();
      check("profile.selected", IconvOps.isNativeProfile(), "not selected");
      System.out.println("info iconv=" + IconvOps.boundLibrary());
    } finally {
      cs.close();
    }
  }

  private static void openRows() {
    NativeSegment utf8 = cstring("UTF-8");
    NativeSegment utf16 = cstring("UTF-16LE");
    NativeSegment bogus = cstring("NO-SUCH-CHARSET-///");
    NativeSegment unterminated = new NativeSegment(4);
    unterminated.setByte(0, (byte) 'X');
    unterminated.setByte(1, (byte) 'Y');
    unterminated.setByte(2, (byte) 'Z');
    unterminated.setByte(3, (byte) 'W');
    try {
      long cd = IconvOps.open(Addr.nativeAddr(utf8, 0), Addr.nativeAddr(utf8, 0));
      check("open.identity", cd > 0, "cd=" + cd);
      check("open.close", IconvOps.close(cd) == 0, "close failed");
      long bad = IconvOps.open(Addr.nativeAddr(utf8, 0), Addr.nativeAddr(bogus, 0));
      check("open.bad-charset",
          bad == -1L && DeviceErrno.get() == DeviceErrno.EINVAL,
          "rc=" + bad + " errno=" + DeviceErrno.get());
      // Arg order pin: tocode first. UTF-8 -> UTF-16LE converts "A" to 41 00.
      long cd16 = IconvOps.open(Addr.nativeAddr(utf16, 0), Addr.nativeAddr(utf8, 0));
      check("open.order-tocode-first", cd16 > 0, "cd=" + cd16);
      try (Conv c = new Conv(new byte[] {'A'}, 8)) {
        long rc = IconvOps.convert(cd16, c.inPtr(), c.inLeft(), c.outPtr(), c.outLeft());
        byte[] got = c.outBytes(2);
        check("open.order-vector",
            rc == 0L && got[0] == 0x41 && got[1] == 0x00,
            "rc=" + rc + " bytes=" + Arrays.toString(got));
      }
      check("open.order-close", IconvOps.close(cd16) == 0, "close failed");
      // Reversed names convert the other direction (proves the order is read).
      long cdBack = IconvOps.open(Addr.nativeAddr(utf8, 0), Addr.nativeAddr(utf16, 0));
      check("open.order-reversed", cdBack > 0, "cd=" + cdBack);
      try (Conv c = new Conv(new byte[] {0x41, 0x00}, 8)) {
        long rc = IconvOps.convert(cdBack, c.inPtr(), c.inLeft(), c.outPtr(), c.outLeft());
        byte[] got = c.outBytes(1);
        check("open.order-reversed-vector", rc == 0L && got[0] == 0x41, "rc=" + rc);
      }
      check("open.reversed-close", IconvOps.close(cdBack) == 0, "close failed");
      expectRefused("open.null-tocode", () -> IconvOps.open(null, Addr.nativeAddr(utf8, 0)));
      expectRefused("open.static-from",
          () -> IconvOps.open(Addr.nativeAddr(utf8, 0), Addr.staticBytes(new byte[] {0})));
      expectRefused("open.pure-tocode",
          () -> IconvOps.open(Addr.pure(3L), Addr.nativeAddr(utf8, 0)));
      expectRefused("open.unterminated",
          () -> IconvOps.open(Addr.nativeAddr(unterminated, 0), Addr.nativeAddr(utf8, 0)));
      check("open.refusals-preserve", DeviceErrno.get() == DeviceErrno.EINVAL,
          "errno=" + DeviceErrno.get());
    } finally {
      utf8.close();
      utf16.close();
      bogus.close();
      unterminated.close();
    }
  }

  private static void localeEncodingCrossPin() {
    // The localeEncoding bytes name a charset iconv accepts on this profile.
    byte[] enc = DeviceLocale.encodingBytes();
    NativeSegment seg = new NativeSegment(enc.length);
    try {
      for (int i = 0; i < enc.length; i++) {
        seg.setByte(i, enc[i]);
      }
      long cd = IconvOps.open(Addr.nativeAddr(seg, 0), Addr.nativeAddr(seg, 0));
      check("locale.iconv-accepts", cd > 0, "cd=" + cd);
      if (cd > 0) {
        IconvOps.close(cd);
      }
    } finally {
      seg.close();
    }
  }

  private static void convertIdentity() {
    NativeSegment utf8 = cstring("UTF-8");
    try {
      long cd = IconvOps.open(Addr.nativeAddr(utf8, 0), Addr.nativeAddr(utf8, 0));
      try (Conv c = new Conv("hello".getBytes(StandardCharsets.UTF_8), 16)) {
        long beforePtr = c.inPtrValue();
        long rc = IconvOps.convert(cd, c.inPtr(), c.inLeft(), c.outPtr(), c.outLeft());
        check("convert.identity-rc", rc == 0L, "rc=" + rc);
        check("convert.identity-inleft", c.inLeftValue() == 0L, "inleft=" + c.inLeftValue());
        check("convert.identity-outleft", c.outLeftValue() == 11L,
            "outleft=" + c.outLeftValue());
        byte[] got = c.outBytes(5);
        check("convert.identity-bytes", Arrays.equals(got, "hello".getBytes(StandardCharsets.UTF_8)),
            Arrays.toString(got));
        // Cells advanced in place, like C.
        check("convert.identity-inptr", c.inPtrValue() == beforePtr + 5, "inptr moved wrong");
        check("convert.identity-preserves", DeviceErrno.get() == DeviceErrno.EINVAL,
            "errno=" + DeviceErrno.get());
      }
      IconvOps.close(cd);
    } finally {
      utf8.close();
    }
  }

  private static void convertE2big() {
    NativeSegment utf8 = cstring("UTF-8");
    try {
      long cd = IconvOps.open(Addr.nativeAddr(utf8, 0), Addr.nativeAddr(utf8, 0));
      try (Conv c = new Conv("hello".getBytes(StandardCharsets.UTF_8), 2)) {
        long rc = IconvOps.convert(cd, c.inPtr(), c.inLeft(), c.outPtr(), c.outLeft());
        check("convert.e2big-rc", rc == -1L, "rc=" + rc);
        check("convert.e2big-errno",
            DeviceErrno.get() == IconvOps.E2BIG, "errno=" + DeviceErrno.get());
        check("pin.e2big-7", IconvOps.E2BIG == 7, "E2BIG=" + IconvOps.E2BIG);
        check("convert.e2big-inleft", c.inLeftValue() == 3L, "inleft=" + c.inLeftValue());
        check("convert.e2big-outleft", c.outLeftValue() == 0L, "outleft=" + c.outLeftValue());
      }
      IconvOps.close(cd);
    } finally {
      utf8.close();
    }
  }

  private static void convertEilseq() {
    NativeSegment utf8 = cstring("UTF-8");
    try {
      long cd = IconvOps.open(Addr.nativeAddr(utf8, 0), Addr.nativeAddr(utf8, 0));
      // 0xFF never appears in valid UTF-8.
      try (Conv c = new Conv(new byte[] {(byte) 0xFF}, 8)) {
        long rc = IconvOps.convert(cd, c.inPtr(), c.inLeft(), c.outPtr(), c.outLeft());
        check("convert.eilseq-rc", rc == -1L, "rc=" + rc);
        check("convert.eilseq-errno",
            DeviceErrno.get() == IconvOps.EILSEQ, "errno=" + DeviceErrno.get());
        boolean mac = System.getProperty("os.name", "").startsWith("Mac");
        check("pin.eilseq-platform",
            IconvOps.EILSEQ == (mac ? 92 : 84), "EILSEQ=" + IconvOps.EILSEQ);
      }
      IconvOps.close(cd);
    } finally {
      utf8.close();
    }
  }

  private static void convertEinval() {
    NativeSegment utf8 = cstring("UTF-8");
    try {
      long cd = IconvOps.open(Addr.nativeAddr(utf8, 0), Addr.nativeAddr(utf8, 0));
      // Truncated 3-byte sequence at end of input.
      try (Conv c = new Conv(new byte[] {(byte) 0xE2}, 8)) {
        long rc = IconvOps.convert(cd, c.inPtr(), c.inLeft(), c.outPtr(), c.outLeft());
        check("convert.einval-rc", rc == -1L, "rc=" + rc);
        check("convert.einval-errno",
            DeviceErrno.get() == DeviceErrno.EINVAL, "errno=" + DeviceErrno.get());
      }
      IconvOps.close(cd);
    } finally {
      utf8.close();
    }
  }

  private static void convertNullReset() {
    NativeSegment utf8 = cstring("UTF-8");
    try {
      long cd = IconvOps.open(Addr.nativeAddr(utf8, 0), Addr.nativeAddr(utf8, 0));
      // NULL in-cells request a shift-state reset; stateless UTF-8 answers 0.
      // The zeroed word rides through unregistered (zero rule); afterwards
      // the cell still loads as NULL through F-A2.
      try (Conv c = new Conv(new byte[] {'x'}, 8)) {
        c.inPtrCell.setLong(0, 0L);
        c.inLeftCell.setLong(0, 0L);
        long rc = IconvOps.convert(cd, c.inPtr(), c.inLeft(), c.outPtr(), c.outLeft());
        check("convert.null-reset", rc == 0L, "rc=" + rc);
        check("convert.null-zero-rule", c.inPtr().readAddrOff(0).eq(Addr.nullAddr()),
            "zeroed cell did not load as NULL");
      }
      IconvOps.close(cd);
    } finally {
      utf8.close();
    }
  }

  /**
   * Both-NULL shift-state reset positive: zero input AND output words
   * with zero counts ride through to libc — the defined
   * NULL-input/NULL-output reset — and stateless UTF-8 answers 0 with
   * words and counts unchanged and errno preserved. Afterwards both
   * cells still load as NULL through F-A2. The unsafe shape (NULL
   * output WITH positive output capacity) still refuses; see
   * convertNullOutputRows.
   */
  private static void convertBothNullReset() {
    NativeSegment utf8 = cstring("UTF-8");
    NativeSegment bogus = cstring("NO-SUCH-CHARSET-///");
    try {
      long cd = IconvOps.open(Addr.nativeAddr(utf8, 0), Addr.nativeAddr(utf8, 0));
      // Prime errno with a genuine failing lane call (same thread cell),
      // so the reset below must prove it preserves errno on success.
      check("convert.both-null-primed",
          IconvOps.open(Addr.nativeAddr(utf8, 0), Addr.nativeAddr(bogus, 0)) == -1L,
          "prime call did not fail");
      int primed = DeviceErrno.get();
      try (Conv c = new Conv(new byte[] {'x'}, 8)) {
        c.inPtrCell.setLong(0, 0L);
        c.inLeftCell.setLong(0, 0L);
        c.outPtrCell.setLong(0, 0L);
        c.outLeftCell.setLong(0, 0L);
        long rc = IconvOps.convert(cd, c.inPtr(), c.inLeft(), c.outPtr(), c.outLeft());
        check("convert.both-null-reset", rc == 0L, "rc=" + rc);
        check("convert.both-null-preserves", DeviceErrno.get() == primed,
            "errno=" + DeviceErrno.get());
        check("convert.both-null-words",
            c.inPtrValue() == 0L && c.outPtrValue() == 0L && c.inLeftValue() == 0L
                && c.outLeftValue() == 0L,
            "reset moved words or counts");
        check("convert.both-null-in-zero-rule",
            c.inPtr().readAddrOff(0).eq(Addr.nullAddr()),
            "zeroed input cell did not load as NULL");
        check("convert.both-null-out-zero-rule",
            c.outPtr().readAddrOff(0).eq(Addr.nullAddr()),
            "zeroed output cell did not load as NULL");
      }
      check("convert.both-null-close", IconvOps.close(cd) == 0, "close failed");
    } finally {
      utf8.close();
      bogus.close();
    }
  }

  private static void handleLifecycle() {
    NativeSegment utf8 = cstring("UTF-8");
    try {
      long a = IconvOps.open(Addr.nativeAddr(utf8, 0), Addr.nativeAddr(utf8, 0));
      long b = IconvOps.open(Addr.nativeAddr(utf8, 0), Addr.nativeAddr(utf8, 0));
      long c = IconvOps.open(Addr.nativeAddr(utf8, 0), Addr.nativeAddr(utf8, 0));
      check("handle.distinct", a > 0 && b > a && c > b, a + "," + b + "," + c);
      try (Conv conv = new Conv(new byte[] {'z'}, 4)) {
        expectRefused("handle.convert-unknown",
            () -> IconvOps.convert(1L << 40, conv.inPtr(), conv.inLeft(), conv.outPtr(),
                conv.outLeft()));
        expectRefused("handle.convert-zero",
            () -> IconvOps.convert(0L, conv.inPtr(), conv.inLeft(), conv.outPtr(),
                conv.outLeft()));
        check("handle.close-b", IconvOps.close(b) == 0, "close b failed");
        expectRefused("handle.convert-closed",
            () -> IconvOps.convert(b, conv.inPtr(), conv.inLeft(), conv.outPtr(),
                conv.outLeft()));
        expectRefused("handle.double-close", () -> IconvOps.close(b));
        expectRefused("handle.close-negative", () -> IconvOps.close(-1L));
        expectRefused("handle.close-zero", () -> IconvOps.close(0L));
        // Malformed cells refuse even with a valid handle.
        expectRefused("handle.cell-static",
            () -> IconvOps.convert(a, Addr.staticBytes(new byte[8]), conv.inLeft(), conv.outPtr(),
                conv.outLeft()));
        NativeSegment small = new NativeSegment(7);
        try {
          expectRefused("handle.cell-short",
              () -> IconvOps.convert(a, conv.inPtr(), conv.inLeft(), conv.outPtr(),
                  Addr.nativeAddr(small, 0)));
        } finally {
          small.close();
        }
      }
      check("handle.close-a", IconvOps.close(a) == 0, "close a failed");
      check("handle.close-c", IconvOps.close(c) == 0, "close c failed");
    } finally {
      utf8.close();
    }
  }

  /**
   * ICONV-OWN-001 refusal rows: unregistered words, stale words,
   * read-only output pointees, and lifted-carrying pointee spans all
   * refuse with no native call. Each row asserts the refusal pin plus
   * the preservation trio (errno untouched, buffer bytes preserved,
   * cell words unchanged). Read-only INPUT converts clean (the paired
   * direction positive).
   */
  private static void refusalRows() {
    NativeSegment utf8 = cstring("UTF-8");
    NativeSegment bogus = cstring("NO-SUCH-CHARSET-///");
    try {
      long cd = IconvOps.open(Addr.nativeAddr(utf8, 0), Addr.nativeAddr(utf8, 0));
      // Prime errno with a genuine failing lane call (same thread cell).
      check("refuse.primed",
          IconvOps.open(Addr.nativeAddr(utf8, 0), Addr.nativeAddr(bogus, 0)) == -1L,
          "prime call did not fail");
      int primed = DeviceErrno.get();
      byte[] input = "hello".getBytes(StandardCharsets.UTF_8);

      // Unregistered: raw absolute words, no F-A2 table.
      try (Setup s = Setup.owned(input, 16, false)) {
        byte[] inBefore = readBytes(s.inBuf, 0, 5);
        byte[] outBefore = readBytes(s.outBuf, 0, 16);
        long[] cellsBefore = s.cellWords();
        String msg = refusedMessage(
            () -> IconvOps.convert(cd, s.inPtr(), s.inLeft(), s.outPtr(), s.outLeft()));
        check("refuse.unregistered",
            isRefused(msg, "unregistered pointer cell"), String.valueOf(msg));
        check("refuse.unregistered-errno", DeviceErrno.get() == primed,
            "errno=" + DeviceErrno.get());
        check("refuse.unregistered-in-bytes",
            Arrays.equals(inBefore, readBytes(s.inBuf, 0, 5)), "input clobbered");
        check("refuse.unregistered-out-bytes",
            Arrays.equals(outBefore, readBytes(s.outBuf, 0, 16)), "output clobbered");
        check("refuse.unregistered-cells", Arrays.equals(cellsBefore, s.cellWords()),
            "cells moved");
      }

      // Stale: registered, then one pointer word clobbered.
      try (Setup s = Setup.owned(input, 16, true)) {
        s.inPtrCell.setLong(0, s.inBuf.baseAddress() + 1);
        byte[] inBefore = readBytes(s.inBuf, 0, 5);
        byte[] outBefore = readBytes(s.outBuf, 0, 16);
        long[] cellsBefore = s.cellWords();
        String msg = refusedMessage(
            () -> IconvOps.convert(cd, s.inPtr(), s.inLeft(), s.outPtr(), s.outLeft()));
        check("refuse.stale",
            isRefused(msg, "stale or unregistered pointer word"), String.valueOf(msg));
        check("refuse.stale-errno", DeviceErrno.get() == primed,
            "errno=" + DeviceErrno.get());
        check("refuse.stale-in-bytes",
            Arrays.equals(inBefore, readBytes(s.inBuf, 0, 5)), "input clobbered");
        check("refuse.stale-out-bytes",
            Arrays.equals(outBefore, readBytes(s.outBuf, 0, 16)), "output clobbered");
        check("refuse.stale-cells", Arrays.equals(cellsBefore, s.cellWords()), "cells moved");
      }

      // Read-only output pointee: registration is direction-agnostic
      // (this registers fine); the convert preflight refuses the write.
      {
        NativeSegment inBuf = new NativeSegment(5);
        for (int i = 0; i < 5; i++) {
          inBuf.setByte(i, input[i]);
        }
        NativeSegment outBuf = NativeSegment.readOnlyCString(new byte[16]);
        try (Setup s = new Setup(inBuf, 5, outBuf, 16, true, false, true)) {
          byte[] inBefore = readBytes(s.inBuf, 0, 5);
          byte[] outBefore = readBytes(s.outBuf, 0, 16);
          long[] cellsBefore = s.cellWords();
          String msg = refusedMessage(
              () -> IconvOps.convert(cd, s.inPtr(), s.inLeft(), s.outPtr(), s.outLeft()));
          check("refuse.readonly-out",
              isRefused(msg, "read-only"), String.valueOf(msg));
          check("refuse.readonly-out-errno", DeviceErrno.get() == primed,
              "errno=" + DeviceErrno.get());
          check("refuse.readonly-out-in-bytes",
              Arrays.equals(inBefore, readBytes(s.inBuf, 0, 5)), "input clobbered");
          check("refuse.readonly-out-out-bytes",
              Arrays.equals(outBefore, readBytes(s.outBuf, 0, 16)), "output clobbered");
          check("refuse.readonly-out-cells", Arrays.equals(cellsBefore, s.cellWords()),
              "cells moved");
        }
        // outBuf NOT closed: read-only automatic scope; close refuses.
      }

      // Read-only input converts clean (direction positive).
      {
        NativeSegment inBuf = NativeSegment.readOnlyCString(input);
        NativeSegment outBuf = new NativeSegment(16);
        try (Setup s = new Setup(inBuf, 5, outBuf, 16, false, true, true)) {
          long rc = IconvOps.convert(cd, s.inPtr(), s.inLeft(), s.outPtr(), s.outLeft());
          check("refuse.readonly-in-ok", rc == 0L, "rc=" + rc);
          check("refuse.readonly-in-bytes",
              Arrays.equals(readBytes(s.outBuf, 0, 5), input), "bytes wrong");
          check("refuse.readonly-in-errno", DeviceErrno.get() == primed,
              "errno=" + DeviceErrno.get());
        }
      }

      // Lifted-carrying output span: [0,16) intersects the cell [4,12).
      {
        NativeSegment inBuf = new NativeSegment(5);
        for (int i = 0; i < 5; i++) {
          inBuf.setByte(i, input[i]);
        }
        NativeSegment outBuf = new NativeSegment(16);
        StableTable.StablePtr carrier = mkCarrier("lifted-out");
        try (Setup s = new Setup(inBuf, 5, outBuf, 16, true, true, true)) {
          StablePtrCells.installStablePtrCells(outBuf, Map.of(4L, (Object) carrier));
          byte[] inBefore = readBytes(s.inBuf, 0, 5);
          byte[] outBefore = readBytes(s.outBuf, 0, 16);
          long[] cellsBefore = s.cellWords();
          String msg = refusedMessage(
              () -> IconvOps.convert(cd, s.inPtr(), s.inLeft(), s.outPtr(), s.outLeft()));
          check("refuse.lifted-out",
              isRefused(msg, "lifted"), String.valueOf(msg));
          check("refuse.lifted-out-errno", DeviceErrno.get() == primed,
              "errno=" + DeviceErrno.get());
          check("refuse.lifted-out-in-bytes",
              Arrays.equals(inBefore, readBytes(s.inBuf, 0, 5)), "input clobbered");
          check("refuse.lifted-out-out-bytes",
              Arrays.equals(outBefore, readBytes(s.outBuf, 0, 16)), "output clobbered");
          check("refuse.lifted-out-cells", Arrays.equals(cellsBefore, s.cellWords()),
              "cells moved");
        } finally {
          freeCarrier(carrier);
        }
      }

      // Lifted-carrying input span: [0,5) intersects the cell [0,8).
      // The input buffer needs a full 8-byte cell span for the install.
      {
        NativeSegment inBuf = new NativeSegment(16);
        for (int i = 0; i < 5; i++) {
          inBuf.setByte(i, input[i]);
        }
        NativeSegment outBuf = new NativeSegment(16);
        StableTable.StablePtr carrier = mkCarrier("lifted-in");
        try (Setup s = new Setup(inBuf, 5, outBuf, 16, true, true, true)) {
          StablePtrCells.installStablePtrCells(inBuf, Map.of(0L, (Object) carrier));
          byte[] inBefore = readBytes(s.inBuf, 0, 5);
          byte[] outBefore = readBytes(s.outBuf, 0, 16);
          long[] cellsBefore = s.cellWords();
          String msg = refusedMessage(
              () -> IconvOps.convert(cd, s.inPtr(), s.inLeft(), s.outPtr(), s.outLeft()));
          check("refuse.lifted-in",
              isRefused(msg, "lifted"), String.valueOf(msg));
          check("refuse.lifted-in-errno", DeviceErrno.get() == primed,
              "errno=" + DeviceErrno.get());
          check("refuse.lifted-in-in-bytes",
              Arrays.equals(inBefore, readBytes(s.inBuf, 0, 5)), "input clobbered");
          check("refuse.lifted-in-out-bytes",
              Arrays.equals(outBefore, readBytes(s.outBuf, 0, 16)), "output clobbered");
          check("refuse.lifted-in-cells", Arrays.equals(cellsBefore, s.cellWords()),
              "cells moved");
        } finally {
          freeCarrier(carrier);
        }
      }

      check("refuse.close", IconvOps.close(cd) == 0, "close failed");
    } finally {
      utf8.close();
      bogus.close();
    }
  }

  /**
   * registerCells F-STAB rows: a lifted-intersecting late (out) cell —
   * exact or partial overlap — refuses BEFORE either raw store, so both
   * cells' bytes, the previous pointer tables, and the lifted carrier
   * stay exactly as before, errno untouched. Each row runs twice: the
   * installed same-pointer pair plus a different valid in offset, so an
   * early in-word write before the refusal would be visible. A disjoint
   * adjacent cell registers and converts clean (the positive).
   */
  private static void registerCellsLiftedRows() {
    NativeSegment utf8 = cstring("UTF-8");
    NativeSegment bogus = cstring("NO-SUCH-CHARSET-///");
    try {
      long cd = IconvOps.open(Addr.nativeAddr(utf8, 0), Addr.nativeAddr(utf8, 0));
      check("register.primed",
          IconvOps.open(Addr.nativeAddr(utf8, 0), Addr.nativeAddr(bogus, 0)) == -1L,
          "prime call did not fail");
      int primed = DeviceErrno.get();
      byte[] input = "hello".getBytes(StandardCharsets.UTF_8);

      // Shared valid in-pair, pre-registered so it carries a previous
      // pointer table the refusals must preserve.
      NativeSegment inBuf = new NativeSegment(5);
      for (int i = 0; i < 5; i++) {
        inBuf.setByte(i, input[i]);
      }
      NativeSegment inCell = new NativeSegment(8);
      NativeSegment spareCell = new NativeSegment(8);
      NativeSegment spareBuf = new NativeSegment(4);
      IconvOps.registerCells(
          Addr.nativeAddr(inCell, 0), Addr.nativeAddr(inBuf, 0),
          Addr.nativeAddr(spareCell, 0), Addr.nativeAddr(spareBuf, 0));
      try {
        // Exact overlap: out cell [0,8) is the lifted cell [0,8).
        {
          NativeSegment outBuf = new NativeSegment(16);
          NativeSegment outSeg = new NativeSegment(8);
          StableTable.StablePtr carrier = mkCarrier("register-lifted-exact");
          try {
            StablePtrCells.installStablePtrCells(outSeg, Map.of(0L, (Object) carrier));
            // Distinct nonzero sentinel: derived from the live in-word.
            long sentinelOut = inCell.getLong(0) ^ 0x5A5A5A5A5A5A5A5AL;
            if (sentinelOut == 0L) {
              sentinelOut = 1L;
            }
            outSeg.setLong(0, sentinelOut);
            byte[] inBytesBefore = readBytes(inCell, 0, 8);
            byte[] outBytesBefore = readBytes(outSeg, 0, 8);
            String msg = refusedMessage(() -> IconvOps.registerCells(
                Addr.nativeAddr(inCell, 0), Addr.nativeAddr(inBuf, 0),
                Addr.nativeAddr(outSeg, 0), Addr.nativeAddr(outBuf, 0)));
            check("register.lifted-exact-out",
                isRefused(msg, "lifted"), String.valueOf(msg));
            check("register.lifted-exact-errno", DeviceErrno.get() == primed,
                "errno=" + DeviceErrno.get());
            check("register.lifted-exact-in-bytes",
                Arrays.equals(inBytesBefore, readBytes(inCell, 0, 8)), "in cell moved");
            check("register.lifted-exact-out-bytes",
                Arrays.equals(outBytesBefore, readBytes(outSeg, 0, 8)), "out cell moved");
            Addr loaded = Addr.nativeAddr(inCell, 0).readAddrOff(0);
            check("register.lifted-exact-table",
                loaded.owner == inBuf && loaded.token == 0L, "previous table lost");
            check("register.lifted-exact-no-table",
                outSeg.pointerCells() == null, "table grew on refusal");
            check("register.lifted-exact-carrier",
                outSeg.liftedCells() != null
                    && outSeg.liftedCells().cells().get(0L) != null
                    && outSeg.liftedCells().cells().get(0L).carrier() == carrier,
                "carrier lost");
            // Sharpened discriminator: the same-pointer attempt above
            // would NOT catch an early in-word write (same value lands).
            // This attempt uses a DIFFERENT valid in offset (1 versus
            // installed 0), so an in-word store before the out-lifted
            // refusal would be visible in the in-cell bytes.
            byte[] inBytesBeforeDiff = readBytes(inCell, 0, 8);
            byte[] outBytesBeforeDiff = readBytes(outSeg, 0, 8);
            String msgDiff = refusedMessage(() -> IconvOps.registerCells(
                Addr.nativeAddr(inCell, 0), Addr.nativeAddr(inBuf, 1),
                Addr.nativeAddr(outSeg, 0), Addr.nativeAddr(outBuf, 0)));
            check("register.lifted-exact-diff-in",
                isRefused(msgDiff, "lifted"), String.valueOf(msgDiff));
            check("register.lifted-exact-diff-in-errno", DeviceErrno.get() == primed,
                "errno=" + DeviceErrno.get());
            check("register.lifted-exact-diff-in-in-bytes",
                Arrays.equals(inBytesBeforeDiff, readBytes(inCell, 0, 8)), "in cell moved");
            check("register.lifted-exact-diff-in-out-bytes",
                Arrays.equals(outBytesBeforeDiff, readBytes(outSeg, 0, 8)), "out cell moved");
            Addr loadedDiff = Addr.nativeAddr(inCell, 0).readAddrOff(0);
            check("register.lifted-exact-diff-in-table",
                loadedDiff.owner == inBuf && loadedDiff.token == 0L, "previous table lost");
            check("register.lifted-exact-diff-in-no-table",
                outSeg.pointerCells() == null, "table grew on refusal");
          } finally {
            outSeg.close();
            outBuf.close();
            freeCarrier(carrier);
          }
        }

        // Partial overlap: out cell [4,12) meets the lifted cell [8,16).
        {
          NativeSegment outBuf = new NativeSegment(16);
          NativeSegment outSeg = new NativeSegment(16);
          StableTable.StablePtr carrier = mkCarrier("register-lifted-partial");
          try {
            StablePtrCells.installStablePtrCells(outSeg, Map.of(8L, (Object) carrier));
            long sentinelOut = inCell.getLong(0) ^ 0xA5A5A5A5A5A5A5A5L;
            if (sentinelOut == 0L) {
              sentinelOut = 1L;
            }
            outSeg.setLong(4, sentinelOut);
            byte[] inBytesBefore = readBytes(inCell, 0, 8);
            byte[] outBytesBefore = readBytes(outSeg, 0, 16);
            String msg = refusedMessage(() -> IconvOps.registerCells(
                Addr.nativeAddr(inCell, 0), Addr.nativeAddr(inBuf, 0),
                Addr.nativeAddr(outSeg, 4), Addr.nativeAddr(outBuf, 0)));
            check("register.lifted-partial-out",
                isRefused(msg, "lifted"), String.valueOf(msg));
            check("register.lifted-partial-errno", DeviceErrno.get() == primed,
                "errno=" + DeviceErrno.get());
            check("register.lifted-partial-in-bytes",
                Arrays.equals(inBytesBefore, readBytes(inCell, 0, 8)), "in cell moved");
            check("register.lifted-partial-out-bytes",
                Arrays.equals(outBytesBefore, readBytes(outSeg, 0, 16)), "out cell moved");
            Addr loaded = Addr.nativeAddr(inCell, 0).readAddrOff(0);
            check("register.lifted-partial-table",
                loaded.owner == inBuf && loaded.token == 0L, "previous table lost");
            check("register.lifted-partial-no-table",
                outSeg.pointerCells() == null, "table grew on refusal");
            check("register.lifted-partial-carrier",
                outSeg.liftedCells() != null
                    && outSeg.liftedCells().cells().get(8L) != null
                    && outSeg.liftedCells().cells().get(8L).carrier() == carrier,
                "carrier lost");
            // Sharpened discriminator: same-pointer attempt above kept;
            // this DIFFERENT valid in offset (1 versus installed 0)
            // makes an early in-word write visible in the in-cell bytes.
            byte[] inBytesBeforeDiff = readBytes(inCell, 0, 8);
            byte[] outBytesBeforeDiff = readBytes(outSeg, 0, 16);
            String msgDiff = refusedMessage(() -> IconvOps.registerCells(
                Addr.nativeAddr(inCell, 0), Addr.nativeAddr(inBuf, 1),
                Addr.nativeAddr(outSeg, 4), Addr.nativeAddr(outBuf, 0)));
            check("register.lifted-partial-diff-in",
                isRefused(msgDiff, "lifted"), String.valueOf(msgDiff));
            check("register.lifted-partial-diff-in-errno", DeviceErrno.get() == primed,
                "errno=" + DeviceErrno.get());
            check("register.lifted-partial-diff-in-in-bytes",
                Arrays.equals(inBytesBeforeDiff, readBytes(inCell, 0, 8)), "in cell moved");
            check("register.lifted-partial-diff-in-out-bytes",
                Arrays.equals(outBytesBeforeDiff, readBytes(outSeg, 0, 16)), "out cell moved");
            Addr loadedDiff = Addr.nativeAddr(inCell, 0).readAddrOff(0);
            check("register.lifted-partial-diff-in-table",
                loadedDiff.owner == inBuf && loadedDiff.token == 0L, "previous table lost");
            check("register.lifted-partial-diff-in-no-table",
                outSeg.pointerCells() == null, "table grew on refusal");
          } finally {
            outSeg.close();
            outBuf.close();
            freeCarrier(carrier);
          }
        }
      } finally {
        inBuf.close();
        inCell.close();
        spareCell.close();
        spareBuf.close();
      }

      // Disjoint adjacent positive: lifted [0,8), out cell [8,16).
      // Registers, loads through F-A2, and converts clean.
      {
        NativeSegment adjSeg = new NativeSegment(16);
        StableTable.StablePtr carrier = mkCarrier("register-adjacent");
        NativeSegment aInBuf = new NativeSegment(2);
        aInBuf.setByte(0, (byte) 'h');
        aInBuf.setByte(1, (byte) 'i');
        NativeSegment aInCell = new NativeSegment(8);
        NativeSegment aInLeft = new NativeSegment(8);
        NativeSegment aOutBuf = new NativeSegment(8);
        NativeSegment aOutLeft = new NativeSegment(8);
        try {
          StablePtrCells.installStablePtrCells(adjSeg, Map.of(0L, (Object) carrier));
          IconvOps.registerCells(
              Addr.nativeAddr(aInCell, 0), Addr.nativeAddr(aInBuf, 0),
              Addr.nativeAddr(adjSeg, 8), Addr.nativeAddr(aOutBuf, 0));
          aInLeft.setLong(0, 2);
          aOutLeft.setLong(0, 8);
          Addr inP = Addr.nativeAddr(aInCell, 0).readAddrOff(0);
          Addr outP = Addr.nativeAddr(adjSeg, 8).readAddrOff(0);
          check("register.adjacent-loads",
              inP.owner == aInBuf && inP.token == 0L
                  && outP.owner == aOutBuf && outP.token == 0L,
              "cells did not resolve");
          long rc = IconvOps.convert(cd, Addr.nativeAddr(aInCell, 0),
              Addr.nativeAddr(aInLeft, 0), Addr.nativeAddr(adjSeg, 8),
              Addr.nativeAddr(aOutLeft, 0));
          check("register.adjacent-convert",
              rc == 0L && readBytes(aOutBuf, 0, 2)[0] == 'h'
                  && readBytes(aOutBuf, 0, 2)[1] == 'i',
              "rc=" + rc);
          check("register.adjacent-preserves", DeviceErrno.get() == primed,
              "errno=" + DeviceErrno.get());
          check("register.adjacent-carrier",
              adjSeg.liftedCells() != null
                  && adjSeg.liftedCells().cells().get(0L) != null
                  && adjSeg.liftedCells().cells().get(0L).carrier() == carrier,
              "carrier lost");
        } finally {
          adjSeg.close();
          aInBuf.close();
          aInCell.close();
          aInLeft.close();
          aOutBuf.close();
          aOutLeft.close();
          freeCarrier(carrier);
        }
      }

      check("register.close", IconvOps.close(cd) == 0, "close failed");
    } finally {
      utf8.close();
      bogus.close();
    }
  }

  /**
   * NULL-output refusal row: registered nonempty input with a zero
   * output word and positive output count refuses BEFORE libc — no
   * native call, errno untouched, cells and bytes preserved. The
   * NULL-input shift-state reset (see convertNullReset) and the
   * both-NULL reset (see convertBothNullReset) stay admitted.
   * This regression runs only against the guarded convert; the unsafe
   * shape is never executed against libc.
   */
  private static void convertNullOutputRows() {
    NativeSegment utf8 = cstring("UTF-8");
    NativeSegment bogus = cstring("NO-SUCH-CHARSET-///");
    try {
      long cd = IconvOps.open(Addr.nativeAddr(utf8, 0), Addr.nativeAddr(utf8, 0));
      check("refuse.null-output-primed",
          IconvOps.open(Addr.nativeAddr(utf8, 0), Addr.nativeAddr(bogus, 0)) == -1L,
          "prime call did not fail");
      int primed = DeviceErrno.get();
      byte[] input = "hello".getBytes(StandardCharsets.UTF_8);
      try (Setup s = Setup.owned(input, 16, true)) {
        // Zero ONLY the output word: registered nonempty input, NULL
        // output, positive output count — the exact unsafe shape, now
        // refused before libc.
        s.outPtrCell.setLong(0, 0L);
        byte[] inBefore = readBytes(s.inBuf, 0, 5);
        byte[] outBefore = readBytes(s.outBuf, 0, 16);
        long[] cellsBefore = s.cellWords();
        String msg = refusedMessage(
            () -> IconvOps.convert(cd, s.inPtr(), s.inLeft(), s.outPtr(), s.outLeft()));
        check("refuse.null-output",
            isRefused(msg, "NULL output"), String.valueOf(msg));
        check("refuse.null-output-errno", DeviceErrno.get() == primed,
            "errno=" + DeviceErrno.get());
        check("refuse.null-output-in-bytes",
            Arrays.equals(inBefore, readBytes(s.inBuf, 0, 5)), "input clobbered");
        check("refuse.null-output-out-bytes",
            Arrays.equals(outBefore, readBytes(s.outBuf, 0, 16)), "output clobbered");
        check("refuse.null-output-cells",
            Arrays.equals(cellsBefore, s.cellWords()), "cells moved");
      }
      check("refuse.null-output-close", IconvOps.close(cd) == 0, "close failed");
    } finally {
      utf8.close();
      bogus.close();
    }
  }

  /**
   * Partial-progress rows: a short E2BIG step publishes the advanced
   * pointers and reinstalls them (the advanced cells load through F-A2
   * and resume clean), and a zero-progress EINVAL step leaves a coherent
   * table behind.
   */
  private static void partialProgressRows() {
    NativeSegment utf8 = cstring("UTF-8");
    try {
      long cd = IconvOps.open(Addr.nativeAddr(utf8, 0), Addr.nativeAddr(utf8, 0));
      byte[] input = "hello".getBytes(StandardCharsets.UTF_8);
      try (Conv c = new Conv(input, 16)) {
        c.outLeftCell.setLong(0, 2); // only 2 out: a short step is guaranteed
        long rc = IconvOps.convert(cd, c.inPtr(), c.inLeft(), c.outPtr(), c.outLeft());
        check("partial.e2big-rc", rc == -1L, "rc=" + rc);
        check("partial.e2big-errno", DeviceErrno.get() == IconvOps.E2BIG,
            "errno=" + DeviceErrno.get());
        check("partial.inleft", c.inLeftValue() == 3L, "inleft=" + c.inLeftValue());
        check("partial.outleft", c.outLeftValue() == 0L, "outleft=" + c.outLeftValue());
        check("partial.inptr-advanced",
            c.inPtrValue() == c.inBuf.baseAddress() + 2, "inptr not advanced");
        check("partial.outptr-advanced",
            c.outPtrValue() == c.outBuf.baseAddress() + 2, "outptr not advanced");
        // Reinstall proof: the advanced cells load through F-A2.
        Addr inP = c.inPtr().readAddrOff(0);
        Addr outP = c.outPtr().readAddrOff(0);
        check("partial.in-reinstalled",
            inP.owner == c.inBuf && inP.token == 2L, "in cell not reinstalled");
        check("partial.out-reinstalled",
            outP.owner == c.outBuf && outP.token == 2L, "out cell not reinstalled");
        // Resume from the published state: the remaining span converts.
        c.outLeftCell.setLong(0, 14);
        long rc2 = IconvOps.convert(cd, c.inPtr(), c.inLeft(), c.outPtr(), c.outLeft());
        check("partial.resume-rc", rc2 == 0L, "rc=" + rc2);
        check("partial.resume-bytes", Arrays.equals(c.outBytes(5), input), "bytes wrong");
        check("partial.resume-inptr",
            c.inPtrValue() == c.inBuf.baseAddress() + 5, "inptr wrong");
        check("partial.resume-outptr",
            c.outPtrValue() == c.outBuf.baseAddress() + 5, "outptr wrong");
      }
      // EINVAL zero-progress: pointers unadvanced, table still coherent.
      try (Conv c = new Conv(new byte[] {(byte) 0xE2}, 8)) {
        long rc = IconvOps.convert(cd, c.inPtr(), c.inLeft(), c.outPtr(), c.outLeft());
        check("partial.einval-rc",
            rc == -1L && DeviceErrno.get() == DeviceErrno.EINVAL,
            "rc=" + rc + " errno=" + DeviceErrno.get());
        Addr inP = c.inPtr().readAddrOff(0);
        Addr outP = c.outPtr().readAddrOff(0);
        check("partial.einval-coherent",
            inP.owner == c.inBuf && inP.token == 0L && outP.owner == c.outBuf
                && outP.token == 0L,
            "table incoherent after zero-progress step");
      }
      check("partial.close", IconvOps.close(cd) == 0, "close failed");
    } finally {
      utf8.close();
    }
  }

  /**
   * Context rows (probabilistic SMOKE, not an induced-race proof: the
   * sleep does not force a convert in flight when close starts): close
   * racing converts on one cd serializes (the close lands exactly once,
   * every convert either succeeds or refuses closed-handle — never
   * crashes, never uses a dead descriptor), and post-close convert/close
   * refuse with errno, bytes, and cells preserved. Joins stay bounded
   * inside the 120s process cap.
   */
  private static void contextRows() throws InterruptedException {
    NativeSegment utf8 = cstring("UTF-8");
    NativeSegment bogus = cstring("NO-SUCH-CHARSET-///");
    try {
      long cd = IconvOps.open(Addr.nativeAddr(utf8, 0), Addr.nativeAddr(utf8, 0));
      int iters = 20000;
      AtomicLong ok = new AtomicLong();
      AtomicLong refused = new AtomicLong();
      AtomicReference<Throwable> bad = new AtomicReference<>();
      AtomicInteger closeRc = new AtomicInteger(-99);
      Thread hammer = new Thread(
          () -> {
            try {
              for (int i = 0; i < iters; i++) {
                try (Conv c = new Conv(new byte[] {'k'}, 4)) {
                  try {
                    long rc =
                        IconvOps.convert(cd, c.inPtr(), c.inLeft(), c.outPtr(), c.outLeft());
                    if (rc == 0L) {
                      ok.incrementAndGet();
                    } else {
                      bad.compareAndSet(null, new IllegalStateException("rc=" + rc));
                      return;
                    }
                  } catch (IllegalStateException e) {
                    if (isRefused(e.getMessage(), "unknown or closed handle")) {
                      refused.incrementAndGet();
                      return; // closed: every later convert refuses the same way
                    }
                    bad.compareAndSet(null, e);
                    return;
                  }
                }
              }
            } catch (Throwable t) {
              bad.compareAndSet(null, t);
            }
          });
      Thread closer = new Thread(
          () -> {
            try {
              Thread.sleep(2);
              closeRc.set(IconvOps.close(cd));
            } catch (Throwable t) {
              bad.compareAndSet(null, t);
            }
          });
      hammer.start();
      closer.start();
      hammer.join(60000);
      closer.join(60000);
      check("context.threads-done", !hammer.isAlive() && !closer.isAlive(), "join timeout");
      check("context.clean", bad.get() == null, String.valueOf(bad.get()));
      check("context.close-rc", closeRc.get() == 0, "rc=" + closeRc.get());
      System.out.println("info context ok=" + ok.get() + " refused=" + refused.get());
      check("context.overlap", ok.get() >= 1 && refused.get() >= 1, "no overlap observed");

      // Post-close: use-after-close convert and double-close refuse,
      // preserving errno, bytes, and cells.
      check("context.primed",
          IconvOps.open(Addr.nativeAddr(utf8, 0), Addr.nativeAddr(bogus, 0)) == -1L,
          "prime call did not fail");
      int primed = DeviceErrno.get();
      try (Conv c = new Conv(new byte[] {'x'}, 4)) {
        byte[] inBefore = readBytes(c.inBuf, 0, 1);
        byte[] outBefore = readBytes(c.outBuf, 0, 4);
        long ip = c.inPtrValue();
        long il = c.inLeftValue();
        long op = c.outPtrValue();
        long ol = c.outLeftValue();
        String msg = refusedMessage(
            () -> IconvOps.convert(cd, c.inPtr(), c.inLeft(), c.outPtr(), c.outLeft()));
        check("context.use-after-close",
            isRefused(msg, "unknown or closed handle"), String.valueOf(msg));
        check("context.use-after-close-errno", DeviceErrno.get() == primed,
            "errno=" + DeviceErrno.get());
        check("context.use-after-close-bytes",
            Arrays.equals(inBefore, readBytes(c.inBuf, 0, 1))
                && Arrays.equals(outBefore, readBytes(c.outBuf, 0, 4)),
            "bytes moved");
        check("context.use-after-close-cells",
            c.inPtrValue() == ip && c.inLeftValue() == il && c.outPtrValue() == op
                && c.outLeftValue() == ol,
            "cells moved");
        String msg2 = refusedMessage(() -> IconvOps.close(cd));
        check("context.double-close",
            isRefused(msg2, "unknown or closed handle"), String.valueOf(msg2));
        check("context.double-close-errno", DeviceErrno.get() == primed,
            "errno=" + DeviceErrno.get());
      }
    } finally {
      utf8.close();
      bogus.close();
    }
  }

  public static void main(String[] args) throws Exception {
    profileGate();
    openRows();
    localeEncodingCrossPin();
    convertIdentity();
    convertE2big();
    convertEilseq();
    convertEinval();
    convertNullReset();
    convertBothNullReset();
    handleLifecycle();
    refusalRows();
    registerCellsLiftedRows();
    convertNullOutputRows();
    partialProgressRows();
    contextRows();
    System.out.println("IconvCheck: " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.out.println("failures: " + FAILURES);
      System.exit(1);
    }
  }
}
