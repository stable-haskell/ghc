// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HexFormat;
import java.util.List;

/**
 * Focused acceptance for {@link ProgramArgv} (Goal 0028 packaging argv seam):
 * argc-includes-argv0, byte-exact native table layout (multi-byte UTF-8,
 * NUL terminators, NULL end), the four NULL-output combos in both NULL
 * representations, capture rejections, scale and big-arg cases,
 * close-then-use refusals, the void-result lane discipline, and out-cell
 * type refusals.
 *
 * <p>Typed cells only: every native read goes through {@link
 * Addr#readInt32OffAt}, {@link Addr#readAddrOff}, or {@link
 * Addr#readNativeBytes}. No raw-long managed pointer is fabricated
 * anywhere. Like the other FFM checks, this check itself must run with
 * {@code --enable-native-access=ALL-UNNAMED}.
 */
public final class ProgramArgvCheck {
  private ProgramArgvCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int CHECKS = 0;

  private static void check(String name, boolean ok, String detail) {
    CHECKS++;
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static void expectBytes(String name, byte[] actual, byte[] expected) {
    check(name, Arrays.equals(actual, expected),
        "actual=" + HexFormat.of().formatHex(actual, 0, Math.min(actual.length, 128))
            + (actual.length > 128 ? "...len=" + actual.length : "")
            + " expected=" + HexFormat.of().formatHex(expected, 0, Math.min(expected.length, 128))
            + (expected.length > 128 ? "...len=" + expected.length : ""));
  }

  private static void expectRefused(String name, Runnable r, String wantOp, String wantWhy) {
    try {
      r.run();
    } catch (IllegalStateException e) {
      boolean ok = e.getMessage() != null
          && e.getMessage().contains("REFUSED")
          && e.getMessage().contains(wantOp)
          && e.getMessage().contains(wantWhy);
      check(name, ok, "threw " + e);
      return;
    } catch (RuntimeException e) {
      check(name, false, "wrong throwable " + e);
      return;
    }
    check(name, false, "no refusal thrown");
  }

  private static void expectFault(String name, Fiber f, int status, String wantWhy) {
    boolean ok = status == Abi.FAULT
        && f.faultMessage() != null
        && f.faultMessage().contains("REFUSED")
        && f.faultMessage().contains("getProgArgv")
        && f.faultMessage().contains(wantWhy);
    check(name, ok, "status=" + status + " fault=" + f.faultMessage());
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, false);
  }

  private static byte[] cstr(String s) {
    byte[] utf8 = s.getBytes(StandardCharsets.UTF_8);
    byte[] out = new byte[utf8.length + 1];
    System.arraycopy(utf8, 0, out, 0, utf8.length);
    out[utf8.length] = 0;
    return out;
  }

  /** Reads one table entry's full NUL-terminated image (typed loads only). */
  private static byte[] entryBytes(Addr table, int index, int cstrLen) {
    return table.readAddrOff(index).readNativeBytes(0, cstrLen);
  }

  private static void argcIncludesArgv0() {
    try (ProgramArgv empty = ProgramArgv.capture("prog", List.of())) {
      check("argc-includes-argv0/empty", empty.argc() == 1, "argc=" + empty.argc());
    }
    try (ProgramArgv two = ProgramArgv.capture("prog", List.of("a", "b"))) {
      check("argc-includes-argv0/two", two.argc() == 3, "argc=" + two.argc());
    }
  }

  private static void tableLayout() {
    String argv0 = "/opt/app/my-prog-1.0.jar";
    List<String> args = List.of("h\u00e9llo", "\u4e2d\u20ac", "\ud83d\ude42", "");
    List<String> all = new ArrayList<>();
    all.add(argv0);
    all.addAll(args);
    try (ProgramArgv h = ProgramArgv.capture(argv0, args);
        NativeSegment argcSeg = new NativeSegment(4);
        NativeSegment argvSeg = new NativeSegment(8)) {
      Addr argcCell = argcSeg.addr(0);
      Addr argvCell = argvSeg.addr(0);
      int status = ProgramArgv.fillArgv(fiber(), argcCell, argvCell, h);
      check("table/fill-returns", status == Abi.RETURN, "status=" + status);
      check("table/argc32", argcCell.readInt32OffAt(0) == all.size(),
          "argc=" + argcCell.readInt32OffAt(0));
      Addr table = argvCell.readAddrOff(0);
      for (int i = 0; i < all.size(); i++) {
        byte[] want = cstr(all.get(i));
        expectBytes("table/entry-" + i, entryBytes(table, i, want.length), want);
      }
      expectBytes("table/argv0-exact", entryBytes(table, 0, cstr(argv0).length), cstr(argv0));
      check("table/null-end", table.readAddrOff(all.size()).eq(Addr.nullAddr()),
          "end entry is not nullAddr#");
    }
  }

  private static void nullCombos() {
    try (ProgramArgv h = ProgramArgv.capture("p", List.of("x", "yz"));
        NativeSegment argcSeg = new NativeSegment(4);
        NativeSegment argvSeg = new NativeSegment(8)) {
      Addr argcCell = argcSeg.addr(0);
      Addr argvCell = argvSeg.addr(0);
      // Both set.
      int both = ProgramArgv.fillArgv(fiber(), argcCell, argvCell, h);
      check("null/both-set", both == Abi.RETURN
          && argcCell.readInt32OffAt(0) == 3
          && argvCell.readAddrOff(0).readAddrOff(1).readNativeBytes(0, 2)[0] == (byte) 'x',
          "status=" + both);
      // argc-only, argv NULL in both representations.
      for (String rep : new String[] {"jnull", "token"}) {
        Object argvNull = "jnull".equals(rep) ? null : Addr.nullAddr();
        argcSeg.setInt(0, 0x5a5a5a5a);
        int s = ProgramArgv.fillArgv(fiber(), argcCell, argvNull, h);
        check("null/argc-only-" + rep,
            s == Abi.RETURN && argcCell.readInt32OffAt(0) == 3, "status=" + s);
      }
      // argv-only, argc NULL in both representations.
      for (String rep : new String[] {"jnull", "token"}) {
        Object argcNull = "jnull".equals(rep) ? null : Addr.nullAddr();
        int s = ProgramArgv.fillArgv(fiber(), argcNull, argvCell, h);
        boolean tableOk = s == Abi.RETURN
            && Arrays.equals(entryBytes(argvCell.readAddrOff(0), 2, 3), cstr("yz"));
        check("null/argv-only-" + rep, tableOk, "status=" + s);
      }
      // Neither: all four representation combos.
      Object[] nulls = {null, Addr.nullAddr()};
      String[] names = {"jnull", "token"};
      for (int i = 0; i < 2; i++) {
        for (int j = 0; j < 2; j++) {
          int s = ProgramArgv.fillArgv(fiber(), nulls[i], nulls[j], h);
          check("null/neither-" + names[i] + "-" + names[j], s == Abi.RETURN, "status=" + s);
        }
      }
    }
  }

  private static void captureRejections() {
    expectRefused("reject/nul-argv0",
        () -> ProgramArgv.capture("pr\0og", List.of()), "ProgramArgv.capture", "NUL");
    expectRefused("reject/nul-arg",
        () -> ProgramArgv.capture("p", List.of("ok", "a\0b")), "ProgramArgv.capture", "NUL");
    expectRefused("reject/high-surrogate",
        () -> ProgramArgv.capture("p", List.of("a\ud800b")), "ProgramArgv.capture", "surrogate");
    expectRefused("reject/low-surrogate",
        () -> ProgramArgv.capture("p", List.of("\udc00")), "ProgramArgv.capture", "surrogate");
    expectRefused("reject/null-argv0",
        () -> ProgramArgv.capture(null, List.of()), "ProgramArgv.capture", "null argv0");
    expectRefused("reject/null-list",
        () -> ProgramArgv.capture("p", null), "ProgramArgv.capture", "null programArgs");
    expectRefused("reject/null-element",
        () -> ProgramArgv.capture("p", Arrays.asList("ok", null)),
        "ProgramArgv.capture", "null program arg");
    // The empty STRING is legal: zero-length payload plus NUL.
    try (ProgramArgv h = ProgramArgv.capture("p", List.of(""))) {
      check("legal/empty-string-arg", h.argc() == 2, "argc=" + h.argc());
      try (NativeSegment argvSeg = new NativeSegment(8)) {
        Addr argvCell = argvSeg.addr(0);
        int s = ProgramArgv.fillArgv(fiber(), null, argvCell, h);
        Addr table = argvCell.readAddrOff(0);
        expectBytes("legal/empty-string-bytes", entryBytes(table, 1, 1), new byte[] {0});
        check("legal/empty-string-fill", s == Abi.RETURN, "status=" + s);
      }
    }
    // A paired surrogate pair is legal and encodes as 4-byte UTF-8.
    try (ProgramArgv h = ProgramArgv.capture("p", List.of("\ud83d\ude42"))) {
      check("legal/paired-surrogate", h.argc() == 2, "argc=" + h.argc());
    }
  }

  private static void scale() {
    List<String> args = new ArrayList<>(1000);
    for (int i = 0; i < 1000; i++) {
      args.add("arg-" + i);
    }
    try (ProgramArgv h = ProgramArgv.capture("scale-prog", args);
        NativeSegment argcSeg = new NativeSegment(4);
        NativeSegment argvSeg = new NativeSegment(8)) {
      check("scale/argc", h.argc() == 1001, "argc=" + h.argc());
      Addr argcCell = argcSeg.addr(0);
      Addr argvCell = argvSeg.addr(0);
      int s = ProgramArgv.fillArgv(fiber(), argcCell, argvCell, h);
      check("scale/fill", s == Abi.RETURN, "status=" + s);
      Addr table = argvCell.readAddrOff(0);
      boolean allOk = true;
      for (int i = 0; i < 1000; i++) {
        byte[] want = cstr("arg-" + i);
        if (!Arrays.equals(entryBytes(table, i + 1, want.length), want)) {
          allOk = false;
          break;
        }
      }
      check("scale/all-entries", allOk, "mismatch inside the 1000-arg table");
      check("scale/null-end", table.readAddrOff(1001).eq(Addr.nullAddr()), "end is not NULL");
    }
  }

  private static void bigArg() {
    String big = "x".repeat(64 * 1024);
    try (ProgramArgv h = ProgramArgv.capture("big-prog", List.of(big));
        NativeSegment argvSeg = new NativeSegment(8)) {
      Addr argvCell = argvSeg.addr(0);
      int s = ProgramArgv.fillArgv(fiber(), null, argvCell, h);
      check("big/fill", s == Abi.RETURN, "status=" + s);
      byte[] want = cstr(big);
      byte[] got = entryBytes(argvCell.readAddrOff(0), 1, want.length);
      check("big/length", got.length == 64 * 1024 + 1, "len=" + got.length);
      check("big/nul-end", got[got.length - 1] == 0, "last=" + got[got.length - 1]);
      check("big/bytes", Arrays.equals(got, want), "64KiB payload mismatch");
    }
  }

  private static void closeRefusals() {
    ProgramArgv h = ProgramArgv.capture("p", List.of("a"));
    h.close();
    h.close(); // idempotent: the second close is silent
    check("close/idempotent", true, "");
    try (NativeSegment argcSeg = new NativeSegment(4);
        NativeSegment argvSeg = new NativeSegment(8)) {
      Fiber f = fiber();
      int s = ProgramArgv.fillArgv(f, argcSeg.addr(0), argvSeg.addr(0), h);
      expectFault("close/fill-refuses", f, s, "closed");
    }
    expectRefused("close/argc-refuses", h::argc, "ProgramArgv.argc", "closed");
  }

  private static void voidResultDiscipline() {
    try (ProgramArgv h = ProgramArgv.capture("p", List.of());
        NativeSegment argcSeg = new NativeSegment(4);
        NativeSegment argvSeg = new NativeSegment(8)) {
      Fiber f = fiber();
      for (int i = 0; i < f.r.length; i++) {
        f.r[i] = new Object();
      }
      int s = ProgramArgv.fillArgv(f, argcSeg.addr(0), argvSeg.addr(0), h);
      boolean lanesClear = true;
      for (int i = 0; i < f.r.length; i++) {
        if (f.r[i] != null) {
          lanesClear = false;
          break;
        }
      }
      check("void/return-and-lanes-cleared", s == Abi.RETURN && lanesClear,
          "status=" + s + " lanesClear=" + lanesClear);
    }
  }

  private static void invalidCells() {
    try (ProgramArgv h = ProgramArgv.capture("p", List.of("a"));
        NativeSegment argcSeg = new NativeSegment(4);
        NativeSegment argvSeg = new NativeSegment(8);
        NativeSegment small2 = new NativeSegment(2);
        NativeSegment small4 = new NativeSegment(4)) {
      Addr argcCell = argcSeg.addr(0);
      Addr argvCell = argvSeg.addr(0);
      // Null holder.
      Fiber f0 = fiber();
      expectFault("invalid/null-holder",
          f0, ProgramArgv.fillArgv(f0, argcCell, argvCell, null), "null ProgramArgv holder");
      // Non-Addr carriers.
      Fiber f1 = fiber();
      expectFault("invalid/argc-nonaddr",
          f1, ProgramArgv.fillArgv(f1, "not-an-addr", argvCell, h), "java.lang.String");
      Fiber f2 = fiber();
      expectFault("invalid/argv-nonaddr",
          f2, ProgramArgv.fillArgv(f2, argcCell, new Object(), h), "argv cell");
      // Wrong profiles.
      Fiber f3 = fiber();
      expectFault("invalid/argc-static",
          f3, ProgramArgv.fillArgv(f3, Addr.staticBytes(new byte[] {1, 2, 3, 4, 0}), argvCell, h),
          "STATIC");
      Fiber f4 = fiber();
      expectFault("invalid/argv-pure-nonzero",
          f4, ProgramArgv.fillArgv(f4, argcCell, Addr.pure(1234L), h), "PURE");
      // Short spans.
      Fiber f5 = fiber();
      expectFault("invalid/argc-short",
          f5, ProgramArgv.fillArgv(f5, small2.addr(0), argvCell, h), "span");
      Fiber f6 = fiber();
      expectFault("invalid/argv-short",
          f6, ProgramArgv.fillArgv(f6, argcCell, small4.addr(0), h), "span");
      // Read-only storage.
      Addr ro = NativeSegment.readOnlyBytes(new byte[8]).addr(0);
      Fiber f7 = fiber();
      expectFault("invalid/argv-readonly",
          f7, ProgramArgv.fillArgv(f7, argcCell, ro, h), "read-only");
      // No partial effect: a bad argv cell leaves a good argc cell untouched.
      argcSeg.setInt(0, 0x12345678);
      Fiber f8 = fiber();
      int s = ProgramArgv.fillArgv(f8, argcCell, "bad", h);
      check("invalid/no-partial-effect",
          s == Abi.FAULT && argcSeg.getInt(0) == 0x12345678,
          "status=" + s + " argc=0x" + Integer.toHexString(argcSeg.getInt(0)));
    }
    // Closed-owner cell (address taken while open, cell filled after close).
    try (ProgramArgv h = ProgramArgv.capture("p", List.of("a"));
        NativeSegment argvSeg = new NativeSegment(8)) {
      NativeSegment doomed = new NativeSegment(4);
      Addr doomedCell = doomed.addr(0);
      doomed.close();
      Fiber f = fiber();
      expectFault("invalid/argc-closed-owner",
          f, ProgramArgv.fillArgv(f, doomedCell, argvSeg.addr(0), h), "closed or missing");
    }
  }

  private static void nullFiber() {
    try (ProgramArgv h = ProgramArgv.capture("p", List.of("a"))) {
      expectRefused("invalid/null-fiber",
          () -> ProgramArgv.fillArgv(null, null, null, h), "getProgArgv", "null fiber");
    }
  }

  private static int run() {
    argcIncludesArgv0();
    tableLayout();
    nullCombos();
    captureRejections();
    scale();
    bigArg();
    closeRefusals();
    voidResultDiscipline();
    invalidCells();
    nullFiber();
    System.out.println("checks=" + CHECKS + " failures=" + FAILURES.size());
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
