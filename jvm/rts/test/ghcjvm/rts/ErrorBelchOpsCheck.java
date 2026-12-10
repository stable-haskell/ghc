// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HexFormat;
import java.util.List;
import java.util.concurrent.TimeUnit;

/**
 * Focused acceptance for {@link ErrorBelchOps} (Goal 0028): pure-seam
 * exactness ({@code formatMessage}, {@code programNameOf}, {@code
 * readCString}), the format gate (w272-px3 %d/%lld/%x/%p), refusals, and
 * owned-child end-to-end emission with byte-exact redirected-stderr
 * files.
 *
 * <p>In-process calls cover only refusals (which throw before any byte is
 * emitted) and the pure seams; every emission runs in an owned child JVM
 * ({@code --child} mode below) so this check's own stderr stays clean.
 * The child is spawned argv-style on the running (pinned) {@code java}
 * with {@code --enable-native-access=ALL-UNNAMED}, a 60-second timeout
 * with forced destroy, stdout piped, and stderr redirected to a temp
 * file that is asserted byte-exact (the file plays the role of shell
 * {@code 2>file} plus {@code pipefail}: a nonzero exit or a byte
 * mismatch fails loudly with both streams quoted). Like the other FFM
 * checks, this check itself must run with {@code
 * --enable-native-access=ALL-UNNAMED}.
 *
 * <p>Child protocol: {@code --child <fiberspec> <call>...} where {@code
 * fiberspec} is {@code sched:<name>}, {@code sched-null}, {@code
 * sched-empty}, {@code nosched}, or {@code nullfiber}, and each call is
 * {@code <Fkind>:<Fhex>,<Mkind>:<Mhex>} with kinds {@code S} (static),
 * {@code M} (mutable native), {@code R} (read-only native). The child
 * closes every native carrier right after its call, so a leaked span
 * lease fails the child at close time. Stdout carries one {@code
 * MARKER-<i>}, {@code REFUSED-<i>}, or {@code WRONG-<i>} line per call
 * plus a final {@code CHILD-DONE <n>} line; the exit is 0 unless a call
 * threw an unexpected throwable.
 */
public final class ErrorBelchOpsCheck {
  private ErrorBelchOpsCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static void expectBytes(String name, byte[] actual, byte[] expected) {
    check(name, Arrays.equals(actual, expected),
        "actual=" + HexFormat.of().formatHex(actual)
            + " expected=" + HexFormat.of().formatHex(expected));
  }

  private static void expectRefused(Runnable r, String name) {
    try {
      r.run();
      check(name, false, "accepted");
    } catch (IllegalStateException e) {
      check(name, e.getMessage() != null && e.getMessage().contains("REFUSED"),
          String.valueOf(e.getMessage()));
    } catch (Throwable t) {
      check(name, false, "wrong throwable: " + t);
    }
  }

  /** Runs every section; returns the failure count. Callable from {@link SelfCheck}. */
  public static int run() {
    FAILURES.clear();
    System.out.println("ebelch-jdk " + System.getProperty("java.home")
        + " " + System.getProperty("java.version"));
    try {
      formatMessage();
    } catch (Throwable t) {
      check("ebelch-format-ran", false, t.toString());
    }
    try {
      programName();
    } catch (Throwable t) {
      check("ebelch-progname-ran", false, t.toString());
    }
    try {
      readStatic();
    } catch (Throwable t) {
      check("ebelch-static-ran", false, t.toString());
    }
    try {
      readNative();
    } catch (Throwable t) {
      check("ebelch-native-ran", false, t.toString());
    }
    try {
      fmtGate();
    } catch (Throwable t) {
      check("ebelch-fmtgate-ran", false, t.toString());
    }
    try {
      childEndToEnd();
    } catch (Throwable t) {
      check("ebelch-child-ran", false, t.toString());
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    if (args.length > 0 && "--child".equals(args[0])) {
      childMain(Arrays.copyOfRange(args, 1, args.length));
      return;
    }
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  // ================================================================ helpers

  private static Fiber bareFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, false);
  }

  private static Fiber scheduledFiber(String programName) {
    Scheduler s = new Scheduler(1);
    s.programName = programName;
    Fiber f = bareFiber();
    f.scheduler = s;
    return f;
  }

  private static Addr s(byte[] payload) {
    return Addr.staticBytes(payload);
  }

  private static byte[] utf8(String text) {
    return text.getBytes(StandardCharsets.UTF_8);
  }

  private static byte[] nul(byte[] raw) {
    byte[] out = Arrays.copyOf(raw, raw.length + 1);
    out[raw.length] = 0;
    return out;
  }

  private static byte[] nul(String text) {
    return nul(utf8(text));
  }

  private static NativeSegment nativeOf(byte[] bytes) {
    NativeSegment seg = new NativeSegment(Math.max(bytes.length, 1));
    for (int i = 0; i < bytes.length; i++) {
      seg.setByte(i, bytes[i]);
    }
    for (int i = bytes.length; i < seg.byteSize(); i++) {
      seg.setByte(i, (byte) 0);
    }
    return seg;
  }

  private static final byte[] FMT_OK = nul("%s");

  // ========================================================== formatMessage

  private static void formatMessage() {
    expectBytes("ebelch-fmt-empty",
        ErrorBelchOps.formatMessage(new byte[0]), new byte[] {'\n'});
    expectBytes("ebelch-fmt-plain",
        ErrorBelchOps.formatMessage(utf8("hi")), utf8("hi\n"));
    // The single LF is unconditional, matching the native hook: a message
    // that already ends with LF emits two trailing LFs.
    expectBytes("ebelch-fmt-already-lf",
        ErrorBelchOps.formatMessage(utf8("done\n")), utf8("done\n\n"));
    expectBytes("ebelch-fmt-prefix",
        ErrorBelchOps.formatMessage("prog", utf8("m")), utf8("prog: m\n"));
    expectBytes("ebelch-fmt-null-name-omits",
        ErrorBelchOps.formatMessage(null, utf8("m")), utf8("m\n"));
    expectBytes("ebelch-fmt-empty-name-omits",
        ErrorBelchOps.formatMessage("", utf8("m")), utf8("m\n"));
    // Only the Java-String program name is encoded (UTF-8 bridge); the
    // message bytes below stay raw.
    expectBytes("ebelch-fmt-utf8-name",
        ErrorBelchOps.formatMessage("pr\u00f8", new byte[] {(byte) 0xFF, 0x41}),
        new byte[] {(byte) 'p', (byte) 'r', (byte) 0xC3, (byte) 0xB8,
            (byte) ':', (byte) ' ', (byte) 0xFF, (byte) 0x41, (byte) '\n'});
    expectRefused(() -> ErrorBelchOps.formatMessage(null), "ebelch-fmt-null-msg-refused");
    expectRefused(
        () -> ErrorBelchOps.formatMessage("p", null), "ebelch-fmt-null-msg2-refused");
  }

  // ========================================================== programNameOf

  private static void programName() {
    check("ebelch-pn-null-fiber", ErrorBelchOps.programNameOf(null) == null, "must omit");
    check("ebelch-pn-null-scheduler",
        ErrorBelchOps.programNameOf(bareFiber()) == null, "must omit");
    check("ebelch-pn-null-name",
        ErrorBelchOps.programNameOf(scheduledFiber(null)) == null, "must omit");
    check("ebelch-pn-empty-name",
        ErrorBelchOps.programNameOf(scheduledFiber("")) == null, "must omit");
    check("ebelch-pn-value",
        "ebelch".equals(ErrorBelchOps.programNameOf(scheduledFiber("ebelch"))), "must read");
  }

  // ============================================================ readCString

  private static void readStatic() {
    expectBytes("ebelch-cstr-static-plain",
        ErrorBelchOps.readCString(s(nul("hi")), "message"), utf8("hi"));
    expectBytes("ebelch-cstr-static-empty",
        ErrorBelchOps.readCString(s(new byte[] {0}), "message"), new byte[0]);
    expectBytes("ebelch-cstr-static-embedded",
        ErrorBelchOps.readCString(s(new byte[] {'a', 'b', 0, 'c', 'd', 0}), "message"),
        new byte[] {'a', 'b'});
    // Raw passthrough: bytes above 0x7F are never decoded.
    expectBytes("ebelch-cstr-static-highbytes",
        ErrorBelchOps.readCString(s(new byte[] {(byte) 0xFF, (byte) 0x80, 0x41, 0}), "message"),
        new byte[] {(byte) 0xFF, (byte) 0x80, 0x41});
    expectRefused(() -> ErrorBelchOps.readCString(s(utf8("abc")), "message"),
        "ebelch-cstr-static-unterm-refused");
    expectRefused(() -> ErrorBelchOps.readCString(s(new byte[0]), "message"),
        "ebelch-cstr-static-empty-payload-refused");
    // The token offset is honoured: plusAddr# reads the suffix.
    expectBytes("ebelch-cstr-static-suffix",
        ErrorBelchOps.readCString(s(nul("hi")).plus(1), "message"), utf8("i"));
    // A token at exactly the payload end leaves no observable byte: the
    // synthesized terminator at len is not accepted, so this refuses.
    expectRefused(() -> ErrorBelchOps.readCString(s(nul("hi")).plus(3), "message"),
        "ebelch-cstr-static-token-end-refused");
    expectRefused(() -> ErrorBelchOps.readCString(s(nul("hi")).plus(4), "message"),
        "ebelch-cstr-static-token-past-end-refused");
    expectRefused(() -> ErrorBelchOps.readCString(s(nul("hi")).plus(-1), "message"),
        "ebelch-cstr-static-token-negative-refused");
  }

  private static void readNative() {
    try (NativeSegment seg = nativeOf(nul("ok"))) {
      expectBytes("ebelch-cstr-mutable-plain",
          ErrorBelchOps.readCString(seg.addr(0), "message"), utf8("ok"));
      check("ebelch-cstr-mutable-lease-released",
          NativeOpLease.leasedCount(seg) == 0,
          "pins=" + NativeOpLease.leasedCount(seg));
    }
    try (NativeSegment seg = nativeOf(new byte[] {'a', 'b', 0, 'c', 0})) {
      expectBytes("ebelch-cstr-mutable-embedded",
          ErrorBelchOps.readCString(seg.addr(0), "message"), new byte[] {'a', 'b'});
    }
    try (NativeSegment seg = nativeOf(new byte[] {0})) {
      expectBytes("ebelch-cstr-mutable-empty",
          ErrorBelchOps.readCString(seg.addr(0), "message"), new byte[0]);
    }
    try (NativeSegment seg = nativeOf(nul("hi"))) {
      expectBytes("ebelch-cstr-mutable-suffix",
          ErrorBelchOps.readCString(seg.addr(1), "message"), utf8("i"));
    }
    try (NativeSegment seg = nativeOf(utf8("abc"))) {
      expectRefused(() -> ErrorBelchOps.readCString(seg.addr(0), "message"),
          "ebelch-cstr-mutable-unterm-refused");
      check("ebelch-cstr-mutable-lease-released-after-refusal",
          NativeOpLease.leasedCount(seg) == 0,
          "pins=" + NativeOpLease.leasedCount(seg));
    }
    try (NativeSegment seg = nativeOf(nul("hi"))) {
      expectRefused(() -> ErrorBelchOps.readCString(seg.addr(3), "message"),
          "ebelch-cstr-mutable-token-end-refused");
    }
    // The address is cut before close: use-after-close must refuse in the
    // belch leg (a post-close addr() would fail in NativeSegment itself).
    NativeSegment doomed = nativeOf(nul("gone"));
    Addr gone = doomed.addr(0);
    doomed.close();
    expectRefused(() -> ErrorBelchOps.readCString(gone, "message"),
        "ebelch-cstr-mutable-closed-refused");
    Addr ro = NativeSegment.readOnlyCString(nul("ro")).addr(0);
    expectBytes("ebelch-cstr-readonly-plain",
        ErrorBelchOps.readCString(ro, "message"), utf8("ro"));
    Addr roUnterm = NativeSegment.readOnlyCString(utf8("abc")).addr(0);
    expectRefused(() -> ErrorBelchOps.readCString(roUnterm, "message"),
        "ebelch-cstr-readonly-unterm-refused");
    expectRefused(() -> ErrorBelchOps.readCString(Addr.pure(7), "message"),
        "ebelch-cstr-pure-refused");
    expectRefused(() -> ErrorBelchOps.readCString(Addr.nullAddr(), "message"),
        "ebelch-cstr-nulladdr-refused");
    expectRefused(() -> ErrorBelchOps.readCString(null, "format"),
        "ebelch-cstr-null-refused");
    expectRefused(() -> ErrorBelchOps.readCString("fmt", "format"),
        "ebelch-cstr-string-refused");
    expectRefused(() -> ErrorBelchOps.readCString(new byte[] {'%', 's', 0}, "format"),
        "ebelch-cstr-bytes-refused");
  }

  // ================================================================ fmt gate

  private static void fmtGate() {
    Fiber f = bareFiber();
    Addr msg = s(nul("m"));
    // w272-px3 regression: "%d" (2564) is a real GHC format, not a refusal.
    // Positives go through the pure expandFormat seam (no fd-2 emission).
    expectBytes("ebelch-fmt-pctd-cstring",
        ErrorBelchOps.expandFormat(utf8("%d"), s(nul("42"))), utf8("42"));
    expectBytes("ebelch-fmt-pctd-pure",
        ErrorBelchOps.expandFormat(utf8("%d"), Addr.pure(42)), utf8("42"));
    expectBytes("ebelch-fmt-pctlld",
        ErrorBelchOps.expandFormat(utf8("%lld"), Addr.pure(-5000000000L)),
        utf8("-5000000000"));
    expectBytes("ebelch-fmt-pctu",
        ErrorBelchOps.expandFormat(utf8("%u"), Addr.pure(-1L)), utf8("4294967295"));
    expectBytes("ebelch-fmt-pctx",
        ErrorBelchOps.expandFormat(utf8("%x"), Addr.pure(255)), utf8("ff"));
    expectBytes("ebelch-fmt-pctp",
        ErrorBelchOps.expandFormat(utf8("%p"), Addr.pure(0xabcL)), utf8("0xabc"));
    expectBytes("ebelch-fmt-wrapped",
        ErrorBelchOps.expandFormat(utf8("x%sz"), msg), utf8("xmz"));
    expectBytes("ebelch-fmt-trailing-lf",
        ErrorBelchOps.expandFormat(utf8("%s\n"), s(nul("hi"))), utf8("hi\n"));
    expectBytes("ebelch-fmt-percent-literal",
        ErrorBelchOps.expandFormat(utf8("%% %s"), msg), utf8("% m"));
    expectBytes("ebelch-fmt-literal-only",
        ErrorBelchOps.expandFormat(utf8("plain"), s(new byte[] {0})), utf8("plain"));
    expectRefused(() -> ErrorBelchOps.errorBelch2(f, s(nul("%d")), msg),
        "ebelch-fmtgate-pctd-nonnumeric-refused");
    expectRefused(() -> ErrorBelchOps.errorBelch2(f, s(nul("%q")), msg),
        "ebelch-fmtgate-unknown-refused");
    expectRefused(() -> ErrorBelchOps.errorBelch2(f, s(nul("%")), msg),
        "ebelch-fmtgate-dangling-refused");
    expectRefused(() -> ErrorBelchOps.errorBelch2(f, s(nul("%d")), null),
        "ebelch-fmtgate-pctd-nullmsg-refused");
    expectRefused(() -> ErrorBelchOps.errorBelch2(f, s(new byte[] {0}), msg),
        "ebelch-fmtgate-empty-refused");
    expectRefused(() -> ErrorBelchOps.errorBelch2(f, s(nul("%s%s")), msg),
        "ebelch-fmtgate-doubled-refused");
    expectRefused(() -> ErrorBelchOps.errorBelch2(f, s(utf8("%s")), msg),
        "ebelch-fmtgate-unterm-refused");
    Addr fmt = s(FMT_OK);
    expectRefused(() -> ErrorBelchOps.errorBelch2(f, fmt, null),
        "ebelch-fmtgate-msg-null-refused");
    expectRefused(() -> ErrorBelchOps.errorBelch2(f, fmt, Addr.pure(3)),
        "ebelch-fmtgate-msg-pure-refused");
    expectRefused(() -> ErrorBelchOps.errorBelch2(f, fmt, s(utf8("abc"))),
        "ebelch-fmtgate-msg-unterm-refused");
    expectRefused(() -> ErrorBelchOps.errorBelch2(f, null, msg),
        "ebelch-fmtgate-fmt-null-refused");
    // Every probe above throws before any byte is emitted, so this section
    // leaves stderr clean. Null-fiber/null-scheduler emission (prefix
    // omitted, body still written) is pinned byte-exact by the owned-child
    // runs below instead of here.
  }

  // ======================================================= owned-child e2e

  private record ChildRun(int rc, List<String> stdout, byte[] stderr) {}

  private static String hex(byte[] bytes) {
    return HexFormat.of().formatHex(bytes);
  }

  private static byte[] concat(byte[]... parts) {
    int len = 0;
    for (byte[] p : parts) {
      len += p.length;
    }
    byte[] out = new byte[len];
    int at = 0;
    for (byte[] p : parts) {
      System.arraycopy(p, 0, out, at, p.length);
      at += p.length;
    }
    return out;
  }

  private static void childEndToEnd() {
    String f = "S:" + hex(FMT_OK);
    // Prefixed run: plain, percent-literal, and non-ASCII raw bytes.
    byte[] nonAscii = new byte[] {'c', 'a', 'f', (byte) 0xC3, (byte) 0xA9,
        ' ', (byte) 0xFF, (byte) 0x80, 0};
    runChild("ebelch-child-prefixed", "sched:ebelch",
        List.of(f + ",S:" + hex(nul("plain message")),
            f + ",S:" + hex(nul("100% literal %s %d %n %% done")),
            f + ",S:" + hex(nonAscii)),
        List.of("MARKER-0", "MARKER-1", "MARKER-2", "CHILD-DONE 3"),
        concat(utf8("ebelch: plain message\n"),
            utf8("ebelch: 100% literal %s %d %n %% done\n"),
            utf8("ebelch: caf"), new byte[] {(byte) 0xC3, (byte) 0xA9},
            utf8(" "), new byte[] {(byte) 0xFF, (byte) 0x80}, utf8("\n")));
    // Unprefixed run (empty program name): empty body, already-LF body.
    runChild("ebelch-child-noprefix", "sched-empty",
        List.of(f + ",S:" + hex(new byte[] {0}), f + ",S:" + hex(nul("done\n"))),
        List.of("MARKER-0", "MARKER-1", "CHILD-DONE 2"),
        utf8("\ndone\n\n"));
    // Carrier run: mutable native, read-only native, embedded-NUL static.
    runChild("ebelch-child-carriers", "sched:p",
        List.of(f + ",M:" + hex(nul("mut")), f + ",R:" + hex(nul("ro")),
            f + ",S:" + hex(new byte[] {'a', 'b', 0, 'c', 'd', 0})),
        List.of("MARKER-0", "MARKER-1", "MARKER-2", "CHILD-DONE 3"),
        utf8("p: mut\np: ro\np: ab\n"));
    // w272-px3: real GHC formats emit cleanly (%d/%lld numeric text,
    // %x/%p hex text, trailing-LF %s); the unconditional LF still follows.
    runChild("ebelch-child-formats", "sched:p",
        List.of("S:" + hex(nul("%d")) + ",S:" + hex(nul("42")),
            "S:" + hex(nul("%lld")) + ",S:" + hex(nul("5000000000")),
            "S:" + hex(nul("%x")) + ",S:" + hex(nul("0xff")),
            "S:" + hex(nul("%p")) + ",S:" + hex(nul("0xabc")),
            "S:" + hex(nul("%s\n")) + ",S:" + hex(nul("trail"))),
        List.of("MARKER-0", "MARKER-1", "MARKER-2", "MARKER-3", "MARKER-4",
            "CHILD-DONE 5"),
        utf8("p: 42\np: 5000000000\np: ff\np: 0xabc\np: trail\n\n"));
    // Refusal-before-emission: a non-numeric message for %d still refuses,
    // writes nothing, the good call still emits, and the child exits 0.
    runChild("ebelch-child-refusal-clean", "sched:p",
        List.of("S:" + hex(nul("%d")) + ",S:" + hex(nul("bad")),
            f + ",S:" + hex(nul("good"))),
        List.of("REFUSED-0 REFUSED: errorBelch2 message \"bad\""
            + " is not a numeric argument for %d",
            "MARKER-1", "CHILD-DONE 2"),
        utf8("p: good\n"));
    // Missing prefix metadata degrades to omission, never to refusal.
    runChild("ebelch-child-nullfiber", "nullfiber",
        List.of(f + ",S:" + hex(nul("solo"))),
        List.of("MARKER-0", "CHILD-DONE 1"), utf8("solo\n"));
    runChild("ebelch-child-nosched", "nosched",
        List.of(f + ",S:" + hex(nul("bare"))),
        List.of("MARKER-0", "CHILD-DONE 1"), utf8("bare\n"));
    runChild("ebelch-child-nullname", "sched-null",
        List.of(f + ",S:" + hex(nul("noname"))),
        List.of("MARKER-0", "CHILD-DONE 1"), utf8("noname\n"));
  }

  private static void runChild(String name, String fiberspec, List<String> calls,
      List<String> expectedStdout, byte[] expectedStderr) {
    try {
      ChildRun r = runChildOnce(fiberspec, calls);
      check(name + "-rc", r.rc() == 0, "rc=" + r.rc() + " out=" + r.stdout());
      check(name + "-stdout", r.stdout().equals(expectedStdout), "out=" + r.stdout());
      check(name + "-stderr", Arrays.equals(r.stderr(), expectedStderr),
          "stderr=" + hex(r.stderr()) + " expected=" + hex(expectedStderr));
    } catch (Throwable t) {
      check(name + "-ran", false, t.toString());
    }
  }

  private static ChildRun runChildOnce(String fiberspec, List<String> calls) throws Exception {
    String javaBin = System.getProperty("java.home") + "/bin/java";
    String cp = System.getProperty("java.class.path");
    Path errFile = Files.createTempFile("ebelch-", ".stderr");
    try {
      List<String> cmd = new ArrayList<>();
      cmd.add(javaBin);
      cmd.add("--enable-native-access=ALL-UNNAMED");
      cmd.add("-cp");
      cmd.add(cp);
      cmd.add("ghcjvm.rts.ErrorBelchOpsCheck");
      cmd.add("--child");
      cmd.add(fiberspec);
      cmd.addAll(calls);
      Process p = new ProcessBuilder(cmd).redirectError(errFile.toFile()).start();
      boolean exited = p.waitFor(60, TimeUnit.SECONDS);
      if (!exited) {
        p.destroyForcibly();
        throw new IllegalStateException("child timed out after 60s: " + fiberspec);
      }
      byte[] out = p.getInputStream().readAllBytes();
      byte[] err = Files.readAllBytes(errFile);
      List<String> lines =
          new ArrayList<>(Arrays.asList(new String(out, StandardCharsets.UTF_8).split("\n")));
      return new ChildRun(p.exitValue(), lines, err);
    } finally {
      Files.deleteIfExists(errFile);
    }
  }

  // ============================================================ child probe

  private static void childMain(String[] args) {
    int wrong = 0;
    int n = 0;
    StringBuilder sb = new StringBuilder();
    try {
      if (args.length < 1) {
        throw new IllegalArgumentException("child needs a fiberspec");
      }
      Fiber f = childFiber(args[0]);
      for (int i = 1; i < args.length; i++) {
        List<NativeSegment> opened = new ArrayList<>();
        try {
          String[] parts = args[i].split(",", -1);
          if (parts.length != 2) {
            throw new IllegalArgumentException("bad call: " + args[i]);
          }
          Addr fmt = childAddr(parts[0], opened);
          Addr msg = childAddr(parts[1], opened);
          try {
            ErrorBelchOps.errorBelch2(f, fmt, msg);
            sb.append("MARKER-").append(n).append('\n');
          } catch (IllegalStateException e) {
            sb.append("REFUSED-").append(n).append(' ').append(e.getMessage()).append('\n');
          }
        } catch (Throwable t) {
          sb.append("WRONG-").append(n).append(' ').append(t).append('\n');
          wrong++;
        }
        try {
          for (NativeSegment seg : opened) {
            seg.close();
          }
        } catch (Throwable t) {
          // A leaked span lease fails the close here, loudly.
          sb.append("WRONG-").append(n).append(" close: ").append(t).append('\n');
          wrong++;
        }
        n++;
      }
    } catch (Throwable t) {
      sb.append("WRONG-args ").append(t).append('\n');
      wrong++;
    }
    sb.append("CHILD-DONE ").append(n).append('\n');
    System.out.print(sb);
    System.out.flush();
    if (wrong > 0) {
      System.exit(1);
    }
  }

  private static Fiber childFiber(String spec) {
    if ("nullfiber".equals(spec)) {
      return null;
    }
    if ("nosched".equals(spec)) {
      return bareFiber();
    }
    if ("sched-null".equals(spec)) {
      return scheduledFiber(null);
    }
    if ("sched-empty".equals(spec)) {
      return scheduledFiber("");
    }
    if (spec.startsWith("sched:")) {
      return scheduledFiber(spec.substring("sched:".length()));
    }
    throw new IllegalArgumentException("bad fiberspec: " + spec);
  }

  private static Addr childAddr(String spec, List<NativeSegment> opened) {
    int colon = spec.indexOf(':');
    if (colon != 1) {
      throw new IllegalArgumentException("bad carrier: " + spec);
    }
    byte[] bytes = HexFormat.of().parseHex(spec.substring(2));
    switch (spec.charAt(0)) {
      case 'S':
        return Addr.staticBytes(bytes);
      case 'M': {
        NativeSegment seg = nativeOf(bytes);
        opened.add(seg);
        return seg.addr(0);
      }
      case 'R':
        return NativeSegment.readOnlyCString(bytes).addr(0);
      default:
        throw new IllegalArgumentException("bad carrier kind: " + spec);
    }
  }
}
