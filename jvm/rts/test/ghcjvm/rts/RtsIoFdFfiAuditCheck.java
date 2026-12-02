// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.channels.FileChannel;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.util.ArrayList;
import java.util.List;

/**
 * Checks for the rts-io-fd-ffi-audit lane repairs (Goal 0028 fd/FFI edge):
 * the {@code UnsafeFfiFastPath} duplicate-{@code Note} repair and the
 * {@code DeviceWorker} fail-closed null guards, plus the surrounding
 * fail-closed gates they sit beside.
 *
 * <p>Standalone harness: deterministic, no fixtures, no network. Uses one
 * scratch temp file for the positive worker-write/seekable legs and deletes
 * it afterwards. No arguments runs every check and exits 1 on any failure,
 * printing one {@code ok}/{@code FAIL} line per check plus a summary.
 */
public final class RtsIoFdFfiAuditCheck {
  private RtsIoFdFfiAuditCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static int passed = 0;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    } else {
      passed++;
    }
  }

  public static void main(String[] argv) {
    if (argv.length != 0) {
      System.err.println("usage: RtsIoFdFfiAuditCheck");
      System.exit(2);
      return;
    }
    workerNullGuards();
    workerPositive();
    fastPathGates();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println(
        "rts-io-fd-ffi-audit ok passed=" + passed
            + " refused=4 failures=" + FAILURES.size());
  }

  /**
   * Negative (-): null lane/channel/bytes refuse at the call site with a
   * named refusal, never as a bare worker-thread {@code NullPointerException}.
   */
  private static void workerNullGuards() {
    try (FileChannel ch = FileChannel.open(
        Files.createTempFile("rts-io-fd-ffi-audit", ".bin"),
        StandardOpenOption.READ, StandardOpenOption.WRITE)) {
      boolean laneRefused = false;
      try {
        DeviceWorker.write(null, ch, new byte[] {1});
      } catch (IllegalArgumentException e) {
        laneRefused = "lane".equals(e.getMessage());
      } catch (Throwable t) {
        laneRefused = false;
      }
      check("neg: worker write null lane refuses named", laneRefused, "no IAE(lane)");

      check("neg: worker write null channel refuses REFUSED",
          refused(() -> DeviceWorker.write(DeviceWorker.Lane.OUT, null, new byte[] {1})),
          "no REFUSED");
      check("neg: worker write null bytes refuses REFUSED",
          refused(() -> DeviceWorker.write(DeviceWorker.Lane.OUT, ch, null)),
          "no REFUSED");
      check("neg: worker seekable null channel refuses REFUSED",
          refused(() -> DeviceWorker.seekable(null)), "no REFUSED");
    } catch (Throwable t) {
      check("neg: worker null-guard harness", false, String.valueOf(t));
    }
  }

  private static boolean refused(Throwing run) {
    try {
      run.run();
    } catch (IllegalStateException e) {
      return e.getMessage() != null && e.getMessage().startsWith("REFUSED:");
    } catch (Throwable t) {
      return false;
    }
    return false;
  }

  private interface Throwing {
    void run() throws Throwable;
  }

  /**
   * Positive (+): a real temp-file channel write through the OUT lane lands
   * every byte, and the seekable probe answers true on the file.
   */
  private static void workerPositive() {
    Path tmp = null;
    try {
      tmp = Files.createTempFile("rts-io-fd-ffi-audit", ".bin");
      byte[] bytes = new byte[] {'h', 's', '-', 'i', 'o'};
      try (FileChannel ch = FileChannel.open(
          tmp, StandardOpenOption.READ, StandardOpenOption.WRITE)) {
        DeviceWorker.WriteOutcome out =
            DeviceWorker.write(DeviceWorker.Lane.OUT, ch, bytes);
        check("pos: worker write accepts full count",
            out.failure() == null && out.written() == bytes.length,
            "written=" + out.written() + " failure=" + out.failure());
        check("pos: worker seekable true on file", DeviceWorker.seekable(ch), "false");
      }
      byte[] back = Files.readAllBytes(tmp);
      boolean same = back.length == 5
          && back[0] == 'h' && back[1] == 's' && back[2] == '-'
          && back[3] == 'i' && back[4] == 'o';
      check("pos: worker write bytes land verbatim", same, "len=" + back.length);
    } catch (Throwable t) {
      check("pos: worker positive harness", false, String.valueOf(t));
    } finally {
      if (tmp != null) {
        try {
          Files.deleteIfExists(tmp);
        } catch (Throwable ignored) {
          // Best effort only.
        }
      }
    }
  }

  /**
   * Regression + positive: the fail-closed eligibility gate never admits a
   * malformed site (nulls, non-unsafe safety, dynamic/wrapper shapes,
   * unknown symbols, mismatched signatures) and answers deterministically
   * without throwing.
   */
  private static void fastPathGates() {
    check("reg: eligibility null symbol refuses",
        !UnsafeFfiFastPath.isUnsafeFastEligible(null, "int32->int32", "unsafe", false, false),
        "admitted");
    check("reg: eligibility null sig refuses",
        !UnsafeFfiFastPath.isUnsafeFastEligible("abs", null, "unsafe", false, false),
        "admitted");
    check("reg: eligibility null safety refuses",
        !UnsafeFfiFastPath.isUnsafeFastEligible("abs", "int32->int32", null, false, false),
        "admitted");
    check("reg: eligibility safe lowers to plan path",
        !UnsafeFfiFastPath.isUnsafeFastEligible("abs", "int32->int32", "safe", false, false),
        "admitted");
    check("reg: eligibility interruptible lowers to plan path",
        !UnsafeFfiFastPath.isUnsafeFastEligible(
            "abs", "int32->int32", "interruptible", false, false),
        "admitted");
    check("reg: eligibility dynamic shape refuses",
        !UnsafeFfiFastPath.isUnsafeFastEligible("abs", "int32->int32", "unsafe", true, false),
        "admitted");
    check("reg: eligibility wrapper shape refuses",
        !UnsafeFfiFastPath.isUnsafeFastEligible("abs", "int32->int32", "unsafe", false, true),
        "admitted");
    check("reg: eligibility unknown symbol refuses",
        !UnsafeFfiFastPath.isUnsafeFastEligible(
            "no_such_leaf_xyz", "int32->int32", "unsafe", false, false),
        "admitted");
    check("reg: eligibility mismatched sig refuses",
        !UnsafeFfiFastPath.isUnsafeFastEligible("abs", "int64->int64", "unsafe", false, false),
        "admitted");
    check("pos: unknown symbol has no prebound handle",
        UnsafeFfiFastPath.preboundHandle("no_such_leaf_xyz") == null
            && UnsafeFfiFastPath.preboundType("no_such_leaf_xyz") == null,
        "non-null handle");
  }
}
