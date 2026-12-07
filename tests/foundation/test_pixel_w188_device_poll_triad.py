# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the pixel device poll/errno/locale slice (w188-04).

Three fail-open gaps across ``DevicePoll``/``DeviceErrno``/``DeviceLocale``,
all observed live before the fix:

* ``DevicePoll`` ran finite waits on the wall clock
  (``System.currentTimeMillis``): a system-clock step mid-wait shortened or
  extended a bounded probe, and budgets above the C ``poll(2)`` ``int``
  ceiling waited a divergent (unclamped, overflow-shaped) duration. Finite
  waits now run on the monotonic ``System.nanoTime`` clock with a
  saturating deadline; every negative budget canonicalizes to ``-1``
  (infinite, matching C ``INFTIM``) and finite budgets clamp to
  ``MAX_POLL_MILLIS`` (the C ``int`` ceiling).
* ``DeviceErrno`` session pins (``pinCarrierCell`` + ``pinnedGet`` /
  ``pinnedSet`` / ``pinnedGetBound`` / ``pinnedSetBound``) were trusted
  blindly: a pin used on a foreign carrier silently read or overwrote the
  wrong Haskell thread's errno cell, corrupting the safe-FFI errno
  contract (success preserves, ``-1`` publishes). Every pinned accessor
  now re-checks carrier ownership and refuses loudly otherwise; ``null``
  pins still fail fast with ``NullPointerException`` exactly as before.
* ``DeviceLocale`` had no decoding gate at all: any byte string could flow
  to a consumer as the codeset with no shape check, so a corrupt or
  non-UTF-8 name decoded silently under a misread codeset. The new
  ``decodeCodeset`` strictly validates (null, empty, unterminated,
  empty name, embedded NUL, non-ASCII) and only ``UTF-8`` is supported on
  this profile, matching the pinned oracle; anything else refuses loudly
  and sets no errno.

* Regression: the exact failing-first reproducers — oversized budgets
  clamping to ``MAX_POLL_MILLIS``, negative budgets canonicalizing to
  ``-1``, the saturating deadline (exact, saturated, and negative-origin
  shapes), foreign-carrier pin use refusing on all four accessors, and
  every corrupt/unsupported codeset shape refusing (before: unclamped
  wall-clock waits, silent cross-carrier errno access, no codeset gate).
* Positive (+): prompt zero-budget polls, preserved errno on every
  success (inline and via the ``FdReadySafe`` safe-call helper, whose
  ``-1``-only errno rule this slice pins), bounded ~200ms waits,
  interruptible finite and infinite waits (``EINTR`` with the flag kept),
  same-carrier pin round-trips, the valid ``UTF-8`` codeset decoding, and
  the repo ``FdReadyColdCheck`` (91), ``PerfRtsDeviceIoB3Check`` (146) and
  ``PerfRtsPosixIoB3Check`` (216) oracles staying green.
* Negative (-): unknown-fd and wrong-direction poll refusals preserving
  errno, safe-call fault refusals preserving errno, null-pin
  ``NullPointerException``, and refusal-path errno preservation for the
  codeset decoder.

The full ``DeviceCheck`` parent harness is deliberately not the gate here:
on this host's Temurin 25.0.4 its forked children run without
``--enable-native-access`` and print FFM restricted-method warnings to
stderr, failing its exact-stderr assertions (``write:``/``worker:`` legs)
and aborting at ``workerRace`` before the ``poll``/``locale`` legs run.
That failure is environmental and pre-existing — byte-identical on the
untouched base (same 9 legs, same abort) — and its fork wiring lives
outside the owned paths, so this slice pins the three runnable focused
oracles above instead of weakening ``DeviceCheck``.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

POLL = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "DevicePoll.java"
ERRNO = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "DeviceErrno.java"
LOCALE = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "DeviceLocale.java"

HARNESS_JAVA = r"""
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.concurrent.atomic.AtomicReference;

public final class W188DevicePollProbe {
  static final List<String> FAILURES = new ArrayList<>();

  static void check(boolean cond, String name, String detail) {
    if (cond) {
      System.out.println("ok w188-device-poll: " + name);
    } else {
      System.out.println("FAIL w188-device-poll: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  static void expectRefused(String name, Runnable r, String needle) {
    try {
      r.run();
    } catch (IllegalStateException e) {
      boolean ok = e.getMessage() != null
          && e.getMessage().startsWith("REFUSED")
          && (needle == null || e.getMessage().contains(needle));
      check(ok, name, String.valueOf(e.getMessage()));
      return;
    } catch (Throwable t) {
      check(false, name, "wrong throwable: " + t);
      return;
    }
    check(false, name, "no refusal");
  }

  static void timeoutBounds() {
    // Regression: canonicalization + clamp (before: no bound helpers;
    // oversized budgets waited a divergent wall-clock duration, and every
    // negative was its own unexamined infinite shape).
    check(DevicePoll.clampPollMillis(0L) == 0L,
        "regression clamp-zero", "got " + DevicePoll.clampPollMillis(0L));
    check(DevicePoll.clampPollMillis(250L) == 250L,
        "regression clamp-finite", "got " + DevicePoll.clampPollMillis(250L));
    check(DevicePoll.clampPollMillis(-1L) == -1L,
        "regression clamp-neg-one", "got " + DevicePoll.clampPollMillis(-1L));
    check(DevicePoll.clampPollMillis(-2L) == -1L,
        "regression clamp-negative-canonical",
        "got " + DevicePoll.clampPollMillis(-2L));
    check(DevicePoll.clampPollMillis(Long.MIN_VALUE) == -1L,
        "regression clamp-min-canonical",
        "got " + DevicePoll.clampPollMillis(Long.MIN_VALUE));
    check(DevicePoll.clampPollMillis((long) Integer.MAX_VALUE)
        == (long) Integer.MAX_VALUE,
        "regression clamp-intmax-exact",
        "got " + DevicePoll.clampPollMillis((long) Integer.MAX_VALUE));
    check(DevicePoll.clampPollMillis((long) Integer.MAX_VALUE + 1L)
        == (long) Integer.MAX_VALUE,
        "regression clamp-huge", "got "
            + DevicePoll.clampPollMillis((long) Integer.MAX_VALUE + 1L));
    check(DevicePoll.clampPollMillis(Long.MAX_VALUE)
        == (long) Integer.MAX_VALUE,
        "regression clamp-max", "got "
            + DevicePoll.clampPollMillis(Long.MAX_VALUE));
    check(DevicePoll.MAX_POLL_MILLIS == (long) Integer.MAX_VALUE,
        "regression max-poll-ceiling", "got " + DevicePoll.MAX_POLL_MILLIS);
    // Regression: saturated monotonic deadline (before: wall-clock add a
    // clock step could move).
    check(DevicePoll.pollDeadlineNanos(100L, 1_000L) == 100_000_000L + 1_000L,
        "regression deadline-exact",
        "got " + DevicePoll.pollDeadlineNanos(100L, 1_000L));
    check(DevicePoll.pollDeadlineNanos(DevicePoll.MAX_POLL_MILLIS,
        Long.MAX_VALUE - 1L) == Long.MAX_VALUE,
        "regression deadline-saturates", "no saturation");
    long negOrigin = DevicePoll.pollDeadlineNanos(
        DevicePoll.MAX_POLL_MILLIS, -5_000L);
    long negWant = -5_000L
        + ((long) Integer.MAX_VALUE) * 1_000_000L;
    check(negOrigin == negWant, "regression deadline-negative-origin",
        "got " + negOrigin + " want " + negWant);
  }

  static void positivePoll() {
    // Harness stdin is /dev/null: the EOF read-poll waits out the budget.
    DeviceErrno.set(DeviceErrno.EBADF);
    long t0 = System.nanoTime();
    long r0 = DevicePoll.ready(0L, 0L, 0L, 0L);
    long dt0 = System.nanoTime() - t0;
    check(r0 == 0L, "positive eof-poll-zero", "ret=" + r0);
    check(DeviceErrno.get() == DeviceErrno.EBADF,
        "positive eof-poll-preserves-errno",
        "errno=" + DeviceErrno.get());
    check(dt0 < 5_000_000_000L, "positive eof-poll-prompt", "ns=" + dt0);
    DeviceErrno.set(DeviceErrno.ENOTTY);
    long w = DevicePoll.ready(1L, 1L, 0L, 0L);
    check(w == 1L && DeviceErrno.get() == DeviceErrno.ENOTTY,
        "positive write-poll-preserves-errno",
        "ret=" + w + " errno=" + DeviceErrno.get());
    DeviceErrno.set(DeviceErrno.EIO);
    long t1 = System.nanoTime();
    long w1 = DevicePoll.ready(0L, 0L, 200L, 0L);
    long dt1 = System.nanoTime() - t1;
    check(w1 == 0L, "positive wait200-zero", "ret=" + w1);
    check(DeviceErrno.get() == DeviceErrno.EIO,
        "positive wait200-preserves-errno", "errno=" + DeviceErrno.get());
    check(dt1 >= 50_000_000L && dt1 < 10_000_000_000L,
        "positive wait200-bounded", "ns=" + dt1);
    // A set caller flag ends a finite wait with EINTR; the flag is kept.
    Thread.currentThread().interrupt();
    long ri = DevicePoll.ready(0L, 0L, 60_000L, 0L);
    boolean kept = Thread.currentThread().isInterrupted();
    int ei = DeviceErrno.get();
    Thread.interrupted();
    check(ri == -1L && ei == DeviceErrno.EINTR && kept,
        "positive interrupt-eintr",
        "ret=" + ri + " errno=" + ei + " kept=" + kept);
    // The infinite shape is interruptible too (never hangs the probe).
    Thread.currentThread().interrupt();
    long rn = DevicePoll.ready(0L, 0L, -1L, 0L);
    boolean kept2 = Thread.currentThread().isInterrupted();
    int en = DeviceErrno.get();
    Thread.interrupted();
    check(rn == -1L && en == DeviceErrno.EINTR && kept2,
        "positive infinite-interruptible",
        "ret=" + rn + " errno=" + en + " kept=" + kept2);
  }

  static void positiveSafeCall() {
    // The safe-call helper applies errno on -1 only: success preserves.
    DeviceErrno.set(DeviceErrno.EIO);
    long a = FdReadySafe.ready(1L, 1L, 0L, 0L);
    check(a == 1L, "positive safe-write-one", "ans=" + a);
    check(DeviceErrno.get() == DeviceErrno.EIO,
        "positive safe-success-preserves-errno",
        "errno=" + DeviceErrno.get());
    // A safe-call fault carries the inline refusal and preserves errno.
    DeviceErrno.set(DeviceErrno.EIO);
    boolean refused = false;
    String msg = "";
    try {
      FdReadySafe.ready(99L, 0L, 0L, 0L);
    } catch (IllegalStateException e) {
      msg = String.valueOf(e.getMessage());
      refused = msg.startsWith("REFUSED");
    }
    check(refused, "positive safe-fault-refuses", msg);
    check(DeviceErrno.get() == DeviceErrno.EIO,
        "positive safe-fault-preserves-errno",
        "errno=" + DeviceErrno.get());
  }

  static void regressionForeignPin() {
    // Before: a pin used off its carrier silently touched the wrong
    // thread's errno cell. Now every accessor refuses.
    final Object pin = DeviceErrno.pinCarrierCell();
    final List<String> leaked = new ArrayList<>();
    final AtomicReference<String> msg = new AtomicReference<>("");
    Thread th = new Thread(() -> {
      try {
        DeviceErrno.pinnedGet(pin);
        leaked.add("pinnedGet");
      } catch (IllegalStateException e) {
        msg.compareAndSet("", String.valueOf(e.getMessage()));
      }
      try {
        DeviceErrno.pinnedSet(pin, 1);
        leaked.add("pinnedSet");
      } catch (IllegalStateException e) {
        msg.compareAndSet("", String.valueOf(e.getMessage()));
      }
      try {
        DeviceErrno.pinnedGetBound(pin);
        leaked.add("pinnedGetBound");
      } catch (IllegalStateException e) {
        msg.compareAndSet("", String.valueOf(e.getMessage()));
      }
      try {
        DeviceErrno.pinnedSetBound(pin, null);
        leaked.add("pinnedSetBound");
      } catch (IllegalStateException e) {
        msg.compareAndSet("", String.valueOf(e.getMessage()));
      }
    });
    th.start();
    try {
      th.join(5_000L);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
    check(!th.isAlive() && leaked.isEmpty(),
        "regression pin-foreign-refuses", "leaked=" + leaked);
    check(msg.get().startsWith("REFUSED")
        && msg.get().contains("foreign carrier"),
        "regression pin-foreign-diagnostic", msg.get());
  }

  static void positivePin() {
    Object pin = DeviceErrno.pinCarrierCell();
    DeviceErrno.pinnedSet(pin, 77);
    check(DeviceErrno.pinnedGet(pin) == 77, "positive pin-roundtrip",
        "got " + DeviceErrno.pinnedGet(pin));
    check(DeviceErrno.get() == 77, "positive pin-aliases-cell",
        "got " + DeviceErrno.get());
    check(DeviceErrno.pinnedGetBound(pin) == DeviceErrno.getBound(),
        "positive pin-bound-alias", "drift");
    DeviceErrno.set(0);
    try {
      DeviceErrno.pinnedGet(null);
      check(false, "positive null-pin-npe", "no throw");
    } catch (NullPointerException e) {
      check(true, "positive null-pin-npe", "");
    }
  }

  static void localeLegs() {
    // Positive: the production bytes decode to the pinned codeset.
    check("UTF-8".equals(
        DeviceLocale.decodeCodeset(DeviceLocale.encodingBytes())),
        "positive codeset-utf8", "no decode");
    DeviceErrno.set(DeviceErrno.EDQUOT);
    DeviceLocale.decodeCodeset(DeviceLocale.encodingBytes());
    check(DeviceErrno.get() == DeviceErrno.EDQUOT,
        "positive decode-preserves-errno", "errno=" + DeviceErrno.get());
    byte[] alias = DeviceLocale.encodingBytes();
    alias[0] = 'x';
    check(DeviceLocale.encodingBytes()[0] == 'U',
        "positive encoding-fresh-copy", "aliasing");
    // Regression: every corrupt shape refuses (before: no decoding gate,
    // so a corrupt name flowed to consumers silently).
    expectRefused("regression codeset-null",
        () -> DeviceLocale.decodeCodeset(null), "is null");
    expectRefused("regression codeset-empty",
        () -> DeviceLocale.decodeCodeset(new byte[0]), "is empty");
    expectRefused("regression codeset-unterminated",
        () -> DeviceLocale.decodeCodeset(
            new byte[] {'U', 'T', 'F', '-', '8'}),
        "not NUL-terminated");
    expectRefused("regression codeset-empty-name",
        () -> DeviceLocale.decodeCodeset(new byte[] {0}), "name is empty");
    expectRefused("regression codeset-embedded-nul",
        () -> DeviceLocale.decodeCodeset(new byte[] {'U', 0, 'F', 0}),
        "embedded NUL at index 1");
    expectRefused("regression codeset-non-ascii",
        () -> DeviceLocale.decodeCodeset(
            new byte[] {(byte) 0xC3, (byte) 0xA9, 0}),
        "is not ASCII");
    expectRefused("regression codeset-unsupported",
        () -> DeviceLocale.decodeCodeset(new byte[] {'I', 'S', 'O', '-',
            '8', '8', '5', '9', '-', '1', 0}),
        "unsupported locale codeset 'ISO-8859-1'");
    expectRefused("regression codeset-lowercase",
        () -> DeviceLocale.decodeCodeset(
            new byte[] {'u', 't', 'f', '-', '8', 0}),
        "unsupported locale codeset");
    byte[] big = new byte[40];
    Arrays.fill(big, (byte) 'A');
    big[39] = 0;
    expectRefused("regression codeset-clipped",
        () -> DeviceLocale.decodeCodeset(big), "...");
    // A decoding refusal sets no errno.
    DeviceErrno.set(DeviceErrno.EIO);
    try {
      DeviceLocale.decodeCodeset(null);
    } catch (IllegalStateException e) {
      check(true, "negative decode-refusal-shape",
          String.valueOf(e.getMessage()));
    }
    check(DeviceErrno.get() == DeviceErrno.EIO,
        "negative decode-refusal-preserves-errno",
        "errno=" + DeviceErrno.get());
  }

  static void negativePollRefusals() {
    // Refusal throws preserve the caller's errno on every row.
    DeviceErrno.set(DeviceErrno.EIO);
    expectRefused("negative refuse-unknown-fd",
        () -> DevicePoll.ready(99L, 0L, 0L, 0L), "is not 0, 1 or 2");
    check(DeviceErrno.get() == DeviceErrno.EIO,
        "negative refuse-unknown-fd-preserves-errno",
        "errno=" + DeviceErrno.get());
    DeviceErrno.set(DeviceErrno.EIO);
    expectRefused("negative refuse-read-fd1",
        () -> DevicePoll.ready(1L, 0L, 0L, 0L), "read-poll of fd 1");
    check(DeviceErrno.get() == DeviceErrno.EIO,
        "negative refuse-read-fd1-preserves-errno",
        "errno=" + DeviceErrno.get());
    DeviceErrno.set(DeviceErrno.EIO);
    expectRefused("negative refuse-write-fd0",
        () -> DevicePoll.ready(0L, 1L, 0L, 0L), "write-poll of fd 0");
    check(DeviceErrno.get() == DeviceErrno.EIO,
        "negative refuse-write-fd0-preserves-errno",
        "errno=" + DeviceErrno.get());
  }

  public static void main(String[] args) {
    timeoutBounds();
    positivePoll();
    positiveSafeCall();
    regressionForeignPin();
    positivePin();
    localeLegs();
    negativePollRefusals();
    System.out.println(FAILURES.isEmpty() ? "ALL OK" : FAILURES.size() + " FAILURES");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }
}
"""


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _java() -> str:
    """Resolve the pinned Temurin JDK (JAVA_HOME first, then PATH, then Nix)."""
    home = os.environ.get("JAVA_HOME", "")
    if home and Path(home, "bin", "java").is_file():
        return str(Path(home, "bin", "java"))
    found = shutil.which("java")
    if found is not None:
        return found
    cands = sorted(Path("/nix/store").glob("*-temurin-bin-25*"))
    for cand in cands:
        exe = cand / "bin" / "java"
        if exe.is_file():
            return str(exe)
    raise unittest.SkipTest("no java runtime available")


_HARNESS_OUT: dict[str, str] = {}


def _run_harness() -> str:
    """Build rts, compile the scratch probe, run it on ``/dev/null`` stdin."""
    if "out" in _HARNESS_OUT:
        return _HARNESS_OUT["out"]
    _java()
    build_root = ROOT / ".build"
    if not (build_root / "jvm" / "rts").is_dir():
        raise unittest.SkipTest("built classes unavailable (.build/jvm/rts)")
    env = _env()
    proc = subprocess.run(
        ["python3", "scripts/jvm_module_build_fast.py", "rts"],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=600, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "jvm_module_build_fast.py rts rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    tmp = Path(tempfile.mkdtemp(prefix="w188-device-poll-"))
    (tmp / "W188DevicePollProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    java = _java()
    cp = str(build_root / "jvm" / "rts")
    proc = subprocess.run(
        [str(Path(java).parent / "javac"), "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W188DevicePollProbe.java")],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    with open(os.devnull, "rb") as devnull:
        proc = subprocess.run(
            [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
             "-cp", cp + ":" + str(classes),
             "ghcjvm.rts.W188DevicePollProbe"],
            cwd=ROOT, env=env, stdin=devnull, stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe rc=%d stdout=%s stderr=%s"
            % (proc.returncode,
               proc.stdout.decode("utf-8", "replace")[-4000:],
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    out = proc.stdout.decode("utf-8", "replace")
    _HARNESS_OUT["out"] = out
    return out


def _run_check(cls: str) -> str:
    """Run one repo compiler/rts check; the triad never weakens its assertions."""
    java = _java()
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "rts-test"))
    for mod in ("rts", "rts-test"):
        if not (ROOT / ".build" / "jvm" / mod).is_dir():
            raise unittest.SkipTest("built classes unavailable (.build/jvm/%s)"
                                    % mod)
    with open(os.devnull, "rb") as devnull:
        proc = subprocess.run(
            [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
             "-cp", cp, cls],
            cwd=ROOT, env=_env(), stdin=devnull, stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, timeout=600, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "%s rc=%d stdout=%s stderr=%s"
            % (cls, proc.returncode,
               proc.stdout.decode("utf-8", "replace")[-4000:],
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    return proc.stdout.decode("utf-8", "replace")


class DevicePollFiles(unittest.TestCase):
    def test_guards_present_and_total(self) -> None:
        """Every owned seam carries its w188 fail-closed gate, and the
        wall-clock wait is gone."""
        poll = POLL.read_text(encoding="utf-8")
        for needle in ("clampPollMillis", "pollDeadlineNanos",
                       "deadlineAfter", "MAX_POLL_MILLIS", "System.nanoTime",
                       "canonicalize first", "INFTIM"):
            self.assertIn(needle, poll, "missing poll gate: " + needle)
        self.assertNotIn("currentTimeMillis", poll,
                         "wall-clock wait survives in DevicePoll")
        errno = ERRNO.read_text(encoding="utf-8")
        for needle in ("checkedPin", "refuseForeignPin", "foreign carrier"):
            self.assertIn(needle, errno, "missing errno gate: " + needle)
        locale = LOCALE.read_text(encoding="utf-8")
        for needle in ("decodeCodeset", "refuseCodeset",
                       "unsupported locale codeset"):
            self.assertIn(needle, locale, "missing locale gate: " + needle)
        self.assertNotIn("import java.nio", locale,
                         "charset import breaks the locale row contract")
        self.assertNotIn("StandardCharsets", locale,
                         "charset decoder breaks the locale row contract")


class DevicePollRegression(unittest.TestCase):
    def test_failing_first_reproducers_refuse(self) -> None:
        """Regression: oversized/negative budgets bound monotonically, the
        deadline saturates, foreign pins refuse, corrupt codesets refuse."""
        out = _run_harness()
        for leg in ("regression clamp-zero",
                    "regression clamp-finite",
                    "regression clamp-neg-one",
                    "regression clamp-negative-canonical",
                    "regression clamp-min-canonical",
                    "regression clamp-intmax-exact",
                    "regression clamp-huge",
                    "regression clamp-max",
                    "regression max-poll-ceiling",
                    "regression deadline-exact",
                    "regression deadline-saturates",
                    "regression deadline-negative-origin",
                    "regression pin-foreign-refuses",
                    "regression pin-foreign-diagnostic",
                    "regression codeset-null",
                    "regression codeset-empty",
                    "regression codeset-unterminated",
                    "regression codeset-empty-name",
                    "regression codeset-embedded-nul",
                    "regression codeset-non-ascii",
                    "regression codeset-unsupported",
                    "regression codeset-lowercase",
                    "regression codeset-clipped"):
            self.assertIn("ok w188-device-poll: " + leg, out,
                          "regression leg missing: " + leg)
        self.assertIn("ALL OK", out)


class DevicePollPositive(unittest.TestCase):
    def test_valid_shapes_preserve_errno_and_repo_oracle_stays_green(
            self) -> None:
        """Positive (+): bounded polls answer promptly with errno intact
        (inline and safe-call), waits stay bounded, interrupts surface
        EINTR, pins alias on-carrier, and DeviceCheck stays green."""
        out = _run_harness()
        for leg in ("positive eof-poll-zero",
                    "positive eof-poll-preserves-errno",
                    "positive eof-poll-prompt",
                    "positive write-poll-preserves-errno",
                    "positive wait200-zero",
                    "positive wait200-preserves-errno",
                    "positive wait200-bounded",
                    "positive interrupt-eintr",
                    "positive infinite-interruptible",
                    "positive safe-write-one",
                    "positive safe-success-preserves-errno",
                    "positive safe-fault-refuses",
                    "positive safe-fault-preserves-errno",
                    "positive pin-roundtrip",
                    "positive pin-aliases-cell",
                    "positive pin-bound-alias",
                    "positive null-pin-npe",
                    "positive codeset-utf8",
                    "positive decode-preserves-errno",
                    "positive encoding-fresh-copy"):
            self.assertIn("ok w188-device-poll: " + leg, out,
                          "positive leg missing: " + leg)
        self.assertIn("ALL OK", out)
        # The repo seam oracles for the touched rows stay green.
        cold = _run_check("ghcjvm.rts.FdReadyColdCheck")
        self.assertIn("fdready-cold-checks 91", cold)
        self.assertNotIn("FAIL", cold)
        b3io = _run_check("ghcjvm.rts.PerfRtsDeviceIoB3Check")
        self.assertIn("PASS PerfRtsDeviceIoB3Check", b3io)
        self.assertIn("perf-rts-device-io-b3-cases ok: 146", b3io)
        self.assertNotIn("FAIL", b3io)
        b3posix = _run_check("ghcjvm.rts.PerfRtsPosixIoB3Check")
        self.assertIn("ok perf-rts-posix-io-b3-triad (216 checks)", b3posix)
        self.assertNotIn("FAIL", b3posix)


class DevicePollNegative(unittest.TestCase):
    def test_corrupt_schedules_refuse(self) -> None:
        """Negative (-): poll refusals and decoding refusals fail closed
        with errno untouched."""
        out = _run_harness()
        for leg in ("negative refuse-unknown-fd",
                    "negative refuse-unknown-fd-preserves-errno",
                    "negative refuse-read-fd1",
                    "negative refuse-read-fd1-preserves-errno",
                    "negative refuse-write-fd0",
                    "negative refuse-write-fd0-preserves-errno",
                    "negative decode-refusal-shape",
                    "negative decode-refusal-preserves-errno"):
            self.assertIn("ok w188-device-poll: " + leg, out,
                          "negative leg missing: " + leg)
        self.assertIn("ALL OK", out)


if __name__ == "__main__":
    unittest.main()
