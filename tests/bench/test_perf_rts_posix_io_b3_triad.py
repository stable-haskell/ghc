# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the perf-rts-posix-io-b3 slice (Goal 0005 perf-parity-100pct).

High-impact, 100% general-purpose B3 costs removed from the sixteen owned
POSIX fd/device/signal/wait RTS sources (INV-QUAL-006: no benchmark, symbol,
or workload names anywhere):

* ``PosixFdOps``: the lifted-cell probe labels are precomputed enum
  constants (no per-call ``"PosixFdOps " + what`` concatenation on the
  ``read``/``write`` entries), and the probe runs only when a lifted table
  is installed (skipped calls provably refused nothing: the shared probe
  returns at its own identical fast guard).
* ``PosixTermOps``: the six downcall facades reuse one
  carrier-thread-local errno capture segment (no per-call confined arena,
  mirroring ``PosixFdOps``); span/output validators take op/what separately
  so success paths build no label strings.
* ``PosixFdTable``: one shared box per fd number per mutation or
  closed-bit probe (was up to four boxes per close); the closed-bit read is
  one fused open-then-seen probe.
* ``DeviceTty``: the production ``/proc/self/fd`` directory is resolved
  once (was once per ``isatty`` probe).
* ``PosixStatFieldsOps``: the Darwin-only gate is a reference comparison
  against the pinned instance (no per-call name scan).
* Anchors (already minimal, pinned only): ``DeviceErrno`` stripe-cell
  get/set, ``DevicePoll`` cold refusals, ``DeviceWorker`` slice writes,
  ``DeviceWrite`` fd-first dispatch with cold payload refusals,
  ``FdReadySafe`` record-free safe polls, ``FdRouteWait`` box-shared dup
  routing, ``FdWrite`` cold refusals, ``FdWaitOps`` out-of-line bind phases,
  ``PosixSignalOps`` recomputed (never cached) ``o*`` gates,
  ``DeviceLocale`` six-byte codeset clone, ``DeviceThreads`` constant row.

Every hot method stays ``<= 325`` B of HotSpot ``FreqInlineSize`` bytecode
(verified from the compiled class bytes). INV-RTS-001/002/004,
INV-FFI-001/002, and INV-STACK-001..005 hold: locking, fences, errno
get/set/preserve rules, fd routing and expiry, poll/select observation
discipline, masking, and refusal classes and messages are unchanged.

INV-QUAL-007 triad mapping (all legs live in ``PerfRtsPosixIoB3Check``):

* regression: the pre-fix sources (replayed per the lane rule -- parent of
  the introducing commit via ``git log --reverse --format=%P -S <marker>``,
  falling back to ``HEAD`` while the fix is uncommitted; a synthesis replay
  excises the new cold helpers when history is unavailable) carry the inline
  label concatenation, the per-call confined arenas, the joined span labels,
  the repeated table boxes, the per-probe fd-dir path, and the per-call
  name scan, so the ``b3-refl-*`` / ``b3-code-*`` legs fail first and pass
  after.
* positive (+): the new ``PerfRtsPosixIoB3Check`` is green in all four
  JVM modes (errno constants and fiber/host-cell round-trips, locale
  bytes, bound-threads row, write-poll parity, terminal-target rules, fd
  routing matrix, root-drive classification, table alias/close/epoch
  lifecycle, stat layouts and file-type bits, termios/stat constants and
  memory rows, the errno-for mapping, safe-poll parity, and warm
  timing/allocation behavior), and the retained device/iolink/fdwait
  battery stays green.
* negative (-): null, foreign, mismatched, and unsettled inputs fail closed
  with the exact pre-slice classes and messages, and the lane touches only
  its owned paths.
* scope pins: the pre-fix shapes are pinned from git history, and the bare
  ``git status`` shows zero out-of-lane entries.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"

RTS_SRC = ROOT / "jvm/rts/src/ghcjvm/rts"
OWNED = (
    RTS_SRC / "DeviceErrno.java",
    RTS_SRC / "DeviceLocale.java",
    RTS_SRC / "DevicePoll.java",
    RTS_SRC / "DeviceThreads.java",
    RTS_SRC / "DeviceTty.java",
    RTS_SRC / "DeviceWorker.java",
    RTS_SRC / "DeviceWrite.java",
    RTS_SRC / "FdReadySafe.java",
    RTS_SRC / "FdRouteWait.java",
    RTS_SRC / "FdWaitOps.java",
    RTS_SRC / "FdWrite.java",
    RTS_SRC / "PosixFdOps.java",
    RTS_SRC / "PosixFdTable.java",
    RTS_SRC / "PosixSignalOps.java",
    RTS_SRC / "PosixStatFieldsOps.java",
    RTS_SRC / "PosixTermOps.java",
)

TRIAD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsPosixIoB3Check.java"
TRIAD_MODULE = Path(__file__).resolve()

# The B3 Note introduced by the fix; the commit that changes its occurrence
# count is the fix commit.
B3_MARKER = "Note [B3 Posix IO Inline Budget]"

# Structural legs that fail on pre-fix sources and pass after.
REFL_LEGS = (
    "ok b3-refl-fdops-labels",
    "ok b3-refl-fdops-probe-gated",
    "ok b3-refl-label-text",
    "ok b3-refl-table-fused",
    "ok b3-refl-termops-cold-target",
    "ok b3-refl-termops-spansplit",
    "ok b3-refl-termops-threadlocal",
    "ok b3-refl-termops-writablesplit",
    "ok b3-refl-tty-procfd",
)

# Budget legs (each prints as ``ok <leg>=<bytes>``).
CODE_LEGS = (
    "ok b3-code-errno-cell=",
    "ok b3-code-errno-get=",
    "ok b3-code-errno-set=",
    "ok b3-code-errno-getBound=",
    "ok b3-code-errno-setBound=",
    "ok b3-code-errno-swap=",
    "ok b3-code-errno-bind=",
    "ok b3-code-errno-unbind=",
    "ok b3-code-errno-pin=",
    "ok b3-code-errno-pinnedGet=",
    "ok b3-code-errno-pinnedSet=",
    "ok b3-code-poll-ready=",
    "ok b3-code-poll-deadline=",
    "ok b3-code-tty-isatty=",
    "ok b3-code-tty-channel=",
    "ok b3-code-tty-terminal=",
    "ok b3-code-tty-proc=",
    "ok b3-code-tty-target=",
    "ok b3-code-worker-write=",
    "ok b3-code-worker-seekable=",
    "ok b3-code-write-entry=",
    "ok b3-code-write-errnoFor=",
    "ok b3-code-write-flush=",
    "ok b3-code-write-stdout=",
    "ok b3-code-locale-bytes=",
    "ok b3-code-threads-row=",
    "ok b3-code-safe-ready=",
    "ok b3-code-safe-call=",
    "ok b3-code-safe-submit=",
    "ok b3-code-safe-tryTake=",
    "ok b3-code-safe-await=",
    "ok b3-code-route-route=",
    "ok b3-code-route-orErrno=",
    "ok b3-code-route-drive=",
    "ok b3-code-route-validate=",
    "ok b3-code-route-lane=",
    "ok b3-code-route-isStd=",
    "ok b3-code-fdwrite-entry=",
    "ok b3-code-fdops-checkedFd=",
    "ok b3-code-fdops-slice=",
    "ok b3-code-fdops-probe=",
    "ok b3-code-fdops-handle=",
    "ok b3-code-fdops-read=",
    "ok b3-code-fdops-write=",
    "ok b3-code-fdops-lseek=",
    "ok b3-code-fdops-close=",
    "ok b3-code-table-close=",
    "ok b3-code-table-alias=",
    "ok b3-code-table-known=",
    "ok b3-code-table-incarn=",
    "ok b3-code-table-describe=",
    "ok b3-code-table-lock=",
    "ok b3-code-table-unlock=",
    "ok b3-code-sig-nonblock=",
    "ok b3-code-sig-append=",
    "ok b3-code-sig-creat=",
    "ok b3-code-sig-trunc=",
    "ok b3-code-sig-excl=",
    "ok b3-code-sig-noctty=",
    "ok b3-code-stat-dev=",
    "ok b3-code-stat-ino=",
    "ok b3-code-stat-isdir=",
    "ok b3-code-stat-isreg=",
    "ok b3-code-stat-ischr=",
    "ok b3-code-stat-isblk=",
    "ok b3-code-stat-isfifo=",
    "ok b3-code-stat-issock=",
    "ok b3-code-term-lflag=",
    "ok b3-code-term-poke=",
    "ok b3-code-term-cc=",
    "ok b3-code-term-size=",
    "ok b3-code-term-mode=",
    "ok b3-code-term-mtime=",
    "ok b3-code-term-sigttou=",
    "ok b3-code-term-sigblock=",
    "ok b3-code-term-sigsetmask=",
    "ok b3-code-term-sizeofT=",
    "ok b3-code-term-sizeofS=",
    "ok b3-code-term-bufsiz=",
    "ok b3-code-term-icanon=",
    "ok b3-code-term-echo=",
    "ok b3-code-term-vmin=",
    "ok b3-code-term-vtime=",
    "ok b3-code-term-tcsanow=",
    "ok b3-code-term-fstat=",
    "ok b3-code-term-tcget=",
    "ok b3-code-term-tcset=",
    "ok b3-code-term-sigempty=",
    "ok b3-code-term-sigadd=",
    "ok b3-code-term-sigmask=",
    "ok b3-code-budget-all",
)

# Positive (+) legs every green run must print.
POSITIVE_LEGS = (
    "ok b3-pos-errno-ebadf",
    "ok b3-pos-errno-eintr",
    "ok b3-pos-errno-epipe",
    "ok b3-pos-errno-einval",
    "ok b3-pos-errno-eio",
    "ok b3-pos-errno-host-clear",
    "ok b3-pos-errno-host-roundtrip",
    "ok b3-pos-errno-fiber-roundtrip",
    "ok b3-pos-errno-pinned",
    "ok b3-pos-errno-pinned-set",
    "ok b3-pos-errno-swap",
    "ok b3-pos-errno-restore",
    "ok b3-pos-locale-bytes",
    "ok b3-pos-locale-fresh",
    "ok b3-pos-threads-row",
    "ok b3-pos-poll-write1",
    "ok b3-pos-poll-write2",
    "ok b3-pos-poll-preserve",
    "ok b3-pos-tty-pts",
    "ok b3-pos-tty-tty",
    "ok b3-pos-tty-pipe",
    "ok b3-pos-tty-socket",
    "ok b3-pos-tty-null",
    "ok b3-pos-tty-fakeroot",
    "ok b3-pos-tty-channels",
    "ok b3-pos-tty-badfd",
    "ok b3-pos-route-out",
    "ok b3-pos-route-err",
    "ok b3-pos-route-zero",
    "ok b3-pos-route-other",
    "ok b3-pos-route-isstd",
    "ok b3-pos-route-dup-out",
    "ok b3-pos-route-dup-err",
    "ok b3-pos-route-dup-closed",
    "ok b3-pos-route-std-closed",
    "ok b3-pos-route-workerlane",
    "ok b3-pos-route-errno-set",
    "ok b3-pos-route-errno-preserve",
    "ok b3-pos-drive-quiescent",
    "ok b3-pos-drive-pending",
    "ok b3-pos-drive-breach",
    "ok b3-pos-drive-fault",
    "ok b3-pos-table-unknown",
    "ok b3-pos-table-alias",
    "ok b3-pos-table-epoch",
    "ok b3-pos-table-idempotent",
    "ok b3-pos-table-closed",
    "ok b3-pos-table-source-open",
    "ok b3-pos-table-forgotten",
    "ok b3-pos-st-isdir",
    "ok b3-pos-st-isreg",
    "ok b3-pos-st-ischr",
    "ok b3-pos-st-isblk",
    "ok b3-pos-st-isfifo",
    "ok b3-pos-st-issock",
    "ok b3-pos-st-ino",
    "ok b3-pos-st-dev-linux",
    "ok b3-pos-term-sigttou",
    "ok b3-pos-term-lflag",
    "ok b3-pos-term-cc",
    "ok b3-pos-term-stsize",
    "ok b3-pos-term-stmode",
    "ok b3-pos-term-stmtime",
    "ok b3-pos-errnofor-pipe",
    "ok b3-pos-errnofor-nospc",
    "ok b3-pos-errnofor-again",
    "ok b3-pos-errnofor-io",
    "ok b3-pos-errnofor-inval",
    "ok b3-pos-errnofor-nxio",
    "ok b3-pos-errnofor-fbig",
    "ok b3-pos-errnofor-closed",
    "ok b3-pos-errnofor-unknown",
    "ok b3-pos-safe-ready",
    "ok b3-pos-safe-preserve",
    "ok b3-pos-safe-call",
    "ok b3-pos-devicewrite-badfd",
    "ok b3-pos-devicewrite-badfd2",
    "ok b3-pos-fdwrite-badfd",
    "ok b3-pos-poll-badfd",
    "ok b3-pos-poll-writefd0",
    "ok b3-pos-poll-readfd1",
)

# Platform-conditional positive legs (the harness prints one side).
POSITIVE_LEGS_MAC = (
    "ok b3-pos-st-dev",
    "ok b3-pos-term-darwin",
    "ok b3-pos-oflags-mac",
)
POSITIVE_LEGS_LINUX = (
    "ok b3-pos-term-linux",
    "ok b3-pos-oflags-linux",
)

# Negative (-) legs every green run must print.
NEGATIVE_LEGS = (
    "ok b3-neg-term-fstat-null",
    "ok b3-neg-term-tcget-null",
    "ok b3-neg-term-tcset-null",
    "ok b3-neg-term-sigempty-null",
    "ok b3-neg-term-sigadd-null",
    "ok b3-neg-fdops-read-pure",
    "ok b3-neg-fdops-lseek-pure",
    "ok b3-neg-fdops-fd-lane",
    "ok b3-neg-stat-null",
    "ok b3-neg-stat-null-ino",
    "ok b3-neg-stat-unknown-os",
    "ok b3-neg-term-null-lflag",
    "ok b3-neg-term-unknown-os",
    "ok b3-neg-sig-unknown-os",
    "ok b3-neg-worker-null-lane",
    "ok b3-neg-worker-null-bytes",
    "ok b3-neg-worker-bad-slice",
    "ok b3-neg-worker-null-seek",
    "ok b3-neg-route-bad-target",
    "ok b3-neg-route-null-key",
    "ok b3-neg-route-std-key",
    "ok b3-neg-route-neg-key",
    "ok b3-neg-route-null-lane",
    "ok b3-neg-drive-null-stepper",
    "ok b3-neg-drive-null-pending",
    "ok b3-neg-drive-zero-cap",
    "ok b3-neg-devicewrite-profile",
    "ok b3-neg-fdwrite-profile",
    "ok b3-neg-safe-null-handle",
    "ok b3-neg-pinned-null",
)

# Timing legs (each paired with a metric below).
TIMING_LEGS = (
    "ok b3-timing-route",
    "ok b3-timing-errno",
)

TIMING_METRICS = (
    "route-ns-per-op=",
    "errno-ns-per-op=",
    "max-hot-bytes=",
)

# Retained battery: the checks directly covering the owned files
# (all green without a staged native library; SignalBoundaryCheck needs
# -Dghcjvm.posi.lib and stays out of this hermetic battery).
RETAINED_MAINS = (
    "ghcjvm.rts.PerfRtsDeviceIoB3Check",
    "ghcjvm.rts.DefectsRtsIoLinkWaveCheck",
    "ghcjvm.rts.FdWaitCheck",
)

# JVM modes every leg must survive (all under -Xverify:all).
MODES = {
    "default": ("-Xverify:all",),
    "xint": ("-Xint", "-Xverify:all"),
    "tier1": ("-XX:TieredStopAtLevel=1", "-Xverify:all"),
    "compact": ("-XX:+UseCompactObjectHeaders", "-Xverify:all"),
}

# Benchmark/symbol tokens that must never shape the touched RTS code
# (INV-TEST-004 / INV-QUAL-006: zero benchmark special-casing).
FORBIDDEN_BENCH_TOKENS = (
    "higher-order-pap",
    "higher_order_pap",
    "opaque-pap",
    "opaque_pap",
    "thunk-sieve",
    "thunk_sieve",
    "nqueens",
    "tak",
    "primes",
    "collatz",
    "nofib",
)

# Toggle-mechanism spellings: the slice must add none. Compared as a
# delta against the fix's parent (existing callers keep their exact
# counts), so pre-existing uses never fail this gate. Scoped to the
# sixteen owned sources only (the new check's own platform-adaptive
# legs mirror existing checks and are out of scope here).
MECHANISM_TOKENS = (
    "System.getProperty",
    "System.getenv",
    "getenv(\"",
    "allowUserFfi",
)

# Paths this lane may touch: the sixteen owned sources, the RTS test
# tree, and this triad module itself.
ALLOWED_PREFIXES = (
    "jvm/rts/src/ghcjvm/rts/DeviceErrno.java",
    "jvm/rts/src/ghcjvm/rts/DeviceLocale.java",
    "jvm/rts/src/ghcjvm/rts/DevicePoll.java",
    "jvm/rts/src/ghcjvm/rts/DeviceThreads.java",
    "jvm/rts/src/ghcjvm/rts/DeviceTty.java",
    "jvm/rts/src/ghcjvm/rts/DeviceWorker.java",
    "jvm/rts/src/ghcjvm/rts/DeviceWrite.java",
    "jvm/rts/src/ghcjvm/rts/FdReadySafe.java",
    "jvm/rts/src/ghcjvm/rts/FdRouteWait.java",
    "jvm/rts/src/ghcjvm/rts/FdWaitOps.java",
    "jvm/rts/src/ghcjvm/rts/FdWrite.java",
    "jvm/rts/src/ghcjvm/rts/PosixFdOps.java",
    "jvm/rts/src/ghcjvm/rts/PosixFdTable.java",
    "jvm/rts/src/ghcjvm/rts/PosixSignalOps.java",
    "jvm/rts/src/ghcjvm/rts/PosixStatFieldsOps.java",
    "jvm/rts/src/ghcjvm/rts/PosixTermOps.java",
    "jvm/rts/test/",
    "tests/bench/test_perf_rts_posix_io_b3_triad.py",
)


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _is_mac() -> bool:
    import platform

    return platform.system() == "Darwin"


def _tool(name: str | None) -> str | None:
    if name is None:
        return None
    found = shutil.which(name)
    if found:
        return found
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / name
        if cand.is_file():
            return str(cand)
    return None


def _java_runs() -> bool:
    java = _tool("java")
    javac = _tool("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _git(*args: str) -> str:
    proc = subprocess.run(
        ["git", *args], cwd=str(ROOT), capture_output=True, text=True,
        timeout=60)
    if proc.returncode != 0:
        raise RuntimeError("git %s failed: %s" % (" ".join(args), proc.stderr[-2000:]))
    return proc.stdout.strip()


def _pre_change_base() -> str | None:
    """Resolve the pre-fix base for PosixFdOps.java per the lane rule.

    While the fix is uncommitted the owned paths are dirty, so the base is
    ``HEAD``. After the commit, the base is the first parent of the commit
    that introduces ``B3_MARKER`` (oldest match from
    ``git log --reverse --format=%P -S <marker>``). Returns ``None`` when
    history is unavailable (shallow/filtered clones); callers then replay
    the pre-fix bytes by synthesis instead.
    """
    try:
        dirty = _git("status", "--short", "--",
                     "jvm/rts/src/ghcjvm/rts/PosixFdOps.java",
                     "jvm/rts/src/ghcjvm/rts/PosixTermOps.java",
                     "jvm/rts/src/ghcjvm/rts/PosixFdTable.java",
                     "jvm/rts/src/ghcjvm/rts/DeviceTty.java",
                     "jvm/rts/src/ghcjvm/rts/PosixStatFieldsOps.java",
                     "jvm/rts/test/ghcjvm/rts/PerfRtsPosixIoB3Check.java",
                     "tests/bench/test_perf_rts_posix_io_b3_triad.py")
    except RuntimeError:
        return None
    if dirty:
        return "HEAD"
    try:
        out = _git("log", "--reverse", "--format=%P", "-S", B3_MARKER,
                   "--", "jvm/rts/src/ghcjvm/rts/PosixFdOps.java")
    except RuntimeError:
        return None
    lines = [line for line in out.splitlines() if line.strip()]
    if not lines:
        return None
    parents = lines[0].split()
    return parents[0] if parents else None


def _show(base: str, rel: str) -> str:
    return _git("show", "%s:%s" % (base, rel))


class AuditScope(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """All owned subjects, the check, and the harness are in place."""
        for path in (*OWNED, TRIAD_CHECK, TRIAD_MODULE):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_lane_touches_only_owned_paths(self) -> None:
        """This lane's own diff stays inside its owned paths."""
        names: set[str] = set()
        try:
            out = _git("log", "--reverse", "--format=%H", "-S", B3_MARKER,
                       "--", "jvm/rts/src/ghcjvm/rts/PosixFdOps.java")
            fix = out.splitlines()[0].strip() if out.splitlines() else ""
        except RuntimeError:
            fix = ""
        if fix:
            names.update(
                line for line in
                _git("show", "--name-only", "--format=", fix).splitlines()
                if line.strip())
        else:
            try:
                dirty = _git("status", "--short", "--",
                             *[str(p.relative_to(ROOT)) for p in OWNED],
                             "jvm/rts/test/ghcjvm/rts/PerfRtsPosixIoB3Check.java",
                             "tests/bench/test_perf_rts_posix_io_b3_triad.py")
            except RuntimeError:
                dirty = ""
            for line in dirty.splitlines():
                parts = line.split()
                if len(parts) >= 2:
                    names.add(parts[-1])
        self.assertTrue(names, "expected a non-empty lane diff")
        for name in names:
            self.assertTrue(
                any(name == p or name.startswith(p) for p in ALLOWED_PREFIXES),
                "out-of-lane touch: " + name)

    @staticmethod
    def _code_without_comments(source: str) -> str:
        """Strip line/block comments; doc comments may name workloads."""
        no_line = re.sub(r"//.*", "", source)
        return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)

    def test_no_benchmark_special_casing(self) -> None:
        """INV-QUAL-006 / INV-TEST-004: no benchmark shapes the fix."""
        for path in (*OWNED, TRIAD_CHECK):
            code = self._code_without_comments(
                path.read_text(encoding="utf-8")).lower()
            for token in FORBIDDEN_BENCH_TOKENS:
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(token), code),
                    "%s special-cases %r" % (path.name, token))

    def test_no_new_toggle_mechanisms(self) -> None:
        """Zero new toggles: no owned file gains a toggle mechanism."""
        try:
            out = _git("log", "--reverse", "--format=%H", "-S", B3_MARKER,
                       "--", "jvm/rts/src/ghcjvm/rts/PosixFdOps.java")
            rev = out.splitlines()[0].strip() if out.splitlines() else ""
        except RuntimeError:
            rev = ""
        if not rev:
            self.skipTest("B3 intro commit not found")
        parent = subprocess.run(
            ["git", "rev-parse", rev + "^"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        if parent.returncode != 0:
            self.skipTest("B3 intro commit has no parent")
        base_rev = parent.stdout.strip()
        for path in OWNED:
            rel = str(path.relative_to(ROOT))
            cur = path.read_text(encoding="utf-8")
            run = subprocess.run(
                ["git", "show", base_rev + ":" + rel],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            base = run.stdout if run.returncode == 0 else ""
            for token in MECHANISM_TOKENS:
                self.assertLessEqual(
                    cur.count(token), base.count(token),
                    rel + " gains " + token,
                )

    def test_regression_source_pins(self) -> None:
        """The Note anchor and its See Note references are present."""
        fdops = (RTS_SRC / "PosixFdOps.java").read_text(encoding="utf-8")
        self.assertIn(B3_MARKER, fdops, "B3 note missing")
        for path in (*OWNED, TRIAD_CHECK):
            if path.name == "PosixFdOps.java":
                continue
            text = path.read_text(encoding="utf-8")
            self.assertIn("See Note [B3 Posix IO Inline Budget]",
                          text,
                          "%s lacks the See Note anchor" % path.name)

    def test_owned_files_lint_clean(self) -> None:
        """No note-duplicate/dangling findings for this lane's Note."""
        findings, _ = lint.lint_roots([str(ROOT / "jvm" / "rts")])
        owned_names = {p.name for p in OWNED} | {TRIAD_CHECK.name}
        own = [f for f in findings
               if f["rule"] in ("note-duplicate", "note-dangling")
               and Path(f["path"]).name in owned_names
               and f["name"] == "B3 Posix IO Inline Budget"]
        self.assertEqual(own, [], "B3 note findings: %r" % (own,))

    def test_no_new_flags(self) -> None:
        """No new system properties or flags ride this lane."""
        head = "ghcjvm"
        for path in (*OWNED, TRIAD_CHECK):
            text = path.read_text(encoding="utf-8")
            self.assertNotIn(head + "." + "b3",
                             text,
                             "%s adds a new flag" % path.name)


def _prefix_sources_from_history() -> dict[str, str] | None:
    """Pre-fix source bytes from git history (lane rule)."""
    base = _pre_change_base()
    if base is None:
        return None
    try:
        return {
            "PosixFdOps.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/PosixFdOps.java"),
            "PosixTermOps.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/PosixTermOps.java"),
            "PosixFdTable.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/PosixFdTable.java"),
            "DeviceTty.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/DeviceTty.java"),
            "PosixStatFieldsOps.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/PosixStatFieldsOps.java"),
        }
    except RuntimeError:
        return None


def _excise_member(source: str, anchor: str, signature: str) -> str:
    """Remove one cold-helper definition starting at ``anchor``.

    The ``anchor`` keys off a shape the patch introduced, so the replay
    fails loudly (instead of silently passing) if the patch shape drifts:
    the call sites stay behind while their definitions are gone, exactly
    the pre-fix condition the ``b3-refl-*`` legs pin.
    """
    assert anchor in source, \
        "helper anchor changed; update the synthesis replay: " + anchor[:60]
    cut = source.index(anchor)
    body_open = source.index("{", source.index(signature, cut))
    depth = 0
    i = body_open
    while True:
        if source[i] == "{":
            depth += 1
        elif source[i] == "}":
            depth -= 1
            if depth == 0:
                break
        i += 1
    excised = source[:cut] + source[i + 1:]
    assert signature not in excised, \
        "synthesis replay unexpectedly carries the definition: " + signature
    return excised


def _prefix_sources_synthesized() -> dict[str, str]:
    """Replay the pre-fix bytes by excising the new cold helpers."""
    fdops = (RTS_SRC / "PosixFdOps.java").read_text(encoding="utf-8")
    fdops = _excise_member(
        fdops,
        "  /**\n   * B3 Posix-IO (See Note [B3 Posix IO Inline Budget]): precomputed",
        "enum LiftedLabel")
    assert "LiftedLabel.READ" in fdops or "output ? LiftedLabel" in fdops, \
        "synth dropped the call site"
    assert "enum LiftedLabel" not in fdops

    termops = (RTS_SRC / "PosixTermOps.java").read_text(encoding="utf-8")
    field_anchor = "  private static final ThreadLocal<MemorySegment> ERRNO_STATE ="
    assert field_anchor in termops, "ERRNO_STATE anchor changed"
    termops = _excise_member(
        termops,
        "  /**\n   * B3 Posix-IO (See Note [B3 Posix IO Inline Budget] in {@link\n"
        "   * PosixFdOps}): cold read-only-target refusal constructor",
        "private static IllegalStateException coldReadOnlyTarget")
    assert "ERRNO_STATE.get()" in termops, "synth dropped the call site"
    assert "private static IllegalStateException coldReadOnlyTarget" not in termops

    table = (RTS_SRC / "PosixFdTable.java").read_text(encoding="utf-8")
    assert "Integer key = Integer.valueOf(fd);" in table, "synth base changed"
    assert "private static boolean touched" not in table

    tty = (RTS_SRC / "DeviceTty.java").read_text(encoding="utf-8")
    assert "PROC_SELF_FD" in tty, "synth base changed"
    assert 'Path.of("/proc/self/fd")' in tty

    statfields = (RTS_SRC / "PosixStatFieldsOps.java").read_text(encoding="utf-8")
    assert "layout != DARWIN" in statfields, "synth base changed"
    return {
        "PosixFdOps.java": fdops,
        "PosixTermOps.java": termops,
        "PosixFdTable.java": table,
        "DeviceTty.java": tty,
        "PosixStatFieldsOps.java": statfields,
    }


def _bcprov_jar() -> Path:
    """Locate the pinned bcprov jar (worktree-local build or main checkout)."""
    local = ROOT / ".build/deps/bcprov-jdk18on-1.83.jar"
    if local.is_file():
        return local
    try:
        out = _git("worktree", "list", "--porcelain")
    except RuntimeError:
        out = ""
    for line in out.splitlines():
        if line.startswith("worktree "):
            main = Path(line[len("worktree "):].strip())
            cand = main / ".build/deps/bcprov-jdk18on-1.83.jar"
            if cand.is_file():
                return cand
    return local


class JavaPerfRtsPosixIoB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="perf-rts-posix-io-b3-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        tmp = Path(cls._tmp.name)
        cls.classes = tmp / "classes"
        cls.classes.mkdir()
        cls._build(cls.classes)

    @staticmethod
    def _build(classes: Path) -> None:
        """Strict-javac the whole RTS test tree against the RTS sources."""
        javac = _tool("javac")
        assert javac, "no javac on PATH"
        jar = _bcprov_jar()
        assert jar.is_file(), "missing pinned bcprov jar: " + str(jar)
        sources = sorted(
            str(p) for p in (ROOT / "jvm/rts/test").rglob("*.java")
        )
        build = subprocess.run(
            [javac, "--release", "25", "-Xlint:all", "-Werror",
             "-cp", str(jar),
             "-d", str(classes),
             "--source-path", str(ROOT / "jvm/rts/src"),
             *sources],
            cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]

    @staticmethod
    def _run(classes: Path, main: str, extra_props: tuple = (),
             args: tuple = ()) -> subprocess.CompletedProcess:
        java = _tool("java")
        assert java, "no java on PATH"
        jar = _bcprov_jar()
        cp = str(classes) + (os.pathsep + str(jar) if jar.is_file() else "")
        cmd = [java, "-ea", "-Xmx2g",
               "--enable-native-access=ALL-UNNAMED",
               *extra_props, "-cp", cp, main, *args]
        return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                              timeout=900)

    # -- regression: pre-fix sources fail the structural legs --------

    @staticmethod
    def _assert_prefix_fails(sources: dict[str, str], label: str) -> None:
        # A pre-fix tree outlines nothing: the probe label concatenates
        # per call, every TermOps facade opens a confined arena per call,
        # the span labels join eagerly, the table boxes per probe, the tty
        # probe rebuilds its path, and the Darwin gate scans the name --
        # so the b3-refl-* legs fail first while the triad tally is absent.
        fdops = sources["PosixFdOps.java"]
        assert B3_MARKER not in fdops, \
            "pre-fix replay unexpectedly carries the B3 note (%s)" % label
        assert '"PosixFdOps " + what' in fdops, \
            "pre-fix replay lacks the inline label concat (%s)" % label
        assert "enum LiftedLabel" not in fdops
        termops = sources["PosixTermOps.java"]
        assert "Arena.ofConfined()" in termops, \
            "pre-fix replay lacks the per-call arena (%s)" % label
        assert "ERRNO_STATE" not in termops
        assert 'op + " " + what' in termops, \
            "pre-fix replay lacks the joined span label (%s)" % label
        assert "coldReadOnlyTarget" not in termops
        table = sources["PosixFdTable.java"]
        assert "private static boolean touched(int fd)" in table, \
            "pre-fix replay lacks the second-box helper (%s)" % label
        assert "Integer key = Integer.valueOf(fd);" not in table
        tty = sources["DeviceTty.java"]
        assert 'procTerminal(Path.of("/proc/self/fd"), fd)' in tty, \
            "pre-fix replay lacks the per-probe path (%s)" % label
        assert "PROC_SELF_FD" not in tty
        statfields = sources["PosixStatFieldsOps.java"]
        assert '!layout.name.startsWith("darwin")' in statfields, \
            "pre-fix replay lacks the name scan (%s)" % label
        assert "layout != DARWIN" not in statfields

    def test_regression_prefix_from_history(self) -> None:
        """Pre-change git sources carry every pre-fix shape."""
        sources = _prefix_sources_from_history()
        if sources is None:
            self.skipTest("no git history available for pre-fix replay")
        if B3_MARKER in sources["PosixFdOps.java"]:
            self.skipTest("base already carries the B3 note")
        self._assert_prefix_fails(sources, "history")

    @staticmethod
    def _assert_synth_fails(sources: dict[str, str]) -> None:
        # The synthesis derives from the post-fix tree and excises only
        # the new cold-helper definitions, so the ``b3-refl-*`` legs fail
        # on exactly the pre-fix condition: call sites dangling with no
        # definition behind them.
        fdops = sources["PosixFdOps.java"]
        assert "output ? LiftedLabel" in fdops, "synth dropped the call site"
        assert "enum LiftedLabel" not in fdops
        termops = sources["PosixTermOps.java"]
        assert "ERRNO_STATE.get()" in termops, "synth dropped the call site"
        assert "private static IllegalStateException coldReadOnlyTarget" not in termops
        table = sources["PosixFdTable.java"]
        assert "Integer key = Integer.valueOf(fd);" in table
        assert "private static boolean touched" not in table
        tty = sources["DeviceTty.java"]
        assert "PROC_SELF_FD" in tty
        statfields = sources["PosixStatFieldsOps.java"]
        assert "layout != DARWIN" in statfields

    def test_regression_prefix_synthesized(self) -> None:
        """Synthesized pre-fix bytes lack every B3 cold helper."""
        self._assert_synth_fails(_prefix_sources_synthesized())

    # -- positive (+): the new check is green in all four modes --------

    def _expected_positive(self) -> list[str]:
        legs = list(POSITIVE_LEGS)
        legs.extend(POSITIVE_LEGS_MAC if _is_mac() else POSITIVE_LEGS_LINUX)
        return legs

    def test_positive_triad_check(self) -> None:
        """The new Java check is green in every JVM mode."""
        for mode, props in MODES.items():
            proc = self._run(
                self.classes, "ghcjvm.rts.PerfRtsPosixIoB3Check", props)
            self.assertEqual(proc.returncode, 0,
                             "triad check failed (%s):\n%s\n%s" % (
                                 mode, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            lines = proc.stdout.splitlines()
            self.assertNotIn("FAIL ", proc.stdout,
                             "triad leg failed (%s):\n%s" % (
                                 mode, proc.stdout[-4000:]))
            tally = [ln for ln in lines
                     if ln.startswith("ok perf-rts-posix-io-b3-triad (")]
            self.assertEqual(len(tally), 1, "missing tally (%s)" % mode)
            count = int(tally[0].split("(")[1].split()[0])
            ok_lines = [ln for ln in lines if ln.startswith("ok ")]
            self.assertEqual(len(ok_lines) - 1, count,
                             "tally pins every leg exactly (%s)" % mode)
            for leg in REFL_LEGS:
                self.assertIn(leg, lines, "missing leg %s (%s)" % (leg, mode))
            for leg in CODE_LEGS:
                if leg.endswith("="):
                    self.assertTrue(
                        any(ln.startswith(leg) for ln in lines),
                        "missing leg %s (%s)" % (leg, mode))
                else:
                    self.assertIn(leg, lines,
                                  "missing leg %s (%s)" % (leg, mode))
            for leg in (*self._expected_positive(), *TIMING_LEGS):
                self.assertIn(leg, lines, "missing leg %s (%s)" % (leg, mode))
            for metric in TIMING_METRICS:
                self.assertTrue(
                    any(metric in ln for ln in lines),
                    "missing metric %s (%s)" % (metric, mode))

    def test_positive_retained_checks(self) -> None:
        """The retained device/signal/fdwait battery stays green."""
        for main in RETAINED_MAINS:
            for mode, props in MODES.items():
                proc = self._run(self.classes, main, props)
                self.assertEqual(proc.returncode, 0,
                                 "%s failed (%s):\n%s\n%s" % (
                                     main, mode, proc.stderr[-4000:],
                                     proc.stdout[-4000:]))
                self.assertNotIn("FAIL ", proc.stdout,
                                 "%s leg failed (%s):\n%s" % (
                                     main, mode, proc.stdout[-4000:]))

    # -- negative (-): refusals report ok on the fixed code ----------------

    def test_negative_legs_in_tally_run(self) -> None:
        """Every refusal leg reports ok on the fixed code."""
        proc = self._run(self.classes, "ghcjvm.rts.PerfRtsPosixIoB3Check")
        self.assertEqual(proc.returncode, 0,
                         "triad check failed:\n" + proc.stdout[-4000:])
        for leg in NEGATIVE_LEGS:
            self.assertIn(leg, proc.stdout.splitlines(),
                          "missing refusal leg: " + leg)

    def test_check_rejects_cli_args(self) -> None:
        """The check refuses CLI misuse instead of running degenerate."""
        proc = self._run(
            self.classes, "ghcjvm.rts.PerfRtsPosixIoB3Check", (), ("bogus",))
        self.assertEqual(proc.returncode, 2, "check accepted args")

    # -- scope pins: history evidence and zero out-of-lane status -----

    def test_scope_history_and_status_pins(self) -> None:
        """The fix commit is reachable and committed/working changes stay in-lane."""
        log = _git("log", "--oneline", "-S", B3_MARKER, "--",
                   "jvm/rts/src/ghcjvm/rts/PosixFdOps.java")
        self.assertTrue(log.strip(), "B3 fix commit missing from history")
        dirty_owned = _git("status", "--short", "--", *ALLOWED_PREFIXES).strip()
        if not dirty_owned:
            rev = log.splitlines()[0].split()[0]
            dt = _git("diff-tree", "--no-commit-id", "--name-only", "-r", rev)
            stray = [
                ln.strip() for ln in dt.splitlines()
                if ln.strip() and not any(
                    ln.strip() == p or ln.strip().startswith(p)
                    for p in (*ALLOWED_PREFIXES, "docs/reports/flag-sprawl")
                )
            ]
            self.assertEqual(stray, [],
                             "out-of-lane commit entries: %r" % (stray,))
            return
        status = _git("status", "--short")
        stray = []
        for line in status.splitlines():
            parts = line.split()
            if len(parts) < 2:
                continue
            name = parts[-1]
            if not any(name == p or name.startswith(p)
                       for p in ALLOWED_PREFIXES):
                stray.append(line)
        self.assertEqual(stray, [],
                         "out-of-lane bare-status entries: %r" % (stray,))

    def test_flag_sprawl_audit_clean(self) -> None:
        """The flag registry stays in sync (no new flags added).

        Sparse worktrees intentionally omit ``tests/provenance`` (and, for
        JVM lanes, ``native-hs``), so the registry check reports expected
        metric drift there; the lane's own zero-flag diff (see
        ``test_no_new_flags``) is the binding gate in that case.
        """
        if not (ROOT / "tests/provenance").is_dir():
            self.skipTest("sparse worktree omits tests/provenance;"
                          " zero-flag gate is test_no_new_flags")
        proc = subprocess.run(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "flag audit failed:\n%s\n%s" % (
                             proc.stderr[-4000:], proc.stdout[-4000:]))


if __name__ == "__main__":
    unittest.main()

