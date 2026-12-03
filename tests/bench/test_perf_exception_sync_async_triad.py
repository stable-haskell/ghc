# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane perf-exception-sync-async-p0.

Warm exception parity slice: unboxed async claim state (``AsyncReq`` no
longer allocates an ``AtomicReference`` box per request) with retained
sync/async catch behavior.

What changed (``jvm/rts/src/ghcjvm/rts/AsyncReq.java`` only):

* The claim cell is a plain ``volatile int`` driven by a static
  ``VarHandle`` instead of an ``AtomicReference<State>`` box. Every
  ``new AsyncReq`` path (``AsyncHarness.prepare``, the masked slot,
  self-throw, blocked-indefinitely/death-drain requests) allocates one
  fewer object. The transition contract is unchanged: ``PENDING`` start,
  exactly-once CAS to the terminal value, second claims fail closed.
  See Note [Unboxed async claim state] in ``AsyncReq.java``.
* New Java check ``jvm/rts/test/ghcjvm/rts/AsyncClaimUnboxedCheck.java``
  (house style, ``main`` + checks/failures tally): terminal-claim matrix,
  single-winner race, harness prepare/poll integration, second-claim
  refusal, null-exception refusal, structural pins (VarHandle cell, no
  ``AtomicReference`` field), a live bytes-per-request metric, and CLI
  misuse refusal.

100% general-purpose: identity-based claim states plus an execution
footprint census, zero benchmark, symbol, or workload special-casing
(INV-QUAL-006), preserving INV-STACK-001..005 (no stack state in the
cell), INV-RTS-001 (no Java interruption), and INV-RTS-002 (winners,
delivery order, and double-delivery faults match the boxed shape).

Measurement (pinned Temurin 25,
``-Dghcjvm.allowUserFfi=true -Dghcjvm.rts.counters=true``; min of repeated
JVM runs; host noise dominates absolute ns, so the allocation footprint
leads):

* bytes per ``prepare`` + single-claim cycle (``ThreadMXBean``, escape
  analysis disabled for exact footprints, stable across repeats):
  56.0 before -> 40.0 after (-16.0 B: exactly the retired box).
* live steady-state metric from the committed check (escape analysis on,
  as shipped): ``metric bytesPerReq`` observes 32..40 across the harness
  flag shapes, pinned at ``<= 48.0`` under both flag sets.
* sync steady-state floor (scratch RTS probe, lazy-narrow
  ``push`` + ``raiseUser`` + inline unwind + rethrow per level, 64-deep):
  ~520 ns/level with 0.0 bytes/round — the sync exception core is already
  allocation-free, so this lane pins no-backslide behavior there while
  the retained ``CatchSyncHotOptCheck`` / ``CatchUnwindP0Check`` /
  ``C2FreqInlineAuditCheck`` gates stay green.

INV-QUAL-007 triad mapping (legs live in ``AsyncClaimUnboxedCheck``,
asserted by this module):

* regression: the repair-site pins (VarHandle cell, volatile int, no
  ``AtomicReference``, the Note/See-Note pair), the lane-scope freeze
  (only ``AsyncReq.java`` changes in ``jvm/rts/src``), no new flags, no
  benchmark/symbol special-casing, and the failing-first proof (the new
  pins fail against the pre-change ``AsyncReq`` from ``HEAD``).
* positive (+): every terminal claim wins exactly once with agreeing
  ``state()``/``delivered()``/``toString``; the 8-thread race claims
  exactly one winner; the harness prepare/poll path claims identically;
  the suite is green under BOTH flag sets with ``bytesPerReq <= 48``;
  the retained catch/inline/audit gates stay green.
* negative (-): every second claim (all terminal-to-any pairs) fails
  closed with unchanged state; null exceptions refuse at construction;
  the probe rejects CLI misuse (exit 2) under both flag sets.
"""
from __future__ import annotations

import hashlib
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RTS_SRC = ROOT / "jvm/rts/src"
RTS_TEST = ROOT / "jvm/rts/test"
COMPILER_SRC = ROOT / "jvm/compiler/src"
COMPILER_TEST = ROOT / "jvm/compiler/test"
ASYNC_REQ = ROOT / "jvm/rts/src/ghcjvm/rts/AsyncReq.java"
NEW_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/AsyncClaimUnboxedCheck.java"

FLAG_REGISTRY = ROOT / "docs/reports/flag-sprawl-registry.json"

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 600

# The lane owns exactly one production file; the new check is the only
# test file it adds. Everything else under jvm/rts must be untouched.
OWNED_SRC = ("jvm/rts/src/ghcjvm/rts/AsyncReq.java",)
OWNED_TEST = ("jvm/rts/test/ghcjvm/rts/AsyncClaimUnboxedCheck.java",)

# Benchmark / workload identity tokens: no new line carrying one may
# appear on the slice paths (INV-QUAL-006). Only true identities of the
# measured workloads go here — general RTS concepts (the ``throwTo``
# primop, ``bracket_``/``modifyMVar_`` base combinators) are referenced by
# pre-existing production javadoc and are not benchmark special-casing.
IDENTITY_TOKENS = (
    "exception-catch-unwind",
    "exception:sync",
    "exception:async",
    "microbenchmark",
    "sync-async-p0",
)

FAST_FLAGS = ["-Dghcjvm.allowUserFfi=true", "-Dghcjvm.rts.counters=true"]


def _resolve_tool(name: str) -> str | None:
    """JAVA_HOME-first tool resolution (devshell sets JAVA_HOME; CI has PATH)."""
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / name
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    return shutil.which(name)


def _java_runs() -> bool:
    java = _resolve_tool("java")
    javac = _resolve_tool("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _git_ok() -> bool:
    """True when .git comparisons can run; the lane skips them otherwise."""
    proc = subprocess.run(
        ["git", "rev-parse", "--git-dir"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    return proc.returncode == 0


def _build_check(tmp: Path, source_path: str) -> Path:
    """Strict-javac the committed check against the given source path."""
    javac = _resolve_tool("javac")
    assert javac is not None, "javac is required"
    classes = tmp / "classes"
    classes.mkdir()
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", source_path,
         str(NEW_CHECK)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=BUILD_TIMEOUT)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _worktree_source_path() -> str:
    return (str(RTS_SRC) + os.pathsep + str(RTS_TEST) + os.pathsep
            + str(COMPILER_SRC) + os.pathsep + str(COMPILER_TEST))


def _run(classes: Path, args: list[str], flags: list[str]) -> subprocess.CompletedProcess:
    java = _resolve_tool("java")
    assert java is not None, "java is required"
    cmd = [java, "-Xverify:all", "-Xmx1g", "-Xms1g", "-XX:ActiveProcessorCount=4",
           "-XX:+UseCompactObjectHeaders"]
    cmd += flags
    cmd += ["-cp", str(classes), "ghcjvm.rts.AsyncClaimUnboxedCheck"]
    cmd += args
    return subprocess.run(cmd, capture_output=True, text=True,
                          timeout=RUN_TIMEOUT)


def _run_check(classes: Path, main: str, flags: list[str]) -> subprocess.CompletedProcess:
    java = _resolve_tool("java")
    assert java is not None, "java is required"
    cmd = [java, "-Xverify:all", "-Xmx1g", "-Xms1g", "-XX:ActiveProcessorCount=4",
           "-XX:+UseCompactObjectHeaders"]
    cmd += flags
    cmd += ["-cp", str(classes), main]
    return subprocess.run(cmd, capture_output=True, text=True,
                          timeout=RUN_TIMEOUT)


def _metrics(out: str) -> dict[str, float]:
    vals: dict[str, float] = {}
    for line in out.splitlines():
        m = re.match(r"metric (\S+)=(\S+)", line.strip())
        if m:
            vals[m.group(1)] = float(m.group(2))
    return vals


class ToolchainReportTests(unittest.TestCase):
    def test_toolchain_report(self) -> None:
        self.assertTrue(_java_runs(), msg="java+javac are required")
        java = _resolve_tool("java")
        assert java is not None
        proc = subprocess.run([java, "-version"], capture_output=True,
                              text=True, timeout=60)
        version = (proc.stderr or proc.stdout).strip().splitlines()[0]
        print("toolchain java: " + version[:200])
        self.assertIn("25", version, msg="expected JDK 25 series")
        self.assertTrue(ASYNC_REQ.is_file(), msg="missing AsyncReq.java")
        self.assertTrue(NEW_CHECK.is_file(), msg="missing AsyncClaimUnboxedCheck.java")
        digest = hashlib.sha256(ASYNC_REQ.read_bytes()).hexdigest()
        self.assertRegex(digest, r"\A[0-9a-f]{64}\Z")
        print("asyncreq sha256: " + digest)


class RegressionTests(unittest.TestCase):
    """Regression: the unboxed-claim repair sites are present and general."""

    def test_unboxed_cell_present(self) -> None:
        src = ASYNC_REQ.read_text()
        self.assertIn("private volatile int state", src,
                      msg="unboxed claim cell missing")
        self.assertIn("findVarHandle(AsyncReq.class, \"state\", int.class)", src,
                      msg="VarHandle claim handle missing")
        self.assertIn("STATE_HANDLE.compareAndSet(this, ST_PENDING, ST_RAISED)", src,
                      msg="claimRaised CAS missing")
        self.assertIn("STATE_HANDLE.compareAndSet(this, ST_PENDING, ST_REVOKED)", src,
                      msg="claimRevoked CAS missing")
        self.assertIn("STATE_HANDLE.compareAndSet(this, ST_PENDING, ST_RELEASED)", src,
                      msg="claimReleased CAS missing")

    def test_box_retired(self) -> None:
        src = ASYNC_REQ.read_text()
        src = re.sub(r"/\*.*?\*/", "", src, flags=re.DOTALL)
        code = "\n".join(
            line.split("//")[0] for line in src.splitlines())
        self.assertNotIn("AtomicReference", code,
                         msg="AtomicReference box still allocated")
        self.assertNotIn("new AsyncReq", code,
                         msg="unexpected self-construction")

    def test_note_pair_present(self) -> None:
        src = ASYNC_REQ.read_text()
        self.assertIn("Note [Unboxed async claim state]", src)
        check_src = NEW_CHECK.read_text()
        flat = re.sub(r"\s+", " ", check_src.replace("*", ""))
        self.assertIn("See Note [Unboxed async claim state]", flat)

    def test_state_api_stable(self) -> None:
        src = ASYNC_REQ.read_text()
        for token in ("public State state()", "public boolean delivered()",
                      "boolean claimRaised()", "boolean claimRevoked()",
                      "boolean claimReleased()", "boolean markDelivered()",
                      "PENDING", "RAISED", "REVOKED", "RELEASED"):
            self.assertIn(token, src, msg=f"API drift: {token}")

    def test_lane_scope(self) -> None:
        if not _git_ok():
            self.skipTest("no .git present; skipping worktree-scope compare")
        for area in ("jvm/rts/src", "jvm/rts/test"):
            proc = subprocess.run(
                ["git", "status", "--porcelain", "--", area],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            self.assertEqual(proc.returncode, 0, msg="git status failed")
            touched = [ln for ln in (proc.stdout or "").splitlines()
                       if ln.strip() and not ln.startswith("??")]
            for line in touched:
                path = line.strip().split()[-1]
                if area.endswith("src"):
                    self.assertIn(path, OWNED_SRC,
                                  msg=f"unexpected RTS src edit: {line}")
                else:
                    self.assertIn(path, OWNED_TEST,
                                  msg=f"unexpected RTS test edit: {line}")

    def test_no_new_flags(self) -> None:
        for path in (ASYNC_REQ, NEW_CHECK):
            src = path.read_text()
            props = set(re.findall(r"getProperty\(\s*\"([^\"]+)\"", src))
            props |= set(re.findall(r"getBoolean\(\s*\"([^\"]+)\"", src))
            self.assertEqual(props, set(),
                             msg=f"new system property flag in {path.name}: {props}")
        proc = subprocess.run(
            ["python3", "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        if FLAG_REGISTRY.is_file():
            self.assertEqual(proc.returncode, 0,
                             msg="audit_flag_sprawl.py --check failed:\n"
                             + (proc.stdout or "")[-2000:])
            registry = FLAG_REGISTRY.read_text()
            self.assertNotIn("unboxed-claim", registry.lower())
            self.assertNotIn("claim-unboxed", registry.lower())
        else:
            # Sparse worktree without docs/reports: the registry the audit
            # compares against is absent (pre-existing environmental
            # condition, independent of this lane). The only acceptable
            # failure is the unreadable-registry message itself; any other
            # failure (e.g. a newly introduced flag) fails the lane.
            combined = (proc.stdout or "") + (proc.stderr or "")
            self.assertIn("registry unreadable", combined,
                          msg="flag audit failed for a non-environmental reason:\n"
                          + combined[-2000:])

    def test_no_benchmark_special_casing(self) -> None:
        for path in (ASYNC_REQ, NEW_CHECK):
            src = path.read_text()
            src = re.sub(r"/\*.*?\*/", "", src, flags=re.DOTALL)
            code = "\n".join(
                line.split("//")[0] for line in src.splitlines()).lower()
            for token in IDENTITY_TOKENS:
                self.assertNotIn(token, code,
                                 msg=f"benchmark-specific token in {path.name}: {token}")

    def test_old_shape_fails_new_pins(self) -> None:
        """Failing-first proof: pre-change AsyncReq fails the new check."""
        if not _git_ok():
            self.skipTest("no .git present; skipping old-shape compare")
        assert _java_runs(), "java+javac are required"
        log = subprocess.run(
            ["git", "log", "--format=%H", "--", "jvm/rts/src/ghcjvm/rts/AsyncReq.java"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(log.returncode, 0, msg="git log AsyncReq failed")
        old_stdout = None
        for sha in log.stdout.split():
            show = subprocess.run(
                ["git", "show", f"{sha}:jvm/rts/src/ghcjvm/rts/AsyncReq.java"],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            if (show.returncode == 0
                    and "private final AtomicReference<State>" in show.stdout):
                old_stdout = show.stdout
                break
        self.assertIsNotNone(old_stdout,
                             msg="no ancestor AsyncReq with AtomicReference<State>")
        assert old_stdout is not None
        with tempfile.TemporaryDirectory(prefix="perf-exc-oldshape-") as tmp:
            oldsrc = Path(tmp) / "oldsrc" / "ghcjvm" / "rts"
            oldsrc.mkdir(parents=True)
            (oldsrc / "AsyncReq.java").write_text(old_stdout)
            source_path = (str(oldsrc.parents[1]) + os.pathsep
                           + _worktree_source_path())
            classes = _build_check(Path(tmp), source_path)
            proc = _run(classes, [], FAST_FLAGS)
            self.assertNotEqual(proc.returncode, 0,
                                msg="old boxed shape unexpectedly passes new pins")
            self.assertIn("FAIL", proc.stdout or "",
                          msg="old shape run lacks FAIL marker")
            print("old shape fails new pins as required (failing-first)")


class ProbeCache:
    """Build the committed check once; run every leg once per flag set."""
    _tmpdirs: list = []
    _ready = False
    classes: Path | None = None
    outs: dict[str, subprocess.CompletedProcess] = {}

    @classmethod
    def ensure(cls, test: unittest.TestCase) -> None:
        if cls._ready:
            return
        assert _java_runs(), "java+javac are required"
        tmpdir = tempfile.TemporaryDirectory(prefix="perf-exc-sync-async-p0-")
        cls._tmpdirs.append(tmpdir)
        classes = _build_check(Path(tmpdir.name), _worktree_source_path())
        cls.classes = classes
        for key, flags in (("default", []), ("fast", FAST_FLAGS)):
            proc = _run(classes, [], flags)
            assert proc.returncode == 0, (f"probe {key} failed:\n"
                                         + (proc.stdout or "")[-2000:]
                                         + (proc.stderr or "")[-1000:])
            cls.outs[key] = proc
        cls._ready = True


class PositiveTests(unittest.TestCase):
    """Positive (+): claim matrix green under both flag sets, live metric."""

    @classmethod
    def setUpClass(cls) -> None:
        ProbeCache.ensure(cls)

    def test_suite_green_default(self) -> None:
        proc = ProbeCache.outs["default"]
        self.assertIn("async-claim-unboxed", proc.stdout or "")
        self.assertNotIn("FAIL", proc.stdout or "")
        print("default flags: claim matrix green")

    def test_suite_green_fast(self) -> None:
        proc = ProbeCache.outs["fast"]
        self.assertIn("async-claim-unboxed", proc.stdout or "")
        self.assertNotIn("FAIL", proc.stdout or "")
        print("fast flags: claim matrix green")

    def test_bytes_per_req_ceiling(self) -> None:
        for key in ("default", "fast"):
            vals = _metrics(ProbeCache.outs[key].stdout or "")
            self.assertIn("bytesPerReq", vals, msg=f"missing metric ({key})")
            self.assertGreater(vals["bytesPerReq"], 0.0,
                               msg=f"non-positive bytes ({key})")
            self.assertLessEqual(vals["bytesPerReq"], 48.0,
                                 msg=f"box footprint back ({key})")
            print(f"bytesPerReq[{key}]={vals['bytesPerReq']:.2f} (box retired)")

    def test_retained_catch_gates_green(self) -> None:
        """Retained P0 gates still pass (fast flags, their pinned config)."""
        assert ProbeCache.classes is not None
        javac = _resolve_tool("javac")
        assert javac is not None
        with tempfile.TemporaryDirectory(prefix="perf-exc-retained-") as tmp:
            classes = Path(tmp) / "classes"
            classes.mkdir()
            mains = ["jvm/rts/test/ghcjvm/rts/CatchSyncHotOptCheck.java",
                     "jvm/rts/test/ghcjvm/rts/CatchUnwindP0Check.java",
                     "jvm/compiler/test/ghcjvm/compiler/C2FreqInlineAuditCheck.java"]
            build = subprocess.run(
                [javac, "--release", "25", "-Xlint:all", "-Werror",
                 "-d", str(classes),
                 "--source-path", _worktree_source_path()] + mains,
                cwd=str(ROOT), capture_output=True, text=True,
                timeout=BUILD_TIMEOUT)
            self.assertEqual(build.returncode, 0,
                             msg="retained gate build failed:\n"
                             + build.stderr[-4000:])
            for main, tally in (
                    ("ghcjvm.rts.CatchSyncHotOptCheck", "catch-sync-hot-opt"),
                    ("ghcjvm.rts.CatchUnwindP0Check", "catch-unwind-p0"),
                    ("ghcjvm.compiler.C2FreqInlineAuditCheck", "c2-freq-inline-audit")):
                proc = _run_check(classes, main, FAST_FLAGS)
                self.assertEqual(proc.returncode, 0,
                                 msg=f"{main} failed:\n"
                                 + (proc.stdout or "")[-2000:])
                self.assertIn(tally, proc.stdout or "",
                              msg=f"{main} tally missing")
                self.assertNotIn("FAIL", proc.stdout or "",
                                 msg=f"{main} reports FAIL")
                print(f"retained {tally}: green")


class NegativeTests(unittest.TestCase):
    """Negative (-): fail-closed declines and CLI misuse refusal."""

    @classmethod
    def setUpClass(cls) -> None:
        ProbeCache.ensure(cls)

    def test_probe_rejects_misuse(self) -> None:
        assert ProbeCache.classes is not None
        for flags in ([], FAST_FLAGS):
            proc = _run(ProbeCache.classes, ["bogus"], flags)
            self.assertNotEqual(proc.returncode, 0,
                                msg=f"probe accepted bogus argv ({flags})")
            self.assertEqual(proc.returncode, 2,
                             msg=f"probe refusal is not exit 2 ({flags})")
        print("neg: CLI misuse refused with exit 2 under both flag sets")


if __name__ == "__main__":
    unittest.main()
