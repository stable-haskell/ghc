# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane perf-catch-direct-inline-p0.

Direct-inline raise-trio reuse plus the wrapper-reuse identity contract (the
``exception-catch-unwind`` compiler/throw-overhead slice outside
``CatchFrame``/``Fiber``/``Apply``).

What changed (only two files):

* ``jvm/compiler/src/ghcjvm/compiler/ExceptionFamily.java``: the raise trio
  (``raiseUnderflow#``, ``raiseOverflow#``, ``raiseDivZero#``) routes its
  fixed singleton placeholder through the per-fiber ``USER`` reuse cell
  (``Fiber.raiseUser``) instead of allocating one ``HsException`` wrapper
  per raise. The three ``RtsExceptions`` placeholders are singletons, so a
  repeated identical arithmetic raise hits the cached wrapper and allocates
  zero wrappers in the steady state. Semantics are unchanged: same ``USER``
  tag, same singleton payload, same ``Abi.RAISE`` path with re-stamp on
  re-raise. Three dead constants (``CD_HS_EXCEPTION``, ``MT_HS_EXCEPTION``,
  ``MT_RAISE``) and the now-unused ``CD_String`` import retire with the old
  shape, so no ``new HsException`` remains reachable from this family.
* ``jvm/rts/src/ghcjvm/rts/HsException.java``: new ``Note [Raise-carrier
  reuse identity]`` centralizing the wrapper-reuse contract the ``raise#``
  family relies on (identity unobservable, fiber-private cell keyed on
  payload identity, re-stamp overwrites, shared ``STM_RETRY`` carrier never
  stamped, scrubbed at termination). Comment-only; no behavior change.

100% general-purpose: fixed-primop routing plus identity-based reuse, zero
benchmark, symbol, or workload special-casing (INV-QUAL-006), preserving
INV-STACK-001..005 (explicit-stack accounting, no Java-stack-carried
Haskell state) and INV-RTS-002 (throwTo delivery, masking, async-exception
safety).

Measurement (pinned Temurin 25,
``-Dghcjvm.allowUserFfi=true -Dghcjvm.rts.counters=true``):

* before: every trio site emitted ``new HsException`` + ``invokespecial
  <init>`` + ``invokevirtual Fiber.raise`` — exactly one wrapper allocation
  per raise by construction.
* after: the emitted shape is ``invokestatic RtsExceptions.<placeholder>``
  + ``invokevirtual Fiber.raiseUser`` with zero ``new HsException`` and zero
  direct ``Fiber.raise`` (pinned per trio member by the emitter census);
  the runtime leg proves repeated identical raises reuse the cached wrapper
  by identity (``f.raised`` identical), so steady-state wrapper allocation
  is zero; amortized ns/op and bytes/op reported live.

INV-QUAL-007 triad mapping (legs live in ``RaiseDirectInlineP0Check``,
asserted by this module):

* regression: the repair-site pins (reuse routing in the emitted bytecode,
  the ``Note``/``See Note`` pair, the dead-constant retirement), the
  lane-scope freeze (only the two files above change; ``CatchFrame``,
  ``Fiber``, ``Scheduler``, ``Dispatcher``, ``Apply*``, ``Info`` untouched),
  no new flags, no benchmark/symbol special-casing.
* positive (+): every trio member compiles to the reuse shape with
  ``Loader.check`` green; repeated identical raises reuse the cached wrapper
  by identity with ``USER`` tag and singleton payload preserved; live
  ns/op and bytes/op metrics.
* negative (-): a scrubbed cell mints a fresh wrapper (no stale retention),
  distinct payloads and cross-tag carriers never alias, the shared
  ``STM_RETRY`` carrier stays identity-stable with null payload, and the
  probe rejects CLI misuse.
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

EXCEPTION_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/ExceptionFamily.java"
HS_EXCEPTION = ROOT / "jvm/rts/src/ghcjvm/rts/HsException.java"
NEW_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/RaiseDirectInlineP0Check.java"
RAISE_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/RaiseCheck.java"
CATCH_UNWIND_P0_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/CatchUnwindP0Check.java"
CATCH_SYNC_HOT_OPT_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/CatchSyncHotOptCheck.java"

FLAG_REGISTRY = ROOT / "docs/reports/flag-sprawl-registry.json"

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 600

TRIO = ("raiseUnderflow#", "raiseOverflow#", "raiseDivZero#")

# Files the lane must not touch (owned by sibling RTS lanes / shared info).
FROZEN_FILES = (
    "CatchFrame.java",
    "Fiber.java",
    "Scheduler.java",
    "Dispatcher.java",
    "Apply.java",
    "ApplyFrame.java",
    "Info.java",
)

# Only these two files may change in this lane.
LANE_FILES = (
    "jvm/compiler/src/ghcjvm/compiler/ExceptionFamily.java",
    "jvm/rts/src/ghcjvm/rts/HsException.java",
    "jvm/compiler/test/ghcjvm/compiler/RaiseDirectInlineP0Check.java",
    "tests/bench/test_perf_catch_direct_inline_p0_triad.py",
)


def _resolve_tool(name: str) -> str | None:
    """JAVA_HOME-first tool resolution (devshell sets JAVA_HOME; PATH works)."""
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


def _code_text(src: str) -> str:
    """Source with block and line comments stripped, whitespace collapsed."""
    src = re.sub(r"/\*.*?\*/", "", src, flags=re.DOTALL)
    src = "\n".join(line.split("//")[0] for line in src.splitlines())
    return re.sub(r"\s+", " ", src)


def _doc_text(src: str) -> str:
    """Prose text with comment markers erased but comment words kept.

    The ``Note``/``See Note`` discipline lives in ``//`` and ``/**`` prose,
    so the Note pins erase only the markers and fold wrapped lines.
    """
    src = src.replace("//", " ").replace("/*", " ").replace("*/", " ")
    return re.sub(r"\s+", " ", src.replace("*", " "))


def _build_check(tmp: Path) -> Path:
    """Strict-javac every committed check this module runs."""
    javac = _resolve_tool("javac")
    assert javac is not None, "javac is required"
    classes = tmp / "classes"
    classes.mkdir()
    source_path = os.pathsep.join(
        (str(RTS_SRC), str(RTS_TEST), str(COMPILER_SRC), str(COMPILER_TEST)))
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", source_path,
         str(NEW_CHECK),
         str(RAISE_CHECK),
         str(CATCH_UNWIND_P0_CHECK),
         str(CATCH_SYNC_HOT_OPT_CHECK)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=BUILD_TIMEOUT)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run(classes: Path, main: str, args: list[str]) -> subprocess.CompletedProcess:
    java = _resolve_tool("java")
    assert java is not None, "java is required"
    cmd = [java, "-Xverify:all", "-Xmx1g", "-Xms1g", "-XX:ActiveProcessorCount=4",
           "-XX:+UseCompactObjectHeaders",
           "-Dghcjvm.allowUserFfi=true",
           "-Dghcjvm.rts.counters=true",
           "-cp", str(classes), main]
    cmd += args
    return subprocess.run(cmd, capture_output=True, text=True,
                          timeout=RUN_TIMEOUT)


def _metrics(out: str) -> dict[str, float]:
    vals: dict[str, float] = {}
    for line in out.splitlines():
        m = re.match(r"metric (\S+)=(\S+)", line.strip())
        if m:
            vals[m.group(1)] = float(m.group(2))
    return vals


def _touched_java_files() -> list[str] | None:
    """Worktree java edits under jvm/, or None when .git is absent."""
    if not _git_ok():
        return None
    proc = subprocess.run(
        ["git", "status", "--porcelain", "--", "jvm"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    assert proc.returncode == 0, "git status failed"
    touched = [ln for ln in (proc.stdout or "").splitlines()
               if ln.strip() and not ln.startswith("??")]
    return [ln for ln in touched if ln.strip().endswith(".java")]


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
        self.assertTrue(EXCEPTION_FAMILY.is_file(), msg="missing ExceptionFamily.java")
        self.assertTrue(HS_EXCEPTION.is_file(), msg="missing HsException.java")
        self.assertTrue(NEW_CHECK.is_file(), msg="missing RaiseDirectInlineP0Check.java")
        digest = hashlib.sha256(EXCEPTION_FAMILY.read_bytes()).hexdigest()
        self.assertRegex(digest, r"\A[0-9a-f]{64}\Z")
        print("exceptionfamily sha256: " + digest)


class RegressionTests(unittest.TestCase):
    """Regression: the repair sites are present and general."""

    def test_trio_routes_via_raise_user(self) -> None:
        src = EXCEPTION_FAMILY.read_text()
        for primop, placeholder in (("raiseUnderflow#", "underflow"),
                                    ("raiseOverflow#", "overflow"),
                                    ("raiseDivZero#", "divZero")):
            self.assertIn(f'"{primop}"', src, msg=f"missing emitter {primop}")
            self.assertIn(f'"{placeholder}"', src, msg=f"missing placeholder {placeholder}")
        self.assertIn('"raiseUser"', src, msg="trio must route via Fiber.raiseUser")

    def test_no_wrapper_construction_in_family(self) -> None:
        src = EXCEPTION_FAMILY.read_text()
        code = re.sub(r"/\*.*?\*/", "", src, flags=re.DOTALL)
        code = "\n".join(line.split("//")[0] for line in code.splitlines())
        self.assertNotIn("new HsException", code,
                         msg="family must not construct HsException wrappers")
        self.assertNotIn("CD_HS_EXCEPTION", code,
                         msg="dead wrapper constant must retire")
        self.assertNotIn("MT_HS_EXCEPTION", code,
                         msg="dead wrapper init type must retire")
        self.assertNotIn("<init>", code,
                         msg="no constructor invokes remain in the family")

    def test_note_pair_present(self) -> None:
        src = HS_EXCEPTION.read_text()
        self.assertIn("Note [Raise-carrier reuse identity]", src)
        self.assertIn("See Note [Raise-carrier reuse identity]", _doc_text(src))
        fam = EXCEPTION_FAMILY.read_text()
        self.assertIn("See Note [Raise-carrier reuse identity]", _doc_text(fam),
                      msg="emitter must reference the reuse Note")

    def test_lane_scope(self) -> None:
        touched = _touched_java_files()
        if touched is None:
            self.skipTest("no .git present; skipping worktree-scope compare")
        allowed = {f.split("/")[-1] for f in LANE_FILES}
        for line in touched:
            name = line.strip().rsplit(" ", 1)[-1].rsplit("/", 1)[-1]
            self.assertIn(name, allowed,
                          msg=f"unexpected edit outside lane scope: {line}")

    def test_frozen_files_unmodified(self) -> None:
        touched = _touched_java_files()
        if touched is None:
            self.skipTest("no .git present; skipping worktree-scope compare")
        for line in touched:
            for frozen in FROZEN_FILES:
                self.assertFalse(line.strip().endswith(frozen),
                                 msg=f"frozen/sibling file touched: {line}")

    def test_no_benchmark_special_casing(self) -> None:
        # Workload/shape names no source file may key on (INV-QUAL-006).
        workload = ("nofib", "criterion", "benchmark suite",
                    "exception-catch-unwind", "bracket_nev", "modifymvar_nev",
                    "microbenchmark", "sync-profile", "catch-sync",
                    "typed-transfer", "deep-sync", "sync-deep", "p0-ofn",
                    "catch-unwind-p0", "exbench", "slot12", "perf-catch")
        # The lane/check name itself: forbidden in product code, expected in
        # the harness's own identity strings (class, usage, tally, temp dir).
        lane = workload + ("direct-inline-p0", "raise-direct-inline")
        for path in (EXCEPTION_FAMILY, HS_EXCEPTION):
            code = _code_text(path.read_text()).lower()
            for token in lane:
                self.assertNotIn(token, code,
                                 msg=f"benchmark-specific token in {path.name}: {token}")
        harness = _code_text(NEW_CHECK.read_text()).lower()
        for token in workload:
            self.assertNotIn(token, harness,
                             msg=f"benchmark-specific token in {NEW_CHECK.name}: {token}")

    def test_no_new_flags(self) -> None:
        # A new runtime flag would be a new ghcjvm.* system-property read.
        for path in (EXCEPTION_FAMILY, HS_EXCEPTION, NEW_CHECK):
            src = path.read_text()
            props = set(re.findall(r"getProperty\(\s*\"([^\"]+)\"", src))
            props |= set(re.findall(r"getBoolean\(\s*\"([^\"]+)\"", src))
            for prop in props:
                self.assertIn(prop, ("ghcjvm.fastRuntime", "ghcjvm.allowUserFfi"),
                              msg=f"new system property flag: {prop}")
        if FLAG_REGISTRY.is_file():
            registry = FLAG_REGISTRY.read_text()
            self.assertNotIn("raise-direct-inline", registry.lower())
            self.assertNotIn("raise-reuse", registry.lower())


class ProbeCache:
    """Build the committed checks once; run every leg once."""
    _tmpdirs: list = []
    _ready = False
    classes: Path | None = None
    outs: dict[str, subprocess.CompletedProcess] = {}

    @classmethod
    def ensure(cls, test: unittest.TestCase) -> None:
        if cls._ready:
            return
        assert _java_runs(), "java+javac are required"
        tmpdir = tempfile.TemporaryDirectory(prefix="perf-catch-direct-inline-p0-")
        cls._tmpdirs.append(tmpdir)
        cls.classes = _build_check(Path(tmpdir.name))
        legs: dict[str, tuple[str, list[str]]] = {
            "all": ("ghcjvm.compiler.RaiseDirectInlineP0Check", []),
            "emit": ("ghcjvm.compiler.RaiseDirectInlineP0Check", ["emit"]),
            "reuse": ("ghcjvm.compiler.RaiseDirectInlineP0Check", ["reuse"]),
            "neg": ("ghcjvm.compiler.RaiseDirectInlineP0Check", ["neg"]),
            "raise-check": ("ghcjvm.compiler.RaiseCheck", []),
            "catch-unwind-p0": ("ghcjvm.rts.CatchUnwindP0Check", []),
            "catch-sync-hot-opt": ("ghcjvm.rts.CatchSyncHotOptCheck", []),
        }
        for key, (main, leg) in legs.items():
            proc = _run(cls.classes, main, leg)
            assert proc.returncode == 0, (f"probe {key} failed:\n"
                                         + (proc.stdout or "")[-2000:]
                                         + (proc.stderr or "")[-1000:])
            cls.outs[key] = proc
        cls._ready = True


class PositiveTests(unittest.TestCase):
    """Positive (+): reuse emission, wrapper identity, live metrics."""

    @classmethod
    def setUpClass(cls) -> None:
        ProbeCache.ensure(cls)

    def test_emit_leg(self) -> None:
        proc = ProbeCache.outs["emit"]
        self.assertIn("raise-direct-inline-p0", proc.stdout or "")
        self.assertNotIn("FAIL", proc.stdout or "")
        print("emit: all three trio members compile to the reuse shape")

    def test_reuse_leg_identity_and_metrics(self) -> None:
        proc = ProbeCache.outs["reuse"]
        self.assertIn("raise-direct-inline-p0", proc.stdout or "")
        self.assertNotIn("FAIL", proc.stdout or "")
        vals = _metrics(proc.stdout or "")
        ns = vals.get("reuse-ns-per-op", 0.0)
        self.assertGreater(ns, 0.0, msg="non-positive timing")
        print(f"reuse: identical raises share one wrapper at {ns:.1f} ns/op", end="")
        if "reuse-bytes-per-op" in vals:
            print(f", {vals['reuse-bytes-per-op']:.2f} bytes/op")
        else:
            print(" (bytes/op unsupported on this JVM)")

    def test_full_suite_green(self) -> None:
        proc = ProbeCache.outs["all"]
        self.assertIn("raise-direct-inline-p0", proc.stdout or "")
        self.assertNotIn("FAIL", proc.stdout or "")
        print("full suite: all legs green")

    def test_raise_check_still_green(self) -> None:
        proc = ProbeCache.outs["raise-check"]
        self.assertIn("RaiseCheck:", proc.stdout or "")
        print("raise-check: Goal 0024 P4 trio contract intact")

    def test_catch_unwind_p0_still_green(self) -> None:
        proc = ProbeCache.outs["catch-unwind-p0"]
        self.assertIn("catch-unwind-p0", proc.stdout or "")
        self.assertNotIn("FAIL", proc.stdout or "")
        print("catch-unwind-p0: sync unwind trajectory unaffected")

    def test_catch_sync_hot_opt_still_green(self) -> None:
        proc = ProbeCache.outs["catch-sync-hot-opt"]
        self.assertIn("catch-sync-hot-opt", proc.stdout or "")
        self.assertNotIn("FAIL", proc.stdout or "")
        print("catch-sync-hot-opt: sync hot path unaffected")


class NegativeTests(unittest.TestCase):
    """Negative (-): fail-closed boundaries and CLI misuse refusal."""

    @classmethod
    def setUpClass(cls) -> None:
        ProbeCache.ensure(cls)

    def test_neg_leg_green(self) -> None:
        proc = ProbeCache.outs["neg"]
        self.assertIn("raise-direct-inline-p0", proc.stdout or "")
        self.assertNotIn("FAIL", proc.stdout or "")
        print("neg: scrub/alias/shared-carrier boundaries fail closed")

    def test_probe_rejects_misuse(self) -> None:
        assert ProbeCache.classes is not None
        for argv in (["bogus"], ["emit", "extra"], ["reuse", "extra"],
                     ["neg", "extra"], ["emit", "reuse"]):
            proc = _run(ProbeCache.classes,
                        "ghcjvm.compiler.RaiseDirectInlineP0Check", argv)
            self.assertNotEqual(proc.returncode, 0,
                                msg=f"probe accepted {argv}")


if __name__ == "__main__":
    unittest.main()
