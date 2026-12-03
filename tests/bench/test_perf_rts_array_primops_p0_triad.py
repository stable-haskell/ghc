# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for perf-parity-100pct RTS ByteArray/Array/MutVar/MVar hot paths (P0).

What changed (``jvm/rts/src/ghcjvm/rts/`` only, behavior-preserving):

* ``ByteArrayOps.casInt32(Object, ...)``: the generated ``casInt32Array#``
  lane called the ``Object`` overload, which delegated to the typed overload
  and paid a second ``asBA`` validation per call. Both overloads now validate
  exactly once and share the W29AN cover body through the private
  ``casInt32Impl`` (single maintenance point).
* ``ByteArrayOps.mutableByteArrayContents(Object)`` /
  ``byteArrayContents(Object)``: the generated contents-family lanes called
  the ``Object`` overloads, which delegated to the typed overloads (double
  validation). Each now carries its one-line body behind a single validation.
* ``HsArray.copyTo``: the ``ghcjvm.checkPrimBounds`` property read moved
  behind the pure ``n == 0`` probe, so non-empty copies skip the
  ``System.getProperty`` table lookup. The read stays live (tests flip it at
  runtime), so semantics are identical.

100% general-purpose: carrier validation and length probes only, zero
benchmark, symbol, or constant special-casing (INV-QUAL-006). ``MutVar`` /
``MVar`` were audited and deliberately left untouched (single VarHandle ops
and witness-passing slow paths already); their fast paths are covered by the
live probe below. JMM-neutral: validation placement only, no ordering change
(INV-RTS-004); ``frozen``/bounds/lifted precedence untouched.

INV-QUAL-007 triad mapping (all legs live in this module plus the probe):

* regression: the ``Note [Single-validation Object overloads]`` /
  ``Note [Zero-length copy guard order]`` pins plus their ``See Note`` links,
  the single-``asBA`` shape of every touched ``Object`` overload, the intact
  validation inside every typed overload (exception order preserved), the
  ``n == 0``-first guard order, the five-file scope freeze (only the two RTS
  files plus the two new test files may change), the no-benchmark-literal
  scan, and the no-new-flag scan.
* positive (+): live probe -- the committed
  ``ArrayPrimopsHotPathCheck`` runs green under ``-Xverify:all``: Object/typed
  CAS witness and neighbor-preservation parity, contents token parity,
  exact/overlap/slice copies, MutVar/MVar fast-path smoke, and the JMM
  convergence hammers. Slow-leg timing is reported.
* negative (-): the committed check's refusal legs (null carriers, negative
  and out-of-range indices, frozen CAS, unpinned contents, out-of-range
  copies with the flag on and off) fail closed with identical exception
  types on both overloads; the probe run asserts every ``neg-`` line passes.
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
BYTE_ARRAY_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/ByteArrayOps.java"
HS_ARRAY = ROOT / "jvm/rts/src/ghcjvm/rts/HsArray.java"
JAVA_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/ArrayPrimopsHotPathCheck.java"

FLAG_REGISTRY = ROOT / "docs/reports/flag-sprawl-registry.json"

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 600

MARKERS = (
    "Single-validation Object overloads",
    "Zero-length copy guard order",
    "casInt32Impl",
)

# Files in the lane work order: only these may change vs HEAD.
SCOPE_FILES = (
    "ByteArrayOps.java",
    "HsArray.java",
    "ArrayPrimopsHotPathCheck.java",
    "test_perf_rts_array_primops_p0_triad.py",
)

# Never touched by this lane (mission hard constraints + INV-TEST-004).
FORBIDDEN_TOUCHED = (
    "Fiber.java",
    "Scheduler.java",
    "Dispatcher.java",
    "Apply.java",
    "Info.java",
    "StmTxn.java",
)

EXPECTED_NEG_LINES = (
    "ok cas32:neg-",
    "ok contents:neg-",
    "ok hsarray:neg-",
    "ok mvar:neg-",
)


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


def _git_repo() -> bool:
    if not (ROOT / ".git").exists():
        return False
    proc = subprocess.run(["git", "rev-parse", "--is-inside-work-tree"],
                          cwd=str(ROOT), capture_output=True, text=True,
                          timeout=60)
    return proc.returncode == 0 and proc.stdout.strip() == "true"


def _pre_change_parent(marker: str, path: str) -> str | None:
    """Oldest commit introducing MARKER in path, and its first parent (never HEAD)."""
    proc = subprocess.run(
        ["git", "log", "--reverse", "--format=%P", "-S", marker, "--", path],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if proc.returncode != 0:
        return None
    for line in (proc.stdout or "").splitlines():
        parents = line.strip().split()
        if parents:
            return parents[0]
    return None


def _build_classes(tmp: Path) -> Path:
    """Strict-javac the RTS sources plus the committed Java check."""
    javac = _resolve_tool("javac")
    assert javac is not None, "javac is required"
    classes = tmp / "classes"
    classes.mkdir()
    sources = [str(p) for p in sorted(RTS_SRC.rglob("*.java"))
               if p.name != "FingerprintMd5.java"]
    sources.append(str(JAVA_CHECK))
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes)] + sources,
        cwd=str(ROOT), capture_output=True, text=True, timeout=BUILD_TIMEOUT)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run_check(classes: Path) -> subprocess.CompletedProcess:
    java = _resolve_tool("java")
    assert java is not None, "java is required"
    cmd = [java, "-Xmx1g", "-Xverify:all", "-XX:ActiveProcessorCount=4",
           "--enable-native-access=ALL-UNNAMED",
           "-cp", str(classes), "ghcjvm.rts.ArrayPrimopsHotPathCheck"]
    return subprocess.run(cmd, capture_output=True, text=True,
                          timeout=RUN_TIMEOUT)


def _method_region(src: str, start: str, end: str) -> str:
    i = src.index(start)
    j = src.index(end, i)
    return src[i:j]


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
        for path in (BYTE_ARRAY_OPS, HS_ARRAY, JAVA_CHECK):
            self.assertTrue(path.is_file(), msg=f"missing {path.name}")
        print("bytearrayops sha256: "
              + hashlib.sha256(BYTE_ARRAY_OPS.read_bytes()).hexdigest())
        print("hsarray sha256: "
              + hashlib.sha256(HS_ARRAY.read_bytes()).hexdigest())


class RegressionTests(unittest.TestCase):
    """Regression: the single-validation refactor sites are present."""

    def test_notes_present_and_linked(self) -> None:
        ops = BYTE_ARRAY_OPS.read_text()
        self.assertIn("Note [Single-validation Object overloads]", ops)
        self.assertGreaterEqual(
            ops.count("See Note [Single-validation Object overloads]"), 4,
            msg="Note must be linked from the touched overloads")
        hs = HS_ARRAY.read_text()
        self.assertIn("Note [Zero-length copy guard order]", hs)
        self.assertGreaterEqual(
            hs.count("See Note [Zero-length copy guard order]"), 1,
            msg="Note must be linked from copyTo")

    def test_object_overloads_single_validation(self) -> None:
        ops = BYTE_ARRAY_OPS.read_text()
        # casInt32 Object overload delegates to the shared impl, not the
        # typed overload (which would re-validate).
        obj_cas = _method_region(
            ops, "public static long casInt32(Object ba,",
            "public static long casInt32(ByteArray ba,")
        self.assertIn("casInt32Impl(asBA(ba)", obj_cas)
        self.assertNotIn("return casInt32(asBA(ba)", obj_cas)
        self.assertIn("private static long casInt32Impl(ByteArray a,", ops)
        # Contents Object overloads carry their one-line bodies directly.
        self.assertIn("return asBA(ba).mutableContents();", ops)
        self.assertIn("return asBA(ba).immutableContents();", ops)
        self.assertNotIn("return mutableByteArrayContents(asBA(ba));", ops)
        self.assertNotIn("return byteArrayContents(asBA(ba));", ops)

    def test_typed_overloads_keep_validation(self) -> None:
        ops = BYTE_ARRAY_OPS.read_text()
        typed_cas = _method_region(
            ops, "public static long casInt32(ByteArray ba,",
            "private static long casInt32Impl(")
        self.assertIn("casInt32Impl(asBA(ba)", typed_cas,
                      msg="typed overload must still validate (order first)")
        for name in ("mutableByteArrayContents(ByteArray ba)",
                     "byteArrayContents(ByteArray ba)"):
            region = _method_region(ops, f"public static Addr {name}", "}")
            self.assertIn("asBA(ba)", region,
                          msg=f"typed {name} must still validate")

    def test_guard_order(self) -> None:
        hs = HS_ARRAY.read_text()
        region = _method_region(
            hs, "public void copyTo(HsArray dest,", "System.arraycopy")
        self.assertIn("n == 0 && Boolean.getBoolean(\"ghcjvm.checkPrimBounds\")",
                      region,
                      msg="pure length probe must precede the property read")

    def test_additive_vs_pre_change_parent(self) -> None:
        if not _git_repo():
            self.skipTest("no git worktree (history compare skipped)")
        for marker, path in (("casInt32Impl",
                              "jvm/rts/src/ghcjvm/rts/ByteArrayOps.java"),
                             ("Zero-length copy guard order",
                              "jvm/rts/src/ghcjvm/rts/HsArray.java")):
            parent = _pre_change_parent(marker, path)
            if parent is None:
                print(f"history: marker {marker!r} not yet in git "
                      f"(change uncommitted; compare skipped)")
                continue
            proc = subprocess.run(["git", "cat-file", "-t", parent],
                                  cwd=str(ROOT), capture_output=True,
                                  text=True, timeout=60)
            self.assertEqual(proc.stdout.strip(), "commit",
                             msg=f"parent {parent} is not a commit")
            print(f"history: marker {marker!r} parent {parent}")

    def test_scope_frozen(self) -> None:
        if not _git_repo():
            self.skipTest("no git worktree (scope compare skipped)")
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--", "jvm/rts/src",
             "jvm/rts/test", "tests/bench"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, msg="git status failed")
        touched = [ln for ln in (proc.stdout or "").splitlines()
                   if ln.strip() and not ln.startswith("??")]
        for line in touched:
            for name in FORBIDDEN_TOUCHED:
                if line.strip().endswith(name):
                    self.fail(f"lane touched forbidden file: {line}")
            if "benchmarks/suite" in line:
                self.fail(f"lane touched benchmark corpus: {line}")
        java_touched = [ln for ln in touched
                        if ln.strip().endswith(".java")]
        for line in java_touched:
            self.assertTrue(
                any(line.strip().endswith(n) for n in SCOPE_FILES),
                msg=f"unexpected RTS edit: {line}")

    def test_no_benchmark_special_casing(self) -> None:
        for path in (BYTE_ARRAY_OPS, HS_ARRAY, JAVA_CHECK):
            src = path.read_text()
            src = re.sub(r"/\*.*?\*/", "", src, flags=re.DOTALL)
            code = "\n".join(
                line.split("//")[0] for line in src.splitlines()).lower()
            for token in ("nofib", "criterion", "benchmark suite",
                          "microbenchmark", "benchmark-name", "hot-methods",
                          "perfname", "benchname"):
                self.assertNotIn(token, code,
                                 msg=f"benchmark-specific token in "
                                     f"{path.name}: {token}")

    def test_no_new_flags(self) -> None:
        for path in (BYTE_ARRAY_OPS, HS_ARRAY):
            src = path.read_text()
            props = set(re.findall(r'getBoolean\("([^"]+)"\)', src))
            for prop in props:
                self.assertTrue(
                    prop in ("ghcjvm.checkPrimBounds", "ghcjvm.allowUserFfi")
                    or not prop.startswith("ghcjvm."),
                    msg=f"new flag read in {path.name}: {prop}")
        check_src = JAVA_CHECK.read_text()
        # The check flips ghcjvm.checkPrimBounds and restores it; it must not
        # touch any other property.
        self.assertNotIn("allowUserFfi", check_src)
        for prop in re.findall(r'System\.(?:set|clear)Property\("([^"]+)"',
                               check_src):
            self.assertEqual(prop, "ghcjvm.checkPrimBounds",
                             msg=f"check touches property: {prop}")
        if FLAG_REGISTRY.is_file():
            registry = FLAG_REGISTRY.read_text()
            self.assertNotIn("array-primops", registry.lower())
            self.assertNotIn("single-validation", registry.lower())

    def test_strict_javac_release_25(self) -> None:
        tmpdir = tempfile.TemporaryDirectory(prefix="array-primops-p0-")
        self.addCleanup(tmpdir.cleanup)
        classes = _build_classes(Path(tmpdir.name))
        self.assertTrue((classes / "ghcjvm/rts/ByteArrayOps.class").is_file())
        self.assertTrue(
            (classes / "ghcjvm/rts/ArrayPrimopsHotPathCheck.class").is_file())
        print("strict javac --release 25 -Xlint:all -Werror ok")


class ProbeCache:
    _tmpdirs: list = []
    _ready = False
    classes: Path | None = None
    proc: subprocess.CompletedProcess | None = None
    elapsed_s: float = 0.0

    @classmethod
    def ensure(cls, test: unittest.TestCase) -> None:
        if cls._ready:
            assert cls.proc is not None
            return
        assert _java_runs(), "java+javac are required"
        tmpdir = tempfile.TemporaryDirectory(prefix="array-primops-p0-run-")
        cls._tmpdirs.append(tmpdir)
        import time
        t0 = time.monotonic()
        cls.classes = _build_classes(Path(tmpdir.name))
        cls.proc = _run_check(cls.classes)
        cls.elapsed_s = time.monotonic() - t0
        cls._ready = True


class PositiveTests(unittest.TestCase):
    """Positive (+): the live probe engages every repaired lane."""

    @classmethod
    def setUpClass(cls) -> None:
        ProbeCache.ensure(cls)

    def test_probe_all_green(self) -> None:
        proc = ProbeCache.proc
        assert proc is not None
        self.assertEqual(proc.returncode, 0,
                         msg="probe failed:\n" + (proc.stdout or "")[-3000:]
                         + "\n" + (proc.stderr or "")[-2000:])
        out = proc.stdout or ""
        self.assertNotIn("FAIL ", out, msg="probe reported failures")
        m = re.search(r"array-primops-hotpath-cases (\d+)", out)
        self.assertIsNotNone(m, msg="missing summary line")
        assert m is not None
        total = int(m.group(1))
        self.assertEqual(total, 54, msg=f"expected 54 checks, ran {total}")
        print(f"probe cases passed: {total}")

    def test_parity_engaged(self) -> None:
        out = (ProbeCache.proc.stdout or "") if ProbeCache.proc else ""
        for token in ("ok cas32:parity-miss",
                      "ok cas32:object-neighbor-lane",
                      "ok contents:mutable-token-parity",
                      "ok contents:immutable-token-parity",
                      "ok hsarray:copy-exact",
                      "ok hsarray:copy-zero-skips",
                      "ok mutvar:jmm-converge",
                      "ok mvar:bank-scrubbed",
                      "ok mvar:jmm-pingpong"):
            self.assertIn(token, out, msg=f"probe missed {token}")

    def test_timing_reported(self) -> None:
        print(f"probe wall (build+run): {ProbeCache.elapsed_s:.1f}s")
        self.assertGreater(ProbeCache.elapsed_s, 0.0)


class NegativeTests(unittest.TestCase):
    """Negative (-): refusal legs fail closed on both overloads."""

    @classmethod
    def setUpClass(cls) -> None:
        ProbeCache.ensure(cls)

    def test_refusals_present(self) -> None:
        out = (ProbeCache.proc.stdout or "") if ProbeCache.proc else ""
        for prefix in EXPECTED_NEG_LINES:
            hits = [ln for ln in out.splitlines() if prefix in ln]
            self.assertGreaterEqual(len(hits), 3,
                                    msg=f"too few {prefix} legs: {hits}")
        print("negative legs: "
              + ", ".join(f"{p}ok" for p in EXPECTED_NEG_LINES))

    def test_exception_parity_tokens(self) -> None:
        ops = BYTE_ARRAY_OPS.read_text()
        for token in ("not a ByteArray", "IndexOutOfBoundsException(",
                      "IllegalArgumentException("):
            self.assertIn(token, ops)


if __name__ == "__main__":
    unittest.main(verbosity=2)
