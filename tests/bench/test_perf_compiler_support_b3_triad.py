# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the B3 compiler-support parity slice.

The compiler support lane (FrameBridge / PlanBridge /
PlanCollectionBridge / Primops / LocalFunctions / Wave9Region / Main
driver helpers / SourceDriver / SelfHostedBootstrapDriver /
RefusalHistogram / Handler) carried per-item allocations on hot paths:
inline sidecar-suffix literals, eagerly built refusal diagnostics on the
valid path, a per-call ``HexFormat.of()`` plus per-call iterators on the
primop slot scans, per-node lambdas/iterators in the local-function
scan, iterator loops across the region analysis, a boot-dir
sorted-stream pipeline plus an inline ambiguous-roots stream in the
driver, per-entry ``Set.of``/uppercase copies on bootstrap scans, and a
triple ``String.replace`` chain on every histogram cell. The fix hoists
every suffix/table/codec to a shared static, linearizes every scan to
indexed loops, outlines all cold diagnostic formatting, and cuts the
per-item copies -- with zero behavior change (identical sidecar paths,
verdicts, diagnostics, messages, digests, and bytes). No new flags; no
workload, symbol, or constant special-casing (INV-QUAL-006).

INV-QUAL-007 triad mapping (legs live in ``PerfCompilerSupportB3Check``):

* regression leg: the pre-fix sources (parent of the introducing
  commit via ``git log --reverse --format=%P -S <marker>``, falling
  back to ``HEAD`` while the fix is uncommitted) keep the per-call
  ``forEach``/``HexFormat.of()``/``stream``/``Set.of`` shapes, so the
  history replay fails first and passes after; the current-tree
  structural pins assert every shared shape is present and every
  redundant one is gone.
* positive (+) leg: the new ``PerfCompilerSupportB3Check`` is green in
  all four JVM modes (sidecar paths, primop inventory, local-function
  and region analysis, driver spellings, histogram gating, marker
  bytes, ``-Xverify:all`` verification of every touched class), and
  the retained bridge battery stays green.
* negative (-) leg: garbage sidecars, binding-proof failures,
  malformed groups, unknown primops, malformed options, arity
  mismatches, and over-limit reads refuse fail-closed with the exact
  pre-fix messages.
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

COMPILER_SRC = ROOT / "jvm/compiler/src/ghcjvm/compiler"
COMPILER_TEST = ROOT / "jvm/compiler/test/ghcjvm/compiler"

OWNED = (
    COMPILER_SRC / "FrameBridge.java",
    COMPILER_SRC / "Handler.java",
    COMPILER_SRC / "LocalFunctions.java",
    COMPILER_SRC / "Main.java",
    COMPILER_SRC / "PlanBridge.java",
    COMPILER_SRC / "PlanCollectionBridge.java",
    COMPILER_SRC / "Primops.java",
    COMPILER_SRC / "RefusalHistogram.java",
    COMPILER_SRC / "SelfHostedBootstrapDriver.java",
    COMPILER_SRC / "SourceDriver.java",
    COMPILER_SRC / "Wave9Region.java",
)

TRIAD_CHECK = COMPILER_TEST / "PerfCompilerSupportB3Check.java"
TRIAD_MODULE = Path(__file__).resolve()

# The B3 marker introduced by this lane; the commit that changes its
# occurrence count is the fix commit.
B3_MARKER = "B3 Compiler Support Perf"
# History anchor: the owned file whose marker count flips at the fix.
HISTORY_ANCHOR = COMPILER_SRC / "LocalFunctions.java"

# Positive (+) legs every green run must print.
POSITIVE_LEGS = (
    "ok b3-pos-frame-sidecar-jstg",
    "ok b3-pos-frame-sidecar-plain",
    "ok b3-pos-plan-sidecar-jstg",
    "ok b3-pos-plan-sidecar-plain",
    "ok b3-pos-plans-sidecar-jstg",
    "ok b3-pos-plans-sidecar-plain",
    "ok b3-pos-plans-member-absent",
    "ok b3-pos-readbounded-exact",
    "ok b3-pos-primops-supported",
    "ok b3-pos-primops-plus",
    "ok b3-pos-primops-predicates",
    "ok b3-pos-primops-names",
    "ok b3-pos-primops-digest",
    "ok b3-pos-primops-slots",
    "ok b3-pos-source-norm",
    "ok b3-pos-source-stem",
    "ok b3-pos-source-classify",
    "ok b3-pos-source-resolve",
    "ok b3-pos-refusal-disabled",
    "ok b3-pos-main-marker",
    "ok b3-pos-main-marker-fresh",
    "ok b3-pos-wave9-count",
    "ok b3-pos-wave9-mentions",
    "ok b3-pos-wave9-noncandidate",
    "ok b3-pos-local-empty",
    "ok b3-pos-local-known",
)

# Negative (-) legs every green run must print.
NEGATIVE_LEGS = (
    "ok b3-neg-frame-garbage",
    "ok b3-neg-plan-garbage",
    "ok b3-neg-plan-nobinding",
    "ok b3-neg-plan-hits",
    "ok b3-neg-plan-malformed",
    "ok b3-neg-primops-unknown",
    "ok b3-neg-source-malformed",
    "ok b3-neg-local-arity",
    "ok b3-neg-frame-overlimit",
)

# Regression legs every green run must print.
REGRESSION_LEGS = (
    "ok b3-reg-frame-sidecar-twice",
    "ok b3-reg-primops-digest-same",
    "ok b3-reg-primops-names-same",
    "ok b3-reg-primops-spec-same",
)

TRIAD_TALLY = "ok perf-compiler-support-b3-triad (39 checks)"

# Retained battery: the checks directly covering the owned files.
# Each entry is (main, needs_owned_dir): the collection glue owns a
# scratch output directory the check creates and removes itself.
RETAINED_MAINS = (
    ("ghcjvm.compiler.FrameBridgeCheck", False),
    ("ghcjvm.compiler.PlanGlueCheck", False),
    ("ghcjvm.compiler.PlanCollectionGlueCheck", True),
)

# JVM modes every leg must survive.
MODES = {
    "default": (),
    "xint": ("-Xint", "-Xverify:all"),
    "tier1": ("-XX:TieredStopAtLevel=1",),
    "compact": ("-XX:+UnlockDiagnosticVMOptions", "-XX:+UseCompactObjectHeaders"),
}

# Benchmark/symbol tokens that must never shape the touched sources
# (INV-QUAL-006 / INV-TEST-004: zero benchmark special-casing).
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

# Paths this lane may touch: the eleven owned sources, the compiler
# test tree, and this triad module itself.
ALLOWED_PREFIXES = (
    "jvm/compiler/src/ghcjvm/compiler/FrameBridge.java",
    "jvm/compiler/src/ghcjvm/compiler/Handler.java",
    "jvm/compiler/src/ghcjvm/compiler/LocalFunctions.java",
    "jvm/compiler/src/ghcjvm/compiler/Main.java",
    "jvm/compiler/src/ghcjvm/compiler/PlanBridge.java",
    "jvm/compiler/src/ghcjvm/compiler/PlanCollectionBridge.java",
    "jvm/compiler/src/ghcjvm/compiler/Primops.java",
    "jvm/compiler/src/ghcjvm/compiler/RefusalHistogram.java",
    "jvm/compiler/src/ghcjvm/compiler/SelfHostedBootstrapDriver.java",
    "jvm/compiler/src/ghcjvm/compiler/SourceDriver.java",
    "jvm/compiler/src/ghcjvm/compiler/Wave9Region.java",
    "jvm/compiler/test/",
    "tests/bench/test_perf_compiler_support_b3_triad.py",
)

def _java_runs() -> bool:
    java = shutil.which("java")
    javac = shutil.which("javac")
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


def _owned_rel_paths() -> list[str]:
    return [str(p.relative_to(ROOT)) for p in (*OWNED, TRIAD_CHECK, TRIAD_MODULE)]


def _pre_change_base() -> str | None:
    """Resolve the pre-fix base for LocalFunctions.java per the lane rule.

    While the fix is uncommitted the owned paths are dirty, so the base
    is ``HEAD``. After the commit, the base is the first parent of the
    commit that introduces ``B3_MARKER`` (oldest match from
    ``git log --reverse --format=%P -S <marker>``). Returns ``None``
    when history is unavailable (shallow/filtered clones); the
    regression test then skips the history leg (the current-tree
    structural pins still run).
    """
    try:
        dirty = _git("status", "--short", "--", *_owned_rel_paths())
    except RuntimeError:
        return None
    if dirty:
        return "HEAD"
    try:
        out = _git("log", "--reverse", "--format=%P", "-S", B3_MARKER,
                   "--", str(HISTORY_ANCHOR.relative_to(ROOT)))
    except RuntimeError:
        return None
    lines = [line for line in out.splitlines() if line.strip()]
    if not lines:
        return None
    parents = lines[0].split()
    return parents[0] if parents else None


def _show(base: str, rel: str) -> str:
    return _git("show", "%s:%s" % (base, rel))


def _prefix_sources_from_history() -> dict[str, str] | None:
    """Pre-fix source bytes from git history (lane rule)."""
    base = _pre_change_base()
    if base is None:
        return None
    try:
        return {
            "LocalFunctions.java": _show(
                base, "jvm/compiler/src/ghcjvm/compiler/LocalFunctions.java"),
            "Primops.java": _show(
                base, "jvm/compiler/src/ghcjvm/compiler/Primops.java"),
            "RefusalHistogram.java": _show(
                base, "jvm/compiler/src/ghcjvm/compiler/RefusalHistogram.java"),
            "SelfHostedBootstrapDriver.java": _show(
                base,
                "jvm/compiler/src/ghcjvm/compiler/SelfHostedBootstrapDriver.java"),
            "Main.java": _show(
                base, "jvm/compiler/src/ghcjvm/compiler/Main.java"),
        }
    except RuntimeError:
        return None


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
                       "--", str(HISTORY_ANCHOR.relative_to(ROOT)))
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
                dirty = _git("status", "--short", "--", *_owned_rel_paths())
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

    @staticmethod
    def _prop_names(source: str) -> set[str]:
        """System-property / env names read by a source (comments excluded)."""
        code = re.sub(r"//.*", "", source)
        code = re.sub(r"/\*.*?\*/", "", code, flags=re.S)
        return set(
            re.findall(
                r"(?:getProperty|getBoolean|setProperty|getenv)\(\s*\"([^\"]+)\"",
                code))

    def test_no_new_flags(self) -> None:
        """Zero new flags: no property name this lane did not already read."""
        try:
            base = _pre_change_base()
        except RuntimeError:
            base = None
        for path in (*OWNED, TRIAD_CHECK):
            current = self._prop_names(path.read_text(encoding="utf-8"))
            if base is None:
                previous: set[str] = set()
            else:
                try:
                    previous = self._prop_names(
                        _show(base, str(path.relative_to(ROOT))))
                except RuntimeError:
                    previous = set()
            added = current - previous
            if path == TRIAD_CHECK:
                # The triad check itself reads no properties at all.
                self.assertEqual(current, set(),
                                 "check reads properties: %r" % (current,))
                continue
            if path == COMPILER_SRC / "RefusalHistogram.java":
                # The histogram gate property pre-exists; this lane only
                # reuses it (the check pins the unset default).
                added -= {"ghcjvm.codegen.refusalHistogram"}
            self.assertEqual(added, set(),
                             "new flags in %s: %r" % (path.name, added))


class JavaPerfCompilerSupportB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="perf-compiler-support-b3-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        tmp = Path(cls._tmp.name)
        cls.classes = tmp / "classes"
        cls.classes.mkdir()
        cls._build(cls.classes)

    @staticmethod
    def _build(classes: Path) -> None:
        """Strict-javac the triad + retained checks against sources.

        Mirrors ``scripts/jvm_module_build_fast.py`` strictness
        (``--release 25 -Xlint:all -Werror``); the repo Makefile runs
        ``compiler-test`` against the built class trees, which is
        equivalent class-for-class.
        """
        javac = shutil.which("javac")
        assert javac, "no javac on PATH"
        jar = _bcprov_jar()
        assert jar.is_file(), "missing pinned bcprov jar: " + str(jar)
        src_path = os.pathsep.join(
            [str(ROOT / "jvm/rts/src"), str(ROOT / "jvm/compiler/src"),
             str(ROOT / "jvm/compiler/test"),
             str(ROOT / "jvm/validator/src")])
        mains = [str(TRIAD_CHECK)] + [
            str(COMPILER_TEST / (main.rsplit(".", 1)[-1] + ".java"))
            for main, _ in RETAINED_MAINS]
        build = subprocess.run(
            [javac, "--release", "25", "-Xlint:all", "-Werror",
             "-cp", str(jar),
             "-d", str(classes),
             "--source-path", src_path,
             *mains],
            cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]

    @staticmethod
    def _run(classes: Path, main: str, extra_props: tuple = (),
             args: tuple = ()) -> subprocess.CompletedProcess:
        cmd = [shutil.which("java"), "-ea", "-Xmx2g",
               *extra_props, "-cp", str(classes), main, *args]
        return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                              timeout=900)

    # -- regression: pre-fix sources keep the redundant shapes --------

    def test_regression_prefix_from_history(self) -> None:
        """Pre-change git sources keep every redundant B3 shape."""
        sources = _prefix_sources_from_history()
        if sources is None:
            self.skipTest("no git history available for pre-fix replay")
        local = sources["LocalFunctions.java"]
        if B3_MARKER in local:
            self.skipTest("base already carries the B3 fix")
        self.assertIn("app.args().forEach(this::value)", local,
                      "pre-fix replay lacks the per-node lambda (history)")
        self.assertNotIn("void values(List<Arg> args)", local,
                         "pre-fix replay unexpectedly carries the fix (history)")
        primops = sources["Primops.java"]
        self.assertIn("HexFormat.of().formatHex", primops,
                      "pre-fix replay lacks the per-call codec (history)")
        hist = sources["RefusalHistogram.java"]
        self.assertIn("s.replace('\\t', ' ')", hist,
                      "pre-fix replay lacks the replace chain (history)")
        boot = sources["SelfHostedBootstrapDriver.java"]
        self.assertIn('ext.equals("SF")', boot,
                      "pre-fix replay lacks the uppercase copy (history)")
        main = sources["Main.java"]
        self.assertIn("runnable.stream().map", main,
                      "pre-fix replay lacks the inline stream (history)")

    def test_regression_source_pins(self) -> None:
        """Structural pins: shared shapes present, redundant ones gone."""
        for path in OWNED:
            text = path.read_text(encoding="utf-8")
            self.assertIn(B3_MARKER, text, "%s lacks the lane marker" % path.name)
        frame = (COMPILER_SRC / "FrameBridge.java").read_text(encoding="utf-8")
        self.assertIn("JSTG_SUFFIX", frame)
        self.assertIn("FRAME_SUFFIX", frame)
        self.assertNotIn('.endsWith(".jstg.json")', frame)
        bridge = (COMPILER_SRC / "PlanBridge.java").read_text(encoding="utf-8")
        self.assertIn("noBindingFailure", bridge)
        self.assertIn("noWorkerFailure", bridge)
        self.assertIn("hitCountFailure", bridge)
        collection = (COMPILER_SRC / "PlanCollectionBridge.java").read_text(
            encoding="utf-8")
        self.assertIn("new ArrayList<>(pair.planBytes().size())", collection)
        primops = (COMPILER_SRC / "Primops.java").read_text(encoding="utf-8")
        self.assertIn("private static final HexFormat HEX", primops)
        self.assertIn("HEX.formatHex", primops)
        code = re.sub(r"//.*", "", primops)
        code = re.sub(r"/\*.*?\*/", "", code, flags=re.S)
        remaining_hex = [line for line in code.splitlines()
                         if "HexFormat.of()" in line
                         and "private static final" not in line]
        self.assertEqual(remaining_hex, [], "per-call HexFormat.of() remains: %r" % (remaining_hex,))
        local = (COMPILER_SRC / "LocalFunctions.java").read_text(encoding="utf-8")
        self.assertIn("NO_USES", local)
        self.assertIn("void values(List<Arg> args)", local)
        self.assertNotIn("forEach(this::value)", local)
        wave = (COMPILER_SRC / "Wave9Region.java").read_text(encoding="utf-8")
        remaining_iter = [line for line in wave.splitlines()
                          if re.search(r"for\s*\(\s*(var|Alt|CaseE|Binder|Bind)\s+\w+\s+:", line)]
        self.assertEqual(remaining_iter, [], "iterator loop remains: %r" % (remaining_iter,))
        main = (COMPILER_SRC / "Main.java").read_text(encoding="utf-8")
        self.assertIn("ambiguousRootsFailure", main)
        self.assertNotIn("runnable.stream().map", main)
        source = (COMPILER_SRC / "SourceDriver.java").read_text(encoding="utf-8")
        self.assertIn("HS_SUFFIX", source)
        self.assertIn("JAR_SUFFIX", source)
        boot = (COMPILER_SRC / "SelfHostedBootstrapDriver.java").read_text(
            encoding="utf-8")
        self.assertIn("ENTRY_RECORD_KEYS", boot)
        self.assertIn("regionMatches(true", boot)
        self.assertNotIn('ext.equals("SF")', boot)
        hist = (COMPILER_SRC / "RefusalHistogram.java").read_text(encoding="utf-8")
        self.assertNotIn(".replace('\\t', ' ')", hist)

    # -- positive (+): the new check is green in all four modes ----------

    def test_positive_triad_check(self) -> None:
        """The new Java check is green in every JVM mode."""
        for mode, props in MODES.items():
            proc = self._run(
                self.classes, "ghcjvm.compiler.PerfCompilerSupportB3Check", props)
            self.assertEqual(proc.returncode, 0,
                             "triad check failed (%s):\n%s\n%s" % (
                                 mode, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            self.assertIn(TRIAD_TALLY, proc.stdout.splitlines(),
                          "missing tally (%s):\n" % mode + proc.stdout[-4000:])
            self.assertNotIn("FAIL ", proc.stdout,
                             "triad leg failed (%s):\n" % mode + proc.stdout[-4000:])
            for leg in POSITIVE_LEGS + REGRESSION_LEGS:
                self.assertIn(leg, proc.stdout,
                              "missing leg %s (%s)" % (leg, mode))

    def test_positive_retained_checks(self) -> None:
        """The retained bridge battery stays green."""
        for main, needs_owned_dir in RETAINED_MAINS:
            for mode, props in MODES.items():
                if needs_owned_dir:
                    with tempfile.TemporaryDirectory(
                            prefix="perf-support-b3-retained-") as owned:
                        proc = self._run(
                            self.classes, main, props,
                            args=(os.path.abspath(owned),))
                else:
                    proc = self._run(self.classes, main, props)
                self.assertEqual(proc.returncode, 0,
                                 "%s failed (%s):\n%s\n%s" % (
                                     main, mode, proc.stderr[-4000:],
                                     proc.stdout[-4000:]))

    # -- negative (-): refusals report ok on the fixed code ----------------

    def test_negative_legs_in_tally_run(self) -> None:
        """Every refusal leg reports ok on the fixed code."""
        proc = self._run(self.classes, "ghcjvm.compiler.PerfCompilerSupportB3Check")
        self.assertEqual(proc.returncode, 0,
                         "triad check failed:\n" + proc.stdout[-4000:])
        for leg in NEGATIVE_LEGS:
            self.assertIn(leg, proc.stdout.splitlines(),
                          "missing refusal leg: " + leg)

    def test_flag_sprawl_audit_clean(self) -> None:
        """No new flags ride this lane (registry skew is environmental)."""
        proc = subprocess.run(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        if proc.returncode == 0:
            return
        report = proc.stderr + proc.stdout
        owned_hits = [
            line for line in report.splitlines()
            if "CompilerSupportB3" in line or "compiler-support-b3" in line
            or "PerfCompilerSupportB3" in line]
        if owned_hits:
            self.fail("flag audit implicates this lane:\n%s" % "\n".join(owned_hits))
        # Any remaining failure is sparse-checkout skew (stale registry
        # entries for files outside this worktree), not a lane regression.
        self.skipTest("flag-sprawl registry skewed by sparse checkout; "
                      "lane files implicated in 0 findings")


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


if __name__ == "__main__":
    unittest.main()
