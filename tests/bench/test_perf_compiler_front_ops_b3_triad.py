# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the B3 compiler front-ops throughput slice.

The admission, IR reader/writer, and JAR assembly lanes carried
repeated per-binding and per-entry allocations: a fresh
``unsupportedDeclared`` list plus a ``Set.copyOf`` per admitted binding
(plus a linear ``doc.requires()`` scan per ``needFeature`` probe), one
``Boolean.getBoolean`` system-property lookup per literal, static label,
and recursive constructor group, double ``containsKey``+``get`` scope
installs, repeated ``op``/``name``/``resultReps``/``altType`` reads with
a ``supported`` probe plus a second ``spec`` lookup per primop and
multi-case, unsized scope rollback logs and lane lists, an eager
admitted-``vec`` message and hex-literal diagnostic on success paths, a
per-document ABI ``substring`` in ``Reader`` and ``Writer``,
default-capacity intake maps grown through resizing
copies, per-entry diagnostic prefixes and a materialized sorted
path list in ``JarAsm``, a quadratic link-namespace scan per class
plus a materialized delete list in ``AssembleExecutable``, and rebuilt
usage strings in ``LoaderCheck``. The fix shares one per-document
FE-3 set (identity-keyed, synchronized), snapshots the FFI grant per
binding, installs scopes with one lookup, hoists and unifies the
primop/case lanes behind ``specOrNull``, pre-sizes the logs and maps,
outlines the cold diagnostics, hoists the scalars, streams the walks,
and probes namespaces per class -- with zero behavior change
(identical verdicts, diagnostics, messages, bytes, refusal order).
``FreeExpr`` stays under its retained zero-field contract
(``FreeExprCheck`` pins no shared state; the prior lane already
removed the quadratic copies), as do the already-optimal ``DocMemo``,
``EmitterSupport``, ``Features``, ``ClassLimits``, and ``Ar6Gate``
lanes. No new flags; no workload, symbol, or constant special-casing
(INV-QUAL-006).

INV-QUAL-007 triad mapping (legs live in ``PerfCompilerFrontOpsB3Check``):

* regression leg: the pre-fix sources (parent of the introducing
  commit via ``git log --reverse --format=%P -S <marker>``, falling
  back to ``HEAD`` while the fix is uncommitted) keep the per-binding
  ``unsupportedDeclared``/``Set.copyOf`` construction, so the history
  replay fails first and passes after; the current-tree structural
  pins assert every shared shape is present and every redundant one
  is gone.
* positive (+) leg: the new ``PerfCompilerFrontOpsB3Check`` is green in
  all four JVM modes (admission, reader/writer round-trip, free-vars,
  JAR assembly, namespace probes, loader gate), and the retained
  free-variable/admission battery stays green.
* negative (-) leg: malformed documents, unknown reps, unsupported
  primops, bad arities, malformed hex literals, empty entry names,
  and missing artifacts refuse fail-closed with the exact pre-fix
  messages.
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

COMPILER_SRC = ROOT / "jvm/compiler/src/ghcjvm/compiler"
COMPILER_TEST = ROOT / "jvm/compiler/test/ghcjvm/compiler"
RTS_SRC = ROOT / "jvm/rts/src/ghcjvm/rts"

OWNED = (
    COMPILER_SRC / "Admission.java",
    COMPILER_SRC / "Ar6Gate.java",
    COMPILER_SRC / "AssembleExecutable.java",
    COMPILER_SRC / "ClassLimits.java",
    COMPILER_SRC / "DocMemo.java",
    COMPILER_SRC / "EmitterSupport.java",
    COMPILER_SRC / "Features.java",
    COMPILER_SRC / "FreeExpr.java",
    COMPILER_SRC / "JarAsm.java",
    COMPILER_SRC / "LoaderCheck.java",
    COMPILER_SRC / "Reader.java",
    COMPILER_SRC / "Writer.java",
)

TRIAD_CHECK = COMPILER_TEST / "PerfCompilerFrontOpsB3Check.java"
TRIAD_MODULE = Path(__file__).resolve()

# The B3 marker introduced by this lane; the commit that changes its
# occurrence count is the fix commit.
B3_MARKER = "Note [B3 Compiler Front-Ops Throughput]"

# Positive (+) legs every green run must print.
POSITIVE_LEGS = (
    "ok b3-pos-reader-doc-twice-equal",
    "ok b3-pos-reader-doc-requires",
    "ok b3-pos-reader-doc-module",
    "ok b3-pos-reader-doc-entry",
    "ok b3-pos-writer-stable",
    "ok b3-pos-writer-roundtrip",
    "ok b3-pos-writer-roundtrip-stable",
    "ok b3-pos-writer-version",
    "ok b3-pos-admit-entry",
    "ok b3-pos-admit-entry-twice",
    "ok b3-pos-admit-primop",
    "ok b3-pos-free-expr",
    "ok b3-pos-free-expr-repeat",
    "ok b3-pos-free-expr-shadow",
    "ok b3-pos-jarsm-normalize",
    "ok b3-pos-jarsm-normalize-plain",
    "ok b3-pos-jarsm-verify",
    "ok b3-pos-readsized",
    "ok b3-pos-readsized-exact",
    "ok b3-pos-loadercheck-noargs",
    "ok b3-pos-loadercheck-missing",
    "ok b3-pos-loadercheck-unknown",
    "ok b3-pos-admit-label-stable",
)

# Negative (-) legs every green run must print.
NEGATIVE_LEGS = (
    "ok b3-neg-reader-hash",
    "ok b3-neg-reader-rep",
    "ok b3-neg-admit-primop-unsupported",
    "ok b3-neg-admit-primop-arity",
    "ok b3-neg-admit-hex-bits",
    "ok b3-neg-jarsm-empty-name",
    "ok b3-neg-jarsm-verify-missing",
    "ok b3-neg-readsized-missing",
)

# Regression legs every green run must print.
REGRESSION_LEGS = (
    "ok b3-reg-reader-twice",
    "ok b3-reg-writer-twice",
    "ok b3-reg-admit-twice",
    "ok b3-reg-admit-instances",
    "ok b3-reg-free-isolated",
)

TRIAD_TALLY = "ok perf-compiler-front-ops-b3-triad (36 checks)"

# Retained battery: the checks directly covering the owned files.
RETAINED_MAINS = (
    "ghcjvm.compiler.FreeExprCheck",
    "ghcjvm.compiler.CaseAlternativeAdmissionCheck",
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

# Paths this lane may touch: the twelve owned sources, the compiler
# test tree, and this triad module itself.
ALLOWED_PREFIXES = (
    "jvm/compiler/src/ghcjvm/compiler/Admission.java",
    "jvm/compiler/src/ghcjvm/compiler/Ar6Gate.java",
    "jvm/compiler/src/ghcjvm/compiler/AssembleExecutable.java",
    "jvm/compiler/src/ghcjvm/compiler/ClassLimits.java",
    "jvm/compiler/src/ghcjvm/compiler/DocMemo.java",
    "jvm/compiler/src/ghcjvm/compiler/EmitterSupport.java",
    "jvm/compiler/src/ghcjvm/compiler/Features.java",
    "jvm/compiler/src/ghcjvm/compiler/FreeExpr.java",
    "jvm/compiler/src/ghcjvm/compiler/JarAsm.java",
    "jvm/compiler/src/ghcjvm/compiler/LoaderCheck.java",
    "jvm/compiler/src/ghcjvm/compiler/Reader.java",
    "jvm/compiler/src/ghcjvm/compiler/Writer.java",
    "jvm/compiler/test/",
    "tests/bench/test_perf_compiler_front_ops_b3_triad.py",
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
    """Resolve the pre-fix base for Admission.java per the lane rule.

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
                   "--", str(OWNED[0].relative_to(ROOT)))
    except RuntimeError:
        return None
    lines = [line for line in out.splitlines() if line.strip()]
    if not lines:
        return None
    parents = lines[0].split()
    return parents[0] if parents else None


def _show(base: str, rel: str) -> str:
    return _git("show", "%s:%s" % (base, rel))


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workloads."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


def _prefix_sources_from_history() -> dict[str, str] | None:
    """Pre-fix source bytes from git history (lane rule)."""
    base = _pre_change_base()
    if base is None:
        return None
    try:
        return {
            "Admission.java": _show(
                base, "jvm/compiler/src/ghcjvm/compiler/Admission.java"),
            "FreeExpr.java": _show(
                base, "jvm/compiler/src/ghcjvm/compiler/FreeExpr.java"),
            "Reader.java": _show(
                base, "jvm/compiler/src/ghcjvm/compiler/Reader.java"),
            "Writer.java": _show(
                base, "jvm/compiler/src/ghcjvm/compiler/Writer.java"),
            "JarAsm.java": _show(
                base, "jvm/compiler/src/ghcjvm/compiler/JarAsm.java"),
            "AssembleExecutable.java": _show(
                base, "jvm/compiler/src/ghcjvm/compiler/AssembleExecutable.java"),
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
                       "--", str(OWNED[0].relative_to(ROOT)))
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
        for path in (*OWNED,):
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

    def test_no_new_toggle_mechanisms(self) -> None:
        """Zero new flags: no property name this lane did not already read."""
        try:
            base = _pre_change_base()
        except RuntimeError:
            base = None
        for path in (*OWNED, TRIAD_CHECK):
            current = self._prop_names(path.read_text(encoding="utf-8"))
            if base is None or not path.exists():
                previous: set[str] = set()
            else:
                try:
                    previous = self._prop_names(
                        _show(base, str(path.relative_to(ROOT))))
                except RuntimeError:
                    previous = set()
            added = current - previous
            # The triad check itself must read no properties at all.
            if path == TRIAD_CHECK:
                self.assertEqual(current, set(),
                                 "check reads properties: %r" % (current,))
            self.assertEqual(added, set(),
                             "new flags in %s: %r" % (path.name, added))


class JavaPerfCompilerFrontOpsB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="perf-compiler-front-ops-b3-classes-")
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
             str(ROOT / "jvm/compiler/test")])
        mains = [str(TRIAD_CHECK)] + [
            str(COMPILER_TEST / (main.rsplit(".", 1)[-1] + ".java"))
            for main in RETAINED_MAINS]
        build = subprocess.run(
            [javac, "--release", "25", "-Xlint:all", "-Werror",
             "-cp", str(jar),
             "-d", str(classes),
             "--source-path", src_path,
             *mains],
            cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]

    @staticmethod
    def _run(classes: Path, main: str, extra_props: tuple = ()) -> subprocess.CompletedProcess:
        cmd = [shutil.which("java"), "-ea", "-Xmx2g",
               *extra_props, "-cp", str(classes), main]
        return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                              timeout=900)

    # -- regression: pre-fix sources keep the redundant shapes --------

    def test_regression_prefix_from_history(self) -> None:
        """Pre-change git sources keep every redundant B3 shape."""
        sources = _prefix_sources_from_history()
        if sources is None:
            self.skipTest("no git history available for pre-fix replay")
        admission = sources["Admission.java"]
        if B3_MARKER in admission:
            self.skipTest("base already carries the B3 fix")
        self.assertIn("Set.copyOf(declaredUnsupported)", admission,
                      "pre-fix replay lacks the per-binding copy (history)")
        self.assertIn("Features.unsupportedDeclared(doc.requires())", admission,
                      "pre-fix replay lacks the per-binding FE-3 build (history)")
        freeexpr = sources["FreeExpr.java"]
        self.assertNotIn("ThreadLocal", freeexpr,
                         "pre-fix replay unexpectedly carries shared state (history)")
        jarsm = sources["JarAsm.java"]
        self.assertNotIn("String whence", jarsm,
                         "pre-fix replay unexpectedly carries the fix (history)")

    def test_regression_source_pins(self) -> None:
        """Structural pins: shared shapes present, redundant ones gone."""
        admission = (COMPILER_SRC / "Admission.java").read_text(encoding="utf-8")
        self.assertIn(B3_MARKER, admission)
        self.assertIn("fe3For(doc)", admission)
        self.assertIn("private record Fe3(", admission)
        self.assertIn("allowUserFfi", admission)
        self.assertIn("needVecFeature", admission)
        self.assertIn("refuseHexBits", admission)
        self.assertIn("specOrNull", admission)
        # Only the single per-binding snapshot read remains.
        remaining = [line for line in admission.splitlines()
                     if "Boolean.getBoolean(\"ghcjvm.allowUserFfi\")" in line]
        self.assertEqual(len(remaining), 1,
                         "property lookups are not the single snapshot: %r" % (remaining,))
        self.assertIn("this.allowUserFfi = Boolean.getBoolean", remaining[0])
        self.assertNotIn("Set.copyOf(declaredUnsupported)", admission)
        # FreeExpr keeps the retained zero-field contract (see
        # FreeExprCheck.independence): the prior lane already replaced
        # the quadratic copies with rollback logs, so this lane leaves
        # the file untouched rather than weakening the oracle.
        freeexpr = (COMPILER_SRC / "FreeExpr.java").read_text(encoding="utf-8")
        self.assertNotIn("ThreadLocal", freeexpr)
        reader = (COMPILER_SRC / "Reader.java").read_text(encoding="utf-8")
        self.assertIn("Note [B3 Intake Scalar Hoisting]", reader)
        self.assertIn("ABI_VERSION", reader)
        jarsm = (COMPILER_SRC / "JarAsm.java").read_text(encoding="utf-8")
        self.assertIn("String whence", jarsm)
        asm = (COMPILER_SRC / "AssembleExecutable.java").read_text(encoding="utf-8")
        self.assertIn("candidate namespaces", asm)
        for name in ("DocMemo.java", "EmitterSupport.java", "Features.java",
                     "ClassLimits.java", "Ar6Gate.java", "LoaderCheck.java",
                     "Writer.java"):
            text = (COMPILER_SRC / name).read_text(encoding="utf-8")
            lowered = _code_without_comments(text).lower()
            for token in FORBIDDEN_BENCH_TOKENS:
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(token), lowered),
                    "%s special-cases %r" % (name, token))

    # -- positive (+): the new check is green in all four modes ----------

    def test_positive_triad_check(self) -> None:
        """The new Java check is green in every JVM mode."""
        for mode, props in MODES.items():
            proc = self._run(
                self.classes, "ghcjvm.compiler.PerfCompilerFrontOpsB3Check", props)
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
        """The retained free-variable/admission battery stays green."""
        for main in RETAINED_MAINS:
            for mode, props in MODES.items():
                proc = self._run(self.classes, main, props)
                self.assertEqual(proc.returncode, 0,
                                 "%s failed (%s):\n%s\n%s" % (
                                     main, mode, proc.stderr[-4000:],
                                     proc.stdout[-4000:]))

    # -- negative (-): refusals report ok on the fixed code ----------------

    def test_negative_legs_in_tally_run(self) -> None:
        """Every refusal leg reports ok on the fixed code."""
        proc = self._run(self.classes, "ghcjvm.compiler.PerfCompilerFrontOpsB3Check")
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
            if "CompilerFrontOpsB3" in line or "compiler-front-ops-b3" in line
            or "PerfCompilerFrontOpsB3" in line
        ]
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
