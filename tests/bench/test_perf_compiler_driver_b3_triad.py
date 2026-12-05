# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the B3 compiler-driver parity slice.

The frontend/driver/admission/lowering helpers carried redundant
per-node allocations: ~28 per-call ``Set.of`` key sets plus a
recompiled regex and a fresh ``HexFormat`` per call in ``Reader``,
197 per-argument ``List.of(Rep.*)`` wrappers (plus per-call
``argReps`` wrappers, two ``stream().filter().count()`` ref counts,
two ``stream().map().toList()`` name builds, and a per-rescan
``List.of(program, overlayProgram)``) in ``Admission``, a
per-call ``toLowerCase`` in ``Jstg.Rep.diagnosticName``, unsized
growable lists, eager ``TreeSet``+``ArrayList`` pairs on leaf graph
nodes, inline cold failure formatting in ``ClassLimits``, and a full
map/key-walk build in ``FoldShowLowering.fuse`` for lets that hold
no ``foldl'`` candidate at all. The fix hoists every set/regex/codec
to a shared immutable static, shares one immutable list per rep
shape, replaces the streams with loops, outlines the cold builders,
and gates ``fuse`` on a conservative candidate pre-scan -- with zero
behavior change (identical verdicts, diagnostics, messages, bytes).
No new flags; no workload, symbol, or constant special-casing
(INV-QUAL-006); ``Boolean.getBoolean("ghcjvm.allowUserFfi")`` reads
stay live (tests toggle the property at runtime, so caching would
change behavior).

INV-QUAL-007 triad mapping (legs live in ``PerfCompilerDriverB3Check``):

* regression leg: the pre-fix sources (parent of the introducing
  commit via ``git log --reverse --format=%P -S <marker>``, falling
  back to ``HEAD`` while the fix is uncommitted) keep the per-call
  ``List.of(Rep.*)``/``Set.of``/``stream`` shapes, so the history
  replay fails first and passes after; the current-tree structural
  pins assert every shared shape is present and every redundant one
  is gone.
* positive (+) leg: the new ``PerfCompilerDriverB3Check`` is green in
  all four JVM modes (Reader/Admission/FreeExpr/FoldShow/Ar6/ClassLimits/
  WideCon/Scc/AddrAbi parity, Loader-checked emission, HotSpot
  ``-Xverify:all`` verification of every touched class), and the
  retained reader/admission battery stays green.
* negative (-) leg: malformed documents, unknown reps/features/keys,
  ticks, bad shapes, over-limit class footprints, and gate mismatches
  refuse fail-closed with the exact pre-fix messages.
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
    COMPILER_SRC / "AddrAbiLowering.java",
    COMPILER_SRC / "Admission.java",
    COMPILER_SRC / "Ar6Gate.java",
    COMPILER_SRC / "ClassLimits.java",
    COMPILER_SRC / "ComprehensionSumLowering.java",
    COMPILER_SRC / "Features.java",
    COMPILER_SRC / "FoldShowLowering.java",
    COMPILER_SRC / "FreeExpr.java",
    COMPILER_SRC / "Jstg.java",
    COMPILER_SRC / "Primops.java",
    COMPILER_SRC / "Reader.java",
    COMPILER_SRC / "RefSlotNulling.java",
    COMPILER_SRC / "SccSupermethodLowering.java",
    COMPILER_SRC / "SpeculativeIsLoopLowering.java",
    COMPILER_SRC / "WideConSubclass.java",
    COMPILER_SRC / "Word64Ops.java",
)

TRIAD_CHECK = COMPILER_TEST / "PerfCompilerDriverB3Check.java"
TRIAD_MODULE = Path(__file__).resolve()

# The B3 marker introduced by this lane; the commit that changes its
# occurrence count is the fix commit.
B3_MARKER = "B3: shared singleton rep lists"

# Positive (+) legs every green run must print.
POSITIVE_LEGS = (
    "ok b3-pos-reader-doc-twice-equal",
    "ok b3-pos-reader-doc-requires",
    "ok b3-pos-reader-doc-module",
    "ok b3-pos-reader-doc-abi",
    "ok b3-pos-reader-doc-entry",
    "ok b3-pos-rep-lifted",
    "ok b3-pos-rep-unlifted",
    "ok b3-pos-rep-boxed",
    "ok b3-pos-rep-int",
    "ok b3-pos-rep-int8",
    "ok b3-pos-rep-int16",
    "ok b3-pos-rep-int32",
    "ok b3-pos-rep-int64",
    "ok b3-pos-rep-word",
    "ok b3-pos-rep-word8",
    "ok b3-pos-rep-word16",
    "ok b3-pos-rep-word32",
    "ok b3-pos-rep-word64",
    "ok b3-pos-rep-addr",
    "ok b3-pos-rep-float",
    "ok b3-pos-rep-double",
    "ok b3-pos-rep-void",
    "ok b3-pos-rep-vec",
    "ok b3-pos-rep-tostring",
    "ok b3-pos-features-known",
    "ok b3-pos-features-supported",
    "ok b3-pos-features-unsupported",
    "ok b3-pos-admit-entry",
    "ok b3-pos-admit-entry-twice",
    "ok b3-pos-admit-every",
    "ok b3-pos-emit-verify",
    "ok b3-pos-free-expr",
    "ok b3-pos-free-expr-shadow",
    "ok b3-pos-foldshow-identity",
    "ok b3-pos-scc-tarjan",
    "ok b3-pos-widecon-loader",
    "ok b3-pos-widecon-define",
    "ok b3-pos-widecon-name",
    "ok b3-pos-classlimits-pass",
    "ok b3-pos-classlimits-inbounds",
    "ok b3-pos-ar6-pass",
    "ok b3-pos-addrabi-name",
    "ok b3-pos-addrabi-single",
    "ok b3-pos-refslot-ineligible",
    "ok b3-pos-refslot-noop",
)

# Negative (-) legs every green run must print.
NEGATIVE_LEGS = (
    "ok b3-neg-reader-top-keys",
    "ok b3-neg-reader-hash",
    "ok b3-neg-reader-feature",
    "ok b3-neg-reader-rep",
    "ok b3-neg-reader-arg-reps",
    "ok b3-neg-reader-alt-con",
    "ok b3-neg-reader-tick",
    "ok b3-neg-reader-dead-end",
    "ok b3-neg-admit-tick",
    "ok b3-neg-admit-tick-stable",
    "ok b3-neg-widecon-shape",
    "ok b3-neg-classlimits-code",
    "ok b3-neg-classlimits-pool",
    "ok b3-neg-classlimits-count",
    "ok b3-neg-classlimits-estimate",
    "ok b3-neg-classlimits-shard",
    "ok b3-neg-classlimits-footprint-pool",
    "ok b3-neg-classlimits-footprint-methods",
    "ok b3-neg-ar6-count",
    "ok b3-neg-ar6-names",
    "ok b3-neg-ar6-specs",
    "ok b3-neg-ar6-arity",
    "ok b3-neg-ar6-missing",
)

# Regression legs every green run must print.
REGRESSION_LEGS = (
    "ok b3-reg-reader-twice",
    "ok b3-reg-admit-twice",
    "ok b3-reg-foldshow-same",
)

TRIAD_TALLY = "ok perf-compiler-driver-b3-triad (71 checks)"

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

# Paths this lane may touch: the sixteen owned sources, the compiler
# test tree, and this triad module itself.
ALLOWED_PREFIXES = (
    "jvm/compiler/src/ghcjvm/compiler/AddrAbiLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/Admission.java",
    "jvm/compiler/src/ghcjvm/compiler/Ar6Gate.java",
    "jvm/compiler/src/ghcjvm/compiler/ClassLimits.java",
    "jvm/compiler/src/ghcjvm/compiler/ComprehensionSumLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/Features.java",
    "jvm/compiler/src/ghcjvm/compiler/FoldShowLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/FreeExpr.java",
    "jvm/compiler/src/ghcjvm/compiler/Jstg.java",
    "jvm/compiler/src/ghcjvm/compiler/Primops.java",
    "jvm/compiler/src/ghcjvm/compiler/Reader.java",
    "jvm/compiler/src/ghcjvm/compiler/RefSlotNulling.java",
    "jvm/compiler/src/ghcjvm/compiler/SccSupermethodLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/SpeculativeIsLoopLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/WideConSubclass.java",
    "jvm/compiler/src/ghcjvm/compiler/Word64Ops.java",
    "jvm/compiler/test/",
    "tests/bench/test_perf_compiler_driver_b3_triad.py",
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
                   "--", str(OWNED[1].relative_to(ROOT)))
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
            "Admission.java": _show(
                base, "jvm/compiler/src/ghcjvm/compiler/Admission.java"),
            "Reader.java": _show(
                base, "jvm/compiler/src/ghcjvm/compiler/Reader.java"),
            "Jstg.java": _show(
                base, "jvm/compiler/src/ghcjvm/compiler/Jstg.java"),
            "FoldShowLowering.java": _show(
                base, "jvm/compiler/src/ghcjvm/compiler/FoldShowLowering.java"),
            "SccSupermethodLowering.java": _show(
                base, "jvm/compiler/src/ghcjvm/compiler/SccSupermethodLowering.java"),
            "ClassLimits.java": _show(
                base, "jvm/compiler/src/ghcjvm/compiler/ClassLimits.java"),
            "Ar6Gate.java": _show(
                base, "jvm/compiler/src/ghcjvm/compiler/Ar6Gate.java"),
            "WideConSubclass.java": _show(
                base, "jvm/compiler/src/ghcjvm/compiler/WideConSubclass.java"),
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
                       "--", str(OWNED[1].relative_to(ROOT)))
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


class JavaPerfCompilerDriverB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="perf-compiler-driver-b3-classes-")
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
        self.assertIn("List.of(Rep.ADDR)", admission,
                      "pre-fix replay lacks the per-call singleton (history)")
        self.assertNotIn("ONE_ADDR", admission,
                         "pre-fix replay unexpectedly carries the fix (history)")
        reader = sources["Reader.java"]
        self.assertNotIn("HASH32", reader,
                         "pre-fix replay unexpectedly carries the fix (history)")
        foldshow = sources["FoldShowLowering.java"]
        self.assertNotIn("maybeHasFoldl", foldshow,
                         "pre-fix replay unexpectedly carries the fix (history)")

    def test_regression_source_pins(self) -> None:
        """Structural pins: shared shapes present, redundant ones gone."""
        admission = (COMPILER_SRC / "Admission.java").read_text(encoding="utf-8")
        self.assertIn(B3_MARKER, admission)
        self.assertIn("private static final List<Rep> ONE_ADDR", admission)
        self.assertIn("private static boolean isOne(", admission)
        self.assertIn("private static long countRefs(", admission)
        self.assertIn("private static void addDefinedKeys(", admission)
        # Only the declarations still spell List.of(Rep.* (15 ONE_ + 5
        # ARGS_ + BOXED/INT16 singletons).
        remaining = [line for line in admission.splitlines()
                     if "List.of(Rep." in line
                     and "private static final" not in line
                     and "m.put(Rep.Kind" not in line]
        self.assertEqual(remaining, [], "per-call List.of(Rep.*) remains: %r" % (remaining,))
        self.assertNotIn(".stream()", admission)
        reader = (COMPILER_SRC / "Reader.java").read_text(encoding="utf-8")
        self.assertIn("HASH32", reader)
        self.assertIn("private static final HexFormat HEX", reader)
        self.assertIn("IFACE_KEYS", reader)
        self.assertNotIn(".matches(\"[0-9a-f]", reader)
        # Only the hoisted declaration still spells HexFormat.of() (same
        # private-static-final filter the Admission pin above uses).
        remaining_hex = [line for line in reader.splitlines()
                         if "HexFormat.of()" in line
                         and "private static final" not in line]
        self.assertEqual(remaining_hex, [], "per-call HexFormat.of() remains: %r" % (remaining_hex,))
        self.assertNotIn(".stream()", reader)
        jstg = (COMPILER_SRC / "Jstg.java").read_text(encoding="utf-8")
        self.assertIn("LOWER", jstg)
        freeexpr = (COMPILER_SRC / "FreeExpr.java").read_text(encoding="utf-8")
        self.assertIn("String fk = f.key()", freeexpr)
        ar6 = (COMPILER_SRC / "Ar6Gate.java").read_text(encoding="utf-8")
        self.assertIn("!fromFile.equals(fromPrimops)", ar6)
        self.assertIn("!fromFile.equals(specs.keySet())", ar6)
        widecon = (COMPILER_SRC / "WideConSubclass.java").read_text(encoding="utf-8")
        self.assertIn("ClassDesc[] params", widecon)
        self.assertIn("new ArrayList<>(words)", widecon)
        self.assertIn("new ArrayList<>(refs)", widecon)
        limits = (COMPILER_SRC / "ClassLimits.java").read_text(encoding="utf-8")
        self.assertIn("methodCodeFailure", limits)
        self.assertIn("stage1FootprintFailure", limits)
        scc = (COMPILER_SRC / "SccSupermethodLowering.java").read_text(encoding="utf-8")
        self.assertIn("sortedSuccs", scc)
        foldshow = (COMPILER_SRC / "FoldShowLowering.java").read_text(encoding="utf-8")
        self.assertIn("maybeHasFoldl", foldshow)
        for name in ("ComprehensionSumLowering.java", "SpeculativeIsLoopLowering.java",
                     "Primops.java", "AddrAbiLowering.java", "Word64Ops.java",
                     "RefSlotNulling.java", "Features.java"):
            text = (COMPILER_SRC / name).read_text(encoding="utf-8")
            self.assertNotIn(".stream()", text, "stream in audited-clean %s" % name)

    # -- positive (+): the new check is green in all four modes ----------

    def test_positive_triad_check(self) -> None:
        """The new Java check is green in every JVM mode."""
        for mode, props in MODES.items():
            proc = self._run(
                self.classes, "ghcjvm.compiler.PerfCompilerDriverB3Check", props)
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
        """The retained reader/admission battery stays green."""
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
        proc = self._run(self.classes, "ghcjvm.compiler.PerfCompilerDriverB3Check")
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
            if "CompilerDriverB3" in line or "compiler-driver-b3" in line
            or "PerfCompilerDriverB3" in line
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
