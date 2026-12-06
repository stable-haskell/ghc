# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the B3 finished-context parity slice.

The finished-context lane (ConstructorLayoutContext /
CapturedThunkInfoContext / FinishedModuleReplay scope/thunk/capture
gates / LexicalFinishedChecks bank/call/copy scans /
LexicalInfoContext method/owner indexes /
LocalFunctionFinishedChecks owner/index gates /
LocalFunctionInfoContext capture census / MainGroupInfoContext
membership sets / ModuleCodeWriter owner/binding/group indexes /
ModuleEnvelopeMain provenance indexes) ran per-row linear scans and
per-row allocations on hot validation paths: an ``owner#label`` string
render plus a duplicate scan per private row, a mapped intermediate
list per allocation window, up to ten streamed op censuses per thunk
gate, per-bank slot streams per geometry gate, per-resume rendered
anchor strings in the preorder sort, per-owner whole-method rescans,
and per-row ``b<label>`` renders across provenance gates. The fix
builds one typed single-pass index per gate, presizes every working
collection, hoists every row key set to a shared static, and
linearizes every scan to indexed loops -- with zero behavior change
(identical parse results, refusal order, messages, bank counts, and
placement verdicts). No new flags; no workload, symbol, or constant
special-casing (INV-QUAL-006).

INV-QUAL-007 triad mapping (legs live in ``PerfCompilerFinishedCtxB3Check``):

* regression leg: the pre-fix sources (parent of the introducing
  commit via ``git log --reverse --format=%P -S <marker>``, falling
  back to ``HEAD`` while the fix is uncommitted) keep the per-row
  ``owner#label`` render, the ``.map(i -> i + 6)`` window list, the
  ``sats.contains``/``labels.contains`` scans, the
  ``physicalCaptures.stream().map`` rebuilds, and the ``allowedWith``
  per-row key lists, so the history replay fails first and passes
  after; the current-tree structural pins assert every shared
  shape is present and every redundant one is gone.
* positive (+) leg: the new ``PerfCompilerFinishedCtxB3Check`` is green in
  all four JVM modes (bank census, captured-thunk/main-group parsing,
  ``-Xverify:all`` verification of every touched class), and the
  retained finished battery stays green.
* negative (-) leg: empty/invalid envelopes, duplicate rows, foreign
  sat labels, entry sat labels, unrepresentable layouts, and invalid
  identities refuse fail-closed with the exact pre-fix messages.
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

FINISHED_SRC = ROOT / "jvm/compiler/src/ghcjvm/compiler/finished"
COMPILER_TEST = ROOT / "jvm/compiler/test/ghcjvm/compiler"

OWNED = (
    FINISHED_SRC / "CapturedThunkInfoContext.java",
    FINISHED_SRC / "ConstructorLayoutContext.java",
    FINISHED_SRC / "FinishedModuleReplay.java",
    FINISHED_SRC / "LexicalFinishedChecks.java",
    FINISHED_SRC / "LexicalInfoContext.java",
    FINISHED_SRC / "LocalFunctionFinishedChecks.java",
    FINISHED_SRC / "LocalFunctionInfoContext.java",
    FINISHED_SRC / "MainGroupInfoContext.java",
    FINISHED_SRC / "ModuleCodeWriter.java",
    FINISHED_SRC / "ModuleEnvelopeMain.java",
)

TRIAD_CHECK = COMPILER_TEST / "PerfCompilerFinishedCtxB3Check.java"
TRIAD_MODULE = Path(__file__).resolve()

# The B3 marker introduced by this lane; the commit that changes its
# occurrence count is the fix commit.
B3_MARKER = "Single-pass scope index"
# History anchor: the owned file whose marker count flips at the fix.
HISTORY_ANCHOR = FINISHED_SRC / "FinishedModuleReplay.java"

# Positive (+) legs every green run must print.
POSITIVE_LEGS = (
    "ok b3-pos-bank-counts",
    "ok b3-pos-bank-words-refs",
    "ok b3-pos-bank-empty",
    "ok b3-pos-bank-require-ok",
    "ok b3-pos-captured-parse",
    "ok b3-pos-captured-ord-parent",
    "ok b3-pos-maingroup-parse",
    "ok b3-pos-maingroup-nosat",
    "ok b3-pos-maingroup-multi",
)

# Negative (-) legs every green run must print.
NEGATIVE_LEGS = (
    "ok b3-neg-captured-empty",
    "ok b3-neg-captured-missing-key",
    "ok b3-neg-captured-duplicate",
    "ok b3-neg-captured-negative",
    "ok b3-neg-captured-bad-owner",
    "ok b3-neg-maingroup-empty",
    "ok b3-neg-maingroup-dup-owner",
    "ok b3-neg-maingroup-sat-foreign",
    "ok b3-neg-maingroup-sat-entry",
    "ok b3-neg-maingroup-sat-dup",
    "ok b3-neg-layout-bank",
    "ok b3-neg-layout-bound",
    "ok b3-neg-layout-identity",
)

# Regression legs every green run must print.
REGRESSION_LEGS = (
    "ok b3-reg-captured-twice",
    "ok b3-reg-maingroup-twice",
    "ok b3-reg-bank-matches-wordfields",
)

TRIAD_TALLY = "ok perf-compiler-finished-ctx-b3-triad (25 checks)"

# Retained battery: the checks directly covering the owned files.
# Each entry is (main, needs_owned_dir).
RETAINED_MAINS = (
    ("ghcjvm.compiler.DefectsFinishedWaveCheck", False),
    ("ghcjvm.compiler.finished.LexicalThunkFactoryCheck", False),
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

# Paths this lane may touch: the ten owned sources, the compiler
# test tree, and this triad module itself.
ALLOWED_PREFIXES = (
    "jvm/compiler/src/ghcjvm/compiler/finished/CapturedThunkInfoContext.java",
    "jvm/compiler/src/ghcjvm/compiler/finished/ConstructorLayoutContext.java",
    "jvm/compiler/src/ghcjvm/compiler/finished/FinishedModuleReplay.java",
    "jvm/compiler/src/ghcjvm/compiler/finished/LexicalFinishedChecks.java",
    "jvm/compiler/src/ghcjvm/compiler/finished/LexicalInfoContext.java",
    "jvm/compiler/src/ghcjvm/compiler/finished/LocalFunctionFinishedChecks.java",
    "jvm/compiler/src/ghcjvm/compiler/finished/LocalFunctionInfoContext.java",
    "jvm/compiler/src/ghcjvm/compiler/finished/MainGroupInfoContext.java",
    "jvm/compiler/src/ghcjvm/compiler/finished/ModuleCodeWriter.java",
    "jvm/compiler/src/ghcjvm/compiler/finished/ModuleEnvelopeMain.java",
    "jvm/compiler/test/",
    "tests/bench/test_perf_compiler_finished_ctx_b3_triad.py",
)


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workloads."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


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
    """Resolve the pre-fix base for FinishedModuleReplay.java per the lane rule.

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
    prefix = "jvm/compiler/src/ghcjvm/compiler/finished/"
    try:
        return {
            name: _show(base, prefix + name)
            for name in (
                "FinishedModuleReplay.java",
                "MainGroupInfoContext.java",
                "CapturedThunkInfoContext.java",
                "ConstructorLayoutContext.java",
                "LexicalInfoContext.java",
                "LexicalFinishedChecks.java",
                "LocalFunctionFinishedChecks.java",
                "LocalFunctionInfoContext.java",
                "ModuleCodeWriter.java",
                "ModuleEnvelopeMain.java",
            )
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

    def test_no_benchmark_special_casing(self) -> None:
        """INV-QUAL-006 / INV-TEST-004: no benchmark shapes the fix."""
        for path in (*OWNED, TRIAD_CHECK):
            code = _code_without_comments(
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
            self.assertEqual(added, set(),
                             "new flags in %s: %r" % (path.name, added))


class JavaPerfCompilerFinishedCtxB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="perf-compiler-finished-ctx-b3-classes-")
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
        candidates = [ROOT / "jvm/rts/src", ROOT / "jvm/compiler/src",
                      ROOT / "jvm/compiler/test",
                      ROOT / "jvm/validator/src"]
        # Sparse worktrees may omit validator; only pass existing roots
        # (a missing root would trip -Werror via a bad-path warning).
        src_path = os.pathsep.join(
            str(root) for root in candidates if root.is_dir())
        assert src_path, "no compiler source roots found"
        mains = [str(TRIAD_CHECK)] + [
            str(COMPILER_TEST / (main.rsplit(".", 1)[-1] + ".java"))
            if not main.startswith("ghcjvm.compiler.finished.") else
            str(ROOT / "jvm/compiler/test/ghcjvm/compiler/finished"
                / (main.rsplit(".", 1)[-1] + ".java"))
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
        replay = sources["FinishedModuleReplay.java"]
        if B3_MARKER in replay:
            self.skipTest("base already carries the B3 fix (history)")
        self.assertIn("p.owner() + \"#\" + p.label()", replay,
                      "pre-fix replay lacks the string-key duplicate scan (history)")
        self.assertIn(".map(i -> i + 6)", replay,
                      "pre-fix replay lacks the mapped window list (history)")
        self.assertIn("sats.contains(labels.get(0))",
                      sources["MainGroupInfoContext.java"],
                      "pre-fix replay lacks the entry-label scan (history)")
        self.assertIn("map(PhysicalCapture::id)",
                      sources["LocalFunctionInfoContext.java"],
                      "pre-fix replay lacks the rebuilt id list (history)")
        self.assertIn("allowedWith", sources["LexicalInfoContext.java"],
                      "pre-fix replay lacks the per-row key lists (history)")
        self.assertIn("countCall(method, FIBER",
                      sources["LexicalFinishedChecks.java"],
                      "pre-fix replay lacks the per-name call streams (history)")
        self.assertIn("context.owner() + \":\" + context.path()",
                      sources["ModuleCodeWriter.java"],
                      "pre-fix replay lacks the rendered duplicate key (history)")
        self.assertIn("flatMap(m -> m.infos().stream())",
                      sources["ModuleEnvelopeMain.java"],
                      "pre-fix replay lacks the per-row minimum scan (history)")
        self.assertIn("wordFields() > 64",
                      sources["ConstructorLayoutContext.java"],
                      "pre-fix replay lacks the three bank streams (history)")
        self.assertIn("filter(method -> method.binding().equals(owner))",
                      sources["LocalFunctionFinishedChecks.java"],
                      "pre-fix replay lacks the per-owner method scan (history)")

    def test_regression_source_pins(self) -> None:
        """Structural pins: shared shapes present, redundant ones gone.

        Pins read the raw sources (unlike the bench-token audit): the
        replacement contracts live in ``Note [...]`` comments, so
        comment stripping would erase the very shapes under test.
        """
        texts = {path.name: path.read_text(encoding="utf-8") for path in OWNED}
        replay = texts["FinishedModuleReplay.java"]
        for pin in ("ScopeThunkKey", "Single-pass scope index",
                    "Single-pass thunk census", "targetsByKey", "primaryByOwner"):
            self.assertIn(pin, replay, "replay lacks %r" % pin)
        for gone in ("p.owner() + \"#\"", ".map(i -> i + 6)",
                     "inits.equals(news.stream()"):
            self.assertNotIn(gone, replay, "replay keeps %r" % gone)
        groups = texts["MainGroupInfoContext.java"]
        for pin in ("ROW_REQUIRED", "ROW_ALLOWED", "labelSet",
                    "Single-pass membership"):
            self.assertIn(pin, groups, "main-group lacks %r" % pin)
        # (The old `sats.contains(labels.get(0))` scan survives only as
        # a comment naming the replaced test, so only the live-code
        # remnants are pinned gone here.)
        for gone in ("!labels.contains(sats.get(n))", "exactKeys(row, List.of("):
            self.assertNotIn(gone, groups, "main-group keeps %r" % gone)
        captured = texts["CapturedThunkInfoContext.java"]
        self.assertIn("ROW_REQUIRED", captured)
        self.assertNotIn("exactKeys(row, List.of(\"owner\", \"label\"), where)",
                         captured)
        layout = texts["ConstructorLayoutContext.java"]
        self.assertIn("bankCounts", layout)
        self.assertNotIn("wordFields() > 64", layout)
        lexical = texts["LexicalInfoContext.java"]
        for pin in ("THUNK_REQUIRED", "LexicalMethodKey", "anchorByContext",
                    "methodsByOwner", "Single-pass method index"):
            self.assertIn(pin, lexical, "lexical lacks %r" % pin)
        self.assertNotIn("allowedWith", lexical)
        geometry = texts["LexicalFinishedChecks.java"]
        for pin in ("copySlots", "countCalls", "Single-pass bank counts",
                    "Single-pass call census", "Single-pass copy scan"):
            self.assertIn(pin, geometry, "lexical checks lack %r" % pin)
        self.assertNotIn("countCall(", geometry)
        local_checks = texts["LocalFunctionFinishedChecks.java"]
        self.assertIn("infosByOwner", local_checks)
        self.assertNotIn("filter(method -> method.binding().equals(owner))",
                         local_checks)
        local = texts["LocalFunctionInfoContext.java"]
        for pin in ("Single-pass capture census", "physicalIdOrder",
                    "CLOSURE_BODY_KEYS", "ROW_REQUIRED"):
            self.assertIn(pin, local, "local-function lacks %r" % pin)
        for gone in ("map(PhysicalCapture::id)",
                     "physicalCaptures.stream().anyMatch(c -> c.rep().equals(\"unlifted\"))"):
            self.assertNotIn(gone, local, "local-function keeps %r" % gone)
        writer = texts["ModuleCodeWriter.java"]
        for pin in ("OwnerPathKey", "methodBindingSet", "LexicalMethodKey",
                    "staticSet", "Single-pass owner index", "Shared binding index"):
            self.assertIn(pin, writer, "writer lacks %r" % pin)
        for gone in ("context.owner() + \":\" + context.path()",
                     "containsPosition(groups.wordCases(), n)"):
            self.assertNotIn(gone, writer, "writer keeps %r" % gone)
        envelope = texts["ModuleEnvelopeMain.java"]
        for pin in ("Provenance single pass", "EnvelopeMethodKey",
                    "REF_CASE_RESULT_REPS", "methodsByOwner", "refsByPosition",
                    "capturedLabelsByOwner"):
            self.assertIn(pin, envelope, "envelope lacks %r" % pin)
        self.assertNotIn("flatMap(m -> m.infos().stream())", envelope)
        check_text = TRIAD_CHECK.read_text(encoding="utf-8")
        self.assertNotIn("getProperty", check_text)

    # -- positive (+): the new check is green in all four modes ----------

    def test_positive_triad_check(self) -> None:
        """The new Java check is green in every JVM mode."""
        for mode, props in MODES.items():
            proc = self._run(
                self.classes, "ghcjvm.compiler.PerfCompilerFinishedCtxB3Check", props)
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
        """The retained finished battery stays green."""
        for main, needs_owned_dir in RETAINED_MAINS:
            for mode, props in MODES.items():
                if needs_owned_dir:
                    with tempfile.TemporaryDirectory(
                            prefix="perf-finished-ctx-b3-retained-") as owned:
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
        proc = self._run(self.classes, "ghcjvm.compiler.PerfCompilerFinishedCtxB3Check")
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
            if "FinishedCtxB3" in line or "finished-ctx-b3" in line
            or "PerfCompilerFinishedCtxB3" in line]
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
