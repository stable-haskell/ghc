#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-codegen-lowering-b3 triad: lowering-helper allocation & scan slice.

The B3 lowering-helpers slice removes per-node churn where provably
equivalent:

* TMC: the self-call census drops its per-invocation ``Counter`` box and
  the dead per-node argument-list scans; one recursive count replaces the
  box plus the no-op hook.
* Region escape: the scope-sensitive walks (``substVar``,
  ``collectConUses``, ``foldExprForCon``, ``countUses``,
  ``collectFormalUses``, ``collectCalls``) thread one mutable shadowed set
  by save/restore instead of copying it once per ``CaseE`` (plus once per
  alternative) and once per ``LetE``.
* Speculative IS loops: the forcing-case liveness probe fuses the
  ``countVarUses``/``countFunUses`` pair into one early-exit sweep, and
  substitution rebuilds only changed paths (allocation-free unchanged
  subtrees) over a save/restore scope set.
* Pure workers: ``laneOf``, ``multi`` admission, ``unboxedPure``,
  ``scrutPure``, ``kase``/``scrutKase``, ``expr``/``let``, and
  ``altBindersOk`` bind into the shared lane/evaluated maps with
  save/restore instead of one full copy per ``let`` and per ``case``
  alternative.
* Selectors: each tick spine peels once (peeled tree plus the ``prof`` bit
  in one pass), and the binder scan fuses position search with the
  reference-lane count.
* Single-entry thunks: the veto-primop name check folds ASCII
  case-insensitively with no allocation, and the use-count walk observes
  the capture veto in the same descent (one walk per scope, not two).

What was verified live during this slice (pinned Temurin 25,
``-Xverify:all`` in every mode, plus ``-Xint``, C1-only, and compact
headers):

* ``PerfCodegenLoweringB3Check`` runs 29 legs and passes in all four
  modes: pure-leaf verdicts, unknown-primop refusal, invariant
  dictionaries, con-free passthrough with zero stats, VIRTUAL folds,
  selector admission with exact ref indices, single-entry eligibility,
  IS-loop fusion with the exact worker group, TMC claim with census
  counts, and fail-closed negatives with unchanged reasons.
* Retained neighbors pass in the default mode: ``PerfLoweringsB3Check``,
  ``PerfSelectorSingleEntryB3Check``, ``PerfLambdaSpecLoopB3Check``,
  ``Iso06TmcCheck`` (36/36), ``PerfWordBitopsB2Check``,
  ``WordBitWrapperPureRecCheck``.
* The flag-sprawl registry stays in sync with zero new flags, and no
  benchmark symbols appear anywhere in the slice.

INV-QUAL-007 triad mapping (legs live in ``PerfCodegenLoweringB3Check``,
asserted by this module):

* regression: the B3 shapes are present in the worktree (save-restore
  helpers, fused sweeps, change-tracking rebuilds, allocation-free opname
  scan, fused tick peels, counter-free census) while the pre-slice shapes
  are gone (per-node set/map copies, ``Counter`` plus ``touchVar`` scans,
  unconditional subst rebuilds, dual use-count walks, ``toLowerCase`` per
  primop, double tick walks); the change resolves via ``git diff HEAD``
  (pre-commit) or ``git log -S`` (post-commit).
* positive (+): pure verdicts, region folds, selector admission,
  single-entry eligibility, IS fusion, TMC claims, retained checks.
* negative (-): fail-closed behavior — unknown primops, escaping uses,
  multi-spine loops, non-selector and ineligible-thunk shapes, unfusable
  loops, lazy classification, CLI misuse exits 2, no new runtime flags,
  ``benchmarks/`` untouched, the flag-sprawl registry in sync, and the
  slice confined to its owned files.

Scope and provenance use ``git diff`` / ``git log`` / ``git show`` /
``git ls-files`` only (never bare unscoped ``git status``).
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED_SRC = (
    ROOT / "jvm/compiler/src/ghcjvm/compiler/PureWorkerLowering.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/RegionEscapeLowering.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/SelectorThunkLowering.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/SingleEntryThunkLowering.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/SpeculativeIsLoopLowering.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/TmcLowering.java",
)
B3_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfCodegenLoweringB3Check.java"

RETAINED_CHECKS = (
    ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfLoweringsB3Check.java",
    ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfSelectorSingleEntryB3Check.java",
    ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfLambdaSpecLoopB3Check.java",
    ROOT / "jvm/compiler/test/ghcjvm/compiler/Iso06TmcCheck.java",
    ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfWordBitopsB2Check.java",
    ROOT / "jvm/compiler/test/ghcjvm/compiler/WordBitWrapperPureRecCheck.java",
)

NEW_CHECK_CLASS = "ghcjvm.compiler.PerfCodegenLoweringB3Check"
RETAINED_CLASSES = (
    "ghcjvm.compiler.PerfLoweringsB3Check",
    "ghcjvm.compiler.PerfSelectorSingleEntryB3Check",
    "ghcjvm.compiler.PerfLambdaSpecLoopB3Check",
    "ghcjvm.compiler.Iso06TmcCheck",
    "ghcjvm.compiler.PerfWordBitopsB2Check",
    "ghcjvm.compiler.WordBitWrapperPureRecCheck",
)

# B3 marker tokens: present only with the slice.
B3_PRESENT_TOKENS = (
    "Note [B3 counter-free self-call census]",
    "private static int countIn(Expr e, String selfKey)",
    "Note [B3 save-restore scope threading]",
    "scopeAddOne",
    "scopeRestore",
    "Note [B3 subst save-restore]",
    "mentionsVarOrFun",
    "allocation-free unchanged path",
    "Note [B3 laneOf save-restore]",
    "laneBind",
    "laneRestore",
    "evalMut",
    "evalRestore",
    "record-restore binder threading",
    "Note [B3 fused tick peel]",
    "one fused peel per spine",
    "one fused scan replaces",
    "containsFolded",
    "foldAscii",
    "Note [B3 fused eligibility walk]",
    "perf-codegen-lowering-b3-cases ok",
)

# Pre-fix shapes that must be gone from the owned files.
ABSENT_BY_FILE = {
    "TmcLowering.java": (
        "private static final class Counter",
        "touchVar(v.id())",
        "new Counter()",
    ),
    "RegionEscapeLowering.java": (
        "new LinkedHashSet<>(shadowed)",
        "new LinkedHashSet<>(inner)",
        "new LinkedHashSet<>(scope)",
    ),
    "SpeculativeIsLoopLowering.java": (
        "countVarUses(body, seq.binder",
        "return subst(e, fromKey, to, null, Set.of());",
        "new LinkedHashSet<>(under)",
        "new LinkedHashSet<>(shadowed)",
        "new LinkedHashSet<>(inner)",
    ),
    "PureWorkerLowering.java": (
        "Map<String, Rep> inner = new LinkedHashMap<>(scope)",
        "Set<String> innerEval = new HashSet<>(eval)",
        "new LinkedHashMap<>(scope)",
        "new HashSet<>(eval)",
    ),
    "SelectorThunkLowering.java": (
        "peelTicks(",
        "hasProfilingTick(",
    ),
    "SingleEntryThunkLowering.java": (
        ".toLowerCase(java.util.Locale.ROOT)",
        "pathUses(cl.body(), key, false, false)",
        "pathUses(let.body(), key, false, false)",
        "rhsUses(sib.rhs(), key)",
        "containsSuspiciousOp(let.body())",
        "rhsUses(Rhs rhs, String key)",
    ),
}

# New files with no pre-commit history (covered by the scope leg instead).
NEW_FILES = {
    "jvm/compiler/test/ghcjvm/compiler/PerfCodegenLoweringB3Check.java",
    "tests/bench/test_perf_codegen_lowering_b3_triad.py",
}

# Positive legs asserted live by the Java check (one ok line each).
POSITIVE_MARKERS = (
    "ok b3: pure add leaf is pureStack",
    "ok b3: pure add leaf is leaf",
    "ok b3: threaded dictionary stays invariant",
    "ok b3: con-free group passes through",
    "ok b3: case-only pair is VIRTUAL",
    "ok b3: single pair folds",
    "ok b3: canonical selector admits with ref index 1",
    "ok b3: ticked scrutinee admits identically",
    "ok b3: single forcing use is eligible",
    "ok b3: add loop fuses",
    "ok b3: strict append claims",
    "ok b3: append body has self calls",
)

# Negative legs asserted live by the Java check.
NEGATIVE_MARKERS = (
    "ok b3: unknown primop is not pureStack",
    "ok b3: clobbered dictionary drops out",
    "ok b3: escaping pair is not VIRTUAL",
    "ok b3: single-entry update is no selector",
    "ok b3: two alternatives are no selector",
    "ok b3: two uses are ineligible",
    "ok b3: heap escape is ineligible",
    "ok b3: continuation capture is ineligible",
    "ok b3: non-loop records a refusal",
    "ok b3: non-recursive closure refuses",
)

# Workload/benchmark vocabulary that must never appear in the repaired
# sources or the new check (INV-QUAL-006: zero benchmark/symbol/constant
# special-casing).
FORBIDDEN_LITERALS = (
    "bernoulli", "nofib", "NoFib", "primes", "rfib", "smallpt", "Smallpt",
    "BenchmarkHarness", "bench.json",
    "mandelbrot", "spectral", "fannkuch", "wheel",
)

# Configuration surface allowlist: loaded from the flag-sprawl registry so
# this triad adds no flag-name literals of its own. Every system property
# or environment key read by the slice must already be a registered,
# bucketed toggle; the slice adds no property, environment, or flag reads
# of its own.
FLAG_REGISTRY_REL = "docs/reports/flag-sprawl-registry.json"


def _registered_config_keys() -> frozenset[str]:
    import json as _json

    doc = _json.loads((ROOT / FLAG_REGISTRY_REL).read_text(encoding="utf-8"))
    return frozenset(
        entry["name"] for entry in doc["flags"] if entry.get("kind") == "sysprop")

# Files this slice may touch; everything else under jvm/ or tests/ must
# stay clean.
ALLOWED_TOUCHED = {
    "jvm/compiler/src/ghcjvm/compiler/PureWorkerLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/RegionEscapeLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/SelectorThunkLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/SingleEntryThunkLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/SpeculativeIsLoopLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/TmcLowering.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCodegenLoweringB3Check.java",
    "tests/bench/test_perf_codegen_lowering_b3_triad.py",
}

CONFIG_READ_RE = re.compile(
    r"(?:System\.getProperty|Boolean\.getBoolean|System\.getenv)\(\s*\"([^\"]+)\"")
# Kill-switch property constants (`PROP = "ghcjvm..."`) are read via
# `System.getProperty(PROP, ...)`; pin their values too.
PROP_DEF_RE = re.compile(r"\bPROP[A-Z_]*\s*=\s*\"([^\"]+)\"")

MODES: dict[str, list[str]] = {
    "default": ["-Xverify:all"],
    "xint": ["-Xint", "-Xverify:all"],
    "c1": ["-XX:TieredStopAtLevel=1", "-Xverify:all"],
    "coh": ["-XX:+UseCompactObjectHeaders", "-Xverify:all"],
}

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 600


def _jdk() -> tuple[str, str] | None:
    javac = shutil.which("javac")
    java = shutil.which("java")
    if javac is not None and java is not None:
        return javac, java
    home = os.environ.get("JAVA_HOME")
    if home:
        cand_c = str(Path(home) / "bin" / "javac")
        cand_j = str(Path(home) / "bin" / "java")
        if Path(cand_c).is_file() and Path(cand_j).is_file():
            return cand_c, cand_j
    return None


_CLASSES: Path | None = None
_CLASSES_MARKER: Path | None = None


def _all_sources() -> list[Path]:
    return [B3_CHECK, *RETAINED_CHECKS]


def _sources_mtime() -> float:
    return max(p.stat().st_mtime for p in _all_sources())


def _build_checks() -> Path:
    """Strict-javac the harness against compiler+RTS sources (cached, fresh).

    One shared scratch build under /tmp (never in the repo): rebuilt only
    when a harness source is newer than the last build marker.
    """
    global _CLASSES, _CLASSES_MARKER
    jdk = _jdk()
    assert jdk is not None, "no JDK available (PATH and JAVA_HOME both empty)"
    javac, _ = jdk
    if _CLASSES is not None and _CLASSES_MARKER is not None and _CLASSES.is_dir():
        if _CLASSES_MARKER.is_file() and _CLASSES_MARKER.stat().st_mtime >= _sources_mtime():
            return _CLASSES
    base = Path(os.environ.get("TMPDIR", "/tmp")) / "perf-codegen-lowering-b3-classes"
    base.mkdir(exist_ok=True)
    classes = base / "classes"
    if classes.is_dir():
        shutil.rmtree(classes)
    classes.mkdir()
    marker = base / "build.marker"
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path",
         str(ROOT / "jvm/compiler/src") + os.pathsep + str(ROOT / "jvm/rts/src"),
         *[str(s) for s in _all_sources()]],
        cwd=str(ROOT), capture_output=True, text=True, timeout=BUILD_TIMEOUT)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    marker.write_text("ok\n", encoding="utf-8")
    _CLASSES = classes
    _CLASSES_MARKER = marker
    return classes


def _run_check(classes: Path, main: str, extra_args: list[str] | None = None,
               prog_args: list[str] | None = None) -> str:
    jdk = _jdk()
    assert jdk is not None, "no JDK available"
    _, java = jdk
    run = subprocess.run(
        [java, "-Xmx1g", *(extra_args or []), "-cp", str(classes), main,
         *(prog_args or [])],
        cwd=str(ROOT), capture_output=True, text=True, timeout=RUN_TIMEOUT)
    assert run.returncode == 0, main + " failed:\n" + (run.stderr or "")[-4000:]
    return run.stdout


def _git(*args: str) -> subprocess.CompletedProcess[str]:
    try:
        return subprocess.run(
            ["git", *args], cwd=str(ROOT),
            capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError) as exc:
        raise AssertionError("git invocation failed: %s" % (exc,))


def _rel(path: Path) -> str:
    return str(path.resolve().relative_to(ROOT.resolve()))


def _touched_worktree() -> set[str]:
    """Worktree touches via diff + untracked listing (never bare status)."""
    diff = _git("diff", "--name-only", "HEAD")
    assert diff.returncode == 0, diff.stderr
    untracked = _git("ls-files", "--others", "--exclude-standard")
    assert untracked.returncode == 0, untracked.stderr
    touched: set[str] = set()
    for line in diff.stdout.splitlines() + untracked.stdout.splitlines():
        line = line.strip()
        if line:
            touched.add(line)
    return touched


def _show(rev: str, path: Path) -> str:
    proc = _git("show", "%s:%s" % (rev, _rel(path)))
    assert proc.returncode == 0, "git show failed for %s@%s" % (path, rev)
    return proc.stdout


class RegressionSourcePins(unittest.TestCase):
    """Regression: the B3 shapes are present; the pre-fix shapes are gone."""

    def test_b3_tokens_present(self) -> None:
        texts = {p: p.read_text(encoding="utf-8") for p in OWNED_SRC}
        texts[B3_CHECK] = B3_CHECK.read_text(encoding="utf-8")
        flat = "\n".join(texts.values())
        for token in B3_PRESENT_TOKENS:
            self.assertIn(token, flat, "missing B3 shape: " + token)
        self.assertIn("perf-codegen-lowering-b3-cases ok", texts[B3_CHECK])

    def test_old_shapes_absent(self) -> None:
        by_name = {p.name: p.read_text(encoding="utf-8") for p in OWNED_SRC}
        for name, tokens in ABSENT_BY_FILE.items():
            for token in tokens:
                self.assertNotIn(token, by_name[name], token + " in " + name)

    def test_change_resolves_via_diff_or_log(self) -> None:
        """The B3 delta is visible pre-commit (worktree diff) or post-commit
        (intro commit whose parent lacks the new shape)."""
        touched = _touched_worktree()
        owned_rels = {_rel(p) for p in OWNED_SRC} | {_rel(B3_CHECK)}
        if touched & owned_rels:
            diff = _git("diff", "HEAD", "--", *sorted(owned_rels & touched))
            self.assertEqual(diff.returncode, 0, diff.stderr)
            added = "\n".join(
                line[1:] for line in diff.stdout.splitlines()
                if line.startswith("+") and not line.startswith("+++"))
            # Tokens that live only in the new check file ride untracked
            # content, which `git diff HEAD` never shows.
            new_only = {"perf-codegen-lowering-b3-cases ok"}
            for token in B3_PRESENT_TOKENS:
                if token in new_only:
                    continue
                self.assertIn(token, added, "diff must carry B3 shape: " + token)
            print("info pre-commit worktree diff carries the B3 delta")
            return
        pick = {"PureWorkerLowering.java": "Note [B3 laneOf save-restore]",
                "RegionEscapeLowering.java": "Note [B3 save-restore scope threading]",
                "SelectorThunkLowering.java": "Note [B3 fused tick peel]",
                "SingleEntryThunkLowering.java": "Note [B3 fused eligibility walk]",
                "SpeculativeIsLoopLowering.java": "Note [B3 subst save-restore]",
                "TmcLowering.java": "Note [B3 counter-free self-call census]"}
        for path in (*OWNED_SRC, B3_CHECK):
            rel = _rel(path)
            if rel in NEW_FILES:
                continue
            intro = _git("log", "--format=%H", "-S", pick[path.name], "--", rel)
            self.assertEqual(intro.returncode, 0, intro.stderr)
            commits = [c for c in intro.stdout.split() if c]
            self.assertTrue(commits, "no intro commit for %s" % rel)
            parent = _git("rev-parse", commits[-1] + "^")
            self.assertEqual(parent.returncode, 0, parent.stderr)
            old = _show(parent.stdout.strip(), path)
            self.assertNotIn(pick[path.name], old,
                             "parent of %s already has the B3 shape" % rel)
            print("info post-commit intro %s parent=%s" % (rel, parent.stdout.strip()[:12]))

    def test_stays_general(self) -> None:
        for path in (*OWNED_SRC, B3_CHECK):
            text = path.read_text(encoding="utf-8")
            for lit in FORBIDDEN_LITERALS:
                self.assertNotIn(lit, text, lit + " in " + path.name)

    def test_no_new_config_surface(self) -> None:
        """The slice reads only already-registered toggles (zero new keys).

        The expected set loads from the flag-sprawl registry itself, so
        this leg adds no flag-name literals to the tree.
        """
        allowed = _registered_config_keys()
        self.assertTrue(allowed, "registry carries no sysprop entries")
        for path in (*OWNED_SRC, B3_CHECK):
            text = path.read_text(encoding="utf-8")
            for key in CONFIG_READ_RE.findall(text):
                self.assertIn(key, allowed,
                              "new config key %s in %s" % (key, path.name))
            for key in PROP_DEF_RE.findall(text):
                if key.startswith("ghcjvm."):
                    self.assertIn(key, allowed,
                                  "new config key %s in %s" % (key, path.name))
        flagged = sorted(
            p.name for p in (*OWNED_SRC, B3_CHECK)
            if "-Dghcjvm" in p.read_text(encoding="utf-8"))
        self.assertEqual(flagged, ["RegionEscapeLowering.java",
                                   "SelectorThunkLowering.java",
                                   "SingleEntryThunkLowering.java",
                                   "TmcLowering.java"],
                         "unexpected -D surface: %s" % flagged)
        diff = _git("diff", "HEAD", "--",
                    *[_rel(p) for p in (*OWNED_SRC, B3_CHECK)])
        self.assertEqual(diff.returncode, 0, diff.stderr)
        changed = [line for line in diff.stdout.splitlines()
                   if (line.startswith("+") or line.startswith("-"))
                   and not line.startswith(("+++", "---"))
                   and "-Dghcjvm" in line]
        self.assertEqual(changed, [], "slice adds -D lines: %s" % changed)


class PositiveLiveLegs(unittest.TestCase):
    """Positive (+): the new check passes live in every JVM mode."""

    def test_new_check_all_modes(self) -> None:
        classes = _build_checks()
        for mode, extra in MODES.items():
            with self.subTest(mode=mode):
                out = _run_check(classes, NEW_CHECK_CLASS, extra_args=list(extra))
                for marker in POSITIVE_MARKERS:
                    self.assertIn(marker, out, "%s missing in %s mode" % (marker, mode))
                self.assertIn("perf-codegen-lowering-b3-cases ok", out)

    def test_retained_neighbors_default_mode(self) -> None:
        classes = _build_checks()
        for main in RETAINED_CLASSES:
            with self.subTest(main=main):
                out = _run_check(classes, main, extra_args=["-Xverify:all"])
                self.assertNotIn("FAIL", out, main + " reports failures:\n" + out[-2000:])


class NegativeRefusals(unittest.TestCase):
    """Negative (-): fail-closed behavior refuses deterministically."""

    def test_negative_legs_live(self) -> None:
        classes = _build_checks()
        out = _run_check(classes, NEW_CHECK_CLASS, extra_args=["-Xverify:all"])
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, out, "%s missing" % marker)

    def test_cli_misuse_exits_2(self) -> None:
        classes = _build_checks()
        jdk = _jdk()
        assert jdk is not None, "no JDK available"
        _, java = jdk
        run = subprocess.run(
            [java, "-Xmx1g", "-Xverify:all", "-cp", str(classes), NEW_CHECK_CLASS, "bogus"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=RUN_TIMEOUT)
        self.assertEqual(run.returncode, 2, "CLI misuse must exit 2:\n" + run.stderr[-2000:])

    def test_scope_confined(self) -> None:
        touched = _touched_worktree()
        relevant = {t for t in touched
                    if t.startswith("jvm/") or t.startswith("tests/")}
        extra = relevant - ALLOWED_TOUCHED
        self.assertEqual(extra, set(), "slice touches outside its files: %s" % sorted(extra))
        # benchmarks/ is never part of the slice.
        bench = [t for t in touched if t.startswith("benchmarks/")]
        self.assertEqual(bench, [], "benchmarks touched: %s" % bench)


if __name__ == "__main__":
    unittest.main(verbosity=2)

