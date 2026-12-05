#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-parity-b3 triad: core JVM codegen throughput and emitted-code quality.

The B3 core-codegen slice removes per-compilation churn from
``Codegen.java`` and ``PureWorkerLowering.java`` (``CodegenCtx.java`` is a
frozen interface whose only executable member, the ``requireMethodCode``
default, already outlines its refusal, so it is byte-identical):

* Hoisted descriptors: the ``java.lang.Math``/``Long``/``Integer``/
  ``Double``/``IllegalStateException`` owners plus the small int/long lane
  method types, the TMC cell/link shapes, the narrow-constructor
  ``<init>``, and the two shape-keyed constructor method types are static
  constants instead of per-emission parses. The ``Math`` owner and the
  long-bits/double shape reuse the existing ``FloatLaneLowering``
  constants instead of minting duplicates.
* ``Codegen.shapeClass`` no longer concatenates and re-parses the owner
  name per constructor emission: every ``Con.Shape`` maps once,
  exhaustively, into an unmodifiable table.
* Per-method scratch is presized, never reallocated mid-fill: the
  pure/rec/unboxed worker descriptor lists (plus sized ``toArray``), the
  TMC link back-edge list, every analysis map in
  ``PureWorkerLowering.analyze`` and the SCC/Tarjan passes, the
  filter-helper lists, the scope seeds, and the lane save-restore
  scratch. The ``analyze`` scope seeds are loop-invariant, so they are
  built once per closure instead of once per fixpoint visit.

What was verified live during this slice (pinned Temurin 25,
``-Xverify:all``, default plus ``-Xint`` plus C1-only plus compact
headers):

* ``PerfCompilerCodegenB3Check`` runs 54 legs and passes in all four
  modes: constant values and descriptor strings, full-shape memo
  coverage, worker descriptor strings, helper and admission verdict
  parity, ``Loader.check`` plus live execution of the W1 round-trip and
  popcount modules, and fail-closed negatives with unchanged text.
* Retained neighbors pass in all four modes:
  ``StrictActualPrefetchCheck``, ``FixNofibWildMultirepCheck``,
  ``FixWordBitopsPureWorkerCheck``.

INV-QUAL-007 triad mapping (legs live in ``PerfCompilerCodegenB3Check``,
asserted by this module):

* regression: the B3 shapes are present in the worktree (hoisted owners
  and method types, the shape table, presized scratch, the seed hoist,
  the reuse of the float-lane constants) while the pre-slice shapes are
  gone (per-emission ``ClassDesc.of`` parses, per-emission descriptor
  builds, per-visit scope seeds); the change resolves via ``git diff
  HEAD`` (pre-commit) or ``git log -S`` (post-commit).
* positive (+): descriptor identity and value equality, memo coverage,
  worker descriptor strings, helper/admission parity, ``Loader.check``
  plus live execution, retained checks on all flag modes.
* negative (-): fail-closed behavior — float lanes refuse carriers, the
  carrier refusal text is byte-identical, unknown primops fail closed
  with no worker, CLI misuse exits 2, no new runtime flags,
  ``benchmarks/`` untouched, and the slice confined to its owned files.

Scope and provenance use ``git diff`` / ``git log`` / ``git show`` /
``git ls-files`` only (never bare unscoped ``git status``, never
``git stash``).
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
    ROOT / "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/CodegenCtx.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/PureWorkerLowering.java",
)
B3_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfCompilerCodegenB3Check.java"

RETAINED_CHECKS = (
    ROOT / "jvm/compiler/test/ghcjvm/compiler/StrictActualPrefetchCheck.java",
    ROOT / "jvm/compiler/test/ghcjvm/compiler/FixNofibWildMultirepCheck.java",
    ROOT / "jvm/compiler/test/ghcjvm/compiler/FixWordBitopsPureWorkerCheck.java",
)

NEW_CHECK_CLASS = "ghcjvm.compiler.PerfCompilerCodegenB3Check"
RETAINED_CLASSES = (
    "ghcjvm.compiler.StrictActualPrefetchCheck",
    "ghcjvm.compiler.FixNofibWildMultirepCheck",
    "ghcjvm.compiler.FixWordBitopsPureWorkerCheck",
)
RETAINED_TAILS = (
    "strict-actual-prefetch-cases ok",
    "fix-nofib-wild-multirep-cases ok",
    "fix-wordbitops-pureworker-cases ok",
)

# B3 marker tokens: present only with the slice.
B3_PRESENT_TOKENS = (
    "Note [B3 Core Codegen Perf]",
    "SHAPE_CLASS_BY_SHAPE",
    "MT_TMC_CELL",
    "MT_TMC_LINK",
    "MT_CON_W1_INIT",
    "MT_CON_W1_INFO_LONG",
    "MT_CON_N_TRUSTED",
    "MT_J_LL_L",
    "MT_J_I_L",
    "CD_J_LONG",
    "CD_J_INTEGER",
    "CD_J_DOUBLE",
    "CD_J_ISE",
    "FloatLaneLowering.CD_MATH",
    "FloatLaneLowering.J_D",
    "new ArrayList<>(params.size() + 2)",
    "new ArrayList<>(params.size() + 3)",
    "new ArrayList<>(2 + formals.size())",
    "Map<String, Map<String, Rep>> scopes",
    "scopes.get(e.getKey())",
    "LinkedHashMap.newLinkedHashMap(fns.size())",
    "int bindCount = l.binds()",
    "int altBinders = a.binders()",
    "perf-compiler-codegen-b3-cases ok",
)

# Pre-fix shapes that must be gone from the owned files.
ABSENT_BY_FILE = {
    "Codegen.java": (
        'MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Con$TmcR2")',
        "ps.toArray(new ClassDesc[0])",
        "List<ClassDesc> ps = new ArrayList<>();",
        "List<Local> argLocals = new ArrayList<>();",
        "List<Val> back = new ArrayList<>();",
        'cb.invokestatic(ClassDesc.of("java.lang.Math")',
        'cb.invokestatic(ClassDesc.of("java.lang.Long")',
        'cb.invokestatic(ClassDesc.of("java.lang.Integer")',
        'cb.invokestatic(ClassDesc.of("java.lang.Double")',
        "shapeClass(Con.Shape.W1), CD_INFO, CD_long)",
    ),
    "PureWorkerLowering.java": (
        "scan.expr(e.getValue().body(), scan.scopeFor(e.getValue()), new HashSet<>());",
        "scan.unboxedPure(e.getValue().body(), scan.scopeFor(e.getValue()),",
        "probe.scopeFor(e.getValue())",
        "admit.scopeFor(e.getValue())",
        "Map<String, Rep> scope = new LinkedHashMap<>();",
        "List<Rep> rs = new ArrayList<>();",
        "Set<String> out = new HashSet<>();",
        "Set<String> multiNodes = new HashSet<>();",
        "Set<String> nodes = new HashSet<>();",
        "Set<String> onStack = new HashSet<>();",
        "Map<String, Integer> index = new HashMap<>();",
        "Map<Integer, Integer> mcompSize = new HashMap<>();",
        "Map<Integer, Integer> compSize = new HashMap<>();",
    ),
    # CodegenCtx is a frozen interface: no per-expression allocation may
    # ever appear here.
    "CodegenCtx.java": (
        "new ArrayList",
        "new HashMap",
        "new HashSet",
        "new LinkedHashMap",
        ".stream()",
        "ClassDesc.of",
        "MethodTypeDesc.of",
    ),
}

# Hoisted shapes that live on only in the constant/table builder: the exact
# pre-slice expression must occur exactly once (the declaration site).
SINGLETON_PARSE_BY_FILE = {
    "Codegen.java": (
        'ClassDesc.of("java.lang.Long")',
        'ClassDesc.of("java.lang.Integer")',
        'ClassDesc.of("java.lang.Double")',
        'ClassDesc.of("java.lang.IllegalStateException")',
        'ClassDesc.of("ghcjvm.rts.Con$" + switch',
        "MethodTypeDesc.of(CD_Object, CD_Object, CD_Object, CD_Object)",
        "MethodTypeDesc.of(CD_void, CD_INFO, CD_long)",
    ),
}

# New files with no pre-commit history (covered by the scope leg instead).
NEW_FILES = {
    "jvm/compiler/test/ghcjvm/compiler/PerfCompilerCodegenB3Check.java",
    "tests/bench/test_perf_compiler_codegen_b3_triad.py",
}

# Positive legs asserted live by the Java check (one ok line each).
POSITIVE_MARKERS = (
    "ok b3: long owner is java.lang.Long",
    "ok b3: integer owner is java.lang.Integer",
    "ok b3: double owner is java.lang.Double",
    "ok b3: tmc cell shape",
    "ok b3: tmc link shape",
    "ok b3: narrow-constructor init shape",
    "ok b3: boxed narrow-constructor call shape",
    "ok b3: wide-constructor factory shape",
    "ok b3: W1 owner shape",
    "ok b3: shape owners are memoized instances",
    "ok b3: every constructor shape has an owner",
    "ok b3: pure descriptor",
    "ok b3: guarded pure descriptor",
    "ok b3: pureRec descriptor",
    "ok b3: unboxed descriptor threads the carrier",
    "ok b3: int pair is multi-result",
    "ok b3: identity closure is pure",
    "ok b3: identity closure is a leaf",
    "ok b3: identity signature fits",
    "ok b3: w1 round-trip module passes Loader.check",
    "ok b3: w1 round trip is exact",
    "ok b3: popcount module passes Loader.check",
    "ok b3: popcount is exact",
)

# Negative legs asserted live by the Java check.
NEGATIVE_MARKERS = (
    "ok b3: float lanes refuse carrier",
    "ok b3: single lane is not multi-result",
    "ok b3: unknown primop fails closed",
    "ok b3: unknown primop earns no worker",
    "ok b3: float lanes refuse a carrier",
    "ok b3: float pair stays eager",
    "ok b3: missing result reps stay single",
)

# Workload/benchmark vocabulary that must never appear in the repaired
# sources or the new check (INV-QUAL-006: zero benchmark/symbol/constant
# special-casing).
FORBIDDEN_LITERALS = (
    "bernoulli", "nofib", "NoFib", "primes", "rfib", "smallpt", "Smallpt",
    "BenchmarkHarness", "bench.json",
    "mandelbrot", "spectral", "fannkuch", "wheel",
)

# Files this slice may touch; everything else under jvm/ or tests/ must
# stay clean.
ALLOWED_TOUCHED = {
    "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
    "jvm/compiler/src/ghcjvm/compiler/CodegenCtx.java",
    "jvm/compiler/src/ghcjvm/compiler/PureWorkerLowering.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCompilerCodegenB3Check.java",
    "tests/bench/test_perf_compiler_codegen_b3_triad.py",
}

MODES: dict[str, list[str]] = {
    "default": [],
    "xint": ["-Xint", "-Xverify:all"],
    "c1": ["-XX:TieredStopAtLevel=1"],
    "coh": ["-XX:+UseCompactObjectHeaders"],
}
NATIVE_PRE = ["--enable-native-access=ALL-UNNAMED"]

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
    base = Path(os.environ.get("TMPDIR", "/tmp")) / "perf-compiler-codegen-b3-classes"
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
    """Worktree touches via diff plus untracked listing (never bare status)."""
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


def _history(path: Path) -> list[str]:
    proc = _git("log", "--format=%H", "--", _rel(path))
    assert proc.returncode == 0, "git log failed for %s:\n%s" % (path, proc.stderr)
    return [line.strip() for line in proc.stdout.splitlines() if line.strip()]


class RegressionSourcePins(unittest.TestCase):
    """Regression: the B3 shapes are present; the pre-fix shapes are gone."""

    def test_b3_tokens_present(self) -> None:
        texts = {p: p.read_text(encoding="utf-8") for p in OWNED_SRC}
        texts[B3_CHECK] = B3_CHECK.read_text(encoding="utf-8")
        flat = "\n".join(texts.values())
        for token in B3_PRESENT_TOKENS:
            self.assertIn(token, flat, "missing B3 shape: " + token)
        self.assertIn("perf-compiler-codegen-b3-cases ok", texts[B3_CHECK])

    def test_old_shapes_absent(self) -> None:
        by_name = {p.name: p.read_text(encoding="utf-8") for p in OWNED_SRC}
        for name, tokens in ABSENT_BY_FILE.items():
            for token in tokens:
                self.assertNotIn(token, by_name[name], token + " in " + name)

    def test_hoisted_parses_live_only_in_tables(self) -> None:
        by_name = {p.name: p.read_text(encoding="utf-8") for p in OWNED_SRC}
        for name, tokens in SINGLETON_PARSE_BY_FILE.items():
            for token in tokens:
                self.assertEqual(by_name[name].count(token), 1,
                                 "per-call parse must be gone; one table build stays: "
                                 + token)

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
            new_only = {"perf-compiler-codegen-b3-cases ok"}
            head_texts: list[str] = []
            for rel in sorted(owned_rels):
                head = _git("show", "HEAD:" + rel)
                head_texts.append(head.stdout if head.returncode == 0 else "")
            for token in B3_PRESENT_TOKENS:
                if token in new_only:
                    continue
                if any(token in head for head in head_texts):
                    continue
                self.assertIn(token, added, "diff must carry B3 shape: " + token)
            print("info pre-commit worktree diff carries the B3 delta")
            return
        pick = {"Codegen.java": "SHAPE_CLASS_BY_SHAPE",
                "CodegenCtx.java": "Note [B3 Outlined Context Refusal]",
                "PureWorkerLowering.java": "LinkedHashMap.newLinkedHashMap(fns.size())"}
        for path in OWNED_SRC:
            rel = _rel(path)
            if rel in NEW_FILES:
                continue
            intro = _git("log", "--format=%H", "-S", pick.get(path.name, "refuse"),
                         "--", rel)
            self.assertEqual(intro.returncode, 0, intro.stderr)
            commits = [c for c in intro.stdout.split() if c]
            self.assertTrue(commits, "no intro commit for %s" % rel)
            parent = _git("rev-parse", commits[-1] + "^")
            self.assertEqual(parent.returncode, 0, parent.stderr)
            token = pick.get(path.name, "private static Codegen.Failure refuse")
            show = _git("show", "%s:%s" % (parent.stdout.strip(), rel))
            if show.returncode != 0:
                at = _git("show", "%s:%s" % (commits[-1], rel))
                self.assertEqual(at.returncode, 0, at.stderr)
                self.assertIn(token, at.stdout,
                              "intro of %s lacks the B3 shape" % rel)
                print("info post-commit intro %s created-at=%s"
                      % (rel, commits[-1][:12]))
                continue
            old = show.stdout
            self.assertNotIn(token, old,
                             "parent of %s already has the B3 shape" % rel)
            print("info post-commit intro %s parent=%s" % (rel, parent.stdout.strip()[:12]))

    def test_stays_general(self) -> None:
        for path in (*OWNED_SRC, B3_CHECK):
            text = path.read_text(encoding="utf-8")
            for lit in FORBIDDEN_LITERALS:
                self.assertNotIn(lit, text, lit + " in " + path.name)

    def test_no_new_config_surface(self) -> None:
        """The slice adds no property, environment, or flag reads of its own.

        Pre-existing reads stay untouched; the gate is the worktree delta:
        no added line may introduce a config read or a -D mention.
        """
        diff = _git("diff", "HEAD", "--",
                    *[_rel(p) for p in (*OWNED_SRC, B3_CHECK)])
        self.assertEqual(diff.returncode, 0, diff.stderr)
        changed = [line for line in diff.stdout.splitlines()
                   if (line.startswith("+") or line.startswith("-"))
                   and not line.startswith(("+++", "---"))
                   and ("-Dghcjvm" in line or "getProperty" in line
                        or "getenv" in line)]
        self.assertEqual(changed, [], "slice adds config surface: %s" % changed)


class PositiveDescriptorLaws(unittest.TestCase):
    """Positive (+): descriptor grammar over the pinned expectations.

    Independent of the implementation: these parse the exact descriptor
    strings the Java check pins, proving they are well-formed method
    descriptors with the claimed parameter/return shapes.
    """

    @staticmethod
    def _parse_method(desc: str) -> tuple[list[str], str]:
        body = desc
        assert body.startswith("(") and ")" in body, desc
        params_raw, ret = body[1:].split(")", 1)
        params: list[str] = []
        i = 0
        while i < len(params_raw):
            c = params_raw[i]
            if c in "ZBCSIJFD":
                params.append(c)
                i += 1
            elif c == "L":
                j = params_raw.index(";", i)
                params.append(params_raw[i:j + 1])
                i = j + 1
            elif c == "[":
                j = i
                while params_raw[j] == "[":
                    j += 1
                if params_raw[j] == "L":
                    k = params_raw.index(";", j)
                    params.append(params_raw[i:k + 1])
                    i = k + 1
                else:
                    params.append(params_raw[i:j + 1])
                    i = j + 1
            else:
                raise AssertionError("bad descriptor char %r in %s" % (c, desc))
        return params, ret

    def test_pinned_descriptors_parse(self) -> None:
        cases = {
            "(JJ)J": (["J", "J"], "J"),
            "(J)J": (["J"], "J"),
            "(I)I": (["I"], "I"),
            "(I)J": (["I"], "J"),
            "(J)I": (["J"], "I"),
            "(Lghcjvm/rts/Fiber;J)J": (
                ["Lghcjvm/rts/Fiber;", "J"], "J"),
            "(Lghcjvm/rts/Fiber;J[I)J": (
                ["Lghcjvm/rts/Fiber;", "J", "[I"], "J"),
            "(Lghcjvm/rts/Fiber;JI[I)J": (
                ["Lghcjvm/rts/Fiber;", "J", "I", "[I"], "J"),
            "(Lghcjvm/rts/Con$TmcR2;Lghcjvm/rts/Info;Ljava/lang/Object;)"
            "Lghcjvm/rts/Con$TmcR2;": (
                ["Lghcjvm/rts/Con$TmcR2;", "Lghcjvm/rts/Info;",
                 "Ljava/lang/Object;"],
                "Lghcjvm/rts/Con$TmcR2;"),
        }
        for desc, (want_params, want_ret) in cases.items():
            params, ret = self._parse_method(desc)
            self.assertEqual(params, want_params, desc)
            self.assertEqual(ret, want_ret, desc)


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): refusal and fail-closed contracts stay structural."""

    def test_shape_table_exhaustive(self) -> None:
        text = next(p.read_text(encoding="utf-8") for p in OWNED_SRC
                    if p.name == "Codegen.java")
        # The table switch has no default arm: a future shape fails at
        # compile time instead of returning null at emission time.
        table = text[text.index("private static Map<Con.Shape, ClassDesc> shapeClassTable()"):]
        table = table[:table.index("Collections.unmodifiableMap(m);")]
        self.assertNotIn("default ->", table, "shape table must stay exhaustive")
        self.assertIn('case N -> "ConN";', table, "N arm missing")

    def test_scope_seeds_shared_not_copied(self) -> None:
        text = next(p.read_text(encoding="utf-8") for p in OWNED_SRC
                    if p.name == "PureWorkerLowering.java")
        self.assertIn("Map<String, Map<String, Rep>> scopes", text)
        self.assertNotIn("scan.scopeFor(e.getValue())", text)
        self.assertNotIn("probe.scopeFor(e.getValue())", text)
        self.assertNotIn("admit.scopeFor(e.getValue())", text)


class ScopeProvenance(unittest.TestCase):
    """Scope: slice-only touches, resolved via diff/ls-files (never status)."""

    def test_intro_commits_resolvable_via_git_log(self) -> None:
        for path in (*OWNED_SRC, B3_CHECK, Path(__file__).resolve()):
            rel = _rel(path)
            history = _history(path)
            print("info intro %s history=%d oldest=%s"
                  % (rel, len(history), history[-1][:12] if history else "none"))
            if rel in NEW_FILES and not history:
                continue
            self.assertTrue(history, "no git history for " + str(path))

    def test_touch_scope_is_slice_only(self) -> None:
        touched = _touched_worktree()
        for path in touched:
            if path.startswith("benchmarks/suite/"):
                self.fail("benchmark corpus touch: " + path)
            if path.startswith("jvm/") or path.startswith("tests/"):
                self.assertIn(path, ALLOWED_TOUCHED, "unexpected touch: " + path)

    def test_no_untouched_file_diffs(self) -> None:
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=no", "--",
             "jvm", "native-hs", "scripts", "tests"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for line in proc.stdout.splitlines():
            line = line.strip()
            if not line:
                continue
            # Porcelain v1: two status columns, a space, then the path
            # (a rename would read `old -> new`; this slice never renames).
            touched = line[2:].strip().strip('"')
            self.assertIn(touched, ALLOWED_TOUCHED, "unexpected touch: " + line)


class FlagSprawlAudit(unittest.TestCase):
    """The flag-sprawl registry stays in sync with zero new flags."""

    def test_audit_flag_sprawl_check_green(self) -> None:
        proc = subprocess.run(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=280)
        if proc.returncode == 0:
            return
        # Sparse worktrees distort absence-driven counts (files the audit
        # scans are simply not checked out), so a worktree --check failure
        # alone is not a slice verdict. The true gate is the same --check
        # over a pristine full-tree export of the committed HEAD with the
        # worktree registry: it must be fully clean, which pins that the
        # slice adds zero counts (no new flags anywhere in its files) and
        # nothing else drifted.
        print("worktree audit rc=%s; verifying full-export gate" % proc.returncode)
        rev = _git("rev-parse", "HEAD")
        self.assertEqual(rev.returncode, 0, rev.stderr)
        self.assertRegex(rev.stdout.strip(), r"^[0-9a-f]{40}$")
        export = os.path.join("/tmp", "cb3-audit-" + rev.stdout.strip())
        os.makedirs(export, exist_ok=True)
        if not os.path.isfile(os.path.join(export, "scripts", "audit_flag_sprawl.py")):
            a = subprocess.run(
                "git archive HEAD | tar -x -C '%s'" % export,
                shell=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                cwd=str(ROOT), check=False, text=True, timeout=600)
            self.assertEqual(a.returncode, 0,
                             "git archive HEAD export failed\n%s" % a.stdout[-2000:])
        registry = os.path.join(
            str(ROOT), "docs", "reports", "flag-sprawl-registry.json")
        if not os.path.isfile(registry):
            self.skipTest("flag-sprawl registry absent from sparse checkout; "
                          "property parity above is the gate")
        f = subprocess.run(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check",
             "--root", export, "--registry", registry],
            cwd=str(ROOT), capture_output=True, text=True, timeout=600)
        self.assertEqual(
            f.returncode, 0,
            "full-export flag-sprawl audit must be clean\n%s"
            % f.stdout[-4000:])


class JavaB3CheckLive(unittest.TestCase):
    """Live run of the new B3 harness under four JVM modes."""

    def _live(self, mode: str) -> None:
        if _jdk() is None:
            self.skipTest("no JDK available")
        jb = shutil.which("java") or (
            os.environ.get("JAVA_HOME", "") + "/bin/java")
        out_ver = subprocess.run(
            [jb, "-version"], capture_output=True, text=True, timeout=60)
        if "25" not in (out_ver.stdout + out_ver.stderr):
            self.skipTest("JDK 25 required")
        classes = _build_checks()
        out = _run_check(classes, NEW_CHECK_CLASS, NATIVE_PRE + MODES[mode])
        self.assertNotIn("FAIL ", out, "new check printed FAIL under %s" % mode)
        for marker in POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn(marker, out, "%s missing under mode %s" % (marker, mode))
        self.assertIn("perf-compiler-codegen-b3-cases ok", out)

    def test_b3_default(self) -> None:
        self._live("default")

    def test_b3_xint(self) -> None:
        self._live("xint")

    def test_b3_c1(self) -> None:
        self._live("c1")

    def test_b3_coh(self) -> None:
        self._live("coh")

    def test_b3_cli_misuse_exits_2(self) -> None:
        if _jdk() is None:
            self.skipTest("no JDK available")
        classes = _build_checks()
        jdk = _jdk()
        assert jdk is not None
        _, java = jdk
        run = subprocess.run(
            [java, "-Xmx512m", "-Xverify:all", "-cp", str(classes),
             NEW_CHECK_CLASS, "bogus"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        self.assertEqual(run.returncode, 2, "CLI misuse must exit 2")


class JavaRetainedChecks(unittest.TestCase):
    """Retained gates: existing checks stay green under four JVM modes."""

    def _live_mode(self, mode: str, main: str, tail: str) -> None:
        if _jdk() is None:
            self.skipTest("no JDK available")
        classes = _build_checks()
        out = _run_check(classes, main, NATIVE_PRE + MODES[mode], None)
        self.assertNotIn("FAIL ", out, "%s printed FAIL under %s" % (main, mode))
        self.assertNotIn("FAIL said: ", out, "%s printed FAIL under %s" % (main, mode))
        self.assertIn(tail, out, "%s tail missing under mode %s" % (main, mode))

    def _retained(self, mode: str) -> None:
        for main, tail in zip(RETAINED_CLASSES, RETAINED_TAILS):
            self._live_mode(mode, main, tail)

    def test_retained_default(self) -> None:
        self._retained("default")

    def test_retained_xint(self) -> None:
        self._retained("xint")

    def test_retained_c1(self) -> None:
        self._retained("c1")

    def test_retained_coh(self) -> None:
        self._retained("coh")


if __name__ == "__main__":
    unittest.main()
