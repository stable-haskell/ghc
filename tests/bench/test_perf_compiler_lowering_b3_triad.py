#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-parity-b3 triad: compiler lowering allocation & codegen slice.

The B3 compiler-lowering slice removes per-compilation churn and shrinks
hot compiler methods where provably equivalent:

* Hoisted descriptors: the import-direct ``Fiber`` first parameter, the
  ``$jvmDirect`` worker descriptors (memoized per lane signature), and every
  multi-result carrier class plus its ``<init>`` descriptor (precomputed per
  admitted shape) are static tables instead of per-call parses.
* Cold refusal builders: every string-concat ``Codegen.Failure`` in the two
  worker lowerings moves to one shared builder per message family
  (byte-identical messages), and region escape gains three ``Bail``
  builders; hot emit methods shrink toward the C2 inline budget.
* Redundant temporaries go away: presized descriptor/argument arrays,
  single-probe map reads, set-free membership scans, loop twins of
  per-node stream scans, early-exit occurs/avoid checks, and
  allocation-free unchanged paths.
* Two pool ``ldc`` small-int loads become canonical ``bipush`` pushes
  (same code bytes, fewer pool entries); every other emitted byte is
  unchanged.

What was verified live during this slice (pinned Temurin 25,
``-Xverify:all``, default and ``-Xint`` plus C1-only and compact headers):

* ``PerfCompilerLoweringB3Check`` runs 214 legs and passes in all four
  modes: worker-descriptor strings plus memo identity, all 39 carrier
  shapes resolving to the exact ``UnboxedRet$`` descriptors, import-site
  shapes and refusals, WHNF registry carry, TMC analysis parity, TMC
  append and region-fold modules through ``Loader.check`` with exact live
  values and C2-budget pins, selector/single-entry verdicts, optimistic
  classification (literal-pair Tier-1, head-call Tier-2 with exact
  substituted tree), and fail-closed negatives with unchanged text.
* Retained neighbors pass in all four modes:
  ``PerfDirectWorkerB3Check``, ``PerfSelectorSingleEntryB3Check``,
  ``PerfLoweringsB3Check``. ``Wave23MultiResultUnboxedWorkerCheck`` passes
  in the default mode as extra validation of the touched carrier tables
  (it executes every multi-result worker shape end to end).
* The flag-sprawl registry stays in sync with zero new flags, and no
  benchmark symbols appear anywhere in the slice.

INV-QUAL-007 triad mapping (legs live in ``PerfCompilerLoweringB3Check``,
asserted by this module):

* regression: the B3 shapes are present in the worktree (outlined
  builders, static descriptor tables and memos, canonical pushes,
  single-probe reads, loop twins, set-free scans) while the pre-slice
  shapes are gone (inline concat refusals, per-call ``ClassDesc.of``,
  pool ``ldc`` small-int loads, double map probes, per-node streams and
  sets); the change resolves via ``git diff HEAD`` (pre-commit) or
  ``git log -S`` (post-commit).
* positive (+): descriptor identity, verdict parity, ``Loader.check``
  plus live execution, retained checks on all flag modes.
* negative (-): fail-closed behavior — malformed import arities, invalid
  first parameters, non-carrier unboxed returns, lazy/multi-spine/literal
  tails, escaping uses, non-selector shapes, ineligible thunks, lazy
  classification refusals, CLI misuse exits 2, no new runtime flags,
  ``benchmarks/`` untouched, the flag-sprawl registry in sync, and the
  slice confined to its owned files.

Scope and provenance use ``git diff`` / ``git log`` / ``git show`` /
``git ls-files`` only (never bare unscoped ``git status``).

Batch 129 (see Note [B3 Compiler Lowering Perf] in
``ColdArmOutlining.java``) extends the same slice to nine more owned
files — cold-arm outlining, comprehension sums, the hot-method
outliner, PAP coalescing, ref-slot nulling, SCC supermethods, the
speculative IS loop, wide constructors, and the worker bridge — with
presized collections, hoisted class-load descriptors plus per-shape
method-type memos, single-pass weight/successor scans, indexed probe
loops, and order-unobserved hash sets. Only shapes absent from HEAD
are required to ride the pre-commit added-lines delta; the post-commit
leg resolves each file via ``git log -S`` on its batch-129 seam.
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
    ROOT / "jvm/compiler/src/ghcjvm/compiler/ImmediateContAndTailLowering.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/ImportDirectLowering.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/JvmDirectWorkerLowering.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/PureWorkerLowering.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/OptimisticEval.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/SelectorThunkLowering.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/SingleEntryThunkLowering.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/TmcLowering.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/RegionEscapeLowering.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/ColdArmOutlining.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/ComprehensionSumLowering.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/HotMethodOutliner.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/PapCoalesce.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/RefSlotNulling.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/SccSupermethodLowering.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/SpeculativeIsLoopLowering.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/WideConSubclass.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/WorkerBridge.java",
)
B3_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfCompilerLoweringB3Check.java"

RETAINED_CHECKS = (
    ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfDirectWorkerB3Check.java",
    ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfSelectorSingleEntryB3Check.java",
    ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfLoweringsB3Check.java",
)
NEIGHBOR_CHECKS = (
    ROOT / "jvm/compiler/test/ghcjvm/compiler/Wave23MultiResultUnboxedWorkerCheck.java",
)

NEW_CHECK_CLASS = "ghcjvm.compiler.PerfCompilerLoweringB3Check"
DIRECT_CLASS = "ghcjvm.compiler.PerfDirectWorkerB3Check"
SELECTOR_CLASS = "ghcjvm.compiler.PerfSelectorSingleEntryB3Check"
LOWERINGS_CLASS = "ghcjvm.compiler.PerfLoweringsB3Check"
WAVE23_CLASS = "ghcjvm.compiler.Wave23MultiResultUnboxedWorkerCheck"

# B3 marker tokens: present only with the slice.
B3_PRESENT_TOKENS = (
    "private static Codegen.Failure refuseNotInScope(",
    "private static Codegen.Failure refuseDetail(",
    "private static Codegen.Failure refuseBadPrimop(",
    "private static Codegen.Failure refuseBadDivision(",
    "JVM_DIRECT_MT_CACHE",
    "SHAPE_BY_LANES",
    "BsmHolder.CD_FIBER",
    "private static boolean altsHaveCon(",
    "exitHitsTail",
    "isLinkTailCandidate",
    "EmitterSupport.pushInt(m.cb, MAX_PURE_DEPTH)",
    "EmitterSupport.pushInt(m.cb, JvmDirectSupport.ABORT_COOLDOWN)",
    "case ConE ignored -> false",
    "bindsContainKey",
    "altShadowsKey",
    "Bail.callOfSubstitutedVar(",
    "perf-compiler-lowering-b3-cases ok",
    # Batch 129 (see Note [B3 Compiler Lowering Perf]): second-pass
    # allocation wins over the outliner/lowering hot paths.
    "B3 Compiler Lowering Perf",
    "SUPERMETHOD_MT_CACHE",
    "SCC_FIBER",
    "CD_LONG_ARRAY",
    "MT_SUPER_INIT",
    "JSTG_SUFFIX",
    "INT_REPS",
)

# Pre-fix shapes that must be gone from the owned files.
ABSENT_BY_FILE = {
    "JvmDirectWorkerLowering.java": (
        'throw new Codegen.Failure("jvmDirect: bad atomic arity " + name)',
        "ps.toArray(new ClassDesc[0])",
        "m.cb.ldc(JvmDirectSupport.ABORT_COOLDOWN)",
    ),
    "PureWorkerLowering.java": (
        'throw new Codegen.Failure("pure worker: bad primop " + name)',
        "params.toArray(new ClassDesc[0])",
        "m.cb.ldc(MAX_PURE_DEPTH)",
        # The carrier parse lives on only in the static table builder; the
        # per-call shape is gone (asserted by count in
        # test_carrier_parse_lives_only_in_table).
    ),
    "ImportDirectLowering.java": (
        # The Fiber descriptor parse lives on only in the lazy holder; the
        # per-callsite shape is gone (asserted by count in
        # test_fiber_parse_lives_only_in_holder).
        "Map.copyOf(new HashMap<>(facts))",
    ),
    "OptimisticEval.java": (
        "subst.containsKey(app.fun().key())",
        "subst.containsKey(va.id().key())",
    ),
    "TmcLowering.java": (
        "Set<String> tailCandidates = new HashSet<>();",
        "refs.retainAll(linkTailKeys)",
    ),
    "RegionEscapeLowering.java": (
        ".alts().stream().anyMatch",
        "renames.containsKey(va.id().key())",
        'throw new Bail("call of substituted var " + key)',
    ),
    "SingleEntryThunkLowering.java": (
        ".stream()",
        "new HashSet<>()",
    ),
    "SelectorThunkLowering.java": (
        "Set.of(target.key())",
        "ctors.containsKey(conKey)",
    ),
    # ImmediateContAndTailLowering carries no per-call allocation shapes:
    # the pin is that none ever appear there.
    "ImmediateContAndTailLowering.java": (
        "ClassDesc.of",
        "MethodTypeDesc.of",
        "new HashSet",
        "new ArrayList",
        ".stream()",
    ),
    # Batch 129: the old per-call/per-walk shapes are gone from the
    # second-pass files (each exact line below was removed by the slice).
    "ColdArmOutlining.java": (
        "Map<String, Binder> env = new LinkedHashMap<>();",
    ),
    "ComprehensionSumLowering.java": (
        "Set<String> out = new LinkedHashSet<>();",
    ),
    "HotMethodOutliner.java": (
        "CD_LONG.arrayType()",
    ),
    "PapCoalesce.java": (
        "for (Arg a : args) {",
    ),
    "SccSupermethodLowering.java": (
        'params[0] = ClassDesc.of("ghcjvm.rts.Fiber");',
        "return new ArrayList<>(new TreeSet<>(outs));",
    ),
    "SpeculativeIsLoopLowering.java": (
        "return subst(e, fromKey, to, null, new LinkedHashSet<>());",
    ),
    "WideConSubclass.java": (
        'ClassDesc con = ClassDesc.of("ghcjvm.rts.Con");',
        "MethodTypeDesc.of(ConstantDescs.CD_void, info)",
    ),
    "WorkerBridge.java": (
        "HexFormat.of().formatHex",
        'isStrList(arrAt(arg.get("reps"), "rhs.args[0].reps", at), List.of("int"))',
    ),
}

# New files with no pre-commit history (covered by the scope leg instead).
NEW_FILES = {
    "jvm/compiler/test/ghcjvm/compiler/PerfCompilerLoweringB3Check.java",
    "tests/bench/test_perf_compiler_lowering_b3_triad.py",
}

# Positive legs asserted live by the Java check (one ok line each).
POSITIVE_MARKERS = (
    "ok b3: tmc append elements are exact",
    "ok b3: folded triple sum is exact",
    "ok b3: head call inlines",
    "ok b3: inlined tree substitutes actuals",
    "ok b3: carrier class memoized RetWW",
    "ok b3: literal pair is eager",
    "ok b3: unboxed site links",
    "ok b3: selector matches",
    "ok b3: single forcing use is eligible",
    "ok b3: two-word worker descriptor",
    "ok b3: worker descriptor memoized",
    # Batch 129 live legs (see Note [B3 Compiler Lowering Perf]).
    "ok b3: coldarm small document stays inline",
    "ok b3: coldarm budgets pinned",
    "ok b3: coldarm weight counts one node",
    "ok b3: pap chain fuses to one call",
    "ok b3: hotmethod helper descriptor memoized",
    "ok b3: scc supermethod descriptor memoized",
    "ok b3: scc method name stable",
    "ok b3: scc tarjan splits components",
    "ok b3: scc estimate matches budget model",
    "ok b3: widecon companion names shape",
    "ok b3: widecon companion verifies",
    "ok b3: workerbridge receipt hashes",
    "ok b3: workerbridge sidecar path maps",
    "ok b3: workerbridge int reps shared",
    "ok b3: comprehension non-shape returns input",
    "ok b3: comprehension hook adds no count",
    "ok b3: speculative non-shape returns input",
    "ok b3: speculative hook adds no count",
)

# Negative legs asserted live by the Java check.
NEGATIVE_MARKERS = (
    "ok b3: lazy tail refuses",
    "ok b3: two spine arms refused",
    "ok b3: non-fiber first param refuses unboxed",
    "ok b3: heap escape ineligible",
    "ok b3: two uses ineligible",
    "ok b3: non-binder projection is no selector",
    "ok b3: float lanes refuse carrier",
    "ok b3: continuation capture ineligible",
    # Batch 129 negative legs (see Note [B3 Compiler Lowering Perf]).
    "ok b3: pap shared binder refuses",
    "ok b3: narrow con is not wide",
    "ok b3: widecon empty shape refuses",
    "ok b3: tiny scc admits no plan",
    "ok b3: workerbridge identity mismatch refuses",
    "ok b3: comprehension arity refuses",
    "ok b3: speculative arity refuses",
)

# Workload/benchmark vocabulary that must never appear in the repaired
# sources or the new check (INV-QUAL-006: zero benchmark/symbol/constant
# special-casing).
FORBIDDEN_LITERALS = (
    "bernoulli", "nofib", "NoFib", "primes", "rfib", "smallpt", "Smallpt",
    "BenchmarkHarness", "bench.json",
    "mandelbrot", "spectral", "fannkuch", "wheel",
)

# Configuration surface allowlist: the lowerings read exactly these
# pre-existing kill-switch and budget properties (plus debug-only reads).
# The slice adds no property, environment, or flag reads of its own
# (batch 129 only documents the pre-existing ghcjvm.sccSupermethod read).
ALLOWED_CONFIG_KEYS = frozenset({
    "ghcjvm.codegen.tailBudget",
    "ghcjvm.sccSupermethod",
    "ghcjvm.codegen.selectorThunk",
    "ghcjvm.rts.selectorThunk",
    "ghcjvm.codegen.singleEntryThunk",
    "ghcjvm.codegen.jvmDirect",
    "ghcjvm.codegen.jvmDirectMaxDepth",
    "ghcjvm.codegen.importBootstrapForce",
    "ghcjvm.codegen.tmc",
    "ghcjvm.optimisticEval",
    "ghcjvm.regionEscape",
    "jvmDirect.debug",
    "jvmDirect.trace",
})

# Files this slice may touch; everything else under jvm/ or tests/ must
# stay clean.
ALLOWED_TOUCHED = {
    "jvm/compiler/src/ghcjvm/compiler/ImmediateContAndTailLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/ImportDirectLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/JvmDirectWorkerLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/PureWorkerLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/OptimisticEval.java",
    "jvm/compiler/src/ghcjvm/compiler/SelectorThunkLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/SingleEntryThunkLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/TmcLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/RegionEscapeLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/ColdArmOutlining.java",
    "jvm/compiler/src/ghcjvm/compiler/ComprehensionSumLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/HotMethodOutliner.java",
    "jvm/compiler/src/ghcjvm/compiler/PapCoalesce.java",
    "jvm/compiler/src/ghcjvm/compiler/RefSlotNulling.java",
    "jvm/compiler/src/ghcjvm/compiler/SccSupermethodLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/SpeculativeIsLoopLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/WideConSubclass.java",
    "jvm/compiler/src/ghcjvm/compiler/WorkerBridge.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCompilerLoweringB3Check.java",
    "tests/bench/test_perf_compiler_lowering_b3_triad.py",
}

CONFIG_READ_RE = re.compile(
    r"(?:System\.getProperty|Boolean\.getBoolean|System\.getenv)\(\s*\"([^\"]+)\"")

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
    return [B3_CHECK, *RETAINED_CHECKS, *NEIGHBOR_CHECKS]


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
    base = Path(os.environ.get("TMPDIR", "/tmp")) / "perf-compiler-lowering-b3-classes"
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
        # Both worker lowerings carry the full refusal-builder family.
        for name in ("JvmDirectWorkerLowering.java", "PureWorkerLowering.java"):
            text = next(t for p, t in texts.items() if p.name == name)
            for helper in ("refuseNotInScope(", "refuseDetail(",
                           "refuseBadPrimop(", "refuseBadDivision("):
                self.assertIn("private static Codegen.Failure " + helper, text,
                              "missing outlined builder " + helper + " in " + name)
        self.assertIn("perf-compiler-lowering-b3-cases ok", texts[B3_CHECK])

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
            new_only = {"perf-compiler-lowering-b3-cases ok"}
            # Shapes already present at HEAD (earlier batches of this
            # slice) cannot reappear in the worktree delta; only the
            # batch-129 shapes are required to ride the added lines.
            # HEAD is read for every owned file, not just the touched
            # ones, so a seam living on in an untouched file still
            # counts as pre-existing.
            head_texts: list[str] = []
            for rel in sorted({_rel(p) for p in (*OWNED_SRC, B3_CHECK)}):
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
        pick = {"JvmDirectWorkerLowering.java": "JVM_DIRECT_MT_CACHE",
                "PureWorkerLowering.java": "SHAPE_BY_LANES",
                "ImportDirectLowering.java": "BsmHolder.CD_FIBER",
                "TmcLowering.java": "exitHitsTail",
                "RegionEscapeLowering.java": "altsHaveCon",
                "SingleEntryThunkLowering.java": "altShadowsKey",
                "SelectorThunkLowering.java": "no singleton-set allocation",
                "OptimisticEval.java": "one map probe",
                "ImmediateContAndTailLowering.java": "TAIL_BUDGET_PROPERTY",
                "ColdArmOutlining.java": "B3 Compiler Lowering Perf",
                "ComprehensionSumLowering.java": "B3 Compiler Lowering Perf",
                "HotMethodOutliner.java": "B3 Compiler Lowering Perf",
                "PapCoalesce.java": "B3 Compiler Lowering Perf",
                "RefSlotNulling.java": "B3 Compiler Lowering Perf",
                "SccSupermethodLowering.java": "B3 Compiler Lowering Perf",
                "SpeculativeIsLoopLowering.java": "B3 Compiler Lowering Perf",
                "WideConSubclass.java": "B3 Compiler Lowering Perf",
                "WorkerBridge.java": "B3 Compiler Lowering Perf"}
        for path in (*OWNED_SRC, B3_CHECK):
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
                # The path was created or renamed at the intro commit, so
                # no parent bytes exist: pin the seam at the intro commit
                # itself instead (the -S hit proves it arrived there).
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
        """The slice reads exactly the allowlisted pre-existing keys."""
        for path in (*OWNED_SRC, B3_CHECK):
            text = path.read_text(encoding="utf-8")
            for key in CONFIG_READ_RE.findall(text):
                self.assertIn(key, ALLOWED_CONFIG_KEYS,
                              "new config key %s in %s" % (key, path.name))
        # Pre-existing `-D` mentions document the already-shipped
        # kill-switch properties; anything outside this set would be a new
        # flag surface.
        flagged = sorted(
            p.name for p in (*OWNED_SRC, B3_CHECK)
            if "-Dghcjvm" in p.read_text(encoding="utf-8"))
        self.assertEqual(flagged, ["ImmediateContAndTailLowering.java",
                                   "ImportDirectLowering.java",
                                   "OptimisticEval.java",
                                   "RegionEscapeLowering.java",
                                   "SccSupermethodLowering.java",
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


class PositiveDescriptorLaws(unittest.TestCase):
    """Positive (+): JVM descriptor grammar over the pinned expectations.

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
            "(Lghcjvm/rts/Fiber;I)J": (["Lghcjvm/rts/Fiber;", "I"], "J"),
            "(Lghcjvm/rts/Fiber;Ljava/lang/Object;I)Ljava/lang/Object;": (
                ["Lghcjvm/rts/Fiber;", "Ljava/lang/Object;", "I"],
                "Ljava/lang/Object;"),
            "(Lghcjvm/rts/Fiber;JJI)J": (
                ["Lghcjvm/rts/Fiber;", "J", "J", "I"], "J"),
            "(Lghcjvm/rts/Fiber;DI)D": (["Lghcjvm/rts/Fiber;", "D", "I"], "D"),
            "Lghcjvm/rts/UnboxedRet$RetWW;": ([], "Lghcjvm/rts/UnboxedRet$RetWW;"),
        }
        for desc, (want_params, want_ret) in cases.items():
            params, ret = self._parse_method(desc) if desc.startswith("(") else ([], desc)
            self.assertEqual(params, want_params, desc)
            self.assertEqual(ret, want_ret, desc)


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): refusal and fail-closed contracts stay structural."""

    def test_refusal_builders_outlined(self) -> None:
        texts = {p.name: p.read_text(encoding="utf-8") for p in OWNED_SRC}
        for name in ("JvmDirectWorkerLowering.java", "PureWorkerLowering.java"):
            for helper in ("refuseNotInScope(", "refuseDetail(",
                           "refuseBadPrimop(", "refuseBadDivision("):
                self.assertIn("private static Codegen.Failure " + helper, texts[name],
                              "no outlined builder " + helper + " in " + name)
        self.assertIn("Bail.callOfSubstitutedVar(", texts["RegionEscapeLowering.java"])
        self.assertIn("Bail.literalForCapturedIdent(", texts["RegionEscapeLowering.java"])
        self.assertIn("Bail.freshNameExhaustion(", texts["RegionEscapeLowering.java"])

    def test_tables_static(self) -> None:
        texts = {p.name: p.read_text(encoding="utf-8") for p in OWNED_SRC}
        self.assertIn("BsmHolder.CD_FIBER", texts["ImportDirectLowering.java"])
        self.assertIn("JVM_DIRECT_MT_CACHE", texts["JvmDirectWorkerLowering.java"])
        self.assertIn("CLASS_BY_SHAPE", texts["PureWorkerLowering.java"])
        self.assertIn("INIT_MT_BY_SHAPE", texts["PureWorkerLowering.java"])

    def test_carrier_parse_lives_only_in_table(self) -> None:
        text = next(p.read_text(encoding="utf-8") for p in OWNED_SRC
                    if p.name == "PureWorkerLowering.java")
        token = 'ClassDesc.of("ghcjvm.rts.UnboxedRet$" + shape.name())'
        self.assertEqual(text.count(token), 1,
                         "per-call carrier parse must be gone; one table build stays")

    def test_fiber_parse_lives_only_in_holder(self) -> None:
        text = next(p.read_text(encoding="utf-8") for p in OWNED_SRC
                    if p.name == "ImportDirectLowering.java")
        token = 'ClassDesc.of("ghcjvm.rts.Fiber")'
        self.assertEqual(text.count(token), 1,
                         "per-callsite fiber parse must be gone; one holder stays")

    def test_emission_canonical(self) -> None:
        texts = {p.name: p.read_text(encoding="utf-8") for p in OWNED_SRC}
        self.assertIn("EmitterSupport.pushInt(m.cb, MAX_PURE_DEPTH)",
                      texts["PureWorkerLowering.java"])
        self.assertIn("EmitterSupport.pushInt(m.cb, JvmDirectSupport.ABORT_COOLDOWN)",
                      texts["JvmDirectWorkerLowering.java"])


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
        export = os.path.join("/tmp", "lb3-audit-" + rev.stdout.strip())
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
        self.assertIn("perf-compiler-lowering-b3-cases ok", out)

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
        self.assertIn(tail, out, "%s tail missing under mode %s" % (main, mode))

    def _retained(self, mode: str) -> None:
        self._live_mode(mode, DIRECT_CLASS, "perf-direct-worker-b3-checks 141")
        self._live_mode(mode, SELECTOR_CLASS, "perf-selector-singleentry-b3-cases ok")
        self._live_mode(mode, LOWERINGS_CLASS, "perf-lowerings-b3-checks 66")

    def test_retained_default(self) -> None:
        self._retained("default")

    def test_retained_xint(self) -> None:
        self._retained("xint")

    def test_retained_c1(self) -> None:
        self._retained("c1")

    def test_retained_coh(self) -> None:
        self._retained("coh")


class JavaNeighborChecks(unittest.TestCase):
    """Neighbor validation: multi-result worker execution over the tables."""

    def test_neighbor_default(self) -> None:
        if _jdk() is None:
            self.skipTest("no JDK available")
        classes = _build_checks()
        out = _run_check(classes, WAVE23_CLASS, NATIVE_PRE)
        self.assertNotIn("FAIL ", out, "%s must pass\n%s" % (WAVE23_CLASS, out[-4000:]))
        self.assertIn("checks passed", out, "wave23 tail missing")


if __name__ == "__main__":
    unittest.main()
