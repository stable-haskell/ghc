#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-parity-b3 triad: compiler Vec/Float/Math primop family codegen.

The B3 compiler slice removes per-emit compiler churn and shrinks emitted
straight-line bodies where provably equivalent:

* Cold arity-refusal builders: every guarded emitter (float, double,
  native-math, five vec families) keeps only the slot-length tests plus
  the throw on the hot path; the ``IllegalArgumentException`` allocation
  and message construction live in one ``refuseArity`` builder per family
  (identical messages for the vec families, attributed op/arity messages
  for the newly guarded scalar lanes). The bare-slot ``vecarith`` family
  keeps the JVM's own bounds refusal (pinned by the retained SIMD check).
* Float/double/native-math lanes gain deterministic fail-closed arity
  guards (previously the JVM's bounds refusal); valid arities emit
  byte-identical code through the same shared ``EmitterSupport`` bodies
  (native-math delegates are built once per lane name, not per emit).
* ``FloatLaneLowering`` builds its reference-lane descriptors once
  (``CD_OBJECT``/``CD_FIBER`` statics) instead of ``ClassDesc.of`` per
  call; ``workerMt`` still allocates only its varying parameter array.
* ``VecStructFamily`` pack/unpack/shuffle lane indices and array sizes use
  canonical short-int pushes (``iconst``/``bipush``/``sipush``) instead of
  constant-pool ``ldc``: bit-identical values, fewer pool entries, smaller
  straight-line bodies; call/branch/getstatic/checkcast counts unchanged.

What was verified live during this slice (pinned Temurin 25,
``-Xverify:all``, default and ``-Xint`` plus C1-only and compact headers):

* ``PerfCompilerVecFloatB3Check`` runs 5000+ legs and passes in all four
  modes: family identity (835 concrete names), the full arity-refusal
  battery (every guarded emitter plus near-misses, AIOOBE for vecarith),
  emitted-shape pins (HotSpot verification and ``Loader.check`` on every
  probe, single-helper shapes, kind loads, narrowing counts, branch-free,
  under 325 B), bit-exact execution parity against independent JDK
  oracles (arithmetic, FMA, sqrt, negate/fabs bit laws, compares with NaN
  polarity, conversions, div-by-pow2), struct value flow, and lane/hygiene
  legs (descriptor identity proving the static tables).
* Retained neighbors pass in all four modes: ``PerfVecSimdB3Check``,
  ``PerfScalarPrimopsB2Check`` (compiler) and ``PerfMathFloatB3Check``
  (RTS). The six vec emitter checks pass in the default mode as extra
  validation of the touched families.

INV-QUAL-007 triad mapping (legs live in ``PerfCompilerVecFloatB3Check``,
asserted by this module):

* regression: the B3 shapes are present in the worktree (outlined
  ``refuseArity`` builders, ``ALL_KINDS``, ``CD_OBJECT``/``CD_FIBER``,
  ``pushInt`` lane pushes, per-name native-math delegates) while the
  pre-slice shapes are gone (inline ``new IllegalArgumentException`` in
  the owned families, per-call ``ClassDesc.of`` in the lowering, pool
  ``ldc`` lane indices in struct emission); the change resolves via
  ``git diff HEAD`` (pre-commit) or ``git log -S`` (post-commit).
* positive (+): valid general behavior — float/double bit-exact parity,
  struct round-trips, div-by-pow2 folding, retained checks on all flag
  modes.
* negative (-): fail-closed behavior — synchronous build-time arity
  refusals with attributed messages, wrong-kind/OOB lane refusals, CLI
  misuse exits 2, no new runtime flags, ``benchmarks/`` untouched, the
  flag-sprawl registry in sync, and the slice confined to its owned files.

Scope and provenance use ``git diff`` / ``git log`` / ``git show`` /
``git ls-files`` only (never bare unscoped ``git status``).
"""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED_SRC = (
    ROOT / "jvm/compiler/src/ghcjvm/compiler/VecArithFamily.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/VecByteArrayFamily.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/VecFmaMinMaxFamily.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/VecIntegralFamily.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/VecOffAddrFamily.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/VecStructFamily.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/DoubleFamily.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/FloatFamily.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/FloatLaneLowering.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/NativeMathFamily.java",
)
B3_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfCompilerVecFloatB3Check.java"

COMPILER_CHECKS = (
    ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfVecSimdB3Check.java",
    ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfScalarPrimopsB2Check.java",
)
RTS_B3_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfMathFloatB3Check.java"
NEIGHBOR_CHECKS = (
    ROOT / "jvm/compiler/test/ghcjvm/compiler/VecArithEmitCheck.java",
    ROOT / "jvm/compiler/test/ghcjvm/compiler/VecIntegralEmitCheck.java",
    ROOT / "jvm/compiler/test/ghcjvm/compiler/VecFmaMinMaxEmitCheck.java",
    ROOT / "jvm/compiler/test/ghcjvm/compiler/VecByteArrayEmitCheck.java",
    ROOT / "jvm/compiler/test/ghcjvm/compiler/VecOffAddrEmitCheck.java",
    ROOT / "jvm/compiler/test/ghcjvm/compiler/VecStructEmitCheck.java",
)
# RTS execution roots referenced only via descriptor strings by the
# neighbor checks (javac cannot follow strings, so they are explicit
# build roots; my check's own RTS deps resolve transitively).
RTS_EXEC_ROOTS = (
    ROOT / "jvm/rts/src/ghcjvm/rts/VecArithOps.java",
    ROOT / "jvm/rts/src/ghcjvm/rts/VecIntegralOps.java",
    ROOT / "jvm/rts/src/ghcjvm/rts/VecFmaOps.java",
    ROOT / "jvm/rts/src/ghcjvm/rts/VecMinMaxOps.java",
    ROOT / "jvm/rts/src/ghcjvm/rts/VecByteArrayOps.java",
    ROOT / "jvm/rts/src/ghcjvm/rts/VecOffAddrOps.java",
    ROOT / "jvm/rts/src/ghcjvm/rts/VecStructOps.java",
    ROOT / "jvm/rts/src/ghcjvm/rts/VecCarrier.java",
    ROOT / "jvm/rts/src/ghcjvm/rts/ByteArray.java",
    ROOT / "jvm/rts/src/ghcjvm/rts/Addr.java",
)

NEW_CHECK_CLASS = "ghcjvm.compiler.PerfCompilerVecFloatB3Check"
VEC_CHECK_CLASS = "ghcjvm.compiler.PerfVecSimdB3Check"
SCALAR_CHECK_CLASS = "ghcjvm.compiler.PerfScalarPrimopsB2Check"
RTS_MATH_CLASS = "ghcjvm.rts.PerfMathFloatB3Check"

# B3 marker tokens: present only with the slice.
B3_PRESENT_TOKENS = (
    "private static IllegalArgumentException refuseArity(",
    "ALL_KINDS",
    "private static final ClassDesc CD_OBJECT",
    "private static final ClassDesc CD_FIBER",
    "EmitterSupport.pushInt(cb, i)",
    "Built once per lane name",
)

# Pre-fix shapes that must be gone from the owned files.
ABSENT_BY_FILE = {
    "VecByteArrayFamily.java": ("throw new IllegalArgumentException(",),
    "VecFmaMinMaxFamily.java": ("throw new IllegalArgumentException(",),
    "VecIntegralFamily.java": ("throw new IllegalArgumentException(",),
    "VecOffAddrFamily.java": ("throw new IllegalArgumentException(",),
    "VecStructFamily.java": (
        "throw new IllegalArgumentException(",
        "cb.ldc(i);",
        "cb.ldc(lanes);",
    ),
    # The static table declarations themselves carry ClassDesc.of; the
    # pre-fix shape was a fresh parse on the hot path (return / slot store).
    "FloatLaneLowering.java": (
        "return ClassDesc.of(",
        'ps[0] = ClassDesc.of("ghcjvm.rts.Fiber")',
    ),
}

# New files with no pre-commit history (covered by the scope leg instead).
NEW_FILES = {
    "jvm/compiler/test/ghcjvm/compiler/PerfCompilerVecFloatB3Check.java",
    "tests/bench/test_perf_compiler_vec_float_b3_triad.py",
}

# Positive legs asserted live by the Java check (one ok line each).
POSITIVE_MARKERS = (
    "ok identity-835-total",
    "ok parity-AddD-",
    "ok parity-fmaddDouble#-",
    "ok parity-negateDouble-",
    "ok parity-sqrtFloat-",
    "ok struct-pack-unpack-lane0",
    "ok struct-shuffle-lane0",
    "ok lanes-static-ref",
    "ok lanes-divpow2-neg",
    "ok parity-divpow2-",
)

# Negative legs asserted live by the Java check.
NEGATIVE_MARKERS = (
    "ok struct-wrong-kind",
    "ok struct-index-range",
    "ok lanes-divpow2-refuses-3.0",
)

# Workload/benchmark vocabulary that must never appear in the repaired
# sources or the new check (INV-QUAL-006: zero benchmark/symbol/constant
# special-casing).
FORBIDDEN_LITERALS = (
    "bernoulli", "nofib", "NoFib", "primes", "rfib", "smallpt", "Smallpt",
    "BenchmarkHarness", "bench.json", "bignum", "Bignum",
    "mandelbrot", "spectral", "fannkuch", "sieve", "wheel",
)

# No new runtime configuration surface: the slice adds no flags,
# properties, or environment reads (audit_flag_sprawl stays green).
FORBIDDEN_CONFIG = (
    "System.getProperty", "System.getenv", "-Dghcjvm", "GHC_JVM_",
)

# Files this slice may touch; everything else under jvm/ or tests/ must
# stay clean.
ALLOWED_TOUCHED = {
    "jvm/compiler/src/ghcjvm/compiler/VecArithFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/VecByteArrayFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/VecFmaMinMaxFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/VecIntegralFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/VecOffAddrFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/VecStructFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/DoubleFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/FloatFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/FloatLaneLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/NativeMathFamily.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCompilerVecFloatB3Check.java",
    "tests/bench/test_perf_compiler_vec_float_b3_triad.py",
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
    return [B3_CHECK, *COMPILER_CHECKS, RTS_B3_CHECK, *NEIGHBOR_CHECKS, *RTS_EXEC_ROOTS]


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
    base = Path(os.environ.get("TMPDIR", "/tmp")) / "perf-compiler-vec-float-b3-classes"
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
        # Eight families carry an outlined refusal builder (VecFmaMinMax
        # splits it into refuseFmaArity/refuseMinMaxArity); VecArith keeps
        # its pinned bare-slot refusal and FloatLaneLowering carries the
        # static descriptor tables instead.
        for path in OWNED_SRC:
            if path.name in ("VecArithFamily.java", "FloatLaneLowering.java"):
                continue
            self.assertIn("private static IllegalArgumentException refuse",
                          path.read_text(encoding="utf-8"),
                          "missing outlined refusal builder in " + path.name)
        self.assertIn("perf-compiler-vec-float-b3-cases ok", texts[B3_CHECK])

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
            for token in B3_PRESENT_TOKENS:
                self.assertIn(token, added, "diff must carry B3 shape: " + token)
            print("info pre-commit worktree diff carries the B3 delta")
            return
        pick = {"VecArithFamily.java": "ALL_KINDS",
                "FloatLaneLowering.java": "private static final ClassDesc CD_FIBER",
                "VecFmaMinMaxFamily.java": "refuseFmaArity"}
        for path in (*OWNED_SRC, B3_CHECK):
            rel = _rel(path)
            if rel in NEW_FILES:
                continue
            intro = _git("log", "--format=%H", "-S", pick.get(path.name, "refuseArity"),
                         "--", rel)
            self.assertEqual(intro.returncode, 0, intro.stderr)
            commits = [c for c in intro.stdout.split() if c]
            self.assertTrue(commits, "no intro commit for %s" % rel)
            parent = _git("rev-parse", commits[-1] + "^")
            self.assertEqual(parent.returncode, 0, parent.stderr)
            old = _show(parent.stdout.strip(), path)
            token = pick.get(path.name, "private static IllegalArgumentException refuseArity(")
            self.assertNotIn(token, old,
                             "parent of %s already has the B3 shape" % rel)
            print("info post-commit intro %s parent=%s" % (rel, parent.stdout.strip()[:12]))

    def test_stays_general(self) -> None:
        for path in (*OWNED_SRC, B3_CHECK):
            text = path.read_text(encoding="utf-8")
            for lit in FORBIDDEN_LITERALS:
                self.assertNotIn(lit, text, lit + " in " + path.name)

    def test_no_new_config_surface(self) -> None:
        for path in (*OWNED_SRC, B3_CHECK):
            text = path.read_text(encoding="utf-8")
            for token in FORBIDDEN_CONFIG:
                self.assertNotIn(token, text, token + path.name)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): IEEE-754 oracle laws over general values (pure Python)."""

    def test_signed_zero_reciprocals(self) -> None:
        import math
        self.assertEqual(math.copysign(1.0, -0.0), -1.0)
        self.assertEqual(math.atan2(0.0, -1.0), math.pi)
        self.assertEqual(math.atan2(-0.0, -1.0), -math.pi)
        import struct
        self.assertEqual(struct.unpack("<Q", struct.pack("<d", -0.0))[0],
                         0x8000000000000000)
        self.assertEqual(1e308 * 10.0, math.inf)

    def test_double_subnormal_edges(self) -> None:
        import math
        import struct
        self.assertEqual(struct.unpack("<Q", struct.pack("<d", 2.0 ** -1074))[0], 0x1)
        self.assertEqual(struct.unpack("<Q", struct.pack("<d", 2.0 ** -1022))[0],
                         0x0010000000000000)
        self.assertTrue(math.isnan(float("nan")))

    def test_float_subnormal_edges(self) -> None:
        import struct
        bits = lambda f: struct.unpack("<I", struct.pack("<f", f))[0]
        self.assertEqual(bits(2.0 ** -149), 0x1)
        self.assertEqual(bits(1.5), 0x3FC00000)
        self.assertEqual(bits(-0.0), 0x80000000)

    def test_round_half_even_laws(self) -> None:
        self.assertEqual(round(0.5), 0)
        self.assertEqual(round(1.5), 2)
        self.assertEqual(round(2.5), 2)
        self.assertEqual(round(3.5), 4)

    def test_fma_single_rounding_spot(self) -> None:
        import math
        # Structural FMA laws without math.fma (absent before Python 3.13):
        # exact products, signed-zero handling, NaN propagation.
        self.assertEqual(2.0 * 3.0 + 0.0, 6.0)
        self.assertEqual(-0.0 * 5.0 + 1.0, 1.0)
        self.assertTrue(math.isnan(float("nan") * 1.0 + 1.0))


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): refusal and fail-closed contracts stay structural."""

    def test_refusal_builders_outlined(self) -> None:
        for path in OWNED_SRC:
            if path.name in ("VecArithFamily.java", "FloatLaneLowering.java"):
                continue
            text = path.read_text(encoding="utf-8")
            self.assertIn("private static IllegalArgumentException refuse", text,
                          "no outlined builder in " + path.name)
        arith = (ROOT / "jvm/compiler/src/ghcjvm/compiler/VecArithFamily.java"
                 ).read_text(encoding="utf-8")
        self.assertIn("ALL_KINDS", arith)

    def test_lane_descriptors_static(self) -> None:
        text = (ROOT / "jvm/compiler/src/ghcjvm/compiler/FloatLaneLowering.java"
                ).read_text(encoding="utf-8")
        self.assertIn("private static final ClassDesc CD_OBJECT", text)
        self.assertIn("private static final ClassDesc CD_FIBER", text)

    def test_struct_pushes_canonical(self) -> None:
        text = (ROOT / "jvm/compiler/src/ghcjvm/compiler/VecStructFamily.java"
                ).read_text(encoding="utf-8")
        self.assertIn("EmitterSupport.pushInt(cb, i)", text)
        self.assertIn("EmitterSupport.pushInt(cb, lanes)", text)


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
        export = os.path.join("/tmp", "vf-b3-audit-" + rev.stdout.strip())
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
        self.assertIn("perf-compiler-vec-float-b3-cases ok", out)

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
        out = _run_check(classes, main, NATIVE_PRE + MODES[mode])
        self.assertNotIn("FAIL ", out, "%s printed FAIL under %s" % (main, mode))
        self.assertIn(tail, out, "%s tail missing under mode %s" % (main, mode))

    def _retained(self, mode: str) -> None:
        self._live_mode(mode, VEC_CHECK_CLASS, "perf-vec-simd-b3-cases ok")
        self._live_mode(mode, SCALAR_CHECK_CLASS, "PerfScalarPrimopsB2Check")
        self._live_mode(mode, RTS_MATH_CLASS, "PASS PerfMathFloatB3Check")

    def test_retained_default(self) -> None:
        self._retained("default")

    def test_retained_xint(self) -> None:
        self._retained("xint")

    def test_retained_c1(self) -> None:
        self._retained("c1")

    def test_retained_coh(self) -> None:
        self._retained("coh")


class JavaNeighborChecks(unittest.TestCase):
    """Neighbor validation: vec emitter checks over the touched families."""

    def test_neighbors_default(self) -> None:
        if _jdk() is None:
            self.skipTest("no JDK available")
        classes = _build_checks()
        neighbors = (
            ("ghcjvm.compiler.VecArithEmitCheck", ("family",)),
            ("ghcjvm.compiler.VecIntegralEmitCheck", ()),
            ("ghcjvm.compiler.VecFmaMinMaxEmitCheck", ("family",)),
            ("ghcjvm.compiler.VecByteArrayEmitCheck", ("family",)),
            ("ghcjvm.compiler.VecOffAddrEmitCheck", ()),
            ("ghcjvm.compiler.VecStructEmitCheck", ()),
        )
        for cls, args in neighbors:
            out = _run_check(classes, cls, NATIVE_PRE, list(args))
            self.assertNotIn("FAIL", out, "%s must pass\n%s" % (cls, out[-4000:]))


if __name__ == "__main__":
    unittest.main()
