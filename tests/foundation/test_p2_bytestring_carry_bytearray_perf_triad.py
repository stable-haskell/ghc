# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the Batch 43 Slot 1B P2 scalar/buffer remediation.

Defect: GHC's divisor-guard and unboxing towers leave redundant re-scrutiny
behind (``case v of w { default -> case w of w1 { default -> ... } }``), which
keeps small recursive loops just large enough that ``licm-branch-case``
cannot unswitch their loop-invariant unpacks. The open P2 scalar/buffer
micro-regressions share this shape: ``tail-sum:int64`` (Int64 unboxing
towers), ``carry-overflow:default`` (``!!``/modulo workers), and the
``bytestring-builder-binary`` / ``bytearray-compare-copy:copy`` checksum and
fill loops whose counted bodies stay hidden behind alias towers.

Repair (general, zero benchmark/symbol/constant recognition):
``PeepholeLicmPass`` rule ``case-var-alias-fold`` (``tryFoldVarAliasCase``)
folds a single-``default``-arm ``prim`` case over a bare unboxed
(non-``void``, non-reference) variable to ``BODY[wb := v]``. A bare unboxed
variable is always evaluated, so dropping the redundant case preserves exact
strictness whether or not the body mentions the binder, and substituting a
variable duplicates no work. Substitution is capture-avoiding
(``Substitution.apply`` fails closed), a ``void`` (``State#``) scrutinee
never folds, and non-variable scrutinees (e.g. primop applications) never
fold so no work is duplicated.

INV-QUAL-007 triad mapping (all legs live in this module plus the Java check
it drives):

* regression: the exact rule vocabulary absent pre-fix
  (``case-var-alias-fold``, ``tryFoldVarAliasCase``), the
  ``Wave43AliasFoldCheck`` leg vocabulary, and the pinned same-source
  canonical benchmark inputs (SHA-256 over the four ``Main.hs`` files, which
  must stay registered in the canonical suite manifest);
* positive (+): valid general behaviour that must stay green — the Java check
  runs green (nested ``Int#`` towers collapse bottom-up with exactly 2 folds
  and reach a fixpoint, ``Word#`` and binder-unused spellings fold once,
  every post tree verifies and loads, pre/post executions agree), plus live
  native oracles for all four benchmarks (same-source ``.hs`` compiled by
  native GHC, stdout cross-checked against independent Python mirrors);
* negative (-): refusals and fail-closed behaviour — the rule stays silent on
  a boxed (``alg``) scrutinee, a two-arm guard, a primop scrutinee, and a
  single non-default arm; the new logic keys on alternative types, binder
  scope, and representation shape only (generality scan: no benchmark,
  symbol, or constant names in the rule's windows).
"""

from __future__ import annotations

import hashlib
import json
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"

PEEPHOLE = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/PeepholeLicmPass.java"
WAVE43 = ROOT / "jvm/compiler/test/ghcjvm/compiler/Wave43AliasFoldCheck.java"
WAVE43_CHECK = "ghcjvm.compiler.Wave43AliasFoldCheck"

TS_HS = ROOT / "benchmarks/suite/tier1/tail-sum/Main.hs"
CO_HS = ROOT / "benchmarks/suite/tier2/carry-overflow/Main.hs"
BB_HS = ROOT / "benchmarks/suite/tier2/bytestring-builder-binary/Main.hs"
BC_HS = ROOT / "benchmarks/suite/tier2/bytearray-compare-copy/Main.hs"
HARNESS_DIR = ROOT / "benchmarks/harness"
MANIFEST = ROOT / "benchmarks/suite/manifest.json"

# Same-source .hs inputs pinned by SHA-256 (INV-TEST-004): every differential
# below must compile exactly these bytes.
SOURCE_SHA256 = {
    TS_HS: "cd5a43cacc48a81bf914feae38977365d4b0e8269db675225cc0bf9fb566a8ed",
    CO_HS: "e0203999bd52ee2b59e4117641ad587f1ff83d0e0efca2feab70aa4dbc0a417e",
    BB_HS: "58c6b0b925b19b8c17120114f071e5f59e2b5514b89580e9ff27c689fea518b9",
    BC_HS: "0b415fa89d9c38ba3a1336e9ac184a7ebe3872f5f810aec681e6ca28264c2d45",
}

# Regression legs: the rule vocabulary absent pre-fix.
REGRESSION_PEEPHOLE_TOKENS = (
    "case-var-alias-fold",
    "tryFoldVarAliasCase",
)

# Positive legs: the Java check's firing, fixpoint, loader, and exec pins.
POSITIVE_WAVE43_LEGS = (
    "ok w43-int-tower-fired",
    "ok w43-int-idempotent",
    "ok w43-int-exec",
    "ok w43-word-fired",
    "ok w43-word-exec",
    "ok w43-unused-fired",
    "ok w43-unused-exec",
)
POSITIVE_WAVE43_LOADER_LEGS = (
    "loader-int-post",
    "loader-word-post",
    "loader-unused-post",
)

# Negative legs: the four refusal shapes plus the refused-tree exec pin.
NEGATIVE_WAVE43_LEGS = (
    "ok w43-neg-no-alias-alg-boxed",
    "ok w43-neg-no-alias-two-arm",
    "ok w43-neg-no-alias-primop-scrut",
    "ok w43-neg-no-alias-lit-arm",
    "ok w43-neg-primop-exec",
)

# Tokens the new rule windows must never carry (INV-TEST-004 generality:
# the rule keys on alternative types, binder scope, and representation
# shape — never on benchmark, symbol, or literal names). The windows are
# scoped to the added rule so pre-existing motivational comments elsewhere
# in the file (e.g. the W34Q neg-sign-shift note) cannot false-positive.
# The triad module itself names benchmarks; production code must not.
FORBIDDEN_PRODUCTION_TOKENS = (
    "bytestring-builder",
    "tail-sum",
    "carry-overflow",
    "bytearray-compare",
    "wheel-sieve",
    "wheelsieve",
    "bernoulli",
    "bignum",
    '"fib"',
    '"tak"',
    '"nqueens"',
    "payloadbyte",
)

M64 = 1 << 64
MASK64 = M64 - 1


def _s64(v: int) -> int:
    v &= MASK64
    return v - M64 if v >= (1 << 63) else v


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _java_runs() -> tuple[bool, str]:
    java = shutil.which("java")
    if java is None:
        return False, "no java on PATH"
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError) as exc:
        return False, "java probe failed: %s" % exc
    if probe.returncode != 0:
        return False, "java -version failed"
    for rel in ("jvm/rts", "jvm/compiler", "jvm/compiler-test"):
        if not (ROOT / ".build" / rel).is_dir():
            return False, "missing build classes: .build/%s" % rel
    return True, java


def _run_check(java: str) -> subprocess.CompletedProcess[str]:
    cp = ":".join(str(ROOT / ".build" / rel)
                  for rel in ("jvm/rts", "jvm/compiler", "jvm/compiler-test"))
    return subprocess.run(
        [java, "-Xmx2g", "-XX:ActiveProcessorCount=4", "-cp", cp, WAVE43_CHECK],
        capture_output=True, text=True, timeout=280,
        cwd=str(ROOT))


def _native_runs() -> tuple[bool, str]:
    ghc = shutil.which("ghc")
    if ghc is None:
        return False, "no ghc on PATH"
    try:
        probe = subprocess.run(
            [ghc, "--version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError) as exc:
        return False, "ghc probe failed: %s" % exc
    if probe.returncode != 0 or "Glorious Glasgow" not in probe.stdout:
        return False, "ghc --version failed"
    return True, ghc


def _build_native(ghc: str, hs: Path, tmp: Path) -> Path:
    """Compile one corpus .hs + harness with native GHC; refuse on failure."""
    out = tmp / hs.parent.name
    objdir = tmp / ("obj-" + hs.parent.name)
    objdir.mkdir(parents=True, exist_ok=True)
    proc = subprocess.run(
        [ghc, "-O1", "-i" + str(HARNESS_DIR), str(hs), "-o", str(out),
         "-outputdir", str(objdir)],
        capture_output=True, text=True, timeout=280, cwd=str(ROOT))
    assert proc.returncode == 0, "native ghc failed for %s:\n%s" % (hs, proc.stderr[-3000:])
    assert out.is_file(), "native binary missing for %s" % hs
    return out


def _seeds(base: int, warmup: int, iterations: int) -> list[int]:
    """Mirror BenchmarkHarness seedFor/seedRange over the measured window."""
    return [1 + ((base + 104729 * i) % 2147483646)
            for i in range(warmup, warmup + iterations)]


def _run_native(prog: Path, *args: str) -> list[tuple[int, int]]:
    """Run a benchmark binary; return [(seed, result)] result rows."""
    proc = subprocess.run(
        [str(prog), *args], capture_output=True, text=True,
        timeout=120, cwd=str(ROOT))
    assert proc.returncode == 0, \
        "native run failed for %s:\n%s" % (prog, proc.stderr[-2000:])
    rows = []
    for line in proc.stdout.splitlines():
        parts = line.split()
        if len(parts) == 2 and parts[0].lstrip("-").isdigit() \
                and parts[1].lstrip("-").isdigit():
            rows.append((int(parts[0]), int(parts[1])))
    assert rows, "no result rows from %s:\n%s" % (prog, proc.stdout[-2000:])
    return rows


# Independent Python mirrors of the four canonical benchmark kernels.


def _mirror_tail_sum(n: int, seed: int) -> int:
    return sum((i ^ seed) for i in range(1, n + 1)) & 0x7FFFFFFF


def _mirror_carry(pairs: int, seed: int) -> int:
    width = 1 << 64
    half = 1 << 63
    corpus = [
        0, 1, width - 1, width - 2, 2 ** 31, 2 ** 32, 2 ** 63,
        abs(seed) % (2 ** 31),
        (abs(seed) * 1103515245 + 12345) % (2 ** 62),
    ]
    nw = len(corpus)

    def wrap(v: int) -> int:
        v %= width
        return v - width if v >= half else v

    def carry(t: int) -> int:
        return 0 if -(half) <= t < half else 1

    total = 0
    for i in range(pairs):
        x = corpus[i % nw]
        y = corpus[(i * 7 + 1) % nw]
        s = x + y
        hi, lo = divmod(s, width)
        xi, yi = wrap(x), wrap(y)
        si_add, si_sub = xi + yi, xi - yi
        da = wrap(wrap(lo) + wrap(hi))
        db = wrap(wrap(si_add) + wrap(si_sub) + carry(si_add) + carry(si_sub))
        total += da + db
    return _s64(total)


def _mirror_bytestring(records: int, seed: int) -> int:
    total = 0
    for i in range(records):
        wid = seed + i * 1000003
        for k in range(8):
            total += (wid >> (8 * k)) & 0xFF
        tag = (seed + i) % 65521
        for k in range(4):
            total += (tag >> (8 * k)) & 0xFF
        for j in range(32):
            total += (seed + i * 37 + j * 101) % 251
    return _s64(total)


def _fill_sum(nbytes: int, seed: int) -> int:
    return sum((i + seed) % 251 for i in range(nbytes))


def _mirror_bytearray(sub: str, nbytes: int, rounds: int, seed: int) -> int:
    s_sum = 0
    c_sum = 0
    for r in range(rounds):
        chk = _fill_sum(nbytes, seed + r)
        if sub in ("eq", "copy"):
            s_sum += 0
            c_sum += chk
        else:
            # The benchmark overwrites one byte with (seed+r+1) mod 251 and
            # checksums the modified array; only that lane differs, so its
            # sign decides the comparison.
            idx = 0 if sub == "first-diff" else nbytes - 1
            old = (idx + seed + r) % 251
            new = (seed + r + 1) % 251
            assert old != new, "benchmark script must flip the lane"
            s_sum += -1 if old < new else 1
            c_sum += chk - old + new
    return _s64(s_sum + c_sum)


class EmitterSourceShape(unittest.TestCase):
    """Regression pins: the rule, the check, and the corpus fail pre-fix."""

    def test_subjects_present(self) -> None:
        for path in (PEEPHOLE, WAVE43, TS_HS, CO_HS, BB_HS, BC_HS):
            self.assertTrue(path.is_file(), "missing: " + str(path))

    def test_alias_fold_rule_present(self) -> None:
        text = PEEPHOLE.read_text(encoding="utf-8")
        for token in REGRESSION_PEEPHOLE_TOKENS:
            self.assertIn(token, text, "regression: alias-fold token missing: " + token)

    def test_wave43_check_carries_leg_vocabulary(self) -> None:
        text = WAVE43.read_text(encoding="utf-8")
        for leg in POSITIVE_WAVE43_LEGS:
            self.assertIn('"%s"' % leg[3:], text,
                          "regression: Wave43 leg missing: " + leg)
        # Negative legs compose the name ("w43-neg-no-alias-" + shape), so
        # pin the prefix plus every shape token.
        self.assertIn('"w43-neg-no-alias-"', text,
                      "regression: Wave43 negative prefix missing")
        for shape in ("alg-boxed", "two-arm", "primop-scrut", "lit-arm"):
            self.assertIn('"%s"' % shape, text,
                          "regression: Wave43 negative shape missing: " + shape)
        self.assertIn('"w43-neg-primop-exec"', text,
                      "regression: Wave43 refused-tree exec leg missing")

    def test_canonical_suite_still_registers_families(self) -> None:
        # INV-TEST-004: the four families stay canonical; the remediation
        # must not rename, move, or drop them.
        manifest = json.loads(MANIFEST.read_text(encoding="utf-8"))
        ids = [f.get("id") for f in manifest["families"]]
        for want in ("tail-sum", "carry-overflow",
                     "bytestring-builder-binary", "bytearray-compare-copy"):
            self.assertIn(want, ids, "canonical family missing: " + want)

    def test_companion_is_lint_clean(self) -> None:
        findings, _ = lint.lint_roots([WAVE43])
        self.assertEqual(findings, [], "lint findings on the harness: %r" % (findings,))


class WorkerSemantics(unittest.TestCase):
    """Positive (+) legs: the repaired loop stays exact on valid inputs."""

    def test_wave43_runs_green(self) -> None:
        ok, java_or_reason = _java_runs()
        if not ok:
            self.skipTest("positive leg unavailable: " + java_or_reason)
        proc = _run_check(java_or_reason)
        self.assertEqual(proc.returncode, 0,
                         "Wave43 failed:\n" + proc.stdout[-3000:]
                         + proc.stderr[-2000:])
        self.assertIn("Wave43AliasFoldCheck PASSED", proc.stdout)
        for leg in POSITIVE_WAVE43_LEGS:
            self.assertIn(leg, proc.stdout, "positive leg missing: " + leg)
        for leg in POSITIVE_WAVE43_LOADER_LEGS:
            self.assertIn(leg, proc.stdout, "positive loader leg missing: " + leg)


class FailClosed(unittest.TestCase):
    """Negative (-) legs: refusals and generality stay closed."""

    def test_wave43_refusals_stay_silent(self) -> None:
        ok, java_or_reason = _java_runs()
        if not ok:
            self.skipTest("negative leg unavailable: " + java_or_reason)
        proc = _run_check(java_or_reason)
        self.assertEqual(proc.returncode, 0,
                         "Wave43 failed:\n" + proc.stdout[-3000:]
                         + proc.stderr[-2000:])
        for leg in NEGATIVE_WAVE43_LEGS:
            self.assertIn(leg, proc.stdout, "negative leg missing: " + leg)

    def test_new_logic_carries_no_benchmark_names(self) -> None:
        """Generality: the rule windows never name benchmarks.

        The gates compare alternative types, binder scope, and representation
        shape only (INV-TEST-004: zero benchmark/symbol/constant
        special-casing). Windows are scoped to the added rule so unrelated
        pre-existing motivational comments cannot false-positive.
        """
        text = PEEPHOLE.read_text(encoding="utf-8")
        lines = text.splitlines()
        hits: list[int] = []
        for token in REGRESSION_PEEPHOLE_TOKENS:
            start = 0
            while True:
                idx = text.find(token, start)
                if idx < 0:
                    break
                hits.append(text.count("\n", 0, idx))
                start = idx + len(token)
        self.assertTrue(hits, "regression: no rule occurrence found to scope")
        for lineno in hits:
            lo = max(0, lineno - 45)
            hi = min(len(lines), lineno + 46)
            window = "\n".join(lines[lo:hi]).lower()
            for token in FORBIDDEN_PRODUCTION_TOKENS:
                self.assertNotIn(token, window,
                                 "adversarial: benchmark token %r near rule line %d"
                                 % (token, lineno + 1))


class NativeNoFibOracle(unittest.TestCase):
    """Same-source .hs vs native oracle (INV-TEST-004).

    Every leg compiles the exact pinned bytes in SOURCE_SHA256 through
    native GHC and checks byte-identical stdout against values recomputed
    independently in Python.
    """

    @classmethod
    def setUpClass(cls) -> None:
        ok, ghc_or_reason = _native_runs()
        if not ok:
            raise unittest.SkipTest("native leg unavailable: " + ghc_or_reason)
        for hs, digest in SOURCE_SHA256.items():
            actual = hashlib.sha256(hs.read_bytes()).hexdigest()
            if actual != digest:
                raise AssertionError(
                    "same-source input changed for %s: %s" % (hs, actual))
        cls._tmp = tempfile.TemporaryDirectory(prefix="p2-bcb-oracle-")
        tmp = Path(cls._tmp.name)
        cls._ghc = ghc_or_reason
        cls._ts = _build_native(ghc_or_reason, TS_HS, tmp)
        cls._co = _build_native(ghc_or_reason, CO_HS, tmp)
        cls._bb = _build_native(ghc_or_reason, BB_HS, tmp)
        cls._bc = _build_native(ghc_or_reason, BC_HS, tmp)

    @classmethod
    def tearDownClass(cls) -> None:
        tmp = getattr(cls, "_tmp", None)
        if tmp is not None:
            tmp.cleanup()

    def test_same_source_inputs_pinned(self) -> None:
        for hs, digest in SOURCE_SHA256.items():
            self.assertEqual(hashlib.sha256(hs.read_bytes()).hexdigest(), digest,
                             "same-source input changed: " + str(hs))

    def _check_two_seeds(self, prog: Path, args: list[str],
                         mirror, label: str) -> None:
        rows = _run_native(prog, *args)
        want_seeds = _seeds(0, 0, 2)
        self.assertEqual([s for s, _ in rows], want_seeds,
                         "%s: seed schedule drifted: %r" % (label, rows))
        for seed, result in rows:
            self.assertEqual(result, mirror(seed),
                             "%s mismatch at seed %d" % (label, seed))

    def test_tail_sum_int64(self) -> None:
        self._check_two_seeds(
            self._ts, ["--variant", "int64", "--n", "1000",
                       "--seed", "0", "--warmup", "0", "--iterations", "2"],
            lambda seed: _mirror_tail_sum(1000, seed), "tail-sum:int64")

    def test_carry_overflow(self) -> None:
        self._check_two_seeds(
            self._co, ["--pairs", "200",
                       "--seed", "0", "--warmup", "0", "--iterations", "2"],
            lambda seed: _mirror_carry(200, seed), "carry-overflow")

    def test_bytestring_builder_binary(self) -> None:
        self._check_two_seeds(
            self._bb, ["--records", "20",
                       "--seed", "0", "--warmup", "0", "--iterations", "2"],
            lambda seed: _mirror_bytestring(20, seed),
            "bytestring-builder-binary")

    def test_bytearray_compare_copy_variants(self) -> None:
        for sub in ("eq", "copy", "first-diff", "last-diff"):
            with self.subTest(variant=sub):
                self._check_two_seeds(
                    self._bc, ["--bytes", "1024", "--rounds", "2",
                               "--variant", sub,
                               "--seed", "0", "--warmup", "0", "--iterations", "2"],
                    lambda seed, sub=sub: _mirror_bytearray(sub, 1024, 2, seed),
                    "bytearray-compare-copy:" + sub)


if __name__ == "__main__":
    unittest.main()
