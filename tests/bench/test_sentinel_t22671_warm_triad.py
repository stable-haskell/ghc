# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the sentinel-t22671 warm-jit unresolved-sample fix.

Defect: ``bignum-arith-show:sentinel-t22671`` returned ``ratio=None`` with
classification ``unresolved`` on every warm-jit fork (``--tier 1,2,3 --mode
warm`` on darwin-3/4), with per-fork records shaped ``outcome={'kind':
'exit'}`` and no usable stdout or exit code, while cold-e2e and the native
arm succeeded.

Root cause (reproduced locally through the exact campaign build and warm
argv): the sentinel kernel rebuilt the immutable 2^(2^20) rendering -- one
~20 s, 315653-digit decimal conversion -- on every timed iteration instead
of once per process in ``prepare``. A warm-jit fork runs warmup plus
measured iterations in a single process, so any backend that evaluates the
call per iteration needs ~20x the single-eval cost per fork and exceeds the
300 s supervised fork timeout: the supervisor kills the process before it
writes its metrics file, yielding ``truncated 0/15``/missing metrics, no
eligible fork values, and ``unresolved`` on every fork. Backends that
memoize the call instead report sub-tick (~0 ns) per-iteration timings.
Measured locally on the pre-fix native binary (``--warmup=5
--iterations=15``): one ~20 s eval absorbed by warmup, all 15 measured
iterations ``wall_ns`` 0 (one 1000 ns timer tick) -- the degenerate side of
the same defect.

Fix (``benchmarks/suite/tier2/bignum-arith-show/Main.hs``): ``prepare``
renders 2^sentinelBits once per process behind the fail-closed 315653-digit
length gate and closes over the shared rendering; each timed iteration runs
``sentinelFold``, a seed-steered single-pass digit walk (partition offset
``seed mod 315653``) that forces every decimal character and re-checks the
count, reporting the unchanged length 315653. Seed-steering keeps genuine
per-iteration demand so the traversal cannot be floated out of the per-seed
kernel; digit addition commutes, so the reported value is identical on
every backend for every seed. Verified on the fixed native binary with the
campaign-exact warm argv: exit 0, 15/15 samples with ``wall_ns`` >= 2 ms,
results all 315653, stdout/checksum byte-identical to the pre-fix binary
(``checksum 45042380``).

INV-QUAL-007 triad mapping (all legs in this module):

* regression: source-shape pins that fail on the pre-fix tree (no
  ``sentinelKernel`` CAF, pow/show occur exactly once in ``prepare``, the
  kernel folds the shared rendering per seed, the exact error text appears
  in both gates, digit truth has a single source) plus the live warm leg
  below, whose 100 us per-iteration floor fails on the pre-fix 0/1000 ns
  signature.
* positive (+): valid behavior that must stay green -- independent
  digit-count laws for 2^1048576 (string length and integer bounds),
  Haskell-constant/manifest/bench.json consistency, the fixed shape fitting
  the fork budget while the old shape is refused, checksum fold laws, and
  the live native end-to-end warm fork (campaign-exact build and argv)
  resolving with real timings and oracle-identical output.
* negative (-): refusals and fail-closed behavior -- the off-by-one
  exponent changes the digit count (the gate discriminates), hostile
  budget inputs answer ``False`` (never a fabricated ``True``), bad counts
  raise, and truncated/missing metrics files are rejected by the same
  ``check_metrics_file`` gate that marked the 12 remote forks ineligible.
"""

from __future__ import annotations

import json
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SUITE = ROOT / "benchmarks" / "suite"
HARNESS = ROOT / "benchmarks" / "harness"
MAIN_HS = SUITE / "tier2" / "bignum-arith-show" / "Main.hs"
BENCH_JSON = SUITE / "tier2" / "bignum-arith-show" / "bench.json"
if str(HARNESS) not in sys.path:
    sys.path.insert(0, str(HARNESS))

import warm_driver  # noqa: E402
from collectors import DEFAULT_FORK_TIMEOUT_S  # noqa: E402
from protocol import check_metrics_file  # noqa: E402

SENTINEL_VARIANT = "sentinel-t22671"
EXPECTED_BITS = 1048576
EXPECTED_SEED = 0
EXPECTED_DIGITS = 315653
GATE_MESSAGE = "bignum-arith-show: sentinel decimal length mismatch"

# Campaign warm-jit defaults (scripts/run_native_vs_jvm_bench.py).
WARMUP = 5
ITERATIONS = 15

# Observed single decimal-render cost of 2^(2^20) on the pre-fix binary
# (~19.8 s wall on a loaded host); the fixed kernel budgets a generous
# 0.5 s per iteration (observed single-pass fold: single-digit ms native).
PRE_FIX_PER_ITER_S = 20.0
POST_FIX_PER_ITER_S = 0.5

# Every measured pre-fix warm sample read 0 ns (one read 1000 ns: the
# monotonic timer granularity). The fixed single-pass walk over 315653
# cons cells cannot complete below 100 us on any backend; the floor has
# 100x margin on both sides.
MIN_MEASURED_WALL_NS = 100_000


def _src() -> str:
    return MAIN_HS.read_text(encoding="utf-8")


def _hs_int(name: str) -> int:
    match = re.search(rf"^{name} :: Int\n{name} = (\d+)\s*$", _src(), re.M)
    assert match is not None, f"Haskell constant {name} not found"
    return int(match.group(1))


def _pinned_ghc() -> str | None:
    ghc = shutil.which("ghc")
    if ghc is None:
        return None
    try:
        proc = subprocess.run(
            [ghc, "--version"], capture_output=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return None
    if proc.returncode != 0 or b"9.14" not in (proc.stdout or b""):
        return None
    return ghc


def _decimal_len(value: int) -> int:
    setter = getattr(sys, "set_int_max_str_digits", None)
    getter = getattr(sys, "get_int_max_str_digits", None)
    if setter is None or getter is None:
        return len(str(value))
    prev = getter()
    setter(0)
    try:
        return len(str(value))
    finally:
        setter(prev)


def _mix(checksum: int, result: int) -> int:
    return (1664525 * checksum + result + 1013904223) % 2**64


def _mask(checksum: int) -> int:
    return checksum & 0x7FFFFFFF


class RegressionSourcePins(unittest.TestCase):
    """The fix shape, pinned so a reintroduction fails fast."""

    def test_no_per_call_rendering_caf(self) -> None:
        src = _src()
        self.assertNotIn("sentinelKernel", src)
        self.assertEqual(src.count("(2 :: Integer) ^ (2 ^"), 0)
        self.assertEqual(src.count("(2 :: Integer) ^ sentinelBits"), 1)

    def test_rendering_hoisted_into_prepare(self) -> None:
        src = _src()
        render_at = src.index("rendering = show ((2 :: Integer)")
        gate_at = src.index("if renderedLen /= sentinelDigits")
        kernel_at = src.index("pure $ \\seed ->")
        self.assertLess(render_at, gate_at)
        self.assertLess(gate_at, kernel_at)

    def test_kernel_folds_shared_rendering_per_seed(self) -> None:
        src = _src()
        self.assertIn("sentinelFold rendering seed", src)
        self.assertIn("sentinelFold rendered seed = go rendered 0 0 0", src)
        self.assertIn("k = seed `mod` sentinelDigits", src)

    def test_single_source_of_digit_truth(self) -> None:
        src = _src()
        self.assertEqual(len(re.findall(r"^sentinelDigits = 315653\s*$",
                                        src, re.M)), 1)
        self.assertIn("sentinelDigits :: Int", src)
        self.assertEqual(src.count("sentinelDigits"), 5)
        self.assertEqual(src.count(GATE_MESSAGE), 2)

    def test_no_silent_sentinel_default(self) -> None:
        src = _src()
        branch = re.search(r'"sentinel-t22671" -> (.*)', src)
        self.assertIsNotNone(branch)
        self.assertIn("sentinelFold", branch.group(1))


class PositiveBudgetAndOracleLaws(unittest.TestCase):
    """Valid behavior that must stay green."""

    def test_decimal_digit_count_law(self) -> None:
        self.assertEqual(_decimal_len(2**EXPECTED_BITS), EXPECTED_DIGITS)

    def test_digit_count_bounds_law(self) -> None:
        value = 2**EXPECTED_BITS
        self.assertLessEqual(10 ** (EXPECTED_DIGITS - 1), value)
        self.assertLess(value, 10**EXPECTED_DIGITS)

    def test_hs_constants_match_math(self) -> None:
        self.assertEqual(_hs_int("sentinelBits"), EXPECTED_BITS)
        self.assertEqual(_hs_int("sentinelSeed"), EXPECTED_SEED)
        self.assertEqual(_hs_int("sentinelDigits"), EXPECTED_DIGITS)

    def test_manifest_and_bench_json_agree(self) -> None:
        manifest = json.loads(
            (SUITE / "manifest.json").read_text(encoding="utf-8"))
        family = next(
            f for f in manifest["families"] if f["id"] == "bignum-arith-show")
        self.assertIn(SENTINEL_VARIANT, family["variants"])
        params = family["variant_parameters"][SENTINEL_VARIANT]
        self.assertEqual(params["bits"], EXPECTED_BITS)
        self.assertEqual(params["seed"], EXPECTED_SEED)
        bench = json.loads(BENCH_JSON.read_text(encoding="utf-8"))
        self.assertIn(SENTINEL_VARIANT, bench["variants"])
        self.assertIn("prepare", bench["notes"])

    def test_fixed_shape_fits_fork_budget(self) -> None:
        fits, reason = warm_driver.fork_fits_budget(
            POST_FIX_PER_ITER_S, WARMUP, ITERATIONS,
            DEFAULT_FORK_TIMEOUT_S)
        self.assertTrue(fits, msg=reason)

    def test_old_shape_refused_fork_budget(self) -> None:
        fits, reason = warm_driver.fork_fits_budget(
            PRE_FIX_PER_ITER_S, WARMUP, ITERATIONS,
            DEFAULT_FORK_TIMEOUT_S)
        self.assertFalse(fits, msg=reason)

    def test_checksum_fold_laws(self) -> None:
        results = [EXPECTED_DIGITS] * ITERATIONS
        first = 0
        for result in results:
            first = _mix(first, result)
        second = 0
        for result in results:
            second = _mix(second, result)
        self.assertEqual(_mask(first), _mask(second))
        self.assertLess(_mask(first), 2**31)
        altered = _mix(_mix(0, EXPECTED_DIGITS), EXPECTED_DIGITS + 1)
        self.assertNotEqual(_mask(first), _mask(altered))


class NegativeRefusalLaws(unittest.TestCase):
    """Corrupt, out-of-contract, and truncated inputs fail closed."""

    def test_off_by_one_exponent_fails_gate(self) -> None:
        # 1048576 * log10(2) ~= 315652.55, so dividing by 16 (four bits)
        # drops at least one decimal digit: the gate discriminates.
        self.assertNotEqual(_decimal_len(2 ** (EXPECTED_BITS - 4)),
                            EXPECTED_DIGITS)

    def test_gate_message_stable_and_fail_closed(self) -> None:
        self.assertEqual(_src().count(GATE_MESSAGE), 2)
        self.assertIn("| i /= sentinelDigits =", _src())

    def test_budget_refuses_hostile_input(self) -> None:
        bad_costs: list[object] = (
            float("nan"), float("inf"), -1.0, -0.5, True, "fast", None)
        for bad in bad_costs:
            fits, _ = warm_driver.fork_fits_budget(
                bad, WARMUP, ITERATIONS, DEFAULT_FORK_TIMEOUT_S)  # type: ignore[arg-type]
            self.assertFalse(fits, msg=f"cost={bad!r}")
        for bad_timeout in (0.0, -300.0, float("nan"), float("inf")):
            fits, _ = warm_driver.fork_fits_budget(
                POST_FIX_PER_ITER_S, WARMUP, ITERATIONS, bad_timeout)
            self.assertFalse(fits, msg=f"timeout={bad_timeout!r}")
        for bad_counts in ((-1, ITERATIONS), (WARMUP, 0), (WARMUP, -3)):
            fits, _ = warm_driver.fork_fits_budget(
                POST_FIX_PER_ITER_S, *bad_counts, DEFAULT_FORK_TIMEOUT_S)
            self.assertFalse(fits, msg=f"counts={bad_counts!r}")
        fits, _ = warm_driver.fork_fits_budget(
            POST_FIX_PER_ITER_S, WARMUP, ITERATIONS,
            DEFAULT_FORK_TIMEOUT_S, margin=0.5)
        self.assertFalse(fits)

    def test_total_evals_rejects_bad_counts(self) -> None:
        self.assertEqual(
            warm_driver.total_kernel_evals(WARMUP, ITERATIONS),
            WARMUP + ITERATIONS)
        for bad in ((-1, 5), (5, 0), (5, -1), (True, 5), (5.0, 5), ("5", 5)):
            with self.assertRaises(ValueError, msg=f"counts={bad!r}"):
                warm_driver.total_kernel_evals(*bad)  # type: ignore[arg-type]

    def test_truncated_metrics_rejected(self) -> None:
        with tempfile.TemporaryDirectory(
                prefix="ghc-jvm-sentinel-metrics-") as tmp:
            missing = Path(tmp) / "missing.json"
            check = check_metrics_file(missing, ITERATIONS)
            self.assertFalse(check.ok)
            truncated = Path(tmp) / "truncated.json"
            lines = ["benchmark bignum-arith-show", "warmup 5",
                     "iterations 15", "seed_base 1"]
            lines += [f"sample {i} seed={i} result=1 wall_ns=2"
                      for i in range(3)]
            truncated.write_text("\n".join(lines) + "\n", encoding="utf-8")
            check = check_metrics_file(truncated, ITERATIONS)
            self.assertFalse(check.ok)
            self.assertIn("truncated", check.reason)


class LiveNativeWarmLeg(unittest.TestCase):
    """End-to-end: the fixed binary resolves a campaign-exact warm fork."""

    GHC = _pinned_ghc()

    def test_warm_fork_resolves_with_real_timings(self) -> None:
        if self.GHC is None:
            self.skipTest("live leg needs pinned ghc 9.14 on PATH")
        with tempfile.TemporaryDirectory(
                prefix="ghc-jvm-sentinel-warm-") as tmp:
            work = Path(tmp)
            objdir = work / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            exe = work / "sentinel-native"
            build = subprocess.run(
                [self.GHC, "-O1", "-rtsopts", "-Wall", "-Werror",
                 "-i" + str(HARNESS), "-outputdir", str(objdir),
                 "-o", str(exe), str(MAIN_HS)],
                capture_output=True, timeout=280)
            self.assertEqual(
                build.returncode, 0,
                msg="pinned ghc -O1 -Wall -Werror failed: "
                + (build.stderr or b"").decode("utf-8",
                                               "replace")[-2000:])
            metrics = work / "metrics.json"
            run = subprocess.run(
                [str(exe), "--seed=1",
                 f"--variant={SENTINEL_VARIANT}",
                 f"--warmup={WARMUP}", f"--iterations={ITERATIONS}",
                 f"--metrics-out={metrics}", "--bits=1048576",
                 "--rounds=32"],
                capture_output=True, timeout=280)
            self.assertEqual(
                run.returncode, 0,
                msg="sentinel warm fork failed: "
                + (run.stderr or b"").decode("utf-8",
                                             "replace")[-2000:])
            stdout_lines = (run.stdout or b"").decode(
                "utf-8", "replace").splitlines()
            result_lines = [ln for ln in stdout_lines
                            if re.fullmatch(r"\d+ \d+", ln)]
            self.assertEqual(len(result_lines), ITERATIONS)
            seeds = [int(ln.split()[0]) for ln in result_lines]
            self.assertEqual(len(set(seeds)), ITERATIONS)
            for ln in result_lines:
                self.assertEqual(int(ln.split()[1]), EXPECTED_DIGITS)
            checksum_lines = [ln for ln in stdout_lines
                              if ln.startswith("checksum ")]
            self.assertEqual(len(checksum_lines), 1)
            folded = 0
            for ln in result_lines:
                folded = _mix(folded, int(ln.split()[1]))
            self.assertEqual(int(checksum_lines[0].split()[1]),
                             _mask(folded))
            check = check_metrics_file(metrics, ITERATIONS)
            self.assertTrue(check.ok, msg=check.reason)
            walls: list[int] = []
            seen_results: list[int] = []
            for line in metrics.read_text(encoding="utf-8").splitlines():
                if not line.startswith("sample "):
                    continue
                parts = dict(kv.split("=", 1) for kv in line.split()[1:]
                             if "=" in kv)
                walls.append(int(parts["wall_ns"]))
                seen_results.append(int(parts["result"]))
            self.assertEqual(len(walls), ITERATIONS)
            # Fails on the pre-fix tree, whose measured samples all read
            # 0 ns (one 1000 ns timer tick): every fixed iteration really
            # walks all 315653 characters.
            for wall_ns in walls:
                self.assertGreaterEqual(wall_ns, MIN_MEASURED_WALL_NS)
            self.assertTrue(all(r == EXPECTED_DIGITS for r in seen_results))


if __name__ == "__main__":
    unittest.main()
