# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: cold-e2e page-cache/geomean fix + Tier 2 rescale.

Defect 1 (cold ratio): unprimed fork-0 page-cache spikes inflated the
cold arithmetic mean (W43 fib: 83.38 ms AM vs 48.09 ms GM) while the
reported ratio stayed a geometric-mean paired ratio (12.51x), a ~1.7x
AM/GM mismatch (W40: ~1.75x). The runner now primes the page cache
before timed forks; the dashboard reports GM millis beside GM ratios.

Regression: W43 fib numbers map to GM millis reproducing cold_ratio;
``run_cold_cell`` primes before fork 0; live Tier 2 timings escape the
microsecond floor that motivated this slice.
Positive (+): legacy AM fallback, warm path unchanged, manifest/bounds
consistency, live 2-seed canary with distinct byte-identical stdout.
Negative (-): corrupt geomeans skipped (never fabricated), priming
failures never fail the cell, malformed benchmark params refused.
"""
from __future__ import annotations

import hashlib
import json
import resource
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
HARNESS = ROOT / "benchmarks" / "harness"
SUITE = ROOT / "benchmarks" / "suite"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))
if str(HARNESS) not in sys.path:
    sys.path.insert(0, str(HARNESS))

import perf_dashboard as dash
import run_native_vs_jvm_bench as bench_runner
import run_canonical_multibackend as cmb

# Exact W43 fib:default cold-e2e cell (docs-external /tmp/perf-w43
# evidence): fork #0 = 578 ms uncached page-in, forks 1..11 ~= 37 ms.
W43_FIB_NATIVE_FORKS = [
    578021000.0, 35530000.0, 42653000.0, 37730000.0, 37709000.0,
    42745000.0, 37705000.0, 37655000.0, 37713000.0, 37731000.0,
    37701000.0, 37717000.0,
]
W43_FIB_NATIVE_MEAN_NS = 83384166.66666667
W43_FIB_JVM_MEAN_NS = 601777250.0
W43_FIB_NATIVE_GM_NS = 48091377.054584906
W43_FIB_JVM_GM_NS = 601436622.961747
W43_FIB_RATIO = 12.506121882912613


def _w43_fib_cold_cell(**overrides):
    cell = {
        "benchmark": "fib",
        "variant": "default",
        "mode": "cold-e2e",
        "runtime": "temurin",
        "opt_level": "O1",
        "cell_key": "fib:default:temurin:cold-e2e:O1",
        "blocks": 12,
        "censored_blocks": 0,
        "native_blocks": 12,
        "jvm_blocks": 12,
        "native_mean_ns": W43_FIB_NATIVE_MEAN_NS,
        "jvm_mean_ns": W43_FIB_JVM_MEAN_NS,
        "native_fork_ns": list(W43_FIB_NATIVE_FORKS),
        "native_geomean_ns": W43_FIB_NATIVE_GM_NS,
        "jvm_geomean_ns": W43_FIB_JVM_GM_NS,
        "ratio": W43_FIB_RATIO,
        "ci_lo": 7.910893659898385,
        "ci_hi": 16.022053305307506,
        "classification": "regression",
    }
    cell.update(overrides)
    return cell


class ColdPrimeSeedTests(unittest.TestCase):
    """Regression: the priming seed never collides with timed seeds."""

    def test_prime_seed_outside_timed_schedule(self) -> None:
        for seed_base in (0, 1, 42, 123456789):
            timed = {
                1 + ((seed_base + 104729 * fork) % 2147483646)
                for fork in range(64)
            }
            prime = bench_runner.cold_prime_seed(seed_base)
            self.assertNotIn(
                prime, timed,
                msg=f"priming seed collides for seed_base={seed_base}",
            )
            self.assertGreaterEqual(prime, 1)

    def test_prime_failure_never_fails_cell(self) -> None:
        # Negative (-): even a crashing priming run is swallowed; the
        # timed forks that surface real errors are unaffected.
        with mock.patch.object(
            bench_runner, "run_cold_fork",
            side_effect=RuntimeError("boom"),
        ):
            self.assertIsNone(
                bench_runner.prime_cold_page_cache(
                    {"id": "fib", "variant": "default"},
                    base_argv=["/nonexistent"],
                    seed_base=0,
                    extra_args=[],
                    timeout_s=60.0,
                )
            )

    def test_run_cold_cell_primes_before_fork_zero(self) -> None:
        # Regression: run_cold_cell performs exactly one untimed
        # priming run (fork=-1) before the timed forks, using the
        # same binary argv on the native leg.
        calls = []

        def fake_fork(cell, **kwargs):
            calls.append(kwargs)
            return {"wall_ns": 1000, "seed": kwargs.get("seed")}

        with tempfile.TemporaryDirectory(
                prefix="cold-prime-order-") as tmp:
            with mock.patch.object(
                bench_runner, "run_cold_fork", side_effect=fake_fork,
            ):
                samples = bench_runner.run_cold_cell(
                    {"id": "fib", "variant": "default"},
                    runtime="native",
                    program=Path(tmp) / "fib-native",
                    java="java",
                    forks=3,
                    seed_base=0,
                    extra_args=[],
                    timeout_s=60.0,
                    out_dir=Path(tmp),
                )
        self.assertEqual(len(samples), 3)
        self.assertEqual(len(calls), 4)
        self.assertEqual(calls[0]["fork"], -1)
        self.assertEqual(
            calls[0]["seed"], bench_runner.cold_prime_seed(0))
        self.assertEqual(calls[0]["base_argv"],
                         [str(Path(tmp) / "fib-native")])
        self.assertEqual([c["fork"] for c in calls[1:]], [0, 1, 2])


class ColdDashboardConsistencyTests(unittest.TestCase):
    """Regression (+/-): cold ms shown beside cold_ratio are GM millis."""

    def test_w43_fib_cold_ms_match_cold_ratio(self) -> None:
        # Regression: the exact W43 numbers must render GM millis
        # (48.09 ms, not the 83.38 ms AM), reproducing cold_ratio.
        got = dash.bench_cells_to_map([_w43_fib_cold_cell()])
        entry = got["fib:default"]
        self.assertAlmostEqual(
            entry["native_cold_ms"],
            W43_FIB_NATIVE_GM_NS / 1e6, places=6)
        self.assertAlmostEqual(
            entry["jvm_cold_ms"], W43_FIB_JVM_GM_NS / 1e6, places=6)
        self.assertAlmostEqual(
            entry["jvm_cold_ms"] / entry["native_cold_ms"],
            entry["cold_ratio"], places=9)
        self.assertAlmostEqual(
            entry["cold_ratio"], W43_FIB_RATIO, places=9)

    def test_legacy_cold_without_geomean_falls_back(self) -> None:
        # Positive (+): pre-per-fork payloads still ingest via AM
        # means instead of dropping the cell.
        legacy = _w43_fib_cold_cell()
        del legacy["native_geomean_ns"]
        del legacy["jvm_geomean_ns"]
        del legacy["native_fork_ns"]
        got = dash.bench_cells_to_map([legacy])
        entry = got["fib:default"]
        self.assertAlmostEqual(
            entry["native_cold_ms"],
            W43_FIB_NATIVE_MEAN_NS / 1e6, places=6)
        self.assertIn("cold_ratio", entry)

    def test_warm_path_unchanged_am(self) -> None:
        # Positive (+): warm cells keep AM millis (no page spike, no
        # longitudinal history churn).
        warm = _w43_fib_cold_cell(mode="warm-jit",
                                  cell_key="fib:default:temurin:warm-jit:O1")
        got = dash.bench_cells_to_map([warm])
        entry = got["fib:default"]
        self.assertAlmostEqual(
            entry["native_ms"], W43_FIB_NATIVE_MEAN_NS / 1e6, places=6)

    def test_corrupt_cold_geomean_never_fabricated(self) -> None:
        # Negative (-): zero/negative/non-finite geomeans with no
        # usable AM fallback exclude the cell instead of inventing
        # millis; the mapper never raises.
        bad_cells = [
            _w43_fib_cold_cell(native_geomean_ns=0.0,
                               native_mean_ns=0.0),
            _w43_fib_cold_cell(jvm_geomean_ns=-5.0,
                               jvm_mean_ns=-5.0),
            _w43_fib_cold_cell(native_geomean_ns=float("nan"),
                               native_mean_ns=float("nan")),
            _w43_fib_cold_cell(ratio=float("nan")),
            _w43_fib_cold_cell(classification="unresolved"),
        ]
        for bad in bad_cells:
            got = dash.bench_cells_to_map([bad])
            self.assertNotIn("cold_ratio", got.get("fib:default", {}),
                             msg=f"corrupt cell accepted: {bad!r}"[:200])

    def test_backend_cold_uses_geomean(self) -> None:
        # Positive (+): the multibackend path applies the same Note.
        got = dash.backend_cells_to_map([_w43_fib_cold_cell()],
                                        "temurin")
        entry = got["fib:default"]
        self.assertAlmostEqual(
            entry["native_cold_ms"],
            W43_FIB_NATIVE_GM_NS / 1e6, places=6)
        self.assertAlmostEqual(
            entry["target_cold_ms"] / entry["native_cold_ms"],
            entry["cold_ratio"], places=9)


def _is_prime(n: int) -> bool:
    if n < 2:
        return False
    if n % 2 == 0:
        return n == 2
    f = 3
    while f * f <= n:
        if n % f == 0:
            return False
        f += 2
    return True


class Tier2RescaleConfigTests(unittest.TestCase):
    """Positive (+): manifest/bench.json defaults sit in-band + bounds."""

    def _manifest_params(self, family: str) -> dict:
        manifest = json.loads(
            (SUITE / "manifest.json").read_text(encoding="utf-8"))
        for entry in manifest["families"]:
            if entry["id"] == family:
                return dict(entry.get("parameters", {}))
        self.fail(f"family {family} missing from manifest")

    def test_manifest_defaults_rescaled(self) -> None:
        sieve = self._manifest_params("wheel-sieve1")
        self.assertEqual(sieve["limit"], 50021)
        self.assertEqual(sieve["reps"], 200)
        bern = self._manifest_params("bernoulli")
        self.assertEqual(bern["m"], 96)

    def test_bench_json_bounds_contain_defaults(self) -> None:
        for family in ("wheel-sieve1", "bernoulli"):
            spec = json.loads(
                (SUITE / "tier2" / family / "bench.json").read_text(
                    encoding="utf-8"))
            bounds = spec.get("parameter_bounds", {})
            for key, value in spec["parameters"].items():
                self.assertIn(key, bounds,
                              msg=f"{family}: {key} unbounded")
                lo, hi = bounds[key]
                self.assertLessEqual(
                    lo, value, msg=f"{family}: {key} below bound")
                self.assertLessEqual(
                    value, hi, msg=f"{family}: {key} above bound")

    def test_sieve_limit_prime_for_distinct_canary(self) -> None:
        # The range-sum canary needs counts at limit/limit+1 to differ,
        # i.e. a prime limit (canary seeds have opposite parity).
        sieve = self._manifest_params("wheel-sieve1")
        self.assertTrue(_is_prime(int(sieve["limit"])),
                        msg="sieve limit must be prime")
        bern = self._manifest_params("bernoulli")
        self.assertEqual(int(bern["m"]) % 2, 0,
                         msg="bernoulli m0 must be even")

    def test_canonical_hashes_cover_rescaled_sources(self) -> None:
        # Positive (+): canonical_source_hashes() still resolves the
        # rescaled sources (INV-TEST-004 provenance stays green).
        hashes = dash.canonical_source_hashes()
        for key, rel in (("wheel-sieve1:default",
                          "tier2/wheel-sieve1/Main.hs"),
                         ("bernoulli:default",
                          "tier2/bernoulli/Main.hs")):
            self.assertIn(key, hashes)
            expected = hashlib.sha256(
                (SUITE / rel).read_bytes()).hexdigest()
            self.assertEqual(hashes[key], expected)


def _pinned_ghc() -> str | None:
    ghc = shutil.which("ghc")
    if ghc is None:
        return None
    try:
        proc = subprocess.run(
            [ghc, "--version"], capture_output=True, timeout=60)
    except (OSError, subprocess.TimeoutExpired):
        return None
    if proc.returncode != 0 or b"9.14" not in (proc.stdout or b""):
        return None
    return ghc


class Tier2LiveRescaleTests(unittest.TestCase):
    """Regression + Positive (+): rescaled defaults run ~ms with a
    passing 2-seed canary (would fail on the old microsecond defaults:
    the >= 1 ms floor escapes the 2.5 us/69 us timer noise, the cap
    rejects GC-cliff blowups).

    Timing bands use child user-CPU per measured iteration
    (load-independent); wall clocks on shared hosts are not asserted.
    Measured dev-host evidence: sieve (50021 x 200) ~= 17 ms/iter,
    bernoulli m=96 ~= 12 ms/iter user.
    """

    GHC = _pinned_ghc()
    MANIFEST = json.loads(
        (SUITE / "manifest.json").read_text(encoding="utf-8"))

    @classmethod
    def _params(cls, family: str) -> dict:
        for entry in cls.MANIFEST["families"]:
            if entry["id"] == family:
                return dict(entry.get("parameters", {}))
        raise AssertionError(f"family {family} missing")

    def _build(self, work: Path, family: str) -> Path:
        assert self.GHC is not None
        src = SUITE / "tier2" / family / "Main.hs"
        objdir = work / "obj"
        objdir.mkdir(parents=True, exist_ok=True)
        exe = work / f"{family}-native"
        proc = subprocess.run(
            [self.GHC, "-O2", str(src), "-i" + str(HARNESS),
             "-odir", str(objdir), "-hidir", str(objdir),
             "-o", str(exe)],
            capture_output=True, timeout=300)
        self.assertEqual(
            proc.returncode, 0,
            msg=f"pinned ghc -O2 failed on {family}: "
            + (proc.stderr or b"").decode("utf-8", "replace")[:2000])
        return exe

    def _run_two_seeds(self, exe: Path, family: str,
                       params: dict) -> tuple[dict, float]:
        seed2 = cmb.canary_seed(1)
        self.assertNotEqual(1, seed2)
        outs: dict[int, bytes] = {}
        argv_base = ([f"--warmup=2", "--iterations=15"]
                     + [f"--{k}={v}" for k, v in sorted(params.items())])
        before = resource.getrusage(resource.RUSAGE_CHILDREN)
        for seed in (1, seed2):
            proc = subprocess.run(
                [str(exe), f"--seed={seed}"] + argv_base,
                capture_output=True, timeout=300)
            self.assertEqual(proc.returncode, 0,
                             msg=f"oracle failed {family} seed={seed}")
            outs[seed] = proc.stdout or b""
        after = resource.getrusage(resource.RUSAGE_CHILDREN)
        user_s = ((after.ru_utime - before.ru_utime)
                  + (after.ru_stime - before.ru_stime))
        # 2 seeds x (2 warmup + 15 measured) iterations.
        per_iter_ms = user_s / 34 * 1000.0
        self.assertNotEqual(
            outs[1], outs[seed2],
            msg=f"{family} stdout constant across seeds")
        passed, reason = cmb.verify_seeded_canary(
            dict(outs), dict(outs))
        self.assertTrue(passed, msg=reason)
        return outs, per_iter_ms

    def test_wheel_sieve1_rescaled_live(self) -> None:
        if self.GHC is None:
            self.skipTest("live rescale needs pinned ghc 9.14 on PATH")
        assert self.GHC is not None
        with tempfile.TemporaryDirectory(
                prefix="tier2-sieve-rescale-") as tmp:
            exe = self._build(Path(tmp), "wheel-sieve1")
            _, per_iter_ms = self._run_two_seeds(
                exe, "wheel-sieve1", self._params("wheel-sieve1"))
            self.assertGreaterEqual(
                per_iter_ms, 1.0,
                msg=f"sieve still at timer floor: {per_iter_ms} ms/iter")
            self.assertLessEqual(
                per_iter_ms, 200.0,
                msg=f"sieve over budget: {per_iter_ms} ms/iter")

    def test_bernoulli_rescaled_live(self) -> None:
        if self.GHC is None:
            self.skipTest("live rescale needs pinned ghc 9.14 on PATH")
        assert self.GHC is not None
        with tempfile.TemporaryDirectory(
                prefix="tier2-bern-rescale-") as tmp:
            exe = self._build(Path(tmp), "bernoulli")
            _, per_iter_ms = self._run_two_seeds(
                exe, "bernoulli", self._params("bernoulli"))
            self.assertGreaterEqual(
                per_iter_ms, 1.0,
                msg=f"bernoulli still at timer floor: {per_iter_ms} ms/iter")
            self.assertLessEqual(
                per_iter_ms, 200.0,
                msg=f"bernoulli over budget: {per_iter_ms} ms/iter")


class Tier2RefusalTests(unittest.TestCase):
    """Negative (-): malformed/rescaled-degenerate params fail closed."""

    GHC = _pinned_ghc()

    def _build(self, work: Path, family: str) -> Path:
        assert self.GHC is not None
        src = SUITE / "tier2" / family / "Main.hs"
        objdir = work / "obj"
        objdir.mkdir(parents=True, exist_ok=True)
        exe = work / f"{family}-native"
        proc = subprocess.run(
            [self.GHC, "-O2", str(src), "-i" + str(HARNESS),
             "-odir", str(objdir), "-hidir", str(objdir),
             "-o", str(exe)],
            capture_output=True, timeout=300)
        self.assertEqual(proc.returncode, 0)
        return exe

    def _refuses(self, exe: Path, *args: str) -> None:
        proc = subprocess.run(
            [str(exe), *args], capture_output=True, timeout=120)
        self.assertNotEqual(
            proc.returncode, 0,
            msg=f"malformed params accepted: {args}")

    def test_malformed_params_refused(self) -> None:
        if self.GHC is None:
            self.skipTest("refusal legs need pinned ghc 9.14 on PATH")
        assert self.GHC is not None
        with tempfile.TemporaryDirectory(
                prefix="tier2-refusal-") as tmp:
            work = Path(tmp)
            sieve = self._build(work / "sieve", "wheel-sieve1")
            bern = self._build(work / "bern", "bernoulli")
            self._refuses(sieve, "--seed=1", "--warmup=0",
                          "--iterations=1", "--limit=abc", "--reps=200")
            self._refuses(sieve, "--seed=1", "--warmup=0",
                          "--iterations=1", "--limit=50021", "--reps=0")
            self._refuses(bern, "--seed=1", "--warmup=0",
                          "--iterations=1", "--m=xyz")
            # Zero-iteration harness requests refuse (no silent empty
            # oracle vector).
            self._refuses(sieve, "--seed=1", "--warmup=0",
                          "--iterations=0", "--limit=50021",
                          "--reps=200")


if __name__ == "__main__":
    unittest.main()
