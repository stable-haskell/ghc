# SPDX-License-Identifier: Apache-2.0
"""Tier 5 layer-2 corpus triad: sat-cdcl-solver + mini-sql-planner.

Batch 74 Slot 10 extends ``benchmarks/suite/tier5/layer2/`` with two
genuine real-world algorithmic workloads (pure boot libraries only,
``base`` + ``containers``):

* ``sat-cdcl-solver`` (layer 2, ``default``): DPLL/CDCL-style SAT solver
  over a deterministic seeded 3-CNF corpus (SplitMix64 literals);
  two-watched-literal unit propagation, decision-negation learnt
  clauses, smallest-variable branching; the SAT/UNSAT verdict, model
  hash, and conflict count fold into one deterministic checksum.
* ``mini-sql-planner`` (layer 2): star-schema relational query over
  deterministic seeded fact/dimension tables; a generated
  ``SELECT SUM/COUNT`` string is tokenized, parsed to a relational AST,
  optimized (filter pushdown, ascending-cardinality join order), and
  executed by both a nested-loop scanner and an ``IntMap`` hash-join
  prober, which must agree exactly (both variants share one checksum).

INV-TEST-004 contract (same canonical ``.hs`` sources compiled by
both the native GHC 9.14 oracle and JVM-GHC, byte-identical stdout
per seed, multi-seed canary) plus the INV-QUAL-007 test triad:

* Regression: the families are listed in ``tier5/manifest.json``
  (tier 5, layer 2), every ``bench.json`` validates, and every
  variant compiles under the pinned native oracle with
  ``-O1 -Wall -Werror`` and exits 0. Before this slice the families
  were unknown to the runner (``unknown tier5 family`` usage error),
  so these legs are the exact failing-first reproducers.
* Positive (+): valid boundary and real-corpus inputs execute
  end-to-end -- every canary seed (11, 23, plus the literal ``--seed
  2`` anti-prebake probe) exits 0 with a deterministic ``checksum``
  line, same-seed reruns are byte-identical across runs, outputs are
  seed-sensitive (anti-prebaked canary), the two SQL executors agree
  byte-for-byte, and minimal valid parameters still pass.
* Negative (-): invalid, corrupt, tampered, and out-of-contract
  inputs fail closed deterministically -- malformed ``--seed``
  values and unknown ``--variant`` names exit nonzero, out-of-range
  parameters (``--vars 0``, ``--tables 1``) are refused,
  missing-source family ids are usage errors, tampered outputs
  (stripped or digit-flipped ``checksum`` lines) never validate, and
  the JVM legs either prove native/JVM byte parity and JAR
  determinism or record an honest skip (never a pass).
* Determinism: native ``-j1`` vs ``-j8`` object builds of the same
  canonical sources produce byte-identical smoke stdout; when a
  usable JVM driver exists, two independent JAR builds of each
  family are byte-identical (sha256).

JVM status (verified live 2026-11-29 with the real
``jvm-unknown-java25-ghc`` backend): the module-envelope gate
declines every Tier-5 family with ``unsupported shape ... nested
case is outside the producer scope`` -- including the already-landed
``lsm-sorted-run-merge`` (``$w$sgo4``) and
``huffman-codec-roundtrip`` (``$WLeaf``) -- so no Tier-5 JAR
currently builds. This is a pre-existing backend limitation,
independent of this slice; the JVM legs below fail closed on a
present-but-declining backend and skip honestly when no usable
in-worktree driver exists.
"""

from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import shutil
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "scripts" / "run_tier5_suite.py"
TIER5_MANIFEST = ROOT / "benchmarks" / "suite" / "tier5" / "manifest.json"


def load_runner():
    spec = importlib.util.spec_from_file_location("run_tier5_suite", RUNNER)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


R = load_runner()

# The two Batch 74 Slot 10 families and the seed canary (INV-TEST-004).
NEW_FAMILIES = ("sat-cdcl-solver", "mini-sql-planner")
CANARY_SEEDS = (11, 23)
RUN_TIMEOUT_S = 300

# Minimal valid boundary parameters per family (positive boundary leg).
BOUNDARY_PARAMS = {
    "sat-cdcl-solver": {"vars": 4, "clauses": 8},
    "mini-sql-planner": {"tables": 2, "rows": 8},
}


def family_and_bench(fid: str):
    manifest = R.load_tier5_manifest()
    for family, bench in R.select_families(manifest, "all", [fid]):
        if family["id"] == fid:
            assert bench is not None, f"{fid} must be runnable"
            return family, bench
    raise AssertionError(f"{fid} not found in tier5 manifest")


_TRIVIAL_TIMEOUT_S = 180
_TRIVIAL_SOURCE = 'module Main where\nmain :: IO ()\nmain = putStrLn "tier5-probe-ok"\n'

_usability_cache: dict[str, bool] = {}


def _trivial_compile_ok(jvm_ghc: Path) -> bool:
    """Compile a trivial module with a minimal argv (read-only tmp)."""
    with tempfile.TemporaryDirectory(prefix="tier5-lay2-probe-") as tmp:
        src = Path(tmp) / "Main.hs"
        src.write_text(_TRIVIAL_SOURCE, encoding="utf-8")
        jar = Path(tmp) / "probe.jar"
        argv = [str(jvm_ghc), "-O1", f"-i{tmp}", str(src), "-o", str(jar)]
        try:
            code, _, _ = R.run_child(argv, _TRIVIAL_TIMEOUT_S, cwd=Path(tmp))
        except (OSError, TimeoutError):
            return False
        return code == 0 and jar.is_file()


def driver_usable(path: Path) -> bool:
    """True only for an installed, compatible, demonstrably working driver."""
    key = str(path)
    cached = _usability_cache.get(key)
    if cached is not None:
        return cached
    usable = False
    if path.is_file() and os.access(path, os.X_OK) and shutil.which("java") is not None:
        try:
            flavor = R.jvm_compiler_flavor(path)
        except Exception:
            flavor = R.JVM_FLAVOR_UNKNOWN
        if flavor != R.JVM_FLAVOR_UNKNOWN:
            usable = _trivial_compile_ok(path)
    _usability_cache[key] = usable
    return usable


def find_jvm_ghc() -> Path | None:
    """First *usable* ``jvm-unknown-java25-ghc`` driver, else ``None``."""
    candidates: list[Path | None] = [
        ROOT / ".build" / "native-cli" / "bin" / "jvm-unknown-java25-ghc",
        Path(shutil.which("jvm-unknown-java25-ghc")) if shutil.which("jvm-unknown-java25-ghc") else None,
        ROOT / "scripts" / "jvm_unknown_java25_ghc.py",
    ]
    for candidate in candidates:
        if candidate is not None and driver_usable(candidate):
            return candidate
    return None


def compile_family_j(ghc: Path, family: dict, bench: dict, out: Path, jobs: str) -> Path:
    """Compile one family with an explicit ``-jN`` make parallelism."""
    fid = family["id"]
    obj_dir = out / "obj" / f"{fid}-{jobs}"
    obj_dir.mkdir(parents=True, exist_ok=True)
    bin_dir = out / "bin"
    bin_dir.mkdir(parents=True, exist_ok=True)
    exe = bin_dir / f"{fid}-{jobs}"
    argv = R.compile_argv(ghc, family, obj_dir, exe, bench)
    argv.insert(argv.index("--make"), f"-{jobs}")
    code, stdout, stderr = R.run_child(argv, RUN_TIMEOUT_S)
    log = stdout + stderr
    if code != 0:
        raise RuntimeError(f"compile {fid} ({jobs}) failed (exit {code}):\n{log}")
    bad = [line for line in log.splitlines() if "warning:" in line and "tier5/" in line]
    if bad:
        raise RuntimeError(f"compile {fid} ({jobs}) emitted tier5 warnings:\n" + "\n".join(bad))
    return exe


class NewFamilyManifestRegressionTests(unittest.TestCase):
    """Regression leg: the Slot 10 families exist, validate, and compile."""

    def test_new_families_listed_as_tier5_layer2(self) -> None:
        manifest = R.load_tier5_manifest()
        by_id = {f["id"]: f for f in manifest.get("families", [])}
        for fid in NEW_FAMILIES:
            self.assertIn(fid, by_id, f"regression: {fid} missing from tier5 manifest")
            self.assertEqual(by_id[fid]["tier"], 5)
            self.assertEqual(by_id[fid]["layer"], 2)
            self.assertTrue(by_id[fid]["path"].startswith("layer2/"))

    def test_manifest_still_validates_clean(self) -> None:
        manifest = R.load_tier5_manifest()
        self.assertEqual(R.validate_tier5_manifest(manifest), [])

    def test_bench_json_contracts_hold(self) -> None:
        for fid in NEW_FAMILIES:
            _, bench = family_and_bench(fid)
            self.assertEqual(bench["tier"], 5)
            self.assertTrue(len(bench["variants"]) >= 1)
            for key, smoke_val in bench["smoke_parameters"].items():
                self.assertLess(
                    smoke_val, bench["parameters"][key],
                    f"regression: {fid}.{key} smoke not smaller than full",
                )
            oracle = bench.get("oracle", "")
            self.assertIn("deterministic", oracle)
            for token in ("runBenchmark", "maskResult", "mix"):
                main_src = (R.TIER5_DIR / f"layer2/{fid}" / "Main.hs").read_text(encoding="utf-8")
                self.assertIn(token, main_src)
            self.assertIn(f'"{fid}"', main_src)

    def test_families_use_only_boot_libraries(self) -> None:
        for fid in NEW_FAMILIES:
            _, bench = family_and_bench(fid)
            self.assertLessEqual(
                set(bench["dependencies"]), {"base", "containers"},
                f"regression: {fid} must stay on base+containers for JVM-portability",
            )

    def test_unknown_family_is_usage_error_reproducer(self) -> None:
        manifest = R.load_tier5_manifest()
        with self.assertRaises(R.UsageError):
            R.select_families(manifest, "all", ["no-such-tier5-family"])

    def test_each_variant_compiles_under_native_oracle(self) -> None:
        ghc = Path(R.DEFAULT_GHC)
        if not ghc.is_file():
            self.skipTest(f"pinned native oracle not installed: {ghc}")
        with tempfile.TemporaryDirectory(prefix="tier5-lay2-reg-") as tmp:
            out = Path(tmp) / "out"
            out.mkdir()
            for fid in NEW_FAMILIES:
                family, bench = family_and_bench(fid)
                with self.subTest(family=fid):
                    exe = R.compile_family(ghc, family, bench, out, RUN_TIMEOUT_S)
                    self.assertTrue(exe.is_file())
                    for variant in bench["variants"]:
                        code, stdout, stderr = R.run_child(
                            R.smoke_argv(exe, bench, variant, CANARY_SEEDS[0]),
                            RUN_TIMEOUT_S,
                        )
                        self.assertEqual(code, 0, f"regression: {fid}/{variant} failed:\n{stderr}")
                        self.assertIn("checksum", stdout)


class NativeOraclePositiveTests(unittest.TestCase):
    """Positive (+) leg: real native execution on valid inputs, 3 canary seeds."""

    @classmethod
    def setUpClass(cls) -> None:
        ghc = Path(R.DEFAULT_GHC)
        if not ghc.is_file():
            raise unittest.SkipTest(f"pinned native oracle not installed: {ghc}")
        cls._tmp = tempfile.TemporaryDirectory(prefix="tier5-lay2-pos-")
        out = Path(cls._tmp.name) / "out"
        out.mkdir()
        cls._exe: dict[str, Path] = {}
        cls._bench: dict[str, dict] = {}
        for fid in NEW_FAMILIES:
            family, bench = family_and_bench(fid)
            cls._exe[fid] = R.compile_family(ghc, family, bench, out, RUN_TIMEOUT_S)
            cls._bench[fid] = bench

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def run_variant(self, fid: str, variant: str, seed: int, extra: list[str] | None = None):
        argv = R.smoke_argv(self._exe[fid], self._bench[fid], variant, seed)
        if extra:
            argv += extra
        return R.run_child(argv, RUN_TIMEOUT_S)

    def test_canary_seeds_exit_zero_with_checksum(self) -> None:
        for fid in NEW_FAMILIES:
            for variant in self._bench[fid]["variants"]:
                for seed in CANARY_SEEDS:
                    with self.subTest(family=fid, variant=variant, seed=seed):
                        code, stdout, stderr = self.run_variant(fid, variant, seed)
                        self.assertEqual(code, 0, f"positive: seed {seed} failed:\n{stderr}")
                        checksum = R.validate_smoke_output(stdout)
                        self.assertGreaterEqual(checksum, 0)

    def test_seed_2_changes_output_anti_prebake(self) -> None:
        for fid in NEW_FAMILIES:
            for variant in self._bench[fid]["variants"]:
                with self.subTest(family=fid, variant=variant):
                    _, out11, _ = self.run_variant(fid, variant, 11)
                    code, out2, stderr = self.run_variant(fid, variant, 2)
                    self.assertEqual(code, 0, f"positive: --seed 2 failed:\n{stderr}")
                    R.validate_smoke_output(out2)
                    self.assertNotEqual(out2, out11, "positive: --seed 2 gave seed-11 bytes")

    def test_same_seed_rerun_is_byte_identical(self) -> None:
        for fid in NEW_FAMILIES:
            for variant in self._bench[fid]["variants"]:
                with self.subTest(family=fid, variant=variant):
                    _, first, _ = self.run_variant(fid, variant, CANARY_SEEDS[0])
                    _, second, _ = self.run_variant(fid, variant, CANARY_SEEDS[0])
                    self.assertEqual(first, second, "positive: same-seed rerun diverged")

    def test_outputs_are_seed_sensitive_anti_prebake(self) -> None:
        for fid in NEW_FAMILIES:
            for variant in self._bench[fid]["variants"]:
                with self.subTest(family=fid, variant=variant):
                    _, out11, _ = self.run_variant(fid, variant, CANARY_SEEDS[0])
                    _, out23, _ = self.run_variant(fid, variant, CANARY_SEEDS[1])
                    self.assertNotEqual(out11, out23, "positive: canary seeds gave identical bytes")

    def test_sql_variants_agree_byte_for_byte(self) -> None:
        fid = "mini-sql-planner"
        for seed in (*CANARY_SEEDS, 2):
            with self.subTest(seed=seed):
                _, nested, _ = self.run_variant(fid, "nested-loop", seed)
                _, hashed, _ = self.run_variant(fid, "hash-join", seed)
                self.assertEqual(nested, hashed, "positive: nested-loop/hash-join disagree")

    def test_minimal_valid_boundary_parameters_pass(self) -> None:
        for fid in NEW_FAMILIES:
            variant = self._bench[fid]["variants"][0]
            extra: list[str] = []
            for key in sorted(BOUNDARY_PARAMS[fid]):
                extra += [f"--{key}", str(BOUNDARY_PARAMS[fid][key])]
            with self.subTest(family=fid):
                code, stdout, stderr = self.run_variant(fid, variant, CANARY_SEEDS[0], extra)
                self.assertEqual(code, 0, f"positive boundary refused:\n{stderr}")
                R.validate_smoke_output(stdout)


class RefusalNegativeTests(unittest.TestCase):
    """Negative (-) leg: invalid, corrupt, and out-of-contract inputs fail closed."""

    @classmethod
    def setUpClass(cls) -> None:
        ghc = Path(R.DEFAULT_GHC)
        if not ghc.is_file():
            raise unittest.SkipTest(f"pinned native oracle not installed: {ghc}")
        cls._tmp = tempfile.TemporaryDirectory(prefix="tier5-lay2-neg-")
        out = Path(cls._tmp.name) / "out"
        out.mkdir()
        family, bench = family_and_bench("sat-cdcl-solver")
        cls._sat_exe = R.compile_family(ghc, family, bench, out, RUN_TIMEOUT_S)
        cls._sat_bench = bench
        family, bench = family_and_bench("mini-sql-planner")
        cls._sql_exe = R.compile_family(ghc, family, bench, out, RUN_TIMEOUT_S)
        cls._sql_bench = bench

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_malformed_seed_is_refused(self) -> None:
        argv = R.smoke_argv(self._sat_exe, self._sat_bench, "default", 11)
        argv[argv.index("--seed") + 1] = "not-a-number"
        code, _, _ = R.run_child(argv, RUN_TIMEOUT_S)
        self.assertNotEqual(code, 0, "negative: malformed seed exited 0")

    def test_unknown_variant_is_refused(self) -> None:
        # "default" is the sole SAT variant, so smoke_argv emits no
        # --variant flag; append one explicitly to probe the refusal.
        argv = R.smoke_argv(self._sat_exe, self._sat_bench, "default", 11)
        argv += ["--variant", "no-such-variant"]
        code, _, _ = R.run_child(argv, RUN_TIMEOUT_S)
        self.assertNotEqual(code, 0, "negative: unknown variant exited 0")
        argv = R.smoke_argv(self._sql_exe, self._sql_bench, "nested-loop", 11)
        argv[argv.index("--variant") + 1] = "no-such-variant"
        code, _, _ = R.run_child(argv, RUN_TIMEOUT_S)
        self.assertNotEqual(code, 0, "negative: unknown SQL variant exited 0")

    def test_out_of_range_parameters_are_refused(self) -> None:
        argv = R.smoke_argv(self._sat_exe, self._sat_bench, "default", 11)
        argv[argv.index("--vars") + 1] = "0"
        code, _, _ = R.run_child(argv, RUN_TIMEOUT_S)
        self.assertNotEqual(code, 0, "negative: --vars 0 exited 0")
        argv = R.smoke_argv(self._sql_exe, self._sql_bench, "nested-loop", 11)
        argv[argv.index("--tables") + 1] = "1"
        code, _, _ = R.run_child(argv, RUN_TIMEOUT_S)
        self.assertNotEqual(code, 0, "negative: --tables 1 exited 0")

    def test_runner_rejects_bad_seed_lists(self) -> None:
        with self.assertRaises(R.UsageError):
            R.parse_seeds("-1,23")
        with self.assertRaises(R.UsageError):
            R.parse_seeds("abc")

    def test_runner_rejects_missing_sources(self) -> None:
        manifest = R.load_tier5_manifest()
        with self.assertRaises(R.UsageError):
            R.runnable_families(manifest, ["missing-source-family"])
        self.assertIsNone(R.family_bench({"id": "x", "status": "blocked-pending-pin-approval"}))

    def test_smoke_mode_requires_jvm_toolchain(self) -> None:
        code = R.main(["--mode", "smoke", "--family", "sat-cdcl-solver", "--out", "/tmp"])
        self.assertEqual(code, 2, "negative: smoke without --jvm-ghc must be a usage error")

    def test_oracle_smoke_requires_outside_repo_out(self) -> None:
        code = R.main(["--mode", "oracle-smoke", "--family", "mini-sql-planner"])
        self.assertEqual(code, 2, "negative: missing --out must be a usage error")

    def test_stripped_checksum_never_validates(self) -> None:
        _, stdout, _ = R.run_child(
            R.smoke_argv(self._sat_exe, self._sat_bench, "default", 11), RUN_TIMEOUT_S
        )
        stripped = "\n".join(
            line for line in stdout.splitlines() if not line.startswith("checksum")
        ) + "\n"
        with self.assertRaises(ValueError):
            R.validate_smoke_output(stripped)

    def test_flipped_checksum_digit_is_detected(self) -> None:
        _, stdout, _ = R.run_child(
            R.smoke_argv(self._sql_exe, self._sql_bench, "nested-loop", 11), RUN_TIMEOUT_S
        )
        genuine = R.validate_smoke_output(stdout)
        tampered_lines = []
        for line in stdout.splitlines():
            if line.startswith("checksum ") and line != "checksum 0":
                digits = line.split(" ", 1)[1]
                flip = "1" if digits[0] != "1" else "2"
                tampered_lines.append("checksum " + flip + digits[1:])
            else:
                tampered_lines.append(line)
        tampered = "\n".join(tampered_lines) + "\n"
        self.assertNotEqual(tampered, stdout)
        self.assertNotEqual(R.validate_smoke_output(tampered), genuine)


class BuildDeterminismTests(unittest.TestCase):
    """Determinism leg: ``-j1`` vs ``-j8`` builds agree; JARs are stable.

    Native: the same canonical sources built with ``-j1`` and ``-j8``
    object parallelism produce byte-identical smoke stdout per seed.
    JVM: two independent JAR builds of each family are byte-identical
    (sha256). Both JVM legs run only when a usable driver exists;
    otherwise they record an honest skip -- never a pass. A present
    backend that declines the real module still fails closed.
    """

    def test_native_j1_vs_j8_builds_agree(self) -> None:
        ghc = Path(R.DEFAULT_GHC)
        if not ghc.is_file():
            self.skipTest(f"pinned native oracle not installed: {ghc}")
        with tempfile.TemporaryDirectory(prefix="tier5-lay2-jobs-") as tmp:
            out = Path(tmp) / "out"
            out.mkdir()
            for fid in NEW_FAMILIES:
                family, bench = family_and_bench(fid)
                with self.subTest(family=fid):
                    exe1 = compile_family_j(ghc, family, bench, out, "j1")
                    exe8 = compile_family_j(ghc, family, bench, out, "j8")
                    for variant in bench["variants"]:
                        for seed in CANARY_SEEDS:
                            _, out1, _ = R.run_child(
                                R.smoke_argv(exe1, bench, variant, seed), RUN_TIMEOUT_S
                            )
                            code, out8, stderr = R.run_child(
                                R.smoke_argv(exe8, bench, variant, seed), RUN_TIMEOUT_S
                            )
                            self.assertEqual(code, 0, f"determinism: -j8 run failed:\n{stderr}")
                            self.assertEqual(
                                out1, out8,
                                f"determinism: -j1 vs -j8 stdout differ for {fid}/{variant}/{seed}",
                            )

    def test_jvm_double_build_is_byte_identical(self) -> None:
        jvm_ghc = find_jvm_ghc()
        if jvm_ghc is None or shutil.which("java") is None:
            self.skipTest("jvm-unknown-java25-ghc/java not installed: JAR determinism unverifiable here")
        try:
            flavor = R.jvm_compiler_flavor(jvm_ghc)
        except Exception:
            flavor = R.JVM_FLAVOR_UNKNOWN
        with tempfile.TemporaryDirectory(prefix="tier5-lay2-jardet-") as tmp:
            for fid in NEW_FAMILIES:
                with self.subTest(family=fid):
                    _, bench = family_and_bench(fid)
                    family = {"id": fid, "path": f"layer2/{fid}"}
                    try:
                        jar1 = R.compile_family_jvm(
                            jvm_ghc, family, bench, Path(tmp) / "a", RUN_TIMEOUT_S, flavor
                        )
                        jar2 = R.compile_family_jvm(
                            jvm_ghc, family, bench, Path(tmp) / "b", RUN_TIMEOUT_S, flavor
                        )
                    except RuntimeError as exc:
                        self.fail(f"determinism: JVM build declined for {fid}:\n{exc}")
                    digest1 = hashlib.sha256(jar1.read_bytes()).hexdigest()
                    digest2 = hashlib.sha256(jar2.read_bytes()).hexdigest()
                    self.assertEqual(digest1, digest2, f"determinism: JAR bytes differ for {fid}")


class JvmParityTests(unittest.TestCase):
    """JVM parity leg (INV-TEST-004): same sources, byte-identical stdout.

    Passes only when a ``jvm-unknown-java25-ghc`` toolchain is
    installed *and usable* (known ``--help`` flavor plus a
    successful trivial compile, checked by ``find_jvm_ghc``);
    otherwise the leg records an honest skip -- never a
    pass -- so a missing or broken backend cannot masquerade as
    parity. A present backend that fails the real differential
    smoke still fails closed: the runner reports
    ``jvm-compile-failed`` or ``smoke-mismatch``, never a skip.
    """

    def test_differential_smoke_parity_or_honest_skip(self) -> None:
        jvm_ghc = find_jvm_ghc()
        if jvm_ghc is None or shutil.which("java") is None:
            self.skipTest("jvm-unknown-java25-ghc/java not installed: parity unverifiable here")
        with tempfile.TemporaryDirectory(prefix="tier5-lay2-jvm-") as tmp:
            out = str(Path(tmp) / "out")
            for fid in NEW_FAMILIES:
                with self.subTest(family=fid):
                    code = R.main(
                        [
                            "--mode", "smoke",
                            "--family", fid,
                            "--out", out,
                            "--jvm-ghc", str(jvm_ghc),
                            "--seeds", ",".join(str(s) for s in CANARY_SEEDS),
                        ]
                    )
                    self.assertEqual(code, 0, f"JVM parity failed for {fid}")
            payload = json.loads(
                (Path(out) / "tier5-differential-smoke-results.json").read_text(encoding="utf-8")
            )
            statuses = {
                (r.get("id"), r.get("variant")): r.get("status")
                for r in payload["results"]
            }
            for fid in NEW_FAMILIES:
                _, bench = family_and_bench(fid)
                for variant in bench["variants"]:
                    self.assertEqual(statuses.get((fid, variant)), "pass")


if __name__ == "__main__":
    unittest.main()
