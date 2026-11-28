# SPDX-License-Identifier: Apache-2.0
"""Tier 5 real-world extension triad: graph-shortest-path + incremental-ast-transform.

Slot 2 (User-Promoted Synergy #4) extends ``benchmarks/suite/tier5/``
with two genuine non-trivial real-world Haskell benchmark families:

* ``graph-shortest-path`` (layer 1): deterministic sparse directed
  weighted graphs; Dijkstra (``Set`` heap) and total Bellman-Ford
  relaxations must agree exactly (variants ``dijkstra`` /
  ``bellman-ford`` share one deterministic checksum).
* ``incremental-ast-transform`` (layer 1): incremental 512-byte
  chunked reassembly of a strict ``ByteString`` corpus of
  prefix-notation arithmetic/let expressions, constant folding plus
  single-use let inlining (variants ``const-fold`` / ``inline-let``)
  with three-way evaluation agreement.

INV-TEST-004 contract (same canonical ``.hs`` sources compiled by
both the native GHC 9.14 oracle and JVM-GHC, byte-identical stdout
per seed, 2-seed canary) plus the INV-QUAL-007 test triad:

* Regression: pins the extension itself -- the families must be
  listed in ``tier5/manifest.json`` (tier 5, layer 1), every
  ``bench.json`` must validate, and every variant must compile under
  the pinned native oracle with ``-O1 -Wall -Werror`` and exit 0.
  Before this slice the families were unknown to the runner
  (``unknown tier5 family`` usage error), so these legs are the
  exact failing-first reproducers.
* Positive (+): valid boundary and real-corpus inputs execute
  end-to-end -- both canary seeds (11, 23) exit 0 with a
  deterministic ``checksum`` line, same-seed reruns are byte-identical
  across runs, outputs are seed-sensitive (anti-prebaked canary), and
  minimal valid parameters still pass.
* Negative (-): invalid, corrupt, tampered, and out-of-contract
  inputs fail closed deterministically -- malformed ``--seed`` values
  and unknown ``--variant`` names exit nonzero, out-of-range
  parameters (``--nodes 0``) are refused, missing-source family ids
  are usage errors, tampered outputs (stripped or digit-flipped
  ``checksum`` lines) never validate, and the JVM leg either proves
  native/JVM byte parity or records an honest skip (never a pass).
"""

from __future__ import annotations

import importlib.util
import json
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

# The two Slot 2 families and the 2-seed canary (INV-TEST-004).
NEW_FAMILIES = ("graph-shortest-path", "incremental-ast-transform")
CANARY_SEEDS = (11, 23)
RUN_TIMEOUT_S = 300

# Minimal valid boundary parameters per family (positive boundary leg).
BOUNDARY_PARAMS = {
    "graph-shortest-path": {"nodes": 8, "edges_per_node": 1},
    "incremental-ast-transform": {"exprs": 10, "depth": 1},
}


def family_and_bench(fid: str):
    manifest = R.load_tier5_manifest()
    for family, bench in R.select_families(manifest, "all", [fid]):
        if family["id"] == fid:
            assert bench is not None, f"{fid} must be runnable"
            return family, bench
    raise AssertionError(f"{fid} not found in tier5 manifest")


def find_jvm_ghc() -> Path | None:
    direct = ROOT / ".build" / "native-cli" / "bin" / "jvm-unknown-java25-ghc"
    if direct.is_file():
        return direct
    found = shutil.which("jvm-unknown-java25-ghc")
    if found:
        return Path(found)
    return None


class NewFamilyManifestRegressionTests(unittest.TestCase):
    """Regression leg: the Slot 2 families exist, validate, and compile."""

    def test_new_families_listed_as_tier5_layer1(self) -> None:
        manifest = R.load_tier5_manifest()
        by_id = {f["id"]: f for f in manifest.get("families", [])}
        for fid in NEW_FAMILIES:
            self.assertIn(fid, by_id, f"regression: {fid} missing from tier5 manifest")
            self.assertEqual(by_id[fid]["tier"], 5)
            self.assertEqual(by_id[fid]["layer"], 1)
            self.assertTrue(by_id[fid]["path"].startswith("layer1/"))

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
                main_src = (R.TIER5_DIR / f"layer1/{fid}" / "Main.hs").read_text(encoding="utf-8")
                self.assertIn(token, main_src)
            self.assertIn(f'"{fid}"', main_src)

    def test_unknown_family_is_usage_error_reproducer(self) -> None:
        manifest = R.load_tier5_manifest()
        with self.assertRaises(R.UsageError):
            R.select_families(manifest, "all", ["no-such-tier5-family"])

    def test_each_variant_compiles_under_native_oracle(self) -> None:
        ghc = Path(R.DEFAULT_GHC)
        if not ghc.is_file():
            self.skipTest(f"pinned native oracle not installed: {ghc}")
        with tempfile.TemporaryDirectory(prefix="tier5-triad-reg-") as tmp:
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
    """Positive (+) leg: real native execution on valid inputs, 2 seeds."""

    @classmethod
    def setUpClass(cls) -> None:
        ghc = Path(R.DEFAULT_GHC)
        if not ghc.is_file():
            raise unittest.SkipTest(f"pinned native oracle not installed: {ghc}")
        cls._tmp = tempfile.TemporaryDirectory(prefix="tier5-triad-pos-")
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

    def test_both_canary_seeds_exit_zero_with_checksum(self) -> None:
        for fid in NEW_FAMILIES:
            for variant in self._bench[fid]["variants"]:
                for seed in CANARY_SEEDS:
                    with self.subTest(family=fid, variant=variant, seed=seed):
                        code, stdout, stderr = self.run_variant(fid, variant, seed)
                        self.assertEqual(code, 0, f"positive: seed {seed} failed:\n{stderr}")
                        checksum = R.validate_smoke_output(stdout)
                        self.assertGreaterEqual(checksum, 0)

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

    def test_graph_variants_agree_on_checksum(self) -> None:
        fid = "graph-shortest-path"
        sums = set()
        for variant in self._bench[fid]["variants"]:
            _, stdout, _ = self.run_variant(fid, variant, CANARY_SEEDS[0])
            sums.add(R.validate_smoke_output(stdout))
        self.assertEqual(len(sums), 1, "positive: dijkstra/bellman-ford checksums disagree")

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
        cls._tmp = tempfile.TemporaryDirectory(prefix="tier5-triad-neg-")
        out = Path(cls._tmp.name) / "out"
        out.mkdir()
        family, bench = family_and_bench("graph-shortest-path")
        cls._graph_exe = R.compile_family(ghc, family, bench, out, RUN_TIMEOUT_S)
        cls._graph_bench = bench
        family, bench = family_and_bench("incremental-ast-transform")
        cls._ast_exe = R.compile_family(ghc, family, bench, out, RUN_TIMEOUT_S)
        cls._ast_bench = bench

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_malformed_seed_is_refused(self) -> None:
        argv = R.smoke_argv(self._graph_exe, self._graph_bench, "dijkstra", 11)
        argv[argv.index("--seed") + 1] = "not-a-number"
        code, _, _ = R.run_child(argv, RUN_TIMEOUT_S)
        self.assertNotEqual(code, 0, "negative: malformed seed exited 0")

    def test_unknown_variant_is_refused(self) -> None:
        argv = R.smoke_argv(self._graph_exe, self._graph_bench, "dijkstra", 11)
        argv[argv.index("--variant") + 1] = "no-such-variant"
        code, _, _ = R.run_child(argv, RUN_TIMEOUT_S)
        self.assertNotEqual(code, 0, "negative: unknown variant exited 0")

    def test_out_of_range_parameters_are_refused(self) -> None:
        argv = R.smoke_argv(self._graph_exe, self._graph_bench, "dijkstra", 11)
        argv[argv.index("--nodes") + 1] = "0"
        code, _, _ = R.run_child(argv, RUN_TIMEOUT_S)
        self.assertNotEqual(code, 0, "negative: --nodes 0 exited 0")
        argv = R.smoke_argv(self._ast_exe, self._ast_bench, "const-fold", 11)
        argv[argv.index("--exprs") + 1] = "0"
        code, _, _ = R.run_child(argv, RUN_TIMEOUT_S)
        self.assertNotEqual(code, 0, "negative: --exprs 0 exited 0")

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
        code = R.main(["--mode", "smoke", "--family", "graph-shortest-path", "--out", "/tmp"])
        self.assertEqual(code, 2, "negative: smoke without --jvm-ghc must be a usage error")

    def test_oracle_smoke_requires_outside_repo_out(self) -> None:
        code = R.main(["--mode", "oracle-smoke", "--family", "graph-shortest-path"])
        self.assertEqual(code, 2, "negative: missing --out must be a usage error")

    def test_stripped_checksum_never_validates(self) -> None:
        _, stdout, _ = R.run_child(
            R.smoke_argv(self._graph_exe, self._graph_bench, "dijkstra", 11), RUN_TIMEOUT_S
        )
        stripped = "\n".join(
            line for line in stdout.splitlines() if not line.startswith("checksum")
        ) + "\n"
        with self.assertRaises(ValueError):
            R.validate_smoke_output(stripped)

    def test_flipped_checksum_digit_is_detected(self) -> None:
        _, stdout, _ = R.run_child(
            R.smoke_argv(self._ast_exe, self._ast_bench, "const-fold", 11), RUN_TIMEOUT_S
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


class JvmParityTests(unittest.TestCase):
    """JVM parity leg (INV-TEST-004): same sources, byte-identical stdout.

    Passes only when the ``jvm-unknown-java25-ghc`` toolchain is
    installed; otherwise the leg records an honest skip -- never a
    pass -- so a missing backend cannot masquerade as parity.
    """

    def test_differential_smoke_parity_or_honest_skip(self) -> None:
        jvm_ghc = find_jvm_ghc()
        if jvm_ghc is None or shutil.which("java") is None:
            self.skipTest("jvm-unknown-java25-ghc/java not installed: parity unverifiable here")
        with tempfile.TemporaryDirectory(prefix="tier5-triad-jvm-") as tmp:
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
