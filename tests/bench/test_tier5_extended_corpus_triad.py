# SPDX-License-Identifier: Apache-2.0
"""Tier 5 extended-corpus triad: lsm-sorted-run-merge + huffman-codec-roundtrip.

Batch 68 Slot 9 extends ``benchmarks/suite/tier5/`` with two genuine
real-world algorithmic workloads (pure boot libraries only):

* ``lsm-sorted-run-merge`` (layer 1): LSM-style sorted-run merge of
  deterministic seeded flush runs; pairwise tree merge (``two-way``)
  and ``Set``-heap k-way tournament merge (``heap-merge``) must agree
  exactly (both variants share one deterministic checksum).
* ``huffman-codec-roundtrip`` (layer 1): Huffman prefix codec over a
  skewed seeded byte corpus (``default``); exact frequency table,
  ordered work-list tree build, bitstream packing, full decode pass,
  and a bitwise CRC-32 over original versus decoded bytes that must
  match exactly.

INV-TEST-004 contract (same canonical ``.hs`` sources compiled by
both the native GHC 9.14 oracle and JVM-GHC, byte-identical stdout
per seed, multi-seed canary) plus the INV-QUAL-007 test triad:

* Regression: the families are listed in ``tier5/manifest.json``
  (tier 5, layer 1), every ``bench.json`` validates, and every
  variant compiles under the pinned native oracle with
  ``-O1 -Wall -Werror`` and exits 0. Before this slice the families
  were unknown to the runner (``unknown tier5 family`` usage error),
  so these legs are the exact failing-first reproducers.
* Positive (+): valid boundary and real-corpus inputs execute
  end-to-end -- every canary seed (11, 23, plus the literal ``--seed
  2`` anti-prebake probe) exits 0 with a deterministic ``checksum``
  line, same-seed reruns are byte-identical across runs, outputs are
  seed-sensitive (anti-prebaked canary), and minimal valid
  parameters still pass.
* Negative (-): invalid, corrupt, tampered, and out-of-contract
  inputs fail closed deterministically -- malformed ``--seed``
  values and unknown ``--variant`` names exit nonzero, out-of-range
  parameters (``--runs 0``, ``--kilobytes 0``) are refused,
  missing-source family ids are usage errors, tampered outputs
  (stripped or digit-flipped ``checksum`` lines) never validate, and
  the JVM leg either proves native/JVM byte parity or records an
  honest skip (never a pass).
Envelope admission triad (Slot 2 module-envelope): the envelope
dead-end body gate, the dead-end external gate (e.g.
``GHC.Internal.Err.error``), and the singleton-only native admission
are retired in general, clean form. A dead-end marker never decides
admission anywhere: bottoming closures still execute when entered
and bottoming callees keep their proven arity and representations.
Every binding of every bind group admits through the same
complete-identity gate; lanes still refuse unsupported shapes
fail-closed. The ``AdmissionGateRegressionTests``,
``ExtendedCorpusPositiveTests`` and ``ScopeBoundaryNegativeTests``
classes below pin that contract (INV-QUAL-007): retired refusal
strings stay gone, general probes sail past the old gates, and
nested-case workers, the AST node bound, malformed JSTG, unknown
families, and tampered checksums refuse with diagnostics -- never a
crash, hang, or silent pass.
"""

from __future__ import annotations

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

# The two Batch 68 Slot 9 families and the seed canary (INV-TEST-004).
NEW_FAMILIES = ("lsm-sorted-run-merge", "huffman-codec-roundtrip")
CANARY_SEEDS = (11, 23)
RUN_TIMEOUT_S = 300

# Minimal valid boundary parameters per family (positive boundary leg).
BOUNDARY_PARAMS = {
    "lsm-sorted-run-merge": {"runs": 1, "keys_per_run": 1},
    "huffman-codec-roundtrip": {"kilobytes": 1},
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
    with tempfile.TemporaryDirectory(prefix="tier5-ext-probe-") as tmp:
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


class NewFamilyManifestRegressionTests(unittest.TestCase):
    """Regression leg: the Slot 9 families exist, validate, and compile."""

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
        with tempfile.TemporaryDirectory(prefix="tier5-ext-reg-") as tmp:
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
        cls._tmp = tempfile.TemporaryDirectory(prefix="tier5-ext-pos-")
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
                    self.assertNotEqual(out11, out2, "positive: --seed 2 gave seed-11 bytes")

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

    def test_lsm_variants_agree_on_checksum(self) -> None:
        fid = "lsm-sorted-run-merge"
        sums = set()
        for variant in self._bench[fid]["variants"]:
            _, stdout, _ = self.run_variant(fid, variant, CANARY_SEEDS[0])
            sums.add(R.validate_smoke_output(stdout))
        self.assertEqual(len(sums), 1, "positive: two-way/heap-merge checksums disagree")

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
        cls._tmp = tempfile.TemporaryDirectory(prefix="tier5-ext-neg-")
        out = Path(cls._tmp.name) / "out"
        out.mkdir()
        family, bench = family_and_bench("lsm-sorted-run-merge")
        cls._lsm_exe = R.compile_family(ghc, family, bench, out, RUN_TIMEOUT_S)
        cls._lsm_bench = bench
        family, bench = family_and_bench("huffman-codec-roundtrip")
        cls._huff_exe = R.compile_family(ghc, family, bench, out, RUN_TIMEOUT_S)
        cls._huff_bench = bench

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_malformed_seed_is_refused(self) -> None:
        argv = R.smoke_argv(self._lsm_exe, self._lsm_bench, "two-way", 11)
        argv[argv.index("--seed") + 1] = "not-a-number"
        code, _, _ = R.run_child(argv, RUN_TIMEOUT_S)
        self.assertNotEqual(code, 0, "negative: malformed seed exited 0")

    def test_unknown_variant_is_refused(self) -> None:
        argv = R.smoke_argv(self._lsm_exe, self._lsm_bench, "two-way", 11)
        argv[argv.index("--variant") + 1] = "no-such-variant"
        code, _, _ = R.run_child(argv, RUN_TIMEOUT_S)
        self.assertNotEqual(code, 0, "negative: unknown variant exited 0")

    def test_out_of_range_parameters_are_refused(self) -> None:
        argv = R.smoke_argv(self._lsm_exe, self._lsm_bench, "two-way", 11)
        argv[argv.index("--runs") + 1] = "0"
        code, _, _ = R.run_child(argv, RUN_TIMEOUT_S)
        self.assertNotEqual(code, 0, "negative: --runs 0 exited 0")
        argv = R.smoke_argv(self._huff_exe, self._huff_bench, "default", 11)
        argv[argv.index("--kilobytes") + 1] = "0"
        code, _, _ = R.run_child(argv, RUN_TIMEOUT_S)
        self.assertNotEqual(code, 0, "negative: --kilobytes 0 exited 0")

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
        code = R.main(["--mode", "smoke", "--family", "lsm-sorted-run-merge", "--out", "/tmp"])
        self.assertEqual(code, 2, "negative: smoke without --jvm-ghc must be a usage error")

    def test_oracle_smoke_requires_outside_repo_out(self) -> None:
        code = R.main(["--mode", "oracle-smoke", "--family", "huffman-codec-roundtrip"])
        self.assertEqual(code, 2, "negative: missing --out must be a usage error")

    def test_stripped_checksum_never_validates(self) -> None:
        _, stdout, _ = R.run_child(
            R.smoke_argv(self._lsm_exe, self._lsm_bench, "two-way", 11), RUN_TIMEOUT_S
        )
        stripped = "\n".join(
            line for line in stdout.splitlines() if not line.startswith("checksum")
        ) + "\n"
        with self.assertRaises(ValueError):
            R.validate_smoke_output(stripped)

    def test_flipped_checksum_digit_is_detected(self) -> None:
        _, stdout, _ = R.run_child(
            R.smoke_argv(self._huff_exe, self._huff_bench, "default", 11), RUN_TIMEOUT_S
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
        with tempfile.TemporaryDirectory(prefix="tier5-ext-jvm-") as tmp:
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


DRIVER = ROOT / ".build" / "native-cli" / "bin" / "jvm-unknown-java25-ghc"
ENVELOPE_CHECK = ROOT / ".build" / "native-cli" / "bin" / "module-envelope-check"
STATIC_IMPORT_CHECK = ROOT / ".build" / "native-cli" / "bin" / "static-import-check"

ENVELOPE_PROBE_FAMILIES = ("graph-shortest-path", "incremental-ast-transform")
ENVELOPE_CANARY_SEED = 11

# General regression probes: plain Haskell shapes that exercise the
# retired gates without naming any benchmark family.
EVEN_ODD_SOURCE = """module Main where
evenN :: Int -> Bool
evenN n = if n == 0 then True else oddN (n - 1)
oddN :: Int -> Bool
oddN n = if n == 0 then False else evenN (n - 1)
main :: IO ()
main = print (evenN 10)
"""
ERROR_CALL_SOURCE = """module Main where
f :: Bool -> Int
f x = if x then 1 else error "boom"
main :: IO ()
main = print (f True)
"""
HELLO_SHAPE_SOURCE = """module Main where
main :: IO ()
main = putStrLn "hi"
"""

_JVM_PROBE_CACHE: dict[str, tuple[int, str, str]] = {}

def driver_compile_usable(driver: Path) -> bool:
    """Compile-side usability: known flavor plus a successful trivial
    compile. Execution is out of scope for these legs (none runs a
    JAR); legs that need execution belong to the parity suite."""
    if not (driver.is_file() and shutil.which("java") is not None):
        return False
    try:
        import os

        if not os.access(driver, os.X_OK):
            return False
        if R.jvm_compiler_flavor(driver) == R.JVM_FLAVOR_UNKNOWN:
            return False
    except Exception:
        return False
    with tempfile.TemporaryDirectory(prefix="tier5-extcorpus-probe-") as tmp:
        src = Path(tmp) / "Main.hs"
        src.write_text(HELLO_SHAPE_SOURCE, encoding="utf-8")
        jar = Path(tmp) / "probe.jar"
        try:
            code, _, _ = R.run_child(
                [str(driver), "-O1", f"-i{tmp}", str(src), "-o", str(jar)],
                180,
                cwd=Path(tmp),
            )
        except (OSError, TimeoutError):
            return False
        return code == 0 and jar.is_file()


def require_driver(test: unittest.TestCase) -> Path:
    if not driver_compile_usable(DRIVER):
        test.skipTest("rebuilt JVM driver not usable: compile-side legs unverifiable here")
    return DRIVER


def run_jvm_probe(name: str, source: str) -> tuple[int, str, str]:
    """Compile one general probe with the rebuilt driver, caching per
    name so the five driver legs share four frontend runs."""
    cached = _JVM_PROBE_CACHE.get(name)
    if cached is not None:
        return cached
    with tempfile.TemporaryDirectory(prefix=f"tier5-extcorpus-{name}-") as tmp:
        src = Path(tmp) / "Main.hs"
        src.write_text(source, encoding="utf-8")
        jar = Path(tmp) / "x.jar"
        code, stdout, stderr = R.run_child(
            [str(DRIVER), "-O1", f"-i{tmp}", str(src), "-o", str(jar)],
            RUN_TIMEOUT_S,
            cwd=Path(tmp),
        )
        result = (code, stdout, stderr)
    _JVM_PROBE_CACHE[name] = result
    return result


def combined(output: tuple[int, str, str]) -> str:
    return output[1] + "\n" + output[2]


class AdmissionGateRegressionTests(unittest.TestCase):
    """Regression leg: the three retired admission refusals stay gone."""

    def test_singleton_production_gates_admit_every_binding(self) -> None:
        retired = "supports only singleton bind groups"
        hits = [
            str(p) for p in (ROOT / "native-hs").rglob("*.hs")
            if retired in p.read_text(encoding="utf-8")
        ]
        self.assertEqual(hits, [], f"regression: retired gate still present in {hits}")
        # The only remaining singleton wording is the narrow Hello-demo
        # packager lane (classifyHelloDoc), which never sees Tier 5
        # programs; the production admission path takes every binding.
        demo = ROOT / "native-hs" / "codegen" / "EnvelopePackager.hs"
        text = demo.read_text(encoding="utf-8")
        self.assertIn("envelope expects singleton bind groups and string items only", text)
        production_hits = [
            str(p) for p in (ROOT / "native-hs" / "plan").rglob("*.hs")
            if "envelope expects singleton bind groups" in p.read_text(encoding="utf-8")
        ]
        self.assertEqual(production_hits, [])

    def test_dead_end_envelope_gates_never_refuse(self) -> None:
        retired = [
            "envelope dead-end body is outside the producer scope",
            "envelope dead-end external is outside the producer scope",
            "dead-end body is outside the producer scope",
            "dead-end external is outside the producer scope",
        ]
        hits = []
        for path in (ROOT / "native-hs").rglob("*.hs"):
            text = path.read_text(encoding="utf-8")
            for marker in retired:
                if marker in text:
                    hits.append(f"{path}: {marker}")
        self.assertEqual(hits, [], f"regression: retired dead-end gates present:\n{hits}")

    def test_multi_bind_group_passes_producer_admission(self) -> None:
        require_driver(self)
        code, stdout, stderr = run_jvm_probe("evenodd", EVEN_ODD_SOURCE)
        out = combined((code, stdout, stderr))
        # The mutually recursive pair arrives in one multi-bind group:
        # before the fix this refused at admission; now it sails past
        # every admission gate and only the (out-of-scope) nested-case
        # skeleton lane declines it, fail-closed with a diagnostic.
        self.assertNotIn("singleton bind groups", out)
        self.assertNotIn("outside the producer scope: envelope", out)
        self.assertNotEqual(code, 0)
        self.assertIn("nested case is outside the producer scope", out)

    def test_dead_end_external_passes_envelope_admission(self) -> None:
        require_driver(self)
        code, stdout, stderr = run_jvm_probe("errorcall", ERROR_CALL_SOURCE)
        out = combined((code, stdout, stderr))
        # The 'error' call is a dead-end external: before the fix the
        # envelope refused it outright; now admission succeeds and only
        # a later (out-of-scope) pair-bridge lane declines this shape.
        self.assertNotIn("dead-end external", out)
        self.assertNotIn("dead-end body", out)
        self.assertNotEqual(code, 0)
        self.assertIn("pair bridge", out)

    def test_envelope_and_static_import_checks_green(self) -> None:
        for binary in (ENVELOPE_CHECK, STATIC_IMPORT_CHECK):
            with self.subTest(binary=binary.name):
                if not binary.is_file():
                    self.skipTest(f"{binary.name} not built: check unrunnable here")
                code, stdout, stderr = R.run_child([str(binary)], RUN_TIMEOUT_S)
                self.assertEqual(code, 0, f"regression: {binary.name} failed:\n{stderr}")


class ExtendedCorpusPositiveTests(unittest.TestCase):
    """Positive (+) leg: valid corpus inputs work, live where built."""

    @classmethod
    def setUpClass(cls) -> None:
        ghc = Path(R.DEFAULT_GHC)
        if not ghc.is_file():
            raise unittest.SkipTest(f"pinned native oracle not installed: {ghc}")
        cls._tmp = tempfile.TemporaryDirectory(prefix="tier5-extcorpus-pos-")
        out = Path(cls._tmp.name) / "out"
        out.mkdir()
        cls._exe: dict[str, Path] = {}
        cls._bench: dict[str, dict] = {}
        for fid in ENVELOPE_PROBE_FAMILIES:
            family, bench = family_and_bench(fid)
            cls._exe[fid] = R.compile_family(ghc, family, bench, out, RUN_TIMEOUT_S)
            cls._bench[fid] = bench

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_manifest_lists_full_extended_corpus(self) -> None:
        manifest = R.load_tier5_manifest()
        self.assertEqual(R.validate_tier5_manifest(manifest), [])
        runnable = [(f, b) for f, b in R.runnable_families(manifest) if b is not None]
        self.assertEqual(len(runnable), 14)
        by_id = {f["id"]: f for f, _ in runnable}
        for fid in ENVELOPE_PROBE_FAMILIES:
            self.assertEqual(by_id[fid]["layer"], 1)

    def test_graph_variants_exit_zero_with_checksum_natively(self) -> None:
        for variant in self._bench["graph-shortest-path"]["variants"]:
            with self.subTest(variant=variant):
                argv = R.smoke_argv(
                    self._exe["graph-shortest-path"],
                    self._bench["graph-shortest-path"],
                    variant,
                    ENVELOPE_CANARY_SEED,
                )
                code, stdout, stderr = R.run_child(argv, RUN_TIMEOUT_S)
                self.assertEqual(code, 0, f"positive: native {variant} failed:\n{stderr}")
                self.assertGreaterEqual(R.validate_smoke_output(stdout), 0)

    def test_native_same_seed_rerun_is_byte_identical(self) -> None:
        argv = R.smoke_argv(
            self._exe["graph-shortest-path"],
            self._bench["graph-shortest-path"],
            self._bench["graph-shortest-path"]["variants"][0],
            ENVELOPE_CANARY_SEED,
        )
        _, first, _ = R.run_child(argv, RUN_TIMEOUT_S)
        _, second, _ = R.run_child(argv, RUN_TIMEOUT_S)
        self.assertEqual(first, second)

    def test_jvm_driver_compiles_supported_shape_live(self) -> None:
        require_driver(self)
        with tempfile.TemporaryDirectory(prefix="tier5-extcorpus-hello-") as tmp:
            src = Path(tmp) / "Main.hs"
            src.write_text(HELLO_SHAPE_SOURCE, encoding="utf-8")
            jar = Path(tmp) / "hello.jar"
            code, _, stderr = R.run_child(
                [str(DRIVER), "-O1", f"-i{tmp}", str(src), "-o", str(jar)],
                RUN_TIMEOUT_S,
                cwd=Path(tmp),
            )
            self.assertEqual(code, 0, f"positive: JVM compile failed:\n{stderr}")
            self.assertTrue(jar.is_file())

    def test_ast_variants_exit_zero_natively(self) -> None:
        for variant in self._bench["incremental-ast-transform"]["variants"]:
            with self.subTest(variant=variant):
                argv = R.smoke_argv(
                    self._exe["incremental-ast-transform"],
                    self._bench["incremental-ast-transform"],
                    variant,
                    ENVELOPE_CANARY_SEED,
                )
                code, stdout, stderr = R.run_child(argv, RUN_TIMEOUT_S)
                self.assertEqual(code, 0, f"positive: native {variant} failed:\n{stderr}")
                R.validate_smoke_output(stdout)


class ScopeBoundaryNegativeTests(unittest.TestCase):
    """Negative (-) leg: out-of-contract inputs fail closed, loudly."""

    def test_nested_case_worker_refuses_fail_closed(self) -> None:
        require_driver(self)
        code, stdout, stderr = run_jvm_probe("evenodd", EVEN_ODD_SOURCE)
        self.assertNotEqual(code, 0, "negative: nested worker must not silently pass")
        self.assertIn(
            "nested case is outside the producer scope",
            combined((code, stdout, stderr)),
        )

    def test_malformed_jstg_input_refused(self) -> None:
        require_driver(self)
        with tempfile.TemporaryDirectory(prefix="tier5-extcorpus-bad-") as tmp:
            bad = Path(tmp) / "bad.jstg.json"
            bad.write_text("{not valid jstg", encoding="utf-8")
            code, _, _ = R.run_child(
                [str(DRIVER), "-O1", str(bad), "-o", str(Path(tmp) / "x.jar")],
                RUN_TIMEOUT_S,
                cwd=Path(tmp),
            )
            self.assertNotEqual(code, 0, "negative: malformed JSTG must not compile")

    def test_ast_node_bound_refuses_fail_closed(self) -> None:
        require_driver(self)
        family = {"id": "text-utf8-pipeline", "path": "layer1/text-utf8-pipeline"}
        _, bench = family_and_bench("text-utf8-pipeline")
        with tempfile.TemporaryDirectory(prefix="tier5-extcorpus-bound-") as tmp:
            jar = Path(tmp) / "x.jar"
            argv = R.jvm_compile_argv(
                DRIVER, family, jar, bench, R.JVM_FLAVOR_NATIVE_CLI
            )
            code, stdout, stderr = R.run_child(argv, RUN_TIMEOUT_S, cwd=Path(tmp))
            self.assertNotEqual(code, 0, "negative: oversize input must not compile")
            self.assertIn("node bound", combined((code, stdout, stderr)))

    def test_unknown_family_is_usage_error(self) -> None:
        manifest = R.load_tier5_manifest()
        with self.assertRaises(R.UsageError):
            R.select_families(manifest, "all", ["no-such-tier5-family"])

    def test_stripped_checksum_never_validates(self) -> None:
        with self.assertRaises(ValueError):
            R.validate_smoke_output("11 42\nno checksum here\n")


if __name__ == "__main__":
    unittest.main()
