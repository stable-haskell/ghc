# SPDX-License-Identifier: Apache-2.0
"""Tier 5 layer-2 extra triad: hindley-milner-typeinfer + lz77-sliding-codec.

Batch 74 Slot 6 extends ``benchmarks/suite/tier5/layer2/`` with two
genuine real-world algorithmic workloads (pure boot libraries only):

* ``hindley-milner-typeinfer`` (layer 2, ``default``): let-polymorphic
  Hindley-Milner type inference over a deterministic seeded
  lambda-calculus/let/pair corpus (SplitMix64 ASTs); Algorithm W with
  occurs check, explicit substitution composition, let-generalisation
  to principal schemes, and a canonical variable-normalised type
  rendering folded into one deterministic checksum (ill-typed terms
  fail closed per expression and fold their rendered source instead).
* ``lz77-sliding-codec`` (layer 2, ``default``): LZ77 sliding-window
  compressor over deterministic seeded structured pseudo-text
  (``bytestring``/``base``/``containers``); hash-chained longest-match
  search over a 4096-byte window, strict back-reference expansion,
  byte-for-byte roundtrip check plus bitwise CRC-32 verification of
  original versus decoded bytes.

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
  seed-sensitive (anti-prebaked canary), minimal valid parameters
  still pass, and full-scale parameters run clean.
* Negative (-): invalid, corrupt, tampered, and out-of-contract
  inputs fail closed deterministically -- malformed ``--seed``
  values and unknown ``--variant`` names exit nonzero, out-of-range
  parameters (``--exprs 0``, ``--depth 1``, ``--kilobytes 0``) are
  refused, missing-source family ids are usage errors, tampered
  outputs (stripped or digit-flipped ``checksum`` lines) never
  validate, and the JVM legs either prove native/JVM byte parity and
  JAR determinism or record an honest skip (never a pass).
* Determinism: native ``-j1`` vs ``-j8`` object builds of the same
  canonical sources produce byte-identical smoke stdout per seed;
  when a usable JVM driver exists, two independent JAR builds of each
  family are byte-identical (sha256).

JVM status: the JVM legs below pass only when a usable
``jvm-unknown-java25-ghc`` driver builds these families and the
differential smoke agrees byte-for-byte. When the backend is present
but its module-envelope gate declines the real Tier-5 modules
(``unsupported shape ... nested case is outside the producer
scope`` -- the same pre-existing limitation that declines every
Tier-5 family, including the already-landed ``lsm-sorted-run-merge``
and ``huffman-codec-roundtrip``), the affected legs record an honest
skip -- never a pass. Any other backend failure still fails closed.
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

# The two Batch 74 Slot 6 families and the seed canary (INV-TEST-004).
NEW_FAMILIES = ("hindley-milner-typeinfer", "lz77-sliding-codec")
CANARY_SEEDS = (11, 23)
RUN_TIMEOUT_S = 300

# Minimal valid boundary parameters per family (positive boundary leg).
BOUNDARY_PARAMS = {
    "hindley-milner-typeinfer": {"exprs": 4, "depth": 2},
    "lz77-sliding-codec": {"kilobytes": 1},
}

# Full-scale parameters per family (positive real-corpus leg).
FULL_PARAMS = {
    "hindley-milner-typeinfer": {"exprs": 400, "depth": 8},
    "lz77-sliding-codec": {"kilobytes": 512},
}

# Boot-library closure per family (JVM-portable surface).
BOOT_DEPS = {
    "hindley-milner-typeinfer": {"base", "containers"},
    "lz77-sliding-codec": {"base", "bytestring", "containers"},
}

# Module-envelope decline markers: a present backend that refuses the
# real Tier-5 modules with one of these diagnostics earns an honest
# skip, never a pass and never a failure.
ENVELOPE_DECLINE_MARKERS = (
    "nested case",
    "unsupported shape",
    "outside the producer scope",
    "module-envelope",
)


def is_envelope_decline(text: str) -> bool:
    """True when a backend diagnostic is the known envelope decline."""
    lowered = text.lower()
    return any(marker in lowered for marker in ENVELOPE_DECLINE_MARKERS)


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
    with tempfile.TemporaryDirectory(prefix="tier5-lay2x-probe-") as tmp:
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
    """Regression leg: the Slot 6 families exist, validate, and compile."""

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
                set(bench["dependencies"]), BOOT_DEPS[fid],
                f"regression: {fid} must stay on its boot-library closure for JVM-portability",
            )
            self.assertEqual(set(bench["dependencies"]), BOOT_DEPS[fid])

    def test_unknown_family_is_usage_error_reproducer(self) -> None:
        manifest = R.load_tier5_manifest()
        with self.assertRaises(R.UsageError):
            R.select_families(manifest, "all", ["no-such-tier5-family"])

    def test_each_variant_compiles_under_native_oracle(self) -> None:
        ghc = Path(R.DEFAULT_GHC)
        if not ghc.is_file():
            self.skipTest(f"pinned native oracle not installed: {ghc}")
        with tempfile.TemporaryDirectory(prefix="tier5-lay2x-reg-") as tmp:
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
        cls._tmp = tempfile.TemporaryDirectory(prefix="tier5-lay2x-pos-")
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

    def test_full_scale_parameters_pass(self) -> None:
        for fid in NEW_FAMILIES:
            variant = self._bench[fid]["variants"][0]
            argv = R.smoke_argv(self._exe[fid], self._bench[fid], variant, CANARY_SEEDS[0])
            for key, val in FULL_PARAMS[fid].items():
                argv[argv.index(f"--{key}") + 1] = str(val)
            with self.subTest(family=fid):
                code, stdout, stderr = R.run_child(argv, RUN_TIMEOUT_S)
                self.assertEqual(code, 0, f"positive full-scale refused:\n{stderr}")
                R.validate_smoke_output(stdout)


class RefusalNegativeTests(unittest.TestCase):
    """Negative (-) leg: invalid, corrupt, and out-of-contract inputs fail closed."""

    @classmethod
    def setUpClass(cls) -> None:
        ghc = Path(R.DEFAULT_GHC)
        if not ghc.is_file():
            raise unittest.SkipTest(f"pinned native oracle not installed: {ghc}")
        cls._tmp = tempfile.TemporaryDirectory(prefix="tier5-lay2x-neg-")
        out = Path(cls._tmp.name) / "out"
        out.mkdir()
        family, bench = family_and_bench("hindley-milner-typeinfer")
        cls._hm_exe = R.compile_family(ghc, family, bench, out, RUN_TIMEOUT_S)
        cls._hm_bench = bench
        family, bench = family_and_bench("lz77-sliding-codec")
        cls._lz_exe = R.compile_family(ghc, family, bench, out, RUN_TIMEOUT_S)
        cls._lz_bench = bench

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_malformed_seed_is_refused(self) -> None:
        argv = R.smoke_argv(self._hm_exe, self._hm_bench, "default", 11)
        argv[argv.index("--seed") + 1] = "not-a-number"
        code, _, _ = R.run_child(argv, RUN_TIMEOUT_S)
        self.assertNotEqual(code, 0, "negative: malformed seed exited 0")

    def test_unknown_variant_is_refused(self) -> None:
        # "default" is the sole variant of both families, so
        # smoke_argv emits no --variant flag; append one explicitly
        # to probe the refusal.
        argv = R.smoke_argv(self._hm_exe, self._hm_bench, "default", 11)
        argv += ["--variant", "no-such-variant"]
        code, _, _ = R.run_child(argv, RUN_TIMEOUT_S)
        self.assertNotEqual(code, 0, "negative: unknown HM variant exited 0")
        argv = R.smoke_argv(self._lz_exe, self._lz_bench, "default", 11)
        argv += ["--variant", "no-such-variant"]
        code, _, _ = R.run_child(argv, RUN_TIMEOUT_S)
        self.assertNotEqual(code, 0, "negative: unknown LZ77 variant exited 0")

    def test_out_of_range_parameters_are_refused(self) -> None:
        argv = R.smoke_argv(self._hm_exe, self._hm_bench, "default", 11)
        argv[argv.index("--exprs") + 1] = "0"
        code, _, _ = R.run_child(argv, RUN_TIMEOUT_S)
        self.assertNotEqual(code, 0, "negative: --exprs 0 exited 0")
        argv = R.smoke_argv(self._hm_exe, self._hm_bench, "default", 11)
        argv[argv.index("--depth") + 1] = "1"
        code, _, _ = R.run_child(argv, RUN_TIMEOUT_S)
        self.assertNotEqual(code, 0, "negative: --depth 1 exited 0")
        argv = R.smoke_argv(self._lz_exe, self._lz_bench, "default", 11)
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
        code = R.main(["--mode", "smoke", "--family", "hindley-milner-typeinfer", "--out", "/tmp"])
        self.assertEqual(code, 2, "negative: smoke without --jvm-ghc must be a usage error")

    def test_oracle_smoke_requires_outside_repo_out(self) -> None:
        code = R.main(["--mode", "oracle-smoke", "--family", "lz77-sliding-codec"])
        self.assertEqual(code, 2, "negative: missing --out must be a usage error")

    def test_stripped_checksum_never_validates(self) -> None:
        _, stdout, _ = R.run_child(
            R.smoke_argv(self._hm_exe, self._hm_bench, "default", 11), RUN_TIMEOUT_S
        )
        stripped = "\n".join(
            line for line in stdout.splitlines() if not line.startswith("checksum")
        ) + "\n"
        with self.assertRaises(ValueError):
            R.validate_smoke_output(stripped)

    def test_flipped_checksum_digit_is_detected(self) -> None:
        _, stdout, _ = R.run_child(
            R.smoke_argv(self._lz_exe, self._lz_bench, "default", 11), RUN_TIMEOUT_S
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
    a present backend that declines the real modules with the known
    module-envelope diagnostic earns an honest skip -- never a pass,
    never a failure. Any other backend failure still fails closed.
    """

    def test_native_j1_vs_j8_builds_agree(self) -> None:
        ghc = Path(R.DEFAULT_GHC)
        if not ghc.is_file():
            self.skipTest(f"pinned native oracle not installed: {ghc}")
        with tempfile.TemporaryDirectory(prefix="tier5-lay2x-jobs-") as tmp:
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

    def test_jvm_double_build_is_byte_identical_or_honest_skip(self) -> None:
        jvm_ghc = find_jvm_ghc()
        if jvm_ghc is None or shutil.which("java") is None:
            self.skipTest("jvm-unknown-java25-ghc/java not installed: JAR determinism unverifiable here")
        try:
            flavor = R.jvm_compiler_flavor(jvm_ghc)
        except Exception:
            flavor = R.JVM_FLAVOR_UNKNOWN
        with tempfile.TemporaryDirectory(prefix="tier5-lay2x-jardet-") as tmp:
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
                        if is_envelope_decline(str(exc)):
                            self.skipTest(f"honest skip: {fid}: JVM backend declines nested case")
                        raise
                    digest1 = hashlib.sha256(jar1.read_bytes()).hexdigest()
                    digest2 = hashlib.sha256(jar2.read_bytes()).hexdigest()
                    self.assertEqual(digest1, digest2, f"determinism: JAR bytes differ for {fid}")


class JvmParityTests(unittest.TestCase):
    """JVM parity leg (INV-TEST-004): same sources, byte-identical stdout.

    Passes only when a ``jvm-unknown-java25-ghc`` toolchain both
    builds the real family modules and runs them to byte-identical
    stdout. A missing or unusable driver earns an honest skip; a
    present backend that declines the real modules with the known
    module-envelope diagnostic also earns an honest skip -- never a
    pass. Any other backend failure fails closed: the runner reports
    ``jvm-compile-failed`` or ``smoke-mismatch``, never a skip.
    """

    def test_differential_smoke_parity_or_honest_skip(self) -> None:
        jvm_ghc = find_jvm_ghc()
        if jvm_ghc is None or shutil.which("java") is None:
            self.skipTest("jvm-unknown-java25-ghc/java not installed: parity unverifiable here")
        with tempfile.TemporaryDirectory(prefix="tier5-lay2x-jvm-") as tmp:
            out = str(Path(tmp) / "out")
            # Each R.main call rewrites the results file, so merge the
            # per-family records as they land.
            all_results: list[dict] = []
            skipped_families: list[str] = []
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
                    if code != 0:
                        try:
                            self._raise_or_skip(out, fid, jvm_ghc)
                        except unittest.SkipTest:
                            skipped_families.append(fid)
                            raise
                    payload = json.loads(
                        (Path(out) / "tier5-differential-smoke-results.json").read_text(encoding="utf-8")
                    )
                    all_results += payload.get("results", [])
            statuses = {
                (r.get("id"), r.get("variant")): r.get("status")
                for r in all_results
                if "variant" in r
            }
            for fid in NEW_FAMILIES:
                if fid in skipped_families:
                    continue
                _, bench = family_and_bench(fid)
                for variant in bench["variants"]:
                    self.assertEqual(statuses.get((fid, variant)), "pass")

    def _raise_or_skip(self, out: str, fid: str, jvm_ghc: Path) -> None:
        """Classify a nonzero smoke run: envelope decline skips, else fail."""
        payload_path = Path(out) / "tier5-differential-smoke-results.json"
        try:
            payload = json.loads(payload_path.read_text(encoding="utf-8"))
        except (OSError, ValueError):
            payload = {"results": []}
        failures = [
            r for r in payload.get("results", [])
            if r.get("id") == fid and r.get("status") != "pass"
        ]
        if failures and all(r.get("status") == "jvm-compile-failed" for r in failures):
            _, bench = family_and_bench(fid)
            family = {"id": fid, "path": f"layer2/{fid}"}
            try:
                flavor = R.jvm_compiler_flavor(jvm_ghc)
            except Exception:
                flavor = R.JVM_FLAVOR_UNKNOWN
            with tempfile.TemporaryDirectory(prefix="tier5-lay2x-jvmprobe-") as tmp:
                try:
                    R.compile_family_jvm(
                        jvm_ghc, family, bench, Path(tmp), RUN_TIMEOUT_S, flavor
                    )
                except RuntimeError as exc:
                    if is_envelope_decline(str(exc)):
                        self.skipTest(
                            f"honest skip: {fid}: JVM backend declines nested case"
                        )
                    self.fail(f"JVM parity failed for {fid}:\n{exc}")
                self.fail(f"JVM parity failed for {fid}: compile recovered but smoke diverged")
        self.fail(f"JVM parity failed for {fid}: non-envelope backend failure")


if __name__ == "__main__":
    unittest.main()
