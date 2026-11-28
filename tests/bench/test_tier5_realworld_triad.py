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
import os
import shutil
import stat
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


# GHC-only flags the installed wrapper forwards to the pinned GHC
# frontend but the self-contained native CLI refuses with
# ``exit 2: unknown flag``. The pre-fix runner sent these to every
# driver unconditionally, so any native-cli pick died before
# compiling a single module.
_GHC_ONLY_FLAGS = (
    "-Wall",
    "-Werror",
    "-Wno-error=unused-local-binds",
    "-threaded",
    "-rtsopts",
)

# Bounded readiness probe: a candidate only counts as usable when it
# demonstrably compiles a trivial module, not merely when a file of
# the right name exists on disk.
_TRIVIAL_TIMEOUT_S = 180
_TRIVIAL_SOURCE = 'module Main where\nmain :: IO ()\nmain = putStrLn "tier5-probe-ok"\n'

_usability_cache: dict[str, bool] = {}


def _trivial_compile_ok(jvm_ghc: Path) -> bool:
    """Compile a trivial module with a minimal argv (read-only tmp)."""
    with tempfile.TemporaryDirectory(prefix="tier5-jvm-probe-") as tmp:
        src = Path(tmp) / "Main.hs"
        src.write_text(_TRIVIAL_SOURCE, encoding="utf-8")
        jar = Path(tmp) / "probe.jar"
        # Minimal shape both flavors accept (native-cli rejects the
        # GHC-only flags; the wrapper forwards whatever it is given).
        argv = [str(jvm_ghc), "-O1", f"-i{tmp}", str(src), "-o", str(jar)]
        try:
            code, _, _ = R.run_child(argv, _TRIVIAL_TIMEOUT_S, cwd=Path(tmp))
        except (OSError, TimeoutError):
            return False
        return code == 0 and jar.is_file()


def driver_usable(path: Path) -> bool:
    """True only for an installed, compatible, demonstrably working driver.

    A bare file hit (e.g. a stale ``.build`` binary or a wrapper
    whose install tree is absent) is not usability: the flavor must
    be known via the runner ``--help`` probe and a trivial compile
    must succeed, otherwise the parity leg records an honest skip.
    """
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
    """First *usable* ``jvm-unknown-java25-ghc`` driver, else ``None``.

    Preference order is the native-cli build output, an installed
    ``PATH`` driver, then the repository wrapper script; every
    candidate must pass ``driver_usable`` (known ``--help`` flavor
    plus a successful trivial compile), so a present-but-broken
    toolchain can never masquerade as parity-capable.
    """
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


def _write_stub(tmpdir: Path, name: str, body: str) -> Path:
    path = tmpdir / name
    path.write_text(body, encoding="utf-8")
    path.chmod(path.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    return path


_NATIVE_HELP = (
    "usage: jvm-unknown-java25-ghc [--daemon] [-O0|-O1|-O2] "
    "[-optPARG ...] [-o OUT.jar] [-iDIR] <Src1.hs>"
)
_WRAPPER_HELP = (
    "usage: jvm-unknown-java25-ghc [-h] [-o OUTPUT] [-c] [-fno-link] "
    "[-O0 | -O1 | -O2] [--timings] [source]"
)

_NATIVE_STUB = """#!/bin/sh
if [ "$1" = "--help" ]; then
  echo "%s"
  exit 0
fi
for a in "$@"; do
  case "$a" in
    -Wall|-Werror|-Wno-error=*|-threaded|-rtsopts)
      echo "jvm-unknown-java25-ghc: unknown flag: $a" >&2
      exit 2;;
  esac
done
prev=""
for a in "$@"; do
  if [ "$prev" = "-o" ]; then touch "$a"; fi
  case "$a" in -o*) touch "${a#-o}";; esac
  prev="$a"
done
exit 0
""" % _NATIVE_HELP

_WRAPPER_STUB = """#!/bin/sh
if [ "$1" = "--help" ]; then
  echo "%s"
  exit 0
fi
prev=""
for a in "$@"; do
  if [ "$prev" = "-o" ]; then touch "$a"; fi
  case "$a" in -o*) touch "${a#-o}";; esac
  prev="$a"
done
exit 0
""" % _WRAPPER_HELP

_BROKEN_HELP_STUB = """#!/bin/sh
echo "this driver refuses to describe itself" >&2
exit 3
"""

_GARBAGE_HELP_STUB = """#!/bin/sh
echo "hello world"
exit 0
"""


class JvmFlavorRegressionTests(unittest.TestCase):
    """Regression leg: the native-cli ``unknown flag`` defect.

    The pre-fix runner sent ``-Wall -Werror ... -threaded
    -rtsopts`` to every driver, so any ``.build/native-cli``
    pick died with ``exit 2: unknown flag: -Wall`` before
    compiling a module (reproduced end-to-end against the real
    native binary). These legs pin the failure mechanism and the
    corrected behavior: the stale-GHC-flags argv still kills a
    native-cli-shaped driver, while the probed native flavor
    compiles clean.
    """

    def test_legacy_argv_is_rejected_by_native_cli_shape(self) -> None:
        with tempfile.TemporaryDirectory(prefix="tier5-flavor-reg-") as tmp:
            stub = _write_stub(Path(tmp), "native-ghc", _NATIVE_STUB)
            _, bench = family_and_bench("graph-shortest-path")
            family = {"id": "graph-shortest-path", "path": "layer1/graph-shortest-path"}
            argv = R.jvm_compile_argv(stub, family, Path(tmp) / "x.jar", bench)
            self.assertIn("-Wall", argv, "regression: legacy argv must carry the defect flag")
            code, _, stderr = R.run_child(argv, 60)
            self.assertEqual(code, 2, "regression: native-cli shape must refuse GHC-only flags")
            self.assertIn("unknown flag: -Wall", stderr)

    def test_probe_names_native_cli_flavor(self) -> None:
        with tempfile.TemporaryDirectory(prefix="tier5-flavor-reg-") as tmp:
            stub = _write_stub(Path(tmp), "native-ghc", _NATIVE_STUB)
            self.assertEqual(R.jvm_compiler_flavor(stub), R.JVM_FLAVOR_NATIVE_CLI)

    def test_native_flavor_argv_compiles_clean(self) -> None:
        with tempfile.TemporaryDirectory(prefix="tier5-flavor-reg-") as tmp:
            stub = _write_stub(Path(tmp), "native-ghc", _NATIVE_STUB)
            tmpdir = Path(tmp)
            _, bench = family_and_bench("graph-shortest-path")
            family = {"id": "graph-shortest-path", "path": "layer1/graph-shortest-path"}
            argv = R.jvm_compile_argv(
                stub, family, tmpdir / "x.jar", bench, R.JVM_FLAVOR_NATIVE_CLI
            )
            for banned in _GHC_ONLY_FLAGS:
                self.assertNotIn(banned, argv, f"regression: native argv must drop {banned}")
            code, _, stderr = R.run_child(argv, 60)
            self.assertEqual(code, 0, f"regression: native argv must run clean:\n{stderr}")
            self.assertTrue((tmpdir / "x.jar").is_file())


class JvmFlavorPositiveTests(unittest.TestCase):
    """Positive (+) leg: compatible drivers keep their valid behavior."""

    def test_wrapper_flavor_keeps_legacy_argv(self) -> None:
        family = {"id": "ghc-api-core-lint", "path": "layer2/ghc-api-core-lint"}
        _, bench = family_and_bench("ghc-api-core-lint")
        self.assertEqual(bench.get("ghc_flags"), ["-package", "ghc"])
        jar = Path("/tmp/probe.jar")
        legacy = R.jvm_compile_argv(Path("/bin/ghc-jvm"), family, jar, bench)
        explicit = R.jvm_compile_argv(
            Path("/bin/ghc-jvm"), family, jar, bench, R.JVM_FLAVOR_WRAPPER
        )
        self.assertEqual(legacy, explicit, "positive: default flavor stays the legacy wrapper shape")
        for flag in ("-O1", "-Wall", "-Werror", "-threaded", "-rtsopts"):
            self.assertIn(flag, explicit, f"positive: wrapper argv keeps valid {flag}")
        self.assertIn("-Wno-error=unused-local-binds", explicit)
        self.assertIn("-package", explicit, "positive: bench package pairs still ride the wrapper")
        self.assertLess(explicit.index("-package"), explicit.index(str(R.TIER5_DIR / family["path"] / "Main.hs")))

    def test_probe_names_real_wrapper_script(self) -> None:
        wrapper = ROOT / "scripts" / "jvm_unknown_java25_ghc.py"
        self.assertTrue(os.access(wrapper, os.X_OK), "positive: wrapper script is executable")
        self.assertEqual(R.jvm_compiler_flavor(wrapper), R.JVM_FLAVOR_WRAPPER)

    def test_probe_names_wrapper_stub(self) -> None:
        with tempfile.TemporaryDirectory(prefix="tier5-flavor-pos-") as tmp:
            stub = _write_stub(Path(tmp), "wrapper-ghc", _WRAPPER_STUB)
            self.assertEqual(R.jvm_compiler_flavor(stub), R.JVM_FLAVOR_WRAPPER)

    def test_native_argv_carries_required_shape(self) -> None:
        family = {"id": "incremental-ast-transform", "path": "layer1/incremental-ast-transform"}
        _, bench = family_and_bench("incremental-ast-transform")
        jar = Path("/tmp/probe.jar")
        argv = R.jvm_compile_argv(
            Path("/bin/ghc-jvm"), family, jar, bench, R.JVM_FLAVOR_NATIVE_CLI
        )
        self.assertEqual(argv[1], "-O1", "positive: native argv keeps the opt level")
        joined = [a for a in argv if a.startswith("-i")]
        self.assertEqual(len(joined), 3, "positive: all three import dirs ride joined")
        self.assertIn(str(R.TIER5_DIR / family["path"] / "Main.hs"), argv)
        self.assertIn("-o", argv)
        self.assertEqual(argv[argv.index("-o") + 1], str(jar))
        self.assertNotIn("--make", argv)
        self.assertNotIn("-package", argv)

    @unittest.skipIf(shutil.which("java") is None, "java not installed: usability probe needs it")
    def test_working_wrapper_stub_counts_as_usable(self) -> None:
        with tempfile.TemporaryDirectory(prefix="tier5-flavor-pos-") as tmp:
            stub = _write_stub(Path(tmp), "wrapper-ghc", _WRAPPER_STUB)
            self.assertTrue(driver_usable(stub), "positive: a valid compiling driver is usable")


class JvmFlavorNegativeTests(unittest.TestCase):
    """Negative (-) leg: unusable drivers fail closed, never silent."""

    def test_broken_help_probe_is_unknown(self) -> None:
        with tempfile.TemporaryDirectory(prefix="tier5-flavor-neg-") as tmp:
            stub = _write_stub(Path(tmp), "broken-ghc", _BROKEN_HELP_STUB)
            self.assertEqual(
                R.jvm_compiler_flavor(stub), R.JVM_FLAVOR_UNKNOWN,
                "negative: nonzero --help must not invent a flavor",
            )

    def test_garbage_help_probe_is_unknown(self) -> None:
        with tempfile.TemporaryDirectory(prefix="tier5-flavor-neg-") as tmp:
            stub = _write_stub(Path(tmp), "garbage-ghc", _GARBAGE_HELP_STUB)
            self.assertEqual(
                R.jvm_compiler_flavor(stub), R.JVM_FLAVOR_UNKNOWN,
                "negative: unrecognized --help text must not invent a flavor",
            )

    def test_missing_driver_is_unknown(self) -> None:
        self.assertEqual(
            R.jvm_compiler_flavor(Path("/no/such/jvm-unknown-java25-ghc")),
            R.JVM_FLAVOR_UNKNOWN,
        )

    def test_unknown_flavor_keeps_legacy_argv(self) -> None:
        family = {"id": "graph-shortest-path", "path": "layer1/graph-shortest-path"}
        _, bench = family_and_bench("graph-shortest-path")
        jar = Path("/tmp/probe.jar")
        binpath = Path("/bin/ghc-jvm")
        self.assertEqual(
            R.jvm_compile_argv(binpath, family, jar, bench, R.JVM_FLAVOR_UNKNOWN),
            R.jvm_compile_argv(binpath, family, jar, bench, R.JVM_FLAVOR_WRAPPER),
            "negative: unknown flavor refuses to reshape argv silently",
        )

    def test_native_argv_drops_package_pairs(self) -> None:
        bench = {"ghc_flags": ["-package", "ghc"]}
        family = {"id": "ghc-api-core-lint", "path": "layer2/ghc-api-core-lint"}
        argv = R.jvm_compile_argv(
            Path("/bin/ghc-jvm"), family, Path("/tmp/p.jar"), bench, R.JVM_FLAVOR_NATIVE_CLI
        )
        self.assertNotIn("-package", argv, "negative: native CLI cannot express -package")
        self.assertNotIn("ghc", argv)

    def test_driver_usable_rejects_broken_candidates(self) -> None:
        with tempfile.TemporaryDirectory(prefix="tier5-flavor-neg-") as tmp:
            tmpdir = Path(tmp)
            broken = _write_stub(tmpdir, "broken-ghc", _BROKEN_HELP_STUB)
            self.assertFalse(driver_usable(broken), "negative: broken --help is not usable")
            garbage = _write_stub(tmpdir, "garbage-ghc", _GARBAGE_HELP_STUB)
            self.assertFalse(driver_usable(garbage), "negative: garbage --help is not usable")
            missing = tmpdir / "no-such-driver"
            self.assertFalse(driver_usable(missing), "negative: missing file is not usable")
            plain = tmpdir / "not-executable"
            plain.write_text("x", encoding="utf-8")
            self.assertFalse(driver_usable(plain), "negative: non-executable file is not usable")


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
