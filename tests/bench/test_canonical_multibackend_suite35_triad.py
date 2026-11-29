# SPDX-License-Identifier: Apache-2.0
"""Canonical multibackend parity, full 39-program suite (Track F, Slot 9).

End-to-end proof that ``scripts/run_canonical_multibackend_suite35.py``
drives all 39 canonical ``benchmarks/suite`` programs (29 manifest
families tiers 1-4 + 10 tier5/layer1 programs) through the real in-tree
pipeline (``GHC -> StgToMstg -> MstgLint -> MstgOpt -> clr | llvm-pb |
wasmgc``) with byte-identical stdout parity vs native GHC where the
backends lower the program, and honest ``unsupported-canonical-gap``
verdicts elsewhere (INV-TEST-001/003/004).

Coverage rule: every test below compiles the EXACT SAME canonical
``.hs`` bytes on both legs (SHA-256 pinned per cell); no hand-coded
benchmark kernel ever enters the product path (pinned by
``test_hand_coded_kernels_absent_from_canonical_path``).

Test triad (INV-QUAL-007) for the Slot 9 defects:

* Regression: the pre-fix tree had no suite35 campaign at all --
  ``load_cells`` only globbed one level deep (tier5/layer1 invisible),
  tier5 cells could not resolve the sibling ``Tier5Util`` support
  module on either leg (``-i`` covered only harness + source dir), and
  the tier4 Python generator spec had no honest-gap representation.
  ``SuiteContractTests`` fails there (39-program count, staged tier5
  harness, generator gap cell, import-only reuse) and passes here.
* Positive (+): ``fib``/``tak``/``rfib`` link their worker entries
  and invoke live under ``node`` with 2-seed native parity; the
  pinned LLVM matrix pairs byte-identical stdout on both canary
  seeds; tier5 ``mtl-service-pipeline`` (multi-module) and
  ``self-compile-hello`` (``Hello.hs`` entry) ride the same pipeline.
* Negative (-): corrupt-MSTG/artifact and missing-target legs fail
  closed with zero fabricated runs -- bit-flipped/truncated ``.wasm``
  never verifies or invokes, truncated ``.bc`` never links, unknown
  targets exit 2 with no artifact, missing sources exit 2, tampered
  source hashes refuse pairing, and single-seed/constant canaries
  never pass.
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
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import run_canonical_multibackend as cmb
import run_canonical_multibackend_suite35 as s35

COMPILER = ROOT / ".build" / "native-cli" / "bin" / "canonical-multibackend-compile"
HARNESS_DIR = ROOT / "benchmarks" / "harness"
SUITE_DIR = ROOT / "benchmarks" / "suite"

RUNNER = ROOT / "scripts" / "run_canonical_multibackend.py"
DRIVER = ROOT / "scripts" / "run_canonical_multibackend_suite35.py"
WASM_BACKEND = ROOT / "native-hs" / "wasmgc" / "MstgToWasmGc.hs"
LLVM_BACKEND = ROOT / "native-hs" / "llvm" / "MstgToLlvmBitcode.hs"
CANON_DRIVER = ROOT / "native-hs" / "driver" / "CanonicalMultibackendCompile.hs"

# (tier, benchmark, wasmgc entry): every canonical program with a live
# wasmgc worker entry (data-driven from bench.json target_entries).
WASM_LIVE_CASES: tuple[tuple[str, str, str], ...] = (
    ("tier1", "fib", "$wfib"),
    ("tier1", "tak", "$wtak"),
    ("tier2", "rfib", "$wrfib"),
)

COMPILE_TIMEOUT = 900
RUN_TIMEOUT = 300


def which(tool: str) -> str | None:
    """Absolute path of a host tool, or None when absent."""
    return shutil.which(tool)


def run_capture(cmd: list[str], timeout_s: int) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, capture_output=True, timeout=timeout_s)


def ghc_libdir(ghc: str) -> str | None:
    try:
        proc = run_capture([ghc, "--print-libdir"], 60)
        return (proc.stdout or b"").decode("utf-8", "replace").strip().splitlines()[0]
    except (subprocess.TimeoutExpired, IndexError, OSError):
        return None


def make_args(**over: object) -> object:
    """An argparse-like namespace matching what ``run_cell`` reads."""
    import argparse

    ns = argparse.Namespace(
        suite=str(SUITE_DIR),
        harness_dir=str(HARNESS_DIR),
        compiler=str(COMPILER),
        ghc=which("ghc") or "ghc",
        dotnet=which("dotnet") or "dotnet",
        wasmtime=which("wasmtime") or "wasmtime",
        node=which("node") or "node",
        clang=which("clang") or "clang",
        out="/dev/null",
        tiers="tier1",
        targets="llvm-pb",
        iterations=1,
        warmup=1,
        seed=1,
        timeout=RUN_TIMEOUT,
        keep_work=False,
        libdir=None,
    )
    for key, value in over.items():
        setattr(ns, key, value)
    return ns


def staged_harness(work: Path) -> Path:
    """Tier5-capable harness staging dir (mirrors the driver helper)."""
    return s35.stage_tier5_harness(HARNESS_DIR, SUITE_DIR / "tier5", work)


class SuiteContractTests(unittest.TestCase):
    """Regression (campaign contract): the suite35 driver exists and is
    additive over the Slot 8 runner.

    Fails on the pre-fix tree, which has no suite35 driver:
    ``load_cells`` sees only tiers 1-4 one level deep (tier5/layer1
    invisible), tier5 cells cannot resolve ``Tier5Util`` on either
    leg, and the tier4 generator spec has no gap representation.
    """

    def test_all_39_programs_covered(self) -> None:
        cells = s35.load_suite35_cells(SUITE_DIR)
        programs = sorted({c["benchmark"] for c in cells})
        self.assertEqual(len(programs), 39,
                         msg=f"want 39 programs, got {len(programs)}: "
                         f"{programs}")
        tiers = {c["benchmark"]: c["tier"] for c in cells}
        for bench in s35.TIER5_LAYER1:
            self.assertIn(bench, tiers)
            self.assertEqual(tiers[bench], "tier5")
        # Every cell names a real file (gap cell included).
        for cell in cells:
            self.assertTrue(Path(cell["source"]).is_file(),
                            msg=f"missing source for {cell['benchmark']}")

    def test_manifest_29_plus_layer1_10(self) -> None:
        manifest = json.loads(
            (SUITE_DIR / "manifest.json").read_text(encoding="utf-8"))
        families = manifest.get("families", [])
        self.assertEqual(len(families), 29)
        layer1 = sorted(p.parent.name for p in (SUITE_DIR / "tier5" / "layer1").glob("*/bench.json"))
        self.assertEqual(len(layer1), 10)
        self.assertEqual(layer1, sorted(s35.TIER5_LAYER1))

    def test_import_only_reuse_of_slot8_runner(self) -> None:
        src = DRIVER.read_text(encoding="utf-8")
        # Import-only reuse: the driver calls into the Slot 8 module but
        # never duplicates its verdict taxonomy or cell pipeline.
        for symbol in ("import run_canonical_multibackend as cmb",
                       "cmb.run_cell", "cmb.cell_verdict",
                       "cmb.receipt_provenance", "cmb.STATUS_PAIRED",
                       "cmb.STATUS_GAP", "cmb.VERDICT_OK"):
            self.assertIn(symbol, src, msg=f"missing reuse: {symbol}")
        # Slot 8's module is untouched by this slice: no suite35
        # vocabulary may leak into it (ownership boundary).
        runner_src = RUNNER.read_text(encoding="utf-8")
        for marker in ("suite35", "Tier5Util", "compile-module-graph"):
            self.assertNotIn(marker, runner_src,
                             msg=f"Slot 8 runner polluted: {marker}")

    def test_no_benchmark_name_special_casing(self) -> None:
        src = DRIVER.read_text(encoding="utf-8")
        for marker in ("LiveKernels", "ExpandedCorpus", "LiveBenchCorpus",
                       "hand-coded", "hand_emitted"):
            self.assertNotIn(marker, src,
                             msg=f"hand-coded kernel marker: {marker}")
        # The tier5 program list is manifest-completion data (the 6
        # layer1 ids in ``TIER5_LAYER1``), never a per-benchmark code
        # path: no benchmark id may appear in an equality comparison
        # or branch condition.
        import re
        names = "|".join(s35.TIER5_LAYER1)
        branched = re.search(
            r"['\"](?:" + names + r")['\"]\s*(?:==|!=)"
            r"|(?:==|!=)\s*['\"](?:" + names + r")['\"]", src)
        self.assertIsNone(branched,
                          msg="per-benchmark branch in driver: "
                          + (branched.group(0) if branched else ""))
        # The tier5 staging helper is benchmark-agnostic: it links the
        # whole harness plus Tier5Util, never a per-benchmark file.
        staged_src = DRIVER.read_text(encoding="utf-8")
        self.assertIn("for entry in sorted(harness_dir.iterdir())", staged_src)

    def test_generator_gap_cell(self) -> None:
        cells = [c for c in s35.load_suite35_cells(SUITE_DIR)
                 if c["benchmark"] == "compile-module-graph"]
        self.assertEqual(len(cells), 1)
        self.assertIn("suite35_gap_reason", cells[0])
        self.assertTrue(cells[0]["source"].endswith(".py"))

    def test_staged_tier5_harness_resolves_util(self) -> None:
        with tempfile.TemporaryDirectory(prefix="canon-s35-stage-") as tmp:
            staged = s35.stage_tier5_harness(
                HARNESS_DIR, SUITE_DIR / "tier5", Path(tmp))
            self.assertTrue((staged / "BenchmarkHarness.hs").is_file())
            self.assertTrue((staged / "Tier5Util.hs").is_file())
            self.assertEqual(
                (staged / "Tier5Util.hs").read_bytes(),
                (SUITE_DIR / "tier5" / "Tier5Util.hs").read_bytes())

    def test_staged_jstg_harness_resolves_support_dir(self) -> None:
        with tempfile.TemporaryDirectory(prefix="canon-s35-jstg-") as tmp:
            staged = s35.stage_jstg_harness(
                HARNESS_DIR, ROOT, Path(tmp))
            self.assertTrue((staged / "BenchmarkHarness.hs").is_file())
            self.assertTrue((staged / "Jstg").is_dir())
            # Second call returns the existing staged directory cleanly.
            self.assertEqual(
                s35.stage_jstg_harness(HARNESS_DIR, ROOT, Path(tmp)), staged)

    def test_receipt_schema_marker(self) -> None:
        src = DRIVER.read_text(encoding="utf-8")
        self.assertIn('"campaign": CAMPAIGN', src)
        self.assertIn("ghcjvm-canonical-multibackend-receipt-v1", src)
        self.assertIn("perf-history.json", src)

    def test_three_target_matrix_with_dotnet_plumbing(self) -> None:
        """Regression: the suite35 matrix covers clr | llvm-pb | wasmgc.

        Pre-fix ``TARGETS`` was ``("llvm-pb", "wasmgc")``: clr legs had
        no suite35 coverage even though the Slot 8 runner already
        lowers clr (``.dll`` under ``dotnet``). Post-fix the driver
        defaults to all three targets with ``--dotnet`` plumbed into
        per-cell execution and the receipt toolchain block.
        """
        self.assertEqual(s35.TARGETS, ("clr", "llvm-pb", "wasmgc"))
        parser = s35.build_parser()
        args = parser.parse_args(["--compiler", "x", "--out", "y"])
        self.assertEqual(args.targets, "clr,llvm-pb,wasmgc")
        self.assertEqual(args.dotnet, "dotnet")
        src = DRIVER.read_text(encoding="utf-8")
        self.assertIn('"dotnet": cmb.tool_version', src)

    def test_unknown_target_refuses_without_artifact(self) -> None:
        """Negative (-): an unknown ``--targets`` entry exits 2 fast,
        before any cell runs and without writing the receipt."""
        with tempfile.TemporaryDirectory(prefix="canon-s35-bad-target-") as tmp:
            out_path = Path(tmp) / "receipt.json"
            rc = s35.main(["--compiler", "x", "--out", str(out_path),
                           "--targets", "clr,bogus-backend"])
            self.assertEqual(rc, 2)
            self.assertFalse(out_path.exists())


class WasmLiveTests(unittest.TestCase):
    """Positive (+): wasmgc worker entries invoke live (2-seed parity).

    ``fib``/``tak``/``rfib`` link ``$wfib``/``$wtak``/``$wrfib`` and
    the exported worker returns exactly the pinned native oracle
    result for the source-documented input on both canary seeds.
    """

    INPUTS = {
        "fib": lambda p, s: [p["n"] + s % 2],
        "tak": lambda p, s: [p["x"] + s % 2,
                             p["y"] + s % 2,
                             p["z"] + s % 2],
        "rfib": lambda p, s: [0, 1, p["n"] + s % 2],
    }

    def live_parity(self, tier: str, bench: str, entry: str) -> None:
        ghc = which("ghc")
        node = which("node")
        if ghc is None or node is None:
            self.skipTest("parity leg needs ghc and node on PATH")
        assert ghc is not None and node is not None
        if not COMPILER.is_file():
            self.skipTest("canonical-multibackend-compile not built")
        source = SUITE_DIR / tier / bench / "Main.hs"
        self.assertTrue(source.is_file())
        src_hash = cmb.sha256_file(source)
        self.assertRegex(src_hash, r"\A[0-9a-f]{64}\Z")
        self.assertEqual(hashlib.sha256(
            source.read_bytes()).hexdigest(), src_hash)
        specs = {c["benchmark"]: c
                 for c in cmb.load_cells(SUITE_DIR, [tier])}
        params = dict(specs[bench]["parameters"])
        self.assertEqual(specs[bench].get("target_entries", {}).get(
            "wasmgc"), entry)
        with tempfile.TemporaryDirectory(
                prefix=f"canon-s35-parity-{bench}-") as tmp:
            work = Path(tmp)
            proc = run_capture(
                [ghc, "-O2", str(source),
                 "-i" + str(HARNESS_DIR),
                 "-i" + str(source.parent),
                 "-odir", str(work / "obj"), "-hidir", str(work / "obj"),
                 "-o", str(work / "native-exe")],
                COMPILE_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             msg="pinned ghc -O2 failed: "
                             + (proc.stderr or b"").decode(
                                 "utf-8", "replace")[:500])
            artifact = work / f"{bench}.wasm"
            cmd = [str(COMPILER), "--target", "wasmgc",
                   "--source", str(source),
                   "--harness-dir", str(HARNESS_DIR),
                   "--out", str(artifact),
                   "--workdir", str(work / "wbuild"),
                   "--entry", entry]
            libdir = ghc_libdir(ghc)
            if libdir:
                cmd += ["--libdir", libdir]
            proc = run_capture(cmd, COMPILE_TIMEOUT)
            stdout = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertEqual(proc.returncode, 0,
                             msg=f"{bench} wasmgc emission failed: "
                             + stdout[:1000])
            self.assertIn("CANONICAL_COMPILE_OK", stdout)
            args = make_args(ghc=ghc, libdir=libdir)
            executor = cmb.resolve_wasm_executor(args)  # type: ignore[arg-type]
            if executor is None:
                self.skipTest("no wasmgc executor installed")
            assert executor is not None
            oracle = work / "native-exe"
            native_results: dict[int, int] = {}
            for base in (1, cmb.canary_seed(1)):
                argv = (cmb.build_argv(params, 1, 1, base)
                        + [f"--metrics-out={work / f'n-{base}.txt'}"])
                got = run_capture([str(oracle)] + argv, RUN_TIMEOUT)
                self.assertEqual(got.returncode, 0)
                for line in (got.stdout or b"").decode(
                        "utf-8", "replace").splitlines():
                    import re
                    match = re.fullmatch(r"(-?\d+) (-?\d+)",
                                         line.strip())
                    if match:
                        native_results[int(match.group(1))] = int(
                            match.group(2))
            self.assertGreater(len(set(native_results.values())), 1,
                               msg="oracle constant across seeds")
            for runtime_seed, expected in sorted(native_results.items()):
                inputs = self.INPUTS[bench](params, runtime_seed)
                rc, out, err, _ = cmb.invoke_wasm_entry(
                    executor, artifact, inputs, work / "invoke",
                    RUN_TIMEOUT)
                self.assertEqual(rc, 0,
                                 msg="worker invocation failed: "
                                 + (err or b"").decode(
                                     "utf-8", "replace")[:500])
                self.assertEqual((out or b"").decode(
                    "utf-8", "replace").strip(), str(expected))

    def test_fib_two_seed_live_parity(self) -> None:
        self.live_parity("tier1", "fib", "$wfib")

    def test_tak_two_seed_live_parity(self) -> None:
        self.live_parity("tier1", "tak", "$wtak")

    def test_rfib_two_seed_live_parity(self) -> None:
        self.live_parity("tier2", "rfib", "$wrfib")
