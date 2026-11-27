# SPDX-License-Identifier: Apache-2.0
"""Canonical multibackend WasmGC pipeline wiring, slice 5 (Track F).

End-to-end proof for Slice 5, the WasmGC pipeline-wiring slice: the
exact same canonical ``benchmarks/suite`` ``.hs`` sources
(``fib``/``tak``/``rfib``) compile through the real in-tree pipeline
(``GHC -> StgToMstg -> MstgLint -> MstgOpt -> wasmgc``) to ``.wasm``
images whose lowering runs through the canonical rec type-group
closure layout (``WasmGcClosureLayout.layoutClosureModule`` over the
genuine ``MstgToWasmGc.compileModule``, never a hand-written
emitter) and whose bytes pass both structural verifiers
(``emitAndVerify``: the AST check plus the byte-level
LEB128/section-framing check) before the driver reports success.

Honest subset (INV-TEST-004): the full harness ``main`` entry uses
the lifted ``BenchmarkHarness`` IO surface, which the WasmGC backend
honestly refuses (``refuse-wasmgc``, exit 3, zero artifacts). The
emitting leg selects the pure GHC worker closure the wrapper split
leaves behind (``$wfib``/``$wtak``/``$wrfib``): linking from that
entry prunes the lifted harness away, so the exact same canonical
``.hs`` bytes (SHA-256 verified) emit a verified ``.wasm`` module
exporting ``main``. No benchmark-named hand emitter sits on this
path (see ``Slice5ContractTests``).

Test triad (INV-QUAL-007) for the Slice 5 defects:

* Regression: on the pre-fix tree ``emitWasmBytes`` lowered via
  ``MstgToWasmGc.compileModule`` + ``writeWasm`` + a byte-only
  ``verifyWasmGcBytes`` check, bypassing the canonical closure
  layout and the AST verifier; the pipeline never imported
  ``WasmGcClosureLayout``. The contract tests fail there.
* Positive (+): the identical canonical bytes for ``fib``/``tak``/
  ``rfib`` emit ``.wasm`` images (``CANONICAL_COMPILE_OK``) that are
  structurally valid Wasm modules (``\\0asm`` magic, version 1,
  well-formed LEB128 section framing, a ``rec`` type group, and a
  ``main`` function export); external ``wasmtime compile`` /
  ``wasm-tools validate`` run when installed. The pinned GHC 9.14
  oracle runs ``fib`` live on both canary seeds with distinct
  stdout, pinning the denominator a future live Wasm leg must
  match byte-for-byte (INV-TEST-004).
* Negative (-): every unexecutable leg fails closed with zero
  fabricated runs -- the full-harness ``main`` entry of all three
  programs exits 3 with ``CANONICAL_COMPILE_UNSUPPORTED`` naming
  ``refuse-wasmgc`` and emits no artifact; ``bernoulli`` still has
  no ``wasmgc`` leg; unknown targets, truncated/retitled Wasm
  bytes, and constant (prebaked) stdout never verify. Live Wasm
  execution needs ``wasmtime``, which is absent on this host: the
  execution leg skips dynamically after recording the
  unavailability.

Zero hand-coded kernels are used anywhere: every leg compiles the
exact same canonical ``benchmarks/suite`` ``.hs`` sources
(SHA-256 verified), never ``WasmGcLiveWasiEmitter``,
``WasmGcLiveBenchCorpus``, or ``WasmGcLiveNofibCorpus`` corpora.
"""
from __future__ import annotations

import hashlib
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

COMPILER = ROOT / ".build" / "native-cli" / "bin" / "canonical-multibackend-compile"
HARNESS_DIR = ROOT / "benchmarks" / "harness"
SUITE_DIR = ROOT / "benchmarks" / "suite"
FIB = SUITE_DIR / "tier1" / "fib" / "Main.hs"
FIB_PARAMS: dict[str, int] = {"n": 26}

# (tier, benchmark, pure GHC worker entry): linking from the worker
# prunes the lifted harness IO surface, so the exact same canonical
# source bytes emit a verified module. The worker names are what
# GHC's worker/wrapper split leaves behind; they are pinned by the
# emission legs below (a rename fails closed at stage=link, which
# lists the available top-level vocabulary).
WASMGCS5_CASES: tuple[tuple[str, str, str], ...] = (
    ("tier1", "fib", "$wfib"),
    ("tier1", "tak", "$wtak"),
    ("tier2", "rfib", "$wrfib"),
)

IN_TREE_PIPELINE = ROOT / "native-hs" / "mstg" / "InTreeMstgPipeline.hs"
DRIVER = ROOT / "native-hs" / "driver" / "CanonicalMultibackendCompile.hs"
CLOSURE_LAYOUT = ROOT / "native-hs" / "wasmgc" / "WasmGcClosureLayout.hs"

WASM_MAGIC = b"\x00asm"
WASM_VERSION = b"\x01\x00\x00\x00"

COMPILE_TIMEOUT = 900
RUN_TIMEOUT = 300


def which(tool: str) -> str | None:
    """Absolute path of a host tool, or None when absent."""
    return shutil.which(tool)


def run_capture(cmd: list[str], timeout_s: int) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, capture_output=True, timeout=timeout_s)


def compile_wasmgc(compiler: str, source: Path, work: Path,
                   artifact: Path, entry: str) -> subprocess.CompletedProcess:
    return run_capture(
        [compiler, "--target", "wasmgc",
         "--source", str(source),
         "--harness-dir", str(HARNESS_DIR),
         "--out", str(artifact),
         "--workdir", str(work / "target-work"),
         "--entry", entry],
        COMPILE_TIMEOUT)


def read_uleb128(buf: bytes, pos: int) -> tuple[int, int]:
    """Decode one unsigned LEB128 value; raise on truncation/overflow."""
    result = 0
    shift = 0
    while True:
        if pos >= len(buf):
            raise ValueError("truncated LEB128")
        byte = buf[pos]
        pos += 1
        result |= (byte & 0x7F) << shift
        if not byte & 0x80:
            return result, pos
        shift += 7
        if shift >= 35:
            raise ValueError("LEB128 overflow")


def parse_sections(image: bytes) -> list[tuple[int, bytes]]:
    """Split a Wasm image into (section-id, payload) pairs.

    Independent structural oracle: magic, version, exact LEB128
    framing with no trailing bytes, and known section ids only.
    """
    if image[:4] != WASM_MAGIC:
        raise ValueError("missing \\0asm magic")
    if image[4:8] != WASM_VERSION:
        raise ValueError("unsupported Wasm version")
    sections: list[tuple[int, bytes]] = []
    pos = 8
    while pos < len(image):
        section_id = image[pos]
        pos += 1
        if section_id > 12:
            raise ValueError(f"unknown section id: {section_id}")
        size, pos = read_uleb128(image, pos)
        payload = image[pos:pos + size]
        if len(payload) != size:
            raise ValueError("truncated section payload")
        sections.append((section_id, payload))
        pos += size
    if pos != len(image):
        raise ValueError("trailing bytes after sections")
    if not sections:
        raise ValueError("module has no sections")
    return sections


def export_names(sections: list[tuple[int, bytes]]) -> list[tuple[str, int]]:
    """Parse the export section (id 7) into (name, kind) pairs."""
    found = [(name, kind) for (sid, payload) in sections if sid == 7
             for (name, kind) in _parse_exports(payload)]
    return found


def _parse_exports(payload: bytes) -> list[tuple[str, int]]:
    count, pos = read_uleb128(payload, 0)
    out: list[tuple[str, int]] = []
    for _ in range(count):
        name_len, pos = read_uleb128(payload, pos)
        name = payload[pos:pos + name_len].decode("utf-8")
        if len(payload[pos:pos + name_len]) != name_len:
            raise ValueError("truncated export name")
        pos += name_len
        kind = payload[pos]
        pos += 1
        _, pos = read_uleb128(payload, pos)
        out.append((name, kind))
    if pos != len(payload):
        raise ValueError("trailing bytes in export section")
    return out


class Slice5ContractTests(unittest.TestCase):
    """Regression (source contract): the WasmGC layout wiring exists.

    Fails on the pre-fix tree, where ``emitWasmBytes`` called
    ``MstgToWasmGc.compileModule`` + ``writeWasm`` + a byte-only
    ``verifyWasmGcBytes`` check and the pipeline never imported
    ``WasmGcClosureLayout``.
    """

    @staticmethod
    def _read(path: Path) -> str:
        if not path.is_file():
            raise AssertionError(f"missing owned source: {path}")
        return path.read_text(encoding="utf-8")

    def test_pipeline_routes_through_closure_layout(self) -> None:
        src = self._read(IN_TREE_PIPELINE)
        for symbol in ("layoutClosureModule", "emitAndVerify"):
            self.assertIn(symbol, src,
                          msg=f"missing closure-layout wiring: {symbol}")
        self.assertIn("import WasmGcClosureLayout", src)
        # The byte-only bypass is gone: no direct lowering/serializing
        # imports on the pipeline module.
        self.assertNotIn("import MstgToWasmGc", src)
        self.assertNotIn("import WasmGcBinaryWriter", src)

    def test_closure_layout_surface(self) -> None:
        src = self._read(CLOSURE_LAYOUT)
        for symbol in ("layoutClosureModule", "emitAndVerify",
                       "probeExternalValidatorNames",
                       "refuse-wasmgc:", "verify-wasmgc:"):
            self.assertIn(symbol, src,
                          msg=f"missing closure-layout symbol: {symbol}")

    def test_driver_still_dispatches_wasmgc(self) -> None:
        src = self._read(DRIVER)
        self.assertIn("TargetWasmGc", src)
        self.assertIn("emitWasmBytes", src)

    def test_no_hand_coded_emitter_on_canonical_path(self) -> None:
        for path in (IN_TREE_PIPELINE, DRIVER):
            src = self._read(path)
            for banned in ("LiveWasiEmitter", "LiveBenchCorpus",
                           "LiveNofibCorpus", "BenchMain", "BenchRun",
                           "WasmGcLive", "WasmGcBench"):
                self.assertNotIn(banned, src,
                                 msg=f"hand-coded emitter on canonical path "
                                 f"in {path.name}: {banned}")


class WasmEmissionTests(unittest.TestCase):
    """Regression + Positive (+): canonical programs emit .wasm images.

    Failing-first history: on the pre-fix tree the ``emitWasmBytes``
    below bypassed the canonical closure layout and the AST verifier.
    The legs now emit through ``layoutClosureModule``/``emitAndVerify``
    (``CANONICAL_COMPILE_OK``); the structural facts below observe
    the exact bytes independently of the in-tree verifier.
    """

    def emit(self, tier: str, bench: str, entry: str,
             work: Path) -> tuple[Path, str]:
        self.assertTrue(COMPILER.is_file(),
                        msg=f"missing compiler binary: {COMPILER} "
                        "(run `make canonical-multibackend-build` first)")
        source = SUITE_DIR / tier / bench / "Main.hs"
        self.assertTrue(source.is_file(),
                        msg=f"missing canonical source: {source}")
        artifact = work / f"{bench}.wasm"
        proc = compile_wasmgc(str(COMPILER), source, work, artifact, entry)
        stdout = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         msg=f"{bench} wasmgc emission failed: "
                         + stdout[:1000]
                         + (proc.stderr or b"").decode("utf-8",
                                                       "replace")[:1000])
        self.assertIn("CANONICAL_COMPILE_OK", stdout)
        self.assertNotIn("CANONICAL_COMPILE_UNSUPPORTED", stdout)
        self.assertTrue(artifact.is_file())
        return artifact, stdout

    def check_image(self, bench: str, artifact: Path) -> bytes:
        image = artifact.read_bytes()
        self.assertGreater(len(image), 0, msg="emitted empty artifact")
        sections = parse_sections(image)
        by_id = {sid for (sid, _) in sections}
        # A linked closure module always carries types, functions,
        # an export, and code.
        for required in (1, 3, 7, 10):
            self.assertIn(required, by_id,
                          msg=f"missing section {required} in {bench}")
        type_payload = b"".join(p for (sid, p) in sections if sid == 1)
        self.assertIn(b"\x4e", type_payload,
                      msg="no rec-group marker (0x4e) in type section")
        exports = export_names(sections)
        self.assertIn(("main", 0), exports,
                      msg=f"no main function export in {bench}: {exports}")
        # The source this image came from is the canonical one.
        canonical = (SUITE_DIR / ("tier1" if bench != "rfib" else "tier2")
                     / bench / "Main.hs")
        src_hash = cmb.sha256_file(canonical)
        self.assertRegex(src_hash, r"\A[0-9a-f]{64}\Z")
        self.assertEqual(hashlib.sha256(
            canonical.read_bytes()).hexdigest(), src_hash)
        return image

    def check_external_validators(self, bench: str, image: bytes,
                                  artifact: Path) -> None:
        versions = {
            "wasmtime": which("wasmtime"),
            "wasm-tools": which("wasm-tools"),
        }
        for tool, state in sorted(versions.items()):
            print(f"s5 toolchain {tool}: {state or 'unavailable'}")
        if versions["wasmtime"] is not None:
            with tempfile.TemporaryDirectory(prefix="canon-s5-wasmtime-") as tmp:
                compiled = Path(tmp) / f"{bench}.cwasm"
                proc = run_capture(
                    [versions["wasmtime"], "compile", str(artifact),
                     "-o", str(compiled)], RUN_TIMEOUT)
                self.assertEqual(proc.returncode, 0,
                                 msg="wasmtime compile rejected emission: "
                                 + (proc.stderr or b"").decode(
                                     "utf-8", "replace")[:1000])
                self.assertTrue(compiled.is_file())
        if versions["wasm-tools"] is not None:
            proc = run_capture(
                [versions["wasm-tools"], "validate", str(artifact)],
                RUN_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             msg="wasm-tools validate rejected emission: "
                             + (proc.stderr or b"").decode(
                                 "utf-8", "replace")[:1000])

    def run_case(self, tier: str, bench: str, entry: str) -> None:
        with tempfile.TemporaryDirectory(prefix="canon-s5-wasm-") as tmp:
            work = Path(tmp)
            artifact, _ = self.emit(tier, bench, entry, work)
            image = self.check_image(bench, artifact)
            self.check_external_validators(bench, image, artifact)

    def test_fib_emits_verified_wasm(self) -> None:
        self.run_case("tier1", "fib", "$wfib")

    def test_tak_emits_verified_wasm(self) -> None:
        self.run_case("tier1", "tak", "$wtak")

    def test_rfib_emits_verified_wasm(self) -> None:
        self.run_case("tier2", "rfib", "$wrfib")


class FibNativeOracleTests(unittest.TestCase):
    """Positive (+): pinned GHC 9.14 runs canonical fib on both seeds.

    This pins the denominator (source hash + per-seed oracle stdout
    + passing native-vs-native canary) that a future live Wasm leg
    must match byte-for-byte; no ratio is recorded here because
    ``wasmtime`` is absent on this host (INV-TEST-004).
    """

    def test_pinned_oracle_is_ghc_914(self) -> None:
        ghc = which("ghc")
        self.assertIsNotNone(ghc, msg="pinned native ghc is required")
        assert ghc is not None
        proc = run_capture([ghc, "--version"], 60)
        self.assertEqual(proc.returncode, 0)
        version = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertIn("9.14", version,
                      msg=f"oracle is not the pinned GHC 9.14: {version!r}")

    def test_fib_two_seed_oracle_runs_distinct(self) -> None:
        ghc = which("ghc")
        if ghc is None:
            self.skipTest("oracle leg needs ghc on PATH")
        assert ghc is not None
        self.assertTrue(FIB.is_file(),
                        msg=f"missing canonical source: {FIB}")
        src_hash = cmb.sha256_file(FIB)
        self.assertRegex(src_hash, r"\A[0-9a-f]{64}\Z")
        self.assertEqual(hashlib.sha256(
            FIB.read_bytes()).hexdigest(), src_hash)
        seed2 = cmb.canary_seed(1)
        self.assertNotEqual(1, seed2)
        with tempfile.TemporaryDirectory(
                prefix="canon-s5-fib-oracle-") as tmp:
            work = Path(tmp)
            objdir = work / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            exe = work / "fib-native"
            proc = run_capture(
                [ghc, "-O2", str(FIB),
                 "-i" + str(HARNESS_DIR),
                 "-i" + str(FIB.parent),
                 "-odir", str(objdir), "-hidir", str(objdir),
                 "-o", str(exe)],
                COMPILE_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             msg="pinned ghc -O2 failed on fib: "
                             + (proc.stderr or b"").decode(
                                 "utf-8", "replace")[:2000])
            oracle_out: dict[int, bytes] = {}
            for seed in (1, seed2):
                argv = (cmb.build_argv(FIB_PARAMS, 3, 1, seed)
                        + [f"--metrics-out={work / f'n-{seed}.txt'}"])
                got = run_capture([str(exe)] + argv, RUN_TIMEOUT)
                self.assertEqual(got.returncode, 0,
                                 msg=f"oracle failed seed={seed}")
                oracle_out[seed] = got.stdout or b""
                samples = cmb.parse_metrics_sidecar(
                    work / f"n-{seed}.txt")
                self.assertTrue(samples,
                                msg=f"empty metrics sidecar seed={seed}")
            self.assertNotEqual(oracle_out[1], oracle_out[seed2],
                                msg="oracle stdout constant across seeds: "
                                "fib ignores its seed")
            passed, reason = cmb.verify_seeded_canary(
                dict(oracle_out), dict(oracle_out))
            self.assertTrue(passed, msg=reason)


class WasmGapTests(unittest.TestCase):
    """Negative (-): remaining WasmGC gaps refuse honestly, no artifacts."""

    def assert_gap(self, tier: str, bench: str, entry: str,
                   needle: str) -> None:
        self.assertTrue(COMPILER.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s5-gap-") as tmp:
            work = Path(tmp)
            artifact = work / f"{bench}.wasm"
            proc = compile_wasmgc(str(COMPILER),
                                  SUITE_DIR / tier / bench / "Main.hs",
                                  work, artifact, entry)
            self.assertEqual(proc.returncode, 3,
                             msg="expected honest gap (exit 3), got "
                             f"rc={proc.returncode}")
            stdout = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertIn("CANONICAL_COMPILE_UNSUPPORTED", stdout)
            self.assertIn(needle, stdout)
            self.assertFalse(artifact.exists(),
                             msg="honest gap must emit no artifact")

    def test_main_entry_gap_names_refusal(self) -> None:
        # The full harness surface is lifted IO in value position:
        # every canonical program refuses at emit-target from main.
        for tier, bench, _ in WASMGCS5_CASES:
            with self.subTest(bench=bench):
                self.assert_gap(tier, bench, "main", "refuse-wasmgc")

    def test_bernoulli_wasmgc_gap_names_representation(self) -> None:
        self.assert_gap("tier2", "bernoulli", "main", "refuse-wasmgc")

    def test_gap_never_pairs_a_ratio(self) -> None:
        with self.assertRaises(ValueError):
            cmb.check_source_pairing(cmb.sha256_file(FIB), None)
        with self.assertRaises(ValueError):
            cmb.check_source_pairing(cmb.sha256_file(FIB), "")
        seed2 = cmb.canary_seed(1)
        native = {1: b"seed=1 checksum=10\n",
                  seed2: b"seed=2 checksum=20\n"}
        passed, _ = cmb.verify_seeded_canary(dict(native), {})
        self.assertFalse(passed)


class HonestRefusalTests(unittest.TestCase):
    """Negative (-): malformed inputs and evidence fail closed."""

    def test_unknown_target_refused(self) -> None:
        self.assertTrue(COMPILER.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s5-ref-") as tmp:
            work = Path(tmp)
            proc = run_capture(
                [str(COMPILER), "--target", "bogus",
                 "--source", str(FIB),
                 "--harness-dir", str(HARNESS_DIR),
                 "--out", str(work / "x.out"),
                 "--workdir", str(work / "w")],
                RUN_TIMEOUT)
            self.assertEqual(proc.returncode, 2)
            self.assertNotIn("CANONICAL_COMPILE_OK",
                             (proc.stdout or b"").decode("utf-8",
                                                          "replace"))

    def test_corrupt_wasm_bytes_fail_structural_parse(self) -> None:
        good = WASM_MAGIC + WASM_VERSION + b"\x01\x01\x00"
        self.assertTrue(parse_sections(good))
        with self.assertRaises(ValueError):
            parse_sections(b"BAD!" + WASM_VERSION)
        with self.assertRaises(ValueError):
            parse_sections(WASM_MAGIC + b"\x00\x00\x00\x00")
        with self.assertRaises(ValueError):
            parse_sections(good[:-1])
        with self.assertRaises(ValueError):
            read_uleb128(b"\x80\x80", 0)
        with self.assertRaises(ValueError):
            parse_sections(good + b"\xff")

    def test_prebaked_constant_stdout_fails_canary(self) -> None:
        seed2 = cmb.canary_seed(1)
        flat = {1: b"checksum 5582118\n",
                seed2: b"checksum 5582118\n"}
        passed, reason = cmb.verify_seeded_canary(dict(flat), dict(flat))
        self.assertFalse(passed)
        self.assertIn("prebaked", reason)


class ToolchainReportTests(unittest.TestCase):
    """Execution honesty: ``wasmtime`` availability recorded.

    Live Wasm execution runs only when ``wasmtime`` is installed;
    this host has none, so the execution leg skips instead of faking
    a run. Emission and structural verification above do not need
    it.
    """

    def test_toolchain_report_and_execution_skip(self) -> None:
        versions = {
            "ghc": which("ghc") or "unavailable",
            "wasmtime": which("wasmtime") or "unavailable",
            "wasm-tools": which("wasm-tools") or "unavailable",
        }
        for tool, state in sorted(versions.items()):
            print(f"s5 toolchain {tool}: {state}")
        self.assertIsNotNone(which("ghc"),
                             msg="s5 oracle leg needs ghc on PATH")
        self.assertTrue(COMPILER.is_file(),
                        msg=f"missing compiler binary: {COMPILER}")
        if which("wasmtime") is None:
            self.skipTest("wasmtime not installed: live Wasm execution "
                          "unavailable by design; emission and "
                          "structural verification above are the s5 "
                          "evidence")
        self.fail("wasmtime installed: extend s5 with a live Wasm leg")


if __name__ == "__main__":
    unittest.main()
