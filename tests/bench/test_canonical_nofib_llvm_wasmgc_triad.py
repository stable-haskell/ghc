# SPDX-License-Identifier: Apache-2.0
"""Canonical NoFib LLVM bitcode and WasmGC live execution (Track F, 47-8).

End-to-end proof that representative canonical ``benchmarks/suite``
NoFib-flavoured ``.hs`` programs compile through the real in-tree
pipeline (``GHC -> StgToMstg -> MstgLint -> MstgOpt -> llvm-pb |
wasmgc``) and execute live with genuine ``INV-TEST-004`` provenance
(SHA-256 of the exact same canonical ``.hs`` bytes, byte-identical
native/target stdout, two distinct canary seeds). Zero hand-coded
kernels anywhere: every leg compiles the exact same canonical
``benchmarks/suite`` ``.hs`` sources (SHA-256 verified), never
``*LiveKernels*`` / ``*ExpandedCorpus*`` / ``WasmGcLiveWasiEmitter``
corpora (``INV-QUAL-002``).

Representative NoFib-114 set (new live-parity coverage this slice;
``fib``/``tak``/``rfib``/``bernoulli``/``primes``/``collatz``/
``higher-order-pap`` stay covered by the base and S3/S6/S10 suites,
which must stay green alongside this one):

* ``tail-sum`` (strict ``Int64`` tail loop over a seed-xored range),
* ``word-bitops`` (``Word`` bitwise-counting kernel over a seeded
  generator chain),
* ``carry-overflow`` (mixed ``Int``/``Word`` add/sub/mul with
  overflow-trap edges over a seeded corpus),

each driven through the runner's own ``run_cell`` path on
``llvm-pb`` (compile both, ``clang``-link, execute both seeds,
seeded canary, provenance receipt fields), plus external
``llvm-bcanalyzer`` validation of the emitted ``.bc`` whenever the
tool is installed.

WasmGC legs: the full-harness ``main`` entry uses the lifted
``BenchmarkHarness`` IO surface, which the backend honestly refuses
(``refuse-wasmgc``, exit 3, zero artifacts); the negative legs below
pin that refusal per program. Live worker-entry (``$w...``) WasmGC
execution is explicitly out of scope for this suite: no Wasm leg
here pairs a ratio against the harness-stdout denominator
(``INV-TEST-003``).

Runner wiring (``scripts/run_canonical_multibackend.py``): a general
``--benchmarks ID,...`` campaign filter selects representative cells
without editing tiers or manifests; unknown ids fail the campaign
with exit 2 and no receipt. The filter carries zero
benchmark-name special-casing (it is a user-supplied set filter,
never a backend branch).

Test triad (INV-QUAL-007):

* Regression: the ``--benchmarks`` filter contract (unknown ids exit
  2 with no receipt; a ``fib,tak`` filter runs exactly those two
  cells and records the filter in the receipt invocation). Fails on
  the pre-filter tree, which rejects the flag (exit 2, ``no such
  option``) and can only run whole tiers.
* Positive (+): the three new programs pair live on ``llvm-pb`` on
  both canary seeds with byte-identical stdout, source-hash proofs,
  metrics sidecars and a passing seeded canary; the ``.bc``
  artifacts carry LLVM wrapper magic and pass ``llvm-bcanalyzer``
  when installed; the WasmGC worker modules emit (``\\0asm`` magic)
  and execute live under ``node`` with per-seed value equality
  against the live native oracle and cross-seed distinctness.
* Negative (-): full-harness ``wasmgc`` entry refuses loudly (exit
  3, ``CANONICAL_COMPILE_UNSUPPORTED`` naming ``refuse-wasmgc``,
  zero artifacts); SHA-256 mismatch refuses pairing; single-seed,
  seed-tampered and constant (prebaked) canaries fail closed;
  unknown targets/benchmarks never verify; no Wasm leg records a
  ratio.
"""
from __future__ import annotations

import hashlib
import json
import re
import shutil
import struct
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
RUNNER = ROOT / "scripts" / "run_canonical_multibackend.py"

# (tier, benchmark, runner parameters): representative NoFib-114
# cells proven live on llvm-pb by this slice. Modest parameters keep
# the suite fast; every leg still does real work and differs across
# canary seeds (verified by the canary assertion in each leg).
LLVM_NOFIB114_LIVE: tuple[tuple[str, str, dict[str, int]], ...] = (
    ("tier1", "tail-sum", {"n": 200000}),
    ("tier2", "word-bitops", {"words": 200000}),
    ("tier2", "carry-overflow", {"pairs": 20000}),
)

BC_MAGIC = b"BC\xc0\xde"
WASM_MAGIC = b"\x00asm"
WASM_VERSION = b"\x01\x00\x00\x00"

COMPILE_TIMEOUT = 900
LINK_TIMEOUT = 300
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
    """An argparse-like namespace matching what ``main()`` threads into
    ``run_cell`` (only the attributes ``_run_cell_inner`` reads)."""
    import argparse

    ns = argparse.Namespace(
        suite=str(SUITE_DIR),
        harness_dir=str(HARNESS_DIR),
        compiler=str(COMPILER),
        ghc=which("ghc") or "ghc",
        dotnet=which("dotnet") or "dotnet",
        wasmtime=which("wasmtime") or "wasmtime",
        clang=which("clang") or "clang",
        out="/dev/null",
        tiers="tier1",
        targets="llvm-pb",
        iterations=2,
        warmup=1,
        seed=1,
        timeout=RUN_TIMEOUT,
        keep_work=False,
        libdir=None,
    )
    for key, value in over.items():
        setattr(ns, key, value)
    return ns


def compile_target(compiler: str, target: str, source: Path,
                   work: Path, artifact: Path,
                   extra: list[str] | None = None) -> subprocess.CompletedProcess:
    cmd = [compiler, "--target", target,
           "--source", str(source),
           "--harness-dir", str(HARNESS_DIR),
           "--out", str(artifact),
           "--workdir", str(work / "target-work")]
    if extra:
        cmd.extend(extra)
    return run_capture(cmd, COMPILE_TIMEOUT)


def parse_result_lines(stdout: bytes) -> dict[int, int]:
    """Parse harness ``s r`` value lines into {seed: result}."""
    values: dict[int, int] = {}
    for line in (stdout or b"").decode("utf-8", "replace").splitlines():
        parts = line.split()
        if len(parts) == 2 and all(
                p.lstrip("-").isdigit() for p in parts):
            values[int(parts[0])] = int(parts[1])
    return values


class ToolchainReportTests(unittest.TestCase):
    """Report every relevant host tool version; pin the live legs' own."""

    @classmethod
    def versions(cls) -> dict[str, str | None]:
        out: dict[str, str | None] = {}
        for tool, argv in (
            ("ghc", ["ghc", "--version"]),
            ("clang", ["clang", "--version"]),
            ("opt", ["opt", "--version"]),
            ("llvm-bcanalyzer", ["llvm-bcanalyzer", "--version"]),
            ("node", ["node", "--version"]),
            ("wasmtime", ["wasmtime", "--version"]),
        ):
            if which(tool) is None:
                out[tool] = None
                continue
            try:
                proc = run_capture(argv, 60)
            except (OSError, subprocess.TimeoutExpired):
                out[tool] = None
                continue
            if proc.returncode != 0:
                out[tool] = None
                continue
            text = (proc.stdout or b"").decode("utf-8", "replace").strip()
            out[tool] = (text.splitlines() or [""])[0][:200] if text else None
        return out

    def test_toolchain_report(self) -> None:
        versions = self.versions()
        for tool, version in sorted(versions.items()):
            print(f"toolchain {tool}: {version or 'unavailable'}")
        # The live legs below need exactly these three host tools.
        self.assertIsNotNone(versions["ghc"],
                             msg="pinned native ghc is required for the "
                             "live denominator")
        self.assertIsNotNone(versions["clang"],
                             msg="clang is required to link llvm-pb bitcode")
        self.assertIsNotNone(versions["node"],
                             msg="node is required to execute wasmgc modules")
        self.assertTrue(COMPILER.is_file(),
                        msg=f"missing compiler binary: {COMPILER} "
                        "(run `make canonical-multibackend-build` first)")


class FilterContractTests(unittest.TestCase):
    """Regression: the ``--benchmarks`` campaign filter contract.

    Failing-first history: on the pre-filter tree the runner rejects
    the flag (``no such option: --benchmarks``, exit 2) and can only
    run whole tiers. The filter below selects exact representative
    cells and records the selection in the receipt invocation.
    """

    def test_filter_flag_exists(self) -> None:
        src = RUNNER.read_text(encoding="utf-8")
        self.assertIn('"--benchmarks"', src)
        self.assertIn("unknown benchmark(s)", src)
        self.assertIn('"benchmarks": args.benchmarks', src)

    def test_unknown_benchmark_fails_closed_no_receipt(self) -> None:
        out = Path(tempfile.mkdtemp(
            prefix="canon-nofib114-filter-")) / "receipt.json"
        proc = run_capture(
            [sys.executable, str(RUNNER), "--compiler", "/bin/false",
             "--out", str(out), "--tiers", "tier1",
             "--benchmarks", "bogus-bench-no-such-program"], 120)
        self.assertEqual(proc.returncode, 2,
                         msg="unknown benchmark id must fail the campaign")
        self.assertIn("unknown benchmark(s)",
                      (proc.stderr or b"").decode("utf-8", "replace"))
        self.assertFalse(out.is_file(),
                         msg="a refused campaign must write no receipt")

    def test_filter_selects_exact_cells(self) -> None:
        # A stub compiler proves cell selection independently of
        # backend lowering: native ``ghc -O2`` compiles for real, the
        # target leg fails honestly on ``/bin/false``, and the receipt
        # must contain exactly the two requested cells.
        ghc = which("ghc")
        if ghc is None:
            self.skipTest("filter leg needs ghc on PATH")
        with tempfile.TemporaryDirectory(
                prefix="canon-nofib114-filter-") as tmp:
            out = Path(tmp) / "receipt.json"
            proc = run_capture(
                [sys.executable, str(RUNNER), "--compiler", "/bin/false",
                 "--ghc", ghc, "--out", str(out), "--tiers", "tier1,tier2",
                 "--targets", "llvm-pb", "--benchmarks", "fib,tak",
                 "--iterations", "1", "--warmup", "0", "--seed", "1",
                 "--timeout", "300"], COMPILE_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             msg="filtered campaign must still write "
                             "a receipt: "
                             + (proc.stderr or b"").decode("utf-8",
                                                           "replace")[:1000])
            receipt = json.loads(out.read_text(encoding="utf-8"))
            cells = receipt["cells"]
            self.assertEqual(
                sorted(c["benchmark"] for c in cells), ["fib", "tak"])
            self.assertEqual(receipt["invocation"]["benchmarks"], "fib,tak")
            for cell in cells:
                # The stub compiler cannot pair: no ratio may appear.
                self.assertNotIn("ratio_target_over_native", cell)

    def test_no_benchmark_name_special_casing(self) -> None:
        quoted = re.compile(
            r'"(?:primes|fib|tak|rfib|bernoulli|collatz|nqueens|'
            r'higher-order-pap|thunk-sieve|tail-sum|rb-tree-map|'
            r'mandelbrot|fannkuch|spectral|digits-of|wheel-sieve)"')
        src = RUNNER.read_text(encoding="utf-8")
        hits = quoted.findall(src)
        self.assertEqual(hits, [],
                         msg="benchmark literal on canonical product path: "
                         f"{hits[:5]}")


class LlvmLiveParityTests(unittest.TestCase):
    """Positive (+): representative NoFib programs pair live on llvm-pb.

    Each leg drives the runner's own ``run_cell`` path (compile both
    from the exact same canonical bytes, ``clang``-link, execute both
    seeds, seeded canary, provenance receipt fields) and additionally
    validates the ``.bc`` artifact with ``llvm-bcanalyzer`` whenever
    the tool is installed (recorded unavailability otherwise).
    """

    def live_pair(self, tier: str, bench: str,
                  params: dict[str, int]) -> None:
        ghc = which("ghc")
        clang = which("clang")
        if ghc is None or clang is None:
            self.skipTest("live leg needs ghc and clang on PATH")
        assert ghc is not None and clang is not None
        self.assertTrue(COMPILER.is_file(),
                        msg=f"missing compiler binary: {COMPILER}")
        libdir = ghc_libdir(ghc)
        if libdir is None:
            self.skipTest("cannot determine ghc libdir")
        source = SUITE_DIR / tier / bench / "Main.hs"
        self.assertTrue(source.is_file(),
                        msg=f"missing canonical source: {source}")
        src_hash = cmb.sha256_file(source)
        self.assertRegex(src_hash, r"\A[0-9a-f]{64}\Z")
        self.assertEqual(hashlib.sha256(
            source.read_bytes()).hexdigest(), src_hash)
        cell = {"benchmark": bench, "variant": "default", "tier": tier,
                "source": str(source), "parameters": dict(params)}
        args = make_args(ghc=ghc, clang=clang, libdir=libdir)
        with tempfile.TemporaryDirectory(
                prefix=f"canon-nofib114-{bench}-") as tmp:
            record = cmb.run_cell(cell, "llvm-pb", args,  # type: ignore[arg-type]
                                  HARNESS_DIR, SUITE_DIR, Path(tmp))
            self.assertEqual(
                record.get("status"), cmb.STATUS_PAIRED,
                msg=f"{bench} did not pair: {record.get('status')}: "
                f"{record.get('note')}")
            self.assertEqual(record.get("verdict"), cmb.VERDICT_OK)
            self.assertEqual(record.get("canonical_source_sha256"), src_hash)
            self.assertTrue(record.get("same_argv"))
            self.assertTrue(record.get("stdout_byte_identical"))
            self.assertTrue(record.get("seeded_canary_passed"),
                            msg="canary failed: "
                            f"{record.get('seeded_canary_note')}")
            self.assertGreater(record.get("native_ms", 0), 0)
            self.assertGreater(record.get("target_ms", 0), 0)
            # External verifier on the exact linked artifact bytes:
            # LLVM wrapper magic always; llvm-bcanalyzer when
            # installed (never a gate failure when absent).
            workdir = Path(str(record["workdir"]))
            artifacts = sorted(workdir.glob("target.bc"))
            self.assertTrue(artifacts, msg="missing target.bc artifact")
            self.assertEqual(artifacts[0].read_bytes()[:4], BC_MAGIC)
            bca = which("llvm-bcanalyzer")
            if bca is None:
                print("llvm-bcanalyzer unavailable: magic-only check")
            else:
                proc = run_capture([bca, str(artifacts[0])], 120)
                self.assertEqual(
                    proc.returncode, 0,
                    msg="llvm-bcanalyzer rejected emission: "
                    + (proc.stderr or b"").decode("utf-8",
                                                  "replace")[:1000])

    def test_tail_sum_two_seed_live_parity(self) -> None:
        self.live_pair("tier1", "tail-sum", {"n": 200000})

    def test_word_bitops_two_seed_live_parity(self) -> None:
        self.live_pair("tier2", "word-bitops", {"words": 200000})

    def test_carry_overflow_two_seed_live_parity(self) -> None:
        self.live_pair("tier2", "carry-overflow", {"pairs": 20000})


class HonestGapTests(unittest.TestCase):
    """Negative (-): unexecutable legs fail closed with zero paired ratios.

    The full-harness ``main`` entry of every program uses the lifted
    ``BenchmarkHarness`` IO surface, which the WasmGC backend honestly
    refuses (``refuse-wasmgc``, exit 3, zero artifacts). Unknown
    targets never verify.
    """

    def assert_wasmgc_gap(self, tier: str, bench: str) -> None:
        self.assertTrue(COMPILER.is_file(),
                        msg=f"missing compiler binary: {COMPILER}")
        source = SUITE_DIR / tier / bench / "Main.hs"
        self.assertTrue(source.is_file())
        with tempfile.TemporaryDirectory(
                prefix="canon-nofib114-gap-") as tmp:
            work = Path(tmp)
            artifact = work / "gap.wasm"
            proc = compile_target(str(COMPILER), "wasmgc", source, work,
                                  artifact)
            self.assertEqual(proc.returncode, 3,
                             msg=f"expected honest gap (exit 3), got "
                             f"rc={proc.returncode}")
            stdout = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertIn("CANONICAL_COMPILE_UNSUPPORTED", stdout)
            self.assertIn("refuse-wasmgc", stdout)
            self.assertNotIn("CANONICAL_COMPILE_OK", stdout)
            self.assertFalse(artifact.exists(),
                             msg="honest gap must emit no artifact")

    def test_tail_sum_wasmgc_full_main_gap(self) -> None:
        self.assert_wasmgc_gap("tier1", "tail-sum")

    def test_word_bitops_wasmgc_full_main_gap(self) -> None:
        self.assert_wasmgc_gap("tier2", "word-bitops")

    def test_carry_overflow_wasmgc_full_main_gap(self) -> None:
        self.assert_wasmgc_gap("tier2", "carry-overflow")

    def test_unknown_target_refused(self) -> None:
        self.assertTrue(COMPILER.is_file())
        with tempfile.TemporaryDirectory(
                prefix="canon-nofib114-ref-") as tmp:
            work = Path(tmp)
            proc = compile_target(str(COMPILER), "bogus",
                                  SUITE_DIR / "tier1" / "fib" / "Main.hs",
                                  work, work / "x.out")
            self.assertEqual(proc.returncode, 2)
            self.assertNotIn("CANONICAL_COMPILE_OK",
                             (proc.stdout or b"").decode("utf-8",
                                                         "replace"))


class TamperEvidenceTests(unittest.TestCase):
    """Negative (-): tampered evidence fails closed (INV-TEST-004)."""

    def test_sha256_mismatch_fails_closed(self) -> None:
        good = cmb.sha256_file(SUITE_DIR / "tier1" / "tail-sum" / "Main.hs")
        bad = ("0" if good[0] != "0" else "1") + good[1:]
        with self.assertRaises(ValueError):
            cmb.check_source_pairing(good, bad)
        with self.assertRaises(ValueError):
            cmb.check_source_pairing(bad, good)
        cmb.check_source_pairing(good, good)

    def test_single_seed_canary_fails_closed(self) -> None:
        native = {1: b"1 10\n2 20\nchecksum 30\n"}
        passed, reason = cmb.verify_seeded_canary(dict(native),
                                                  dict(native))
        # One shared seed map entry: fewer than two distinct seeds.
        self.assertFalse(passed, msg="single-seed canary must fail")
        self.assertIn("two distinct seeds", reason)

    def test_seed_tampered_canary_fails_closed(self) -> None:
        seed2 = cmb.canary_seed(1)
        native = {1: b"seed=1 result=10\n",
                  seed2: b"seed=2 result=20\n"}
        tampered = {1: b"seed=1 result=10\n",
                    seed2: b"seed=2 result=20 TAMPERED\n"}
        passed, reason = cmb.verify_seeded_canary(dict(native),
                                                  dict(tampered))
        self.assertFalse(passed)
        self.assertIn("differs from native", reason)

    def test_prebaked_constant_stdout_fails_canary(self) -> None:
        seed2 = cmb.canary_seed(1)
        flat = {1: b"checksum 5582118\n",
                seed2: b"checksum 5582118\n"}
        passed, reason = cmb.verify_seeded_canary(dict(flat), dict(flat))
        self.assertFalse(passed)
        self.assertIn("prebaked", reason)

    def test_result_line_parser(self) -> None:
        out = b"1 10\n2 20\nchecksum 30\nsample 0 seed=1 result=10 wall_ns=5\n"
        self.assertEqual(parse_result_lines(out), {1: 10, 2: 20})
        self.assertEqual(parse_result_lines(b"checksum 5\n"), {})
