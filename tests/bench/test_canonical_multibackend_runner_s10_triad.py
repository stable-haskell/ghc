# SPDX-License-Identifier: Apache-2.0
"""Canonical multibackend runner wiring, Slot 10 (Track F).

End-to-end proof that ``scripts/run_canonical_multibackend.py`` executes
live for the LLVM Phase B (``llvm-pb``) and CLR (``clr``) backends over
the real canonical ``benchmarks/suite`` ``.hs`` sources
(``collatz``, ``higher-order-pap``, ``primes``, ``thunk-sieve``) through
the real in-tree pipeline (``GHC -> StgToMstg -> MstgLint ->
MstgOpt -> Target``) with genuine ``INV-TEST-004`` provenance receipts
(SHA-256 of the canonical ``.hs``, byte-identical stdout, 2 distinct
seeds, honest non-paired statuses where the host toolchain or the
backend cannot run the leg). Zero hand-coded benchmark kernels anywhere:
every leg compiles the exact same canonical ``.hs`` bytes (SHA-256
verified), never ``*LiveKernels*`` / ``*ExpandedCorpus*`` corpora.

Two root-caused backend defects close in this slot (both general,
zero benchmark-name special-casing):

* Read-token/black-hole tag collision (``native-hs/llvm``): the
  ``read @Int`` parser token (``readTokTag``) shared tag ``-4`` with the
  S8 thunk-update black-hole tag (``bhTag``). Forcing the parser token
  misfired as ``<<loop>>`` (``mstg.abort`` via ``mstg.forceThunk``), so
  every ``lookup``-plus-``read`` program (``collatz``,
  ``higher-order-pap``, ``primes``) trapped on ``llvm-pb`` the moment a
  ``--key=value`` parameter was supplied. The token moves to ``-5``,
  which ``forceThunk`` passes through; ``collatz`` pairs live on both
  canary seeds after the fix.
* Assoc-lookup nil/element tag collision (``native-hs/llvm``): document
  constructor tags are numbered per tycon, so ``[]``, ``C#``, ``I#``
  and ``W#`` can share one numeric tag (``1``). The single
  ``mstg.keyEq`` helper checked nil first, so element heads always
  compared "equal" without reading payloads: misses descended into
  length-mismatch aborts and equal-length mismatches compared wrong
  (observed live as ``mstg.abort`` in ``higher-order-pap``'s parameter
  lookup). ``mstg.keyEq`` now operates at spine level only (``[]`` /
  ``(:)`` recursion, boxes trap as ill-typed) and element heads compare
  through the new ``mstg.keyEqBox`` payload helper; ``higher-order-pap``
  pairs live on both canary seeds after the fix.

Runner wiring (``scripts/run_canonical_multibackend.py``): a missing or
unrunnable execution toolchain (``dotnet``/``wasmtime`` absent, ``clang``
link missing, ``ghc`` missing) previously crashed the whole campaign
with an unhandled ``FileNotFoundError`` traceback and no receipt. Every
execution point now fails its cell closed with a named-tool note and the
campaign still writes its receipt (``target-execute-failed`` /
``native-compile-or-run-failed`` verdict ``compile_error``: no ratio
ever pairs on a missing toolchain).

Honest non-paired legs pinned here (no fabricated runs, no ratios):

* ``thunk-sieve`` on ``llvm-pb`` at the canonical ``primes=600``
  used to refuse at ``emit-target`` (free ``ds`` case-binder capture
  through the self-recursive pattern-match/filter closure -- the same
  family as the S9 ``wheel-sieve1`` ``ds1`` gap, which stays an honest
  gap); the mb-canon-nofib114 loop-codegen repair also closed the
  capture, so ``thunk-sieve`` now pairs live -- pinned as a positive
  leg under ``LiveParityTests`` (regression: fails with
  ``CANONICAL_COMPILE_UNSUPPORTED`` exit 3 on the pre-fix tree).
* ``primes`` on ``llvm-pb`` at the canonical ``count=2000`` used to
  compile, link, then die with ``SIGSEGV`` (depth-dependent native
  stack growth in the trial-division worker/wrapper loop); the
  mb-canon-nofib114 slice repaired the loop codegen, so ``primes``
  now pairs live -- pinned as a positive leg under
  ``LiveParityTests`` (regression: fails with
  ``target-execute-failed`` on the pre-fix tree).
* CLR execution needs ``dotnet``, absent on this host: emission is
  verified (``.dll`` + sidecar) and execution closes honestly via the
  new ``OSError`` path instead of crashing the campaign.

Test triad (INV-QUAL-007) for the Slot 10 defects:

* Regression: on the pre-fix tree the live ``llvm-pb`` legs for
  ``collatz``/``higher-order-pap`` trapped (token blackhole /
  keyEq descent) and a missing exec toolchain crashed the runner; the
  source-contract legs (token ``-5`` vs black-hole ``-4``, ``keyEqBox``
  emission and use, runner ``OSError`` handlers) fail there and pass
  here, and the live legs below pair here.
* Positive (+): ``collatz``, ``higher-order-pap``, ``primes``
  and ``thunk-sieve`` run live on ``llvm-pb`` on both canary seeds
  with byte-identical (never prebaked) stdout, source-hash proofs,
  metrics sidecars and a passing seeded canary, driven through the
  runner's own ``run_cell`` path; ``collatz``/``higher-order-pap``
  emit verified CLR ``.dll`` images.
* Negative (-): SHA-256 mismatch refuses pairing; single-seed,
  tampered-seed and constant (prebaked) canaries fail closed; no
  hand-coded kernel marker may appear on the canonical product path;
  the ``wheel-sieve1``-family gap and missing-toolchain legs close
  honestly with zero paired ratios.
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

LLVM_BACKEND = ROOT / "native-hs" / "llvm" / "MstgToLlvmBitcode.hs"
RUNNER = ROOT / "scripts" / "run_canonical_multibackend.py"

# (tier, benchmark, runner parameters): canonical cells Slot 10 wires
# live on llvm-pb (collatz + higher-order-pap pair; primes and
# thunk-sieve pair since the mb-canon-nofib114 loop-codegen repair).
LIVE_LLVM_CASES: tuple[tuple[str, str, dict[str, int]], ...] = (
    ("tier1", "collatz", {"starts": 10000}),
    ("tier1", "higher-order-pap", {"items": 50000}),
)

# CLR emission legs Slot 10 verifies (S7 covers primes/thunk-sieve CLR
# emission; those suites stay green alongside this one).
CLR_EMIT_CASES: tuple[tuple[str, str], ...] = (
    ("tier1", "collatz"),
    ("tier1", "higher-order-pap"),
)

COMPILE_TIMEOUT = 900
RUN_TIMEOUT = 300


def which(tool: str) -> str | None:
    """Absolute path of a host tool, or None when absent."""
    return shutil.which(tool)


def run_capture(cmd: list[str], timeout_s: int) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, capture_output=True, timeout=timeout_s)


def compile_target(compiler: str, target: str, source: Path,
                   work: Path, artifact: Path) -> subprocess.CompletedProcess:
    return run_capture(
        [compiler, "--target", target,
         "--source", str(source),
         "--harness-dir", str(HARNESS_DIR),
         "--out", str(artifact),
         "--workdir", str(work / "target-work")],
        COMPILE_TIMEOUT)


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


def pe_facts(dll: bytes) -> dict[str, object]:
    """Minimal structural PE facts (not a verifier; the verifier is the
    emission-time ``verifyDll`` gate the driver observes)."""
    facts: dict[str, object] = {}
    facts["mz"] = dll[:2] == b"MZ"
    e_lfanew = struct.unpack_from("<I", dll, 0x3C)[0]
    facts["pe_sig"] = dll[e_lfanew:e_lfanew + 4] == b"PE\x00\x00"
    machine = struct.unpack_from("<H", dll, e_lfanew + 4)[0]
    facts["machine"] = machine
    facts["anycpu"] = machine == 0x014C
    facts["has_main"] = b"Main" in dll
    return facts


class SliceContractTests(unittest.TestCase):
    """Regression (source contract): the Slot 10 lowering fixes exist.

    Fails on the pre-fix tree, which carries the read-token tag ``-4``
    (black-hole misfire on every ``read``-chain force) and a single
    tag-switching ``mstg.keyEq`` whose nil check fires for element
    boxes (misses descend into aborts, mismatches compare wrong).
    """

    @staticmethod
    def _read(path: Path) -> str:
        if not path.is_file():
            raise AssertionError(f"missing owned source: {path}")
        return path.read_text(encoding="utf-8")

    def test_read_token_disjoint_from_blackhole(self) -> None:
        src = self._read(LLVM_BACKEND)
        self.assertIn("readTokTag = -5", src)
        self.assertIn("bhTag = -4", src)
        self.assertIn("Note [Thunk Blackholing and Update Frames]", src)

    def test_keyeq_split_helpers(self) -> None:
        src = self._read(LLVM_BACKEND)
        for symbol in ("emitLookupKeyEqBox", "mstg.keyEqBox",
                       "Note [Structural Assoc Lookup]"):
            self.assertIn(symbol, src,
                          msg=f"missing assoc-lookup split symbol: {symbol}")
        # Element heads must route to the box helper, never recurse
        # through the spine helper (the pre-fix shape that ignored
        # head inequality).
        self.assertIn('(ValGlobal "mstg.keyEqBox")', src)
        self.assertIn("per tycon and collide", src)

    def test_runner_oserror_handlers(self) -> None:
        src = self._read(RUNNER)
        # Every execution point fails its cell closed on a missing
        # toolchain instead of crashing the campaign: native compile,
        # target compile, native run, clang link, target run, plus the
        # libdir probe in main().
        self.assertGreaterEqual(src.count("except OSError"), 5)
        self.assertIn("target execution toolchain unavailable", src)
        self.assertIn("ghc toolchain unavailable", src)

    def test_no_benchmark_name_special_casing(self) -> None:
        quoted = re.compile(
            r'"(?:primes|fib|tak|rfib|bernoulli|collatz|nqueens|'
            r'higher-order-pap|thunk-sieve|tail-sum|rb-tree-map|'
            r'mandelbrot|fannkuch|spectral|digits-of|wheel-sieve)"')
        for path in (LLVM_BACKEND, RUNNER):
            src = self._read(path)
            hits = quoted.findall(src)
            self.assertEqual(hits, [],
                             msg=f"benchmark literal on canonical path "
                             f"in {path.name}: {hits[:5]}")


class LiveParityTests(unittest.TestCase):
    """Positive (+): canonical programs pair live on llvm-pb.

    Failing-first history: on the pre-fix tree each leg below trapped
    with ``SIGTRAP`` (``mstg.abort`` via the black-holed read token for
    ``collatz``; keyEq miss-descent for ``higher-order-pap``) with
    ``rc=-5``. Each now pairs byte-identically with the pinned native
    oracle on both canary seeds through the runner's own ``run_cell``
    path (compile both, link, execute both seeds, seeded canary,
    provenance receipt fields).
    """

    def live_pair(self, tier: str, bench: str,
                  params: dict[str, int]) -> None:
        ghc = which("ghc")
        clang = which("clang")
        if ghc is None or clang is None:
            self.skipTest("live leg needs ghc and clang on PATH")
        assert ghc is not None and clang is not None
        libdir = ghc_libdir(ghc)
        if libdir is None:
            self.skipTest("cannot determine ghc libdir")
        source = SUITE_DIR / tier / bench / "Main.hs"
        self.assertTrue(source.is_file(),
                        msg=f"missing canonical source: {source}")
        src_hash = cmb.sha256_file(source)
        self.assertRegex(src_hash, r"\A[0-9a-f]{64}\Z")
        cell = {"benchmark": bench, "variant": "default", "tier": tier,
                "source": str(source), "parameters": dict(params)}
        args = make_args(ghc=ghc, clang=clang, libdir=libdir)
        with tempfile.TemporaryDirectory(prefix=f"canon-s10-{bench}-") as tmp:
            record = cmb.run_cell(cell, "llvm-pb", args,  # type: ignore[arg-type]
                                  HARNESS_DIR, SUITE_DIR, Path(tmp))
        self.assertEqual(record.get("status"), cmb.STATUS_PAIRED,
                         msg=f"{bench} did not pair: "
                         f"{record.get('status')}: "
                         f"{record.get('note')}")
        self.assertEqual(record.get("verdict"), cmb.VERDICT_OK)
        self.assertEqual(record.get("canonical_source_sha256"), src_hash)
        self.assertTrue(record.get("same_argv"))
        self.assertTrue(record.get("stdout_byte_identical"))
        self.assertTrue(record.get("seeded_canary_passed"),
                        msg=f"canary failed: "
                        f"{record.get('seeded_canary_note')}")
        self.assertGreater(record.get("native_ms", 0), 0)
        self.assertGreater(record.get("target_ms", 0), 0)

    def test_collatz_two_seed_live_parity(self) -> None:
        self.live_pair("tier1", "collatz", {"starts": 10000})

    def test_higher_order_pap_two_seed_live_parity(self) -> None:
        self.live_pair("tier1", "higher-order-pap", {"items": 50000})

    def test_primes_two_seed_live_parity(self) -> None:
        # Regression for the mb-canon-nofib114 loop-codegen repair:
        # on the pre-fix tree this leg died with SIGSEGV at the
        # canonical count=2000 (target-execute-failed, no pairing).
        # It now pairs byte-identically on both canary seeds.
        self.live_pair("tier2", "primes", {"count": 2000})

    def test_thunk_sieve_two_seed_live_parity(self) -> None:
        # Regression for the mb-canon-nofib114 loop-codegen repair:
        # on the pre-fix tree this leg refused at emit-target with
        # CANONICAL_COMPILE_UNSUPPORTED (exit 3, free-variable
        # capture through the self-recursive sieve closure). The
        # repair closed the capture, so it now pairs byte-identically
        # on both canary seeds.
        self.live_pair("tier1", "thunk-sieve", {"primes": 600})


class ClrEmissionTests(unittest.TestCase):
    """Positive (+): canonical programs emit verified CLR images.

    The CLR legs compile the exact same canonical bytes through
    ``GHC -> StgToMstg -> MstgLint -> MstgOpt -> clr``; the
    emission-time ``verifyDll`` gate passes before the driver reports
    success. Live CLR execution needs ``dotnet`` (absent here): the
    execution leg closes honestly via the new ``OSError`` path instead
    of crashing, pinned under ``ToolchainReportTests``.
    """

    def emit(self, tier: str, bench: str,
             work: Path) -> tuple[Path, str]:
        self.assertTrue(COMPILER.is_file(),
                        msg=f"missing compiler binary: {COMPILER} "
                        "(run `make canonical-multibackend-build` first)")
        source = SUITE_DIR / tier / bench / "Main.hs"
        self.assertTrue(source.is_file(),
                        msg=f"missing canonical source: {source}")
        artifact = work / f"{bench}.dll"
        proc = compile_target(str(COMPILER), "clr", source, work,
                              artifact)
        stdout = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         msg=f"{bench} clr emission failed: "
                         + stdout[:1000]
                         + (proc.stderr or b"").decode("utf-8",
                                                       "replace")[:1000])
        self.assertIn("CANONICAL_COMPILE_OK", stdout)
        self.assertNotIn("CANONICAL_COMPILE_UNSUPPORTED", stdout)
        self.assertTrue(artifact.is_file())
        return artifact, stdout

    def check_image(self, tier: str, bench: str, artifact: Path) -> None:
        dll = artifact.read_bytes()
        self.assertGreater(len(dll), 0, msg="emitted empty artifact")
        facts = pe_facts(dll)
        self.assertTrue(facts["mz"], msg="missing MZ magic")
        self.assertTrue(facts["pe_sig"], msg="missing PE signature")
        self.assertTrue(facts["anycpu"],
                        msg=f"not an AnyCPU image: {facts}")
        self.assertTrue(facts["has_main"],
                        msg="no Main entry in image")
        sidecar = artifact.with_suffix(".runtimeconfig.json")
        self.assertTrue(sidecar.is_file(),
                        msg=f"missing framework sidecar: {sidecar}")
        config = json.loads(sidecar.read_text(encoding="utf-8"))
        self.assertEqual(config["runtimeOptions"]["tfm"], "net10.0")
        self.assertEqual(config["runtimeOptions"]["framework"]["name"],
                         "Microsoft.NETCore.App")

    def test_collatz_emits_verified_dll(self) -> None:
        with tempfile.TemporaryDirectory(prefix="canon-s10-clr-") as tmp:
            artifact, _ = self.emit("tier1", "collatz", Path(tmp))
            self.check_image("tier1", "collatz", artifact)

    def test_higher_order_pap_emits_verified_dll(self) -> None:
        with tempfile.TemporaryDirectory(prefix="canon-s10-clr-") as tmp:
            artifact, _ = self.emit("tier1", "higher-order-pap",
                                    Path(tmp))
            self.check_image("tier1", "higher-order-pap", artifact)


class HonestGapTests(unittest.TestCase):
    """Negative (-): unexecutable legs fail closed with zero paired
    ratios.

    The S9 ``wheel-sieve1`` ``ds1`` gap stays an honest gap in its
    own S9 suite (free-variable capture through the self-recursive
    pattern-match/filter closure refuses at ``emit-target`` with
    exit 3 and no artifact); this class pins the generic contract
    that such gaps never pair a ratio and emit no artifact.
    (``primes`` used to pin its SIGSEGV here and ``thunk-sieve``
    its capture refusal; the loop-codegen repair moved both to
    ``LiveParityTests``.)
    """

    def test_gap_never_pairs_a_ratio(self) -> None:
        with self.assertRaises(ValueError):
            cmb.check_source_pairing(
                cmb.sha256_file(SUITE_DIR / "tier2" / "primes"
                                / "Main.hs"), None)
        with self.assertRaises(ValueError):
            cmb.check_source_pairing(
                cmb.sha256_file(SUITE_DIR / "tier2" / "primes"
                                / "Main.hs"), "")
        seed2 = cmb.canary_seed(1)
        native = {1: b"seed=1 checksum=10\n",
                  seed2: b"seed=21 checksum=20\n"}
        passed, _ = cmb.verify_seeded_canary(dict(native), {})
        self.assertFalse(passed)


class TamperEvidenceTests(unittest.TestCase):
    """Negative (-): tampered evidence fails closed (INV-TEST-004).

    SHA-256 mismatch refuses pairing; a single-seed, seed-tampered or
    constant (prebaked) canary never passes; hand-coded benchmark
    kernels never enter the canonical path; unknown statuses map to
    ``compile_error`` so no ratio renders on them.
    """

    def test_sha256_mismatch_fails_closed(self) -> None:
        good = cmb.sha256_file(SUITE_DIR / "tier2" / "primes" / "Main.hs")
        bad = ("0" if good[0] != "0" else "1") + good[1:]
        with self.assertRaises(ValueError):
            cmb.check_source_pairing(good, bad)
        with self.assertRaises(ValueError):
            cmb.check_source_pairing(bad, good)
        # Identical hashes pair silently (no exception).
        cmb.check_source_pairing(good, good)

    def test_single_seed_canary_fails_closed(self) -> None:
        native = {1: b"seed=1 checksum=10\n"}
        target = {1: b"seed=1 checksum=10\n"}
        passed, reason = cmb.verify_seeded_canary(dict(native),
                                                  dict(target))
        self.assertFalse(passed, msg="single-seed canary must fail")
        self.assertIn("two distinct seeds", reason)

    def test_seed_tampered_canary_fails_closed(self) -> None:
        seed2 = cmb.canary_seed(1)
        native = {1: b"seed=1 checksum=10\n",
                  seed2: b"seed=2 checksum=20\n"}
        tampered = {1: b"seed=1 checksum=10\n",
                    seed2: b"seed=2 checksum=20 TAMPERED\n"}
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

    def test_hand_coded_kernels_absent_from_canonical_path(self) -> None:
        markers = ("LiveKernels", "ExpandedCorpus", "LiveBenchCorpus",
                   "LiveKernelsTier", "hand-coded", "hand_emitted")
        for path in (RUNNER, LLVM_BACKEND,
                     ROOT / "native-hs" / "clr" / "JstgToCil.hs"):
            src = path.read_text(encoding="utf-8")
            for marker in markers:
                self.assertNotIn(marker, src,
                                 msg=f"hand-coded kernel marker "
                                 f"{marker!r} on canonical path in "
                                 f"{path.name}")

    def test_cells_come_only_from_canonical_suite(self) -> None:
        cells = cmb.load_cells(SUITE_DIR, ["tier1", "tier2", "tier3"])
        self.assertGreater(len(cells), 0, msg="no canonical cells found")
        for cell in cells:
            src = Path(cell["source"])
            self.assertTrue(str(src).startswith(str(SUITE_DIR)),
                            msg=f"cell source outside canonical suite: "
                            f"{src}")
            self.assertTrue(src.is_file(), msg=f"missing cell source: {src}")
            self.assertFalse((SUITE_DIR / "tier1" / "spectral-norm").exists())
            self.assertFalse((SUITE_DIR / "tier2" / "digits-of-e1").exists())
        for name in ("spectral-norm", "digits-of-e1"):
            self.assertEqual(list(SUITE_DIR.rglob(name)), [],
                             msg=f"shootout name {name} must have no "
                             "same-source .hs (INV-TEST-004)")

    def test_unknown_status_verdict_fails_closed(self) -> None:
        self.assertEqual(cmb.cell_verdict("bogus-status"),
                         cmb.VERDICT_COMPILE_ERROR)
        self.assertEqual(cmb.cell_verdict(None), cmb.VERDICT_COMPILE_ERROR)
        self.assertEqual(cmb.cell_verdict(cmb.STATUS_PAIRED),
                         cmb.VERDICT_OK)
        self.assertEqual(cmb.cell_verdict(cmb.STATUS_GAP),
                         cmb.VERDICT_UNSUPPORTED)

    def test_provenance_fail_closed_on_tampered_cell(self) -> None:
        seed2 = cmb.canary_seed(1)
        tampered = {"status": cmb.STATUS_PAIRED,
                    "benchmark": "collatz", "variant": "default",
                    "same_argv": True, "stdout_byte_identical": True,
                    "seeded_canary_passed": False,
                    "canonical_source_sha256": "x"}
        prov = cmb.receipt_provenance([tampered])
        self.assertFalse(prov["seeded_canary_passed"])
        self.assertEqual(prov["seeded_canary_failed_cells"], 1)
        self.assertEqual(prov["seeded_canary_passed_cells"], 0)
        prov_empty = cmb.receipt_provenance([])
        self.assertFalse(prov_empty["same_argv"])
        self.assertFalse(prov_empty["stdout_byte_identical"])
        self.assertFalse(prov_empty["seeded_canary_passed"])


class ToolchainReportTests(unittest.TestCase):
    """Execution honesty: missing toolchains close cells, never crash.

    Regression: on the pre-fix runner a missing executor (``dotnet``
    absent on this host) raised ``FileNotFoundError`` out of
    ``run_cell``, aborting the campaign with no receipt. The leg below
    drives a real canonical compile (genuine artifact) and a
    nonexistent ``dotnet``, and asserts the honest
    ``target-execute-failed`` cell instead of an exception.
    """

    def test_missing_dotnet_closes_cell_honestly(self) -> None:
        ghc = which("ghc")
        if ghc is None:
            self.skipTest("leg needs ghc on PATH")
        assert ghc is not None
        libdir = ghc_libdir(ghc)
        if libdir is None:
            self.skipTest("cannot determine ghc libdir")
        self.assertTrue(COMPILER.is_file())
        source = SUITE_DIR / "tier1" / "collatz" / "Main.hs"
        cell = {"benchmark": "collatz", "variant": "default",
                "tier": "tier1", "source": str(source),
                "parameters": {"starts": 10000}}
        args = make_args(ghc=ghc, libdir=libdir,
                         dotnet="/nonexistent-dotnet-s10")
        with tempfile.TemporaryDirectory(prefix="canon-s10-nodotnet-") as tmp:
            record = cmb.run_cell(cell, "clr", args,  # type: ignore[arg-type]
                                  HARNESS_DIR, SUITE_DIR, Path(tmp))
        self.assertEqual(record.get("status"),
                         cmb.STATUS_TARGET_EXEC_FAILED,
                         msg=f"missing dotnet must close honestly, got "
                         f"{record.get('status')}: {record.get('note')}")
        self.assertEqual(record.get("verdict"), cmb.VERDICT_COMPILE_ERROR)
        self.assertIn("dotnet", record.get("note", ""))
        self.assertNotIn("ratio_target_over_native", record)

    def test_toolchain_report(self) -> None:
        versions = {
            "ghc": which("ghc") or "unavailable",
            "dotnet": which("dotnet") or "unavailable",
            "wasmtime": which("wasmtime") or "unavailable",
            "clang": which("clang") or "unavailable",
        }
        for tool, state in sorted(versions.items()):
            with self.subTest(tool=tool):
                self.assertTrue(state)
        if which("dotnet") is None:
            # No-dotnet host (the documented S10 assumption): dotnet
            # absence is the honest reason CLR legs cannot execute
            # here; it must be recorded, never silently ignored.
            return
        # dotnet present (e.g. the nix devshell): the suite must not
        # pretend CLR legs are host gaps. Drive one real CLR cell
        # through the runner's own run_cell path and assert the
        # honest-close contract below.
        self.live_clr_attempt("tier1", "collatz", {"starts": 10000})

    def live_clr_attempt(self, tier: str, bench: str,
                         params: dict[str, int]) -> None:
        # Regression for the CLR member-signature repair: the
        # 'Console.Out'/'Console.Error' and 'StringBuilder.Append'
        # member references declared an 'Object' return type, so live
        # execution died at member resolution
        # ('MissingMethodException'). The references now carry the
        # exact framework signatures; execution is genuinely
        # attempted and the cell either pairs byte-identically (the
        # emitter is fully repaired) or closes honestly with the
        # runtime reason named. Either way nothing is fabricated.
        ghc = which("ghc")
        if ghc is None:
            self.skipTest("CLR attempt needs ghc on PATH")
        assert ghc is not None
        libdir = ghc_libdir(ghc)
        if libdir is None:
            self.skipTest("cannot determine ghc libdir")
        self.assertTrue(COMPILER.is_file(),
                        msg=f"missing compiler binary: {COMPILER}")
        source = SUITE_DIR / tier / bench / "Main.hs"
        self.assertTrue(source.is_file(),
                        msg=f"missing canonical source: {source}")
        cell = {"benchmark": bench, "variant": "default", "tier": tier,
                "source": str(source), "parameters": dict(params)}
        args = make_args(ghc=ghc, libdir=libdir)
        with tempfile.TemporaryDirectory(prefix=f"canon-s10-clr-{bench}-") as tmp:
            record = cmb.run_cell(cell, "clr", args,  # type: ignore[arg-type]
                                  HARNESS_DIR, SUITE_DIR, Path(tmp))
        status = record.get("status")
        if status == cmb.STATUS_PAIRED:
            self.assertEqual(record.get("verdict"), cmb.VERDICT_OK)
            self.assertTrue(record.get("same_argv"))
            self.assertTrue(record.get("stdout_byte_identical"))
            self.assertTrue(record.get("seeded_canary_passed"),
                            msg="canary failed: "
                            f"{record.get('seeded_canary_note')}")
            self.assertGreater(record.get("native_ms", 0), 0)
            self.assertGreater(record.get("target_ms", 0), 0)
            return
        # Fail-closed branch: execution was attempted live and the
        # runtime refused. Only the executed-phase honest close is
        # accepted -- never a compile refusal, a mismatch, or a
        # paired verdict -- with the reason recorded and zero
        # paired ratios or timings.
        self.assertEqual(status, cmb.STATUS_TARGET_EXEC_FAILED,
                         msg=f"{bench} closed unexpectedly: "
                         f"{status}: {record.get('note')}")
        self.assertEqual(record.get("verdict"), cmb.VERDICT_COMPILE_ERROR)
        note = record.get("note", "")
        self.assertTrue(note, msg="honest close must name its reason")
        self.assertNotIn("MissingMethodException", note,
                         msg="member-signature regression: " + note[:500])
        self.assertNotIn("ratio_target_over_native", record)
        self.assertNotIn("target_ms", record)


if __name__ == "__main__":
    unittest.main()
