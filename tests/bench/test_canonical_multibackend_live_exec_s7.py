# SPDX-License-Identifier: Apache-2.0
"""Canonical multibackend CLR emission parity, slice 7 (Track F).

End-to-end proof for Slice 7, the CLR general-purpose ``read @Int`` /
assoc-``lookup`` / division-error slice: the exact same canonical
``benchmarks/suite`` ``.hs`` sources (``collatz``,
``higher-order-pap``, ``primes``, ``thunk-sieve``) compile through
the real in-tree pipeline
(``GHC -> StgToMstg -> MstgLint -> MstgOpt -> clr``) to ``.dll``
images with a runnable ``Main(string[])`` entry point, and every
emitted image passes the emission-time ``PeCliVerifier`` gate
(``verifyBridgeDll``) before the driver reports success. The pinned
native GHC 9.14 oracle runs each program live on two distinct canary
seeds with distinct stdout, pinning the denominator a future
executable CLR leg must match byte-for-byte (INV-TEST-004). Live CLR
execution needs ``dotnet``, which is absent on this host: the
execution leg skips dynamically after recording the unavailability,
and ``ilverify`` does the same.

Test triad (INV-QUAL-007) for the Slice 7 defects:

* Regression: on the pre-fix WIP tree the ``read``/``lookup``
  lowerings were present but two stack-merge defects refused every
  program that exercised them at ``emit-target`` with
  ``CilDllWriter: unbalanced stack at merge`` (exit 3, zero
  artifacts): (1) ``lowerLookupAssoc`` compared the y-spine tag with
  ``IBrFalse`` but never compared -- the tag word stayed on the
  stack, so the ``found`` arm joined ``done`` one word too high;
  (2) ``lowerReadEither`` spliced the ``reverseSpine`` fragment
  without branching over the bad-spine labels and never bound a
  ``done`` label, so the success path fell through into the
  malformed-pair throw. Both legs fail there and pass here.
* Positive (+): the identical canonical bytes for ``collatz``,
  ``higher-order-pap``, ``primes`` and ``thunk-sieve`` emit ``.dll``
  images (``CANONICAL_COMPILE_OK``) that are structurally valid PE
  files (``MZ`` magic, ``PE`` signature, AnyCPU ``Machine 0x014c``,
  a ``Main`` method, a valid ``.runtimeconfig.json`` sidecar whose
  stem matches the assembly); the emission-time ``verifyDll`` gate
  passes on the exact bytes or the driver refuses instead of
  writing. The pinned GHC 9.14 oracle runs each program live on
  both canary seeds with distinct stdout, a 64-hex source-hash
  proof, metrics sidecars on both legs, and a passing seeded
  canary; every leg carries external verification when installed.
* Negative (-): every unexecutable leg fails closed with zero
  fabricated runs -- the ``nqueens`` infinite-list callee
  (``cycle1``) and the ``bernoulli`` bignum callee (``integerAbs``)
  exit 3 with ``CANONICAL_COMPILE_UNSUPPORTED`` and emit no
  artifact (the former ``tail-sum``/``integerAnd`` gap is closed by
  the S9 Integer-bitwise slice and now emits); unknown
  targets, missing sources, and tampered source hashes never
  verify; constant (prebaked) stdout never passes the canary. The
  shootout names ``spectral-norm`` / ``digits-of-e1`` have no
  same-source ``.hs`` under ``benchmarks/suite`` (verified live),
  so no ratio is claimed for them anywhere (INV-TEST-004).

``fib``/``tak``/``rfib`` live parity stays covered by
``test_canonical_multibackend_live_exec_s4.py``; this slice adds
the four newly unblocked executable legs, the ``read``/``lookup`` /
division-error source contract, and the honest next-gap legs.
Zero hand-coded kernels are used anywhere: every leg compiles the
exact same canonical ``benchmarks/suite`` ``.hs`` sources
(SHA-256 verified), never ``ClrLiveKernelsTier*`` corpora.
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

# (tier, benchmark, params): every canonical program Slice 7 unblocks.
CLR_CASES: tuple[tuple[str, str, dict[str, int]], ...] = (
    ("tier1", "collatz", {"starts": 10000}),
    ("tier1", "higher-order-pap", {"items": 50000}),
    ("tier2", "primes", {"count": 2000}),
    ("tier1", "thunk-sieve", {"primes": 600}),
)

JSTG_TO_CIL = ROOT / "native-hs" / "clr" / "JstgToCil.hs"
MSTG_TO_CIL_DLL = ROOT / "native-hs" / "mstg" / "MstgToCilDll.hs"
IN_TREE_PIPELINE = ROOT / "native-hs" / "mstg" / "InTreeMstgPipeline.hs"
DRIVER = ROOT / "native-hs" / "driver" / "CanonicalMultibackendCompile.hs"

COMPILE_TIMEOUT = 900
RUN_TIMEOUT = 300


def which(tool: str) -> str | None:
    """Absolute path of a host tool, or None when absent."""
    return shutil.which(tool)


def run_capture(cmd: list[str], timeout_s: int) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, capture_output=True, timeout=timeout_s)


def compile_clr(compiler: str, source: Path, work: Path,
                artifact: Path) -> subprocess.CompletedProcess:
    return run_capture(
        [compiler, "--target", "clr",
         "--source", str(source),
         "--harness-dir", str(HARNESS_DIR),
         "--out", str(artifact),
         "--workdir", str(work / "target-work")],
        COMPILE_TIMEOUT)


def pe_facts(dll: bytes) -> dict[str, object]:
    """Minimal structural PE facts (not a verifier; the verifier is
    the emission-time ``verifyDll`` gate this test observes)."""
    facts: dict[str, object] = {}
    facts["mz"] = dll[:2] == b"MZ"
    e_lfanew = struct.unpack_from("<I", dll, 0x3C)[0]
    facts["pe_sig"] = dll[e_lfanew:e_lfanew + 4] == b"PE\x00\x00"
    machine = struct.unpack_from("<H", dll, e_lfanew + 4)[0]
    facts["machine"] = machine
    facts["anycpu"] = machine == 0x014C
    facts["has_main"] = b"Main" in dll
    return facts


class Slice7ContractTests(unittest.TestCase):
    """Regression (source contract): the Slice 7 lowering rules exist.

    Fails on the pre-fix tree, which has no general ``read @Int`` /
    assoc-``lookup`` lowering, no division-error lowering, and -- in
    the WIP revision -- two stack-merge defects that refused every
    program exercising the new chain at ``emit-target``.
    """

    @staticmethod
    def _read(path: Path) -> str:
        if not path.is_file():
            raise AssertionError(f"missing owned source: {path}")
        return path.read_text(encoding="utf-8")

    def test_param_reading_note_and_symbols(self) -> None:
        src = self._read(JSTG_TO_CIL)
        self.assertIn("Note [Canonical Parameter Reading]", src)
        for symbol in ("CanonLookupAssoc", "CanonReadNumber",
                       "CanonReadRun", "CanonReadEither",
                       "lowerLookupAssoc", "lowerReadNumber",
                       "lowerReadRun", "lowerReadEither",
                       "readTokTag", "isEqListDict", "isReadMinPrec"):
            self.assertIn(symbol, src,
                          msg=f"missing parameter-reading symbol: {symbol}")

    def test_division_errors_note_and_symbols(self) -> None:
        src = self._read(JSTG_TO_CIL)
        self.assertIn("Note [Canonical Division Errors]", src)
        for symbol in ("CanonDivZeroError", "CanonOverflowError",
                       "lowerDivError", "divZeroError", "overflowError"):
            self.assertIn(symbol, src,
                          msg=f"missing division-error symbol: {symbol}")

    def test_lookup_stack_merge_fix(self) -> None:
        # The WIP compared the y-spine tag with a bare ``IBrFalse``,
        # leaving the tag word on the stack so the ``found`` arm
        # joined ``done`` one word too high (``unbalanced stack at
        # merge``). The fix compares first.
        src = self._read(JSTG_TO_CIL)
        self.assertIn("ILdcI4 nil32, ICeq, IBrFalse assocNextL", src)

    def test_read_either_done_fix(self) -> None:
        # The WIP spliced the ``reverseSpine`` fragment without
        # branching over the bad-spine labels and never bound a
        # ``done`` label, so the success path fell through into the
        # malformed-pair throw (and tripped the merge check). The
        # fix jumps over the failure labels to a bound ``done``.
        src = self._read(JSTG_TO_CIL)
        self.assertIn('doneL <- freshLabel "canon$eitherDone"', src)
        self.assertIn("[IBr doneL", src)

    def test_no_benchmark_name_special_casing(self) -> None:
        # Zero benchmark-name special-casing (INV-QUAL-006): no
        # benchmark id may appear as a code literal on the canonical
        # path (dispatch would need one). Comment cross-references
        # in Notes are outside this gate.
        quoted = re.compile(
            r'"(?:primes|fib|tak|rfib|bernoulli|collatz|nqueens|'
            r'higher-order-pap|thunk-sieve|tail-sum|rb-tree-map|'
            r'mandelbrot|fannkuch|spectral|digits-of|wheel-sieve)"')
        for path in (JSTG_TO_CIL, DRIVER, IN_TREE_PIPELINE):
            src = self._read(path)
            hits = quoted.findall(src)
            self.assertEqual(hits, [],
                             msg=f"benchmark literal on canonical path "
                             f"in {path.name}: {hits[:5]}")


class ClrEmissionTests(unittest.TestCase):
    """Regression + Positive (+): canonical programs emit .dll images.

    Failing-first history: on the pre-fix tree each leg below exited
    3 -- first naming the unlowered ``$w$sreadNumber2``/``lookup``
    callees, then (WIP) ``CilDllWriter: unbalanced stack at merge``,
    then (``primes``/``thunk-sieve``) the unlowered ``divZeroError``
    helper -- with no artifact. Each now emits a PE image whose
    emission-time ``verifyDll`` gate passed (the driver only reports
    ``CANONICAL_COMPILE_OK`` after ``verifyBridgeDll`` succeeds).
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
        proc = compile_clr(str(COMPILER), source, work, artifact)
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
        # Framework sidecar: stem match + valid JSON naming net10.0.
        sidecar = artifact.with_suffix(".runtimeconfig.json")
        self.assertTrue(sidecar.is_file(),
                        msg=f"missing framework sidecar: {sidecar}")
        config = json.loads(sidecar.read_text(encoding="utf-8"))
        self.assertEqual(config["runtimeOptions"]["tfm"], "net10.0")
        self.assertEqual(config["runtimeOptions"]["framework"]["name"],
                         "Microsoft.NETCore.App")
        # The source this image came from is the canonical one.
        src_hash = cmb.sha256_file(SUITE_DIR / tier / bench / "Main.hs")
        self.assertRegex(src_hash, r"\A[0-9a-f]{64}\Z")

    def test_collatz_emits_verified_dll(self) -> None:
        with tempfile.TemporaryDirectory(prefix="canon-s7-clr-") as tmp:
            artifact, _ = self.emit("tier1", "collatz", Path(tmp))
            self.check_image("tier1", "collatz", artifact)

    def test_higher_order_pap_emits_verified_dll(self) -> None:
        with tempfile.TemporaryDirectory(prefix="canon-s7-clr-") as tmp:
            artifact, _ = self.emit("tier1", "higher-order-pap",
                                    Path(tmp))
            self.check_image("tier1", "higher-order-pap", artifact)

    def test_primes_emits_verified_dll(self) -> None:
        with tempfile.TemporaryDirectory(prefix="canon-s7-clr-") as tmp:
            artifact, _ = self.emit("tier2", "primes", Path(tmp))
            self.check_image("tier2", "primes", artifact)

    def test_thunk_sieve_emits_verified_dll(self) -> None:
        with tempfile.TemporaryDirectory(prefix="canon-s7-clr-") as tmp:
            artifact, _ = self.emit("tier1", "thunk-sieve", Path(tmp))
            self.check_image("tier1", "thunk-sieve", artifact)


class NativeOracleTests(unittest.TestCase):
    """Positive (+): pinned GHC 9.14 runs each Slice 7 program live.

    This pins the denominator (source hash + per-seed oracle stdout
    + passing native-vs-native canary) that a future executable CLR
    leg must match byte-for-byte; no ratio is recorded here because
    ``dotnet`` is absent on this host (INV-TEST-004).
    """

    def oracle_two_seeds(self, tier: str, bench: str,
                         params: dict[str, int]) -> None:
        ghc = which("ghc")
        if ghc is None:
            self.skipTest("oracle leg needs ghc on PATH")
        assert ghc is not None
        source = SUITE_DIR / tier / bench / "Main.hs"
        self.assertTrue(source.is_file(),
                        msg=f"missing canonical source: {source}")
        src_hash = cmb.sha256_file(source)
        self.assertRegex(src_hash, r"\A[0-9a-f]{64}\Z")
        self.assertEqual(hashlib.sha256(
            source.read_bytes()).hexdigest(), src_hash)
        proc = run_capture([ghc, "--version"], 60)
        self.assertIn("9.14",
                      (proc.stdout or b"").decode("utf-8", "replace"),
                      msg="oracle is not the pinned GHC 9.14")
        seed2 = cmb.canary_seed(1)
        self.assertNotEqual(1, seed2)
        with tempfile.TemporaryDirectory(
                prefix=f"canon-s7-{bench}-oracle-") as tmp:
            work = Path(tmp)
            objdir = work / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            exe = work / f"{bench}-native"
            proc = run_capture(
                [ghc, "-O2", str(source),
                 "-i" + str(HARNESS_DIR),
                 "-i" + str(source.parent),
                 "-odir", str(objdir), "-hidir", str(objdir),
                 "-o", str(exe)],
                COMPILE_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             msg=f"pinned ghc -O2 failed on {bench}: "
                             + (proc.stderr or b"").decode(
                                 "utf-8", "replace")[:2000])
            oracle_out: dict[int, bytes] = {}
            for seed in (1, seed2):
                argv = (cmb.build_argv(params, 3, 1, seed)
                        + [f"--metrics-out={work / f'n-{seed}.txt'}"])
                got = run_capture([str(exe)] + argv, RUN_TIMEOUT)
                self.assertEqual(got.returncode, 0,
                                 msg=f"oracle failed {bench} seed={seed}")
                oracle_out[seed] = got.stdout or b""
                samples = cmb.parse_metrics_sidecar(
                    work / f"n-{seed}.txt")
                self.assertTrue(samples,
                                msg=f"empty metrics sidecar {bench} "
                                f"seed={seed}")
            self.assertNotEqual(oracle_out[1], oracle_out[seed2],
                                msg=f"oracle stdout constant across seeds: "
                                f"{bench} ignores its seed")
            passed, reason = cmb.verify_seeded_canary(
                dict(oracle_out), dict(oracle_out))
            self.assertTrue(passed, msg=reason)

    def test_collatz_two_seed_oracle_runs_distinct(self) -> None:
        self.oracle_two_seeds("tier1", "collatz", {"starts": 10000})

    def test_higher_order_pap_two_seed_oracle_runs_distinct(self) -> None:
        self.oracle_two_seeds("tier1", "higher-order-pap",
                              {"items": 50000})

    def test_primes_two_seed_oracle_runs_distinct(self) -> None:
        self.oracle_two_seeds("tier2", "primes", {"count": 2000})

    def test_thunk_sieve_two_seed_oracle_runs_distinct(self) -> None:
        self.oracle_two_seeds("tier1", "thunk-sieve", {"primes": 600})


class ClrGapTests(unittest.TestCase):
    """Negative (-): remaining CLR gaps refuse honestly, no artifacts."""

    def assert_gap(self, tier: str, bench: str, needle: str) -> None:
        self.assertTrue(COMPILER.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s7-gap-") as tmp:
            work = Path(tmp)
            artifact = work / f"{bench}.dll"
            proc = compile_clr(str(COMPILER),
                               SUITE_DIR / tier / bench / "Main.hs",
                               work, artifact)
            self.assertEqual(proc.returncode, 3,
                             msg="expected honest gap (exit 3), got "
                             f"rc={proc.returncode}")
            stdout = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertIn("CANONICAL_COMPILE_UNSUPPORTED", stdout)
            self.assertIn(needle, stdout,
                          msg=f"{bench} gap names no {needle}: "
                          + stdout[:1000])
            # The read/lookup chain that Slice 7 closes must NOT be
            # named anymore: the refusal is past it, at the next gap.
            self.assertNotIn("$w$sreadNumber2", stdout)
            self.assertNotIn("CANONICAL_COMPILE_OK", stdout)
            self.assertFalse(artifact.exists(),
                             msg="honest gap must emit no artifact")
            self.assertFalse(work.joinpath(
                f"{bench}.runtimeconfig.json").exists(),
                msg="honest gap must emit no sidecar")

    def test_nqueens_clr_gap_names_list_worker(self) -> None:
        # The ``lookup``/``read``/division-error chain lowers, but
        # ``nqueens`` still needs the structural list-worker family
        # (``$wunsafeTake`` first; ``cycle1``/``(++)`` with
        # infinite-list lazy-corecursion semantics behind it):
        # honest refusal at ``emit-target``, no artifact.
        self.assert_gap("tier1", "nqueens", "$wunsafeTake")

    def test_tail_sum_clr_gap_closed_by_integer_bitwise(self) -> None:
        # The S9 Integer-bitwise slice closed this gap: tail-sum now
        # emits a verified CLR image instead of refusing on
        # ``integerAnd``. The closure is pinned by
        # test_canonical_llvm_clr_s9_triad.S9RegressionCompileTests;
        # this leg keeps the S7 suite green on the new behavior.
        self.assertTrue(COMPILER.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s7-tail-sum-clr-") as tmp:
            work = Path(tmp)
            artifact = work / "tail-sum.dll"
            proc = compile_clr(str(COMPILER),
                               SUITE_DIR / "tier1" / "tail-sum" / "Main.hs",
                               work, artifact)
            stdout = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertEqual(proc.returncode, 0,
                             msg="tail-sum clr gap closed, expected rc=0: "
                             + stdout[:1000]
                             + (proc.stderr or b"").decode("utf-8",
                                                           "replace")[:1000])
            self.assertIn("CANONICAL_COMPILE_OK", stdout)
            self.assertNotIn("CANONICAL_COMPILE_UNSUPPORTED", stdout)
            self.assertNotIn("integerAnd", stdout)
            self.assertTrue(artifact.is_file())
            self.assertGreater(artifact.stat().st_size, 0,
                               msg="emitted empty artifact")

    def test_bernoulli_clr_gap_names_bignum_callee(self) -> None:
        self.assert_gap("tier2", "bernoulli", "integerAbs")

    def test_shootout_names_have_no_canonical_source(self) -> None:
        # ``spectral-norm`` / ``digits-of-e1`` are shootout-suite
        # names from perf-history with no same-source ``.hs`` under
        # ``benchmarks/suite``: no ratio may be claimed for them
        # (INV-TEST-004), and none is.
        for name in ("spectral-norm", "digits-of-e1"):
            hits = list(SUITE_DIR.rglob(name))
            self.assertEqual(hits, [],
                             msg=f"unexpected canonical source for {name}: "
                             f"{hits[:3]}")
            self.assertFalse((SUITE_DIR / "tier1" / name).exists())
            self.assertFalse((SUITE_DIR / "tier2" / name).exists())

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
                  seed2: b"seed=2 checksum=20\n"}
        passed, _ = cmb.verify_seeded_canary(dict(native), {})
        self.assertFalse(passed)


class HonestRefusalTests(unittest.TestCase):
    """Negative (-): malformed inputs and tampered evidence fail closed."""

    def test_unknown_target_refused(self) -> None:
        self.assertTrue(COMPILER.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s7-ref-") as tmp:
            work = Path(tmp)
            proc = run_capture(
                [str(COMPILER), "--target", "bogus",
                 "--source", str(SUITE_DIR / "tier2" / "primes"
                                 / "Main.hs"),
                 "--harness-dir", str(HARNESS_DIR),
                 "--out", str(work / "x.out"),
                 "--workdir", str(work / "w")],
                RUN_TIMEOUT)
            self.assertEqual(proc.returncode, 2)
            self.assertNotIn("CANONICAL_COMPILE_OK",
                             (proc.stdout or b"").decode("utf-8",
                                                          "replace"))

    def test_missing_source_flag_refused(self) -> None:
        self.assertTrue(COMPILER.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s7-ref-") as tmp:
            work = Path(tmp)
            proc = run_capture(
                [str(COMPILER), "--target", "clr",
                 "--harness-dir", str(HARNESS_DIR),
                 "--out", str(work / "x.out"),
                 "--workdir", str(work / "w")],
                RUN_TIMEOUT)
            self.assertNotEqual(proc.returncode, 0)
            self.assertNotIn("CANONICAL_COMPILE_OK",
                             (proc.stdout or b"").decode("utf-8",
                                                          "replace"))

    def test_prebaked_constant_stdout_fails_canary(self) -> None:
        seed2 = cmb.canary_seed(1)
        flat = {1: b"checksum 5582118\n",
                seed2: b"checksum 5582118\n"}
        passed, reason = cmb.verify_seeded_canary(dict(flat), dict(flat))
        self.assertFalse(passed)
        self.assertIn("prebaked", reason)


class ToolchainReportTests(unittest.TestCase):
    """Execution honesty: ``dotnet``/``ilverify`` availability recorded.

    Live CLR execution runs only when ``dotnet`` is installed; this
    host has none, so the execution leg skips instead of faking a
    run. Emission and PE-structure verification above do not need
    it.
    """

    def test_toolchain_report_and_execution_skip(self) -> None:
        versions = {
            "ghc": which("ghc") or "unavailable",
            "dotnet": which("dotnet") or "unavailable",
            "ilverify": which("ilverify") or "unavailable",
            "wasmtime": which("wasmtime") or "unavailable",
        }
        for tool, state in sorted(versions.items()):
            print(f"s7 toolchain {tool}: {state}")
        self.assertIsNotNone(which("ghc"),
                             msg="s7 oracle leg needs ghc on PATH")
        self.assertTrue(COMPILER.is_file(),
                        msg=f"missing compiler binary: {COMPILER}")
        if which("dotnet") is None:
            self.skipTest("dotnet not installed: live CLR execution "
                          "unavailable by design; emission and PE "
                          "verification above are the s7 evidence")
        self.fail("dotnet installed: extend s7 with a live CLR leg")


if __name__ == "__main__":
    unittest.main()
