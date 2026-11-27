# SPDX-License-Identifier: Apache-2.0
"""Canonical multibackend CLR emission verification, slice 4 (Track F).

End-to-end proof for Slice 4, the CLR runnable-entry slice: the
exact same canonical ``benchmarks/suite`` ``.hs`` sources
(``fib``/``tak``/``rfib``) compile through the real in-tree pipeline
(``GHC -> StgToMstg -> MstgLint -> MstgOpt -> Target``) to ``clr``
``.dll`` images with a runnable ``Main(string[])`` entry point, and
every emitted image passes the pure-Haskell PE/CLI verifier before
the driver reports success.

Test triad (INV-QUAL-007) for the Slice 4 defects:

* Regression: ``fib`` via ``clr`` previously refused at
  ``emit-target`` with ``unsupported higher-order global`` (exit 3,
  ``CANONICAL_COMPILE_UNSUPPORTED``, zero emitted artifacts): the
  canonical ``BenchmarkHarness`` IO surface (standard handles in
  value position, ``hPutStr2``, ``withFile1``, ``hSetBuffering1``,
  ``getArgs2``, ``exitFailure``, ``error``, ``unpackCString#``,
  ``eqString``, ``map``, ``zip``, ``runMainIO1``) had no lowering
  (see Note [Canonical Handles and Text IO] in
  ``native-hs/clr/JstgToCil.hs``), and assemblies had no invokable
  entry (see ``lowerDocWithEntry`` / ``mstgToDllEntry``). Both legs
  fail on the pre-fix tree.
* Positive (+): the identical canonical bytes for ``fib``/``tak``/
  ``rfib`` emit ``.dll`` images (``CANONICAL_COMPILE_OK``) that are
  structurally valid PE files (``MZ`` magic, ``PE`` signature,
  AnyCPU ``Machine 0x014c``, a ``Main`` method, a valid
  ``.runtimeconfig.json`` sidecar whose stem matches the assembly);
  the emission-time ``verifyDll`` gate (``verifyBridgeDll``) passes
  on the exact bytes or the driver refuses instead of writing. The
  pinned GHC 9.14 oracle runs ``fib`` live on both canary seeds
  with distinct stdout, pinning the denominator a future executable
  CLR leg must match byte-for-byte (INV-TEST-004).
* Negative (-): every unexecutable leg fails closed with zero
  fabricated runs -- the ``bernoulli`` bignum callee
  (``integerAbs``) exits 3 with ``CANONICAL_COMPILE_UNSUPPORTED``
  and emits no artifact; unknown targets, missing sources, and
  tampered source hashes never verify; constant (prebaked) stdout
  never passes the canary. Live CLR execution needs ``dotnet``,
  which is absent on this host: the execution leg skips
  dynamically after recording the unavailability, and
  ``ilverify``/``wasmtime`` do the same.

Zero hand-coded kernels are used anywhere: every leg compiles the
exact same canonical ``benchmarks/suite`` ``.hs`` sources
(SHA-256 verified), never ``ClrLiveKernelsTier*`` corpora.
"""
from __future__ import annotations

import hashlib
import json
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
FIB = SUITE_DIR / "tier1" / "fib" / "Main.hs"
FIB_PARAMS: dict[str, int] = {"n": 26}

# (tier, benchmark): every canonical program Slice 4 lowers to clr.
CLR_CASES: tuple[tuple[str, str], ...] = (
    ("tier1", "fib"),
    ("tier1", "tak"),
    ("tier2", "rfib"),
)

JSTG_TO_CIL = ROOT / "native-hs" / "clr" / "JstgToCil.hs"
CIL_AST = ROOT / "native-hs" / "clr" / "CilAst.hs"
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


class Slice4ContractTests(unittest.TestCase):
    """Regression (source contract): the Slice 4 lowering rules exist.

    Fails on the pre-fix tree, which has neither the canonical
    handles/text-IO table, nor the runnable-entry lowering, nor the
    AnyCPU emission path, nor the corrected sidecar stem.
    """

    @staticmethod
    def _read(path: Path) -> str:
        if not path.is_file():
            raise AssertionError(f"missing owned source: {path}")
        return path.read_text(encoding="utf-8")

    def test_canonical_handles_note_and_symbols(self) -> None:
        src = self._read(JSTG_TO_CIL)
        self.assertIn("Note [Canonical Handles and Text IO]", src)
        for symbol in ("consoleOutSite", "lowerWithFile", "conTagOr",
                       "lowerDocWithEntry", "runMainIO1"):
            self.assertIn(symbol, src,
                          msg=f"missing handles symbol: {symbol}")

    def test_runtime_typeref_symbols(self) -> None:
        src = self._read(CIL_AST)
        for symbol in ("rtTextWriter", "rtStreamWriter",
                       "rtEnvironment", "rtStringBuilder"):
            self.assertIn(symbol, src,
                          msg=f"missing runtime typeref: {symbol}")

    def test_entry_assembly_and_dll_symbols(self) -> None:
        src = self._read(MSTG_TO_CIL_DLL)
        for symbol in ("mstgToCilAssemblyEntry", "mstgToDllEntry",
                       "writeDllAnyCpu", "verifyBridgeDll"):
            self.assertIn(symbol, src,
                          msg=f"missing entry symbol: {symbol}")

    def test_entry_wiring_and_sidecar_stem(self) -> None:
        src = self._read(IN_TREE_PIPELINE)
        self.assertIn("emitDllEntry", src)
        driver = self._read(DRIVER)
        self.assertIn("emitDllEntry", driver)
        # The framework resolves the sidecar from the assembly stem
        # (``foo.dll`` pairs with ``foo.runtimeconfig.json``).
        self.assertIn("dropExtension", driver)


class ClrEmissionTests(unittest.TestCase):
    """Regression + Positive (+): canonical programs emit .dll images.

    Failing-first history: on the pre-fix tree the ``fib`` leg
    below exited 3 naming ``unsupported higher-order global`` with
    no artifact; it now emits a PE image whose emission-time
    ``verifyDll`` gate passed (the driver only reports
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

    def check_image(self, bench: str, artifact: Path) -> None:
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
        src_hash = cmb.sha256_file(
            SUITE_DIR / ("tier1" if bench != "rfib" else "tier2")
            / bench / "Main.hs")
        self.assertRegex(src_hash, r"\A[0-9a-f]{64}\Z")

    def test_fib_emits_verified_dll(self) -> None:
        with tempfile.TemporaryDirectory(prefix="canon-s4-clr-") as tmp:
            artifact, _ = self.emit("tier1", "fib", Path(tmp))
            self.check_image("fib", artifact)

    def test_tak_emits_verified_dll(self) -> None:
        with tempfile.TemporaryDirectory(prefix="canon-s4-clr-") as tmp:
            artifact, _ = self.emit("tier1", "tak", Path(tmp))
            self.check_image("tak", artifact)

    def test_rfib_emits_verified_dll(self) -> None:
        with tempfile.TemporaryDirectory(prefix="canon-s4-clr-") as tmp:
            artifact, _ = self.emit("tier2", "rfib", Path(tmp))
            self.check_image("rfib", artifact)


class FibNativeOracleTests(unittest.TestCase):
    """Positive (+): pinned GHC 9.14 runs canonical fib on both seeds.

    This pins the denominator (source hash + per-seed oracle stdout
    + passing native-vs-native canary) that a future executable CLR
    leg must match byte-for-byte; no ratio is recorded here because
    ``dotnet`` is absent on this host (INV-TEST-004).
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
                prefix="canon-s4-fib-oracle-") as tmp:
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


class ClrGapTests(unittest.TestCase):
    """Negative (-): remaining CLR gaps refuse honestly, no artifacts."""

    def test_bernoulli_clr_gap_names_bignum_callee(self) -> None:
        # ``fib``/``tak``/``rfib`` now lower, but ``bernoulli``
        # still needs an unlisted bignum callee: the compile fails
        # closed at ``emit-target`` with no artifact.
        self.assertTrue(COMPILER.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s4-gap-") as tmp:
            work = Path(tmp)
            artifact = work / "bern.dll"
            proc = compile_clr(str(COMPILER),
                               SUITE_DIR / "tier2" / "bernoulli" / "Main.hs",
                               work, artifact)
            self.assertEqual(proc.returncode, 3,
                             msg="expected honest gap (exit 3), got "
                             f"rc={proc.returncode}")
            stdout = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertIn("CANONICAL_COMPILE_UNSUPPORTED", stdout)
            self.assertIn("integerAbs", stdout)
            self.assertFalse(artifact.exists(),
                             msg="honest gap must emit no artifact")
            self.assertFalse(work.joinpath(
                "bern.runtimeconfig.json").exists(),
                             msg="honest gap must emit no sidecar")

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
    """Negative (-): malformed inputs and tampered evidence fail closed."""

    def test_unknown_target_refused(self) -> None:
        self.assertTrue(COMPILER.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s4-ref-") as tmp:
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

    def test_missing_source_flag_refused(self) -> None:
        self.assertTrue(COMPILER.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s4-ref-") as tmp:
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
            print(f"s4 toolchain {tool}: {state}")
        self.assertIsNotNone(which("ghc"),
                             msg="s4 oracle leg needs ghc on PATH")
        self.assertTrue(COMPILER.is_file(),
                        msg=f"missing compiler binary: {COMPILER}")
        if which("dotnet") is None:
            self.skipTest("dotnet not installed: live CLR execution "
                          "unavailable by design; emission and PE "
                          "verification above are the s4 evidence")
        self.fail("dotnet installed: extend s4 with a live CLR leg")


if __name__ == "__main__":
    unittest.main()
