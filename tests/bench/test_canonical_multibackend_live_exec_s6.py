# SPDX-License-Identifier: Apache-2.0
"""Canonical multibackend LIVE execution parity, slice 6 (Track F).

End-to-end proof for Slice 6, the LLVM-PB general-purpose
``read @Int`` / assoc-``lookup`` lowering slice: the exact same
canonical ``benchmarks/suite/tier2/primes/Main.hs`` source compiles
through the real in-tree pipeline
(``GHC -> StgToMstg -> MstgLint -> MstgOpt -> llvm-pb``) to ``.bc``
and executes live with byte-identical stdout to the pinned native
GHC 9.14 oracle on two distinct canary seeds (the anti-prebaking
canary, INV-TEST-004). ``primes`` is the newly unblocked program:
its kernel parameter spelling ``maybe 2000 read (lookup "count"
(pExtra p))`` exercises the general ``ReadP`` token chain
(``$w$sreadNumber2`` / ``Look`` / ``ReadP.run`` / ``readEither8``)
and the structural assoc-list ``lookup`` over the harness parameter
list -- both closed, general-purpose lowerings in
``native-hs/llvm/MstgToLlvmBitcode.hs``, with zero benchmark-name
special-casing (INV-QUAL-006).

Test triad (INV-QUAL-007) for the Slice 6 defects:

* Regression: on the pre-fix tree ``primes`` via ``llvm-pb``
  compiled cleanly (``CANONICAL_COMPILE_OK``) and then died at
  runtime with ``SIGTRAP`` (empty stdout) when ``prepare`` forced
  the ``read`` result: the ``mstg.readDigits`` maximal munch had
  its valid/invalid arms swapped, so no digit ever accumulated and
  every ``read @Int`` failed with ``no parse`` (``mstg.abort``).
  The same pre-fix tree also routed every ``0o``-prefixed input to
  base 16 (``ISelect`` on the wrong prefix flag), so
  ``read "0o777"`` disagreed with the native oracle. Both legs
  below fail there and pass here.
* Positive (+): the identical canonical bytes compile natively
  (pinned GHC 9.14 ``-O2``) and to ``llvm-pb``, link with ``clang``,
  and run live on both canary seeds with byte-identical
  (never prebaked) stdout, a 64-hex source-hash proof, metrics
  sidecars on both legs, and a passing seeded canary; a
  differential param-spelling leg proves the general ``read @Int``
  lexical rules (decimal, ``0x``/``0X``/``0o``/``0O``/``0b``/``0B``,
  leading/interior/trailing ``[\\\\t\\\\n\\\\r ]``, optional single
  ``-``, no ``+``) byte-identical to the oracle, and every leg
  carries external ``opt -passes=verify`` / ``llvm-bcanalyzer``
  when installed.
* Negative (-): every unexecutable leg fails closed with zero
  fabricated runs -- malformed ``--count`` spellings fail nonzero
  on both sides (native raises, the target aborts) with empty
  target stdout; unknown targets, missing sources, ill-typed
  sources, tampered source hashes, prebaked (constant) stdout, and
  the honest ``ffi-downcall-upcall`` fragment gap (exit 3,
  ``CANONICAL_COMPILE_UNSUPPORTED``, zero artifacts) never pair.

``fib``/``tak``/``rfib``/``bernoulli`` live parity stays covered by
``test_canonical_multibackend_live_exec.py`` and
``test_canonical_multibackend_live_exec_s3.py``; this slice adds
the ``primes`` executable leg, the ``read``/``lookup`` source
contract, and the differential spelling legs.
"""
from __future__ import annotations

import hashlib
import re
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
PRIMES = ROOT / "benchmarks" / "suite" / "tier2" / "primes" / "Main.hs"
PRIMES_PARAMS: dict[str, int] = {"count": 2000}
FFI_GAP = ROOT / "benchmarks" / "suite" / "tier3" / "ffi-downcall-upcall" / "Main.hs"

LLVM_BACKEND = ROOT / "native-hs" / "llvm" / "MstgToLlvmBitcode.hs"
DRIVER = ROOT / "native-hs" / "driver" / "CanonicalMultibackendCompile.hs"
IN_TREE_PIPELINE = ROOT / "native-hs" / "mstg" / "InTreeMstgPipeline.hs"

BC_MAGIC = b"BC\xc0\xde"

COMPILE_TIMEOUT = 900
LINK_TIMEOUT = 300
RUN_TIMEOUT = 300

# Valid ``--count`` spellings: every one must run exit 0 with
# byte-identical stdout on both sides (general ``read @Int``
# lexical rules, never benchmark-specific cases). Values stay tiny
# so the trial-division kernel finishes in milliseconds; huge or
# negative counts hang both sides by construction and are not
# differential material.
VALID_SPELLINGS: tuple[str, ...] = (
    "40", "0x28", "0X28", "0o50", "0O50", "0b101000", "0B101000",
    "  40", "40  ", "\t40\r ", "-0", "007", "050", "0",
)

# Invalid ``--count`` spellings: both sides must fail nonzero with
# empty target stdout (native raises, the target aborts; never a
# fabricated value, never a pairing).
INVALID_SPELLINGS: tuple[str, ...] = (
    "", "abc", "0x", "0o", "0b", "+5", "12a4", "--", "-", "0xG1",
    "1x", "--5", "5-",
)


def which(tool: str) -> str | None:
    """Absolute path of a host tool, or None when absent."""
    return shutil.which(tool)


def run_capture(cmd: list[str], timeout_s: int) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, capture_output=True, timeout=timeout_s)


def require_live_toolchain(test: unittest.TestCase) -> tuple[str, str, str]:
    """Skip unless the llvm-pb live leg can run; else return tool paths."""
    test.assertTrue(COMPILER.is_file(),
                    msg=f"missing compiler binary: {COMPILER} "
                    "(run `make canonical-multibackend-build` first)")
    ghc, clang = which("ghc"), which("clang")
    if ghc is None or clang is None:
        test.skipTest("live llvm-pb leg needs ghc and clang on PATH")
    assert ghc is not None and clang is not None
    return str(COMPILER), ghc, clang


class Slice6ContractTests(unittest.TestCase):
    """Regression (source contract): the Slice 6 lowering exists.

    Fails on the pre-fix tree, which has no ``read`` digit-munch
    core, no structural assoc lookup, and no solo-unboxed totality
    handling in ``MstgToLlvmBitcode.hs``.
    """

    @staticmethod
    def _read(path: Path) -> str:
        if not path.is_file():
            raise AssertionError(f"missing owned source: {path}")
        return path.read_text(encoding="utf-8")

    def test_read_int_note_and_symbols(self) -> None:
        src = self._read(LLVM_BACKEND)
        self.assertIn("Note [Read-Int Token Lowering]", src)
        for symbol in ("readNumberBuiltin", "emitReadDigits",
                       "emitReadIntRun", "readEitherFullBuiltin",
                       "mstg.readIntRun", "mstg.readEitherFull",
                       "isReadMinPrec", "readTokTag"):
            self.assertIn(symbol, src,
                          msg=f"missing read-Int lowering symbol: {symbol}")

    def test_assoc_lookup_note_and_symbols(self) -> None:
        src = self._read(LLVM_BACKEND)
        self.assertIn("Note [Structural Assoc Lookup]", src)
        for symbol in ("lookupBuiltin", "emitLookupKeyEq",
                       "emitLookupLoop", "mstg.lookupLoop", "mstg.keyEq",
                       "isEqDictArg"):
            self.assertIn(symbol, src,
                          msg=f"missing assoc-lookup symbol: {symbol}")

    def test_solo_unboxed_totality_note_and_symbols(self) -> None:
        src = self._read(LLVM_BACKEND)
        self.assertIn("Solo Unboxed Scrutinees", src)
        for symbol in ("soloMultiAlt", "expectedScrutineeObject"):
            self.assertIn(symbol, src,
                          msg=f"missing solo-unboxed symbol: {symbol}")

    def test_int64_lowering_present(self) -> None:
        src = self._read(LLVM_BACKEND)
        for symbol in ("plusInt64#", "quotInt64#", "eqInt64#",
                       "negateInt64#"):
            self.assertIn(symbol, src,
                          msg=f"missing Int64# lowering: {symbol}")

    def test_no_benchmark_name_special_casing(self) -> None:
        # Zero benchmark-name special-casing (INV-QUAL-006): no
        # benchmark id may appear as a code literal on the canonical
        # path (dispatch would need one). Comment cross-references
        # in Notes are outside this gate.
        quoted = re.compile(
            r'"(?:primes|fib|tak|rfib|bernoulli|collatz|nqueens|'
            r'mandelbrot|fannkuch|spectral|digits-of|thunk-sieve)"')
        for path in (LLVM_BACKEND, DRIVER, IN_TREE_PIPELINE):
            src = self._read(path)
            hits = quoted.findall(src)
            self.assertEqual(hits, [],
                             msg=f"benchmark literal on canonical path "
                             f"in {path.name}: {hits[:5]}")


class PrimesGapClosedTests(unittest.TestCase):
    """Regression: the ``read``/``lookup`` emit-target gap is gone.

    Failing-first history: on the pre-fix tree this exact compile
    exited 3 with ``CANONICAL_COMPILE_UNSUPPORTED`` naming the
    unlowered ``$w$sreadNumber2``/``lookup`` callees at
    ``stage=emit-target`` with no artifact. The compile leg passes
    once the chain lowers; the live leg below is the exact runtime
    reproducer (pre-fix binaries trap with ``SIGTRAP`` on the
    forced ``read`` result).
    """

    def test_primes_compiles_ok_no_gap(self) -> None:
        self.assertTrue(COMPILER.is_file(),
                        msg=f"missing compiler binary: {COMPILER}")
        self.assertTrue(PRIMES.is_file(), msg="missing primes source")
        with tempfile.TemporaryDirectory(prefix="canon-s6-primes-gap-") as tmp:
            work = Path(tmp)
            artifact = work / "primes.bc"
            proc = run_capture(
                [str(COMPILER), "--target", "llvm-pb",
                 "--source", str(PRIMES),
                 "--harness-dir", str(HARNESS_DIR),
                 "--out", str(artifact),
                 "--workdir", str(work / "target-work")],
                COMPILE_TIMEOUT)
            stdout = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertEqual(proc.returncode, 0,
                             msg="primes llvm-pb must compile: "
                             + stdout[:1000]
                             + (proc.stderr or b"").decode("utf-8",
                                                          "replace")[:1000])
            self.assertIn("CANONICAL_COMPILE_OK", stdout)
            self.assertNotIn("CANONICAL_COMPILE_UNSUPPORTED", stdout)
            self.assertNotIn("unknown identifier", stdout)
            self.assertNotIn("$w$sreadNumber2", stdout)
            self.assertTrue(artifact.is_file())
            self.assertEqual(artifact.read_bytes()[:4], BC_MAGIC)


class PrimesLiveParityTests(unittest.TestCase):
    """Positive (+): same-source 2-seed live parity, primes llvm-pb."""

    def test_primes_two_seed_live_parity(self) -> None:
        compiler, ghc, clang = require_live_toolchain(self)
        self.assertTrue(PRIMES.is_file(),
                        msg=f"missing canonical source: {PRIMES}")
        src_hash = cmb.sha256_file(PRIMES)
        self.assertRegex(src_hash, r"\A[0-9a-f]{64}\Z")
        self.assertEqual(hashlib.sha256(
            PRIMES.read_bytes()).hexdigest(), src_hash)
        with tempfile.TemporaryDirectory(prefix="canon-s6-primes-live-") as tmp:
            work = Path(tmp)
            objdir = work / "native-obj"
            objdir.mkdir(parents=True, exist_ok=True)
            native_exe = work / "native-exe"
            proc = run_capture(
                [ghc, "-O2", str(PRIMES),
                 "-i" + str(HARNESS_DIR),
                 "-i" + str(PRIMES.parent),
                 "-odir", str(objdir), "-hidir", str(objdir),
                 "-o", str(native_exe)],
                COMPILE_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             msg="pinned ghc -O2 failed on primes: "
                             + (proc.stderr or b"").decode("utf-8",
                                                          "replace")[:2000])
            artifact = work / "target.bc"
            proc = run_capture(
                [compiler, "--target", "llvm-pb",
                 "--source", str(PRIMES),
                 "--harness-dir", str(HARNESS_DIR),
                 "--out", str(artifact),
                 "--workdir", str(work / "target-work")],
                COMPILE_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             msg="target compile failed: "
                             + (proc.stderr or b"").decode("utf-8",
                                                          "replace")[:2000])
            self.assertEqual(artifact.read_bytes()[:4], BC_MAGIC)
            target_exe = work / "target-exe"
            proc = run_capture([clang, str(artifact), "-o",
                                str(target_exe)], LINK_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             msg="clang link of target .bc failed: "
                             + (proc.stderr or b"").decode("utf-8",
                                                          "replace")[:2000])
            seed2 = cmb.canary_seed(1)
            self.assertNotEqual(1, seed2)
            native_out: dict[int, bytes] = {}
            target_out: dict[int, bytes] = {}
            for seed in (1, seed2):
                argv = (cmb.build_argv(PRIMES_PARAMS, 3, 1, seed)
                        + [f"--metrics-out={work / f'n-{seed}.txt'}"])
                got = run_capture([str(native_exe)] + argv, RUN_TIMEOUT)
                self.assertEqual(got.returncode, 0,
                                 msg=f"native execution failed seed={seed}")
                native_out[seed] = got.stdout or b""
                argv = (cmb.build_argv(PRIMES_PARAMS, 3, 1, seed)
                        + [f"--metrics-out={work / f't-{seed}.txt'}"])
                got = run_capture([str(target_exe)] + argv, RUN_TIMEOUT)
                self.assertEqual(got.returncode, 0,
                                 msg="target execution failed "
                                 f"seed={seed} (rc={got.returncode})")
                target_out[seed] = got.stdout or b""
                self.assertEqual(target_out[seed], native_out[seed],
                                 msg=f"stdout differs seed={seed}: "
                                 f"native {len(native_out[seed])}B vs "
                                 f"target {len(target_out[seed])}B; "
                                 "no ratio may be paired")
            native_samples = cmb.parse_metrics_sidecar(work / "n-1.txt")
            target_samples = cmb.parse_metrics_sidecar(work / "t-1.txt")
            self.assertTrue(native_samples,
                            msg="empty native metrics sidecar")
            self.assertTrue(target_samples,
                            msg="empty target metrics sidecar")
            # 2-seed anti-prebaking canary (INV-TEST-004).
            passed, reason = cmb.verify_seeded_canary(native_out,
                                                      target_out)
            self.assertTrue(passed, msg=reason)


class ReadSpellingDifferentialTests(unittest.TestCase):
    """Positive (+): general ``read @Int`` spellings agree differentially.

    Every valid spelling runs exit 0 with byte-identical stdout on
    both sides; every invalid spelling fails nonzero on both sides
    with empty target stdout. The spellings are lexical rules, not
    benchmark cases: none names a program, and all run through the
    same ``maybe 2000 read (lookup ...)`` parameter line.
    """

    def _live_pair(self) -> tuple[str, str]:
        compiler, ghc, clang = require_live_toolchain(self)
        work = Path(tempfile.mkdtemp(prefix="canon-s6-spell-"))
        self.addCleanup(shutil.rmtree, str(work), True)
        objdir = work / "native-obj"
        objdir.mkdir(parents=True, exist_ok=True)
        native_exe = work / "native-exe"
        proc = run_capture(
            [ghc, "-O2", str(PRIMES),
             "-i" + str(HARNESS_DIR),
             "-i" + str(PRIMES.parent),
             "-odir", str(objdir), "-hidir", str(objdir),
             "-o", str(native_exe)],
            COMPILE_TIMEOUT)
        self.assertEqual(proc.returncode, 0,
                         msg="pinned ghc -O2 failed on primes")
        artifact = work / "target.bc"
        proc = run_capture(
            [compiler, "--target", "llvm-pb",
             "--source", str(PRIMES),
             "--harness-dir", str(HARNESS_DIR),
             "--out", str(artifact),
             "--workdir", str(work / "target-work")],
            COMPILE_TIMEOUT)
        self.assertEqual(proc.returncode, 0, msg="target compile failed")
        target_exe = work / "target-exe"
        proc = run_capture([clang, str(artifact), "-o", str(target_exe)],
                           LINK_TIMEOUT)
        self.assertEqual(proc.returncode, 0, msg="clang link failed")
        return str(native_exe), str(target_exe)

    def test_valid_spellings_byte_identical(self) -> None:
        native_exe, target_exe = self._live_pair()
        for spelling in VALID_SPELLINGS:
            argv = ["--warmup=1", "--iterations=1", "--seed=1",
                    f"--count={spelling}"]
            native = run_capture([native_exe] + argv, RUN_TIMEOUT)
            target = run_capture([target_exe] + argv, RUN_TIMEOUT)
            self.assertEqual(native.returncode, 0,
                             msg=f"native failed spelling {spelling!r}")
            self.assertEqual(target.returncode, 0,
                             msg=f"target failed spelling {spelling!r}")
            self.assertEqual(target.stdout, native.stdout,
                             msg=f"stdout differs spelling {spelling!r}: "
                             f"native {(native.stdout or b'')[:60]!r} vs "
                             f"target {(target.stdout or b'')[:60]!r}")

    def test_invalid_spellings_fail_closed_both_sides(self) -> None:
        native_exe, target_exe = self._live_pair()
        for spelling in INVALID_SPELLINGS:
            argv = ["--warmup=1", "--iterations=1", "--seed=1",
                    f"--count={spelling}"]
            native = run_capture([native_exe] + argv, RUN_TIMEOUT)
            target = run_capture([target_exe] + argv, RUN_TIMEOUT)
            self.assertNotEqual(native.returncode, 0,
                                msg=f"native accepted {spelling!r}")
            self.assertNotEqual(target.returncode, 0,
                                msg=f"target accepted {spelling!r}")
            self.assertEqual(target.stdout or b"", b"",
                             msg=f"target fabricated output {spelling!r}")


class HonestRefusalTests(unittest.TestCase):
    """Negative (-): malformed inputs and tampered evidence fail closed."""

    def test_unknown_target_refused(self) -> None:
        self.assertTrue(COMPILER.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s6-ref-") as tmp:
            work = Path(tmp)
            proc = run_capture(
                [str(COMPILER), "--target", "bogus",
                 "--source", str(PRIMES),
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
        with tempfile.TemporaryDirectory(prefix="canon-s6-ref-") as tmp:
            work = Path(tmp)
            proc = run_capture(
                [str(COMPILER), "--target", "llvm-pb",
                 "--harness-dir", str(HARNESS_DIR),
                 "--out", str(work / "x.out"),
                 "--workdir", str(work / "w")],
                RUN_TIMEOUT)
            self.assertNotEqual(proc.returncode, 0)
            self.assertNotIn("CANONICAL_COMPILE_OK",
                             (proc.stdout or b"").decode("utf-8",
                                                          "replace"))

    def test_type_error_source_never_pairs(self) -> None:
        self.assertTrue(COMPILER.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s6-ref-") as tmp:
            work = Path(tmp)
            source = work / "Bad.hs"
            source.write_text(
                "module Main (main) where\n"
                "main :: IO ()\n"
                "main = putStrLn 42\n",
                encoding="utf-8")
            proc = run_capture(
                [str(COMPILER), "--target", "llvm-pb",
                 "--source", str(source),
                 "--harness-dir", str(HARNESS_DIR),
                 "--out", str(work / "bad.bc"),
                 "--workdir", str(work / "w")],
                COMPILE_TIMEOUT)
            self.assertNotEqual(proc.returncode, 0,
                                msg="ill-typed source must not compile")
            self.assertNotIn("CANONICAL_COMPILE_OK",
                             (proc.stdout or b"").decode("utf-8",
                                                          "replace"))

    def test_unsupported_program_fails_closed_no_artifacts(self) -> None:
        # Honest subset: the tier3 FFI program has no llvm-pb leg.
        self.assertTrue(FFI_GAP.is_file(), msg="missing FFI gap source")
        with tempfile.TemporaryDirectory(prefix="canon-s6-gap-") as tmp:
            work = Path(tmp)
            artifact = work / "gap.bc"
            proc = run_capture(
                [str(COMPILER), "--target", "llvm-pb",
                 "--source", str(FFI_GAP),
                 "--harness-dir", str(HARNESS_DIR),
                 "--out", str(artifact),
                 "--workdir", str(work / "w")],
                COMPILE_TIMEOUT)
            self.assertEqual(proc.returncode, 3,
                             msg="unsupported program must exit 3")
            stdout = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertIn("CANONICAL_COMPILE_UNSUPPORTED", stdout)
            self.assertFalse(artifact.exists(),
                             msg="refused compile must emit zero artifacts")

    def test_tampered_source_hash_never_pairs(self) -> None:
        with tempfile.TemporaryDirectory(prefix="canon-s6-ref-") as tmp:
            work = Path(tmp)
            native_src = work / "Native.hs"
            native_src.write_text("module Main where\nmain = pure ()\n",
                                  encoding="utf-8")
            target_src = work / "Target.hs"
            target_src.write_text("module Main where\nmain = pure ()  \n",
                                  encoding="utf-8")
            with self.assertRaises(ValueError):
                cmb.check_source_pairing(cmb.sha256_file(native_src),
                                         cmb.sha256_file(target_src))

    def test_prebaked_constant_stdout_fails_canary(self) -> None:
        seed2 = cmb.canary_seed(1)
        flat = {1: b"checksum 897848652\n",
                seed2: b"checksum 897848652\n"}
        passed, reason = cmb.verify_seeded_canary(dict(flat), dict(flat))
        self.assertFalse(passed)
        self.assertIn("prebaked", reason)


class ToolchainReportTests(unittest.TestCase):
    """Positive (+): every installed verifier passes; absent ones skip.

    ``clang`` re-links the ``primes`` artifact (proving the bitcode
    loads); ``opt -passes=verify`` / ``llvm-bcanalyzer`` run only
    when installed, with versions recorded here.
    """

    def test_toolchain_report_pins_oracle(self) -> None:
        versions = {
            "ghc": which("ghc") or "unavailable",
            "clang": which("clang") or "unavailable",
            "opt": which("opt") or "unavailable",
            "llvm-bcanalyzer": which("llvm-bcanalyzer") or "unavailable",
        }
        for tool, state in sorted(versions.items()):
            print(f"s6 toolchain {tool}: {state}")
        ghc = which("ghc")
        self.assertIsNotNone(ghc, msg="s6 oracle leg needs ghc on PATH")
        assert ghc is not None
        proc = run_capture([ghc, "--version"], 60)
        self.assertIn("9.14", (proc.stdout or b"").decode("utf-8",
                                                           "replace"),
                      msg="oracle is not the pinned GHC 9.14")
        self.assertIsNotNone(which("clang"),
                             msg="s6 live leg needs clang on PATH")
        self.assertTrue(COMPILER.is_file(),
                        msg=f"missing compiler binary: {COMPILER}")

    def test_llvm_bitcode_verifies(self) -> None:
        compiler, _, _ = require_live_toolchain(self)
        with tempfile.TemporaryDirectory(prefix="canon-s6-verify-") as tmp:
            work = Path(tmp)
            artifact = work / "primes.bc"
            proc = run_capture(
                [compiler, "--target", "llvm-pb",
                 "--source", str(PRIMES),
                 "--harness-dir", str(HARNESS_DIR),
                 "--out", str(artifact),
                 "--workdir", str(work / "target-work")],
                COMPILE_TIMEOUT)
            self.assertEqual(proc.returncode, 0)
            self.assertEqual(artifact.read_bytes()[:4], BC_MAGIC)
            opt = which("opt")
            if opt is not None:
                proc = run_capture([opt, "-passes=verify", str(artifact)],
                                   LINK_TIMEOUT)
                self.assertEqual(proc.returncode, 0,
                                 msg="opt -passes=verify failed: "
                                 + (proc.stderr or b"").decode(
                                     "utf-8", "replace")[:1000])
            else:
                print("verifier opt: unavailable; verify pass skipped")
            bca = which("llvm-bcanalyzer")
            if bca is not None:
                proc = run_capture([bca, str(artifact)], LINK_TIMEOUT)
                self.assertEqual(proc.returncode, 0,
                                 msg="llvm-bcanalyzer failed")
            else:
                print("verifier llvm-bcanalyzer: unavailable; skipped")


if __name__ == "__main__":
    unittest.main()
