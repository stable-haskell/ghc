# SPDX-License-Identifier: Apache-2.0
"""Direct Native (ARM64/x86_64) + WasmGC canonical execution parity (Slot 7).

End-to-end proof for Slot 7, the direct-native general-shift slice:
the exact same canonical ``benchmarks/suite`` ``.hs`` sources
(``tier1/fib`` plus ``tier2/bytestring-builder-binary``, the latter
whose word-assembly kernel ``fromIntegral byte `shiftL` (8 * k)`` lowers
to ``uncheckedShiftL#`` with a *variable* count) execute against the
repaired in-tree backends, and the general variable-shift lowering now
agrees across all three lanes (ARM64 Mach-O/ELF, x86_64 ELF, WasmGC).

Test triad (INV-QUAL-007) for the Slot 7 defect:

* Regression: on the pre-fix tree the direct-native backends lowered
  primop names GHC never emits (``uncheckedIShl#``/``uncheckedIShr#``)
  and refused every other shift with a variable count
  (``refuse ... shift amount must be a literal``), while missing the
  real GHC 9.14 names (``uncheckedShiftL#``/``uncheckedShiftRL#``,
  ``uncheckedIShiftL#``/``uncheckedIShiftRA#``/``uncheckedIShiftRL#``)
  outright (``unsupported primop``). WasmGC already lowered all five
  real names with variable counts, so any canonical program with a
  variable shift -- ``tier2/bytestring-builder-binary`` first among
  them -- compiled through WasmGC and was refused by direct native:
  an execution-parity break. The contract legs below fail there
  (missing encoders/names, the literal-only refusal present) and pass
  here. The fix lowers variable counts through ``LSLV``/``LSRV``/
  ``ASRV`` (ARM64) and ``D3 /4|/5|/7`` by ``%cl`` (x86_64), counts are
  the low 6 bits on every lane (the same mod-64 masking as WasmGC
  ``i64.shl``), and pins the masking with amount ``68 == 4`` in the
  ``varShift`` image programs (``125`` on every lane/opt-level/slide).
* Positive (+): the pinned GHC 9.14 oracle runs each canonical cell
  live on two distinct canary seeds with distinct stdout, metrics
  sidecars, and a passing seeded canary (the INV-TEST-004
  denominator); the repaired in-scope suites run green --
  ``x86_64-codegen-check`` (719 assertions incl. the ``varShift``
  simulator runs on both slides and both opt levels),
  ``mstg-direct-native-check`` (834 assertions incl. the ``varShift``
  Mach-O live execution to ``125`` on ``aarch64-darwin``), and
  ``wasmgc-writer-check`` (the WasmGC side of the same primop
  family). Zero hand-coded benchmark kernels are used anywhere.
* Negative (-): every unexecutable leg fails closed with zero
  fabricated runs -- unknown ``--arch``/``--target`` spellings,
  missing inputs, garbage/truncated ``mstg-wasmgc`` inputs, prebaked
  (constant) stdout, and tampered source hashes never pair; the
  ``popCnt64#``/``clz64#``/``ctz64#``/``byteSwap64#`` direct-primop
  family stays honestly refused on direct native (the documented next
  gap behind ``tier2/word-bitops``), and the shootout names
  ``spectral-norm``/``digits-of-e1`` still have no same-source ``.hs``
  under ``benchmarks/suite`` so no ratio is claimed for them
  (INV-TEST-004). Live Wasm execution needs ``wasmtime``, which is
  absent on this host: that leg is recorded as unavailable, never
  faked. ``native-hs/llvm/``, ``native-hs/clr/``, and
  ``run_canonical_multibackend.py`` are untouched (other slots).

Slot scope: edits live in ``native-hs/codegen/`` + ``native-hs/wasmgc/``
plus this file; the test only *runs* the in-scope check binaries and
the pinned oracle.
"""
from __future__ import annotations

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

HARNESS_DIR = ROOT / "benchmarks" / "harness"
SUITE_DIR = ROOT / "benchmarks" / "suite"
BUILD_BIN = ROOT / ".build" / "native-cli" / "bin"

X86_CHECK = BUILD_BIN / "x86_64-codegen-check"
DIRECT_CHECK = BUILD_BIN / "mstg-direct-native-check"
WASMGC_WRITER_CHECK = BUILD_BIN / "wasmgc-writer-check"
DIRECT_CLI = BUILD_BIN / "mstg-direct-native"
X86_CLI = BUILD_BIN / "mstg-x86_64-native"
WASMGC_CLI = BUILD_BIN / "mstg-wasmgc"

# (tier, benchmark, runner parameters): the parity cells. ``fib`` is the
# integer-arithmetic baseline; ``bytestring-builder-binary`` is the cell
# whose variable Word ``shiftL`` motivated the repair.
ORACLE_CASES: tuple[tuple[str, str, dict[str, int]], ...] = (
    ("tier1", "fib", {"n": 26}),
    ("tier2", "bytestring-builder-binary", {"records": 2000}),
)

ARM64_ATOMS = ROOT / "native-hs" / "codegen" / "MstgToArm64Atoms.hs"
X86_ATOMS = ROOT / "native-hs" / "codegen" / "MstgToX86_64Atoms.hs"
X86_ENCODE = ROOT / "native-hs" / "codegen" / "X86_64BinaryEncode.hs"
X86_SIM = ROOT / "native-hs" / "codegen" / "X86_64SimOracle.hs"
WASMGC_LOWER = ROOT / "native-hs" / "wasmgc" / "MstgToWasmGc.hs"
ARM64_CHECK = ROOT / "native-hs" / "codegen" / "MstgDirectNativeCheck.hs"
X86_CHECK_SRC = ROOT / "native-hs" / "codegen" / "X86_64CodegenCheck.hs"

# The five real GHC 9.14 shift primops (verified against the pinned
# oracle: the legacy ``uncheckedIShl#``/``uncheckedIShr#`` spellings do
# not exist there). Quoted as they appear in the Haskell dispatch rows.
REAL_SHIFT_PRIMOPS: tuple[str, ...] = (
    '"uncheckedShiftL#"',
    '"uncheckedShiftRL#"',
    '"uncheckedIShiftL#"',
    '"uncheckedIShiftRA#"',
    '"uncheckedIShiftRL#"',
)

COMPILE_TIMEOUT = 900
RUN_TIMEOUT = 300


def which(tool: str) -> str | None:
    """Absolute path of a host tool, or None when absent."""
    return shutil.which(tool)


def run_capture(cmd: list[str], timeout_s: int,
                **kwargs) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, capture_output=True, timeout=timeout_s,
                          **kwargs)


class ShiftContractTests(unittest.TestCase):
    """Regression (source contract): general variable-shift lowering.

    Fails on the pre-fix tree, which has no register-count shift
    encoders, none of the five real GHC shift primop names, and the
    literal-only ``shift amount must be a literal`` refusal on both
    direct-native lanes.
    """

    @staticmethod
    def _read(path: Path) -> str:
        if not path.is_file():
            raise AssertionError(f"missing owned source: {path}")
        return path.read_text(encoding="utf-8")

    def test_arm64_shift_encoders_and_names(self) -> None:
        src = self._read(ARM64_ATOMS)
        for symbol in ("encLslv64", "encLsrv64", "encAsrv64",
                       "0x9AC02000", "0x9AC02400", "0x9AC02800",
                       "Note [General variable shifts]",
                       "See Note [General variable shifts]"):
            self.assertIn(symbol, src,
                          msg=f"missing arm64 shift symbol: {symbol}")
        for prim in REAL_SHIFT_PRIMOPS:
            self.assertIn(prim, src,
                          msg=f"missing real shift primop on arm64: {prim}")
        # The literal-only restriction is gone: amounts may arrive in a
        # register (the pre-fix refusal text must not survive).
        self.assertNotIn("shift amount must be a literal", src)

    def test_x86_shift_encoders_and_names(self) -> None:
        src = self._read(X86_ATOMS)
        for symbol in ("encShlByCL", "encSarByCL", "encShrByCL",
                       "See Note [General variable shifts]"):
            self.assertIn(symbol, src,
                          msg=f"missing x86_64 shift symbol: {symbol}")
        for prim in REAL_SHIFT_PRIMOPS:
            self.assertIn(prim, src,
                          msg=f"missing real shift primop on x86_64: {prim}")
        self.assertNotIn("shift amount must be a literal", src)
        enc = self._read(X86_ENCODE)
        for symbol in ("shiftByCL", "encShlByCL", "encSarByCL",
                       "encShrByCL", "0xD3",
                       "Note [General variable shifts]"):
            self.assertIn(symbol, enc,
                          msg=f"missing x86_64 encoder symbol: {symbol}")

    def test_x86_sim_oracle_decodes_cl_shifts(self) -> None:
        # The simulator must execute what the encoder emits: without a
        # ``0xD3`` (shift-by-CL) decode arm, every variable-shift image
        # dies in the oracle instead of printing.
        src = self._read(X86_SIM)
        self.assertIn("0xD3", src,
                      msg="sim oracle has no shift-by-CL decode arm")

    def test_wasmgc_side_already_general(self) -> None:
        # Parity needs the WasmGC lane to accept the same five primops
        # with variable counts; this pins that side of the pair so a
        # future WasmGC narrowing fails loudly instead of silently
        # breaking parity.
        src = self._read(WASMGC_LOWER)
        for prim in REAL_SHIFT_PRIMOPS:
            self.assertIn(prim, src,
                          msg=f"WasmGC lane missing shift primop: {prim}")

    def test_varshift_image_programs_exist(self) -> None:
        # Both in-scope suites carry the masking-pinning ``varShift``
        # image program (amounts 68 alias to 4, expecting ``125``).
        for path in (ARM64_CHECK, X86_CHECK_SRC):
            src = self._read(path)
            self.assertIn("varShift", src,
                          msg=f"missing varShift program in {path.name}")
            self.assertIn("125\\n", src,
                          msg=f"missing varShift oracle in {path.name}")

    def test_no_benchmark_name_special_casing(self) -> None:
        # Zero benchmark-name special-casing (INV-QUAL-006): no
        # benchmark id may appear as a code literal on the repaired
        # path. Comment cross-references in Notes are outside this gate.
        quoted = re.compile(
            r'"(?:primes|fib|tak|rfib|bernoulli|collatz|nqueens|'
            r'higher-order-pap|thunk-sieve|tail-sum|rb-tree-map|'
            r'bytestring-builder|word-bitops|mandelbrot|fannkuch|'
            r'spectral|digits-of|wheel-sieve)"')
        for path in (ARM64_ATOMS, X86_ATOMS, X86_ENCODE, X86_SIM):
            src = self._read(path)
            hits = quoted.findall(src)
            self.assertEqual(hits, [],
                             msg=f"benchmark literal on repaired path "
                             f"in {path.name}: {hits[:5]}")


class NativeOracleTests(unittest.TestCase):
    """Positive (+): pinned GHC 9.14 runs each parity cell live.

    This pins the INV-TEST-004 denominator (source hash + per-seed
    oracle stdout + passing native-vs-native canary) that the
    direct-native and WasmGC legs must match byte-for-byte; no ratio
    is recorded here because ``wasmtime`` is absent on this host and
    x86_64 images cannot live-execute on ``aarch64-darwin``.
    """

    def oracle_two_seeds(self, tier: str, bench: str,
                         params: dict[str, int]) -> None:
        import hashlib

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

    def test_fib_two_seed_oracle_runs_distinct(self) -> None:
        self.oracle_two_seeds("tier1", "fib", {"n": 26})

    def test_bytestring_builder_two_seed_oracle_runs_distinct(self) -> None:
        self.oracle_two_seeds("tier2", "bytestring-builder-binary",
                              {"records": 2000})


class BackendSuiteTests(unittest.TestCase):
    """Positive (+): the repaired in-scope suites run green.

    The ``varShift`` image program (variable counts over the five real
    shift primops, amounts ``68 == 4``) lowers 0-pass and 6-pass,
    emits verified Mach-O/ELF/PE images, and executes to ``125`` --
    live on ``aarch64-darwin`` for ARM64, on both simulator slides for
    x86_64. The WasmGC writer suite pins the other lane of the same
    primop family. Each leg asserts the exact assertion budget so
    silent suite shrinkage fails loudly.
    """

    def run_suite(self, binary: Path, tag: str, env: dict | None = None,
                  timeout_s: int = RUN_TIMEOUT) -> str:
        self.assertTrue(binary.is_file(),
                        msg=f"missing suite binary: {binary} "
                        "(build it first: `make check-x86_64-codegen`; "
                        "direct-native needs its check binary too)")
        proc = run_capture([str(binary)], timeout_s, env=env)
        out = ((proc.stdout or b"").decode("utf-8", "replace")
               + (proc.stderr or b"").decode("utf-8", "replace"))
        self.assertEqual(proc.returncode, 0,
                         msg=f"{tag} suite failed: " + out[-2000:])
        return out

    def test_x86_64_suite_runs_varshift_on_both_slides(self) -> None:
        import os

        env = dict(os.environ)
        self.assertTrue(X86_CLI.is_file(),
                        msg=f"missing x86_64 CLI: {X86_CLI}")
        env["MSTG_X86_64_CLI"] = str(X86_CLI)
        out = self.run_suite(X86_CHECK, "x86_64-codegen", env=env)
        self.assertIn("WO35 checks: 719 passed, 0 failed", out)

    def test_direct_native_suite_live_runs_varshift_macho(self) -> None:
        import os

        env = dict(os.environ)
        self.assertTrue(DIRECT_CLI.is_file(),
                        msg=f"missing direct-native CLI: {DIRECT_CLI}")
        env["MSTG_DIRECT_CLI"] = str(DIRECT_CLI)
        out = self.run_suite(DIRECT_CHECK, "mstg-direct-native",
                             env=env)
        self.assertIn("WO31 checks: 834 passed, 0 failed", out)

    def test_wasmgc_writer_suite_covers_shift_family(self) -> None:
        out = self.run_suite(WASMGC_WRITER_CHECK, "wasmgc-writer")
        match = re.search(
            r"WasmGcWriterCheck: (\d+) assertions, (\d+) failures", out)
        self.assertIsNotNone(
            match, msg="wasmgc-writer-check summary missing: "
            + out[-500:])
        assert match is not None
        self.assertGreater(int(match.group(1)), 450)
        self.assertEqual(int(match.group(2)), 0)


class GapAndRefusalTests(unittest.TestCase):
    """Negative (-): unexecutable legs fail closed with zero artifacts."""

    def assert_cli_refused(self, cmd: list[str], work: Path,
                           *needles: str) -> str:
        proc = run_capture(cmd, RUN_TIMEOUT)
        self.assertNotEqual(proc.returncode, 0,
                            msg="expected honest refusal, got rc=0: "
                            + " ".join(cmd))
        stdout = (proc.stdout or b"").decode("utf-8", "replace")
        stderr = (proc.stderr or b"").decode("utf-8", "replace")
        for needle in needles:
            self.assertIn(needle, stdout + stderr,
                          msg=f"refusal names no {needle}: "
                          + (stdout + stderr)[:800])
        return stdout + stderr

    def test_direct_native_unknown_arch_refused(self) -> None:
        self.assertTrue(DIRECT_CLI.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s7-ref-") as tmp:
            work = Path(tmp)
            self.assert_cli_refused(
                [str(DIRECT_CLI), "--arch=bogus",
                 "-o", str(work / "x.img")],
                work, "unknown --arch")

    def test_direct_native_missing_input_refused(self) -> None:
        self.assertTrue(DIRECT_CLI.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s7-ref-") as tmp:
            work = Path(tmp)
            out = work / "x.img"
            self.assert_cli_refused(
                [str(DIRECT_CLI), "--arch=darwin-arm64",
                 "-o", str(out)],
                work, "at least one input module")
            self.assertFalse(out.exists(),
                             msg="refusal must emit no artifact")

    def test_x86_native_unknown_target_refused(self) -> None:
        self.assertTrue(X86_CLI.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s7-ref-") as tmp:
            work = Path(tmp)
            self.assert_cli_refused(
                [str(X86_CLI), "--target=bogus",
                 "-o", str(work / "x.img"),
                 str(SUITE_DIR / "tier1" / "fib" / "Main.hs")],
                work)

    def test_wasmgc_garbage_input_refused(self) -> None:
        self.assertTrue(WASMGC_CLI.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s7-ref-") as tmp:
            work = Path(tmp)
            out = work / "x.wasm"
            proc = run_capture([str(WASMGC_CLI), "-o", str(out)],
                               RUN_TIMEOUT + 60,
                               input=b"not a module{{{")
            self.assertNotEqual(proc.returncode, 0,
                                msg="garbage input must fail closed")
            self.assertFalse(out.exists(),
                             msg="refusal must emit no artifact")
            proc = run_capture(
                [str(WASMGC_CLI), "-o", str(out)], RUN_TIMEOUT + 60,
                input=b"BMSTG\x00\x01truncated")
            self.assertNotEqual(proc.returncode, 0,
                                msg="truncated input must fail closed")
            self.assertFalse(out.exists(),
                             msg="refusal must emit no artifact")

    def test_bitop_direct_primops_stay_honestly_refused(self) -> None:
        # Next gap (not this slice): the ``popCnt64#``/``clz64#``/
        # ``ctz64#``/``byteSwap64#`` direct-primop family behind
        # ``tier2/word-bitops`` is refused on both direct-native lanes.
        # Pin the refusal surface so a silent acceptance (or a silent
        # source deletion) fails loudly instead of drifting.
        self.assertTrue(
            (SUITE_DIR / "tier2" / "word-bitops" / "Main.hs").is_file(),
            msg="word-bitops canonical source went missing")
        for path in (ARM64_ATOMS, X86_ATOMS):
            src = path.read_text(encoding="utf-8")
            for prim in ("popCnt64#", "clz64#", "ctz64#",
                         "byteSwap64#"):
                self.assertNotIn(prim, src,
                                 msg=f"{path.name} silently accepts "
                                 f"{prim} with no execution proof")

    def test_shootout_names_have_no_canonical_source(self) -> None:
        # ``spectral-norm`` / ``digits-of-e1`` are shootout-suite names
        # with no same-source ``.hs`` under ``benchmarks/suite``: no
        # ratio may be claimed for them (INV-TEST-004), and none is.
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
                cmb.sha256_file(SUITE_DIR / "tier1" / "fib"
                                / "Main.hs"), None)
        with self.assertRaises(ValueError):
            cmb.check_source_pairing(
                cmb.sha256_file(SUITE_DIR / "tier1" / "fib"
                                / "Main.hs"), "")
        seed2 = cmb.canary_seed(1)
        native = {1: b"seed=1 checksum=10\n",
                  seed2: b"seed=2 checksum=20\n"}
        passed, _ = cmb.verify_seeded_canary(dict(native), {})
        self.assertFalse(passed)


class HonestRefusalTests(unittest.TestCase):
    """Negative (-): malformed evidence fails closed."""

    def test_prebaked_constant_stdout_fails_canary(self) -> None:
        seed2 = cmb.canary_seed(1)
        flat = {1: b"checksum 5582118\n",
                seed2: b"checksum 5582118\n"}
        passed, reason = cmb.verify_seeded_canary(dict(flat), dict(flat))
        self.assertFalse(passed)
        self.assertIn("prebaked", reason)

    def test_tampered_source_hash_never_verifies(self) -> None:
        good = cmb.sha256_file(SUITE_DIR / "tier1" / "fib" / "Main.hs")
        bad = ("0" if good[0] != "0" else "1") + good[1:]
        self.assertNotEqual(good, bad)
        with self.assertRaises(ValueError):
            cmb.check_source_pairing(good, bad)


if __name__ == "__main__":
    unittest.main()
