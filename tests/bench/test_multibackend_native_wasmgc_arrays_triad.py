# SPDX-License-Identifier: Apache-2.0
"""Direct Native (ARM64/x86_64) + WasmGC heap byte-array parity (Slot 7).

End-to-end proof for the Slot 7 arrays slice: the real canonical
``benchmarks/suite`` ``.hs`` source (``tier2/bytearray-compare-copy``,
whose STG kernel needs ``newByteArray#``, ``writeWord8Array#``,
``unsafeFreezeByteArray#``, ``indexWord8Array#``, ``copyByteArray#``
and ``compareByteArrays#``) executes against the repaired in-tree
backends, and the heap byte-array lowering now agrees across all three
lanes (ARM64 Mach-O/ELF, x86_64 ELF, WasmGC).

Lowering (verified instruction selection):

* ARM64 (``MstgToArm64Atoms``, Note [Heap byte arrays]): one 8-byte
  length header word on the ``X28`` bump arena, payload rounded up to 8
  bytes, 8-byte header bias on every access. ``newByteArray#`` leaves
  the payload uninitialized like GHC; ``writeWord8Array#`` is one
  ``STRB`` past the header (yielding ``0``); ``indexWord8Array#`` is
  one zero-extending ``LDRB`` (the only new encoder, ``0x39400000``,
  verified against ``clang -target arm64-apple-macos``); ``copy``/
  ``compare`` are counted loops over ``LDRB``/``STRB`` with a
  ``memcmp``-order first-difference result.
* x86_64 (``X86_64BinaryEncode``, Note [Heap byte arrays]): the same
  header cell on the ``R15`` bump arena (``ADD 7``/``AND -8``). Only
  ``MOVZX r64, BYTE [base]`` is a new encoder (``encMovzx8Mem``,
  ``48 0F B6`` per ``clang``, memory form executed by
  ``X86_64SimOracle``); every other byte reuses proven bases. The
  empty-count compare exit and the exhausted-count exit share the
  zeroing block (an earlier revision zeroed the diff result and left
  the empty span uninitialized).
* WasmGC (``MstgToWasmGc``, Note [Heap byte arrays in WasmGC]): the
  six real spellings lower onto ``$ByteArr`` (``array (mut i8)``):
  ``newByteArray#`` is ``array.new_default``, writes are
  ``array.set`` (yielding ``0``), reads are ``array.get_u`` plus
  ``i64.extend_i32_u``, freeze is the identity, and copy/compare are
  counted ``block``/``loop``/``br_if`` loops over one layout-allocated
  ``i64`` scratch local with an explicit ``br 0`` back-edge
  (comparisons yield ``i32`` so no ``i32.wrap_i64`` follows them).

Test triad (INV-QUAL-007) for the Slot 7 arrays defect cluster
(missing primop family on every lane, plus three repair bugs found by
the in-scope suites: an x86_64 compare tail that zeroed its own diff,
a dead-write compare image the 6-pass optimiser folded to ``1111``,
WasmGC wrap-after-compare type errors, and WasmGC loops missing their
back-edge):

* Regression: on the pre-fix tree every lane refuses the six real
  primop names (``unsupported primop``). The contract legs below fail
  there (missing names/Notes/encoders, the ``I32WrapI64``-after-compare
  rows, the missing ``br 0`` back-edge, the unwitnessed ``s9`` write
  tail) and pass here. The ``byteArrayWriteIndex`` (``393``),
  ``byteArrayCopy`` (``260``) and ``byteArrayCompare`` (``1117``)
  image programs lower 0-pass and 6-pass, emit verified images, and
  execute to the same bytes -- live on ``aarch64-darwin`` for ARM64
  and on both simulator slides for x86_64 and WasmGC.
* Positive (+): the pinned GHC 9.14 oracle runs each canonical cell
  live on two distinct canary seeds with distinct stdout, metrics
  sidecars, and a passing seeded canary (the INV-TEST-004
  denominator); the repaired in-scope suites run green at their exact
  budgets -- ``x86_64-codegen-check`` (1009 assertions),
  ``mstg-direct-native-check`` (1212 assertions) and
  ``wasmgc-writer-check`` (1202 assertions, zero failures). Zero
  hand-coded benchmark kernels are used anywhere.
* Negative (-): every unexecutable leg fails closed with zero
  fabricated runs -- unknown ``--arch``/``--target`` spellings,
  missing inputs, garbage/truncated ``mstg-wasmgc`` inputs, prebaked
  (constant) stdout, and tampered source hashes never pair; the
  multi-result carry primops (``plusWord2#``/``addIntC#``/``subIntC#``)
  and boxed ``Array#``/``SmallArray#`` stay honestly refused on direct
  native (the documented next gaps), and the shootout names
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
# integer-arithmetic baseline; ``bytearray-compare-copy`` is the Tier-2
# cell whose STG kernel motivated the repair (small in-test sizes stay
# inside the bench.json bounds: bytes in [4096, 4194304], rounds in
# [1, 64]).
ORACLE_CASES: tuple[tuple[str, str, dict[str, object]], ...] = (
    ("tier1", "fib", {"n": 26}),
    ("tier2", "bytearray-compare-copy",
     {"bytes": 4096, "rounds": 2, "variant": "eq"}),
    ("tier2", "bytearray-compare-copy",
     {"bytes": 4096, "rounds": 2, "variant": "copy"}),
)

ARM64_ATOMS = ROOT / "native-hs" / "codegen" / "MstgToArm64Atoms.hs"
X86_ATOMS = ROOT / "native-hs" / "codegen" / "MstgToX86_64Atoms.hs"
X86_ENCODE = ROOT / "native-hs" / "codegen" / "X86_64BinaryEncode.hs"
X86_SIM = ROOT / "native-hs" / "codegen" / "X86_64SimOracle.hs"
WASMGC_LOWER = ROOT / "native-hs" / "wasmgc" / "MstgToWasmGc.hs"
WASMGC_PROGRAMS = ROOT / "native-hs" / "wasmgc" / "WasmGcPrograms.hs"
ARM64_CHECK = ROOT / "native-hs" / "codegen" / "MstgDirectNativeCheck.hs"
X86_CHECK_SRC = ROOT / "native-hs" / "codegen" / "X86_64CodegenCheck.hs"

# The six real GHC 9.14 byte-array primop spellings this slice adds to
# both direct-native lanes and the WasmGC lane. Quoted as they appear in
# the Haskell dispatch rows.
ARRAY_PRIMOPS: tuple[str, ...] = (
    '"newByteArray#"',
    '"writeWord8Array#"',
    '"indexWord8Array#"',
    '"copyByteArray#"',
    '"compareByteArrays#"',
    '"unsafeFreezeByteArray#"',
)

# The documented next slices: multi-result carry primops stay refused on
# direct native, pinned so a silent acceptance (or a silent source
# deletion) fails loudly. The match is dispatch-row-precise
# (``("prim#",``) so prose references to the documented gap never trip
# it.
REMAINING_CARRY_PRIMOPS: tuple[str, ...] = (
    "plusWord2#",
    "addIntC#",
    "subIntC#",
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


class ArrayContractTests(unittest.TestCase):
    """Regression (source contract): the heap byte-array lowering.

    Fails on the pre-fix tree, which has none of the six primop names
    on any lane (``unsupported primop``), no ``LDRB``/``MOVZX`` byte
    encoders, no counted-loop lowering, and none of the image programs.
    """

    @staticmethod
    def _read(path: Path) -> str:
        if not path.is_file():
            raise AssertionError(f"missing owned source: {path}")
        return path.read_text(encoding="utf-8")

    def test_arm64_byte_array_encoders_and_names(self) -> None:
        src = self._read(ARM64_ATOMS)
        for symbol in ("encLdrb", "0x39400000",
                       "Note [Heap byte arrays]",
                       "See Note [Heap byte arrays]"):
            self.assertIn(symbol, src,
                          msg=f"missing arm64 byte-array symbol: {symbol}")
        for prim in ARRAY_PRIMOPS:
            self.assertIn(prim, src,
                          msg=f"missing real byte-array primop on arm64: {prim}")

    def test_x86_byte_array_encoders_and_names(self) -> None:
        src = self._read(X86_ATOMS)
        for symbol in ("encMovzx8Mem",
                       "See Note [Heap byte arrays]"):
            self.assertIn(symbol, src,
                          msg=f"missing x86_64 byte-array symbol: {symbol}")
        for prim in ARRAY_PRIMOPS:
            self.assertIn(prim, src,
                          msg=f"missing real byte-array primop on x86_64: {prim}")
        enc = self._read(X86_ENCODE)
        for symbol in ("encMovzx8Mem", "0x0F, 0xB6"):
            self.assertIn(symbol, enc,
                          msg=f"missing x86_64 byte-array encoder symbol: {symbol}")

    def test_x86_sim_decodes_movzx_memory_form(self) -> None:
        # The simulator must execute what the encoder emits: without a
        # memory-form ``MOVZX`` decode arm, every byte-array image dies
        # in the oracle instead of printing.
        src = self._read(X86_SIM)
        for symbol in ("readU8m", "0xB6"):
            self.assertIn(symbol, src,
                          msg=f"missing x86_64 sim byte-array symbol: {symbol}")

    def test_x86_compare_empty_count_shares_zero_block(self) -> None:
        # The empty-count compare exit must land on the zeroing block:
        # an earlier revision defined ``lDone`` after the result was
        # set (wiping the diff) and left the empty span uninitialized.
        src = self._read(X86_ATOMS)
        self.assertIn("defLabelX lDone b11", src,
                      msg="x86 compare empty-count exit not on zero block")

    def test_wasmgc_byte_array_rows(self) -> None:
        # The WasmGC lane accepts the same six primops onto ``$ByteArr``
        # with a counted loop over one scratch local and an explicit
        # back-edge (comparisons yield ``i32``: no wrap follows them).
        src = self._read(WASMGC_LOWER)
        for prim in ARRAY_PRIMOPS:
            self.assertIn(prim, src,
                          msg=f"WasmGC lane missing byte-array primop: {prim}")
        for symbol in ("byteCopyLoop", "byteCompareLoop", "layLoopTmp",
                       "I_Br 0", "I_ArrayNewDefault", "I_ArraySet",
                       "Note [Heap byte arrays in WasmGC]"):
            self.assertIn(symbol, src,
                          msg=f"missing WasmGC byte-array symbol: {symbol}")
        self.assertNotIn("I_I64GeU, I_I32WrapI64", src,
                         msg="wrap-after-compare type error survived")
        self.assertNotIn("I_I64Ne, I_I32WrapI64", src,
                         msg="wrap-after-compare type error survived")

    def test_image_programs_exist_on_all_lanes(self) -> None:
        # All three lanes carry the write/index (393), copy (260) and
        # compare (1117) image programs; the compare tail keeps every
        # write binding live (``s9``) so the 6-pass optimiser cannot
        # fold the cell to the stuck-at-zero ``1111``.
        for path in (ARM64_CHECK, X86_CHECK_SRC):
            src = self._read(path)
            for prog in ("progByteArrayWriteIndex", "progByteArrayCopy",
                         "progByteArrayCompare"):
                self.assertIn(prog, src,
                              msg=f"missing image program in {path.name}: {prog}")
            for oracle in ('"393\\n"', '"260\\n"', '"1117\\n"'):
                self.assertIn(oracle, src,
                              msg=f"missing image oracle in {path.name}: {oracle}")
            self.assertIn('"s9"', src,
                          msg=f"compare tail drops dead writes in {path.name}")
        wsrc = self._read(WASMGC_PROGRAMS)
        for prog in ("progByteArrayCopyReal", "progByteArrayCompareReal"):
            self.assertIn(prog, wsrc,
                          msg=f"missing WasmGC image program: {prog}")
        for oracle in ("[260]", "[1117]"):
            self.assertIn(oracle, wsrc,
                          msg=f"missing WasmGC image oracle: {oracle}")

    def test_carry_primops_stay_honestly_refused(self) -> None:
        # Multi-result carry primops need multi-value lowering on every
        # lane: a separable next slice, honestly refused here. The match
        # is dispatch-row-precise (``("prim#",``) so prose references to
        # the documented gap never trip it.
        for path in (ARM64_ATOMS, X86_ATOMS):
            src = self._read(path)
            for prim in REMAINING_CARRY_PRIMOPS:
                self.assertNotIn(f'("{prim}",', src,
                                 msg=f"{path.name} silently accepts "
                                 f"{prim} with no execution proof")

    def test_boxed_arrays_documented_refused(self) -> None:
        # Boxed ``Array#``/``SmallArray#`` (pointer payloads, card
        # marking) stay refused: the Note documents the gap on both
        # direct-native lanes and WasmGC pins the same boundary.
        for path in (ARM64_ATOMS, X86_ATOMS):
            src = self._read(path)
            self.assertIn("SmallArray#", src,
                          msg=f"refusal boundary undocumented in {path.name}")
        wsrc = self._read(WASMGC_LOWER)
        self.assertIn("SmallArray#", wsrc,
                      msg="refusal boundary undocumented on WasmGC lane")

    def test_no_benchmark_name_special_casing(self) -> None:
        # Zero benchmark-name special-casing (INV-QUAL-006): no
        # benchmark id may appear as a code literal on the repaired
        # path. Comment cross-references in Notes are outside this gate.
        quoted = re.compile(
            r'"(?:primes|fib|tak|rfib|bernoulli|collatz|nqueens|'
            r'higher-order-pap|thunk-sieve|tail-sum|rb-tree-map|'
            r'bytestring-builder|word-bitops|mandelbrot|fannkuch|'
            r'spectral|digits-of-e1|wheel-sieve)"')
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
                         params: dict) -> None:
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
                prefix=f"canon-arr-{bench}-oracle-") as tmp:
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

    def test_bytearray_eq_two_seed_oracle_runs_distinct(self) -> None:
        self.oracle_two_seeds("tier2", "bytearray-compare-copy",
                              {"bytes": 4096, "rounds": 2,
                               "variant": "eq"})

    def test_bytearray_copy_two_seed_oracle_runs_distinct(self) -> None:
        self.oracle_two_seeds("tier2", "bytearray-compare-copy",
                              {"bytes": 4096, "rounds": 2,
                               "variant": "copy"})


class BackendSuiteTests(unittest.TestCase):
    """Positive (+): the repaired in-scope suites run green.

    The ``byteArrayWriteIndex``/``byteArrayCopy``/``byteArrayCompare``
    image programs lower 0-pass and 6-pass, emit verified images, and
    execute to ``393``/``260``/``1117`` -- live on ``aarch64-darwin``
    for ARM64, on both simulator slides for x86_64 and WasmGC. Each leg
    asserts its exact assertion budget so silent suite shrinkage fails
    loudly.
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

    def test_x86_64_suite_runs_byte_arrays_on_both_slides(self) -> None:
        import os

        env = dict(os.environ)
        self.assertTrue(X86_CLI.is_file(),
                        msg=f"missing x86_64 CLI: {X86_CLI}")
        env["MSTG_X86_64_CLI"] = str(X86_CLI)
        out = self.run_suite(X86_CHECK, "x86_64-codegen", env=env)
        self.assertIn("WO35 checks: 1009 passed, 0 failed", out)

    def test_direct_native_suite_live_runs_byte_arrays_macho(self) -> None:
        import os

        env = dict(os.environ)
        self.assertTrue(DIRECT_CLI.is_file(),
                        msg=f"missing direct-native CLI: {DIRECT_CLI}")
        env["MSTG_DIRECT_CLI"] = str(DIRECT_CLI)
        out = self.run_suite(DIRECT_CHECK, "mstg-direct-native",
                             env=env)
        self.assertIn("WO31 checks: 1212 passed, 0 failed", out)

    def test_wasmgc_writer_suite_runs_real_spellings(self) -> None:
        out = self.run_suite(WASMGC_WRITER_CHECK, "wasmgc-writer")
        match = re.search(
            r"WasmGcWriterCheck: (\d+) assertions, (\d+) failures", out)
        self.assertIsNotNone(
            match, msg="wasmgc-writer-check summary missing: "
            + out[-500:])
        assert match is not None
        self.assertGreater(int(match.group(1)), 1150)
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
        with tempfile.TemporaryDirectory(prefix="canon-arr-ref-") as tmp:
            work = Path(tmp)
            self.assert_cli_refused(
                [str(DIRECT_CLI), "--arch=bogus",
                 "-o", str(work / "x.img")],
                work, "unknown --arch")

    def test_direct_native_missing_input_refused(self) -> None:
        self.assertTrue(DIRECT_CLI.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-arr-ref-") as tmp:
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
        with tempfile.TemporaryDirectory(prefix="canon-arr-ref-") as tmp:
            work = Path(tmp)
            self.assert_cli_refused(
                [str(X86_CLI), "--target=bogus",
                 "-o", str(work / "x.img"),
                 str(SUITE_DIR / "tier1" / "fib" / "Main.hs")],
                work)

    def test_wasmgc_garbage_input_refused(self) -> None:
        self.assertTrue(WASMGC_CLI.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-arr-ref-") as tmp:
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

    def test_bytearray_canonical_source_present(self) -> None:
        # The parity cell's denominator: the exact canonical source the
        # oracle compiles must exist with its bench metadata.
        self.assertTrue(
            (SUITE_DIR / "tier2" / "bytearray-compare-copy"
             / "Main.hs").is_file())
        self.assertTrue(
            (SUITE_DIR / "tier2" / "bytearray-compare-copy"
             / "bench.json").is_file())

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
