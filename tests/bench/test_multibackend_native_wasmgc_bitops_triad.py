# SPDX-License-Identifier: Apache-2.0
"""Direct Native (ARM64/x86_64) + WasmGC word bit-count/byteswap parity (Slot 7).

End-to-end proof for the Slot 7 bitop slice: the real canonical
``benchmarks/suite`` ``.hs`` source (``tier2/word-bitops``, whose STG
census shows ``word2Int#`` x17 and whose direct variant calls the raw
GHC primops ``popCnt64#``/``clz64#``/``ctz64#``/``byteSwap64#`` inline)
executes against the repaired in-tree backends, and the general
bit-count/byteswap lowering now agrees across all three lanes (ARM64
Mach-O/ELF, x86_64 ELF, WasmGC).

This slice closes the gap the two older Slot 7 triads pin as their
documented next slice (``popCnt64#``/``clz64#``/``ctz64#``/
``byteSwap64#`` honestly refused on direct native). Their refusal pins
for exactly these eight primops -- and their old suite budgets (WO35
719, WO31 834) -- are superseded by this file, which proves execution
instead of refusal at the new budgets (WO35 771, WO31 897,
wasmgc-writer 1078). The unsigned-``Word`` comparisons stay refused
(the remaining next gap, pinned below).

Lowering (verified instruction selection):

* ARM64 (``MstgToArm64Atoms``, Note [Word bit-count and byteswap]):
  ``clz64#`` is one ``CLZ`` (zero maps to 64), ``ctz64#`` is
  ``RBIT``+``CLZ`` (zero maps to 64 on every lane), ``byteSwap64#`` is
  one ``REV``, and ``popCnt64#`` goes ``FMOV D0``/``CNT``/``ADDV``/
  ``UMOV`` through ``V0``. Every base is verified against
  ``clang -target arm64-apple-macos`` (``otool -tV``). The shared
  ``rt.print_u64`` quotient is an unsigned ``UDIV``: the pre-fix signed
  ``SDIV`` misprinted every value ``>= 2^63`` (negative quotient and
  remainder poison the digit loop), which bit-count/byteswap outputs
  routinely reach.
* x86_64 (``X86_64BinaryEncode``, Note [Word bit-count and byteswap]):
  ``POPCNT``/``LZCNT``/``TZCNT r64, r64`` (``F3`` + ``REX.W`` +
  ``0F B8``/``BD``/``BC`` + ``/r``) and ``BSWAP r64`` (``REX.W`` +
  ``0F C8+rd``), every base verified against ``llvm-mc`` goldens; the
  ``X86_64SimOracle`` decodes the ``F3`` prefix and the ``0F C8..CF``
  arm (``LZCNT``/``TZCNT`` of zero yield 64).
* WasmGC (``MstgToWasmGc``): ``popCnt64#``/``clz64#``/``ctz64#`` map to
  ``i64.popcnt``/``i64.clz``/``i64.ctz`` (zero maps to 64, matching
  hardware); ``byteSwap64#`` is synthesized from shifts/masks/ors (the
  eight-term or-chain, including the ``(v >> 56)`` top-byte term).

Test triad (INV-QUAL-007) for the Slot 7 bitop pair of defects (missing
primop family + signed printer + dropped byteswap term):

* Regression: on the pre-fix tree the direct-native lanes have none of
  the eight primop names (``unsupported primop``), WasmGC has none of
  the eight rows, the ARM printer divides signed, and the byteswap
  synth drops its top byte. The contract legs below fail there (missing
  names/Notes/encoders, the signed quotient present, the top-byte term
  absent) and pass here. The ``bitCount`` image program (zero,
  all-ones and patterned inputs, zero mapping to 64) live-runs to
  ``17351713545959842855`` on ``aarch64-darwin`` (ARM64 lane, both opt
  levels), simulates to the same bytes on both x86_64 slides, and
  simulates through WasmGC (whose signed ``VI64`` channel reads the
  same bit pattern as ``-1095030527749708761``; the bit-identity
  ``signed + 2^64 == unsigned`` is pinned below).
* Positive (+): the pinned GHC 9.14 oracle runs the canonical cell live
  on two distinct canary seeds with distinct stdout, metrics sidecars,
  and a passing seeded canary (the INV-TEST-004 denominator), in both
  the ``direct`` and ``wrapper`` variants; the repaired in-scope suites
  run green at their exact budgets -- ``x86_64-codegen-check`` (771
  assertions incl. the ``bitCount`` simulator runs on both slides and
  both opt levels plus the five new ``llvm-mc`` encoder goldens),
  ``mstg-direct-native-check`` (897 assertions incl. the ``bitCount``
  Mach-O live execution on ``aarch64-darwin``), and
  ``wasmgc-writer-check`` (1078 assertions incl. the ``BitCount``
  tier34 sim agreement plus the ``0x79``/``0x7A``/``0x7B`` opcode
  pins); the hand-built ``bitcount`` MSTG image lowers through both
  CLIs and live-runs to ``17351713545959842855`` on ``aarch64-darwin``
  (ARM64 lane, both opt levels) while the x86_64 lane emits
  deterministic ELF images (execution of the same image is covered by
  the ``X86_64SimOracle`` session probe on both slides). Zero
  hand-coded benchmark kernels are used anywhere.
* Negative (-): every unexecutable leg fails closed with zero
  fabricated runs -- unknown ``--arch`` spellings, missing inputs,
  garbage/truncated ``mstg-wasmgc`` inputs, prebaked (constant) stdout,
  and tampered source hashes never pair; the narrow bit-count/byteswap
  spellings (``popCnt32#`` etc.) and the unsigned ``Word`` comparisons
  stay honestly refused on direct native (the documented next slices),
  and the shootout names ``spectral-norm``/``digits-of-e1`` still have
  no same-source ``.hs`` under ``benchmarks/suite`` so no ratio is
  claimed for them (INV-TEST-004). Live Wasm execution needs
  ``wasmtime``, which is absent on this host: that leg is recorded as
  unavailable, never faked. ``native-hs/llvm/``, ``native-hs/clr/``,
  and ``run_canonical_multibackend.py`` are untouched (other slots).

Slot scope: edits live in ``native-hs/codegen/`` + ``native-hs/wasmgc/``
plus this file; the test only *runs* the in-scope check binaries, the
CLIs, and the pinned oracle.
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
# integer-arithmetic baseline; ``word-bitops`` is the Tier-2 cell whose
# direct variant calls the raw bit-count/byteswap primops inline.
ORACLE_CASES: tuple[tuple[str, str, dict[str, object]], ...] = (
    ("tier1", "fib", {"n": 26}),
    ("tier2", "word-bitops", {"words": 200000}),
    ("tier2", "word-bitops", {"words": 200000, "variant": "wrapper"}),
)

ARM64_ATOMS = ROOT / "native-hs" / "codegen" / "MstgToArm64Atoms.hs"
X86_ATOMS = ROOT / "native-hs" / "codegen" / "MstgToX86_64Atoms.hs"
X86_ENCODE = ROOT / "native-hs" / "codegen" / "X86_64BinaryEncode.hs"
X86_SIM = ROOT / "native-hs" / "codegen" / "X86_64SimOracle.hs"
WASMGC_LOWER = ROOT / "native-hs" / "wasmgc" / "MstgToWasmGc.hs"
ARM64_CHECK = ROOT / "native-hs" / "codegen" / "MstgDirectNativeCheck.hs"
X86_CHECK_SRC = ROOT / "native-hs" / "codegen" / "X86_64CodegenCheck.hs"
WASMGC_WRITER_SRC = ROOT / "native-hs" / "wasmgc" / "WasmGcWriterCheck.hs"

# The eight bit-count/byteswap primop spellings this slice adds to both
# direct-native lanes and the WasmGC lane. Quoted as they appear in the
# Haskell dispatch rows.
BITOP_PRIMOPS: tuple[str, ...] = (
    '"popCnt64#"',
    '"popCnt#"',
    '"clz64#"',
    '"clz#"',
    '"ctz64#"',
    '"ctz#"',
    '"byteSwap64#"',
    '"byteSwap#"',
)

# The documented next slices: narrow bit-count/byteswap spellings and
# unsigned Word comparisons stay refused on direct native, pinned so a
# silent acceptance (or a silent source deletion) fails loudly. The
# match is dispatch-row-precise (``("prim#",``) so prose references to
# the documented gaps never trip it.
REMAINING_NARROW_BITOPS: tuple[str, ...] = (
    "popCnt32#",
    "clz32#",
    "ctz32#",
    "byteSwap32#",
    "byteSwap16#",
)
REMAINING_WORD_CMPS: tuple[str, ...] = (
    '"eqWord#"',
    '"neWord#"',
    '"ltWord#"',
    '"leWord#"',
    '"gtWord#"',
    '"geWord#"',
    '"eqWord64#"',
    '"neWord64#"',
)

# The bitCount oracle: bc(0, maxBound) + bc(1, 0x0123456789ABCDEF) with
# bc(v, w) = pop64(v)+clz64(v)+ctz64(v)+bswap64(v)
# + pop(w)+clz(w)+ctz(w)+bswap(w) mod 2^64. The WasmGC sim value
# channel is signed (VI64 !Int64), so the same bit pattern reads
# BITCOUNT_SIGNED there; the bit-identity is pinned by
# test_bitcount_signed_unsigned_identity below.
BITCOUNT_ORACLE = "17351713545959842855\n"
BITCOUNT_SIGNED = -1095030527749708761

COMPILE_TIMEOUT = 900
RUN_TIMEOUT = 300


def which(tool: str) -> str | None:
    """Absolute path of a host tool, or None when absent."""
    return shutil.which(tool)


def run_capture(cmd: list[str], timeout_s: int,
                **kwargs) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, capture_output=True, timeout=timeout_s,
                          **kwargs)


# ------------------------------------------------------------ .mstg builder
#
# Minimal S-expression writer mirroring MstgCodec's text projection
# ((ident - - "v" name - ord), (binder .. (reps "int") ..), (number ..),
# (primop ..), (closure ..) / (thunk ..), (bind ..) / (bind-group ..),
# (let ..) / (direct-call ..) / (var ..) / (mstg 3 ..)). The CLI replays
# thawText on it, so any shape drift fails closed instead of executing.


def _q(text: str) -> str:
    return '"' + text.replace("\\", "\\\\").replace('"', '\\"') + '"'


def _gid(name: str) -> str:
    return f"(ident {_q('test')} {_q('Main')} {_q('v')} {_q(name)} - -)"


def _lid(name: str, ord_: int) -> str:
    return f"(ident - - {_q('v')} {_q(name)} - {ord_})"


def _binder(ident: str, exported: bool) -> str:
    flag = "t" if exported else "-"
    return f"(binder {ident} (reps {_q('int')}) {flag})"


def _num(n: int) -> str:
    return f"(lit (number {_q('int')} {_q(str(n))}))"


def _var(name: str, ord_: int) -> str:
    return f"(var {_lid(name, ord_)})"


def _args(terms: list[str]) -> str:
    return "(args" + (" " + " ".join(terms) if terms else "") + ")"


def _op(primop: str, arg_terms: list[str]) -> str:
    return (f"(op (primop {_q(primop)}) {_args(arg_terms)} "
            f"(reps {_q('int')}) -)")


def _thunk(body: str, free: list[str]) -> str:
    free_s = "(free" + (" " + " ".join(free) if free else "") + ")"
    return (f"(closure {_q('updatable')} {_q('current')} {free_s} "
            f"(args) {body} - -)")


def _emit_call_fn(callee: str) -> str:
    return (f"(direct-call {_gid(callee)} {_args([])} "
            f"(reps {_q('int')}))")


def _emit_main(lets: list[tuple[str, int, str]],
               tail: str) -> str:
    body = tail
    for bname, bord, callee in reversed(lets):
        rhs = _thunk(_emit_call_fn(callee), [])
        body = (f"(let f (binds (bind {_binder(_lid(bname, bord), False)} "
                f"{rhs})) {body})")
    fn = (f"(bind {_binder(_gid('main'), True)} (closure {_q('reentrant')} "
          f"{_q('current')} (free) (args) {body} - -))")
    return f"(bind-group f (binds {fn}))"


def _nullary_item(name: str, body: str) -> str:
    fn = (f"(bind {_binder(_gid(name), True)} (closure {_q('reentrant')} "
          f"{_q('current')} (free) (args) {body} - -))")
    return f"(bind-group f (binds {fn}))"


def _sums_body(lits: list[tuple[str, int, str, int]],
               first_ord: int) -> str:
    """Nest the eight literal primop lets then sum them pairwise.

    a1 = p1 + c1; a2 = a1 + t1; a3 = a2 + s1; a4 = a3 + p2;
    a5 = a4 + c2; a6 = a5 + t2; tail = a6 + s2.
    """
    names = [nm for nm, _, _, _ in lits]
    ords = [od for _, od, _, _ in lits]
    sums = ["a1", "a2", "a3", "a4", "a5", "a6"]
    # (sum-name, ord, left-name, right-name); left may be a prior sum.
    pairs = [(names[0], names[1]), ("a1", names[2]), ("a2", names[3]),
             ("a3", names[4]), ("a4", names[5]), ("a5", names[6])]

    def ord_of(nm: str) -> int:
        if nm in names:
            return ords[names.index(nm)]
        return first_ord + sums.index(nm)

    body = _op("+#", [_var("a6", ord_of("a6")),
                      _var(names[7], ords[7])])
    for (nm, (x, y)) in zip(reversed(sums), reversed(pairs)):
        rhs = _thunk(_op("+#", [_var(x, ord_of(x)),
                                _var(y, ord_of(y))]),
                     [_lid(x, ord_of(x)), _lid(y, ord_of(y))])
        body = (f"(let f (binds (bind {_binder(_lid(nm, ord_of(nm)), False)} "
                f"{rhs})) {body})")
    for bname, bord, primop, lit in reversed(lits):
        rhs = _thunk(_op(primop, [_num(lit)]), [])
        body = (f"(let f (binds (bind {_binder(_lid(bname, bord), False)} "
                f"{rhs})) {body})")
    return body


def bitcount_mstg() -> str:
    """The bitCount image: bc0 over (0, maxBound), bc1 over (1, PAT).

    Nullary workers (literal operands, exercising the literal path;
    the check suites cover the register path through ``bc`` params).
    bc0 sums to 191, bc1 to 17351713545959842664, main to
    17351713545959842855 (independently cross-checked with a Python
    big-int oracle and the pinned GHC Data.Bits semantics).
    """
    mx = 18446744073709551615
    pat = 0x0123456789ABCDEF
    bc0 = [("p1", 1, "popCnt64#", 0), ("c1", 2, "clz64#", 0),
           ("t1", 3, "ctz64#", 0), ("s1", 4, "byteSwap64#", 0),
           ("p2", 5, "popCnt#", mx), ("c2", 6, "clz#", mx),
           ("t2", 7, "ctz#", mx), ("s2", 8, "byteSwap#", mx)]
    bc1 = [("p1", 1, "popCnt64#", 1), ("c1", 2, "clz64#", 1),
           ("t1", 3, "ctz64#", 1), ("s1", 4, "byteSwap64#", 1),
           ("p2", 5, "popCnt#", pat), ("c2", 6, "clz#", pat),
           ("t2", 7, "ctz#", pat), ("s2", 8, "byteSwap#", pat)]
    items = [
        _nullary_item("bc0", _sums_body(bc0, 9)),
        _nullary_item("bc1", _sums_body(bc1, 9)),
        _emit_main([("r1", 17, "bc0"), ("r2", 18, "bc1")],
                   _op("+#", [_var("r1", 17), _var("r2", 18)])),
    ]
    return (
        f"(mstg 3 (module {_q('test')} {_q('Main')} "
        f"{_q('llvm-phaseB')} {_q('2.3')}) (header) (advisory) "
        f"(datacons) (tycons) (externals) (items {' '.join(items)}))\n"
    )


class BitopContractTests(unittest.TestCase):
    """Regression (source contract): the bit-count/byteswap lowering.

    Fails on the pre-fix tree, which has none of the eight primop names
    on any lane (``unsupported primop``), divides the shared printer
    signed (misprinting every value ``>= 2^63``), and drops the
    ``(v >> 56)`` top byte of the WasmGC byteswap synth.
    """

    @staticmethod
    def _read(path: Path) -> str:
        if not path.is_file():
            raise AssertionError(f"missing owned source: {path}")
        return path.read_text(encoding="utf-8")

    def test_arm64_bitop_encoders_and_names(self) -> None:
        src = self._read(ARM64_ATOMS)
        for symbol in ("encClz64", "encRbit64", "encRev64",
                       "encFmovDFromX", "encCnt8b", "encAddvB",
                       "encUmovWB0", "0xDAC01000", "0xDAC00000",
                       "0xDAC00C00", "0x9E670000", "0x0E205800",
                       "0x0E31B800", "0x0E013C00",
                       "Note [Word bit-count and byteswap]",
                       "See Note [Word bit-count and byteswap]"):
            self.assertIn(symbol, src,
                          msg=f"missing arm64 bitop symbol: {symbol}")
        for prim in BITOP_PRIMOPS:
            self.assertIn(prim, src,
                          msg=f"missing real bitop primop on arm64: {prim}")

    def test_arm64_printer_unsigned_quotient(self) -> None:
        # The shared rt.print_u64 quotient must be an unsigned UDIV:
        # the pre-fix signed SDIV form misprinted every value >= 2^63,
        # which bit-count/byteswap outputs routinely reach.
        src = self._read(ARM64_ATOMS)
        self.assertIn("encUdiv64 4 2 3", src,
                      msg="printer quotient is not unsigned UDIV")
        self.assertNotIn("encSdiv64 4 2 3", src,
                         msg="signed printer quotient survived")
        self.assertIn("unsigned @UDIV@", src)

    def test_x86_bitop_encoders_and_names(self) -> None:
        src = self._read(X86_ENCODE)
        for symbol in ("encPopcntRR", "encLzcntRR", "encTzcntRR",
                       "encBswapR", "bitOpRR",
                       "Note [Word bit-count and byteswap]"):
            self.assertIn(symbol, src,
                          msg=f"missing x86_64 bitop symbol: {symbol}")
        atoms = self._read(X86_ATOMS)
        for prim in BITOP_PRIMOPS:
            self.assertIn(prim, atoms,
                          msg=f"missing real bitop primop on x86_64: {prim}")
        self.assertIn("See Note [Word bit-count and byteswap]", atoms)

    def test_x86_sim_decodes_f3_and_bswap(self) -> None:
        # The simulator must execute what the encoder emits: without a
        # ``0xF3`` prefix arm and an ``0F C8..CF`` arm, every bitop image
        # dies in the oracle instead of printing.
        src = self._read(X86_SIM)
        for symbol in ("bitOpDispatch", "0xF3", "0xC8",
                       "countLeadingZeros", "countTrailingZeros",
                       "byteSwap64",
                       "See Note [Word bit-count and byteswap]"):
            self.assertIn(symbol, src,
                          msg=f"missing x86_64 sim bitop symbol: {symbol}")

    def test_wasmgc_bitop_rows(self) -> None:
        # The WasmGC lane accepts the same eight primops (``i64`` lane);
        # byteswap is the eight-term shift/mask/or synth including the
        # ``(v >> 56)`` top-byte term the first synth dropped.
        src = self._read(WASMGC_LOWER)
        for prim in BITOP_PRIMOPS:
            self.assertIn(prim, src,
                          msg=f"WasmGC lane missing bitop primop: {prim}")
        for symbol in ("I_I64Popcnt", "I_I64Clz", "I_I64Ctz",
                       "byteSwap64", "shr 56 a"):
            self.assertIn(symbol, src,
                          msg=f"missing WasmGC bitop symbol: {symbol}")

    def test_bitcount_image_programs_exist(self) -> None:
        # Both in-scope suites and the WasmGC writer carry the
        # zero/all-ones/patterned ``bitCount`` image program (zero maps
        # to 64 for clz/ctz on every lane).
        for path in (ARM64_CHECK, X86_CHECK_SRC):
            src = self._read(path)
            self.assertIn("progBitCount", src,
                          msg=f"missing bitCount program in {path.name}")
            self.assertIn("17351713545959842855\\n", src,
                          msg=f"missing bitCount oracle in {path.name}")
        wsrc = self._read(WASMGC_WRITER_SRC)
        self.assertIn("t34BitCount", wsrc,
                      msg="missing BitCount tier34 program")
        self.assertIn("-1095030527749708761", wsrc,
                      msg="missing BitCount signed sim reading")

    def test_bitcount_signed_unsigned_identity(self) -> None:
        # The WasmGC sim value channel is signed (VI64 !Int64): the
        # unsigned cross-lane oracle and the signed sim reading name the
        # same bit pattern.
        self.assertEqual(BITCOUNT_SIGNED + 2 ** 64, 17351713545959842855)

    def test_narrow_bitops_stay_honestly_refused(self) -> None:
        # Narrow spellings need width-aware lowering on every lane: a
        # separable next slice, honestly refused here. The match is
        # dispatch-row-precise (``("prim#",``) so prose references to
        # the documented gap never trip it.
        for path in (ARM64_ATOMS, X86_ATOMS, WASMGC_LOWER):
            src = self._read(path)
            for prim in REMAINING_NARROW_BITOPS:
                self.assertNotIn(f'("{prim}",', src,
                                 msg=f"{path.name} silently accepts "
                                 f"{prim} with no execution proof")

    def test_unsigned_word_comparisons_stay_refused(self) -> None:
        # Unsigned Word comparisons need unsigned condition codes on
        # both lanes: the remaining next slice, honestly refused here.
        for path in (ARM64_ATOMS, X86_ATOMS):
            src = self._read(path)
            for prim in REMAINING_WORD_CMPS:
                name = prim.strip('"')
                self.assertNotIn(f'("{name}",', src,
                                 msg=f"{path.name} silently accepts "
                                 f"{prim} with no execution proof")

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
                prefix=f"canon-s7b-{bench}-oracle-") as tmp:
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

    def test_word_bitops_direct_two_seed_oracle(self) -> None:
        self.oracle_two_seeds("tier2", "word-bitops", {"words": 200000})

    def test_word_bitops_wrapper_two_seed_oracle(self) -> None:
        self.oracle_two_seeds("tier2", "word-bitops",
                              {"words": 200000, "variant": "wrapper"})


class BackendSuiteTests(unittest.TestCase):
    """Positive (+): the repaired in-scope suites run green.

    The ``bitCount`` image program (zero/all-ones/patterned inputs over
    all eight primops, zero mapping to 64 for clz/ctz) lowers 0-pass and
    6-pass, emits verified Mach-O/ELF/PE images, and executes to
    ``17351713545959842855`` -- live on ``aarch64-darwin`` for ARM64,
    on both simulator slides for x86_64, and through the WasmGC sim
    oracle (signed reading ``-1095030527749708761``, same bits). The
    x86_64 suite additionally pins the five new encoder bytes against
    ``llvm-mc``; the WasmGC writer suite pins the ``0x79``/``0x7A``/
    ``0x7B`` opcodes. Each leg asserts the exact assertion budget so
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

    def test_x86_64_suite_runs_bitcount_on_both_slides(self) -> None:
        import os

        env = dict(os.environ)
        self.assertTrue(X86_CLI.is_file(),
                        msg=f"missing x86_64 CLI: {X86_CLI}")
        env["MSTG_X86_64_CLI"] = str(X86_CLI)
        out = self.run_suite(X86_CHECK, "x86_64-codegen", env=env)
        self.assertIn("WO35 checks: 771 passed, 0 failed", out)

    def test_direct_native_suite_live_runs_bitcount_macho(self) -> None:
        import os

        env = dict(os.environ)
        self.assertTrue(DIRECT_CLI.is_file(),
                        msg=f"missing direct-native CLI: {DIRECT_CLI}")
        env["MSTG_DIRECT_CLI"] = str(DIRECT_CLI)
        out = self.run_suite(DIRECT_CHECK, "mstg-direct-native",
                             env=env)
        self.assertIn("WO31 checks: 897 passed, 0 failed", out)

    def test_wasmgc_writer_suite_covers_bitcount(self) -> None:
        import os

        env = dict(os.environ)
        self.assertTrue(WASMGC_CLI.is_file(),
                        msg=f"missing wasmgc CLI: {WASMGC_CLI}")
        env["MSTG_WASMGC_BIN"] = str(WASMGC_CLI)
        out = self.run_suite(WASMGC_WRITER_CHECK, "wasmgc-writer",
                             env=env)
        self.assertIn(
            "WasmGcWriterCheck: 1078 assertions, 0 failures", out)


class BitCountCliTests(unittest.TestCase):
    """Positive (+): the bitCount image lowers through both CLIs.

    The same hand-built ``bitcount`` MSTG module (two nullary workers
    inside the 26-live-scalar frame budget, main summing the partials
    to 17351713545959842855) compiles on both direct-native lanes. On
    ``aarch64-darwin`` the Mach-O image live-runs to the oracle on both
    opt levels (literal path; the suites cover the register path); the
    x86_64 lane emits deterministic ELF images (execution of the same
    image is covered by the ``X86_64SimOracle`` session probe on both
    slides, since simulator-only hosts cannot live-run ELF).
    """

    def write_bitcount(self, work: Path) -> Path:
        probe = work / "bitcount.mstg"
        probe.write_text(bitcount_mstg(), encoding="utf-8")
        return probe

    def compile_cli(self, cli: Path, arch: str, probe: Path, out: Path,
                    opt: bool) -> None:
        cmd = [str(cli), f"--arch={arch}"]
        if opt:
            cmd.append("--opt-mstg")
        cmd += ["-o", str(out), str(probe)]
        proc = run_capture(cmd, RUN_TIMEOUT)
        log = ((proc.stdout or b"").decode("utf-8", "replace")
               + (proc.stderr or b"").decode("utf-8", "replace"))
        self.assertEqual(proc.returncode, 0,
                         msg=f"CLI refused bitcount {arch} "
                         f"opt={opt}: " + log[-2000:])
        self.assertTrue(out.is_file(),
                        msg="CLI claimed success but emitted no artifact")

    def test_arm64_bitcount_live_runs_both_opt_levels(self) -> None:
        import sys as _sys

        if _sys.platform != "darwin":
            self.skipTest("ARM64 live leg needs aarch64-darwin host")
        self.assertTrue(DIRECT_CLI.is_file(),
                        msg=f"missing direct-native CLI: {DIRECT_CLI}")
        with tempfile.TemporaryDirectory(prefix="canon-s7b-bc-") as tmp:
            work = Path(tmp)
            probe = self.write_bitcount(work)
            for opt in (False, True):
                tag = "opt6" if opt else "opt0"
                img = work / f"bitcount-{tag}.img"
                self.compile_cli(DIRECT_CLI, "darwin-arm64", probe,
                                 img, opt)
                proc = run_capture([str(img)], RUN_TIMEOUT,
                                   env={"PATH": "/usr/bin:/bin"})
                self.assertEqual(proc.returncode, 0,
                                 msg=f"bitcount live failed {tag}: "
                                 + ((proc.stderr or b"").decode(
                                     "utf-8", "replace")[:500]))
                self.assertEqual((proc.stdout or b"").decode(
                    "utf-8", "replace"), BITCOUNT_ORACLE)

    def test_x86_64_bitcount_emits_deterministic_elf(self) -> None:
        self.assertTrue(X86_CLI.is_file(),
                        msg=f"missing x86_64 CLI: {X86_CLI}")
        with tempfile.TemporaryDirectory(prefix="canon-s7b-bc-") as tmp:
            work = Path(tmp)
            probe = self.write_bitcount(work)
            for opt in (False, True):
                tag = "opt6" if opt else "opt0"
                img = work / f"bitcount-{tag}.elf"
                img2 = work / f"bitcount-{tag}-rerun.elf"
                self.compile_cli(X86_CLI, "linux-x86_64", probe,
                                 img, opt)
                self.compile_cli(X86_CLI, "linux-x86_64", probe,
                                 img2, opt)
                self.assertEqual(img.read_bytes(), img2.read_bytes(),
                                 msg="x86_64 emission nondeterministic "
                                 f"{tag}")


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
        with tempfile.TemporaryDirectory(prefix="canon-s7b-ref-") as tmp:
            work = Path(tmp)
            self.assert_cli_refused(
                [str(DIRECT_CLI), "--arch=bogus",
                 "-o", str(work / "x.img")],
                work, "unknown --arch")

    def test_direct_native_missing_input_refused(self) -> None:
        self.assertTrue(DIRECT_CLI.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s7b-ref-") as tmp:
            work = Path(tmp)
            out = work / "x.img"
            self.assert_cli_refused(
                [str(DIRECT_CLI), "--arch=darwin-arm64",
                 "-o", str(out)],
                work, "at least one input module")
            self.assertFalse(out.exists(),
                             msg="refusal must emit no artifact")

    def test_x86_native_unknown_arch_refused(self) -> None:
        self.assertTrue(X86_CLI.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s7b-ref-") as tmp:
            work = Path(tmp)
            self.assert_cli_refused(
                [str(X86_CLI), "--arch=bogus",
                 "-o", str(work / "x.img"),
                 str(SUITE_DIR / "tier1" / "fib" / "Main.hs")],
                work)

    def test_wasmgc_garbage_input_refused(self) -> None:
        self.assertTrue(WASMGC_CLI.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s7b-ref-") as tmp:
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

    def test_wasmtime_leg_recorded(self) -> None:
        # Live Wasm execution needs wasmtime, which is absent on this
        # host: the leg is recorded as unavailable, never faked. If a
        # future host provides it, this leg proves availability without
        # claiming any execution.
        exe = which("wasmtime")
        if exe is None:
            self.assertIsNone(exe)
            return
        proc = run_capture([exe, "--version"], 60)
        self.assertEqual(proc.returncode, 0)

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
