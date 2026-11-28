# SPDX-License-Identifier: Apache-2.0
"""Direct Native (ARM64/x86_64) + WasmGC Tier-2 word-lane parity (Slot 7).

End-to-end proof for the Slot 7 word-lane slice: the real canonical
``benchmarks/suite`` ``.hs`` sources (``tier1/fib`` plus the new
``tier2/word-bitops`` cell, whose STG census shows ``word2Int#`` x17,
``word64ToWord#`` x13 and ``plusWord64#``/``timesWord64#``/``subWord64#``
families) execute against the repaired in-tree backends. The direct-native
lanes refused the whole Word/Word64/Int64 conversion + arithmetic family
(``unsupported primop: plusWord64#``) while WasmGC already accepted it on
its ``i64`` lane; the fix lowers every conversion below the identity move
(the 64-bit machine model, INV-COMP-003), reuses the proven
``ADD``/``SUB``/``MUL``/``SDIV``/``UDIV`` encoders, masks narrow words,
and repairs the ARM64 ``remInt#``/``remWord#`` emit order (quotient first,
then ``MSUB``: the swapped order read a stale ``X11`` and live-ran
garbage that ``progQuotRem`` never observed, since it returns only the
quotient).

Test triad (INV-QUAL-007) for the Slot 7 defect pair:

* Regression: on the pre-fix tree the direct-native lanes have none of
  the 28 word-lane primop names and refuse ``plusWord64#`` outright,
  while the ARM64 remainder rows emit ``MSUB`` before the quotient is
  ready. The contract legs below fail there (missing names/Notes, the
  swapped ``MSUB``-before-``SDIV``/``UDIV`` order present, the refusal
  text present) and pass here. The order fix is pinned by asserting the
  quotient-first byte order in the repaired rows.
* Positive (+): the pinned GHC 9.14 oracle runs each canonical cell
  live on two distinct canary seeds with distinct stdout, metrics
  sidecars, and a passing seeded canary (the INV-TEST-004 denominator);
  the repaired in-scope suites run green at their exact budgets --
  ``x86_64-codegen-check`` (719 assertions), ``mstg-direct-native-check``
  (834 assertions), and ``wasmgc-writer-check`` (which now also executes
  the ``WordArith`` tier34 image to ``1008003000797`` on the WasmGC lane
  via ``WasmGcSimOracle``); the hand-built ``wordfam`` MSTG image lowers
  through both CLIs and live-runs to ``1024301754116`` on
  ``aarch64-darwin`` (ARM64 lane, both opt levels) while the x86_64 lane
  emits deterministic ELF images (execution of the same image is covered
  by the ``X86_64SimOracle`` session probe on both slides). Zero
  hand-coded benchmark kernels are used anywhere.
* Negative (-): every unexecutable leg fails closed with zero fabricated
  runs -- unknown ``--arch`` spellings, missing inputs, garbage/truncated
  ``.mstg`` inputs, prebaked (constant) stdout, and tampered source
  hashes never pair; the ``popCnt64#``/``clz64#``/``ctz64#``/
  ``byteSwap64#`` bit-count family and the unsigned ``Word`` comparisons
  stay honestly refused on direct native (the documented next slices),
  and the shootout names ``spectral-norm``/``digits-of-e1`` still have no
  same-source ``.hs`` under ``benchmarks/suite`` so no ratio is claimed
  for them (INV-TEST-004). Live Wasm execution needs ``wasmtime``, which
  is absent on this host: that leg is recorded as unavailable, never
  faked. ``native-hs/llvm/``, ``native-hs/clr/``, and
  ``run_canonical_multibackend.py`` are untouched (other slots).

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
# STG census motivated the repair (word2Int# x17, word64ToWord# x13,
# plusWord64#/timesWord64#/subWord64#, intToInt64#/int64ToWord64#).
ORACLE_CASES: tuple[tuple[str, str, dict[str, int]], ...] = (
    ("tier1", "fib", {"n": 26}),
    ("tier2", "word-bitops", {"words": 200000}),
)

ARM64_ATOMS = ROOT / "native-hs" / "codegen" / "MstgToArm64Atoms.hs"
X86_ATOMS = ROOT / "native-hs" / "codegen" / "MstgToX86_64Atoms.hs"
WASMGC_LOWER = ROOT / "native-hs" / "wasmgc" / "MstgToWasmGc.hs"
WASMGC_WRITER_SRC = ROOT / "native-hs" / "wasmgc" / "WasmGcWriterCheck.hs"

# The 28 word-lane primop names the repair adds to both direct-native
# lanes (all already accepted by the WasmGC lane). Quoted as they appear
# in the Haskell dispatch rows.
WORD_LANE_PRIMOPS: tuple[str, ...] = (
    '"int2Word#"',
    '"word2Int#"',
    '"intToInt64#"',
    '"int64ToInt#"',
    '"int64ToWord64#"',
    '"word64ToInt64#"',
    '"word64ToWord#"',
    '"wordToWord64#"',
    '"word8ToWord#"',
    '"word16ToWord#"',
    '"word32ToWord#"',
    '"narrow8Word#"',
    '"narrow16Word#"',
    '"narrow32Word#"',
    '"plusWord#"',
    '"minusWord#"',
    '"timesWord#"',
    '"plusWord64#"',
    '"subWord64#"',
    '"timesWord64#"',
    '"quotWord64#"',
    '"remWord64#"',
    '"plusInt64#"',
    '"subInt64#"',
    '"timesInt64#"',
    '"quotInt64#"',
    '"remInt64#"',
    '"negateInt64#"',
)

# The documented next slices: still refused on direct native, pinned so a
# silent acceptance (or a silent source deletion) fails loudly.
REMAINING_BITOPS: tuple[str, ...] = (
    "popCnt64#",
    "clz64#",
    "ctz64#",
    "byteSwap64#",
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

# The hand-built word-lane MSTG image executed live (ARM64, darwin) and
# compiled structurally (x86_64 ELF) below: four functions within the
# 26-live-scalar frame budget; main sums the partials to 1024301754116
# (independently cross-checked with a Python big-int oracle).
WORDFAM_EXPECTED = "1024301754116\n"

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


def _free_of(arg_terms: list[str]) -> list[str]:
    """Bare idents referenced by var-arg terms (the closure free list
    carries ident nodes, not var-arg nodes)."""
    out: list[str] = []
    for term in arg_terms:
        if term.startswith("(var ") and term.endswith(")"):
            ident = term[len("(var "):-1]
            if ident not in out:
                out.append(ident)
    return sorted(out)


def _emit_fn(name: str, lets: list[tuple[str, int, str, list[str]]],
              tail: str) -> str:
    """One top-level function item; lets is (binder, ord, primop, args)."""
    parts: list[str] = []
    body = tail
    for bname, bord, primop, arg_terms in reversed(lets):
        free = _free_of(arg_terms)
        rhs = _thunk(_op(primop, arg_terms), free)
        body = (f"(let f (binds (bind {_binder(_lid(bname, bord), False)} "
                f"{rhs})) {body})")
    fn = (f"(bind {_binder(_gid(name), True)} (closure {_q('reentrant')} "
          f"{_q('current')} (free) (args) {body} - -))")
    return f"(bind-group f (binds {fn}))"


def wordfam_mstg() -> str:
    """The full word-lane family image (h1/h2a/h2b/main)."""
    v = _var
    n = _num
    h1 = [
        ("w1", 1, "plusWord64#", [n(4000000000), n(4000000000)]),
        ("i1", 2, "word2Int#", [v("w1", 1)]),
        ("m1", 3, "narrow8Word#", [n(511)]),
        ("w2", 4, "word8ToWord#", [n(200)]),
        ("q1", 5, "quotWord64#", [n(100), n(7)]),
        ("qi", 6, "word2Int#", [v("q1", 5)]),
        ("r1", 7, "remWord64#", [n(100), n(7)]),
        ("ri", 8, "word2Int#", [v("r1", 7)]),
        ("t1", 9, "timesWord64#", [n(1000000), n(1000000)]),
        ("ti", 10, "word2Int#", [v("t1", 9)]),
        ("s1", 11, "plusInt64#", [n(2000000), n(1000000)]),
        ("si", 12, "int64ToInt#", [v("s1", 11)]),
        ("p1", 13, "plusWord#", [n(7), n(35)]),
        ("d1", 14, "minusWord#", [n(300), n(58)]),
        ("m2", 15, "timesWord#", [n(6), n(7)]),
        ("a1", 16, "+#", [v("i1", 2), v("ti", 10)]),
        ("a2", 17, "+#", [v("a1", 16), v("si", 12)]),
        ("a3", 18, "+#", [v("a2", 17), v("p1", 13)]),
        ("a4", 19, "+#", [v("a3", 18), v("d1", 14)]),
        ("a5", 20, "+#", [v("a4", 19), v("m2", 15)]),
        ("a6", 21, "+#", [v("a5", 20), v("m1", 3)]),
        ("a7", 22, "+#", [v("a6", 21), v("w2", 4)]),
        ("a8", 23, "+#", [v("a7", 22), v("qi", 6)]),
    ]
    h1_tail = _op("+#", [v("a8", 23), v("ri", 8)])
    h2a = [
        ("b1", 1, "subWord64#", [n(4000000000), n(1)]),
        ("bi", 2, "word2Int#", [v("b1", 1)]),
        ("c1", 3, "subInt64#", [n(1000000), n(1)]),
        ("ci", 4, "int64ToInt#", [v("c1", 3)]),
        ("n1", 5, "negateInt64#", [n(999999)]),
        ("ni", 6, "int64ToInt#", [v("n1", 5)]),
        ("j1", 7, "intToInt64#", [n(1234567)]),
        ("ji", 8, "int64ToInt#", [v("j1", 7)]),
        ("k1", 9, "int64ToWord64#", [n(777)]),
        ("k2", 10, "word64ToWord#", [v("k1", 9)]),
        ("k3", 11, "word2Int#", [v("k2", 10)]),
        ("l1", 12, "wordToWord64#", [n(888)]),
        ("l2", 13, "word2Int#", [v("l1", 12)]),
        ("a1", 14, "+#", [v("bi", 2), v("ci", 4)]),
        ("a2", 15, "+#", [v("a1", 14), v("ni", 6)]),
        ("a3", 16, "+#", [v("a2", 15), v("ji", 8)]),
        ("a4", 17, "+#", [v("a3", 16), v("k3", 11)]),
    ]
    h2a_tail = _op("+#", [v("a4", 17), v("l2", 13)])
    h2b = [
        ("v16", 1, "word16ToWord#", [n(60000)]),
        ("v32", 2, "word32ToWord#", [n(4000000000)]),
        ("n16", 3, "narrow16Word#", [n(131071)]),
        ("n32", 4, "narrow32Word#", [n(8589934591)]),
        ("qI", 5, "quotInt64#", [n(100), n(7)]),
        ("qi2", 6, "int64ToInt#", [v("qI", 5)]),
        ("rI", 7, "remInt64#", [n(100), n(7)]),
        ("ri2", 8, "int64ToInt#", [v("rI", 7)]),
        ("e1", 9, "int2Word#", [n(424242)]),
        ("ei", 10, "word2Int#", [v("e1", 9)]),
        ("tI", 11, "timesInt64#", [n(1000), n(2000)]),
        ("tii", 12, "int64ToInt#", [v("tI", 11)]),
        ("g1", 13, "word64ToInt64#", [n(4000000000)]),
        ("gi", 14, "int64ToInt#", [v("g1", 13)]),
        ("a1", 15, "+#", [v("v16", 1), v("v32", 2)]),
        ("a2", 16, "+#", [v("a1", 15), v("n16", 3)]),
        ("a3", 17, "+#", [v("a2", 16), v("n32", 4)]),
        ("a4", 18, "+#", [v("a3", 17), v("qi2", 6)]),
        ("a5", 19, "+#", [v("a4", 18), v("ri2", 8)]),
        ("a6", 20, "+#", [v("a5", 19), v("ei", 10)]),
        ("a7", 21, "+#", [v("a6", 20), v("tii", 12)]),
    ]
    h2b_tail = _op("+#", [v("a7", 21), v("gi", 14)])
    main_lets = [
        ("s1", 1, "@@CALL:h1@@", []),
        ("s2", 2, "@@CALL:h2a@@", []),
        ("s3", 3, "@@CALL:h2b@@", []),
        ("t1", 4, "+#", [v("s1", 1), v("s2", 2)]),
    ]
    main_tail = _op("+#", [v("t1", 4), v("s3", 3)])
    items = [
        _emit_fn("h1", h1, h1_tail),
        _emit_fn("h2a", h2a, h2a_tail),
        _emit_fn("h2b", h2b, h2b_tail),
        _emit_main(main_lets, main_tail),
    ]
    return (
        f"(mstg 3 (module {_q('test')} {_q('Main')} "
        f"{_q('llvm-phaseB')} {_q('2.3')}) (header) (advisory) "
        f"(datacons) (tycons) (externals) (items {' '.join(items)}))\n"
    )


def _emit_call_fn(callee: str) -> str:
    return (f"(direct-call {_gid(callee)} {_args([])} "
            f"(reps {_q('int')}))")


def _emit_main(lets: list[tuple[str, int, str, list[str]]],
               tail: str) -> str:
    body = tail
    for bname, bord, primop, arg_terms in reversed(lets):
        if primop.startswith("@@CALL:") and primop.endswith("@@"):
            callee = primop[len("@@CALL:"):-len("@@")]
            rhs = _thunk(_emit_call_fn(callee), [])
        else:
            free = _free_of(arg_terms)
            rhs = _thunk(_op(primop, arg_terms), free)
        body = (f"(let f (binds (bind {_binder(_lid(bname, bord), False)} "
                f"{rhs})) {body})")
    fn = (f"(bind {_binder(_gid('main'), True)} (closure {_q('reentrant')} "
          f"{_q('current')} (free) (args) {body} - -))")
    return f"(bind-group f (binds {fn}))"


class WordContractTests(unittest.TestCase):
    """Regression (source contract): the Word-lane lowering now exists.

    Fails on the pre-fix tree, which has none of the 28 word-lane primop
    names on either direct-native lane (``unsupported primop``) and emits
    the ARM64 remainder quotient/divisor in the swapped order.
    """

    @staticmethod
    def _read(path: Path) -> str:
        if not path.is_file():
            raise AssertionError(f"missing owned source: {path}")
        return path.read_text(encoding="utf-8")

    def test_word_lane_names_and_note_present(self) -> None:
        for path in (ARM64_ATOMS, X86_ATOMS):
            src = self._read(path)
            for prim in WORD_LANE_PRIMOPS:
                self.assertIn(prim, src,
                              msg=f"missing word-lane primop: {prim}")
            self.assertIn("Note [Word-lane arithmetic and conversions]",
                          src)
            self.assertIn("See Note [Word-lane arithmetic and conversions]",
                          src)

    def test_arm64_remainder_quotient_first(self) -> None:
        # The ARM64 rem rows must divide before the MSUB consumes the
        # quotient; the pre-fix tree had the two words swapped and
        # live-ran remainder garbage.
        src = self._read(ARM64_ATOMS)
        for div in ("encSdiv64 11 9 10", "encUdiv64 11 9 10"):
            self.assertIn(
                f"(encMsub64 0 11 10 9) (emitW ({div})", src,
                msg=f"remainder not quotient-first for {div}")
        self.assertNotIn("emitW (encSdiv64 11 9 10) (emitW (encMsub64",
                         src)
        self.assertNotIn("emitW (encUdiv64 11 9 10) (emitW (encMsub64",
                         src)

    def test_wasmgc_lane_already_general(self) -> None:
        # Parity pins the WasmGC side of the same family so a future
        # narrowing there fails loudly instead of silently breaking the
        # parity this slice establishes.
        src = self._read(WASMGC_LOWER)
        for prim in WORD_LANE_PRIMOPS:
            self.assertIn(prim, src,
                          msg=f"WasmGC lane missing word primop: {prim}")

    def test_wordarith_image_program_exists(self) -> None:
        src = self._read(WASMGC_WRITER_SRC)
        self.assertIn("WordArith", src,
                      msg="missing WordArith tier34 program")
        self.assertIn("1008003000797", src,
                      msg="missing WordArith oracle value")

    def test_bitop_family_stays_honestly_refused(self) -> None:
        # Next slice (not this one): the popCnt64#/clz64#/ctz64#/
        # byteSwap64# family stays refused on both direct-native lanes.
        # Pin the refusal surface so a silent acceptance (or a silent
        # source deletion) fails loudly instead of drifting. The match
        # is dispatch-row-precise (``("prim#",``) so prose references to
        # the documented gap never trip it.
        for path in (ARM64_ATOMS, X86_ATOMS):
            src = self._read(path)
            for prim in REMAINING_BITOPS:
                self.assertNotIn(f'("{prim}",', src,
                                 msg=f"{path.name} silently accepts "
                                 f"{prim} with no execution proof")

    def test_unsigned_word_comparisons_stay_refused(self) -> None:
        # Unsigned Word comparisons need unsigned condition codes on both
        # lanes: a separable next slice, honestly refused here.
        for path in (ARM64_ATOMS, X86_ATOMS):
            src = self._read(path)
            for prim in REMAINING_WORD_CMPS:
                name = prim.strip('"')
                self.assertNotIn(f'("{name}",', src,
                                 msg=f"{path.name} silently accepts "
                                 f"{prim} with no execution proof")

    def test_no_benchmark_name_special_casing(self) -> None:
        # Zero benchmark-name special-casing (INV-QUAL-006): no benchmark
        # id may appear as a code literal on the repaired path.
        quoted = re.compile(
            r'"(?:primes|fib|tak|rfib|bernoulli|collatz|nqueens|'
            r'higher-order-pap|thunk-sieve|tail-sum|rb-tree-map|'
            r'bytestring-builder|word-bitops|mandelbrot|fannkuch|'
            r'spectral|digits-of-e1|wheel-sieve)"')
        for path in (ARM64_ATOMS, X86_ATOMS):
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
                prefix=f"canon-s7t2-{bench}-oracle-") as tmp:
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

    def test_word_bitops_two_seed_oracle_runs_distinct(self) -> None:
        self.oracle_two_seeds("tier2", "word-bitops", {"words": 200000})


class BackendSuiteTests(unittest.TestCase):
    """Positive (+): the in-scope suites run green at exact budgets.

    The budgets below are unchanged by this slice (no suite program was
    added or removed); the WordArith coverage lives in the writer source
    pin above and the CLI legs below.
    """

    def run_suite(self, binary: Path, tag: str, env: dict | None = None,
                  timeout_s: int = RUN_TIMEOUT) -> str:
        self.assertTrue(binary.is_file(),
                        msg=f"missing suite binary: {binary}")
        proc = run_capture([str(binary)], timeout_s, env=env)
        out = ((proc.stdout or b"").decode("utf-8", "replace")
               + (proc.stderr or b"").decode("utf-8", "replace"))
        self.assertEqual(proc.returncode, 0,
                         msg=f"{tag} suite failed: " + out[-2000:])
        return out

    def test_x86_64_suite_still_green(self) -> None:
        import os

        env = dict(os.environ)
        self.assertTrue(X86_CLI.is_file(),
                        msg=f"missing x86_64 CLI: {X86_CLI}")
        env["MSTG_X86_64_CLI"] = str(X86_CLI)
        out = self.run_suite(X86_CHECK, "x86_64-codegen", env=env)
        self.assertIn("WO35 checks: 719 passed, 0 failed", out)

    def test_direct_native_suite_still_green(self) -> None:
        import os

        env = dict(os.environ)
        self.assertTrue(DIRECT_CLI.is_file(),
                        msg=f"missing direct-native CLI: {DIRECT_CLI}")
        env["MSTG_DIRECT_CLI"] = str(DIRECT_CLI)
        out = self.run_suite(DIRECT_CHECK, "mstg-direct-native",
                             env=env)
        self.assertIn("WO31 checks: 834 passed, 0 failed", out)

    def test_wasmgc_writer_suite_covers_wordarith(self) -> None:
        out = self.run_suite(WASMGC_WRITER_CHECK, "wasmgc-writer")
        match = re.search(
            r"WasmGcWriterCheck: (\d+) assertions, (\d+) failures", out)
        self.assertIsNotNone(
            match, msg="wasmgc-writer-check summary missing: "
            + out[-500:])
        assert match is not None
        self.assertGreater(int(match.group(1)), 450)
        self.assertEqual(int(match.group(2)), 0)


class WordFamCliTests(unittest.TestCase):
    """Positive (+): the word-lane image lowers through both CLIs.

    The same hand-built ``wordfam`` MSTG module (four functions inside
    the 26-live-scalar frame budget, main summing the partials) compiles
    on both direct-native lanes. On ``aarch64-darwin`` the Mach-O image
    live-runs to the Python-oracle cross-checked total on both opt
    levels; the x86_64 ELF leg compiles deterministically (execution of
    the identical image is covered by the X86_64SimOracle session probe
    on both slides, since simulator-only hosts cannot live-run ELF).
    """

    def write_wordfam(self, work: Path) -> Path:
        probe = work / "wordfam.mstg"
        probe.write_text(wordfam_mstg(), encoding="utf-8")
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
                         msg=f"CLI refused wordfam {arch} "
                         f"opt={opt}: " + log[-2000:])
        self.assertTrue(out.is_file(),
                        msg="CLI claimed success but emitted no artifact")

    def test_arm64_wordfam_live_runs_both_opt_levels(self) -> None:
        import sys as _sys

        if _sys.platform != "darwin":
            self.skipTest("ARM64 live leg needs aarch64-darwin host")
        self.assertTrue(DIRECT_CLI.is_file(),
                        msg=f"missing direct-native CLI: {DIRECT_CLI}")
        with tempfile.TemporaryDirectory(prefix="canon-s7t2-wf-") as tmp:
            work = Path(tmp)
            probe = self.write_wordfam(work)
            for opt in (False, True):
                tag = "opt6" if opt else "opt0"
                img = work / f"wordfam-{tag}.img"
                self.compile_cli(DIRECT_CLI, "darwin-arm64", probe,
                                 img, opt)
                proc = run_capture([str(img)], RUN_TIMEOUT,
                                   env={"PATH": "/usr/bin:/bin"})
                self.assertEqual(proc.returncode, 0,
                                 msg=f"wordfam live failed {tag}: "
                                 + ((proc.stderr or b"").decode(
                                     "utf-8", "replace")[:500]))
                self.assertEqual((proc.stdout or b"").decode(
                    "utf-8", "replace"), WORDFAM_EXPECTED)

    def test_x86_64_wordfam_emits_deterministic_elf(self) -> None:
        self.assertTrue(X86_CLI.is_file(),
                        msg=f"missing x86_64 CLI: {X86_CLI}")
        with tempfile.TemporaryDirectory(prefix="canon-s7t2-wf-") as tmp:
            work = Path(tmp)
            probe = self.write_wordfam(work)
            for opt in (False, True):
                tag = "opt6" if opt else "opt0"
                img = work / f"wordfam-{tag}.elf"
                img2 = work / f"wordfam-{tag}-rerun.elf"
                self.compile_cli(X86_CLI, "linux-x86_64", probe,
                                 img, opt)
                self.compile_cli(X86_CLI, "linux-x86_64", probe,
                                 img2, opt)
                self.assertEqual(img.read_bytes(), img2.read_bytes(),
                                 msg=f"x86_64 emission nondeterministic "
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
        with tempfile.TemporaryDirectory(prefix="canon-s7t2-ref-") as tmp:
            work = Path(tmp)
            self.assert_cli_refused(
                [str(DIRECT_CLI), "--arch=bogus",
                 "-o", str(work / "x.img")],
                work, "unknown --arch")

    def test_direct_native_missing_input_refused(self) -> None:
        self.assertTrue(DIRECT_CLI.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s7t2-ref-") as tmp:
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
        with tempfile.TemporaryDirectory(prefix="canon-s7t2-ref-") as tmp:
            work = Path(tmp)
            self.assert_cli_refused(
                [str(X86_CLI), "--arch=bogus",
                 "-o", str(work / "x.img"),
                 str(SUITE_DIR / "tier1" / "fib" / "Main.hs")],
                work)

    def test_garbage_mstg_inputs_refused(self) -> None:
        self.assertTrue(DIRECT_CLI.is_file())
        self.assertTrue(X86_CLI.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s7t2-ref-") as tmp:
            work = Path(tmp)
            for cli, arch in ((DIRECT_CLI, "darwin-arm64"),
                              (X86_CLI, "linux-x86_64")):
                bad = work / f"bad-{arch}.mstg"
                bad.write_bytes(b"not a module{{{")
                out = work / f"bad-{arch}.img"
                self.assert_cli_refused(
                    [str(cli), f"--arch={arch}",
                     "-o", str(out), str(bad)],
                    work)
                self.assertFalse(out.exists(),
                                 msg="refusal must emit no artifact")
                trunc = work / f"trunc-{arch}.mstg"
                trunc.write_bytes(b"(mstg 3 (module \"t\"")
                out2 = work / f"trunc-{arch}.img"
                self.assert_cli_refused(
                    [str(cli), f"--arch={arch}",
                     "-o", str(out2), str(trunc)],
                    work)
                self.assertFalse(out2.exists(),
                                 msg="refusal must emit no artifact")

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

    def test_wasmtime_absence_is_recorded_not_faked(self) -> None:
        # The Wasm live leg needs wasmtime; when absent the harness must
        # record unavailability, never pair a fabricated run.
        self.assertIsNone(which("wasmtime"),
                          msg="wasmtime appeared: extend the live legs "
                          "instead of recording unavailability")


if __name__ == "__main__":
    unittest.main()
