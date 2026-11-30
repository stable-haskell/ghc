# SPDX-License-Identifier: Apache-2.0
"""LLVM Phase-B apply-trampoline tail-call triad.

Covers the ``emitApplyTramp`` packed-overflow shape in
``native-hs/llvm/MstgToLlvmBitcode.hs``: a generic-apply trampoline
whose callee spills registers into the packed ``%overflow`` struct must
not consume a native frame per dispatch. The stack-allocated overflow
struct plus a demoted plain call grows the native stack by one frame on
every dispatched iteration, so deep closure-dispatched loops overflow
it at canonical sizes (``bytearray-compare-copy`` segfaults at
256 KiB/round, ``rc=139``); the heap-allocated overflow struct plus the
preserved ``tail`` hint (cf. ``heapOverflowArgs`` and the spilling tail
shapes in ``lowerDirectTail``) runs every lap frameless.

INV-QUAL-007 triad: (+) probes pair byte-identical native/target
stdout on two canary seeds through the real pipeline (``opt
-passes=verify`` + ``clang`` link, zero Python at compile time);
(-) probes refuse or fail closed loudly and deterministically
(corrupt ``.bc`` never links, unknown C symbols fail the link naming
the symbol); the regression probe below failed before this slice as a
native-stack segfault (``rc=139``) at canonical size and pairs after
it. A second, blocking defect surfaced during verification on the
master base: the state-erased solo pair case bound word 2 instead of
the scrutinee (see Note [Erased State-Tuple Projection]), segfaulting
every Tier 1-3 cell at startup on all sizes, with and without the
trampoline slice; the same live legs cover it (they fail without the
projection fix and pair with it).

Kept files: ``native-hs/mstg/MstgOptGeneral.hs`` and the slot-6/slot-5
triad files are untouched by this slice.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import run_canonical_multibackend as cmb

LLVM_BACKEND = REPO / "native-hs" / "llvm" / "MstgToLlvmBitcode.hs"
RUNNER = REPO / "scripts" / "run_canonical_multibackend.py"
HARNESS_DIR = REPO / "benchmarks" / "harness"
SUITE_DIR = REPO / "benchmarks" / "suite"

COMPILE_TIMEOUT = 900
PROBE_TIMEOUT = 600
RUN_TIMEOUT = 300
LINK_TIMEOUT = 300

BC_MAGIC = b"BC\xc0\xde"

DEFAULT_LLVM_BIN = "/nix/store/mxzykyjd429llpnnvy1dvmvrv4sjb42f-llvm-21.1.8/bin"


def find_pinned_ghc() -> str:
    """The oracle must be the pinned GHC 9.14."""
    candidates = []
    env = os.environ.get("PINNED_GHC")
    if env:
        candidates.append(env)
    import glob as _glob
    candidates.extend(
        sorted(_glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")))
    which = shutil.which("ghc")
    if which:
        candidates.append(which)
    if not candidates:
        raise AssertionError("no GHC found for the oracle leg")
    return candidates[0]


def find_clang() -> str:
    clang = shutil.which("clang")
    if clang is None:
        raise AssertionError("clang not on PATH (target link leg)")
    return clang


def llvm_tool(name: str) -> str:
    """Absolute path of an LLVM tool via ``LLVM_BIN``, or PATH."""
    bindir = Path(os.environ.get("LLVM_BIN", DEFAULT_LLVM_BIN))
    cand = bindir / name
    if cand.is_file() and os.access(cand, os.X_OK):
        return str(cand)
    found = shutil.which(name)
    if found is not None:
        return found
    raise AssertionError(f"missing LLVM tool {name}")


def run_capture(argv: list[str], timeout: int) -> subprocess.CompletedProcess:
    try:
        return subprocess.run(argv, stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE, timeout=timeout)
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(
            f"command timed out after {timeout}s: {argv[0]}") from exc


def assert_pinned_ghc(test: unittest.TestCase, ghc: str) -> None:
    """The oracle must be the pinned GHC 9.14."""
    proc = run_capture([ghc, "--version"], 60)
    test.assertIn("9.14",
                  (proc.stdout or b"").decode("utf-8", "replace"),
                  msg="oracle is not the pinned GHC 9.14")


def build_native(ghc: str, source: Path, harness: Path, src_inc: Path,
                 work: Path, tag: str) -> tuple[Path, subprocess.CompletedProcess]:
    """Compile one probe natively."""
    work.mkdir(parents=True, exist_ok=True)
    exe = work / tag
    argv = ([ghc, "-O2", str(source)]
            + ["-i" + str(harness), "-i" + str(src_inc),
               "-I" + str(src_inc), "-o", str(exe)])
    return exe, run_capture(argv, COMPILE_TIMEOUT)


def compile_target(compiler: str, target: str, source: Path, work: Path,
                   tag: str) -> tuple[Path, subprocess.CompletedProcess]:
    work.mkdir(parents=True, exist_ok=True)
    artifact = work / tag
    argv = [compiler, "--target", target, "--source", str(source),
            "--harness-dir", str(HARNESS_DIR), "--out", str(artifact),
            "--workdir", str(work / (tag + ".work"))]
    return artifact, run_capture(argv, COMPILE_TIMEOUT)


def link_target(test: unittest.TestCase, clang: str, artifact: Path,
                work: Path, tag: str) -> Path:
    """Link one target ``.bc``."""
    exe = work / tag
    proc = run_capture([clang, str(artifact), "-o", str(exe)], LINK_TIMEOUT)
    test.assertEqual(proc.returncode, 0,
                     msg="clang link of target .bc failed: "
                     + (proc.stderr or b"").decode("utf-8",
                                                   "replace")[:2000])
    return exe


def run_suite_parity(test: unittest.TestCase, compiler: str, ghc: str,
                     clang: str, opt: str, bench: str, variant: str,
                     params: dict[str, int], work: Path) -> None:
    """Compile one canonical suite cell natively and to llvm-pb, verify
    the ``.bc``, link, and prove byte-identical stdout on both canary
    seeds (INV-TEST-004)."""
    cell_dir = SUITE_DIR / "tier2" / bench
    source = cell_dir / "Main.hs"
    src_hash = cmb.sha256_file(source)
    test.assertRegex(src_hash, r"\A[0-9a-f]{64}\Z")
    assert_pinned_ghc(test, ghc)
    run_dir = work / "run"
    run_dir.mkdir(parents=True, exist_ok=True)
    native_exe, proc = build_native(ghc, source, HARNESS_DIR, cell_dir,
                                    run_dir, f"native-{bench}-{variant}")
    test.assertEqual(proc.returncode, 0,
                     msg="pinned ghc -O2 failed: "
                     + (proc.stderr or b"").decode("utf-8",
                                                   "replace")[:2000])
    artifact, proc = compile_target(compiler, "llvm-pb", source, run_dir,
                                    f"{bench}-{variant}.bc")
    test.assertEqual(proc.returncode, 0,
                     msg="target compile failed: "
                     + (proc.stderr or b"").decode("utf-8",
                                                   "replace")[:2000])
    test.assertEqual(artifact.read_bytes()[:4], BC_MAGIC)
    proc = run_capture([opt, "-passes=verify", str(artifact),
                        "-o", str(run_dir / f"{bench}-{variant}.verified.bc")],
                       LINK_TIMEOUT)
    test.assertEqual(proc.returncode, 0,
                     msg="opt -passes=verify failed: "
                     + (proc.stderr or b"").decode("utf-8",
                                                   "replace")[:2000])
    target_exe = link_target(test, clang, artifact, run_dir,
                             f"target-{bench}-{variant}")
    seed2 = cmb.canary_seed(1)
    test.assertNotEqual(1, seed2)
    native_out: dict[int, bytes] = {}
    target_out: dict[int, bytes] = {}
    for seed in (1, seed2):
        argv = (cmb.build_argv(dict(params, variant=variant), 1, 0, seed)
                + [f"--metrics-out={run_dir / f'n-{bench}-{variant}-{seed}.txt'}"])
        got = run_capture([str(native_exe)] + argv, RUN_TIMEOUT)
        test.assertEqual(got.returncode, 0,
                         msg=f"native execution failed seed={seed}")
        native_out[seed] = got.stdout or b""
        argv = (cmb.build_argv(dict(params, variant=variant), 1, 0, seed)
                + [f"--metrics-out={run_dir / f't-{bench}-{variant}-{seed}.txt'}"])
        got = run_capture([str(target_exe)] + argv, RUN_TIMEOUT)
        test.assertEqual(got.returncode, 0,
                         msg="target execution failed "
                         f"seed={seed} (rc={got.returncode})")
        target_out[seed] = got.stdout or b""
        test.assertEqual(target_out[seed], native_out[seed],
                         msg=f"stdout differs seed={seed}: "
                         f"native {len(native_out[seed])}B vs "
                         f"target {len(target_out[seed])}B; "
                         "no ratio may be paired")
        test.assertNotEqual(target_out[seed], b"",
                            msg="empty target stdout")
        test.assertNotEqual(native_out[seed], b"",
                            msg="empty native stdout")
    test.assertNotEqual(native_out[1], native_out[seed2],
                        msg="oracle stdout constant across seeds: "
                        "seeded canary is required")


class PhaseBTrampolineContractTests(unittest.TestCase):
    """Source contract: the packed-overflow trampoline shape exists and
    stays general.

    Failing-first history: before this slice the packed apply
    trampoline stacked a caller-allocated overflow struct behind a
    demoted plain call, so every closure-dispatched iteration consumed
    one native frame and ``bytearray-compare-copy`` segfaulted
    (``rc=139``) at 256 KiB/round while smaller inputs paired.
    """

    @staticmethod
    def _read(path: Path) -> str:
        if not path.is_file():
            raise AssertionError(f"missing owned source: {path}")
        return path.read_text(encoding="utf-8")

    def test_trampoline_notes_and_symbols(self) -> None:
        src = self._read(LLVM_BACKEND)
        for note in ("Note [Apply Trampoline Tail Calls]",
                     "Note [Tail-Call Fastcc Continuation Jumps]",
                     "Note [First-Class Function Values]"):
            self.assertIn(note, src, msg=f"missing {note}")
        for stem in ("callWithHeap", "directCallKeep",
                     "prepareCallActuals", "heapOverflowArgs",
                     "emitApplyTramp"):
            self.assertRegex(src, rf"\b{re.escape(stem)}\b",
                             msg=f"missing trampoline stem: {stem}")

    def test_no_benchmark_name_special_casing(self) -> None:
        # Zero benchmark-name/symbol special-casing (INV-QUAL-006): no
        # benchmark id or bench-local C symbol may appear as a code
        # literal on the canonical path.
        quoted = re.compile(
            r"\"(?:mvar-pingpong|exception-catch-unwind|thread-ring|"
            r"ffi-downcall-upcall|stm-contended-bank|bernoulli|"
            r"bignum-arith-show|fib|tak|collatz|nqueens|wheel-sieve1|"
            r"integer-divmod|bytestring-builder-binary|"
            r"bytearray-compare-copy|"
            r"binary-protocol-codec|huffman-codec-roundtrip|"
            r"incremental-ast-transform|lsm-sorted-run-merge|"
            r"bench_transform|bench_call_cb|ffi_helper)\"")
        for path in (LLVM_BACKEND, RUNNER):
            src = self._read(path)
            hits = quoted.findall(src)
            self.assertEqual(hits, [],
                             msg=f"benchmark literal on canonical path "
                             f"in {path.name}: {hits[:5]}")

    def test_notes_cross_referenced(self) -> None:
        # Every new Note the contract names must have its ``See Note``
        # back-link (mechanical Note discipline, INV-QUAL-004).
        src = self._read(LLVM_BACKEND)
        self.assertIn("Note [Apply Trampoline Tail Calls]", src)
        self.assertIn("See Note [Apply Trampoline Tail Calls]", src,
                      msg="dangling Note [Apply Trampoline Tail Calls]")

    def test_same_layout_musttail_gated(self) -> None:
        # The same-overflow-layout tail path reuses the caller's
        # incoming slot but may only cross by ``musttail`` when the
        # parameter lists agree positionally (the verifier's
        # ``musttail`` prototype rule); otherwise it crosses by a
        # ``tail`` hint. Failing-first history: ``opt -passes=verify``
        # refused the bytearray loop (``cannot guarantee tail call due
        # to mismatched parameter types``) on cross-function spilling
        # tail calls.
        src = self._read(LLVM_BACKEND)
        self.assertIn("demands positional agreement with the caller's "
                      "parameters", src,
                      msg="same-layout tail path must document the "
                      "verifier prototype rule")
        self.assertIn("storeOverflowArgs calleeSig incoming ovfU", src,
                      msg="missing same-layout slot-reuse shape")
        tail_gate = src.split(
            "storeOverflowArgs calleeSig incoming ovfU")[1].split(
            "finishDirectTail tk calleeSig name")[0]
        self.assertIn("if sigParams calleeSig == sigParams sig", tail_gate,
                      msg="same-layout tail path must gate musttail on "
                      "parameter agreement")
        self.assertIn("then TailMustTail", tail_gate,
                      msg="agreement must keep the musttail guarantee")
        self.assertIn("else TailCall", tail_gate,
                      msg="disagreement must fall back to the tail hint")

    def test_erased_state_tuple_projection(self) -> None:
        # Regression guard for the Tier 1-3 startup segfault: the
        # state-erased solo pair case (``case y of (#,#) [x]`` with the
        # token dropped upstream, see Note [Unboxed Tuple Returns])
        # must bind the single binder to the forced scrutinee itself,
        # never to payload lane 0 (the token's null pointer lane).
        # Failing-first history: every canonical suite cell segfaulted
        # (rc=-11) in ``runBenchmark1`` entry forcing word 2 of the
        # bare ``Params`` record, on small inputs as well as canonical
        # sizes, with and without the trampoline slice.
        src = self._read(LLVM_BACKEND)
        self.assertIn("Note [Erased State-Tuple Projection]", src,
                      msg="missing Note [Erased State-Tuple Projection]")
        self.assertIn("See Note [Erased State-Tuple Projection]", src,
                      msg="dangling Note [Erased State-Tuple Projection]")
        self.assertIn("Note [Unboxed Tuple Returns]", src,
                      msg="missing referenced Note [Unboxed Tuple Returns]")
        self.assertIn("bindSoloPayload", src,
                      msg="missing solo-pair binder")
        self.assertIn("bindBinder b (obj, TyPtr)", src,
                      msg="solo-pair case must bind the scrutinee itself")

    def test_erased_mksolo_lifted_projection(self) -> None:
        # The optimizer spells a fully state-erased ``(# s, x #)`` as
        # the single-field ``MkSolo# [x]`` (``MUnboxedReturn``,
        # ``MMultiAlt 1``): a single lifted payload IS the value itself
        # (``lowerCon`` returns it directly and never heap-allocates
        # that shape), so the consumer must bind the scrutinee itself
        # rather than project lane 0. Failing-first history: the
        # lane-0 projection read the null pointer lane of the leading
        # unboxed field (word 2 of the bare ``Params`` record) and every
        # Tier 1-3 cell and probe segfaulted (rc=-11) in
        # ``runBenchmark1`` entry. Genuine ``MkSolo#`` heap objects
        # carry the unlifted ``i64`` state token and keep the lane-0
        # projection.
        src = self._read(LLVM_BACKEND)
        self.assertIn('identName ident == "MkSolo#"', src,
                      msg="missing MkSolo# spelling in solo-pair binder")
        self.assertIn('map repSpelling (binderReps b) == ["lifted"]', src,
                      msg="MkSolo# direct bind must key on a lifted binder")


class PhaseBTrampolineLiveParityTests(unittest.TestCase):
    """(+) live legs: the bytearray suite cells pair through the real
    pipeline (``opt -passes=verify`` + ``clang`` link) at canonical
    sizes, plus a small-size and a packed-path guard against
    regressions in the shared call helpers."""

    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="tramp-triad-"))
        self.compiler = str(REPO / ".build" / "native-cli" / "bin"
                            / "canonical-multibackend-compile")
        if not Path(self.compiler).is_file():
            self.skipTest("canonical-multibackend-compile not built")
        self.ghc = find_pinned_ghc()
        self.clang = find_clang()
        self.opt = llvm_tool("opt")

    def _parity(self, bench: str, variant: str,
                params: dict[str, int]) -> None:
        run_suite_parity(self, self.compiler, self.ghc, self.clang,
                         self.opt, bench, variant, params,
                         self.tmp / f"{bench}-{variant}")

    def test_live_bytearray_eq_canonical(self) -> None:
        # Regression: 256 KiB/round segfaulted (rc=139) before the
        # slice; pairs byte-identically after it.
        self._parity("bytearray-compare-copy", "eq",
                     {"bytes": 262144, "rounds": 1})

    def test_live_bytearray_copy_canonical(self) -> None:
        # Positive: the copy leg exercises the memmove bulk path
        # through the same dispatched workers.
        self._parity("bytearray-compare-copy", "copy",
                     {"bytes": 262144, "rounds": 1})

    def test_live_bytearray_eq_small(self) -> None:
        # Positive boundary: small inputs paired before and still pair.
        self._parity("bytearray-compare-copy", "eq",
                     {"bytes": 4096, "rounds": 1})

    def test_live_carry_overflow_guard(self) -> None:
        # Positive guard: a currently-paired Tier-2 cell exercising the
        # shared call helpers still pairs after the refactor.
        cell_dir = SUITE_DIR / "tier2" / "carry-overflow"
        source = cell_dir / "Main.hs"
        src_hash = cmb.sha256_file(source)
        self.assertRegex(src_hash, r"\A[0-9a-f]{64}\Z")
        assert_pinned_ghc(self, self.ghc)
        work = self.tmp / "carry-overflow" / "run"
        work.mkdir(parents=True, exist_ok=True)
        native_exe, proc = build_native(
            self.ghc, source, HARNESS_DIR, cell_dir, work, "native-co")
        self.assertEqual(proc.returncode, 0)
        artifact, proc = compile_target(
            self.compiler, "llvm-pb", source, work, "co.bc")
        self.assertEqual(proc.returncode, 0)
        self.assertEqual(artifact.read_bytes()[:4], BC_MAGIC)
        proc = run_capture([self.opt, "-passes=verify", str(artifact),
                            "-o", str(work / "co.verified.bc")],
                           LINK_TIMEOUT)
        self.assertEqual(proc.returncode, 0)
        target_exe = link_target(self, self.clang, artifact, work,
                                 "target-co")
        seed2 = cmb.canary_seed(1)
        for seed in (1, seed2):
            argv = (cmb.build_argv({"pairs": 1000}, 1, 0, seed)
                    + [f"--metrics-out={work / f'n-co-{seed}.txt'}"])
            native_got = run_capture([str(native_exe)] + argv, RUN_TIMEOUT)
            self.assertEqual(native_got.returncode, 0)
            argv = (cmb.build_argv({"pairs": 1000}, 1, 0, seed)
                    + [f"--metrics-out={work / f't-co-{seed}.txt'}"])
            target_got = run_capture([str(target_exe)] + argv, RUN_TIMEOUT)
            self.assertEqual(target_got.returncode, 0)
            self.assertEqual(target_got.stdout or b"",
                             native_got.stdout or b"")
        self.assertNotEqual(native_got.stdout, b"")


class PhaseBTrampolineNegativeTests(unittest.TestCase):
    """(-) closed-failure legs: gates stay fail-closed after the
    refactor."""

    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="tramp-neg-"))
        self.compiler = str(REPO / ".build" / "native-cli" / "bin"
                            / "canonical-multibackend-compile")
        if not Path(self.compiler).is_file():
            self.skipTest("canonical-multibackend-compile not built")
        self.ghc = find_pinned_ghc()
        self.clang = find_clang()
        self.opt = llvm_tool("opt")

    def test_negative_corrupt_bc_never_links(self) -> None:
        cell_dir = SUITE_DIR / "tier1" / "fib"
        source = cell_dir / "Main.hs"
        work = self.tmp / "corrupt"
        _, proc = compile_target(self.compiler, "llvm-pb", source,
                                 work / "run", "corrupt.bc")
        self.assertEqual(proc.returncode, 0)
        artifact = work / "run" / "corrupt.bc"
        raw = bytearray(artifact.read_bytes())
        self.assertGreater(len(raw), 64)
        raw[32] ^= 0xFF
        bad = work / "corrupt-flipped.bc"
        bad.write_bytes(bytes(raw))
        proc = run_capture([self.opt, "-passes=verify", str(bad),
                            "-o", str(work / "corrupt.verified.bc")],
                           LINK_TIMEOUT)
        if proc.returncode == 0:
            proc = run_capture([self.clang, str(bad), "-o",
                                str(work / "target-corrupt")],
                               LINK_TIMEOUT)
            self.assertNotEqual(proc.returncode, 0,
                                msg="corrupt .bc linked: the gate "
                                "must fail closed")

    def test_negative_unknown_ffi_label_link_fails(self) -> None:
        # The link leg still fails closed naming the missing symbol
        # (the trampoline refactor must not weaken C-linkage errors).
        hs = r"""{-# LANGUAGE ForeignFunctionInterface #-}
-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import BenchmarkHarness (Params (..), parseParam, runBenchmark)
import Data.Word (Word32)
foreign import ccall unsafe "ext_symbol_that_does_not_exist_xyz" c_missing
  :: Word32 -> IO Word32
kernel :: Int -> Int -> IO Int
kernel n seed = do
  r <- c_missing (fromIntegral (seed + n))
  pure (fromIntegral r)
prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = parseParam params "n" 200
  pure $ \seed -> kernel n seed
main :: IO ()
main = runBenchmark "ext-missing" prepare
"""
        work = self.tmp / "missing"
        work.mkdir(parents=True, exist_ok=True)
        src = work / "missing.hs"
        src.write_text(hs, encoding="utf-8")
        artifact, proc = compile_target(self.compiler, "llvm-pb", src,
                                        work / "run", "missing.bc")
        self.assertEqual(proc.returncode, 0,
                         msg="unknown-label probe should compile: "
                         + (proc.stderr or b"").decode("utf-8",
                                                       "replace")[:1500])
        proc = run_capture([self.opt, "-passes=verify", str(artifact),
                            "-o", str(work / "missing.verified.bc")],
                           LINK_TIMEOUT)
        self.assertEqual(proc.returncode, 0,
                         msg="well-formed unknown-label .bc verifies")
        proc = run_capture([self.clang, str(artifact), "-o",
                            str(work / "target-missing")], LINK_TIMEOUT)
        self.assertNotEqual(proc.returncode, 0,
                            msg="link must fail on the undefined "
                            "C symbol")
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertIn("ext_symbol_that_does_not_exist_xyz", err,
                      msg="link failure must name the missing symbol")
