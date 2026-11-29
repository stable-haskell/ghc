# SPDX-License-Identifier: Apache-2.0
"""Batch 78 Slot 10: WasmGC lifted-representation push (P1 ``mb-wasm``).

``StgToMstg`` spells every boxed heap value ``"lifted"`` (and records
only *used* constructors on ``mstgDataCons`` while each ``MstgTyCon``
lists *every* constructor), so real canonical modules were refused by
``MstgToWasmGc`` with exactly two messages::

    refuse-wasmgc: unsupported representation spelling: lifted
    refuse-wasmgc: tycon names undeclared constructor: MstgIdent {...}

The repair (``native-hs/wasmgc/WasmGcRepNorm.hs`` +
``native-hs/wasmgc/MstgToWasmGc.hs``, see
Note [Lifted heap references in WasmGC] there) maps the producer's
boxed spellings to the generic ``(ref null $Closure)`` heap sort with
subtype-exact gates, and completes tycon-listed constructor
declarations before indexing. Zero benchmark-name special-casing
(INV-QUAL-006): the vocabulary is the producer's ``PrimRep``
rendering, never a program list.

Test triad (INV-QUAL-007) for the defect pair:

* Regression: the exact pre-fix refusals are unreachable for
  producer-shape modules (the ``WasmGcLiftedRepPushCheck`` fixture is
  byte-faithful ``StgToMstg`` output shape: ``lifted``-only heap
  spellings, omitted unused-constructor descriptors, empty-rep
  ``void`` formals); the refusal strings survive only as fail-closed
  guards for genuinely unknown spellings, wrong-tycon records,
  multi-lane binders and misplaced void.
* Positive (+): the Haskell check compiles + verifies its fixtures
  (29/29); the surviving real-corpus worker (``fib`` ``$wfib``)
  compiles under ``--target wasmgc`` to a ``.wasm`` image with the
  wasm magic (full ``@main`` IO entries stay an honest cross-backend
  gap on every target, as do the ``error`` external, the recursive
  heap-return inference placeholder and default-less optimizer
  evidence); the ``wasmtime compile`` leg validates with the external
  verifier when present (skipped, never faked, otherwise).
* Negative (-): unknown rep spellings, wrong-tycon records,
  externref-widening, the ``MPolyAlt`` empty-case marker, multi-lane
  binders, void primitive scrutinees, void binders over tycons and
  mis-aritied 64-bit primops still fail closed (Haskell check legs);
  the registry/flag audit stays green and the suite's protected files
  are never written.

Suite35 follow-up (same triad pattern for the WASI paired-CLI
driver, ``native-hs/wasmgc/WasmGcWasiDriver.hs``): post-``MstgOpt``
harness drivers reach analysis dissolved -- void-threading
wrappers, ``runMainIO1``, worker-specialized ``runBenchmark1``,
``$wparseParam`` over the ``Params`` record, ``maybe``-readback
over ``pExtra`` -- which the first-generation analysis refused.
The repair outlines the per-seed region to a fresh top-level
kernel (``wasiOutlinedKernel``) over unboxed integers instead of
requiring a surviving first-order worker.

* Regression: the dissolved-shape ``tier1/fib`` driver pairs live
  via ``--entry main`` (native ``ghc -O2`` vs ``wasmtime run``
  byte-identical stdout on two seeds, outputs seed-sensitive);
  before the repair this exact invocation refused and fell back
  to the worker-entry leg.
* Positive (+): the ``Int#`` bitwise spellings (``andI#``,
  ``orI#``, ``xorI#``, ``notI#``) lower through the ``Word#``
  lane; the outlined kernel rides along as a fresh top-level
  bind; zero benchmark-name special-casing in the driver.
* Negative (-): a non-driver ``main`` (no ``runBenchmark``
  application) refuses closed (exit 3,
  ``CANONICAL_COMPILE_UNSUPPORTED`` with the ``refuse-wasmgc:``
  prefix, no artifact, no pairing); the driver's fail-closed
  vocabulary survives for dynamic selectors, effectful setup
  and ``IO``-leaking regions.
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

LOWER_SRC = ROOT / "native-hs" / "wasmgc" / "MstgToWasmGc.hs"
NORM_SRC = ROOT / "native-hs" / "wasmgc" / "WasmGcRepNorm.hs"
CHECK_SRC = ROOT / "native-hs" / "wasmgc" / "WasmGcLiftedRepPushCheck.hs"
AST_SRC = ROOT / "native-hs" / "wasmgc" / "WasmGcAst.hs"
DRIVER_SRC = ROOT / "native-hs" / "wasmgc" / "WasmGcWasiDriver.hs"
PIPE_SRC = ROOT / "native-hs" / "mstg" / "InTreeMstgPipeline.hs"
BUILD_BIN = ROOT / ".build" / "native-cli" / "bin"
COMPILE_BIN = BUILD_BIN / "canonical-multibackend-compile"
CHECK_BIN = BUILD_BIN / "wasmgc-lifted-rep-push-check"
HARNESS_DIR = ROOT / "benchmarks" / "harness"
SUITE_DIR = ROOT / "benchmarks" / "suite"

# Focused canonical cell: the one real-corpus unit that compiles
# through the real ``GHC -> StgToMstg -> MstgOpt -> wasmgc`` pipeline
# today — the higher-order ``fib`` worker entry. The dissolved-shape
# ``fib`` harness driver itself pairs via the WASI paired-CLI path
# (``--entry main``, covered by ``WasiDriverTriadTests``); other
# tier-1 ``@main`` entries currently reach an honest, documented,
# out-of-scope gap before or after this slice's repairs
# (``collatz`` kernels reach the ``error`` external; surviving loop
# workers hit the recursive heap-return inference placeholder and
# optimizer-evidence cases without a trailing default). The lifted,
# void and 64-bit repairs themselves are proven on byte-faithful
# producer-shape fixtures in the Haskell check (29/29), which is
# also where the exact pre-fix refusals are pinned.
CANONICAL_CASES: tuple[tuple[str, str, str], ...] = (
    ("tier1", "fib", "$wfib"),
)

# Benchmark/program names that must never appear in the lowering or
# normalization sources (INV-QUAL-006: zero benchmark-name
# special-casing).
FORBIDDEN_NAMES: tuple[str, ...] = (
    "collatz", "tail-sum", "primes", "rb-tree-map", "thunk-sieve",
    "carry-overflow", "fib", "tak", "Main.hs",
)

LIFTED_NOTE = "Lifted heap references in WasmGC"


def _run(cmd: list[str], timeout_s: int, cwd: Path | None = None) -> subprocess.CompletedProcess[bytes]:
    return subprocess.run(cmd, capture_output=True, timeout=timeout_s, cwd=cwd)


class LiftedRepContractTests(unittest.TestCase):
    def test_norm_module_declares_heap_vocabulary(self) -> None:
        src = NORM_SRC.read_text(encoding="utf-8")
        for spelling in ('"lifted"', '"boxed"', '"unboxed"'):
            self.assertIn(spelling, src, msg=f"missing heap spelling {spelling}")
        for name in ("heapRepSpellings", "isHeapRep",
                     "declareMissingConstructors", "normalizeModuleForWasmGc"):
            self.assertIn(name, src, msg=f"missing export {name}")

    def test_lowering_maps_heap_reps_to_closure_sort(self) -> None:
        src = LOWER_SRC.read_text(encoding="utf-8")
        self.assertIn("isHeapRep rep = Right RLifted", src)
        self.assertIn("RLifted -> Right (closureSort te)", src)
        # The refusal arm survives for genuinely unknown spellings.
        self.assertIn('refuse ("unsupported representation spelling: " ++ spelling)', src)

    def test_normalization_wired_into_compile_entry(self) -> None:
        src = LOWER_SRC.read_text(encoding="utf-8")
        self.assertIn("normalizeModuleForWasmGc", src)
        self.assertIn("let modN = normalizeModuleForWasmGc mod_", src)
        self.assertIn("te <- buildTypeEnv modN", src)

    def test_no_benchmark_name_special_casing(self) -> None:
        for path in (LOWER_SRC, NORM_SRC, CHECK_SRC):
            src = path.read_text(encoding="utf-8")
            for name in FORBIDDEN_NAMES:
                # Word-boundary match: short ids (``tak``, ``fib``) are
                # substrings of ordinary vocabulary (``saturated``).
                self.assertIsNone(
                    re.search(r"(?<![\w$-])" + re.escape(name) + r"(?![\w$-])", src),
                    msg=f"{path.name} mentions benchmark {name!r}")

    def test_lifted_note_cross_reference_intact(self) -> None:
        sources = {p: p.read_text(encoding="utf-8")
                   for p in (LOWER_SRC, NORM_SRC, CHECK_SRC, AST_SRC)}
        defined = set()
        for src in sources.values():
            defined.update(re.findall(r"-- Note \[([^\]\n]+)\]", src))
        self.assertIn(LIFTED_NOTE, defined,
                      msg="missing Note definition for the lifted heap sort")
        for path, src in sources.items():
            for title in re.findall(r"See Note \[([^\]\n]+)\]", src):
                self.assertIn(title, defined,
                              msg=f"dangling See Note [{title}] in {path.name}")

    def test_fail_closed_vocabulary_intact(self) -> None:
        src = LOWER_SRC.read_text(encoding="utf-8")
        for needle in ("tycon names undeclared constructor",
                       "constructor listed under wrong tycon",
                       "MPolyAlt is unsupported",
                       "argument sort disagrees",
                       "binder must carry exactly one rep lane",
                       "binder rep disagrees with expected sort",
                       "primitive case scrutinee must produce one int or double",
                       "void fields unsupported in layouts",
                       "primop arity disagrees with operand count"):
            self.assertIn(needle, src, msg=f"missing fail-closed guard {needle!r}")

    def test_primop_table_covers_64bit_bitwise(self) -> None:
        src = LOWER_SRC.read_text(encoding="utf-8")
        for name in ("and64#", "or64#", "xor64#", "not64#"):
            self.assertIn(f'("{name}"', src,
                          msg=f"missing Tier-3 row for {name}")


class LiftedRepHaskellCheckTests(unittest.TestCase):
    def test_check_binary_exists(self) -> None:
        self.assertTrue(CHECK_BIN.is_file(),
                        msg=f"missing {CHECK_BIN} (run make check-wasmgc-lifted-rep-push)")

    def test_check_suite_green(self) -> None:
        proc = _run([str(CHECK_BIN)], 300)
        self.assertEqual(proc.returncode, 0,
                         msg=proc.stdout.decode("utf-8", "replace")[-2000:]
                         + proc.stderr.decode("utf-8", "replace")[-2000:])
        self.assertIn(b"PASS", proc.stdout)
        self.assertNotIn(b"FAIL", proc.stdout)


class LiftedRepCanonicalCompileTests(unittest.TestCase):
    def test_compiler_binary_exists(self) -> None:
        self.assertTrue(COMPILE_BIN.is_file(), msg=f"missing {COMPILE_BIN}")

    def test_canonical_programs_compile_wasmgc(self) -> None:
        for tier, bench, entry in CANONICAL_CASES:
            with self.subTest(bench=bench):
                self._compile_cell(tier, bench, entry)

    def _compile_cell(self, tier: str, bench: str, entry: str) -> None:
        src = SUITE_DIR / tier / bench / "Main.hs"
        self.assertTrue(src.is_file(), msg=f"missing source {src}")
        with tempfile.TemporaryDirectory(prefix=f"wt10-{bench}-") as tmp:
            work = Path(tmp) / "work"
            work.mkdir()
            out = Path(tmp) / "target.wasm"
            cmd = [str(COMPILE_BIN), "--target", "wasmgc",
                   "--source", "Main.hs",
                   "--harness-dir", str(HARNESS_DIR),
                   "--out", str(out),
                   "--workdir", str(work),
                   "--entry", entry]
            proc = _run(cmd, 600, cwd=src.parent)
            text = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertNotIn("unsupported representation spelling: lifted", text)
            self.assertNotIn("tycon names undeclared constructor", text)
            self.assertNotIn("CANONICAL_COMPILE_UNSUPPORTED", text,
                             msg=text[-2000:])
            self.assertEqual(proc.returncode, 0, msg=text[-2000:])
            self.assertTrue(out.is_file(), msg=f"missing artifact for {bench}")
            magic = out.read_bytes()[:4]
            self.assertEqual(magic, b"\x00asm", msg=f"bad magic for {bench}")

    @unittest.skipUnless(shutil.which("wasmtime"), "wasmtime absent: validation skipped, never faked")
    def test_wasmtime_compile_validates_images(self) -> None:
        for tier, bench, entry in CANONICAL_CASES:
            with self.subTest(bench=bench):
                src = SUITE_DIR / tier / bench / "Main.hs"
                with tempfile.TemporaryDirectory(prefix=f"wt10-verify-{bench}-") as tmp:
                    work = Path(tmp) / "work"
                    work.mkdir()
                    out = Path(tmp) / "target.wasm"
                    cmd = [str(COMPILE_BIN), "--target", "wasmgc",
                           "--source", "Main.hs",
                           "--harness-dir", str(HARNESS_DIR),
                           "--out", str(out),
                           "--workdir", str(work),
                           "--entry", entry]
                    proc = _run(cmd, 600, cwd=src.parent)
                    self.assertEqual(proc.returncode, 0,
                                     msg=(proc.stdout or b"").decode("utf-8", "replace")[-2000:])
                    cwasm = Path(tmp) / "target.cwasm"
                    vproc = _run(["wasmtime", "compile", str(out), "-o", str(cwasm)], 300)
                    self.assertEqual(vproc.returncode, 0,
                                     msg=(vproc.stderr or b"").decode("utf-8", "replace")[-2000:])
                    self.assertTrue(cwasm.is_file())


class WasiDriverTriadTests(unittest.TestCase):
    """INV-QUAL-007 triad for the suite35 WASI paired-CLI driver rework.

    Regression: the dissolved-shape ``tier1/fib`` harness driver
    (void-threading wrappers, ``runMainIO1``, worker-specialized
    ``runBenchmark1``) pairs live via ``--entry main`` with
    byte-identical seeded stdout. Positive: ``Int#`` bitwise
    spellings lower, the outlined kernel rides along, and the driver
    names no benchmark. Negative: a non-driver ``main`` refuses
    closed and the driver's fail-closed vocabulary is intact.
    """

    def test_driver_has_no_benchmark_name_special_casing(self) -> None:
        src = DRIVER_SRC.read_text(encoding="utf-8")
        for name in FORBIDDEN_NAMES:
            self.assertIsNone(
                re.search(r"(?<![\w$-])" + re.escape(name) + r"(?![\w$-])", src),
                msg=f"driver mentions benchmark {name!r}")

    def test_driver_note_cross_reference_intact(self) -> None:
        src = DRIVER_SRC.read_text(encoding="utf-8")
        defined = set(re.findall(r"-- Note \[([^\]\n]+)\]", src))
        for title in ("WASI paired-CLI driver",
                      "WASI paired-CLI entry shapes",
                      "WASI paired-CLI memory map"):
            self.assertIn(title, defined,
                          msg=f"missing Note definition for {title}")
        for title in re.findall(r"See Note \[([^\]\n]+)\]", src):
            self.assertIn(title, defined,
                          msg=f"dangling See Note [{title}] in driver")

    def test_driver_refusal_vocabulary_intact(self) -> None:
        src = DRIVER_SRC.read_text(encoding="utf-8")
        for needle in ("refuse-wasmgc: wasi-driver: ",
                       "entry is not a runBenchmark application",
                       "prepare is not a closure",
                       "seed lambda is not a single-live-argument closure",
                       "seed lambda is not a bound single-argument closure",
                       "unsupported driver expression",
                       "non-integer kernel argument",
                       "void value leaks into outlined kernel",
                       "kernel module has no single main export"):
            self.assertIn(needle, src,
                          msg=f"missing fail-closed guard {needle!r}")

    def test_outlined_kernel_plumbing_intact(self) -> None:
        driver = DRIVER_SRC.read_text(encoding="utf-8")
        self.assertIn("wasiOutlinedKernel", driver)
        self.assertIn("psKernelBind", driver)
        pipe = PIPE_SRC.read_text(encoding="utf-8")
        self.assertIn("psKernelBind", pipe)
        self.assertIn("mstgItems linked ++ [MBindGroup False [psKernelBind spec]]",
                      pipe)

    def test_primop_table_covers_int_bitwise(self) -> None:
        src = LOWER_SRC.read_text(encoding="utf-8")
        for name in ("andI#", "orI#", "xorI#", "notI#"):
            self.assertIn(f'("{name}"', src,
                          msg=f"missing Int# row for {name}")

    def _compile_cli(self, work: Path, out: Path, cwd: Path,
                     entry: str = "main") -> subprocess.CompletedProcess[bytes]:
        cmd = [str(COMPILE_BIN), "--target", "wasmgc",
               "--source", "Main.hs",
               "--harness-dir", str(HARNESS_DIR),
               "--out", str(out),
               "--workdir", str(work),
               "--entry", entry]
        return _run(cmd, 600, cwd=cwd)

    @unittest.skipUnless(shutil.which("wasmtime"), "wasmtime absent: live pairing skipped, never faked")
    @unittest.skipUnless(shutil.which("ghc"), "ghc absent: native leg skipped, never faked")
    def test_regression_dissolved_driver_pairs_live(self) -> None:
        src = SUITE_DIR / "tier1" / "fib" / "Main.hs"
        with tempfile.TemporaryDirectory(prefix="wt10-wasicli-") as tmp:
            work = Path(tmp) / "work"
            work.mkdir()
            out = Path(tmp) / "target-cli.wasm"
            proc = self._compile_cli(work, out, src.parent)
            text = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertNotIn("CANONICAL_COMPILE_UNSUPPORTED", text,
                             msg=text[-2000:])
            self.assertNotIn("refuse-wasmgc:", text,
                             msg=text[-2000:])
            self.assertEqual(proc.returncode, 0, msg=text[-2000:])
            self.assertEqual(out.read_bytes()[:4], b"\x00asm")
            # Native leg over the EXACT SAME source.
            objdir = Path(tmp) / "native-obj"
            objdir.mkdir()
            exe = Path(tmp) / "native-exe"
            nproc = _run([str(shutil.which("ghc")), "-O2", str(src),
                          "-i" + str(HARNESS_DIR),
                          "-i" + str(src.parent),
                          "-odir", str(objdir), "-hidir", str(objdir),
                          "-o", str(exe)], 600, cwd=src.parent)
            self.assertEqual(nproc.returncode, 0,
                             msg=(nproc.stderr or b"").decode("utf-8", "replace")[-2000:])
            # INV-TEST-004: same argv on both sides, two seeds,
            # byte-identical stdout per seed, seed-sensitive output.
            outputs: dict[int, tuple[bytes, bytes]] = {}
            for seed in (1, 2):
                argv = [f"--warmup=1", f"--iterations=2",
                        f"--seed={seed}", "--n=26"]
                native = _run([str(exe)] + argv
                              + [f"--metrics-out={tmp}/native-{seed}.txt"],
                              300)
                wproc = _run(["wasmtime", "run", str(out), "--"] + argv
                             + [f"--metrics-out={tmp}/target-{seed}.txt"],
                             300)
                self.assertEqual(native.returncode, 0)
                self.assertEqual(wproc.returncode, 0,
                                 msg=(wproc.stderr or b"").decode("utf-8", "replace")[-2000:])
                self.assertEqual(native.stdout, wproc.stdout,
                                 msg=f"stdout differs on seed {seed}")
                outputs[seed] = (native.stdout, wproc.stdout)
            self.assertNotEqual(outputs[1][0], outputs[2][0],
                                msg="seed-insensitive stdout: prebaked-output suspected")

    def test_negative_non_driver_main_refuses_closed(self) -> None:
        with tempfile.TemporaryDirectory(prefix="wt10-wasinon-") as tmp:
            srcdir = Path(tmp) / "prog"
            srcdir.mkdir()
            (srcdir / "Main.hs").write_text(
                "module Main (main) where\n\nmain :: IO ()\nmain = putStrLn \"hello\"\n",
                encoding="utf-8")
            work = Path(tmp) / "work"
            work.mkdir()
            out = Path(tmp) / "target.wasm"
            proc = self._compile_cli(work, out, srcdir)
            text = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertEqual(proc.returncode, 3, msg=text[-2000:])
            self.assertIn("CANONICAL_COMPILE_UNSUPPORTED", text)
            self.assertIn("refuse-wasmgc:", text)
            self.assertFalse(out.is_file(),
                             msg="refused cell must not emit an artifact")


if __name__ == "__main__":
    unittest.main()
