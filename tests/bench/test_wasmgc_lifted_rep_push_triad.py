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
BUILD_BIN = ROOT / ".build" / "native-cli" / "bin"
COMPILE_BIN = BUILD_BIN / "canonical-multibackend-compile"
CHECK_BIN = BUILD_BIN / "wasmgc-lifted-rep-push-check"
HARNESS_DIR = ROOT / "benchmarks" / "harness"
SUITE_DIR = ROOT / "benchmarks" / "suite"

# Focused canonical cell: the one real-corpus unit that compiles
# through the real ``GHC -> StgToMstg -> MstgOpt -> wasmgc`` pipeline
# today — the higher-order ``fib`` worker. Everything else in the
# tier-1 corpus currently reaches an honest, documented, out-of-scope
# gap before or after this slice's repairs (full ``@main`` IO entries
# call the ``runMainIO1`` top-handler external, which no backend
# links; ``collatz`` kernels additionally reach the ``error``
# external; surviving loop workers hit the recursive heap-return
# inference placeholder and optimizer-evidence cases without a
# trailing default). The lifted, void and 64-bit repairs themselves
# are proven on byte-faithful producer-shape fixtures in the Haskell
# check (29/29), which is also where the exact pre-fix refusals are
# pinned.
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
                   for p in (LOWER_SRC, NORM_SRC, CHECK_SRC)}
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


if __name__ == "__main__":
    unittest.main()
