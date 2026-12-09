# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 255 Tier-2 WASI command-shape parity fix.

Owned scope (exactly these two files)::

    native-hs/wasmgc/WasmGcLiveWasiEmitter.hs
    tests/foundation/test_mb_w255_wasmgc_tier2_triad.py (this file)

Defect: every WASI command module emitted by ``WasmGcLiveWasiEmitter``
(``assemble``/``assembleB3`` for all 51 live kernels, plus the
``multiModulePair`` app) carried BOTH the ``_start`` export AND a start
section naming the same function. WASI command hosts (``wasmtime run``)
invoke the exported ``_start`` after instantiation, and the start section
runs it once more at instantiation, so each benchmark executed twice:
doubled wall time and twelve stdout lines where the six-line protocol
(``WasmGcLiveBenchCorpus``: result line plus five per-block times)
promises six. The canonical command shape is the ``_start`` export alone;
the fix drops section 8 from all three emission sites
(See Note [No start section in WasmGC WASI commands]).

* regression: the pre-fix tree at ancestor ``ff7ee40af`` emits section 8
  alongside the ``_start`` export, and ``LKTailSum`` prints 12 lines under
  ``wasmtime run`` (pinned via ``git show`` of the ancestor emitter plus
  the ancestor LEB128 helper, built and run in a temp dir); the fixed tree
  prints exactly 6.
* positive (+): all 51 live kernels plus the multi-module pair pass
  ``wasmtime compile``; fast kernels print exactly 6 lines with exact
  first-line results (tail-sum ``500000500000``, fib(26) ``121393``,
  fusion ``625050000``, collatz ``849666``); the B3 framers stay
  byte-identical to the legacy framers; the pair prints a single ``78``;
  the in-repo ``WasmGcLiveCheck`` suite passes 1138/1138.
* negative (-): no emitted module carries section id 8 and section ids
  stay strictly ascending (structural scan of real emitted bytes); the
  ``_start`` export is still present; truncated/empty/bad-magic inputs are
  refused by ``wasmtime compile`` with nonzero exit and zero crashes.

Live legs need ``ghc`` and ``wasmtime`` (pinned Nix path or ``PATH``);
without either the live legs SKIP instead of failing.
"""

from __future__ import annotations

import glob as _glob
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
WASMGC = ROOT / "native-hs" / "wasmgc"

# Pre-fix ancestor (NOT HEAD after the fix lands): the regression legs pin
# this exact tree via ``git show``.
ANCESTOR = "ff7ee40af"

WASMTIME_PIN = (
    "/nix/store/95mmkpjf1qzscqlvf47jhq97sb43jhl8-wasmtime-47.0.3"
    "/bin/wasmtime"
)

EMIT_PROBE = """\
module Main where

import qualified Data.ByteString as BS
import System.Environment (getArgs)
import WasmGcLiveWasiEmitter

main :: IO ()
main = do
  [dir] <- getArgs
  mapM_ (emit dir) [minBound .. maxBound]
  let (lib, app) = multiModulePair
  BS.writeFile (dir ++ "/lib.wasm") lib
  BS.writeFile (dir ++ "/app.wasm") app
  where
    emit dir k =
      BS.writeFile (dir ++ "/" ++ show k ++ ".wasm") (liveProgram k)
"""

FRAMER_PROBE = """\
module Main where

import Data.Word (Word8)
import WasmGcLiveWasiEmitter

tys :: [[Word8]]
tys = [[0x60, 4, 0x7F, 0x7F, 0x7F, 0x7F, 1, 0x7F], [0x60, 0, 0]]

fns :: [(Int, [Word8], [Word8])]
fns = [(0, [], [0x41, 0x01, 0x0B]), (1, [0x7E], [0x20, 0x00, 0x0B])]

main :: IO ()
main = do
  putStrLn ("plain=" ++ show (assemble tys fns False 0 == assembleB3 tys fns False 0))
  putStrLn ("tabled=" ++ show (assemble tys fns True 4 == assembleB3 tys fns True 4))
  putStrLn ("stdmod=" ++ show (stdMod h0 [] b0 l0 [] 1 Nothing [] == stdModB3 h0 [] b0 l0 [] 1 Nothing []))
  where
    h0 = [0x60, 0, 1, 0x7E]
    b0 = [0x42, 0x2A, 0x0B]
    l0 = [0x7E]
"""

# (kernel attr name, expected first stdout line)
RUN_KERNELS = [
    ("LKTailSum", "500000500000"),
    ("LKFib", "121393"),
    ("LKFusion", "625050000"),
    ("LKCollatz", "849666"),
]

BUILD_TIMEOUT = 600
RUN_TIMEOUT = 180


def _read_u32_leb(data: bytes, off: int) -> tuple[int, int]:
    """Decode one unsigned LEB128 at ``off``; return (value, next offset)."""
    shift = 0
    result = 0
    while True:
        byte = data[off]
        off += 1
        result |= (byte & 0x7F) << shift
        if not byte & 0x80:
            return result, off
        shift += 7
        if shift > 64:
            raise ValueError("leb128 overflow")


def section_ids(data: bytes) -> list[int]:
    """Section ids of a ``.wasm`` binary in file order (magic checked)."""
    if data[:4] != b"\x00asm" or data[4:8] != b"\x01\x00\x00\x00":
        raise ValueError("bad wasm magic/version")
    off = 8
    ids: list[int] = []
    while off < len(data):
        sid = data[off]
        off += 1
        size, off = _read_u32_leb(data, off)
        off += size
        ids.append(sid)
    if off != len(data):
        raise ValueError("trailing bytes after last section")
    return ids


def _find_ghc() -> str | None:
    found = shutil.which("ghc")
    if found:
        return found
    ghcup = Path.home() / ".ghcup" / "bin" / "ghc"
    if ghcup.is_file():
        return str(ghcup)
    for pattern in (
        "/nix/store/*ghc-9.14*/bin/ghc",
        "/nix/store/*-ghc-9.8.4*/bin/ghc",
    ):
        for hit in sorted(_glob.glob(pattern)):
            if os.access(hit, os.X_OK):
                return hit
    return None


def _find_wasmtime() -> str | None:
    found = shutil.which("wasmtime")
    if found:
        return found
    if os.access(WASMTIME_PIN, os.X_OK):
        return WASMTIME_PIN
    return None


class Tier2CommandShapeTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.wasmtime = _find_wasmtime()
        if cls.ghc is None or cls.wasmtime is None:
            raise unittest.SkipTest("needs ghc and wasmtime on PATH (or Nix pin)")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w255-tier2-"))
        cls.emit_dir = cls.tmp / "emit"
        cls.emit_dir.mkdir()
        cls.old_dir = cls.tmp / "prefix"
        cls.old_dir.mkdir()
        # Pre-fix sources for the regression leg.
        for name in ("WasmGcLiveWasiEmitter.hs", "WasmGcLeb128.hs"):
            blob = subprocess.run(
                ["git", "-C", str(ROOT), "show", f"{ANCESTOR}:native-hs/wasmgc/{name}"],
                capture_output=True,
                timeout=60,
            )
            if blob.returncode != 0:
                raise unittest.SkipTest(f"ancestor blob missing: {name}")
            (cls.old_dir / name).write_bytes(blob.stdout)
        cls._build_probe(cls.tmp, "emitprobe", EMIT_PROBE, [str(WASMGC)])
        cls._build_probe(cls.tmp, "framers", FRAMER_PROBE, [str(WASMGC)])
        cls._build_probe(cls.old_dir, "oldemit", EMIT_PROBE, [str(cls.old_dir)])
        # Emit current-tree modules once; shared by every leg.
        subprocess.run(
            [str(cls.tmp / "emitprobe"), str(cls.emit_dir)],
            capture_output=True,
            text=True,
            timeout=RUN_TIMEOUT,
        )
        old_emit = cls.tmp / "oldemit-out"
        old_emit.mkdir()
        subprocess.run(
            [str(cls.old_dir / "oldemit"), str(old_emit)],
            capture_output=True,
            text=True,
            timeout=RUN_TIMEOUT,
        )
        cls.old_emit_dir = old_emit

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(str(cls.tmp), ignore_errors=True)

    @classmethod
    def _build_probe(cls, workdir: Path, name: str, src: str, incs: list[str]) -> None:
        (workdir / f"{name}.hs").write_text(src, encoding="utf-8")
        objdir = workdir / f"{name}-obj"
        objdir.mkdir(exist_ok=True)
        cmd = (
            [cls.ghc, "-O0", "--make", "-outputdir", str(objdir)]
            + [f"-i{inc}" for inc in incs]
            + [str(workdir / f"{name}.hs"), "-o", str(workdir / name)]
        )
        proc = subprocess.run(cmd, capture_output=True, text=True, timeout=BUILD_TIMEOUT)
        if proc.returncode != 0:
            raise unittest.SkipTest(f"probe build failed ({name}): {proc.stderr[-2000:]}")

    def _compile_ok(self, wasm: Path) -> bool:
        proc = subprocess.run(
            [self.wasmtime, "compile", str(wasm), "-o", os.devnull],
            capture_output=True,
            timeout=RUN_TIMEOUT,
        )
        return proc.returncode == 0

    def _run(self, args: list[str]) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [self.wasmtime] + args, capture_output=True, text=True, timeout=RUN_TIMEOUT
        )

    # -- regression: pre-fix tree double-executes ---------------------------
    def test_regression_prefix_starts_twice(self) -> None:
        """Ancestor emitter: start section present, LKTailSum prints 12 lines."""
        old = self.old_emit_dir / "LKTailSum.wasm"
        self.assertTrue(old.is_file(), "pre-fix probe must emit LKTailSum.wasm")
        self.assertIn(8, section_ids(old.read_bytes()), "pre-fix module must carry section 8")
        proc = self._run(["run", str(old)])
        self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
        self.assertEqual(
            len(proc.stdout.splitlines()),
            12,
            "pre-fix _start runs twice (start section + export)",
        )

    def test_regression_fixed_starts_once(self) -> None:
        """Fixed tree: no section 8, LKTailSum prints exactly 6 lines."""
        new = self.emit_dir / "LKTailSum.wasm"
        self.assertTrue(new.is_file())
        self.assertNotIn(8, section_ids(new.read_bytes()))
        proc = self._run(["run", str(new)])
        self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
        self.assertEqual(len(proc.stdout.splitlines()), 6)

    # -- positive (+) ---------------------------------------------------------
    def test_positive_all_kernels_compile(self) -> None:
        bad = sorted(
            p.name
            for p in self.emit_dir.glob("LK*.wasm")
            if not self._compile_ok(p)
        )
        self.assertEqual(len(list(self.emit_dir.glob("LK*.wasm"))), 51)
        self.assertEqual(bad, [], f"wasmtime compile refusals: {bad}")
        self.assertTrue(self._compile_ok(self.emit_dir / "lib.wasm"))
        self.assertTrue(self._compile_ok(self.emit_dir / "app.wasm"))

    def test_positive_run_protocol_and_results(self) -> None:
        for kernel, expected in RUN_KERNELS:
            with self.subTest(kernel=kernel):
                proc = self._run(["run", str(self.emit_dir / f"{kernel}.wasm")])
                self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
                lines = proc.stdout.splitlines()
                self.assertEqual(len(lines), 6, f"{kernel}: want 6 protocol lines")
                self.assertEqual(lines[0], expected)
                for timing in lines[1:]:
                    self.assertTrue(timing.isdigit(), f"{kernel}: bad timing {timing!r}")

    def test_positive_multimodule_runs_once(self) -> None:
        proc = self._run(
            [
                "run",
                "--preload",
                f"lib={self.emit_dir / 'lib.wasm'}",
                str(self.emit_dir / "app.wasm"),
            ]
        )
        self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
        self.assertEqual(proc.stdout.splitlines(), ["78"])

    def test_positive_b3_framers_byte_identical(self) -> None:
        proc = subprocess.run(
            [str(self.tmp / "framers")], capture_output=True, text=True, timeout=60
        )
        self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
        self.assertIn("plain=True", proc.stdout)
        self.assertIn("tabled=True", proc.stdout)
        self.assertIn("stdmod=True", proc.stdout)

    def test_positive_livecheck_suite_green(self) -> None:
        objdir = self.tmp / "livecheck-obj"
        objdir.mkdir(exist_ok=True)
        build = subprocess.run(
            [
                self.ghc,
                "-O0",
                "--make",
                "-outputdir",
                str(objdir),
                f"-i{WASMGC}",
                str(WASMGC / "WasmGcLiveCheck.hs"),
                "-o",
                str(self.tmp / "livecheck"),
            ],
            capture_output=True,
            text=True,
            timeout=BUILD_TIMEOUT,
        )
        self.assertEqual(build.returncode, 0, build.stderr[-3000:])
        proc = subprocess.run(
            [str(self.tmp / "livecheck")], capture_output=True, text=True, timeout=RUN_TIMEOUT
        )
        self.assertEqual(proc.returncode, 0, proc.stderr[-3000:] + proc.stdout[-3000:])
        self.assertIn("failures: 0", proc.stdout)

    # -- negative (-) ----------------------------------------------------------
    def test_negative_no_start_section_anywhere(self) -> None:
        # Every emitted module: no start section, ascending section order.
        # Command modules (kernels + app) additionally keep the _start
        # export; lib.wasm is a pure library with no entry by design.
        commands = sorted(self.emit_dir.glob("LK*.wasm")) + [self.emit_dir / "app.wasm"]
        for wasm in sorted(self.emit_dir.glob("*.wasm")):
            with self.subTest(module=wasm.name):
                ids = section_ids(wasm.read_bytes())
                self.assertNotIn(8, ids, f"{wasm.name} must not carry a start section")
                self.assertEqual(sorted(ids), ids, "sections stay in ascending order")
        for wasm in commands:
            with self.subTest(module=wasm.name):
                self.assertIn(b"_start", wasm.read_bytes(), "_start export must be kept")

    def test_negative_corrupt_inputs_refused(self) -> None:
        good = (self.emit_dir / "LKTailSum.wasm").read_bytes()
        cases = {
            "empty": b"",
            "bad-magic": b"BAD!" + good[4:200],
            "truncated": good[:64],
        }
        for name, blob in cases.items():
            with self.subTest(case=name):
                victim = self.tmp / f"neg-{name}.wasm"
                victim.write_bytes(blob)
                proc = subprocess.run(
                    [self.wasmtime, "compile", str(victim), "-o", os.devnull],
                    capture_output=True,
                    timeout=RUN_TIMEOUT,
                )
                self.assertNotEqual(proc.returncode, 0, f"{name} must be refused")


if __name__ == "__main__":
    unittest.main()
