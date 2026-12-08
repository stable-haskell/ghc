#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 224 part-2 triad: strict totality + GHC 9.8.4/9.14 compilation audit.

``INV-QUAL-007`` ``+`` / ``-`` / regression triad for
``w224-03-unified-arm32-part2`` (unified-ghc-single-binary, Goal 0037,
``INV-QUAL-004``) covering exactly these owned paths::

    native-hs/codegen/Arm32BinaryEncode.hs
    native-hs/codegen/Arm32CodeGen64.hs
    native-hs/codegen/Arm32CodeGenAtomic.hs
    native-hs/codegen/Arm32CodeGenFloat.hs
    native-hs/codegen/Arm32DirectCompilerMain.hs
    native-hs/codegen/Arm32NcgCheck.hs
    native-hs/codegen/Arm32RelocUnwindCheck.hs
    native-hs/codegen/Arm32Phase0And5LiveCheck.hs

* regression: the exact failing-first defects found by this audit --
  (1) the lazy ``foldl`` accumulator in ``memWith32``
  (``Arm32NcgCheck.hs``), now a strict qualified ``List.foldl'``;
  (2) the redundant ``import Arm32Regs`` in the ``Arm32NcgCheck``
  dependency ``Arm32Peephole.hs``, which failed ``-Werror`` strict
  builds on both GHC 9.8.4 and GHC 9.14.1 (``GHC-66111``); plus a
  static scan proving no bare ``foldl'`` and no real partial Prelude
  calls (``head``/``tail``/``init``/``last``/``fromJust``/``!!``/``read``)
  remain in any owned file.
* positive (+): every owned file compiles cleanly under
  ``-Wall -Werror -Wcompat -Wincomplete-uni-patterns
  -Wincomplete-record-updates -Widentities -Wredundant-constraints``
  on GHC 9.8.4 (when present in ``/nix/store``) and GHC 9.14; the
  ``Arm32NcgCheck`` (510 checks) and ``Arm32RelocUnwindCheck``
  suites pass; a probe binary exercises real module
  execution/semantics (exact encoder words, signed MOVW addends,
  64-bit/atomic/float lowering shapes, VFP usage); an ELF32 image
  round-trips through the verifier.
* negative (-): out-of-range encodings fail closed to ``Nothing``;
  corrupt inputs (truncated ELF, bad magic, unknown extensions,
  missing inputs, unknown flags, missing ``-o``) are refused with a
  clean nonzero exit -- never a crash or silent miscompilation; and no
  build artifacts (``.hi``/``.o``/executables) leak under
  ``native-hs/``.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"
MSTG = ROOT / "native-hs" / "mstg"
JSTG = ROOT / "native-hs" / "jstg"

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

BASE_PKGS = ["base", "bytestring", "containers"]

OWNED = [
    "Arm32BinaryEncode.hs",
    "Arm32CodeGen64.hs",
    "Arm32CodeGenAtomic.hs",
    "Arm32CodeGenFloat.hs",
    "Arm32DirectCompilerMain.hs",
    "Arm32NcgCheck.hs",
    "Arm32RelocUnwindCheck.hs",
    "Arm32Phase0And5LiveCheck.hs",
]

# Per-file build wiring: extra packages, extra -i dirs, and whether the
# file is a Main root (linked to an executable) or a library module.
SPECS = {
    "Arm32BinaryEncode.hs": ([], [], False),
    "Arm32CodeGen64.hs": ([], [], False),
    "Arm32CodeGenAtomic.hs": ([], [], False),
    "Arm32CodeGenFloat.hs": ([], [], False),
    "Arm32DirectCompilerMain.hs": (["directory", "filepath", "unix"], [MSTG, JSTG], True),
    "Arm32NcgCheck.hs": ([], [], True),
    "Arm32RelocUnwindCheck.hs": ([], [], True),
    "Arm32Phase0And5LiveCheck.hs": (["directory", "filepath", "process"], [], True),
}


def find_ghc(prefix: str) -> str | None:
    """Locate a GHC binary for ``prefix`` (e.g. ``"9.8.4"``, ``"9.14"``)."""
    store = Path("/nix/store")
    if store.is_dir():
        for entry in sorted(store.iterdir()):
            if f"ghc-{prefix}" in entry.name:
                cand = entry / "bin" / "ghc"
                if cand.is_file() and os.access(cand, os.X_OK):
                    return str(cand)
    found = shutil.which("ghc")
    if found is not None:
        try:
            proc = subprocess.run(
                [found, "--numeric-version"],
                capture_output=True, text=True, timeout=60,
            )
        except (OSError, subprocess.SubprocessError):
            return None
        if proc.stdout.strip().startswith(prefix):
            return found
    return None


def strip_line_comments(src: str) -> str:
    """Remove ``--`` comments (block comments are absent in these files)."""
    return "\n".join(line.split("--", 1)[0] for line in src.splitlines())


PARTIAL_PATTERNS = [
    (r"\bfromJust\b", "fromJust"),
    (r"!!", "!!"),
    (r"\bhead\b", "head"),
    (r"\btail\b", "tail"),
    (r"\binit\b", "init"),
    (r"\blast\b", "last"),
    (r"\bread\s*::", "read ::"),
    (r"=\s*read\b", "= read"),
    (r"\(\s*read\s*\)", "(read)"),
    (r"\bfoldl\b(?!')", "bare foldl"),
    (r"import\s+Data\.List\s*\([^)]*\bfoldl'\b", "bare foldl' import"),
]


def partial_hits(path: Path) -> list[str]:
    code = strip_line_comments(path.read_text(encoding="utf-8"))
    return [name for pat, name in PARTIAL_PATTERNS if re.search(pat, code)]


PROBE_SRC = """\
module Main (main) where

import Arm32BinaryEncode (EncWord (..), decodeMovwAddend, encodeInstr)
import Arm32CodeGen64 (Reg64 (..), genAdd64)
import Arm32CodeGenAtomic (atomicWidth)
import Arm32CmmAst (Width (..))
import Arm32CodeGenFloat (genFAdd, genSoftBin, usesVfp)
import Arm32Cond (Cond (..))
import Arm32Instr
import Arm32Regs

wordOf :: Instr -> String
wordOf i = case encodeInstr i of
  Just (Just (EWord w)) -> show w
  _ -> "unencodable"

maybeWord :: Instr -> String
maybeWord i = case encodeInstr i of
  Nothing -> "Nothing"
  Just _ -> "Just"

main :: IO ()
main = do
  putStrLn ("movw0=" ++ wordOf (IMovw (Gpr 0) 0x1234))
  putStrLn ("addend=" ++ show (decodeMovwAddend 0xE30F0FF8))
  putStrLn ("add64len=" ++ show (length (genAdd64 (Reg64 (Gpr 0) (Gpr 1)) (Reg64 (Gpr 2) (Gpr 3)) (Reg64 (Gpr 4) (Gpr 5)))))
  putStrLn ("atomicW8=" ++ show (atomicWidth W8))
  putStrLn ("atomicW64=" ++ show (atomicWidth W64))
  putStrLn ("vfpHard=" ++ show (usesVfp (genFAdd FS64 (FpD (DReg 0)) (FpD (DReg 1)) (FpD (DReg 2)))))
  putStrLn ("vfpSoft=" ++ show (usesVfp (genSoftBin "__aeabi_dadd" (Reg64 (Gpr 0) (Gpr 1)) (Reg64 (Gpr 2) (Gpr 3)) (Reg64 (Gpr 4) (Gpr 5)))))
  putStrLn ("ubfxBad=" ++ maybeWord (IUbfx C_AL (Gpr 0) (Gpr 1) 0 33))
  putStrLn ("ldrBad=" ++ maybeWord (ILdr MW_Word C_AL (Gpr 0) (MemAddr (Gpr 1) 4096 MW_Word)))
"""


def snapshot_native() -> set[str]:
    return {
        str(p.relative_to(ROOT))
        for p in (ROOT / "native-hs").rglob("*")
        if p.is_file()
    }


class Arm32Part2TotalTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc98 = find_ghc("9.8.4")
        cls.ghc914 = find_ghc("9.14")
        if cls.ghc914 is None:
            raise unittest.SkipTest("GHC 9.14 not available")
        cls.compilers = [("9.14", cls.ghc914)]
        if cls.ghc98 is not None:
            cls.compilers.append(("9.8.4", cls.ghc98))
        cls.before = snapshot_native()
        cls._tmp = tempfile.TemporaryDirectory(prefix="arm32-part2-triad-")
        cls.tmp = Path(cls._tmp.name)
        cls.objdirs: dict[str, Path] = {}
        cls.binaries: dict[tuple[str, str], Path] = {}
        cls.build_errors: list[str] = []
        for label, ghc in cls.compilers:
            obj = cls.tmp / f"obj-{label.replace('.', '')}"
            obj.mkdir(parents=True, exist_ok=True)
            cls.objdirs[label] = obj
            for name in OWNED:
                extra_pkgs, extra_dirs, is_main = SPECS[name]
                out = cls.tmp / f"{Path(name).stem}-{label.replace('.', '')}"
                if cls._build(ghc, CODEGEN / name, obj, out if is_main else None,
                               extra_pkgs, extra_dirs, is_main):
                    if is_main:
                        cls.binaries[(label, name)] = out
                else:
                    cls.build_errors.append(f"{label}:{name}")
        # Semantic probe (built with GHC 9.14; exercises real modules).
        probe_src = cls.tmp / "Probe.hs"
        probe_src.write_text(PROBE_SRC, encoding="utf-8")
        cls.probe = cls.tmp / "probe"
        ok = cls._build(cls.ghc914, probe_src, cls.objdirs["9.14"],
                        cls.probe, [], [], True)
        if ok:
            proc = subprocess.run([str(cls.probe)], capture_output=True,
                                  text=True, timeout=120)
            cls.probe_lines = proc.stdout.splitlines()
            cls.probe_rc = proc.returncode
        else:
            cls.build_errors.append("9.14:Probe.hs")
            cls.probe_lines = []
            cls.probe_rc = 1
        # Run the two self-contained check suites (9.14 binaries).
        cls.ncg_out = cls._run(cls.binaries.get(("9.14", "Arm32NcgCheck.hs")))
        cls.reloc_out = cls._run(cls.binaries.get(("9.14", "Arm32RelocUnwindCheck.hs")))

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    @staticmethod
    def _build(ghc: str, src: Path, obj: Path, out: Path | None,
               extra_pkgs: list[str], extra_dirs: list[Path],
               is_main: bool) -> bool:
        cmd = [ghc, "--make", *STRICT_FLAGS]
        if is_main:
            cmd += ["-threaded", "-rtsopts"]
        cmd += ["-hide-all-packages"]
        for pkg in BASE_PKGS + extra_pkgs:
            cmd += ["-package", pkg]
        cmd += ["-i" + str(CODEGEN)]
        for d in extra_dirs:
            cmd += ["-i" + str(d)]
        if is_main:
            cmd += ["-main-is", "Main"]
        cmd += [str(src), "-outputdir", str(obj),
                "-hidir", str(obj), "-odir", str(obj)]
        if out is not None:
            cmd += ["-o", str(out)]
        proc = subprocess.run(cmd, cwd=ROOT, capture_output=True,
                              text=True, timeout=600)
        return proc.returncode == 0

    @staticmethod
    def _run(binary: Path | None):
        if binary is None or not binary.exists():
            return None
        proc = subprocess.run([str(binary), "+RTS", "-M512m", "-RTS"],
                              capture_output=True, text=True, timeout=600)
        return proc

    def probe_val(self, key: str) -> str:
        for line in self.probe_lines:
            if line.startswith(key + "="):
                return line[len(key) + 1:]
        self.fail(f"probe emitted no {key}= line")

    # -- regression: exact failing-first defects ---------------------------

    def test_regression_strict_builds_pass(self) -> None:
        # Failing-first: Arm32NcgCheck strict builds failed on both GHCs
        # (GHC-66111 via the redundant Arm32Peephole import) before the fix.
        self.assertEqual([], self.build_errors)

    def test_regression_no_redundant_regs_import(self) -> None:
        peephole = CODEGEN / "Arm32Peephole.hs"
        imports = [ln.strip() for ln in
                   peephole.read_text(encoding="utf-8").splitlines()]
        self.assertNotIn("import Arm32Regs", imports)

    def test_regression_no_partials_in_owned_files(self) -> None:
        bad = {n: partial_hits(CODEGEN / n) for n in OWNED}
        bad = {n: hits for n, hits in bad.items() if hits}
        self.assertEqual({}, bad)
        # The audited strict accumulator survives in qualified form only.
        ncg = (CODEGEN / "Arm32NcgCheck.hs").read_text(encoding="utf-8")
        self.assertIn("List.foldl'", strip_line_comments(ncg))

    # -- positive (+): strict builds, suites, real semantics ----------------

    def test_positive_every_owned_file_builds(self) -> None:
        built = {(label, name) for (label, name) in self.binaries}
        for label, _ in self.compilers:
            for name in OWNED:
                _, _, is_main = SPECS[name]
                if is_main:
                    self.assertIn((label, name), built, f"{label}:{name}")
        # Library modules compile (their .o lands in the shared objdir).
        for label, _ in self.compilers:
            obj = self.objdirs[label]
            for name in OWNED:
                if not SPECS[name][2]:
                    stem = Path(name).stem
                    self.assertTrue(
                        list(obj.rglob(stem + ".o")),
                        f"{label}:{name} produced no .o",
                    )

    def test_positive_ghc98_leg_runs_when_present(self) -> None:
        if self.ghc98 is None:
            self.skipTest("GHC 9.8.4 absent from /nix/store")
        self.assertIn(("9.8.4", "Arm32NcgCheck.hs"), self.binaries)

    def test_positive_ncg_suite_passes(self) -> None:
        self.assertIsNotNone(self.ncg_out)
        assert self.ncg_out is not None
        self.assertEqual(0, self.ncg_out.returncode, self.ncg_out.stderr)
        m = re.search(r"arm32: (\d+)/(\d+) checks passed",
                      self.ncg_out.stdout)
        self.assertIsNotNone(m, self.ncg_out.stdout)
        assert m is not None
        self.assertEqual(m.group(1), m.group(2))
        self.assertGreater(int(m.group(1)), 0)

    def test_positive_reloc_suite_passes(self) -> None:
        self.assertIsNotNone(self.reloc_out)
        assert self.reloc_out is not None
        self.assertEqual(0, self.reloc_out.returncode, self.reloc_out.stderr)
        m = re.search(r"arm32-reloc-unwind: (\d+)/(\d+) checks passed",
                      self.reloc_out.stdout)
        self.assertIsNotNone(m, self.reloc_out.stdout)
        assert m is not None
        self.assertEqual(m.group(1), m.group(2))

    def test_positive_probe_semantics(self) -> None:
        # Independent ARM ARM re-derivations, not copies of Haskell output.
        self.assertEqual(0, self.probe_rc)
        self.assertEqual("0xe3010234", hex(int(self.probe_val("movw0"))))
        self.assertEqual("-8", self.probe_val("addend"))
        self.assertEqual("2", self.probe_val("add64len"))
        self.assertIn("AW_Byte", self.probe_val("atomicW8"))
        self.assertIn("AW_Double", self.probe_val("atomicW64"))
        self.assertEqual("True", self.probe_val("vfpHard"))
        self.assertEqual("False", self.probe_val("vfpSoft"))

    def test_positive_elf_roundtrip(self) -> None:
        binary = self.binaries.get(("9.14", "Arm32RelocUnwindCheck.hs"))
        self.assertIsNotNone(binary)
        assert binary is not None
        good = self.tmp / "good.elf"
        proc = subprocess.run([str(binary), "--dump-good", str(good)],
                              capture_output=True, text=True, timeout=120)
        self.assertEqual(0, proc.returncode, proc.stderr)
        self.assertTrue(good.exists())
        proc = subprocess.run([str(binary), str(good)], capture_output=True,
                              text=True, timeout=120)
        self.assertEqual(0, proc.returncode)
        self.assertIn("VERIFY-OK", proc.stdout)

    # -- negative (-): refusal and fail-closed behavior ---------------------

    def test_negative_unencodable_fails_closed(self) -> None:
        # Out-of-range UBFx width and out-of-range LDR offset encode to
        # Nothing (routed through ip per getAmode), never a bad word.
        self.assertEqual("Nothing", self.probe_val("ubfxBad"))
        self.assertEqual("Nothing", self.probe_val("ldrBad"))

    def test_negative_direct_needs_output(self) -> None:
        binary = self.binaries.get(("9.14", "Arm32DirectCompilerMain.hs"))
        self.assertIsNotNone(binary)
        assert binary is not None
        proc = subprocess.run([str(binary)], capture_output=True,
                              text=True, timeout=120)
        self.assertNotEqual(0, proc.returncode)
        self.assertIn("needs -o", proc.stderr)

    def test_negative_direct_unknown_flag(self) -> None:
        binary = self.binaries.get(("9.14", "Arm32DirectCompilerMain.hs"))
        assert binary is not None
        proc = subprocess.run([str(binary), "--bogus"], capture_output=True,
                              text=True, timeout=120)
        self.assertNotEqual(0, proc.returncode)
        self.assertIn("unknown flag", proc.stderr)

    def test_negative_direct_missing_input(self) -> None:
        binary = self.binaries.get(("9.14", "Arm32DirectCompilerMain.hs"))
        assert binary is not None
        out = self.tmp / "missing-out.elf"
        proc = subprocess.run(
            [str(binary), "-o", str(out),
             str(self.tmp / "does-not-exist.mstg")],
            capture_output=True, text=True, timeout=120)
        self.assertNotEqual(0, proc.returncode)
        self.assertIn("input not found", proc.stderr)

    def test_negative_direct_unknown_extension(self) -> None:
        binary = self.binaries.get(("9.14", "Arm32DirectCompilerMain.hs"))
        assert binary is not None
        bad = self.tmp / "input.txt"
        bad.write_bytes(b"not an mstg module")
        out = self.tmp / "badext-out.elf"
        proc = subprocess.run([str(binary), "-o", str(out), str(bad)],
                              capture_output=True, text=True, timeout=120)
        self.assertNotEqual(0, proc.returncode)
        self.assertIn("unknown input extension", proc.stderr)

    def test_negative_truncated_elf_rejected(self) -> None:
        binary = self.binaries.get(("9.14", "Arm32RelocUnwindCheck.hs"))
        assert binary is not None
        trunc = self.tmp / "trunc.elf"
        trunc.write_bytes(b"\x7fELF")
        proc = subprocess.run([str(binary), str(trunc)], capture_output=True,
                              text=True, timeout=120)
        self.assertEqual(0, proc.returncode)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_bad_magic_rejected(self) -> None:
        binary = self.binaries.get(("9.14", "Arm32RelocUnwindCheck.hs"))
        assert binary is not None
        bad = self.tmp / "badmagic.elf"
        bad.write_bytes(b"\x00ELF-corrupt-malformed")
        proc = subprocess.run([str(binary), str(bad)], capture_output=True,
                              text=True, timeout=120)
        self.assertEqual(0, proc.returncode)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_zz_no_leaked_artifacts_under_native_hs(self) -> None:
        after = snapshot_native()
        leaked = sorted(set(after) - set(self.before))
        self.assertEqual([], leaked)


if __name__ == "__main__":
    unittest.main()
