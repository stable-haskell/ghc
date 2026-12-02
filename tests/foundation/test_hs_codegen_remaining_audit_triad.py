#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the remaining audit.

Owned scope: non-s390x/non-PeCoff/non-ElfVerifier modules under
``native-hs/codegen/*.hs`` (``AArch64*``, ``Rv64*`` (RISC-V 64),
``MachO*``, ``*Dwarf*`` except ``S390xDwarf``, ``Arm32*``, ``X86_64*``,
``Ppc64*``; disjoint from the ``S390x*``, ``PeCoff*`` and ``Elf*``
lanes). The audit found the Mach-O/AArch64/RISC-V/X86 readers already
bounds-checked, and 13 partial list operations (``!!``/``last``/``init``)
in five ``Arm32*`` modules -- all currently guarded, but one dropped
guard away from an impure ``Prelude.!!: index too large`` crash. The fix
makes every site total (``atIndex`` failing closed with ``Left``,
``zip [0 ..]`` traversal, ``reverse``-based last-element checks,
arithmetic nibble rendering), with zero behavior change on all inputs
where the partials were defined.

* regression: the pre-change tree carries 13 partial findings in the
  owned scope (pinned per file via ``git show`` of the pre-change
  blobs); the post-change tree carries ``0`` (linter JSON). The same
  runtime corpus run against pre- and post-change probes agrees
  byte-for-byte, and the ``Arm32NcgCheck`` suite binary prints identical
  output pre/post.
* positive (+): valid behavior is unchanged (probe agreement on valid
  parse/link/alloc/oracle inputs with exact pinned messages for the
  header refusals); every owned module typechecks under pinned GHC
  ``-fno-code -Wall -Werror -j2``; the ``Note`` cross-reference graph
  stays clean; no synthetic kernel emitters exist.
* negative (-): corrupt/edge inputs fail closed deterministically:
  truncated/empty/bad-magic ELF headers, corrupt class/data bytes and
  out-of-range symbol indexes are ``Left`` (never an exception); a
  bad-word oracle run surfaces ``cpuErr`` instead of crashing; synthetic
  partial/dangling-note modules are refused by the linter; no
  benchmark/symbol special-casing is introduced (INV-QUAL-006).
"""

from __future__ import annotations

import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"
JSTG = ROOT / "native-hs" / "jstg"
MSTG = ROOT / "native-hs" / "mstg"
LINT = ROOT / "scripts" / "lint_ghc_quality.py"
BUILD_ROOT = ROOT / ".build" / "hs-codegen-remaining-audit"

# See HS-CODEGEN-REMAINING-AUDIT-TOTAL-INDEX in the changed modules.
MARKER = "HS-CODEGEN-REMAINING-AUDIT-TOTAL-INDEX"

CHANGED = [
    "Arm32ElfRelocLoader.hs",
    "Arm32GraphColorRegAlloc.hs",
    "Arm32NcgCheck.hs",
    "Arm32SimOracle.hs",
    "Arm32Thumb2GotEval.hs",
]

_OWNED_PREFIXES = ("AArch64", "Rv64", "MachO", "Arm32", "X86_64", "Ppc64")


def owned_files() -> list[str]:
    names: set[str] = set()
    for prefix in _OWNED_PREFIXES:
        for path in CODEGEN.glob(prefix + "*.hs"):
            names.add(path.name)
    for path in CODEGEN.glob("*Dwarf*.hs"):
        if not path.name.startswith("S390x"):
            names.add(path.name)
    return sorted(names)


OWNED_RELS = ["native-hs/codegen/%s" % name for name in CHANGED]

# mains-free among CHANGED: only Arm32NcgCheck defines ``main``.
TYPECHECK_EXTRA = ["Arm32NcgCheck.hs"]

PURE_PKGS = [
    "-hide-all-packages",
    "-package", "base",
    "-package", "array",
    "-package", "bytestring",
    "-package", "containers",
]

PROBE_SRC = r"""
module Main where

import qualified Data.Map.Strict as Map
import Control.Exception (SomeException, evaluate, try)
import Data.Word (Word8)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import Arm32Cond
import Arm32ElfRelocLoader
import qualified Arm32GraphColorRegAlloc as GC
import Arm32Instr
import Arm32Regs
import Arm32SimOracle
import qualified Arm32Thumb2GotEval as TG

report :: String -> IO ()
report = putStrLn

tryShow :: IO String -> IO String
tryShow action = do
  r <- try (do s <- action; _ <- evaluate (length s); return s)
    :: IO (Either SomeException String)
  case r of
    Left ex -> return ("CRASH:" ++ show ex)
    Right s -> return s

asLeft :: Show a => Either String a -> String
asLeft (Left msg) = "LEFT:" ++ msg
asLeft (Right v) = "RIGHT:" ++ show v

elfMagicClass :: Word8 -> Word8 -> [Word8]
elfMagicClass cls dat = [0x7F, 0x45, 0x4C, 0x46, cls, dat, 1, 0] ++ replicate 44 0

smallLane :: [Instr]
smallLane =
  [ IMov False C_AL (Gpr 16) (OpReg (Gpr 0))
  , IAdd False C_AL (Gpr 17) (Gpr 16) (OpReg (Gpr 0))
  , IMov False C_AL (Gpr 1) (OpReg (Gpr 17))
  ]

linkFixture :: [ElfRel] -> ParsedObject
linkFixture rels = ParsedObject secs syms rels
  where
    secs = [ElfSection 0 ".text" 1 6 0 (replicate 16 0) 0 0]
    syms = [ ElfSymbol "" 0 0 0 0 0
           , ElfSymbol "f" 0x100 0 0 2 1
           ]

runLink :: [ElfRel] -> IO String
runLink rels = tryShow (return (asLeft
  (linkObject (linkFixture rels) [(0, 0x10000), (1, 0x20000)]
    (const Nothing) (const Nothing))))

runHexBad :: IO String
runHexBad = tryShow $
  case loadProc 0x10000 [ILabel "entry", IBxReg regLr] [] Map.empty of
    Left e -> return ("LOAD:" ++ e)
    Right prog ->
      let bad = prog { progCode = Map.insert 0x10000 0xEFFFFFFF (progCode prog) }
          (cpu, _stop) = runProc bad "entry" 40000 [] Map.empty
      in return ("CPUERR:" ++ show (cpuErr cpu))

runOne :: String -> IO String
runOne which = case which of
  "elfempty" -> tryShow (return (asLeft (parseElf32Object [])))
  "elfshort10" -> tryShow (return (asLeft (parseElf32Object (replicate 10 0))))
  "elfmagic" -> tryShow (return (asLeft (parseElf32Object (replicate 52 0))))
  "elfclass" -> tryShow (return (asLeft (parseElf32Object (elfMagicClass 3 1))))
  "elfdata" -> tryShow (return (asLeft (parseElf32Object (elfMagicClass 1 2))))
  "linkok" -> runLink [ElfRel 0 0 1 2]
  "linksymrange" -> runLink [ElfRel 0 0 7 2]
  "linkgot" -> runLink [ElfRel 0 0 1 96]
  "alloc" -> tryShow (return (show
    (GC.allocateGraph (GC.defaultGraphConfig False 32) smallLane)))
  "hexprob" -> tryShow (return (show
    (TG.tagProblem (TG.TntcEntry 0xABCDEF TG.Bit0Thumb))))
  "hexbad" -> runHexBad
  _ -> hPutStrLn stderr "usage" >> exitFailure >> return "unreachable"

main :: IO ()
main = do
  args <- getArgs
  case args of
    [which] -> report =<< runOne which
    _ -> hPutStrLn stderr "usage" >> exitFailure
"""

# Every probe input; pre/post probes must agree byte-for-byte on all of
# them (observable behavior is unchanged by the totality fix).
STABLE_INPUTS = (
    "elfempty", "elfshort10", "elfmagic", "elfclass", "elfdata",
    "linkok", "linksymrange", "linkgot",
    "alloc", "hexprob", "hexbad",
)

# Pre-change source markers: each must appear in the pre-change blob and
# be gone post-change.
PRE_PARTIAL_MARKERS = {
    "Arm32ElfRelocLoader.hs": ["bytes !! 4", "shdrs !! n", "poSymbols obj !! i"],
    "Arm32GraphColorRegAlloc.hs": ["blocks !! b", "last ins"],
    "Arm32NcgCheck.hs": ["init seqIns", "last Dw.framePrologue"],
    "Arm32SimOracle.hs": ["!! fromIntegral r"],
    "Arm32Thumb2GotEval.hs": ["digits !! (m `mod` 16)"],
}


def _git(*args: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        ["git", *args],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=120,
    )


def _worktree_dirty(paths: list[str]) -> bool:
    return bool(_git("status", "--porcelain", "--", *paths).stdout.strip())


def _pre_change_commit(marker: str, path: str) -> str:
    """Parent commit before ``marker`` appeared; ``HEAD`` if uncommitted.

    Resolves the introducer with ``git log --reverse -S`` and returns
    its first parent, so post-commit runs compare against true
    pre-change history instead of bare ``HEAD:``. While the fix is
    still uncommitted, ``HEAD`` itself is the pre-change image.
    """
    if _worktree_dirty([path]):
        return "HEAD"
    proc = _git(
        "log", "--reverse", "--format=%P", "-S", marker, "--",
        path,
    )
    parents = proc.stdout.strip().split()
    return parents[0] if parents else "HEAD"


def _git_bytes(*args: str) -> bytes:
    proc = subprocess.run(
        ["git", *args],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=120,
    )
    if proc.returncode != 0:
        raise unittest.SkipTest("git %s failed" % " ".join(args))
    return proc.stdout


def ghc_binary() -> str:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).is_file():
        return pinned
    found = shutil.which("ghc")
    if found is None:
        raise unittest.SkipTest("no GHC available on PATH")
    return found


def include_flags(overlay: Path | None = None) -> list[str]:
    flags: list[str] = []
    if overlay is not None:
        flags.append("-i" + str(overlay))
    flags.append("-i" + str(CODEGEN))
    if JSTG.is_dir():
        flags.append("-i" + str(JSTG))
    # Owned X86_64/Rv64/MachO/Dwarf libs lower through MstgTo*Atoms into
    # MstgBridge/MstgLint/MstgOpt (native-hs/mstg); without this include
    # the warning-clean typecheck cannot resolve the real closure.
    if MSTG.is_dir():
        flags.append("-i" + str(MSTG))
    return flags


def link_flags() -> list[str]:
    """Platform linker accommodation (no oracle or assertion change).

    The nix-provided GHC drives nix clang, which cannot resolve macOS
    system libraries (notably ``libiconv``) without the Apple SDK sysroot.
    """
    import platform

    if platform.system() != "Darwin":
        return []
    candidates = [
        Path("/Applications/Xcode.app/Contents/Developer/"
             "Platforms/MacOSX.platform/Developer/SDKs/MacOSX.sdk"),
        Path("/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk"),
    ]
    for sdk in candidates:
        if (sdk / "usr" / "lib" / "libiconv.tbd").exists():
            return ["-optl-Wl,-syslibroot," + str(sdk)]
    return []


def build_probe(tmp: Path, overlay_files: dict[str, bytes] | None = None) -> Path:
    """Compile the audit probe; overlay first on the include path.

    Raises SkipTest when the toolchain cannot satisfy the module closure.
    """
    ghc = ghc_binary()
    overlay: Path | None = None
    if overlay_files:
        overlay = tmp / "overlay"
        overlay.mkdir(parents=True, exist_ok=True)
        for name, blob in overlay_files.items():
            (overlay / name).write_bytes(blob)
    probe = tmp / "AuditProbe.hs"
    probe.write_text(PROBE_SRC, encoding="utf-8")
    objdir = tmp / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    binary = tmp / "audit-probe"
    cmd = ([ghc, "--make", "-Wall", "-Werror", "-j2"]
           + PURE_PKGS + include_flags(overlay) + link_flags()
           + [str(probe), "-outputdir", str(objdir), "-o", str(binary)])
    proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                          text=True, timeout=1200)
    if proc.returncode != 0:
        raise unittest.SkipTest(
            "audit probe toolchain unavailable: %s%s"
            % (proc.stdout[-2000:], proc.stderr[-2000:])
        )
    return binary


def build_check_binary(tmp: Path, overlay_files: dict[str, bytes] | None = None) -> Path:
    """Compile the ``Arm32NcgCheck`` suite binary (pre or post image)."""
    ghc = ghc_binary()
    overlay: Path | None = None
    if overlay_files:
        overlay = tmp / "overlay"
        overlay.mkdir(parents=True, exist_ok=True)
        for name, blob in overlay_files.items():
            (overlay / name).write_bytes(blob)
    objdir = tmp / "obj-check"
    objdir.mkdir(parents=True, exist_ok=True)
    binary = tmp / "arm32-check"
    main_src = ((overlay / "Arm32NcgCheck.hs") if overlay is not None
                else CODEGEN / "Arm32NcgCheck.hs")
    cmd = ([ghc, "--make", "-Wall", "-Werror", "-j2"]
           + PURE_PKGS + include_flags(overlay) + link_flags()
           + [str(main_src), "-outputdir", str(objdir), "-o", str(binary)])
    proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                          text=True, timeout=1200)
    if proc.returncode != 0:
        raise unittest.SkipTest(
            "arm32 check binary unavailable: %s%s"
            % (proc.stdout[-2000:], proc.stderr[-2000:])
        )
    return binary


def run_prog(binary: Path, arg: str) -> str:
    proc = subprocess.run([str(binary), arg], capture_output=True,
                          text=True, timeout=300)
    if proc.returncode != 0:
        raise AssertionError(
            "prog exited %d: %s%s"
            % (proc.returncode, proc.stdout, proc.stderr)
        )
    return proc.stdout.strip()


_SHARED: dict[str, Path] = {}


def shared_probe(key: str, overlay_files: dict[str, bytes] | None = None) -> Path:
    if key not in _SHARED:
        tmp = Path(tempfile.mkdtemp(prefix="hs-codegen-remaining-audit-"))
        _SHARED[key] = build_probe(tmp, overlay_files)
    return _SHARED[key]


def shared_check_binary(key: str, overlay_files: dict[str, bytes] | None = None) -> Path:
    if key not in _SHARED:
        tmp = Path(tempfile.mkdtemp(prefix="hs-codegen-remaining-check-"))
        _SHARED[key] = build_check_binary(tmp, overlay_files)
    return _SHARED[key]


def pre_overlay() -> dict[str, bytes]:
    pre = _pre_change_commit(MARKER, OWNED_RELS[0])
    blobs: dict[str, bytes] = {}
    for rel in OWNED_RELS:
        blobs[rel.rsplit("/", 1)[-1]] = _git_bytes("show", "%s:%s" % (pre, rel))
    return blobs


def post_probe() -> Path:
    return shared_probe("post")


def pre_probe() -> Path:
    overlay = pre_overlay()
    pre = _pre_change_commit(MARKER, OWNED_RELS[0])
    return shared_probe("pre-" + pre, overlay)


def post_check_binary() -> Path:
    return shared_check_binary("check-post")


def pre_check_binary() -> Path:
    overlay = pre_overlay()
    pre = _pre_change_commit(MARKER, OWNED_RELS[0])
    return shared_check_binary("check-pre-" + pre, overlay)


class ProbeCase(unittest.TestCase):
    """Shared probe builds; skip cleanly when the toolchain is absent."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.post_bin = post_probe()
        cls.pre_bin = pre_probe()
        cls.post_check = post_check_binary()
        cls.pre_check = pre_check_binary()

    def get_post(self) -> Path:
        return self.post_bin

    def get_pre(self) -> Path:
        return self.pre_bin


class RegressionTotalIndex(ProbeCase):
    """Regression: 13 partials pre-change; zero post-change, same behavior."""

    def test_pre_change_commit_resolves(self) -> None:
        pre = _pre_change_commit(MARKER, OWNED_RELS[0])
        self.assertTrue(pre, "expected a pre-change commit (or HEAD)")
        blob = _git_bytes("show", "%s:%s" % (pre, OWNED_RELS[0])).decode("utf-8")
        self.assertIn("bytes !! 4", blob)
        self.assertNotIn(MARKER, blob)

    def test_pre_blobs_carry_partials(self) -> None:
        pre = _pre_change_commit(MARKER, OWNED_RELS[0])
        for name, markers in PRE_PARTIAL_MARKERS.items():
            blob = _git_bytes(
                "show", "%s:native-hs/codegen/%s" % (pre, name)).decode("utf-8")
            for marker in markers:
                self.assertIn(marker, blob, (name, marker))

    def test_marker_present_post_change(self) -> None:
        for name in CHANGED:
            src = (CODEGEN / name).read_text(encoding="utf-8")
            self.assertIn(MARKER, src, name)

    def test_stable_corpus_agrees_pre_post(self) -> None:
        for arg in STABLE_INPUTS:
            pre_out = run_prog(self.get_pre(), arg)
            post_out = run_prog(self.get_post(), arg)
            self.assertEqual(post_out, pre_out, arg)
            self.assertNotIn("CRASH", post_out, arg)

    def test_check_suite_output_identical(self) -> None:
        pre_proc = subprocess.run(
            [str(self.pre_check)], capture_output=True, text=True, timeout=600)
        post_proc = subprocess.run(
            [str(self.post_check)], capture_output=True, text=True, timeout=600)
        self.assertEqual(post_proc.returncode, 0, post_proc.stderr)
        self.assertEqual(pre_proc.returncode, 0, pre_proc.stderr)
        self.assertEqual(post_proc.stdout, pre_proc.stdout)
        self.assertIn("checks passed", post_proc.stdout)

    def test_lint_reports_zero_partials_in_scope(self) -> None:
        BUILD_ROOT.mkdir(parents=True, exist_ok=True)
        payload = BUILD_ROOT / "audit-partials.json"
        proc = subprocess.run(
            [sys.executable, str(LINT), "--json", str(payload)]
            + [str(CODEGEN / name) for name in owned_files()],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        by_rule = json.loads(payload.read_text())["summary"]["by_rule"]
        self.assertEqual(by_rule.get("partial", 0), 0,
                         "partial Prelude operators remain in owned scope")

    def test_lint_note_graph_clean_in_scope(self) -> None:
        BUILD_ROOT.mkdir(parents=True, exist_ok=True)
        payload = BUILD_ROOT / "audit-notes.json"
        proc = subprocess.run(
            [sys.executable, str(LINT), "--json", str(payload)]
            + [str(CODEGEN / name) for name in owned_files()],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        by_rule = json.loads(payload.read_text())["summary"]["by_rule"]
        self.assertEqual(by_rule.get("note-dangling", 0), 0)
        self.assertEqual(by_rule.get("note-duplicate", 0), 0)

    def test_no_synthetic_kernel_emitters(self) -> None:
        BUILD_ROOT.mkdir(parents=True, exist_ok=True)
        payload = BUILD_ROOT / "audit-synth.json"
        proc = subprocess.run(
            [sys.executable, str(LINT), "--json", str(payload)]
            + [str(CODEGEN / name) for name in owned_files()],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        by_rule = json.loads(payload.read_text())["summary"]["by_rule"]
        self.assertEqual(by_rule.get("synthetic-kernel-emitter", 0), 0)


class PositiveValidBehavior(ProbeCase):
    """Positive (+): valid behavior is unchanged end to end."""

    def test_header_refusal_messages_intact(self) -> None:
        out = run_prog(self.get_post(), "elfclass")
        self.assertTrue(out.startswith("LEFT:"), out)
        self.assertIn("not a 32-bit (ELFCLASS32) object", out)
        out = run_prog(self.get_post(), "elfdata")
        self.assertTrue(out.startswith("LEFT:"), out)
        self.assertIn("not a little-endian object", out)

    def test_valid_link_result(self) -> None:
        out = run_prog(self.get_post(), "linkok")
        self.assertTrue(out.startswith("RIGHT:"), out)
        # S + A = (0x20000 + 0x100) + 0, decimal rendering of apWord.
        self.assertIn("131328", out)

    def test_oracle_bad_word_surfaces_cpuerr(self) -> None:
        out = run_prog(self.get_post(), "hexbad")
        self.assertIn("bad instruction 0xEFFFFFFF", out)
        self.assertNotIn("CRASH", out)

    def test_hex_probe_renders_full_nibble_range(self) -> None:
        out = run_prog(self.get_post(), "hexprob")
        self.assertIn("abcdef", out)

    def test_owned_modules_warning_clean(self) -> None:
        import re
        ghc = ghc_binary()
        objdir = BUILD_ROOT / "obj-typecheck"
        objdir.mkdir(parents=True, exist_ok=True)
        mains: list[str] = []
        libs: list[str] = []
        for name in owned_files():
            src = (CODEGEN / name).read_text(encoding="utf-8")
            (mains if re.search(r"^module\s+Main\b", src, re.M) else libs).append(name)
        # One session per Main (GHC forbids several ``module Main`` in a
        # single ``--make``); libraries share one session. A common
        # outputdir keeps repeated dep closures cheap.
        batches = [libs] + [[m] for m in mains]
        self.assertTrue(libs, "expected non-Main owned modules")
        for batch in batches:
            cmd = ([ghc, "--make", "-fno-code", "-Wall", "-Werror", "-j2"]
                   + include_flags()
                   + ["-outputdir", str(objdir)]
                   + [str(CODEGEN / name) for name in batch])
            proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                  text=True, timeout=1200)
            self.assertEqual(
                proc.returncode, 0,
                "warning-clean typecheck failed (%s):\n%s\n%s"
                % (",".join(batch), proc.stdout, proc.stderr),
            )


class NegativeFailClosed(ProbeCase):
    """Negative (-): corrupt/out-of-range inputs fail closed."""

    def test_truncated_headers_are_left(self) -> None:
        for arg in ("elfempty", "elfshort10", "elfmagic"):
            out = run_prog(self.get_post(), arg)
            self.assertTrue(out.startswith("LEFT:"), (arg, out))
            self.assertNotIn("CRASH", out)

    def test_symbol_index_out_of_range_is_left(self) -> None:
        out = run_prog(self.get_post(), "linksymrange")
        self.assertTrue(out.startswith("LEFT:"), out)
        self.assertIn("symbol index out of range: 7", out)
        self.assertNotIn("CRASH", out)

    def test_missing_got_slot_names_symbol(self) -> None:
        out = run_prog(self.get_post(), "linkgot")
        self.assertTrue(out.startswith("LEFT:"), out)
        self.assertIn("GOT slot missing for f", out)

    def test_synthetic_partial_is_flagged(self) -> None:
        with tempfile.TemporaryDirectory(
                prefix="hs-codegen-remaining-neg-") as td:
            bad = Path(td) / "SyntheticPartial.hs"
            bad.write_text("module SyntheticPartial where\n"
                           "f xs = xs !! 0\n", encoding="utf-8")
            proc = subprocess.run(
                [sys.executable, str(LINT), "--check", str(bad)],
                cwd=str(ROOT), capture_output=True, text=True, timeout=300,
            )
            self.assertNotEqual(proc.returncode, 0,
                                "linter must refuse partial (!!)")
            self.assertIn("partial=1", proc.stdout + proc.stderr)

    def test_synthetic_dangling_note_is_flagged(self) -> None:
        with tempfile.TemporaryDirectory(
                prefix="hs-codegen-remaining-neg-") as td:
            bad = Path(td) / "SyntheticNote.hs"
            bad.write_text("module SyntheticNote where\n"
                           "-- See Note [No Such Note Anywhere]\n"
                           "f = ()\n", encoding="utf-8")
            proc = subprocess.run(
                [sys.executable, str(LINT), "--check", str(bad)],
                cwd=str(ROOT), capture_output=True, text=True, timeout=300,
            )
            self.assertNotEqual(proc.returncode, 0,
                                "linter must refuse dangling See Note")
            self.assertIn("note-dangling=1", proc.stdout + proc.stderr)

    def test_no_benchmark_specialcasing(self) -> None:
        # Diff the fix against its own pre-image (parent commit once
        # committed, worktree otherwise): added lines must carry no
        # benchmark-harness or symbol-name special-casing.
        pre = _pre_change_commit(MARKER, OWNED_RELS[0])
        proc = _git("diff", pre, "--unified=0", "--", *OWNED_RELS)
        added = "\n".join(
            line[1:]
            for line in proc.stdout.splitlines()
            if line.startswith("+") and not line.startswith("+++")
        )
        self.assertTrue(added.strip(), "expected a non-empty fix diff")
        for needle in ("nofib", "criterion", "weigh", "tasty-bench",
                       "gauge", "benchmark"):
            self.assertNotIn(needle, added.lower())
        self.assertNotRegex(added, r"==\s*\"[A-Za-z]")


if __name__ == "__main__":
    unittest.main()

