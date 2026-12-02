#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the ELF/Mach-O audit.

Owned scope: the non-s390x, non-PeCoff object-reader/writer modules
``native-hs/codegen/Elf*.hs`` and ``native-hs/codegen/MachO*.hs``
(``ElfVerifier``, ``ElfWriter``, ``Elf32Verifier``, ``Elf32Writer``,
``MachOVerifier``, ``MachOWriter``; disjoint from the ``AArch64*``,
``Rv64*``, ``X86_64*``/``Ppc64*``/``S390x*``, ``Arm32*`` and
``ImageWriter*`` lanes).

* regression: ``verifyElf``, ``verifyElfShared`` and ``verifyElfWithGot``
  read ``e_ident[EI_CLASS]``/``EI_DATA``/``EI_VERSION`` (offsets 4-6) with
  unguarded ``B.index`` after only proving 4 magic bytes via ``getBytes``.
  A 4-, 5- or 6-byte input with a valid magic prefix escapes the
  ``Either String`` fail-closed contract as an impure
  ``Data.ByteString.index: index too large`` exception. The fix establishes
  ``B.length bs >= 7`` first (``Note [Elf ident bounds]``), so truncated
  idents fail closed with ``Left``. This file pins that at source level
  (the guard message is present, the marker is present) and at runtime
  (the pre-change image crashes, the post-change tree returns ``Left``).
* positive (+): valid behavior is unchanged (the guard passes every input
  of length >= 7 through, so all previously non-crashing inputs behave
  byte-identically, pinned by running the pre- and post-change probes over
  the same corpus); the 7-byte boundary input passes the ident guard and
  still fails closed on the next short read; every owned module typechecks
  warning-clean under ``ghc -fno-code -Wall -Werror -j2``; the ``Note``
  cross-reference graph stays clean; no synthetic kernel emitters exist.
* negative (-): corrupt/edge inputs fail closed deterministically:
  truncated idents, empty and bad-magic inputs are ``Left`` (never an
  exception); a corrupt class byte is still refused with the unchanged
  ``class ELF64`` message; synthetic partial/dangling-note modules are
  refused by the linter; no benchmark/symbol special-casing is introduced
  (INV-QUAL-006).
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
LINT = ROOT / "scripts" / "lint_ghc_quality.py"
BUILD_ROOT = ROOT / ".build" / "hs-codegen-elf-macho-audit"

# See Note [Elf ident bounds] in ElfVerifier.
MARKER = "ELF-MACHO-AUDIT-IDENT-BOUNDS"

OWNED = [
    "Elf32Verifier.hs",
    "Elf32Writer.hs",
    "ElfVerifier.hs",
    "ElfWriter.hs",
    "MachOVerifier.hs",
    "MachOWriter.hs",
]

OWNED_RELS = ["native-hs/codegen/%s" % name for name in OWNED]

# mains-free: none of the owned modules defines ``main``.
TYPECHECK_ONLY = list(OWNED)

PURE_PKGS = [
    "-hide-all-packages",
    "-package", "base",
    "-package", "array",
    "-package", "bytestring",
    "-package", "containers",
]

PROBE_SRC = r"""
module Main where

import qualified Data.ByteString as B
import Control.Exception (SomeException, evaluate, try)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import ElfVerifier (verifyElf, verifyElfShared, verifyElfWithGot)
import ElfWriter (ElfKind (..), ElfMachine (..))

report :: String -> IO ()
report = putStrLn

asLeft :: Either String a -> String
asLeft (Left msg) = "LEFT:" ++ msg
asLeft (Right _) = "RIGHT:ok"

tryLeft :: IO (Either String a) -> IO String
tryLeft action = do
  r <- try (action >>= evaluate . asLeft) :: IO (Either SomeException String)
  case r of
    Left ex -> return ("CRASH:" ++ show ex)
    Right s -> return s

magic4 :: B.ByteString
magic4 = B.pack [0x7F, 0x45, 0x4C, 0x46]

magic5 :: B.ByteString
magic5 = B.pack [0x7F, 0x45, 0x4C, 0x46, 2]

magic6 :: B.ByteString
magic6 = B.pack [0x7F, 0x45, 0x4C, 0x46, 2, 1]

ident7 :: B.ByteString
ident7 = B.pack [0x7F, 0x45, 0x4C, 0x46, 2, 1, 1]

badClass8 :: B.ByteString
badClass8 = B.pack [0x7F, 0x45, 0x4C, 0x46, 3, 1, 1, 0]

garbage8 :: B.ByteString
garbage8 = B.pack [1, 2, 3, 4, 5, 6, 7, 8]

runOne :: String -> IO String
runOne which = case which of
  "exec4" -> tryLeft (return (verifyElf ElfExec ElfX86_64 magic4))
  "exec5" -> tryLeft (return (verifyElf ElfExec ElfX86_64 magic5))
  "exec6" -> tryLeft (return (verifyElf ElfExec ElfX86_64 magic6))
  "shared4" -> tryLeft (return (verifyElfShared ElfX86_64 magic4))
  "got4" -> tryLeft (return (verifyElfWithGot ElfExec ElfX86_64 magic4))
  "empty" -> tryLeft (return (verifyElf ElfExec ElfX86_64 B.empty))
  "garbage8" -> tryLeft (return (verifyElf ElfExec ElfX86_64 garbage8))
  "ident7" -> tryLeft (return (verifyElf ElfExec ElfX86_64 ident7))
  "badclass8" -> tryLeft (return (verifyElf ElfExec ElfX86_64 badClass8))
  _ -> hPutStrLn stderr "usage" >> exitFailure >> return "unreachable"

main :: IO ()
main = do
  args <- getArgs
  case args of
    [which] -> report =<< runOne which
    _ -> hPutStrLn stderr "usage" >> exitFailure
"""

# Inputs the pre-change tree crashes on (impure ``index too large``).
CRASH_INPUTS = ("exec4", "exec5", "exec6", "shared4", "got4")
# Inputs that never crashed; pre/post probes must agree byte-for-byte.
STABLE_INPUTS = ("empty", "garbage8", "ident7", "badclass8")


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
        "log", "-n", "1", "--reverse", "--format=%P", "-S", marker, "--",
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
    return flags


def link_flags() -> list[str]:
    """Platform linker accommodation (no oracle or assertion change).

    The nix-provided GHC drives nix clang, which cannot resolve macOS
    system libraries (notably ``-liconv``) without the Apple SDK sysroot.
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


def run_probe(binary: Path, arg: str) -> str:
    proc = subprocess.run([str(binary), arg], capture_output=True,
                          text=True, timeout=300)
    if proc.returncode != 0:
        raise AssertionError(
            "probe exited %d: %s%s"
            % (proc.returncode, proc.stdout, proc.stderr)
        )
    return proc.stdout.strip()


_SHARED: dict[str, Path] = {}


def shared_probe(key: str, overlay_files: dict[str, bytes] | None = None) -> Path:
    if key not in _SHARED:
        tmp = Path(tempfile.mkdtemp(prefix="hs-codegen-elf-macho-audit-"))
        _SHARED[key] = build_probe(tmp, overlay_files)
    return _SHARED[key]


def post_probe() -> Path:
    return shared_probe("post")


def pre_probe() -> Path:
    pre = _pre_change_commit(MARKER, OWNED_RELS[2])
    overlay = {
        "ElfVerifier.hs": _git_bytes("show", "%s:%s" % (pre, OWNED_RELS[2])),
        "ElfWriter.hs": _git_bytes("show", "%s:%s" % (pre, OWNED_RELS[3])),
    }
    # Cache per pre-change commit so committed and uncommitted runs agree.
    return shared_probe("pre-" + pre, overlay)


class ProbeCase(unittest.TestCase):
    """Shared probe builds; skip cleanly when the toolchain is absent."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.post_bin = post_probe()
        cls.pre_bin = pre_probe()

    def get_post(self) -> Path:
        return self.post_bin

    def get_pre(self) -> Path:
        return self.pre_bin


class RegressionIdentBounds(ProbeCase):
    """Regression: truncated ELF idents crashed; now they fail closed."""

    def test_pre_change_commit_resolves(self) -> None:
        pre = _pre_change_commit(MARKER, OWNED_RELS[2])
        self.assertTrue(pre, "expected a pre-change commit (or HEAD)")
        blob = _git_bytes("show", "%s:%s" % (pre, OWNED_RELS[2])).decode("utf-8")
        self.assertIn('expectEq "class ELF64" 2 (B.index bs 4)', blob)
        self.assertNotIn("shorter than ELF64 ident", blob)

    def test_marker_and_guard_present_post_change(self) -> None:
        src = (CODEGEN / "ElfVerifier.hs").read_text(encoding="utf-8")
        self.assertIn(MARKER, src)
        self.assertIn("shorter than ELF64 ident", src)
        self.assertIn("Note [Elf ident bounds]", src)

    def test_pre_change_probe_crashes(self) -> None:
        for arg in CRASH_INPUTS:
            out = run_probe(self.get_pre(), arg)
            self.assertTrue(out.startswith("CRASH:"), (arg, out))
            self.assertIn("index too large", out, (arg, out))

    def test_post_change_probe_fails_closed(self) -> None:
        for arg in CRASH_INPUTS:
            out = run_probe(self.get_post(), arg)
            self.assertTrue(out.startswith("LEFT:"), (arg, out))
            self.assertIn("shorter than ELF64 ident", out, (arg, out))
            self.assertNotIn("CRASH", out)

    def test_stable_inputs_agree_pre_post(self) -> None:
        for arg in STABLE_INPUTS:
            pre_out = run_probe(self.get_pre(), arg)
            post_out = run_probe(self.get_post(), arg)
            self.assertEqual(post_out, pre_out, arg)

    def test_lint_reports_zero_partials_in_scope(self) -> None:
        BUILD_ROOT.mkdir(parents=True, exist_ok=True)
        payload = BUILD_ROOT / "audit-partials.json"
        proc = subprocess.run(
            [sys.executable, str(LINT), "--json", str(payload)]
            + [str(CODEGEN / name) for name in OWNED],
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
            + [str(CODEGEN / name) for name in OWNED],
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
            + [str(CODEGEN / name) for name in OWNED],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        by_rule = json.loads(payload.read_text())["summary"]["by_rule"]
        self.assertEqual(by_rule.get("synthetic-kernel-emitter", 0), 0)


class PositiveValidBehavior(ProbeCase):
    """Positive (+): valid behavior is unchanged end to end."""

    def test_ident_guard_is_exactly_tight(self) -> None:
        out = run_probe(self.get_post(), "ident7")
        self.assertTrue(out.startswith("LEFT:"), out)
        self.assertNotIn("shorter than ELF64 ident", out)
        self.assertIn("out of bounds (u16)", out)

    def test_bad_magic_refusal_preserved(self) -> None:
        out = run_probe(self.get_post(), "garbage8")
        self.assertTrue(out.startswith("LEFT:"), out)
        self.assertIn("magic", out)

    def test_corrupt_class_refusal_message_intact(self) -> None:
        out = run_probe(self.get_post(), "badclass8")
        self.assertTrue(out.startswith("LEFT:"), out)
        self.assertIn("class ELF64", out)

    def test_owned_modules_warning_clean(self) -> None:
        ghc = ghc_binary()
        cmd = ([ghc, "--make", "-fno-code", "-Wall", "-Werror", "-j2"]
               + include_flags()
               + [str(CODEGEN / name) for name in TYPECHECK_ONLY])
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=1200)
        self.assertEqual(
            proc.returncode, 0,
            "warning-clean typecheck failed:\n%s\n%s"
            % (proc.stdout, proc.stderr),
        )


class NegativeFailClosed(ProbeCase):
    """Negative (-): corrupt/out-of-range inputs fail closed."""

    def test_truncated_idents_are_left(self) -> None:
        for arg in CRASH_INPUTS:
            out = run_probe(self.get_post(), arg)
            self.assertTrue(out.startswith("LEFT:"), (arg, out))
            self.assertNotIn("CRASH", out)

    def test_empty_input_is_left(self) -> None:
        out = run_probe(self.get_post(), "empty")
        self.assertTrue(out.startswith("LEFT:"), out)
        self.assertNotIn("CRASH", out)

    def test_synthetic_partial_is_flagged(self) -> None:
        with tempfile.TemporaryDirectory(
                prefix="elf-macho-audit-neg-") as td:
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
                prefix="elf-macho-audit-neg-") as td:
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
        pre = _pre_change_commit(MARKER, OWNED_RELS[2])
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
