#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the WasmGC core audit lane.

Owned scope: ``native-hs/wasmgc/*.hs`` excluding ``MstgJsFfiSites.hs``
and ``WasmGcJsFfi*`` (audited by another lane).

Defects fixed in this lane:

* D1 (crashable partial): ``WasmGcLeb128.encodeCharUtf8`` raised
  ``error`` on lone surrogates (``chr 0xD800`` is a valid ``Char`` at
  the type level, so the branch was reachable). Surrogates now encode
  as U+FFFD (see Note [Lone surrogates encode as U+FFFD in WasmGC
  names]).
* D2 (mechanical xref graph): 45 same-file duplicate ``Note``
  definitions produced by lowercase ``(see Note ...)`` mentions and by
  bare ``Note [Title]`` continuation lines. All references are now
  canonical single-line ``See Note [Title]`` (wrapped only across
  lines, never inside the title), so the quality scanner reports zero
  duplicates; the two remaining ``note-dangling`` findings name Notes
  defined in ``native-hs/mstg/MstgAst.hs`` (present in git, outside a
  wasmgc-scoped scan).
* D3 (build break): ``WasmGcPhase2Verifier.assemble`` applied the
  7-field ``WasmModule`` constructor after ``wmMems`` was added, so no
  phase-2 module compiled at HEAD. The base module now passes ``[]``
  (memories travel in ``pmMemories`` only).
* D4 (latent crash): ``WasmGcTailAndWasiAst.emitPhase2Bytes`` mapped a
  splice ``Left`` to ``error``. It now returns
  ``Either String ByteString``; the four call sites
  (``WasmGcPhase2Emitter``, ``WasmGcPhase2Check``,
  ``WasmGcMultiLinker`` x2) propagate the ``Left``.

Audit verdict (no edit, pinned by the positive tests below): every
other ``!!``/``last``/``init``/``read``/``minimum``/``maximum`` use in
the owned scope is bounds-guarded or non-empty by construction, and no
``head``/``fromJust``/``foldl1``/``foldr1`` use exists; ``tail``
scanner hits are ``checkTail`` parameters and ``tailLanes``
identifiers (``Prelude.tail`` is hidden in ``MstgToWasmGc``).

Triad layout (INV-QUAL-007):

* regression: the pre-fix (``HEAD``) encoder crashes on a surrogate
  while the fixed encoder emits U+FFFD; the pre-fix phase-2 verifier
  fails to compile while the fixed one builds ``-Wall -Werror``
  clean; the pre-fix sources carry duplicate Note definitions while
  the fixed ones carry none.
* positive (+): valid 1/2/3/4-byte encodings are byte-exact, every
  canonical ``See Note`` reference (paragraph-joined, as in the ARM32
  note audit) resolves to exactly one definition, and all touched
  modules build ``-Wall -Werror`` clean.
* negative (-): truncated/overlong decoder inputs and truncated
  memory-section splices fail closed with ``Left``; no lowercase
  informal ``see Note`` mention remains; no ``error`` remains on the
  repaired encoder path.
"""

from __future__ import annotations

import importlib.util
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
WASMGHC = ROOT / "native-hs" / "wasmgc"
SCRIPTS = ROOT / "scripts"

OWNED = sorted(
    p
    for p in WASMGHC.glob("*.hs")
    if p.name != "MstgJsFfiSites.hs" and not p.name.startswith("WasmGcJsFfi")
)

CANONICAL_RE = re.compile(
    r"See\s+Note\s*\[([^\]\n]+)\](?:\s+in\s+(\S+))?"
)
INFORMAL_RE = re.compile(r"(?<![A-Za-z])see\s+Notes?\s*\[")
DEF_RE = re.compile(r"Note\s*\[([^\]\n]+)\]")


def _load_lint():
    spec = importlib.util.spec_from_file_location(
        "lint_ghc_quality", SCRIPTS / "lint_ghc_quality.py"
    )
    mod = importlib.util.module_from_spec(spec)
    sys.modules["lint_ghc_quality"] = mod
    spec.loader.exec_module(mod)
    return mod


def _ghc():
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    return shutil.which("ghc")


def _sdk_sysroot() -> str | None:
    for cand in (
        "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk",
        "/Applications/Xcode.app/Contents/Developer/Platforms/"
        "MacOSX.platform/Developer/SDKs/MacOSX.sdk",
    ):
        if Path(cand).exists():
            return cand
    return None


def comment_blob(path: Path) -> str:
    """Paragraph-joined ``--`` comment text (wraps joined with space)."""
    parts = []
    for line in path.read_text(encoding="utf-8").splitlines():
        stripped = line.lstrip()
        if stripped.startswith("--"):
            parts.append(stripped[2:].strip())
    return " ".join(parts)


def canonical_refs(blob: str) -> list[tuple[str, str | None]]:
    return [
        (
            m.group(1).strip(),
            m.group(2).strip(" \t@'\"():;,.") if m.group(2) else None,
        )
        for m in CANONICAL_RE.finditer(blob)
    ]


def definitions(blob: str) -> list[str]:
    redacted = CANONICAL_RE.sub("", blob)
    return [m.group(1).strip() for m in DEF_RE.finditer(redacted)]


LEB128_PROBE = """\
module Main (main) where

import Data.Char (chr)
import Data.Word (Word8)
import qualified Data.ByteString as B
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import WasmGcLeb128
import WasmGcTailAndWasiAst
  (Phase2Memory (..), Phase2Module (..), emitPhase2Bytes,
   spliceMemorySection)
import WasmGcAst (WasmModule (..))
import WasmGcBinaryWriter (writeWasm)

bytes :: String -> [Int]
bytes s = map fromIntegral (encodeName s :: [Word8])

check :: String -> [Int] -> [Int] -> IO ()
check label got want =
  if got == want
    then putStrLn (label ++ ": OK")
    else do
      hPutStrLn stderr (label ++ ": MISMATCH got=" ++ show got
        ++ " want=" ++ show want)
      exitFailure

emptyBase :: WasmModule
emptyBase = WasmModule [] [] [] [] [] Nothing [] []

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> do
      hPutStrLn stderr "probe needs a mode argument"
      exitFailure
    (mode : _) -> runMode mode

runMode :: String -> IO ()
runMode "encode" = do
  check "surrogate" (bytes [chr 0xD800]) [3,0xEF,0xBF,0xBD]
  check "low-surrogate" (bytes [chr 0xDFFF]) [3,0xEF,0xBF,0xBD]
  check "e-acute" (bytes "é") [2,0xC3,0xA9]
  check "ascii" (bytes "A") [1,0x41]
  check "cjk" (bytes "中") [3,0xE4,0xB8,0xAD]
  check "name" (bytes "hi-λ") [5,0x68,0x69,0x2D,0xCE,0xBB]
  putStrLn "ENCODE-OK"
runMode "refuse" = do
  case decodeU32 (B.pack [0x80]) 0 of
    Left _ -> putStrLn "truncated-u32: Left"
    Right _ -> do
      hPutStrLn stderr "truncated-u32: unexpectedly Right"
      exitFailure
  case decodeS32 (B.pack [0x80,0x80,0x80,0x80,0x80,0x80]) 0 of
    Left _ -> putStrLn "overlong-s32: Left"
    Right _ -> do
      hPutStrLn stderr "overlong-s32: unexpectedly Right"
      exitFailure
  case decodeF64 (B.pack [0x00,0x01]) 0 of
    Left _ -> putStrLn "truncated-f64: Left"
    Right _ -> do
      hPutStrLn stderr "truncated-f64: unexpectedly Right"
      exitFailure
  case spliceMemorySection [] (B.pack [0x00]) of
    Left _ -> putStrLn "short-header: Left"
    Right _ -> do
      hPutStrLn stderr "short-header: unexpectedly Right"
      exitFailure
  case emitPhase2Bytes (Phase2Module emptyBase []) of
    Left err -> do
      hPutStrLn stderr ("empty-emit: Left " ++ err)
      exitFailure
    Right bs ->
      if B.length bs >= 8
        then putStrLn "empty-emit: Right"
        else do
          hPutStrLn stderr "empty-emit: too short"
          exitFailure
  case spliceMemorySection [Phase2Memory 1 1] (writeWasm emptyBase) of
    Left err -> do
      hPutStrLn stderr ("splice: Left " ++ err)
      exitFailure
    Right bs ->
      if B.length bs > B.length (writeWasm emptyBase)
        then putStrLn "splice: Right"
        else do
          hPutStrLn stderr "splice: no memory section added"
          exitFailure
  putStrLn "REFUSE-OK"
runMode mode = do
  hPutStrLn stderr ("unknown probe mode: " ++ mode)
  exitFailure
"""


PACKAGES = [
    "base", "bytestring", "containers", "directory", "filepath",
    "process", "array", "time",
]

TOUCHED = [
    WASMGHC / name
    for name in (
        "WasmGcLeb128.hs",
        "WasmGcPhase2Verifier.hs",
        "WasmGcTailAndWasiAst.hs",
        "WasmGcPhase2Emitter.hs",
        "WasmGcPhase2Check.hs",
        "WasmGcMultiLinker.hs",
        "MstgToWasmGc.hs",
    )
]


def _materialize_git_tree(rev: str, dest: Path, subdirs: list[str]) -> None:
    proc = subprocess.run(
        ["git", "archive", rev, *subdirs],
        cwd=str(ROOT),
        capture_output=True,
        timeout=120,
    )
    if proc.returncode != 0:
        raise AssertionError(f"git archive {rev} failed")
    unpack = subprocess.run(
        ["tar", "-x", "-C", str(dest)],
        input=proc.stdout,
        capture_output=True,
        timeout=120,
    )
    if unpack.returncode != 0:
        raise AssertionError("git archive unpack failed")


def _build(
    ghc: str,
    target: Path,
    objdir: Path,
    incs: list[Path],
    extra: list[str] | None = None,
    cwd: Path = ROOT,
) -> subprocess.CompletedProcess[str]:
    cmd = [ghc, "--make", "-j2", "-O0"]
    for inc in incs:
        cmd.append(f"-i{inc}")
    cmd += [str(target), "-outputdir", str(objdir)]
    if extra:
        cmd += extra
    env = dict(os.environ)
    sdk = _sdk_sysroot()
    if sdk is not None and sys.platform == "darwin":
        env["LIBRARY_PATH"] = f"{sdk}/usr/lib"
        cmd += ["-optl-Wl,-syslibroot," + sdk]
    return subprocess.run(
        cmd, capture_output=True, text=True, timeout=280,
        cwd=str(cwd), env=env,
    )


def _typecheck(
    ghc: str, target: Path, objdir: Path, incs: list[Path]
) -> subprocess.CompletedProcess[str]:
    cmd = [ghc, "--make", "-j2", "-fno-code", "-Wall", "-Werror"]
    for pkg in PACKAGES:
        cmd += ["-hide-all-packages", "-package", pkg] \
            if pkg == PACKAGES[0] else ["-package", pkg]
    for inc in incs:
        cmd.append(f"-i{inc}")
    cmd += [str(target), "-outputdir", str(objdir)]
    return subprocess.run(
        cmd, capture_output=True, text=True, timeout=280, cwd=str(ROOT),
    )


def _build_probe(ghc: str, tmpdir: Path) -> Path:
    """Compile LEB128_PROBE against the worktree; return the binary."""
    src = tmpdir / "ProbeMain.hs"
    src.write_text(LEB128_PROBE, encoding="utf-8")
    objdir = tmpdir / "obj"
    objdir.mkdir(exist_ok=True)
    binary = tmpdir / "probe"
    build = _build(
        ghc, src, objdir, [WASMGHC], ["-o", str(binary)],
    )
    if build.returncode != 0:
        raise AssertionError(
            "probe build failed:\n" + build.stdout + build.stderr)
    return binary


def _dep_incs(tmpdir: Path) -> list[Path]:
    """Include dirs for mstg/jstg (worktree or git-materialized)."""
    have = (ROOT / "native-hs" / "mstg").is_dir() and \
        (ROOT / "native-hs" / "jstg").is_dir()
    if have:
        return [WASMGHC, ROOT / "native-hs" / "mstg",
                ROOT / "native-hs" / "jstg"]
    _materialize_git_tree(
        "HEAD", tmpdir, ["native-hs/mstg", "native-hs/jstg"])
    return [WASMGHC, tmpdir / "native-hs" / "mstg",
            tmpdir / "native-hs" / "jstg"]


class RegressionDefectsTest(unittest.TestCase):
    """Exact reproducers that failed before the fix and pass after.

    Lane-time evidence (pre-fix tree): the surrogate probe below
    exited non-zero with ``surrogate code point``; ``ghc --make
    -fno-code -Wall -Werror`` on ``WasmGcPhase2Verifier.hs`` failed
    with ``applied to too few arguments``; the quality scanner
    reported 45 ``note-duplicate`` findings in the owned scope. The
    committed assertions pin the fixed state so any reintroduction
    fails again.
    """

    def test_surrogate_encodes_fffd(self):
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        text = (WASMGHC / "WasmGcLeb128.hs").read_text(encoding="utf-8")
        self.assertNotIn("surrogate code point", text)
        self.assertIn("Lone surrogates encode as U+FFFD", text)
        with tempfile.TemporaryDirectory() as tmp:
            binary = _build_probe(ghc, Path(tmp))
            run = subprocess.run(
                [str(binary), "encode"], capture_output=True, text=True,
                timeout=120,
            )
            self.assertEqual(run.returncode, 0, run.stderr)
            self.assertIn("surrogate: OK", run.stdout)
            self.assertIn("low-surrogate: OK", run.stdout)
            self.assertIn("ENCODE-OK", run.stdout)

    def test_phase2_verifier_compiles(self):
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        text = (WASMGHC / "WasmGcPhase2Verifier.hs").read_text(
            encoding="utf-8")
        self.assertIn("Linear memories travel in 'pmMemories'", text)
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            objdir = tmpdir / "obj"
            objdir.mkdir()
            proc = _typecheck(
                ghc, WASMGHC / "WasmGcPhase2Verifier.hs", objdir,
                _dep_incs(tmpdir),
            )
            self.assertEqual(
                proc.returncode, 0,
                "phase-2 verifier not -Wall -Werror clean:\n"
                + proc.stdout + proc.stderr,
            )

    def test_no_duplicate_note_definitions(self):
        lint = _load_lint()
        dup = []
        for path in OWNED:
            rel = str(path.relative_to(ROOT))
            defs, _ = lint.scan_notes(path, rel, ".hs")
            seen = {}
            for item in defs:
                if item["title"] in seen:
                    dup.append(
                        f"{rel}:{item['line']} duplicates "
                        f"{seen[item['title']]} [{item['title']}]")
                else:
                    seen[item["title"]] = item["line"]
        self.assertEqual(dup, [])


class PositiveBehaviorTest(unittest.TestCase):
    def test_valid_encodings_byte_exact(self):
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        with tempfile.TemporaryDirectory() as tmp:
            binary = _build_probe(ghc, Path(tmp))
            run = subprocess.run(
                [str(binary), "encode"], capture_output=True, text=True,
                timeout=120,
            )
            self.assertEqual(run.returncode, 0, run.stderr)
            for line in (
                "surrogate: OK", "low-surrogate: OK", "e-acute: OK",
                "ascii: OK", "cjk: OK", "name: OK", "ENCODE-OK",
            ):
                self.assertIn(line, run.stdout)

    def test_note_refs_resolve(self):
        missing: list[str] = []
        multi: list[str] = []
        for path in OWNED:
            blob = comment_blob(path)
            refs = canonical_refs(blob)
            defs = definitions(blob)
            counts: dict[str, int] = {}
            for title in defs:
                counts[title] = counts.get(title, 0) + 1
            for title, count in counts.items():
                if count > 1:
                    multi.append(f"{path.name}: [{title}] x{count}")
            in_file = set(defs)
            for title, _target in refs:
                if title in in_file:
                    continue
                found = subprocess.run(
                    ["git", "grep", "-F", "-l", f"Note [{title}]", "HEAD",
                     "--", "*.hs"],
                    cwd=str(ROOT),
                    capture_output=True, text=True, timeout=60,
                )
                if not found.stdout.strip():
                    missing.append(f"{path.name}: [{title}]")
        self.assertEqual(multi, [])
        self.assertEqual(missing, [])

    def test_cross_module_targets_exist_in_git(self):
        for title in (
            "Scope-correct free variables",
            "Heap byte arrays",
            "Diagnostic Bottoms",
            "Nullary Join Splicing",
        ):
            found = subprocess.run(
                ["git", "grep", "-F", "-l", f"Note [{title}]", "HEAD",
                 "--", "*.hs"],
                cwd=str(ROOT),
                capture_output=True, text=True, timeout=60,
            )
            self.assertTrue(
                found.stdout.strip(),
                f"cross-module Note [{title}] has no definition in git",
            )

    def test_touched_modules_wall_werror_clean(self):
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            incs = _dep_incs(tmpdir)
            objdir = tmpdir / "obj"
            objdir.mkdir()
            for target in TOUCHED:
                proc = _typecheck(ghc, target, objdir, incs)
                self.assertEqual(
                    proc.returncode, 0,
                    target.name + " not -Wall -Werror clean:\n"
                    + proc.stdout + proc.stderr,
                )


class NegativeRefusalTest(unittest.TestCase):
    def test_malformed_inputs_fail_closed(self):
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        with tempfile.TemporaryDirectory() as tmp:
            binary = _build_probe(ghc, Path(tmp))
            run = subprocess.run(
                [str(binary), "refuse"], capture_output=True, text=True,
                timeout=120,
            )
            self.assertEqual(run.returncode, 0, run.stderr)
            for line in (
                "truncated-u32: Left", "overlong-s32: Left",
                "truncated-f64: Left", "short-header: Left",
                "empty-emit: Right", "splice: Right", "REFUSE-OK",
            ):
                self.assertIn(line, run.stdout)

    def test_no_informal_see_note_remains(self):
        bad = []
        for path in OWNED:
            for lineno, line in enumerate(
                path.read_text(encoding="utf-8").splitlines(), start=1
            ):
                stripped = line.lstrip()
                if stripped.startswith("--") and INFORMAL_RE.search(line):
                    bad.append(f"{path.name}:{lineno}: {stripped[:80]}")
        self.assertEqual(bad, [])

    def test_no_bare_error_on_repaired_paths(self):
        leb = (WASMGHC / "WasmGcLeb128.hs").read_text(encoding="utf-8")
        errors = [
            line.strip()
            for line in leb.splitlines()
            if re.search(r"(?<![A-Za-z])error\s+\"", line)
        ]
        self.assertEqual(
            len(errors), 1,
            f"expected only the documented encodeVec invariant: {errors}",
        )
        self.assertIn("payload length exceeds u32 range", errors[0])
        tail = (WASMGHC / "WasmGcTailAndWasiAst.hs").read_text(
            encoding="utf-8")
        self.assertNotIn("Left err -> error err", tail)
        self.assertIn(
            "emitPhase2Bytes :: Phase2Module -> Either String ByteString",
            tail,
        )


if __name__ == "__main__":
    unittest.main()

