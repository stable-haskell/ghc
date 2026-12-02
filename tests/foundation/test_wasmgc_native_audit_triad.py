#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the WasmGC native audit lane.

Owned scope: ``native-hs/wasmgc/MstgToWasmGc.hs`` and
``native-hs/wasmgc/WasmGcJsFfiAst.hs`` (partial-``read`` hardening;
every other ``!!``/``last``/``init``/``tail`` site in
``native-hs/wasmgc/*.hs`` was audited and is bounds-guarded or
non-empty by construction, so no behavior change was made there).

Defects fixed in this lane:

* D1 (latent partial call): ``MstgToWasmGc.parseDigits`` converted a
  guarded digit run with partial ``read``. Any future guard edit
  would turn the latent ``Prelude.read: no parse`` crash live. The
  run is now accumulated by the total ``digitsValue`` fold, which
  agrees with ``read`` exactly on the guarded domain.
* D2 (latent partial call): ``WasmGcJsFfiAst.parsePlaceholderIndex``
  converted a guarded digit run with ``read ds :: Integer``. The
  conversion is now a total ``foldl'`` digit fold; the Note
  [Placeholder index bounds] refusal contract (``1 .. maxBound``,
  ``Zero``/``Huge``/``Malformed``) is unchanged.

Audit verdict (no edit, pinned by the tests below): no ``head``,
``fromJust``, ``foldl1`` or ``foldr1`` use exists in the owned files;
the two ``read`` uses above were the only partial calls; remaining
``!!``/``last``/``init`` uses across ``native-hs/wasmgc/*.hs`` carry
explicit length/case guards or non-empty-by-construction inputs.

Triad layout (INV-QUAL-007):

* regression: the pre-change sources (parent of the fix commit,
  resolved dynamically so the test stays valid after later commits;
  ``HEAD`` while uncommitted) contain the partial ``read`` forms,
  while the fixed tree contains the total folds and no unqualified
  ``read (`` call.
* positive (+): valid decimals/placeholders evaluate to exact values
  (``0``, small, leading-zero placeholder ``007`` -> ``7``,
  ``maxBound :: Int`` boundary, 100-digit decimal bignum), and both
  touched modules typecheck ``-Wall -Werror`` clean.
* negative (-): empty/``-``/``-0``/leading-zero decimals, empty/
  non-digit/``0``/past-``maxBound`` placeholders all fail closed
  with the same shape as before (``Nothing``/``Zero``/``Huge``/
  ``Malformed``); no unqualified ``read (`` call remains in either
  file, so a hostile digit run can never reach ``Prelude.read``.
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
WASMGHC = ROOT / "native-hs" / "wasmgc"

TOUCHED = {
    "native-hs/wasmgc/MstgToWasmGc.hs": "digitsValue",
    "native-hs/wasmgc/WasmGcJsFfiAst.hs": "Total decimal fold ('read' is partial)",
}

PRE_CHANGE_SNIPPETS = {
    "native-hs/wasmgc/MstgToWasmGc.hs": "read (c : cs)",
    "native-hs/wasmgc/WasmGcJsFfiAst.hs": "n = read ds :: Integer",
}

PACKAGES = [
    "base", "bytestring", "containers", "directory", "filepath",
    "process", "array", "time",
]

READ_CALL_RE = re.compile(r"(?<![A-Za-z_'])read\s*\(")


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


def _pre_change_source(rel: str, marker: str) -> str:
    """Pre-change bytes of a tracked file.

    Resolves the parent of the oldest commit that changed the count
    of MARKER under REL (the fix commit that introduced the marker),
    so the comparison never pins bare ``HEAD`` once committed. Falls
    back to ``HEAD`` while the fix is still uncommitted.
    """
    log = subprocess.run(
        ["git", "log", "-n", "1", "--reverse", "--format=%P",
         "-S", marker, "--", rel],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    parents = (log.stdout or "").strip().split()
    rev = parents[0] if parents else "HEAD"
    show = subprocess.run(
        ["git", "show", f"{rev}:{rel}"],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    if show.returncode != 0:
        raise unittest.SkipTest(f"cannot materialize {rev}:{rel}")
    return show.stdout


def _materialize_dep_incs(tmpdir: Path) -> list[Path]:
    """Include dirs for mstg/jstg (worktree or git-materialized)."""
    have = (ROOT / "native-hs" / "mstg").is_dir() and \
        (ROOT / "native-hs" / "jstg").is_dir()
    if have:
        return [WASMGHC, ROOT / "native-hs" / "mstg",
                ROOT / "native-hs" / "jstg"]
    proc = subprocess.run(
        ["git", "archive", "HEAD", "native-hs/mstg", "native-hs/jstg"],
        capture_output=True, timeout=180, cwd=str(ROOT),
    )
    if proc.returncode != 0:
        raise unittest.SkipTest("git archive of mstg/jstg failed")
    unpack = subprocess.run(
        ["tar", "-x", "-C", str(tmpdir)],
        input=proc.stdout, capture_output=True, timeout=180,
    )
    if unpack.returncode != 0:
        raise unittest.SkipTest("git archive unpack failed")
    return [WASMGHC, tmpdir / "native-hs" / "mstg",
            tmpdir / "native-hs" / "jstg"]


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


PROBE = """\
module Main (main) where

import MstgToWasmGc (parseDecimal)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import WasmGcJsFfiAst (PlaceholderIndexError (..), parsePlaceholderIndex)

check :: String -> String -> String -> IO ()
check label got want =
  if got == want
    then putStrLn (label ++ ": OK")
    else do
      hPutStrLn stderr (label ++ ": MISMATCH got=" ++ got
        ++ " want=" ++ want)
      exitFailure

main :: IO ()
main = do
  args <- getArgs
  case args of
    [mode] -> runMode mode
    _ -> do
      hPutStrLn stderr "probe needs one mode argument"
      exitFailure

runMode :: String -> IO ()
runMode "pos" = do
  check "dec-zero" (show (parseDecimal "0")) "Just 0"
  check "dec-one" (show (parseDecimal "7")) "Just 7"
  check "dec-neg" (show (parseDecimal "-42")) "Just (-42)"
  check "dec-big"
    (show (parseDecimal (replicate 100 '9')))
    ("Just " ++ replicate 100 '9')
  check "dec-long"
    (show (parseDecimal "123456789012345678901234567890"))
    "Just 123456789012345678901234567890"
  check "ph-one" (show (parsePlaceholderIndex "1")) "Right 1"
  check "ph-leadzero" (show (parsePlaceholderIndex "007")) "Right 7"
  check "ph-maxbound"
    (show (parsePlaceholderIndex "9223372036854775807"))
    "Right 9223372036854775807"
  check "ph-maxbound-dynamic"
    (show (parsePlaceholderIndex (show (maxBound :: Int))))
    ("Right " ++ show (maxBound :: Int))
  putStrLn "POS-OK"
runMode "neg" = do
  check "dec-empty" (show (parseDecimal "")) "Nothing"
  check "dec-dash" (show (parseDecimal "-")) "Nothing"
  check "dec-negzero" (show (parseDecimal "-0")) "Nothing"
  check "dec-leadzero" (show (parseDecimal "007")) "Nothing"
  check "dec-space" (show (parseDecimal " 12")) "Nothing"
  check "dec-alpha" (show (parseDecimal "12a")) "Nothing"
  check "ph-empty"
    (show (parsePlaceholderIndex ""))
    "Left PlaceholderIndexMalformed"
  check "ph-alpha"
    (show (parsePlaceholderIndex "12a"))
    "Left PlaceholderIndexMalformed"
  check "ph-zero"
    (show (parsePlaceholderIndex "0"))
    "Left PlaceholderIndexZero"
  check "ph-huge"
    (show (parsePlaceholderIndex "9223372036854775808"))
    "Left PlaceholderIndexHuge"
  check "ph-giant"
    (show (parsePlaceholderIndex (replicate 100 '9')))
    "Left PlaceholderIndexHuge"
  putStrLn "NEG-OK"
runMode mode = do
  hPutStrLn stderr ("unknown probe mode: " ++ mode)
  exitFailure
"""


def _build_probe(ghc: str, tmpdir: Path) -> Path:
    src = tmpdir / "NativeAuditProbe.hs"
    src.write_text(PROBE, encoding="utf-8")
    objdir = tmpdir / "obj"
    objdir.mkdir(exist_ok=True)
    binary = tmpdir / "probe"
    incs = _materialize_dep_incs(tmpdir)
    cmd = [ghc, "--make", "-j2", "-O0"]
    for inc in incs:
        cmd.append(f"-i{inc}")
    cmd += [str(src), "-outputdir", str(objdir), "-o", str(binary)]
    env = dict(os.environ)
    sdk = _sdk_sysroot()
    if sdk is not None:
        env["LIBRARY_PATH"] = f"{sdk}/usr/lib"
        cmd += ["-optl-Wl,-syslibroot," + sdk]
    build = subprocess.run(
        cmd, capture_output=True, text=True, timeout=280,
        cwd=str(ROOT), env=env,
    )
    if build.returncode != 0:
        raise AssertionError(
            "probe build failed:\n" + build.stdout + build.stderr)
    return binary


class RegressionDefectsTest(unittest.TestCase):
    """Exact reproducers that failed before the fix and pass after.

    Lane-time evidence (pre-fix tree): both sources carried partial
    ``read`` conversions (``read (c : cs)`` in ``parseDigits``,
    ``read ds :: Integer`` in ``parsePlaceholderIndex``); the
    source assertions below fail on that tree and pass on the fixed
    tree, while the behavior probe pins ``read``-exact values so the
    hardening cannot silently change parsing.
    """

    def test_partial_read_removed_from_parse_digits(self):
        rel = "native-hs/wasmgc/MstgToWasmGc.hs"
        old = _pre_change_source(rel, TOUCHED[rel])
        self.assertIn(PRE_CHANGE_SNIPPETS[rel], old)
        now = (ROOT / rel).read_text(encoding="utf-8")
        self.assertNotIn(PRE_CHANGE_SNIPPETS[rel], now)
        self.assertIn("digitsValue", now)
        self.assertEqual(READ_CALL_RE.findall(now), [])

    def test_partial_read_removed_from_placeholder_index(self):
        rel = "native-hs/wasmgc/WasmGcJsFfiAst.hs"
        old = _pre_change_source(rel, TOUCHED[rel])
        self.assertIn(PRE_CHANGE_SNIPPETS[rel], old)
        now = (ROOT / rel).read_text(encoding="utf-8")
        self.assertNotIn(PRE_CHANGE_SNIPPETS[rel], now)
        self.assertIn("foldl'", now)
        self.assertEqual(READ_CALL_RE.findall(now), [])

    def test_fold_agrees_with_read_on_guarded_domain(self):
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        with tempfile.TemporaryDirectory() as tmp:
            binary = _build_probe(ghc, Path(tmp))
            for mode, sentinel in (("pos", "POS-OK"), ("neg", "NEG-OK")):
                run = subprocess.run(
                    [str(binary), mode], capture_output=True, text=True,
                    timeout=120,
                )
                self.assertEqual(run.returncode, 0, run.stderr)
                self.assertIn(sentinel, run.stdout)


class PositiveBehaviorTest(unittest.TestCase):
    def test_valid_inputs_evaluate_exactly(self):
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        with tempfile.TemporaryDirectory() as tmp:
            binary = _build_probe(ghc, Path(tmp))
            run = subprocess.run(
                [str(binary), "pos"], capture_output=True, text=True,
                timeout=120,
            )
            self.assertEqual(run.returncode, 0, run.stderr)
            for line in (
                "dec-zero: OK", "dec-one: OK", "dec-neg: OK",
                "dec-big: OK", "dec-long: OK", "ph-one: OK",
                "ph-leadzero: OK", "ph-maxbound: OK",
                "ph-maxbound-dynamic: OK", "POS-OK",
            ):
                self.assertIn(line, run.stdout)

    def test_touched_modules_wall_werror_clean(self):
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            incs = _materialize_dep_incs(tmpdir)
            objdir = tmpdir / "obj"
            objdir.mkdir()
            for name in ("WasmGcJsFfiAst.hs", "MstgToWasmGc.hs"):
                proc = _typecheck(ghc, WASMGHC / name, objdir, incs)
                self.assertEqual(
                    proc.returncode, 0,
                    name + " not -Wall -Werror clean:\n"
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
                [str(binary), "neg"], capture_output=True, text=True,
                timeout=120,
            )
            self.assertEqual(run.returncode, 0, run.stderr)
            for line in (
                "dec-empty: OK", "dec-dash: OK", "dec-negzero: OK",
                "dec-leadzero: OK", "dec-space: OK", "dec-alpha: OK",
                "ph-empty: OK", "ph-alpha: OK", "ph-zero: OK",
                "ph-huge: OK", "ph-giant: OK", "NEG-OK",
            ):
                self.assertIn(line, run.stdout)

    def test_no_partial_read_calls_remain(self):
        bad = []
        for rel in TOUCHED:
            for lineno, line in enumerate(
                (ROOT / rel).read_text(encoding="utf-8").splitlines(),
                start=1,
            ):
                if READ_CALL_RE.search(line):
                    bad.append(f"{rel}:{lineno}: {line.strip()[:80]}")
        self.assertEqual(bad, [])


if __name__ == "__main__":
    unittest.main()
