#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for w227-06 driver misc-check totality (Goal 0037 / INV-QUAL-004).

Slice: strict totality audit of ten owned driver check programs:

* ``native-hs/driver/PlannerResourceCheck.hs``
* ``native-hs/driver/ProcAdapterCheck.hs``
* ``native-hs/driver/PruneCoreCheck.hs``
* ``native-hs/driver/PruneStageCheck.hs``
* ``native-hs/driver/PruneStageJavaCheck.hs``
* ``native-hs/driver/PureJvmSuiteCheck.hs``
* ``native-hs/driver/ResourceAdmissionCheck.hs``
* ``native-hs/driver/ResourceDigestBatchCheck.hs``
* ``native-hs/driver/SchemaProbeCheck.hs``
* ``native-hs/driver/SchemaWorkCheck.hs``

Audit result: every owned file is already total. No bare ``foldl'``
(neither ``import qualified Data.List (foldl')`` nor a ``foldl'`` token
of any kind) and no real partial Prelude call (``head``, ``tail``,
``init``, ``last``, ``fromJust``, ``!!``, bare ``read``) remains in
code position: the only matches are inside comments, string literals,
or prose (``last-match-wins``, ``tail reference``). Safe shapes already
in use are ``listToMaybe``/``uncons``-style total matches, ``readMaybe``
(``PruneStageCheck``), and qualified ``Data.List`` utilities
(``intercalate``, ``isInfixOf``, ``sort``). ``error`` is deliberately
out of scope: the remaining ``error`` calls are intentional lazy
bottoms in negative-provider fixtures (``ResourceDigestBatchCheck``)
and closed-schedule internal invariants (``SchemaProbeCheck``), never
partial destructuring.

INV-QUAL-007 triad mapping:

* regression: every owned file builds strict-clean (``-Wall -Werror
  -Wcompat -Wincomplete-uni-patterns -Wincomplete-record-updates
  -Widentities -Wredundant-constraints`` via ``ghc --make`` with all
  ``-outputdir``/``-hidir``/``-odir``/``-o`` outputs inside a
  ``tempfile.TemporaryDirectory()``) on GHC 9.14 (all ten) and GHC
  9.8.4 (nine; ``PureJvmSuiteCheck`` is pinned to 9.14 because the
  non-owned ``StgToMstg`` dependency uses a 9.14-only GHC API
  constructor -- the refusal test pins that attribution), plus a
  scanner-discrimination proof: a synthetic defective module carrying
  every banned token in code position is flagged on every token by the
  same scanner that clears the owned files.
* positive (+): a strict-clean probe asserting exact goldens for the
  total replacement shapes (``listToMaybe`` head, ``uncons`` tail,
  guarded indexed lookup, ``readMaybe``) and for owned pure behavior
  (``PruneCore.reachableSet`` chain/shadowing, exact
  ``parsePlannerSha256`` acceptance with exit code 2).
* negative (-): the same total shapes fail closed with exit code 0
  (``Nothing`` on empty/negative/past-the-end/garbage input) and the
  owned pure deciders refuse exactly (missing-ref, empty-roots, short/
  uppercase/non-LF SHA records).
"""

from __future__ import annotations

import glob as _glob
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "native-hs" / "driver"

OWNED = [
    "PlannerResourceCheck.hs",
    "ProcAdapterCheck.hs",
    "PruneCoreCheck.hs",
    "PruneStageCheck.hs",
    "PruneStageJavaCheck.hs",
    "PureJvmSuiteCheck.hs",
    "ResourceAdmissionCheck.hs",
    "ResourceDigestBatchCheck.hs",
    "SchemaProbeCheck.hs",
    "SchemaWorkCheck.hs",
]

# PureJvmSuiteCheck is pinned to GHC 9.14: its transitive non-owned
# dependency StgToMstg.hs uses a 9.14-only GHC API constructor, so it
# cannot build on 9.8.4. Every other owned file builds on both.
OWNED_984 = [name for name in OWNED if name != "PureJvmSuiteCheck.hs"]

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

INCLUDES = [
    "-inative-hs/driver",
    "-inative-hs/jstg",
    "-inative-hs/mstg",
    "-inative-hs/codegen",
    "-inative-hs/native-cli",
    "-inative-hs/plan",
    "-inative-hs/frontend-tools",
]

# Per-file extra exposed packages. Only the suite check needs the GHC
# API (mirrors the Makefile check-pure-jvm-suite recipe); every other
# owned file builds with the default exposed boot packages.
EXTRA_PACKAGES = {
    "PureJvmSuiteCheck.hs": ["-package", "ghc", "-package", "ghc-boot"],
}


def _strip_noise(text: str) -> str:
    """Remove string/char literals plus line and block comments.

    Strings are stripped before comments so ``--`` or ``{-`` inside a
    literal never starts a comment, and comments are stripped so prose
    words (``last-match``, ``tail reference``) and quoted operator
    spellings never read as code. Newlines are preserved.
    """
    res: list[str] = []
    i, n = 0, len(text)
    while i < n:
        two = text[i : i + 2]
        if two == "--":
            while i < n and text[i] != "\n":
                i += 1
        elif two == "{-":
            depth = 1
            i += 2
            while i < n and depth > 0:
                if text[i : i + 2] == "{-":
                    depth += 1
                    i += 2
                elif text[i : i + 2] == "-}":
                    depth -= 1
                    i += 2
                else:
                    i += 1
        elif text[i] == '"':
            i += 1
            while i < n and text[i] != "\n":
                if text[i] == "\\":
                    i += 2
                elif text[i] == '"':
                    i += 1
                    break
                else:
                    i += 1
        elif text[i] == "'":
            # Only a valid char literal ('c' or an escape like '\n'):
            # a lone apostrophe (as in foldl') is left alone.
            rest = text[i : i + 4]
            if (
                len(rest) == 4
                and rest[1] == "\\"
                and rest[3] == "'"
                and rest[2] != "\n"
            ):
                i += 4
            elif (
                len(rest) >= 3
                and rest[1] not in ("\\", "'", "\n")
                and rest[2] == "'"
            ):
                i += 3
            else:
                res.append(text[i])
                i += 1
        else:
            res.append(text[i])
            i += 1
    return "".join(res)


def _code_text(name: str) -> str:
    """Module text without literals and comments (audit legs)."""
    return _strip_noise((DRIVER / name).read_text(encoding="utf-8"))


# The exact task scope: head/tail/init/last/fromJust, bare read, (!!).
# `error` is deliberately NOT in scope (intentional lazy bottoms in
# negative-provider fixtures and closed-schedule invariants, never
# partial destructuring).
PARTIAL = re.compile(
    r"(?<![A-Za-z0-9_'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![A-Za-z0-9_'])read\b"
    r"|!!"
)

# No fold of any spelling may remain in the owned checks: neither bare
# `foldl'`/`foldl` nor a qualified import/use. (The legitimate
# `import qualified Data.List (foldl')` + `Data.List.foldl'` shape lives
# only in the non-owned `PruneCore.hs` model.)
ANY_FOLD = re.compile(r"foldl'?")


def _is_file(path: str) -> bool:
    """OSError-guarded regular-file probe (never raises on odd mounts)."""
    try:
        return Path(path).is_file()
    except OSError:
        return False


def _numeric_version(ghc: str) -> str | None:
    try:
        proc = subprocess.run(
            [ghc, "--numeric-version"],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            timeout=60,
        )
    except (OSError, subprocess.SubprocessError):
        return None
    if proc.returncode != 0:
        return None
    return proc.stdout.decode().strip()


def _first_matching(cands: list[str | None], prefix: str) -> str | None:
    for cand in cands:
        if not cand or not _is_file(cand):
            continue
        if not os.access(cand, os.X_OK):
            continue
        ver = _numeric_version(cand)
        if ver is not None and ver.startswith(prefix):
            return cand
    return None


def _store_cands(pattern: str) -> list[str]:
    try:
        return sorted(_glob.glob("/nix/store/" + pattern + "/bin/ghc"))
    except OSError:
        return []


def _find_ghc(tag: str) -> str | None:
    """Locate GHC 9.8.4 or 9.14 (env, nix store, .ghcup, PATH)."""
    home = Path.home()
    if tag == "984":
        cands: list[str | None] = [
            os.environ.get("GHC984"),
            *_store_cands("*-ghc-9.8.4"),
            str(home / ".ghcup" / "bin" / "ghc-9.8.4"),
            shutil.which("ghc-9.8.4"),
            shutil.which("ghc"),
        ]
        return _first_matching(cands, "9.8")
    if tag == "914":
        cands = [
            os.environ.get("PINNED_GHC"),
            os.environ.get("GHC914"),
            *_store_cands("*-ghc-9.14.1"),
            *_store_cands("*ghc-jvm-native-oracle-*"),
            str(home / ".ghcup" / "bin" / "ghc-9.14.1"),
            str(home / ".ghcup" / "bin" / "ghc-9.14"),
            shutil.which("ghc-9.14.1"),
            shutil.which("ghc-9.14"),
            shutil.which("ghc"),
        ]
        return _first_matching(cands, "9.14")
    raise AssertionError("unknown GHC tag: " + tag)


def _run(
    cmd: list[str], env: dict[str, str], timeout: int
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        env=env,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout,
    )


def _base_env(ghc: str) -> dict[str, str]:
    env = dict(os.environ)
    ghc_dir = str(Path(ghc).parent)
    try:
        if Path(ghc_dir).is_dir():
            env["PATH"] = ghc_dir + ":" + env.get("PATH", "")
    except OSError:
        pass
    return env


PROBE_SRC = r"""module Main (main) where

import Data.Either (isLeft)
import Data.List (uncons)
import Data.Maybe (listToMaybe)
import Text.Read (readMaybe)

import InstalledResources (parsePlannerSha256, refusalExitCode)
import PruneCore (PruneRefusal (..), Roots (..), reachableSet)

-- Total replacements for the banned partial shapes.
totalHead :: [a] -> Maybe a
totalHead = listToMaybe

totalTail :: [a] -> Maybe [a]
totalTail xs = case uncons xs of
  Nothing -> Nothing
  Just (_, rest) -> Just rest

totalIndex :: [a] -> Int -> Maybe a
totalIndex xs n
  | n < 0 = Nothing
  | otherwise = listToMaybe (drop n xs)

totalReadInt :: String -> Maybe Int
totalReadInt = readMaybe

check :: String -> Bool -> IO ()
check name True = putStrLn (name ++ "=OK")
check name False = putStrLn (name ++ "=MISMATCH")

shaA :: String
shaA = replicate 64 'a'

main :: IO ()
main = do
  -- regression: exact total shapes on boundary inputs ---------------
  check "r-uncons-empty" (uncons ([] :: [Int]) == Nothing)
  check "r-uncons-pair" (uncons [1, 2 :: Int] == Just (1, [2]))
  check "r-head-tail-agree"
    (totalHead [1, 2, 3 :: Int] == Just 1 && totalTail [1, 2, 3 :: Int] == Just [2, 3])
  check "r-index-zero" (totalIndex [7, 8 :: Int] 0 == totalHead [7, 8 :: Int])
  check "r-read-trailing" (totalReadInt "12x" == Nothing)
  check "r-read-leading" (totalReadInt " 12" == Just 12)
  -- positive: valid-input goldens ------------------------------------
  check "p-head-just" (totalHead [1, 2 :: Int] == Just 1)
  check "p-tail-just" (totalTail "abc" == Just "bc")
  check "p-index-mid" (totalIndex "abc" 1 == Just 'b')
  check "p-read-int" (totalReadInt "42" == Just 42)
  check "p-read-neg" (totalReadInt "-7" == Just (-7))
  check "p-reach-chain"
    (reachableSet (Roots ["A"]) [("A", ["B"]), ("B", ["C"]), ("C", [])] [] == Right ["A", "B", "C"])
  check "p-shadow-wins"
    (reachableSet (Roots ["A"]) [("A", ["B"]), ("B", ["Z"]), ("B", ["C"]), ("C", [])] []
      == Right ["A", "B", "C"])
  check "p-sha-valid" (parsePlannerSha256 "rec" (shaA ++ "\n") == Right shaA)
  check "p-sha-exit" (case parsePlannerSha256 "rec" "bad" of
    Left refusal -> refusalExitCode refusal == 2
    Right _ -> False)
  -- negative: fail-closed refusals, exit 0 ---------------------------
  check "n-head-empty" (totalHead ([] :: [Int]) == Nothing)
  check "n-tail-empty" (totalTail ([] :: [Int]) == Nothing)
  check "n-index-neg" (totalIndex [1 :: Int] (-1) == Nothing)
  check "n-index-past" (totalIndex [1 :: Int] 1 == Nothing)
  check "n-index-far" (totalIndex [1, 2 :: Int] 5 == Nothing)
  check "n-read-garbage" (totalReadInt "abc" == Nothing)
  check "n-read-empty" (totalReadInt "" == Nothing)
  check "n-missing-ref"
    (reachableSet (Roots ["A"]) [("A", ["Ghost"])] [] == Left (RefusalMissingRef "Ghost"))
  check "n-empty-roots" (reachableSet (Roots []) [] [] == Left RefusalEmptyRoots)
  check "n-sha-short" (isLeft (parsePlannerSha256 "rec" (take 63 shaA ++ "\n")))
  check "n-sha-uppercase" (isLeft (parsePlannerSha256 "rec" (replicate 64 'A' ++ "\n")))
  check "n-sha-nolf" (isLeft (parsePlannerSha256 "rec" shaA))
"""

EXPECTED_LINES = [
    "r-uncons-empty=OK",
    "r-uncons-pair=OK",
    "r-head-tail-agree=OK",
    "r-index-zero=OK",
    "r-read-trailing=OK",
    "r-read-leading=OK",
    "p-head-just=OK",
    "p-tail-just=OK",
    "p-index-mid=OK",
    "p-read-int=OK",
    "p-read-neg=OK",
    "p-reach-chain=OK",
    "p-shadow-wins=OK",
    "p-sha-valid=OK",
    "p-sha-exit=OK",
    "n-head-empty=OK",
    "n-tail-empty=OK",
    "n-index-neg=OK",
    "n-index-past=OK",
    "n-index-far=OK",
    "n-read-garbage=OK",
    "n-read-empty=OK",
    "n-missing-ref=OK",
    "n-empty-roots=OK",
    "n-sha-short=OK",
    "n-sha-uppercase=OK",
    "n-sha-nolf=OK",
]

# Every banned token in code position: the discrimination leg must flag
# each of these while the owned files stay clean.
DEFECTIVE_SRC = """module DefectiveProbe (main) where
import Data.List (foldl')
import Data.Maybe (fromJust)
main :: IO ()
main = do
  print (head [1 :: Int])
  print (tail [1 :: Int])
  print (last [1 :: Int])
  print (init [1 :: Int])
  print (fromJust (Just (1 :: Int)))
  print ([1 :: Int] !! 0)
  print (read "1" :: Int)
  print (foldl' (+) 0 [1 :: Int])
"""

DEFECTIVE_TOKENS = ["head", "tail", "last", "init", "fromJust", "!!", "read", "foldl'"]


def _native_artifacts() -> set[str]:
    found = set()
    for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
        for path in (ROOT / "native-hs").rglob("*" + suffix):
            found.add(str(path.relative_to(ROOT)))
    return found


class SliceFilesPresent(unittest.TestCase):
    def test_owned_paths_exist(self) -> None:
        for name in OWNED:
            self.assertTrue(
                (DRIVER / name).is_file(), "missing slice file: " + name
            )

    def test_module_headers(self) -> None:
        for name in OWNED:
            text = (DRIVER / name).read_text(encoding="utf-8")
            self.assertIn("module Main", text, "bad header: " + name)


class PartialScan(unittest.TestCase):
    def test_no_partial_prelude_in_owned_files(self) -> None:
        for name in OWNED:
            hits = PARTIAL.findall(_code_text(name))
            self.assertEqual(hits, [], "partial Prelude call in " + name)

    def test_no_fold_spelling_in_owned_files(self) -> None:
        for name in OWNED:
            hits = ANY_FOLD.findall(_code_text(name))
            self.assertEqual(hits, [], "fold spelling in " + name)

    def test_regression_scanner_flags_every_banned_token(self) -> None:
        """Failing-first proof: the scanner discriminates real defects."""
        clean = _strip_noise(DEFECTIVE_SRC)
        partial_hits = PARTIAL.findall(clean)
        for token in ["head", "tail", "last", "init", "fromJust", "!!", "read"]:
            self.assertIn(
                token,
                partial_hits,
                "scanner missed banned token: " + token,
            )
        self.assertEqual(
            ANY_FOLD.findall(clean), ["foldl'", "foldl'"], "fold scan drift"
        )


_SHARED_TMP: tempfile.TemporaryDirectory[str] | None = None


def _shared_tmp() -> Path:
    """One shared TemporaryDirectory for all --make outputs."""
    global _SHARED_TMP
    if _SHARED_TMP is None:
        _SHARED_TMP = tempfile.TemporaryDirectory(prefix="w227-06-misc-total-")
        import atexit as _atexit

        _atexit.register(_SHARED_TMP.cleanup)
    return Path(_SHARED_TMP.name)


class StrictCompileBoth(unittest.TestCase):
    _ghcs: dict[str, str | None] = {}
    _builds: dict[tuple[str, str], tuple[bool, str]] = {}

    @classmethod
    def _ghc(cls, tag: str) -> str | None:
        if tag not in cls._ghcs:
            cls._ghcs[tag] = _find_ghc(tag)
        return cls._ghcs[tag]

    @classmethod
    def _tmpdir(cls) -> Path:
        tmp = _shared_tmp()
        tmp.mkdir(parents=True, exist_ok=True)
        return tmp

    @classmethod
    def _build_file(cls, tag: str, name: str) -> tuple[bool, str]:
        key = (tag, name)
        if key not in cls._builds:
            ghc = cls._ghc(tag)
            assert ghc is not None
            tmpdir = cls._tmpdir()
            objdir = tmpdir / ("obj-" + tag)
            bindir = tmpdir / "bin"
            bindir.mkdir(parents=True, exist_ok=True)
            cmd = [
                ghc,
                "--make",
                *STRICT_FLAGS,
                *EXTRA_PACKAGES.get(name, []),
                *INCLUDES,
                "-outputdir",
                str(objdir),
                "-hidir",
                str(objdir),
                "-odir",
                str(objdir),
                "-o",
                str(bindir / (Path(name).stem + "-" + tag)),
                str(DRIVER / name),
            ]
            proc = _run(cmd, _base_env(ghc), timeout=1500)
            cls._builds[key] = (proc.returncode == 0, proc.stdout[-4000:])
        return cls._builds[key]

    def test_all_ten_strict_clean_on_ghc914(self) -> None:
        ghc = self._ghc("914")
        if ghc is None:
            self.fail("GHC 9.14 toolchain missing: pinned build required")
        for name in OWNED:
            with self.subTest(ghc="914", module=name):
                ok, log = self._build_file("914", name)
                self.assertTrue(
                    ok, "strict build failed: %s on GHC 9.14:\n%s" % (name, log)
                )

    def test_nine_strict_clean_on_ghc984(self) -> None:
        ghc = self._ghc("984")
        if ghc is None:
            self.fail("GHC 9.8.4 toolchain missing: both GHCs are required")
        for name in OWNED_984:
            with self.subTest(ghc="984", module=name):
                ok, log = self._build_file("984", name)
                self.assertTrue(
                    ok, "strict build failed: %s on GHC 9.8.4:\n%s" % (name, log)
                )

    def test_suite_check_984_refusal_is_non_owned_dependency(self) -> None:
        """PureJvmSuiteCheck is 9.14-pinned: the 9.8.4 refusal must come
        from the non-owned StgToMstg GHC-API dependency, never from the
        owned check file itself."""
        ghc = self._ghc("984")
        if ghc is None:
            self.fail("GHC 9.8.4 toolchain missing: both GHCs are required")
        ok, log = self._build_file("984", "PureJvmSuiteCheck.hs")
        self.assertFalse(ok, "suite check unexpectedly builds on GHC 9.8.4")
        self.assertIn(
            "StgToMstg",
            log,
            "9.8.4 refusal is not attributed to the GHC-API dependency:\n"
            + log[-4000:],
        )
        owned_errors = [
            line
            for line in log.splitlines()
            if "PureJvmSuiteCheck.hs" in line and "error" in line
        ]
        self.assertEqual(
            owned_errors,
            [],
            "owned file itself has 9.8.4 errors:\n" + "\n".join(owned_errors),
        )


class LiveProbes(unittest.TestCase):
    _probes: dict[str, tuple[bool, str, str, int]] = {}

    @classmethod
    def _ghc(cls, tag: str) -> str | None:
        return StrictCompileBoth._ghc(tag)

    @classmethod
    def _build_and_run(cls, tag: str) -> tuple[bool, str, str, int]:
        if tag not in cls._probes:
            ghc = cls._ghc(tag)
            assert ghc is not None
            with tempfile.TemporaryDirectory(
                prefix="w227-06-misc-probe-"
            ) as tmp:
                probe = Path(tmp) / "W227MiscTotalProbe.hs"
                probe.write_text(PROBE_SRC, encoding="utf-8")
                binary = Path(tmp) / "probe"
                proc = _run(
                    [
                        ghc,
                        "--make",
                        *STRICT_FLAGS,
                        *INCLUDES,
                        "-i" + tmp,
                        str(probe),
                        "-outputdir",
                        tmp,
                        "-hidir",
                        tmp,
                        "-odir",
                        tmp,
                        "-o",
                        str(binary),
                    ],
                    _base_env(ghc),
                    timeout=1500,
                )
                if proc.returncode != 0 or not _is_file(str(binary)):
                    cls._probes[tag] = (False, proc.stdout[-4000:], "", -1)
                else:
                    run = _run([str(binary)], _base_env(ghc), timeout=300)
                    cls._probes[tag] = (
                        True,
                        proc.stdout[-2000:],
                        run.stdout,
                        run.returncode,
                    )
        return cls._probes[tag]

    def test_probe_triad_lines_on_ghc914(self) -> None:
        if self._ghc("914") is None:
            self.fail("GHC 9.14 toolchain missing: pinned probe required")
        ok, build_log, output, returncode = self._build_and_run("914")
        self.assertTrue(
            ok, "probe build failed on GHC 9.14:\n" + build_log[-4000:]
        )
        self.assertEqual(
            0, returncode, "probe exited nonzero on GHC 9.14:\n" + output[-4000:]
        )
        self.assertEqual(
            output.splitlines(),
            EXPECTED_LINES,
            "probe + / - / regression output drift on GHC 9.14",
        )

    def test_probe_triad_lines_on_ghc984(self) -> None:
        if self._ghc("984") is None:
            self.fail("GHC 9.8.4 toolchain missing: both GHCs are required")
        ok, build_log, output, returncode = self._build_and_run("984")
        self.assertTrue(
            ok, "probe build failed on GHC 9.8.4:\n" + build_log[-4000:]
        )
        self.assertEqual(
            0, returncode, "probe exited nonzero on GHC 9.8.4:\n" + output[-4000:]
        )
        self.assertEqual(
            output.splitlines(),
            EXPECTED_LINES,
            "probe + / - / regression output drift on GHC 9.8.4",
        )


class ArtifactsClean(unittest.TestCase):
    def test_zero_hi_o_under_native_hs(self) -> None:
        self.assertEqual(_native_artifacts(), set())


if __name__ == "__main__":
    unittest.main()
