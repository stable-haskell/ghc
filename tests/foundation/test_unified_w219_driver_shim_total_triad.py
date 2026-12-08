#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for w219 driver-shim totality (Goal 0037 / INV-QUAL-004).

Slice: GHC 9.8.4-vs-9.14 totality audit of three owned driver modules:

* ``native-hs/driver/stage2-shims/Data/ByteString.hs``: the ``foldl'``
  entry in the ``Prelude`` hiding list is a ``-Wdodgy-imports`` error on
  GHC 9.8.4 (whose ``Prelude`` does not export ``foldl'``) but mandatory
  on GHC 9.14 (whose ``Prelude`` does, else the ``foldl'`` export is
  ambiguous). The fix conditions the entry on
  ``__GLASGOW_HASKELL__ >= 910`` (base-4.20/GHC 9.10 first exports
  ``Prelude.foldl'``) behind ``Note [Prelude.foldl' across GHC
  versions]``, keeping the exported ``head``/``tail``/``foldl'`` API
  signatures byte-exact. Every other ``head``/``tail`` occurrence is the
  module's own total API (empty input raises ``error``, never a partial
  pattern); no ``last``, ``init``, ``fromJust``, bare ``read`` or ``!!``
  remains.
* ``native-hs/driver/CliHelpAndCompletions.hs``: no partial ``head``,
  ``tail``, ``last``, ``init`` or ``fromJust`` (the only ``last``-shaped
  code is the total ``lastWord`` fold, the only ``foldl'`` is the
  qualified ``Data.List.foldl'`` import plus qualified uses);
  ``levenshtein``, ``trimTopic``, ``completeExtensionPath`` and
  ``completeContext`` stay total on empty inputs.
* ``native-hs/driver/PureJvmWorkloadCorpus.hs``: no partial ``tail`` or
  ``last`` in code (remaining matches are ``tail-sum``/``last-diff``
  prose inside comments and string literals); selection goes through
  the total strict ``workloadMap``/``lookupWorkload``.

INV-QUAL-007 triad mapping:

* regression: the pre-fix hiding list fails strict-clean compilation on
  GHC 9.8.4 (``Module 'Prelude' does not export 'foldl'''``); the test
  materializes that defective variant and proves 9.8.4 rejects it while
  the fixed sources build strict-clean on both toolchains.
* positive (+): ByteString pack/unpack/head/tail/append/concat/
  intercalate/take/drop/splitAt/prefix/suffix/infix/foldl' goldens, CLI
  usage/levenshtein/completion/suggestion goldens, corpus fib/tak
  selectors and ``nubOrd`` goldens.
* negative (-): ``head``/``tail`` on empty and out-of-bounds ``index``
  raise catchable errors, unknown flags suggest nothing, dotless
  filenames and value-flag contexts complete to nothing, unknown help
  topics refuse with a message, and unknown workload selectors yield
  ``Nothing`` -- all with exit code 0, no exception escapes.
"""

from __future__ import annotations

import glob as _glob
import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

BS = ROOT / "native-hs" / "driver" / "stage2-shims" / "Data" / "ByteString.hs"
CLI = ROOT / "native-hs" / "driver" / "CliHelpAndCompletions.hs"
CORPUS = ROOT / "native-hs" / "driver" / "PureJvmWorkloadCorpus.hs"

SLICE_FILES = (BS, CLI, CORPUS)

STRICT_FLAGS = (
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
)

PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)


def _numeric_version(path: str) -> str | None:
    try:
        proc = subprocess.run(
            [path, "--numeric-version"],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            timeout=60,
        )
    except (OSError, subprocess.SubprocessError):
        return None
    if proc.returncode != 0:
        return None
    return proc.stdout.decode().strip()


def _first_with_prefix(cands: list[str | None], prefix: str) -> str | None:
    for cand in cands:
        if not cand:
            continue
        # job-1646: is_file() raises PermissionError when a candidate's
        # parent dir is unreadable (ghcup candidates); fail closed.
        try:
            if Path(cand).is_file() and os.access(cand, os.X_OK):
                ver = _numeric_version(cand)
                if ver is not None and ver.startswith(prefix):
                    return cand
        except OSError:
            continue
    return None


def _ghc984() -> str | None:
    return _first_with_prefix(
        [
            os.environ.get("GHC984"),
            shutil.which("ghc-9.8.4"),
            str(Path.home() / ".ghcup" / "bin" / "ghc-9.8.4"),
            shutil.which("ghc"),
        ],
        "9.8",
    )


def _ghc914() -> str | None:
    return _first_with_prefix(
        [
            os.environ.get("PINNED_GHC"),
            PINNED_GHC_DEFAULT,
            shutil.which("ghc-9.14"),
            str(Path.home() / ".ghcup" / "bin" / "ghc-9.14"),
            *_glob.glob("/nix/store/*ghc-jvm-native-oracle-*/bin/ghc"),
            shutil.which("ghc"),
        ],
        "9.14",
    )


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


# Partial Prelude uses (head/tail/last/init/fromJust, bare read, !!).
PARTIAL = re.compile(
    r"(?<![\w'.])(?:head|tail|last|init|fromJust)\b"
    r"|(?<![\w'.])read\b"
    r"|!!"
)

# Bare (unqualified) strict left folds; the only legitimate bare
# occurrences are ByteString's own API definition/export lines.
BARE_FOLDL = re.compile(r"(?<![\w'.])foldl'?")

# ByteString lines allowed to mention its own head/tail/foldl' API:
# export entries, hiding entries, signatures, defining equations.
BS_API_LINE = re.compile(
    r"^\s*,\s*(head|tail|foldl')\s*$"
    r"|^(head|tail|foldl')\s*::"
    r"|^(head|tail)\s+bs\b"
    r"|^tail\s*\(PS\b"
    r"|^foldl'\s+f\b"
)


PROBE_BS_HS = r"""module Main (main) where

import qualified Control.Exception as E
import qualified Data.ByteString as BS
import Data.Word (Word8)

check :: String -> Bool -> IO ()
check name True = putStrLn (name ++ "=OK")
check name False = putStrLn (name ++ "=MISMATCH")

isErr :: IO a -> IO Bool
isErr act = (act >>= E.evaluate >> return False) `E.catch` handler
  where
    handler :: E.SomeException -> IO Bool
    handler _ = return True

w8s :: [Word8]
w8s = [1, 2, 3]

main :: IO ()
main = do
  check "pack-unpack" (BS.unpack (BS.pack w8s) == w8s)
  check "length" (BS.length (BS.pack w8s) == 3)
  check "index" (BS.index (BS.pack [5, 6, 7]) 1 == 6)
  check "head" (BS.head (BS.pack [7, 8]) == 7)
  check "tail" (BS.unpack (BS.tail (BS.pack [7, 8, 9])) == [8, 9])
  check "singleton" (BS.unpack (BS.singleton 9) == [9])
  check "snoc" (BS.unpack (BS.snoc (BS.pack [1, 2]) 3) == [1, 2, 3])
  check "append" (BS.unpack (BS.append (BS.pack [1]) (BS.pack [2, 3])) == [1, 2, 3])
  check "concat" (BS.unpack (BS.concat [BS.pack [1], BS.pack [2, 3]]) == [1, 2, 3])
  check "intercalate"
    (BS.unpack (BS.intercalate (BS.pack [0]) [BS.pack [1], BS.pack [2]]) == [1, 0, 2])
  check "take-drop"
    (BS.unpack (BS.take 2 (BS.pack w8s)) == [1, 2]
      && BS.unpack (BS.drop 2 (BS.pack w8s)) == [3])
  check "splitAt"
    (let (a, b) = BS.splitAt 1 (BS.pack w8s)
     in BS.unpack a == [1] && BS.unpack b == [2, 3])
  check "prefix" (BS.isPrefixOf (BS.pack [1, 2]) (BS.pack w8s))
  check "suffix" (BS.isSuffixOf (BS.pack [2, 3]) (BS.pack w8s))
  check "infix"
    (BS.isInfixOf (BS.pack [2]) (BS.pack w8s)
      && not (BS.isInfixOf (BS.pack [9]) (BS.pack w8s)))
  check "foldl'"
    (BS.foldl' (\acc w -> acc + fromIntegral w) (0 :: Int) (BS.pack w8s) == 6)
  check "empty-null" (BS.null BS.empty && BS.length BS.empty == 0)
  check "eq-ord" (BS.pack [1] == BS.pack [1] && BS.pack [1] < BS.pack [2])
  check "head-empty" =<< isErr (return (BS.head BS.empty))
  check "tail-empty" =<< isErr (return (BS.tail BS.empty))
  check "index-neg" =<< isErr (return (BS.index (BS.pack [1]) (-1)))
  check "index-past" =<< isErr (return (BS.index (BS.pack [1]) 1))
"""

EXPECTED_BS_LINES = [
    "pack-unpack=OK",
    "length=OK",
    "index=OK",
    "head=OK",
    "tail=OK",
    "singleton=OK",
    "snoc=OK",
    "append=OK",
    "concat=OK",
    "intercalate=OK",
    "take-drop=OK",
    "splitAt=OK",
    "prefix=OK",
    "suffix=OK",
    "infix=OK",
    "foldl'=OK",
    "empty-null=OK",
    "eq-ord=OK",
    "head-empty=OK",
    "tail-empty=OK",
    "index-neg=OK",
    "index-past=OK",
]

PROBE_CLI_HS = r"""module Main (main) where

import CliHelpAndCompletions
import Data.List (isInfixOf, isPrefixOf)

check :: String -> Bool -> IO ()
check name True = putStrLn (name ++ "=OK")
check name False = putStrLn (name ++ "=MISMATCH")

main :: IO ()
main = do
  check "usage-jvm" ("usage:" `isPrefixOf` renderDefaultHelp DriverJvm "prog" False)
  check "usage-unified" ("usage:" `isPrefixOf` renderDefaultHelp DriverUnified "prog" False)
  check "levenshtein" (levenshtein "kitten" "sitting" == 3)
  check "levenshtein-empty" (levenshtein "" "abc" == 3 && levenshtein "" "" == 0)
  check "complete-X" ("-XOverloadedStrings" `elem` completeWord DriverUnified "-XOverloaded")
  check "complete-ext"
    (completeWord DriverUnified "Main.j" == ["Main.jstg", "Main.jstg.json", "Main.jar", "Main.java"])
  check "suggest-close" (suggestUnknownFlag DriverUnified "--deamon" /= "")
  check "topic-all" ("all topics" `isInfixOf` renderTopicHelp DriverJvm "prog" False "all")
  check "help-escape"
    (helpEscape (Just "daemon") == "__help:daemon"
      && parseHelpEscape "__help:daemon" == Just (Just "daemon")
      && helpEscape Nothing == "__help__")
  check "separate-topic" (separateHelpTopic ["daemon"] == Just "daemon")
  check "classify"
    (classifyCompletion ["--completions", "bash"] == Just (CompletionsFor "bash", 2))
  check "completion-escape"
    (parseCompletionEscape (completionEscape (CompleteWord "x")) == Just (CompleteWord "x"))
  check "completion-error"
    (completionError (CompletionsFor "bash") == Nothing
      && completionError (CompletionsFor "zsh2") /= Nothing)
  check "suggest-bogus" (suggestUnknownFlag DriverUnified "--bogus" == "")
  check "complete-nodot" (completeWord DriverUnified "Main" == [])
  check "complete-empty" (completeWord DriverUnified "" == [])
  check "complete-value" (completeContext DriverUnified ["--socket"] "" == [])
  check "unknown-topic"
    ("unknown help topic 'zzz-nope'" `isInfixOf` renderTopicHelp DriverUnified "prog" False "zzz-nope")
  check "classify-empty" (classifyCompletion [] == Nothing)
  check "parse-nonhelp" (parseHelpEscape "hello" == Nothing)
"""

EXPECTED_CLI_LINES = [
    "usage-jvm=OK",
    "usage-unified=OK",
    "levenshtein=OK",
    "levenshtein-empty=OK",
    "complete-X=OK",
    "complete-ext=OK",
    "suggest-close=OK",
    "topic-all=OK",
    "help-escape=OK",
    "separate-topic=OK",
    "classify=OK",
    "completion-escape=OK",
    "completion-error=OK",
    "suggest-bogus=OK",
    "complete-nodot=OK",
    "complete-empty=OK",
    "complete-value=OK",
    "unknown-topic=OK",
    "classify-empty=OK",
    "parse-nonhelp=OK",
]

PROBE_CORPUS_HS = r"""module Main (main) where

import PureJvmWorkloadCorpus

check :: String -> Bool -> IO ()
check name True = putStrLn (name ++ "=OK")
check name False = putStrLn (name ++ "=MISMATCH")

expectOf :: String -> String -> Bool
expectOf name want = case lookupWorkload name of
  Just w -> wExpect w == want
  Nothing -> False

main :: IO ()
main = do
  check "fib" (expectOf "fib" "75025\n")
  check "tak" (expectOf "tak" "7\n")
  check "collatz" (expectOf "collatz" "111\n")
  check "names"
    ("fib" `elem` workloadNames
      && "tak" `elem` workloadNames
      && length workloadNames == 63)
  check "map-consistent"
    (all (\w -> lookupWorkload (wName w) == Just w) allWorkloads)
  check "sources-fib" (case lookupWorkload "fib" of
    Just w -> case workloadSources w of
      [(p, _)] -> p == "Main.hs"
      _ -> False
    Nothing -> False)
  check "nubOrd" (nubOrd [1, 2, 1, 3, 2 :: Int] == [1, 2, 3])
  check "nubOrd-empty" (nubOrd ([] :: [Int]) == [])
  check "lookup-missing" (lookupWorkload "no-such-workload" == Nothing)
  check "lookup-empty" (lookupWorkload "" == Nothing)
"""

EXPECTED_CORPUS_LINES = [
    "fib=OK",
    "tak=OK",
    "collatz=OK",
    "names=OK",
    "map-consistent=OK",
    "sources-fib=OK",
    "nubOrd=OK",
    "nubOrd-empty=OK",
    "lookup-missing=OK",
    "lookup-empty=OK",
]


def _include_dirs() -> list[str]:
    return [
        "-i" + str(ROOT / "native-hs" / "driver"),
        "-i" + str(ROOT / "native-hs" / "driver" / "stage2-shims"),
    ]


def _native_artifacts() -> set[str]:
    found = set()
    for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
        for path in (ROOT / "native-hs").rglob("*" + suffix):
            found.add(str(path.relative_to(ROOT)))
    return found


def _compile_one(
    ghc: str, tmp: Path, tag: str, path: Path, extra: list[str] | None = None
) -> None:
    outdir = tmp / ("out-" + tag)
    outdir.mkdir(parents=True, exist_ok=True)
    obj = outdir / "x.o"
    cmd = [
        ghc,
        "-c",
        *STRICT_FLAGS,
        "-outputdir",
        str(outdir),
        *_include_dirs(),
        *(extra or []),
        str(path),
        "-o",
        str(obj),
    ]
    proc = subprocess.run(
        cmd,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=280,
        cwd=str(ROOT),
    )
    if proc.returncode != 0:
        raise AssertionError(
            "strict compile failed (%s with %s):\n%s"
            % (
                path.name,
                Path(ghc).name,
                proc.stderr.decode("utf-8", errors="replace")[-4000:],
            )
        )


def _build_and_run(tmp: Path, ghc: str, name: str, src: str) -> list[str]:
    """Compile a probe ``main`` strict-clean and run it; return stdout lines."""
    probe = tmp / (name + ".hs")
    probe.write_text(src, encoding="utf-8")
    binary = tmp / name
    cmd = [
        ghc,
        "--make",
        "-O1",
        *STRICT_FLAGS,
        "-outputdir",
        str(tmp),
        *_include_dirs(),
        str(probe),
        "-o",
        str(binary),
    ]
    proc = subprocess.run(
        cmd,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=280,
        cwd=str(ROOT),
    )
    if proc.returncode != 0:
        raise AssertionError(
            "probe %s failed to build strict-clean:\n%s"
            % (name, proc.stderr.decode("utf-8", errors="replace")[-4000:])
        )
    run = subprocess.run(
        [str(binary)],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=120,
    )
    if run.returncode != 0:
        raise AssertionError(
            "probe %s exited %d (exception, not a refusal):\n%s"
            % (
                name,
                run.returncode,
                run.stderr.decode("utf-8", errors="replace")[-2000:],
            )
        )
    return run.stdout.decode("utf-8", errors="replace").splitlines()


class SliceFilesPresent(unittest.TestCase):
    def test_owned_paths_exist(self) -> None:
        for path in SLICE_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_module_headers_and_export_lists(self) -> None:
        for path, mod in (
            (BS, "Data.ByteString"),
            (CLI, "CliHelpAndCompletions"),
            (CORPUS, "PureJvmWorkloadCorpus"),
        ):
            text = path.read_text(encoding="utf-8")
            self.assertIn("module " + mod, text, "bad header: " + str(path))
            head, _, _ = text.partition(" where")
            self.assertIn("(", head, "explicit export list required: " + str(path))

    def test_bytestring_api_signatures_pinned(self) -> None:
        text = BS.read_text(encoding="utf-8")
        for sig in (
            "head :: ByteString -> Word8",
            "tail :: ByteString -> ByteString",
            "foldl' :: (a -> Word8 -> a) -> a -> ByteString -> a",
        ):
            self.assertIn(sig, text, "API signature drift: " + sig)

    def test_prelude_foldl_hiding_is_version_guarded(self) -> None:
        text = BS.read_text(encoding="utf-8")
        self.assertIn(
            "Note [Prelude.foldl' across GHC versions]",
            text,
            "version Note missing",
        )
        self.assertIn(
            "See Note [Prelude.foldl' across GHC versions]",
            text,
            "Note xref missing",
        )
        self.assertIn("__GLASGOW_HASKELL__ >= 910", text, "CPP guard missing")
        hiding = text.partition("import Prelude hiding")[2].partition("where")[0]
        self.assertNotIn("MIN_VERSION_base", hiding, "cabal-only macro in bare-ghc shim")


class PartialScan(unittest.TestCase):
    def test_bytestring_only_api_head_tail(self) -> None:
        clean = strip_noise(BS.read_text(encoding="utf-8"))
        # Every head/tail hit must sit on an API line (export, hiding,
        # signature, defining equation); anything else is a partial call.
        leftovers = []
        for lineno, line in enumerate(clean.splitlines(), 1):
            for match in PARTIAL.finditer(line):
                tok = match.group(0)
                if tok in ("head", "tail") and BS_API_LINE.search(line):
                    continue
                leftovers.append("%d: %s" % (lineno, line.strip()))
        self.assertEqual(leftovers, [], "non-API partial in ByteString")

    def test_no_partial_in_cli_and_corpus(self) -> None:
        for path in (CLI, CORPUS):
            clean = strip_noise(path.read_text(encoding="utf-8"))
            self.assertEqual(
                PARTIAL.findall(clean), [], "partial Prelude call in " + path.name
            )

    def test_no_bare_folds_outside_api(self) -> None:
        clean_bs = strip_noise(BS.read_text(encoding="utf-8"))
        for lineno, line in enumerate(clean_bs.splitlines(), 1):
            for _ in BARE_FOLDL.finditer(line):
                self.assertIsNotNone(
                    BS_API_LINE.search(line),
                    "bare fold outside API in ByteString %d: %s" % (lineno, line.strip()),
                )
        for path in (CLI, CORPUS):
            clean = strip_noise(path.read_text(encoding="utf-8"))
            for lineno, line in enumerate(clean.splitlines(), 1):
                for _ in BARE_FOLDL.finditer(line):
                    self.assertIn(
                        "import",
                        line,
                        "bare foldl' outside import in %s %d: %s"
                        % (path.name, lineno, line.strip()),
                    )


class RegressionGuardedHiding(unittest.TestCase):
    """Failing-first proof: the unconditional ``, foldl'`` hiding entry
    (the pre-fix shape) is rejected by GHC 9.8.4 with ``-Werror``."""

    def _defective_source(self) -> str:
        src = BS.read_text(encoding="utf-8")
        guarded = (
            "#if __GLASGOW_HASKELL__ >= 910\n"
            "  -- See Note [Prelude.foldl' across GHC versions].\n"
            "  , foldl'\n"
            "#endif"
        )
        self.assertIn(guarded, src, "guarded hiding block drifted")
        return src.replace(guarded, "  , foldl'")

    def test_defective_hiding_rejected_on_ghc984(self) -> None:
        ghc = _ghc984()
        if ghc is None:
            self.fail("GHC 9.8.4 toolchain missing: cannot prove the regression")
        import tempfile

        with tempfile.TemporaryDirectory(prefix="w219-regression-") as tmp:
            target = Path(tmp) / "Data" / "ByteString.hs"
            target.parent.mkdir(parents=True, exist_ok=True)
            target.write_text(self._defective_source(), encoding="utf-8")
            outdir = Path(tmp) / "out"
            outdir.mkdir(parents=True, exist_ok=True)
            proc = subprocess.run(
                [
                    ghc,
                    "-c",
                    *STRICT_FLAGS,
                    "-outputdir",
                    str(outdir),
                    "-i" + str(target.parent.parent),
                    str(target),
                    "-o",
                    str(outdir / "x.o"),
                ],
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                timeout=280,
                cwd=str(ROOT),
            )
            self.assertNotEqual(
                proc.returncode, 0, "defective hiding unexpectedly builds on 9.8.4"
            )
            self.assertIn(
                "does not export",
                proc.stderr.decode("utf-8", errors="replace"),
                "rejection is not the dodgy-import failure",
            )


class StrictCompileBoth(unittest.TestCase):
    def _check(self, ghc: str | None, want: str, tag: str) -> None:
        if ghc is None:
            self.fail("%s toolchain missing: both GHCs are required" % want)
        assert ghc is not None
        import tempfile

        with tempfile.TemporaryDirectory(prefix="w219-strict-%s-" % tag) as tmp:
            for name, path in (("BS", BS), ("CLI", CLI), ("CORPUS", CORPUS)):
                _compile_one(ghc, Path(tmp), "%s-%s" % (tag, name), path)

    def test_all_three_strict_clean_on_ghc984(self) -> None:
        self._check(_ghc984(), "GHC 9.8.4", "984")

    def test_all_three_strict_clean_on_ghc914(self) -> None:
        self._check(_ghc914(), "GHC 9.14", "914")


class LiveProbes(unittest.TestCase):
    def _probe_ghc(self) -> str:
        ghc = _ghc914() or _ghc984()
        if ghc is None:
            raise unittest.SkipTest("no GHC toolchain available for probes")
        return ghc

    def _run_probe(self, name: str, src: str, expected: list[str]) -> None:
        import tempfile

        with tempfile.TemporaryDirectory(prefix="w219-probe-") as tmp:
            lines = _build_and_run(Path(tmp), self._probe_ghc(), name, src)
        self.assertEqual(lines, expected, "probe %s output drift" % name)

    def test_bytestring_goldens_and_refusals(self) -> None:
        self._run_probe("ProbeBs", PROBE_BS_HS, EXPECTED_BS_LINES)

    def test_cli_goldens_and_refusals(self) -> None:
        self._run_probe("ProbeCli", PROBE_CLI_HS, EXPECTED_CLI_LINES)

    def test_corpus_goldens_and_refusals(self) -> None:
        self._run_probe("ProbeCorpus", PROBE_CORPUS_HS, EXPECTED_CORPUS_LINES)


class ArtifactsClean(unittest.TestCase):
    def test_zero_hi_o_under_native_hs(self) -> None:
        self.assertEqual(_native_artifacts(), set())


if __name__ == "__main__":
    unittest.main()
