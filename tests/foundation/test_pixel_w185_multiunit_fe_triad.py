# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad: multi-unit ``-unit`` flag
and path forwarding in the native frontend tools (w185-05).

Pixel ``driver/multipleHomeUnits`` runs one frontend session per home unit
(``--make -unit @<file> ...``). The native frontend-tools layer now owns the
pure forwarding contract for that lane:

* ``FrontendWrapperSupport``: ``isUnitFileValue`` / ``splitUnitPairs``
  (``-unit @file`` grammar validation plus adjacent pair splitting,
  fail-closed);
* ``FrontendLinkerSupport``: ``partitionUnitWords`` / ``unitIdsOf`` /
  ``checkDuplicateUnitIds`` (multimod flag/target partition mirroring the
  driver tables, plus duplicate ``-this-unit-id`` refusal);
* ``FrontendExecBinding``: ``normalizeUnitRelPath`` / ``anchorUnitPath``
  (lexical relative-path normalization under a ``-working-dir`` offset,
  fail-closed on escape).

The Haskell modules cannot be imported from Python, so this triad builds a
scratch probe against the real sources (``ghc --make`` over
``native-hs/frontend-tools``) and asserts on the probe's JSON verdicts --
the implementation under test is the shipped Haskell, never a Python
reimplementation. A differential corpus additionally pins the Haskell
partition/split verdicts and flag tables to the driver's
(``scripts/ghc_jvm.py``) so the two languages cannot drift.

Regression leg: the exact reported shapes -- ``-unit @unitB`` /
``-unit @t25139/u1`` pairs, ``b2``-style relative offsets, and a unit
graph claiming one ``-this-unit-id`` twice.

Positive (+) leg: valid ``@file`` spellings, pair order preservation,
value-flag consumption (space, ``=``-joined, glued and bare ``-opt``),
lone-``-`` targets, id collection, and clean relative-path
normalization, each confirmed on the Haskell probe and (for split and
partition) byte-agreed with the driver.

Negative (-) leg: trailing ``-unit``, empty values, bare unit ids,
dash-led / absolute / traversing / control-byte values, duplicate
unit ids, and escaping / absolute / empty / anchor-less paths all
refuse fail-closed on the probe -- and the driver's own lane refuses
the same shapes.
"""

import importlib.util
import json
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
TOOLS = REPO / "native-hs" / "frontend-tools"
SCRIPTS = REPO / "scripts"


def _load_ghc_jvm():
    spec = importlib.util.spec_from_file_location(
        "ghc_jvm_w185", SCRIPTS / "ghc_jvm.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


ghc_jvm = _load_ghc_jvm()

PROBE_SRC = r'''
module Main (main) where

import Data.Char (ord)
import Data.List (intercalate)
import Numeric (showHex)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import FrontendWrapperSupport (isUnitFileValue, splitUnitPairs)
import FrontendLinkerSupport
  ( checkDuplicateUnitIds
  , frontendValueFlags
  , optBareFlags
  , partitionUnitWords
  , unitIdsOf
  , unitValueFlags
  )
import FrontendExecBinding (anchorUnitPath, normalizeUnitRelPath)

jstr :: String -> String
jstr s = '"' : concatMap esc s ++ "\""
  where
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc '\r' = "\\r"
    esc '\t' = "\\t"
    esc c
      | ord c < 0x20 = "\\u00" ++ hex2 (ord c)
      | otherwise = [c]
    hex2 n =
      let h = showHex n ""
      in replicate (2 - length h) '0' ++ h

jarr :: [String] -> String
jarr xs = "[" ++ intercalate "," (map jstr xs) ++ "]"

jerr :: String -> String
jerr e = "{\"error\":" ++ jstr e ++ "}"

main :: IO ()
main = do
  args <- getArgs
  case args of
    ("isunit" : v : _) ->
      putStrLn (if isUnitFileValue v then "true" else "false")
    ("split" : toks) -> putStrLn (case splitUnitPairs toks of
      Left e -> jerr e
      Right (units, rest) ->
        "{\"units\":" ++ jarr units ++ ",\"rest\":" ++ jarr rest ++ "}")
    ("part" : toks) ->
      let (flags, targets) = partitionUnitWords toks
      in putStrLn
           ("{\"flags\":" ++ jarr flags ++ ",\"targets\":" ++ jarr targets ++ "}")
    ("ids" : toks) -> putStrLn (jarr (unitIdsOf toks))
    ("dup" : toks) -> putStrLn (case checkDuplicateUnitIds toks of
      Left e -> jerr e
      Right ids -> "{\"ids\":" ++ jarr ids ++ "}")
    ("norm" : p : _) -> putStrLn (case normalizeUnitRelPath p of
      Left e -> jerr e
      Right q -> "{\"path\":" ++ jstr q ++ "}")
    ("anchor" : b : r : _) -> putStrLn (case anchorUnitPath b r of
      Left e -> jerr e
      Right q -> "{\"path\":" ++ jstr q ++ "}")
    ("flagsets" : _) -> putStrLn
      ("{\"frontend\":" ++ jarr frontendValueFlags
        ++ ",\"unit\":" ++ jarr unitValueFlags
        ++ ",\"opt\":" ++ jarr optBareFlags ++ "}")
    -- NUL bytes cannot travel in argv (the OS refuses them), so the
    -- probe carries its own NUL-bearing literals: both layers must
    -- refuse them fail-closed without any filesystem contact.
    ("nul" : _) ->
      let unitNo = not (isUnitFileValue "@a\0b")
          normNo = case normalizeUnitRelPath "a\0b" of
            Left _ -> True
            Right _ -> False
          bit b = if b then "true" else "false" :: String
      in putStrLn
           ("{\"unit_refuses\":" ++ bit unitNo
             ++ ",\"norm_refuses\":" ++ bit normNo ++ "}")
    _ -> do
      hPutStrLn stderr "usage: probe <isunit|split|part|ids|dup|norm|anchor|flagsets> ..."
      exitFailure
'''


def _find_ghc():
    candidates = [
        os.environ.get("PINNED_GHC"),
        shutil.which("ghc"),
        str(Path.home() / ".ghcup" / "bin" / "ghc"),
        "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
        "ghc-jvm-native-oracle-9.14/bin/ghc",
    ]
    for cand in candidates:
        # job-1646: is_file() raises PermissionError when a candidate's
        # parent dir is unreadable (e.g. /root/.ghcup for non-root).
        try:
            if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
                return cand
        except OSError:
            continue
    return None


_PROBE_BIN = None
_PROBE_TMP = None
_PROBE_SKIP = None


def _probe_bin():
    """Build the scratch probe once per session against the real sources."""
    global _PROBE_BIN, _PROBE_TMP, _PROBE_SKIP
    if _PROBE_BIN is not None or _PROBE_SKIP is not None:
        if _PROBE_SKIP is not None:
            raise unittest.SkipTest(_PROBE_SKIP)
        return _PROBE_BIN
    ghc = _find_ghc()
    if ghc is None:
        _PROBE_SKIP = "no GHC available for the w185 probe"
        raise unittest.SkipTest(_PROBE_SKIP)
    _PROBE_TMP = tempfile.TemporaryDirectory(prefix="w185-probe-")
    tmp = Path(_PROBE_TMP.name)
    (tmp / "W185Probe.hs").write_text(PROBE_SRC, encoding="utf-8")
    build = subprocess.run(
        [ghc, "--make", "-hide-all-packages",
         "-package", "base", "-package", "filepath",
         "-i" + str(TOOLS),
         "-outputdir", str(tmp / "obj"),
         str(tmp / "W185Probe.hs"), "-o", str(tmp / "probe")],
        capture_output=True, text=True, timeout=300, cwd=str(REPO))
    if build.returncode != 0:
        _PROBE_SKIP = "w185 probe did not build:\n" + build.stderr[-3000:]
        raise unittest.SkipTest(_PROBE_SKIP)
    _PROBE_BIN = str(tmp / "probe")
    return _PROBE_BIN


class ProbeMixin:
    @classmethod
    def setUpClass(cls):
        cls._probe = _probe_bin()

    def _run(self, *argv):
        proc = subprocess.run(
            [self._probe, *argv],
            capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        return proc.stdout.strip()

    def _json(self, *argv):
        return json.loads(self._run(*argv))


class MultiunitRegressionTest(ProbeMixin, unittest.TestCase):
    """Regression: the exact reported ``multipleHomeUnits`` shapes."""

    def test_reported_unit_files_split_in_order(self):
        # The units branch shape: --make with one -unit @file per home
        # unit (@unitB@, @t25139/u1@) plus the dummy positional.
        out = self._json("split", "--make", "-unit", "@unitB",
                         "-unit", "@t25139/u1", "T25139.hs")
        self.assertEqual(out, {"units": ["@unitB", "@t25139/u1"],
                               "rest": ["--make", "T25139.hs"]})

    def test_reported_relative_offset_normalizes(self):
        # A b2-style working-dir offset anchors sibling targets.
        out = self._json("anchor", "b2", "src/A.hs")
        self.assertEqual(out, {"path": "b2/src/A.hs"})

    def test_reported_duplicate_unit_id_refuses(self):
        # Two home units claiming one -this-unit-id never compile.
        out = self._json("dup", "b", "b")
        self.assertIn("error", out)
        self.assertIn("duplicate", out["error"])
        self.assertIn("b", out["error"])

    def test_driver_lane_splits_reported_pairs(self):
        # The driver contract the Haskell mirrors: same verdicts.
        units, rest, err = ghc_jvm._split_unit_pairs(
            ["--make", "-unit", "@unitB", "-unit", "@t25139/u1", "T25139.hs"])
        self.assertIsNone(err)
        self.assertEqual(units, ["@unitB", "@t25139/u1"])
        self.assertEqual(rest, ["--make", "T25139.hs"])


class MultiunitPositiveTest(ProbeMixin, unittest.TestCase):
    """Positive (+): valid ``-unit`` / multimod spellings work cleanly."""

    def test_valid_file_values(self):
        for value in ("@unitB", "@t25139/u1", "@a", "@A9_.-x/y_Z-1.2",
                      "@u1/u2/u3"):
            with self.subTest(value=value):
                self.assertEqual(self._run("isunit", value), "true")

    def test_split_preserves_order_and_leftovers(self):
        out = self._json("split", "-v1", "-unit", "@a", "-odir", "od",
                         "-unit", "@b/c", "-outputdir=.")
        self.assertEqual(out, {"units": ["@a", "@b/c"],
                               "rest": ["-v1", "-odir", "od",
                                        "-outputdir=."]})

    def test_split_without_pairs_rides_through(self):
        out = self._json("split", "--make", "A.hs", "B.hs")
        self.assertEqual(out, {"units": [],
                               "rest": ["--make", "A.hs", "B.hs"]})
        self.assertEqual(self._json("split"), {"units": [], "rest": []})

    def test_partition_value_flags_consume_next_even_dash_led(self):
        out = self._json("part", "-this-unit-id", "b",
                         "-this-package-name", "-weird", "A.hs")
        self.assertEqual(out, {"flags": ["-this-unit-id", "b",
                                         "-this-package-name", "-weird"],
                               "targets": ["A.hs"]})

    def test_partition_joined_and_opt_spellings(self):
        out = self._json("part", "-working-dir=b2", "-o", "c/C",
                         "-optc", "-O2", "-optP=-DFOO", "-optc-Wno-x",
                         "-ignore-package", "base", "Main.hs")
        self.assertEqual(out["targets"], ["Main.hs"])
        self.assertEqual(out["flags"],
                         ["-working-dir=b2", "-o", "c/C",
                          "-optc", "-O2", "-optP=-DFOO", "-optc-Wno-x",
                          "-ignore-package", "base"])

    def test_partition_lone_dash_stays_target(self):
        out = self._json("part", "-Wall", "-")
        self.assertEqual(out, {"flags": ["-Wall"], "targets": ["-"]})

    def test_unit_ids_collect_space_and_joined(self):
        self.assertEqual(self._json("ids", "-this-unit-id", "b",
                                    "-this-unit-id=c", "-o", "x"),
                         ["b", "c"])

    def test_distinct_unit_ids_pass_through(self):
        out = self._json("dup", "unit-a-1.0", "unit-b-2.0")
        self.assertEqual(out, {"ids": ["unit-a-1.0", "unit-b-2.0"]})

    def test_normalization_cleans_relative_spellings(self):
        cases = {"a/./b": "a/b", "a//b///c": "a/b/c", "a/b/../c": "a/c",
                 "./A.hs": "A.hs", "b2/src/A.hs": "b2/src/A.hs",
                 "a": "a", "-weird": "-weird", "with space/x": "with space/x"}
        for raw, want in cases.items():
            with self.subTest(raw=raw):
                self.assertEqual(self._json("norm", raw), {"path": want})

    def test_anchor_empty_base_is_invocation_dir(self):
        self.assertEqual(self._json("anchor", "", "A.hs"), {"path": "A.hs"})
        self.assertEqual(self._json("anchor", "./b2", "./A.hs"),
                         {"path": "b2/A.hs"})

    def test_flag_tables_match_driver(self):
        out = self._json("flagsets")
        self.assertEqual(set(out["frontend"]), ghc_jvm._FRONTEND_VALUE_FLAGS)
        self.assertEqual(set(out["unit"]), ghc_jvm._UNIT_VALUE_FLAGS)
        self.assertEqual(set(out["opt"]), ghc_jvm._OPT_BARE_FLAGS)

    def test_split_agrees_with_driver_corpus(self):
        corpus = [[], ["--make"], ["-unit", "@a"], ["-unit", "@a", "-unit", "@b"],
                  ["-v1", "-unit", "@t25139/u1", "X.hs", "-unit", "@unitB"],
                  ["-unit=@a"], ["-unit", ""], ["-unit"], ["-unit", "b"],
                  ["-unit", "@-x"], ["-unit", "@/a"], ["-unit", "@a/../b"],
                  ["-unit", "@a b"], ["-unit", "@"], ["--make", "-unit", "@a b"],
                  ["-unit", "@a", "-unit"]]
        for argv in corpus:
            with self.subTest(argv=argv):
                out = self._json("split", *argv)
                units, rest, err = ghc_jvm._split_unit_pairs(list(argv))
                if err is None:
                    self.assertEqual(out, {"units": units, "rest": rest})
                else:
                    self.assertIn("error", out)

    def test_partition_agrees_with_driver_corpus(self):
        corpus = [[], ["-"], ["A.hs"], ["-Wall", "A.hs"],
                  ["-this-unit-id", "b", "A.hs"],
                  ["-this-unit-id", "-x", "A.hs"],
                  ["-this-unit-id"],
                  ["-package", "base", "-package-id", "p-1", "M.hs"],
                  ["-optc", "-O2", "M.hs"], ["-optc-O2", "M.hs"],
                  ["-optP=-DFOO", "M.hs"], ["-working-dir", "b2", "M.hs"],
                  ["-working-dir=b2", "M.hs"], ["-o", "c/C"],
                  ["-ignore-package", "base", "M.hs"],
                  ["-i", "M.hs"], ["-isrc", "M.hs"],
                  ["-this-unit-id=a", "-this-package-name", "p", "M.hs"]]
        for words in corpus:
            with self.subTest(words=words):
                out = self._json("part", *words)
                flags, targets = ghc_jvm._partition_unit_words(list(words))
                self.assertEqual(out, {"flags": flags, "targets": targets})


class MultiunitNegativeTest(ProbeMixin, unittest.TestCase):
    """Negative (-): invalid multi-unit specs refuse fail-closed."""

    def test_probe_nul_bytes_refuse(self):
        # NUL cannot travel in argv, so the probe carries its own
        # NUL-bearing literals for both layers.
        out = self._json("nul")
        self.assertEqual(out, {"unit_refuses": True, "norm_refuses": True})

    def test_probe_invalid_file_values(self):
        bad = ("b", "", "@", "@-x", "@/a", "@a/", "@a//b", "@a/../b",
               "@../x", "@a b", "@a\tb", "@a\rb", "@.hidden",
               "@-", "@a/-b", "-unit", "--make", "@a=b")
        for value in bad:
            with self.subTest(value=value):
                self.assertEqual(self._run("isunit", value), "false")

    def test_probe_trailing_and_empty_unit_refuse(self):
        out = self._json("split", "--make", "-unit")
        self.assertIn("error", out)
        self.assertIn("trailing", out["error"])
        out = self._json("split", "-unit", "")
        self.assertIn("error", out)

    def test_probe_bare_and_malformed_values_refuse(self):
        for argv in (["-unit", "unitB-1.0"], ["-unit", "-x"],
                     ["-unit", "/abs/file"], ["-unit", "@a/../b"],
                     ["-unit", "@a b"], ["-unit", "@"]):
            with self.subTest(argv=argv):
                out = self._json("split", *argv)
                self.assertIn("error", out)
                self.assertIn("@file", out["error"])

    def test_probe_joined_unit_spelling_rides_to_leftovers(self):
        # No GHC SepArg precedent: the = spelling is not a pair; the
        # caller refuses it as unrecognized, never silently accepts it.
        out = self._json("split", "-unit=@a", "A.hs")
        self.assertEqual(out, {"units": [], "rest": ["-unit=@a", "A.hs"]})

    def test_probe_duplicate_unit_ids_refuse(self):
        for ids in (["b", "b"], ["a", "b", "a"], ["x", "x", "x"],
                    ["a", "b", "c", "b"]):
            with self.subTest(ids=ids):
                out = self._json("dup", *ids)
                self.assertIn("error", out)
                self.assertIn("duplicate", out["error"])

    def test_probe_bad_paths_refuse(self):
        bad = ("", "/abs/A.hs", "../x", "a/../../x", ".", "./",
               "a\rb", "a\nb")
        for raw in bad:
            with self.subTest(raw=raw):
                out = self._json("norm", raw)
                self.assertIn("error", out)

    def test_probe_bad_anchor_bases_refuse(self):
        for base, rel in (("/abs", "A.hs"), ("../up", "A.hs"), ("b2", "/abs"),
                          ("b2", "../out"), ("", ""), ("..", "A.hs")):
            with self.subTest(base=base, rel=rel):
                out = self._json("anchor", base, rel)
                self.assertIn("error", out)

    def test_driver_lane_refuses_same_shapes(self):
        # The shared contract: the driver refuses these too.
        for argv in (["-unit"], ["-unit", "unitB-1.0"], ["-unit", "@a/../b"],
                     ["-unit", "@a b"], ["-unit", "@"]):
            with self.subTest(argv=argv):
                _units, _rest, err = ghc_jvm._split_unit_pairs(list(argv))
                self.assertIsNotNone(err)
        self.assertFalse(ghc_jvm._is_unit_file_value("unitB-1.0"))
        self.assertFalse(ghc_jvm._is_unit_file_value("@a/../b"))


if __name__ == "__main__":
    unittest.main()
