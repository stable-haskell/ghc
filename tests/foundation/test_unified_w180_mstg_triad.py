# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the unified MSTG shared core (Wave 180 Slot 12).

Folds the ``native-hs/mstg/`` portion of the WIP classfile-edge patch
(``StgToMstg.hs`` total key rendering, ``StgMultiTargetDriver.hs``
last-wins flag resolution) and pins it end to end: a small compiled
harness exercises the real ``StgToMstg``/``MstgLint`` code, built with
the repository strict flags (``-Wall -Werror -Wcompat
-Wincomplete-uni-patterns -Wincomplete-record-updates -Widentities
-Wredundant-constraints``, ``-j4``).

Regression: ``renderK`` used to call the partial ``error`` on a key
number outside ``[0, 2^31)`` and on duplicate object keys, aborting the
whole translation with ``MSTG key: ...``; the driver resolved
``-link``/``-no-link`` and ``-O<n>`` with partial ``last``. Both are
now total: ``renderKChecked`` returns ``Left`` with the diagnostic,
``renderK`` maps ``Left`` to a ``!invalid-key: ...`` marker, and the
driver resolves by matching on ``reverse`` with an explicit empty arm.

Positive (+): valid boundary and production-shaped inputs render
byte-identically (``0``/``2^31-1`` bounds, string escapes, control-char
``\\u00xx`` encoding, sorted object keys, nested arrays/objects,
production identity-key shape); markers never collide with a valid
render; distinct defects stay distinct; a clean module lints clean
under ``-dmstg-lint`` (``lintModule == Right ()``).

Negative (-): out-of-range numbers (``-1``, ``2^31``, larger),
duplicate keys, and defects nested inside arrays/objects all fail
closed as ``Left`` values (never an exception, never a crash);
duplicate top-level binders, unbound variables, and negative
``ChargeBytes`` are refused by ``MstgLint``; the driver sources carry
no partial ``last``/``(!!)`` on the resolved sites.
"""

from __future__ import annotations

import hashlib
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs" / "mstg"
JSTG = ROOT / "native-hs" / "jstg"
DRIVER = MSTG / "StgMultiTargetDriver.hs"
STGTOMSTG = MSTG / "StgToMstg.hs"

PINNED_GHC = os.environ.get("PINNED_GHC", "ghc")

HARNESS_MAIN = r"""
-- SPDX-License-Identifier: Apache-2.0
module Main (main) where

import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)

import MstgAst
import MstgLint (LintError (..), lintModule)
import StgToMstg (K (..), renderK, renderKChecked)

emitK :: K -> IO ()
emitK k = case renderKChecked k of
  Right s -> putStrLn ("RIGHT " ++ s)
  Left msg -> putStrLn ("LEFT " ++ msg)

emitMarker :: K -> IO ()
emitMarker k = putStrLn ("MARKER " ++ renderK k)

globalBinder :: String -> Integer -> MstgBinder
globalBinder name ord =
  MstgBinder (MstgIdent (Just "test-unit") (Just "TestMod") "v" name Nothing (Just ord)) [] Nothing

litZero :: MstgExpr
litZero = MLit (NumberLit "0" "0")

mkModule :: [MstgItem] -> MstgModule
mkModule items =
  MstgModule "test-unit" "TestMod" "jvm25" "3.0" [] [] [] [] [] items

cleanModule :: MstgModule
cleanModule =
  mkModule [MBindGroup False [MstgBind (globalBinder "f" 0) (MThunk litZero)]]

dupeModule :: MstgModule
dupeModule =
  mkModule
    [MBindGroup False [MstgBind (globalBinder "f" 0) (MThunk litZero)]
    , MBindGroup False [MstgBind (globalBinder "f" 0) (MThunk litZero)]
    ]

unboundModule :: MstgModule
unboundModule =
  mkModule
    [MBindGroup False
        [MstgBind (globalBinder "f" 0)
            (MThunk (MVar (MstgIdent Nothing Nothing "v" "g" Nothing (Just 1))))
        ]
    ]

negChargeModule :: MstgModule
negChargeModule =
  mkModule
    [MBindGroup False [MstgBind (globalBinder "f" 0) (MThunk (MChargeBytes (-1) litZero))]]

emitLint :: MstgModule -> IO ()
emitLint mm = case lintModule mm of
  Right () -> putStrLn "CLEAN"
  Left (err : _) -> putStrLn ("REFUSED " ++ lintMessage err)
  Left [] -> putStrLn "REFUSED (empty detail)"

usage :: IO a
usage = do
  hPutStrLn stderr "usage: k-num INT | k-str S | k-bool B | nested-ok | nested-bad | obj-dupe | obj-unsorted | obj-bad-val | marker-num INT | marker-dupe | lint-clean | lint-dupe | lint-unbound | lint-neg-charge"
  exitWith (ExitFailure 2)

badArg :: IO a
badArg = do
  hPutStrLn stderr "bad argument"
  exitWith (ExitFailure 2)

wantNum :: String -> IO Int
wantNum s = case (readMaybe s :: Maybe Int) of
  Just n -> pure n
  Nothing -> badArg

wantBool :: String -> IO Bool
wantBool s = case s of
  "true" -> pure True
  "false" -> pure False
  _ -> badArg

nestedOk :: K
nestedOk = KArr [KNum 1, KObj [("b", KBool True), ("a", KStr "x")]]

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["k-num", s] -> wantNum s >>= emitK . KNum
    ["k-str", s] -> emitK (KStr s)
    ["k-bool", s] -> wantBool s >>= emitK . KBool
    ["nested-ok"] -> emitK nestedOk
    ["nested-bad"] -> emitK (KArr [KNum 1, KNum (-5)])
    ["obj-dupe"] -> emitK (KObj [("a", KNum 1), ("a", KNum 2)])
    ["obj-unsorted"] -> emitK (KObj [("b", KNum 2), ("a", KNum 1)])
    ["obj-bad-val"] -> emitK (KObj [("ok", KNum 1), ("bad", KNum 2147483648)])
    ["marker-num", s] -> wantNum s >>= emitMarker . KNum
    ["marker-dupe"] -> emitMarker (KObj [("a", KNum 1), ("a", KNum 2)])
    ["lint-clean"] -> emitLint cleanModule
    ["lint-dupe"] -> emitLint dupeModule
    ["lint-unbound"] -> emitLint unboundModule
    ["lint-neg-charge"] -> emitLint negChargeModule
    _ -> usage
"""


def _fingerprint() -> str:
    """Source hash keying the cached harness binary to the inputs."""
    probe = hashlib.sha256()
    for path in (
        STGTOMSTG,
        DRIVER,
        MSTG / "MstgAst.hs",
        MSTG / "MstgLint.hs",
        MSTG / "MstgCodec.hs",
        MSTG / "MstgTotal.hs",
        JSTG / "Jstg" / "Json.hs",
    ):
        probe.update(path.read_bytes())
    probe.update(HARNESS_MAIN.encode("utf-8"))
    return probe.hexdigest()[:16]


def _run(argv, cwd, timeout=300):
    return subprocess.run(
        argv, cwd=str(cwd), capture_output=True, text=True, timeout=timeout)


class _BinaryCache:
    """Build the harness binary once per source fingerprint."""

    harness = None

    @classmethod
    def ensure(cls):
        if cls.harness is not None:
            return
        cache = (Path(tempfile.gettempdir()) / "w180-mstg-triad"
                 / _fingerprint())
        harness_bin = cache / "bin" / "mstg-key-harness"
        if not harness_bin.is_file():
            shutil.rmtree(cache, ignore_errors=True)
            (cache / "obj").mkdir(parents=True)
            (cache / "bin").mkdir(parents=True)
            (cache / "src").mkdir(parents=True)
            (cache / "src" / "Main.hs").write_text(
                HARNESS_MAIN, encoding="utf-8")
            proc = _run(
                [PINNED_GHC, "--make", "-j4", "-O1",
                 "-Wall", "-Werror", "-Wcompat",
                 "-Wincomplete-uni-patterns",
                 "-Wincomplete-record-updates", "-Widentities",
                 "-Wredundant-constraints",
                 "-threaded", "-rtsopts", "-hide-all-packages",
                 "-package", "base", "-package", "bytestring",
                 "-package", "containers",
                 "-package", "ghc", "-package", "ghc-boot",
                 "-i" + str(MSTG), "-i" + str(JSTG),
                 "-main-is", "Main",
                 str(cache / "src" / "Main.hs"),
                 "-outputdir", str(cache / "obj"),
                 "-o", str(harness_bin)],
                cwd=ROOT, timeout=900)
            assert proc.returncode == 0, (
                "harness build failed (strict -Wall -Werror):\n"
                + proc.stderr[-4000:])
        cls.harness = harness_bin


def setUpModule():
    _BinaryCache.ensure()


def _harness(*args: str):
    """Run the harness; return (returncode, stdout, stderr)."""
    proc = _run([str(_BinaryCache.harness), *args], cwd=ROOT)
    return proc.returncode, proc.stdout.strip(), proc.stderr


class KeyRegression(unittest.TestCase):
    """Regression: the exact pre-fix partial crashes are now values."""

    def test_out_of_range_is_left_not_crash(self) -> None:
        """Pre-fix: KNum (-1) died with 'error: MSTG key: ...'."""
        code, out, _ = _harness("k-num", "-1")
        self.assertEqual(code, 0)
        self.assertTrue(out.startswith("LEFT number out of range: "),
                        out)

    def test_large_out_of_range_is_left(self) -> None:
        """Pre-fix: KNum 2^31 died with 'error: MSTG key: ...'."""
        code, out, _ = _harness("k-num", "2147483648")
        self.assertEqual(code, 0)
        self.assertEqual(out, "LEFT number out of range: 2147483648")

    def test_duplicate_key_is_left_not_crash(self) -> None:
        """Pre-fix: duplicate object keys died with 'error: ...'."""
        code, out, _ = _harness("obj-dupe")
        self.assertEqual(code, 0)
        self.assertEqual(out, 'LEFT duplicate key in ["a","a"]')

    def test_marker_prefix_is_invalid_key(self) -> None:
        """Pre-fix: renderK of a bad key crashed; now a marker."""
        code, out, _ = _harness("marker-num", "-1")
        self.assertEqual(code, 0)
        self.assertTrue(out.startswith("MARKER !invalid-key: "), out)

    def test_driver_last_wins_folded(self) -> None:
        """The driver WIP fold is present: reverse-match, no partial."""
        src = DRIVER.read_text(encoding="utf-8")
        self.assertIn("case reverse linkFlags of", src)
        self.assertIn('("-no-link" : _) -> pure ()', src)
        self.assertIn("case reverse (filter isOptArg (optRest opts)) of",
                      src)
        self.assertIn("Note [Total last-wins resolution]", src)
        self.assertIn("See Note [Total last-wins resolution]", src)

    def test_key_exports_folded(self) -> None:
        """StgToMstg exports the checking renderer and key type."""
        src = STGTOMSTG.read_text(encoding="utf-8")
        self.assertIn("K (..)", src)
        self.assertIn("renderKChecked", src)
        self.assertIn(", renderK\n", src)
        self.assertIn("Note [Total Key Rendering]", src)


class KeyPositive(unittest.TestCase):
    """Positive (+): valid boundary and production-shaped keys render."""

    def test_num_boundaries(self) -> None:
        for raw, want in (("0", "RIGHT 0"), ("42", "RIGHT 42"),
                          ("2147483647", "RIGHT 2147483647")):
            code, out, _ = _harness("k-num", raw)
            self.assertEqual(code, 0, raw)
            self.assertEqual(out, want, raw)

    def test_str_passthrough(self) -> None:
        code, out, _ = _harness("k-str", "hi")
        self.assertEqual((code, out), (0, 'RIGHT "hi"'))

    def test_str_escapes(self) -> None:
        code, out, _ = _harness("k-str", 'a"b\\c')
        self.assertEqual(code, 0)
        self.assertEqual(out, r'RIGHT "a\"b\\c"')

    def test_str_control_char(self) -> None:
        code, out, _ = _harness("k-str", "a\x01d")
        self.assertEqual(code, 0)
        self.assertEqual(out, r'RIGHT "a\u0001d"')

    def test_bool(self) -> None:
        for raw, want in (("true", "RIGHT true"),
                          ("false", "RIGHT false")):
            code, out, _ = _harness("k-bool", raw)
            self.assertEqual((code, out), (0, want), raw)

    def test_nested_production_shape(self) -> None:
        """Array of int + sorted-key object, like an identity key."""
        code, out, _ = _harness("nested-ok")
        self.assertEqual(code, 0)
        self.assertEqual(out, 'RIGHT [1,{"a":"x","b":true}]')

    def test_object_keys_sort(self) -> None:
        code, out, _ = _harness("obj-unsorted")
        self.assertEqual(code, 0)
        self.assertEqual(out, 'RIGHT {"a":1,"b":2}')

    def test_valid_markers_identity(self) -> None:
        """renderK agrees with renderKChecked on valid keys."""
        _, num, _ = _harness("k-num", "42")
        _, marker, _ = _harness("marker-num", "42")
        self.assertEqual(num, "RIGHT 42")
        self.assertEqual(marker, "MARKER 42")

    def test_lint_clean_module(self) -> None:
        """A well-formed module is -dmstg-lint clean."""
        code, out, _ = _harness("lint-clean")
        self.assertEqual((code, out), (0, "CLEAN"))


class KeyNegative(unittest.TestCase):
    """Negative (-): defects fail closed as values, never crashes."""

    def test_out_of_range_family(self) -> None:
        for raw in ("-1", "-2147483649", "2147483648", "4294967296"):
            code, out, _ = _harness("k-num", raw)
            self.assertEqual(code, 0, raw)
            self.assertTrue(out.startswith("LEFT number out of range: "),
                            (raw, out))

    def test_nested_defect_fails_whole_key(self) -> None:
        code, out, _ = _harness("nested-bad")
        self.assertEqual(code, 0)
        self.assertEqual(out, "LEFT number out of range: -5")

    def test_bad_object_value_fails_whole_key(self) -> None:
        code, out, _ = _harness("obj-bad-val")
        self.assertEqual(code, 0)
        self.assertEqual(out, "LEFT number out of range: 2147483648")

    def test_markers_never_collide_with_valid(self) -> None:
        """Each '!'-marker is distinct from every valid render."""
        valids = set()
        for args in (("k-num", "0"), ("k-num", "42"),
                     ("k-str", "hi"), ("k-bool", "true"),
                     ("nested-ok",), ("obj-unsorted",)):
            _, out, _ = _harness(*args)
            self.assertTrue(out.startswith("RIGHT "), (args, out))
            valids.add(out[len("RIGHT "):])
        for args in (("marker-num", "-1"), ("marker-num", "2147483648"),
                     ("marker-dupe",)):
            code, out, _ = _harness(*args)
            self.assertEqual(code, 0, args)
            self.assertTrue(out.startswith("MARKER !invalid-key: "),
                            (args, out))
            self.assertNotIn(out[len("MARKER "):], valids, args)

    def test_distinct_defects_stay_distinct(self) -> None:
        _, first, _ = _harness("marker-num", "-1")
        _, second, _ = _harness("marker-num", "-2")
        _, dupe, _ = _harness("marker-dupe")
        self.assertNotEqual(first, second)
        self.assertNotEqual(first, dupe)

    def test_lint_rejects_duplicate_binder(self) -> None:
        code, out, _ = _harness("lint-dupe")
        self.assertEqual(code, 0)
        self.assertTrue(out.startswith("REFUSED duplicate top-level binder: "),
                        out)

    def test_lint_rejects_unbound_var(self) -> None:
        code, out, _ = _harness("lint-unbound")
        self.assertEqual(code, 0)
        self.assertIn("unbound variable", out)

    def test_lint_rejects_negative_charge(self) -> None:
        code, out, _ = _harness("lint-neg-charge")
        self.assertEqual(code, 0)
        self.assertIn("ChargeBytes must be non-negative", out)

    def test_no_partial_last_in_driver(self) -> None:
        """The resolved sites never use partial list functions."""
        src = DRIVER.read_text(encoding="utf-8")
        self.assertNotIn("last linkFlags", src)
        self.assertNotIn('last ("-O0"', src)
        self.assertNotIn("last (", src)

    def test_no_error_in_key_renderer(self) -> None:
        """No partial 'error' remains in the key rendering path."""
        src = STGTOMSTG.read_text(encoding="utf-8")
        rendering = src.split("renderKChecked")[1]
        self.assertNotIn("error (", rendering)


if __name__ == "__main__":
    unittest.main()
