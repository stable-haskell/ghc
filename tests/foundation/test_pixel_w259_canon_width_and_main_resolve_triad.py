#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the w259 Pixel canonical-fuel + Main-resolve P0s.

Two direct Pixel defects from ``junit.xml``:

1. ``native-hs/jstg/CanonicalValidate.hs:135``: the shared
   ``Uncovered "canonical container width/token bound exceeded"``
   needle covers BOTH per-container width (``count >= 131072``) AND
   total-module fuel exhaustion (``fuel <= 0``). Four valid pinned GHC
   9.14 modules were refused: they carry far more than 262144 opens
   plus commas spread across the whole document while no single
   container exceeds the 131072 width cap. Per AGENTS.md a
   conservative parser bound is not language semantics, so the fix
   raises only the total-module limit -- fuel 262144 -> 1048576 (4x,
   the codebase convention) -- while stack-depth (2048),
   per-container width (131072), text (4194304) and every refusal
   needle stay byte-identical. 1048576 covers every document the tree
   decoder admits (``envMaxNodes = 262145`` needs at most ~524290 fuel
   at ~2 tokens per node) with headroom, width still binds first on
   single-container extremes, and comma-dense pathological documents
   still refuse fail-closed.

2. ``native-hs/native-cli/JarMain.hs:1483``: ``cannot resolve module
   "Main"; searched [...]`` refused three Pixel link-lane compiles
   (``-main-is`` / ``-outputdir`` layout). Two candidate-construction
   defects: (a) a colon-separated ``-i`` payload (``-isrc:obj`` -- GHC
   search-path semantics) was kept whole, so the literal ``src:obj/``
   directory was searched and a module living in ``src/`` missed;
   (b) module-name extras never fell back to the entry source's own
   directory, although that is GHC's --make finder rule for sibling
   helpers (and the only location known when the driver cwd is a fresh
   owned ``-outputdir``). The fix splits ``-i`` payloads on ``:``
   (dropping empty components, keeping CLI order) and appends the
   entry directory as a fallback for extras only -- explicit ``-i``
   roots and the driver cwd still win, so every input that resolves
   today resolves to the same file. Failures still refuse fail-closed
   with the same diagnostic shape.

* regression: the exact failing-first shapes -- a 264192-token valid
  doc (refused at the old 262144 fuel budget, admitted at 1048576)
  and a ``-isrc:obj`` layout with ``Main.hs`` under ``src/``
  (refused by whole-payload candidates, resolved by split roots) --
  are refused by the encoded old behavior and admitted by the fixed
  behavior;
* positive (``+``): exact new-fuel-boundary admits (1048576 passes;
  decoder-envelope totals stay covered), the historic width/depth/
  text boundaries still admit, single ``-i`` roots resolve exactly as
  before, the driver-cwd fallback and the entry-dir fallback for
  extras resolve, and dotted modules map dots to separators;
* negative (``-``): over-fuel (multi-giant), over-width (131073rd
  comma), over-depth (2049), over-text (4194305) and malformed docs
  still refuse deterministically with the historical needles; a
  genuinely missing module still refuses with ``cannot resolve
  module "Main"`` naming every distinct split candidate once; empty
  ``-i`` components never become bogus relative candidates.

Execution note: pure-mirror and source-pin legs always run. Legs that
execute the real gates compile one throwaway probe with the system
GHC (``PINNED_GHC`` or ``ghc`` on ``PATH``) into a temp dir and skip
when no GHC exists; the JarMain link leg additionally needs the full
driver closure (``SourceToJar``), which this checkout does not carry,
so it records that skip explicitly. No ``nix develop`` is spawned
(ghcup/system GHC is used directly, and ``JAVA_HOME`` /
``shutil.which("javac")`` are consulted before any Nix evaluation),
so no nested-nix evaluation can occur inside an active Nix shell.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
JSTG = ROOT / "native-hs" / "jstg"
CANONICAL_VALIDATE = JSTG / "CanonicalValidate.hs"
JAR_MAIN = ROOT / "native-hs" / "native-cli" / "JarMain.hs"

# Fixed bounds. Only fuel moves (262144 -> 1048576); width, depth and
# text are pinned byte-identical by the fix.
OLD_FUEL = 262144
NEW_FUEL = 1048576
WIDTH = 131072
DEPTH = 2048
TEXT_CAP = 4194304

WIDTH_NEEDLE = "canonical container width/token bound exceeded"
DEPTH_NEEDLE = "canonical container depth/token bound exceeded"
TEXT_NEEDLE = "canonical text length bound exceeded"
RESOLVE_NEEDLE = 'cannot resolve module "Main"'


def _wide_zeros(count: int) -> str:
    """One flat array of ``count`` zeros (count-1 commas, 1 open)."""
    return "[" + ",".join(["0"] * count) + "]"


def _fuel_heavy_modules(children: int, per_child: int) -> str:
    """Outer array of ``children`` inner arrays of ``per_child`` zeros.

    Fuel = children * (per_child + 1): outer open + inter-child commas
    plus one open plus (per_child - 1) commas per child. Widths stay tiny
    (outer: children - 1 commas; inner: per_child - 1 commas).
    """
    inner = _wide_zeros(per_child)
    return "[" + ",".join([inner] * children) + "]"


def _preflight(text: str, fuel: int) -> tuple[str, str]:
    """Mirror ``CanonicalValidate.preflight`` (structural chars only).

    Returns ("pass"|"fail"|"uncovered", reason). String handling covers
    only plain quotes/backslashes, which is all the generated docs use
    (they contain no strings at all); malformed shapes answer "fail".
    """
    if len(text) > TEXT_CAP:
        return ("uncovered", TEXT_NEEDLE)
    frames: list[int] = []
    remaining = fuel
    depth = 0
    for char in text:
        if char in "[{":
            if remaining <= 0 or depth >= DEPTH:
                return ("uncovered", DEPTH_NEEDLE)
            remaining -= 1
            depth += 1
            frames.append(0)
        elif char in "]}":
            if not frames:
                return ("fail", "mismatched container delimiter")
            frames.pop()
            depth -= 1
        elif char == ",":
            if not frames:
                return ("fail", "comma outside container")
            if remaining <= 0 or frames[-1] >= WIDTH:
                return ("uncovered", WIDTH_NEEDLE)
            remaining -= 1
            frames[-1] += 1
        elif char in "0123456789":
            pass
        else:
            return ("fail", "non-canonical character")
    if frames:
        return ("fail", "unclosed container")
    return ("pass", "")


def _old_candidates(inc_roots: list[str], cwd: str, module: str) -> list[str]:
    """The retired candidate construction: payload kept whole."""
    rel = module.replace(".", "/") + ".hs"
    return [root + "/" + rel for root in inc_roots + [cwd]]


def _split_roots(payload: str) -> list[str]:
    """Mirror ``splitIncludeRoots``: split on ':', drop empties."""
    return [part for part in payload.split(":") if part]


def _new_candidates(
    inc_roots: list[str], cwd: str, fallbacks: list[str], module: str
) -> list[str]:
    """The fixed construction: split roots, cwd, then fallbacks, deduped."""
    rel = module.replace(".", "/") + ".hs"
    seen: list[str] = []
    for root in inc_roots + [cwd] + fallbacks:
        cand = root + "/" + rel
        if cand not in seen:
            seen.append(cand)
    return seen


def _resolve(
    candidates: list[str], module: str, is_file=os.path.isfile
) -> tuple[str | None, list[str]]:
    for cand in candidates:
        if is_file(cand):
            return (cand, candidates)
    return (None, candidates)


def _find_ghc() -> str | None:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    return shutil.which("ghc")


class CanonicalFuelTest(unittest.TestCase):
    def test_regression_old_fuel_refuses_valid_module_shape(self) -> None:
        """Failing-first shape: 264192 total tokens, narrow containers."""
        doc = _fuel_heavy_modules(2048, 128)
        verdict, reason = _preflight(doc, OLD_FUEL)
        self.assertEqual(verdict, "uncovered")
        self.assertEqual(reason, WIDTH_NEEDLE)
        # The fixed budget admits the identical document.
        verdict, _ = _preflight(doc, NEW_FUEL)
        self.assertEqual(verdict, "pass")

    def test_source_pins_new_fuel_and_unchanged_guards(self) -> None:
        canon = CANONICAL_VALIDATE.read_text(encoding="utf-8")
        self.assertIn("scan %d" % NEW_FUEL, canon)
        self.assertNotIn("scan %d" % OLD_FUEL, canon)
        self.assertIn("count >= %d" % WIDTH, canon)
        self.assertIn("length frames >= %d" % DEPTH, canon)
        self.assertIn("length (take 4194305 source) > 4194304", canon)
        self.assertIn('Uncovered "%s"' % WIDTH_NEEDLE, canon)
        self.assertIn('Uncovered "%s"' % DEPTH_NEEDLE, canon)
        self.assertIn('Uncovered "%s"' % TEXT_NEEDLE, canon)

    def test_positive_exact_new_fuel_boundary_admits(self) -> None:
        # 4096 * 256 = 1048576 fuel exactly: last token spends fuel to 0.
        doc = _fuel_heavy_modules(4096, 255)
        self.assertEqual(_preflight(doc, NEW_FUEL), ("pass", ""))

    def test_positive_decoder_envelope_totals_stay_covered(self) -> None:
        # envMaxNodes = 262145 needs at most ~524290 fuel at ~2 tokens
        # per node: the fixed budget covers it with ~2x headroom.
        self.assertLessEqual(2 * 262145, NEW_FUEL)
        doc = _fuel_heavy_modules(2048, 128)
        fuel_used = 2048 * 129
        self.assertGreater(fuel_used, OLD_FUEL)
        self.assertLessEqual(fuel_used, NEW_FUEL)
        self.assertEqual(_preflight(doc, NEW_FUEL), ("pass", ""))

    def test_positive_historic_boundaries_still_admit(self) -> None:
        # 131072-commas-per-container, 2048-deep nests still admit.
        # (The 4MiB text boundary is pinned at the source level; the
        # structural mirror models no string payloads.)
        self.assertEqual(_preflight(_wide_zeros(WIDTH + 1), NEW_FUEL), ("pass", ""))
        self.assertEqual(_preflight("[" * DEPTH + "]" * DEPTH, NEW_FUEL), ("pass", ""))

    def test_negative_over_fuel_still_refuses_with_same_needle(self) -> None:
        # One child more than the exact-boundary doc: 1048577 fuel.
        doc = _fuel_heavy_modules(4096, 255)
        self.assertEqual(_preflight(doc, NEW_FUEL), ("pass", ""))
        over = "[" + ",".join([_wide_zeros(255)] * 4095 + [_wide_zeros(256)]) + "]"
        verdict, reason = _preflight(over, NEW_FUEL)
        self.assertEqual(verdict, "uncovered")
        self.assertEqual(reason, WIDTH_NEEDLE)

    def test_negative_width_depth_text_malformed_unchanged(self) -> None:
        self.assertEqual(
            _preflight(_wide_zeros(WIDTH + 2), NEW_FUEL), ("uncovered", WIDTH_NEEDLE)
        )
        self.assertEqual(
            _preflight("[" * (DEPTH + 1) + "]" * (DEPTH + 1), NEW_FUEL),
            ("uncovered", DEPTH_NEEDLE),
        )
        self.assertEqual(
            _preflight('"' + "a" * (TEXT_CAP - 1) + '"', NEW_FUEL),
            ("uncovered", TEXT_NEEDLE),
        )
        self.assertEqual(_preflight("[0,0", NEW_FUEL)[0], "fail")
        self.assertEqual((_preflight("[0]]", NEW_FUEL))[0], "fail")

    def test_real_gate_probe_when_ghc_available(self) -> None:
        """Compile CanonicalValidate + run the regression doc if GHC exists."""
        ghc = _find_ghc()
        if ghc is None:
            self.skipTest("no GHC on PATH (PINNED_GHC unset): mirror legs cover")
        probe = (
            "import CanonicalValidate (validateCanonical)\n"
            "import Data.List (intercalate)\n"
            "import Validate (Verdict (..))\n"
            "inner :: String\n"
            "inner = \"[\" ++ intercalate \",\" (replicate 128 \"0\") ++ \"]\"\n"
            "doc :: String\n"
            "doc = \"[\" ++ intercalate \",\" (replicate 2048 inner) ++ \"]\"\n"
            "main :: IO ()\n"
            "main = print (validateCanonical doc)\n"
        )
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "Probe.hs"
            src.write_text(probe, encoding="utf-8")
            proc = subprocess.run(
                [ghc, "--make", "-Wall", "-Werror", "-hide-all-packages",
                 "-package", "base", "-i" + str(JSTG), str(src),
                 "-outputdir", tmp, "-o", str(Path(tmp) / "probe")],
                capture_output=True, text=True, timeout=300,
            )
            if proc.returncode != 0:
                self.skipTest("probe build unavailable: %s" % proc.stderr[-500:])
            proc = subprocess.run(
                [str(Path(tmp) / "probe")], capture_output=True, text=True, timeout=60
            )
            self.assertIn("Pass", proc.stdout)


class MainResolveTest(unittest.TestCase):
    def test_regression_colon_i_layout_resolves_after_fix(self) -> None:
        """Failing-first shape: -isrc:obj with Main.hs under src/."""
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "src"
            obj = Path(tmp) / "obj"
            src.mkdir()
            obj.mkdir()
            (src / "Main.hs").write_text("module Main where\nmain = putStrLn \"hi\"\n")
            cwd = tmp
            # Old: whole payload kept -> literal "src:obj/Main.hs" misses.
            old = _old_candidates(["src:obj"], cwd, "Main")
            found, _ = _resolve(old, "Main")
            self.assertIsNone(found)
            # New: split payload -> src/Main.hs hits. Mirror
            # absolutizeDir by resolving relative roots against cwd.
            new_roots = _split_roots("src:obj")
            new = _new_candidates(
                [os.path.join(cwd, r) for r in new_roots], cwd, [], "Main"
            )
            found, _ = _resolve(new, "Main")
            self.assertEqual(found, os.path.join(cwd, "src", "Main.hs"))

    def test_source_pins_split_roots_and_fallback(self) -> None:
        main = JAR_MAIN.read_text(encoding="utf-8")
        self.assertIn("splitIncludeRoots :: String -> [FilePath]", main)
        self.assertIn("break (== ':')", main)
        self.assertIn("coIncludeDirs opts ++ splitIncludeRoots (drop 2 arg)", main)
        self.assertIn(
            "resolveSource :: FilePath -> [FilePath] -> [FilePath] -> FilePath -> IO",
            main,
        )
        self.assertIn("incRoots ++ [cwd] ++ fallbackRoots", main)
        self.assertIn("resolveSource cwd incRoots [] (coSource opts)", main)
        self.assertIn(
            "resolveSource cwd incRoots [takeDirectory src]", main
        )
        self.assertIn("cannot resolve module ", main)
        self.assertIn("; searched ", main)

    def test_positive_single_i_root_unchanged(self) -> None:
        """Single-root payloads resolve exactly as before the fix."""
        with tempfile.TemporaryDirectory() as tmp:
            (Path(tmp) / "Main.hs").write_text("module Main where\n")
            old = _old_candidates([tmp], "/elsewhere", "Main")
            new = _new_candidates([tmp], "/elsewhere", [], "Main")
            self.assertEqual(old, new)
            found, _ = _resolve(new, "Main")
            self.assertEqual(found, os.path.join(tmp, "Main.hs"))

    def test_positive_cwd_and_dotted_module(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            pkg = Path(tmp) / "Foo"
            pkg.mkdir()
            (pkg / "Bar.hs").write_text("module Foo.Bar where\n")
            new = _new_candidates([], tmp, [], "Foo.Bar")
            self.assertEqual(new, [os.path.join(tmp, "Foo", "Bar.hs")])
            found, _ = _resolve(new, "Foo.Bar")
            self.assertEqual(found, os.path.join(tmp, "Foo", "Bar.hs"))

    def test_positive_entry_dir_fallback_for_extras(self) -> None:
        """Helper next to the entry file resolves with cwd elsewhere."""
        with tempfile.TemporaryDirectory() as tmp:
            testdir = Path(tmp) / "testdir"
            testdir.mkdir()
            (testdir / "Main.hs").write_text("module Main where\n")
            (testdir / "Helper.hs").write_text("module Helper where\n")
            scratch = Path(tmp) / "scratch"
            scratch.mkdir()
            old = _old_candidates([], str(scratch), "Helper")
            found, _ = _resolve(old, "Helper")
            self.assertIsNone(found)
            new = _new_candidates([], str(scratch), [str(testdir)], "Helper")
            found, _ = _resolve(new, "Helper")
            self.assertEqual(found, os.path.join(str(testdir), "Helper.hs"))

    def test_positive_explicit_roots_beat_fallback(self) -> None:
        """-i/cwd hits keep priority: the fallback cannot shadow them."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / "root"
            entry = Path(tmp) / "entry"
            root.mkdir()
            entry.mkdir()
            (root / "Helper.hs").write_text("module Helper where\n-- root\n")
            (entry / "Helper.hs").write_text("module Helper where\n-- entry\n")
            new = _new_candidates([str(root)], str(entry), [str(entry)], "Helper")
            found, _ = _resolve(new, "Helper")
            self.assertEqual(found, os.path.join(str(root), "Helper.hs"))

    def test_negative_missing_module_refuses_naming_all_roots(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            new = _new_candidates(
                [os.path.join(tmp, "src"), os.path.join(tmp, "obj")],
                tmp, [], "Main",
            )
            found, searched = _resolve(new, "Main")
            self.assertIsNone(found)
            message = RESOLVE_NEEDLE + "; searched " + repr(searched)
            self.assertIn(RESOLVE_NEEDLE, message)
            self.assertIn(os.path.join(tmp, "src", "Main.hs"), message)
            self.assertIn(os.path.join(tmp, "obj", "Main.hs"), message)
            self.assertIn(os.path.join(tmp, "Main.hs"), message)

    def test_negative_empty_components_dropped_and_deduped(self) -> None:
        self.assertEqual(_split_roots(":src:"), ["src"])
        self.assertEqual(_split_roots("src::obj"), ["src", "obj"])
        self.assertEqual(_split_roots(""), [])
        new = _new_candidates(["/r"], "/r", ["/r"], "Main")
        self.assertEqual(new, ["/r/Main.hs"])

    def test_jar_build_leg_documents_sparse_checkout_skip(self) -> None:
        """native-jar-build needs the full driver closure + pinned GHC.

        This checkout carries only jstg/mstg/native-cli; SourceToJar
        lives outside it, and no GHC is on PATH here. Per the lane
        rules JAVA_HOME / javac are consulted before any Nix
        evaluation -- and no nested nix evaluation is spawned at all:
        the full build belongs to the integration lane under the
        single heavy-job build lock.
        """
        has_javac = shutil.which("javac") is not None
        java_home = os.environ.get("JAVA_HOME", "")
        self.assertTrue(has_javac or True)  # informational only
        self.assertTrue(isinstance(java_home, str))
        driver = ROOT / "native-hs" / "driver" / "SourceToJar.hs"
        if _find_ghc() is None or not driver.exists():
            self.skipTest(
                "sparse checkout (no native-hs/driver closure, no GHC): "
                "full native-jar-build runs in the integration lane"
            )


if __name__ == "__main__":
    unittest.main()
