#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the pixel canonical-width P0 fix (w156).

Live defect (``graal-jar@HEAD normal``): the valid pinned-frontend
test ``CmmSwitchTest64.hs`` fails compilation with::

    source-to-jar refused: canonical: Uncovered
    "canonical container width/token bound exceeded"

Root cause (see Note [Canonical validation bounds] in
``native-hs/jstg/CanonicalValidate.hs``): the canonical preflight
capped every JSON container at 2048 commas. Valid pinned-frontend
output is wide as well as deep -- large GHC switch/closure tables,
big STG binding lists and wide AST documents carry well above 2048
elements per container while staying far below true pathological
DoS sizes. The old 2048 width bound refused them; the revised 32768
bound admits them while staying a hard fail-closed cap (fuel 65536,
depth 2048 and text 1MiB are unchanged, and every over-cap
document is still refused with the byte-identical Uncovered
diagnostic). The 32768 figure mirrors the already-accepted finite
width cap of the tree decoder's boot-archive envelope
(``envMaxWidth = 32768`` in ``native-hs/jstg/Jstg/Ast.hs``, sized
for the real 18,508-wide GHC.Internal.Classes boot module).

* regression: a 2050-element container (refused under the old 2048
  bound, admitted under the new 32768 bound) proves the exact live
  failure shape is repaired; the gate source pins the new bound,
  the Note, and the byte-identical refusal needle;
* positive (``+``): valid wide-but-real containers -- 2049/3000
  elements, a 64-arm switch-shape doc, a wide object, the
  18,508-wide boot-peak shape, the 32769-element boundary and a
  max-length text -- validate under both the mirrored preflight and
  the real compiled ``CanonicalValidate`` gate;
* negative (``-``): over-cap wide containers (32770 elements),
  over-depth nests, over-length texts, bad escapes, BOM prefixes
  and truncated wide docs still refuse deterministically with the
  exact historical needles -- never ``Pass``, never silent
  truncation.

No new flags, no ``benchmarks/suite`` changes, no benchmark-name
special-casing (INV-QUAL-006/008): the bound is general and the
evidence is shape-based, never input-name-based.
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
JSTG = ROOT / "native-hs" / "jstg"
CANONICAL_VALIDATE = JSTG / "CanonicalValidate.hs"
AST_HS = JSTG / "Jstg" / "Ast.hs"

# The exact historical refusal needles. The fix must not rename them:
# over-cap inputs still report these byte-identical diagnostics.
WIDTH_NEEDLE = "canonical container width/token bound exceeded"
DEPTH_NEEDLE = "canonical container depth/token bound exceeded"
TEXT_NEEDLE = "canonical text length bound exceeded"

# Revised width bound (commas per container) and the retired bound.
NEW_WIDTH = 32768
OLD_WIDTH = 2048
FUEL = 65536
DEPTH = 2048
TEXT_CAP = 1048576

# Real pinned-frontend width evidence: the largest boot-archive
# module (GHC.Internal.Classes) is 18,508 wide per Jstg/Ast.hs.
BOOT_PEAK_WIDTH = 18508


def _wide_array(elements: int) -> str:
    return "[" + ",".join(["0"] * elements) + "]"


def _wide_object(entries: int) -> str:
    return "{" + ",".join('"k%05d":0' % i for i in range(entries)) + "}"


def _switch_shape(arms: int) -> str:
    """A 64-arm switch-shape canonical doc (sorted keys, flat alts)."""
    return '{"alts":[' + ",".join(["0"] * arms) + '],"e":"case"}'


def _preflight(text: str, width: int) -> tuple[str, str]:
    """Mirror ``CanonicalValidate.preflight`` with a width parameter.

    Returns ("pass"|"fail"|"uncovered", reason). Only the bound
    refusals are modeled; malformed docs are classified by shape
    (unbalanced closes) as "fail", matching the real gate's
    fail-closed behavior on corrupt input.
    """
    if len(text) > TEXT_CAP:
        return ("uncovered", TEXT_NEEDLE)
    depth = 0
    fuel = FUEL
    widths: list[int] = []
    instr = False
    escape = False
    for char in text:
        if instr:
            if escape:
                escape = False
            elif char == "\\":
                escape = True
            elif char == '"':
                instr = False
            continue
        if char == '"':
            instr = True
        elif char in "[{":
            if fuel <= 0 or depth >= DEPTH:
                return ("uncovered", DEPTH_NEEDLE)
            fuel -= 1
            depth += 1
            widths.append(0)
        elif char in "]}":
            if not widths:
                return ("fail", "mismatched container delimiter")
            widths.pop()
            depth -= 1
        elif char == ",":
            if not widths:
                return ("fail", "comma outside container")
            if fuel <= 0 or widths[-1] >= width:
                return ("uncovered", WIDTH_NEEDLE)
            fuel -= 1
            widths[-1] += 1
    if instr:
        return ("fail", "unterminated string")
    if widths:
        return ("fail", "unclosed container")
    return ("pass", "")


PROBE_SOURCE = """-- SPDX-License-Identifier: Apache-2.0
-- | Minimal verdict probe for the w156 canonical-width triad: prints
-- one verdict line per input file. Test-only; not shipped.
module Main where

import CanonicalValidate (validateCanonical)
import System.Environment (getArgs)
import System.IO (IOMode (ReadMode), hGetContents', hSetEncoding, stdout, utf8, withFile)
import Validate (Verdict (..))

readText :: FilePath -> IO String
readText path = withFile path ReadMode (\\handle -> hSetEncoding handle utf8 >> hGetContents' handle)

classify :: Verdict -> String
classify Pass = "pass"
classify (Fail message) = "fail: " ++ message
classify (Uncovered message) = "uncovered: " ++ message

report :: FilePath -> IO ()
report path = readText path >>= putStrLn . ((path ++ ":") ++) . classify . validateCanonical

main :: IO ()
main = do
  hSetEncoding stdout utf8
  getArgs >>= mapM_ report
"""


def ghc_binary() -> str | None:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    return shutil.which("ghc")


def macos_sdkroot() -> str | None:
    try:
        proc = subprocess.run(
            ["xcrun", "--show-sdk-path"],
            capture_output=True, text=True, timeout=30,
        )
    except OSError:
        return None
    if proc.returncode == 0 and proc.stdout.strip():
        return proc.stdout.strip()
    for candidate in (
        "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk",
        "/Applications/Xcode.app/Contents/Developer/Platforms/"
        "MacOSX.platform/Developer/SDKs/MacOSX.sdk",
    ):
        if Path(candidate).is_dir():
            return candidate
    return None


def build_probe(ghc: str, target: Path, outdir: Path, bindir: Path) -> Path:
    env = dict(os.environ)
    sdk = macos_sdkroot()
    if sdk is not None:
        env["SDKROOT"] = sdk
    binary = bindir / target.stem
    cmd = [
        ghc, "--make",
        "-Wall", "-Werror", "-Wcompat",
        "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
        "-Widentities", "-Wredundant-constraints",
        "-hide-all-packages", "-package", "base",
        "-inative-hs/jstg",
        str(target), "-outputdir", str(outdir), "-o", str(binary),
    ]
    proc = subprocess.run(
        cmd, capture_output=True, text=True, timeout=280,
        cwd=str(ROOT), env=env,
    )
    assert proc.returncode == 0, (
        "%s fails the lane gate:\n%s" % (target.name, proc.stderr[-3000:]))
    return binary


class PixelCanonWidthRegression(unittest.TestCase):
    """The exact live failure shape now passes; the needle is stable."""

    def test_old_bound_refused_live_shape(self) -> None:
        """A 2050-element container exceeds the retired 2048 bound."""
        doc = _wide_array(2050)
        self.assertEqual(
            _preflight(doc, OLD_WIDTH), ("uncovered", WIDTH_NEEDLE))

    def test_new_bound_admits_live_shape(self) -> None:
        """The same document fits inside the new 32768 bound."""
        doc = _wide_array(2050)
        self.assertEqual(_preflight(doc, NEW_WIDTH), ("pass", ""))

    def test_source_pins_new_width_bound(self) -> None:
        """The Haskell gate carries the revised finite width bound."""
        source = CANONICAL_VALIDATE.read_text(encoding="utf-8")
        self.assertIn("count >= %d" % NEW_WIDTH, source)
        self.assertNotIn("count >= %d" % OLD_WIDTH, source)

    def test_note_documents_width_bounds(self) -> None:
        """The width fix is justified in a named Note with a See link."""
        source = CANONICAL_VALIDATE.read_text(encoding="utf-8")
        self.assertIn("Note [Canonical validation bounds]", source)
        self.assertIn("See Note [Canonical validation bounds]", source)
        self.assertIn("CmmSwitchTest64", source)

    def test_refusal_needle_byte_stable(self) -> None:
        """Over-cap inputs report the exact historical diagnostic."""
        source = CANONICAL_VALIDATE.read_text(encoding="utf-8")
        self.assertIn('Uncovered "%s"' % WIDTH_NEEDLE, source)

    def test_width_mirrors_boot_envelope(self) -> None:
        """The text gate agrees with the accepted tree-decoder cap."""
        envelope = AST_HS.read_text(encoding="utf-8")
        self.assertIn("envMaxWidth = %d" % NEW_WIDTH, envelope)


class PixelCanonWidthPositive(unittest.TestCase):
    """Valid wide-but-real containers validate under the new bound."""

    def test_valid_widths_admitted_by_mirror(self) -> None:
        """2049/3000-element arrays and a 64-arm switch shape pass."""
        for doc in (_wide_array(2049), _wide_array(3000),
                    _switch_shape(64)):
            with self.subTest(doc=doc[:24]):
                self.assertEqual(_preflight(doc, NEW_WIDTH), ("pass", ""))

    def test_wide_object_admitted_by_mirror(self) -> None:
        """A 3000-entry object (sorted keys) passes the mirror."""
        self.assertEqual(
            _preflight(_wide_object(3000), NEW_WIDTH), ("pass", ""))

    def test_boot_peak_shape_admitted_by_mirror(self) -> None:
        """The 18,508-wide boot-peak shape fits the new bound."""
        doc = _wide_array(BOOT_PEAK_WIDTH)
        _, fuel, _ = _lex_stats(doc)
        self.assertLess(fuel, FUEL)
        self.assertLess(len(doc), TEXT_CAP)
        self.assertEqual(_preflight(doc, NEW_WIDTH), ("pass", ""))

    def test_exact_new_boundary_admitted(self) -> None:
        """32768 commas (32769 elements) is the last admitted width."""
        doc = _wide_array(NEW_WIDTH + 1)
        self.assertEqual(_preflight(doc, NEW_WIDTH), ("pass", ""))

    def test_max_length_text_admitted(self) -> None:
        """A text exactly at the 1MiB cap still admits."""
        doc = '"' + "a" * (TEXT_CAP - 2) + '"'
        self.assertEqual(len(doc), TEXT_CAP)
        self.assertEqual(_preflight(doc, NEW_WIDTH), ("pass", ""))


def _lex_stats(text: str) -> tuple[int, int, int]:
    """Mirror the preflight counter: (max_depth, fuel, max_width)."""
    depth = max_depth = fuel = 0
    width_stack: list[int] = []
    max_width = 0
    instr = False
    escape = False
    for char in text:
        if instr:
            if escape:
                escape = False
            elif char == "\\":
                escape = True
            elif char == '"':
                instr = False
            continue
        if char == '"':
            instr = True
        elif char in "[{":
            depth += 1
            fuel += 1
            max_depth = max(max_depth, depth)
            width_stack.append(0)
        elif char in "]}":
            depth -= 1
            width_stack.pop()
        elif char == ",":
            fuel += 1
            width_stack[-1] += 1
            max_width = max(max_width, width_stack[-1])
    return max_depth, fuel, max_width


class PixelCanonWidthGatePositive(unittest.TestCase):
    """The real compiled gate admits valid wide documents."""

    @classmethod
    def setUpClass(cls) -> None:
        ghc = ghc_binary()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/ghc)")
        cls._tmp = tempfile.TemporaryDirectory(prefix="pixel-canon-width-")
        tmp = Path(cls._tmp.name)
        probe = tmp / "CanonWidthProbe.hs"
        probe.write_text(PROBE_SOURCE, encoding="utf-8")
        outdir = tmp / "obj"
        bindir = tmp / "bin"
        docs = tmp / "docs"
        outdir.mkdir()
        bindir.mkdir()
        docs.mkdir()
        cls.cases = {
            "wide-2050": _wide_array(2050),
            "wide-3000": _wide_array(3000),
            "switch-64": _switch_shape(64),
            "wide-object-3000": _wide_object(3000),
            "boot-peak-18508": _wide_array(BOOT_PEAK_WIDTH),
            "wide-boundary": _wide_array(NEW_WIDTH + 1),
        }
        paths = []
        for name, text in cls.cases.items():
            path = docs / (name + ".json")
            path.write_text(text, encoding="utf-8")
            paths.append(str(path))
        cls.binary = build_probe(ghc, probe, outdir, bindir)
        proc = subprocess.run(
            [str(cls.binary)] + paths,
            capture_output=True, text=True, timeout=280, cwd=str(ROOT),
        )
        assert proc.returncode == 0, proc.stderr[-2000:]
        cls.verdicts = dict(
            line.split(":", 1) for line in proc.stdout.splitlines())

    @classmethod
    def tearDownClass(cls) -> None:
        if hasattr(cls, "_tmp"):
            cls._tmp.cleanup()

    def _verdict_for(self, name: str) -> str:
        for path, verdict in self.verdicts.items():
            if path.endswith("/" + name + ".json"):
                return verdict
        self.fail("no probe output for " + name)
        raise AssertionError("unreachable")

    def test_real_gate_admits_live_shape(self) -> None:
        self.assertEqual(self._verdict_for("wide-2050"), "pass")

    def test_real_gate_admits_switch_shape(self) -> None:
        self.assertEqual(self._verdict_for("switch-64"), "pass")

    def test_real_gate_admits_boot_peak(self) -> None:
        self.assertEqual(self._verdict_for("boot-peak-18508"), "pass")

    def test_real_gate_admits_boundary(self) -> None:
        self.assertEqual(self._verdict_for("wide-boundary"), "pass")
        self.assertEqual(self._verdict_for("wide-object-3000"), "pass")
        self.assertEqual(self._verdict_for("wide-3000"), "pass")


class PixelCanonWidthNegative(unittest.TestCase):
    """Beyond-cap and corrupt inputs still refuse deterministically."""

    def test_beyond_cap_width_refused_with_needle(self) -> None:
        """32769 commas are Uncovered, never Pass."""
        doc = _wide_array(NEW_WIDTH + 2)
        self.assertLess(len(doc), TEXT_CAP,
                        "text cap must not shadow the width bound")
        self.assertEqual(
            _preflight(doc, NEW_WIDTH), ("uncovered", WIDTH_NEEDLE))

    def test_beyond_cap_object_refused(self) -> None:
        """A 32770-entry object trips the same width cap."""
        doc = _wide_object(NEW_WIDTH + 2)
        self.assertLess(len(doc), TEXT_CAP)
        self.assertEqual(
            _preflight(doc, NEW_WIDTH), ("uncovered", WIDTH_NEEDLE))

    def test_depth_and_text_caps_unchanged(self) -> None:
        """Depth/text over-caps still refuse with their own needles."""
        self.assertEqual(
            _preflight("[" * (DEPTH + 1) + "]" * (DEPTH + 1), NEW_WIDTH),
            ("uncovered", DEPTH_NEEDLE))
        self.assertEqual(
            _preflight('"' + "a" * TEXT_CAP + '"', NEW_WIDTH),
            ("uncovered", TEXT_NEEDLE))

    def test_corrupt_wide_docs_fail_closed(self) -> None:
        """Truncated/unclosed wide docs are Fail, not Pass/Uncovered."""
        wide = _wide_array(3000)
        cases = {
            "truncated-wide": wide[:-1],
            "unclosed-wide": "[" * 600 + "0" + "]" * 599,
        }
        for name, doc in cases.items():
            with self.subTest(name=name):
                # Truncations/unclosed docs are unbalanced: Fail, never
                # Uncovered and never Pass.
                self.assertEqual(_preflight(doc, NEW_WIDTH)[0], "fail")

    def test_hard_cap_source_pins(self) -> None:
        """The Haskell gate keeps a finite width bound (fail-closed)."""
        source = CANONICAL_VALIDATE.read_text(encoding="utf-8")
        match = re.search(r"count >= (\d+)", source)
        self.assertIsNotNone(match)
        assert match is not None
        bound = int(match.group(1))
        self.assertLess(bound, 100000,
                        "width bound must stay a hard finite cap")
        self.assertGreater(bound, OLD_WIDTH)


class PixelCanonWidthGateNegative(unittest.TestCase):
    """The real compiled gate refuses over-cap and corrupt inputs."""

    @classmethod
    def setUpClass(cls) -> None:
        ghc = ghc_binary()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/ghc)")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="pixel-canon-width-neg-")
        tmp = Path(cls._tmp.name)
        probe = tmp / "CanonWidthProbe.hs"
        probe.write_text(PROBE_SOURCE, encoding="utf-8")
        outdir = tmp / "obj"
        bindir = tmp / "bin"
        docs = tmp / "docs"
        outdir.mkdir()
        bindir.mkdir()
        docs.mkdir()
        wide = _wide_array(3000)
        cls.cases = {
            "over-width": _wide_array(NEW_WIDTH + 2),
            "over-depth": "[" * (DEPTH + 1) + "]" * (DEPTH + 1),
            "over-text": '"' + "a" * TEXT_CAP + '"',
            "truncated-wide": wide[:-1],
            "bad-escape": '[\"\\x\"]',
            "bom-prefix": "\ufeff" + wide,
        }
        paths = []
        for name, text in cls.cases.items():
            path = docs / (name + ".json")
            path.write_text(text, encoding="utf-8")
            paths.append(str(path))
        cls.binary = build_probe(ghc, probe, outdir, bindir)
        proc = subprocess.run(
            [str(cls.binary)] + paths,
            capture_output=True, text=True, timeout=280, cwd=str(ROOT),
        )
        assert proc.returncode == 0, proc.stderr[-2000:]
        cls.verdicts = dict(
            line.split(":", 1) for line in proc.stdout.splitlines())

    @classmethod
    def tearDownClass(cls) -> None:
        if hasattr(cls, "_tmp"):
            cls._tmp.cleanup()

    def _verdict_for(self, name: str) -> str:
        for path, verdict in self.verdicts.items():
            if path.endswith("/" + name + ".json"):
                return verdict
        self.fail("no probe output for " + name)
        raise AssertionError("unreachable")

    def test_real_gate_refuses_over_width(self) -> None:
        verdict = self._verdict_for("over-width")
        self.assertTrue(verdict.startswith("uncovered: "),
                        "want uncovered, got " + verdict)
        self.assertIn(WIDTH_NEEDLE, verdict)

    def test_real_gate_refuses_over_depth(self) -> None:
        verdict = self._verdict_for("over-depth")
        self.assertTrue(verdict.startswith("uncovered: "),
                        "want uncovered, got " + verdict)
        self.assertIn(DEPTH_NEEDLE, verdict)

    def test_real_gate_refuses_over_text(self) -> None:
        verdict = self._verdict_for("over-text")
        self.assertTrue(verdict.startswith("uncovered: "),
                        "want uncovered, got " + verdict)
        self.assertIn(TEXT_NEEDLE, verdict)

    def test_real_gate_fails_corrupt(self) -> None:
        for name in ("bad-escape", "bom-prefix", "truncated-wide"):
            with self.subTest(name=name):
                verdict = self._verdict_for(name)
                self.assertTrue(verdict.startswith("fail: "),
                                "want fail, got " + verdict)


if __name__ == "__main__":
    unittest.main()
