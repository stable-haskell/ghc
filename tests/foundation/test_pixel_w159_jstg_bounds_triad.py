#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the pixel JSTG bounds-agreement P0 fix (w159).

Live defect shape: the w156 canonical-width fix raised the
``CanonicalValidate`` preflight width 2048 -> 32768 commas, but the
tree decoder's *default* envelope stayed at ``envMaxWidth = 2049``
(``native-hs/jstg/Jstg/Ast.hs``). Any valid pinned-frontend document
carrying 2050..32768 elements in one container therefore passed the
canonical text gate yet was refused by ``readAstDoc`` under the
default envelope -- gate disagreement on a valid document, with no
DoS protection gained (fuel/text/depth caps already bound the total).

Fix (``native-hs/jstg/`` only): ``defaultAstEnvelope`` now carries
``envMaxWidth = 32768``, mirroring the preflight (see Note [Canonical
validation bounds] and Note [Sequential statement chains and
container depth] in ``native-hs/jstg/CanonicalValidate.hs``);
``AstCheck`` boundary legs move 2049/2050 -> 32768/32769.

Fuel/width/depth audit (encoded below, not just asserted):

* fuel (65536 opens+commas) vs width (32768 commas): a 32768-entry
  all-scalar container costs 32768 fuel and the largest admittable
  32768-comma container costs 32769 fuel, so width binds before fuel
  on single-container extremes -- no valid 32768-element container
  false-exhausts. ``CmmSwitchTest64`` (64 arms) costs hundreds of
  fuel; the 18,508-wide ``GHC.Internal.Classes`` boot peak costs
  ~18509 fuel and ~37 KiB text (both in-cap for the ordinary gate,
  and 18508 entries fit the decoder too).
* Only multi-giant documents past the fuel budget (e.g. two
  max-width containers = 65538 fuel) exhaust fuel first -- still
  refused fail-closed with the byte-identical
  ``canonical container depth/token bound exceeded`` Uncovered
  needle. A 12.4 MB ``GHC.Internal.Classes``-scale document exceeds
  the 1 MiB text cap first and routes to the boot pipeline
  (``decodeBootCanonical`` + boot envelope + ``validateBootSchema``),
  never to fuel exhaustion in the ordinary gate.
* The decoder counts *entries* per container while the preflight
  counts *commas*: both caps are 32768, so they agree on every
  document up to 32768 entries. A 32769-entry scalar container is the
  single documented edge where the preflight admits (32768 commas)
  and the decoder refuses fail-closed -- pinned honestly, not hidden.

``Jstg.Json`` / ``SchemaValidate`` / ``ScopeValidate`` StaticPtr and
unarised-primitive audit: JSTG has no StaticPtr info-table node and
no unarised literal beyond the coupled ``tagToEnum#`` + result
tycon rule. Unknown op/expression shapes (e.g. a hypothetical
``staticptr`` info-table primop) stay fail-closed at every layer:
``readAstDoc`` refuses them (``Left``), ``ScopeValidate`` refuses
unknown expression kinds (``Uncovered``), and the closed
``SchemaValidate`` world refuses unknown keywords/refs
(``Uncovered``) -- never silent admission. The unarised
``tagToEnum#`` coupling is mirrored in ``Jstg.Ast`` and
``MetadataValidate`` (V6.6): present exactly on ``tagToEnum#``.

* regression: a 2050-element container (refused by the retired 2049
  decoder bound, admitted after the fix) proves the exact live
  failure shape is repaired; the gate sources pin the new bound,
  the Notes, and the byte-identical refusal needles;
* positive (``+``): valid wide-but-real containers (2050/18508/
  32768 entries, a 64-arm switch shape, foreign-static and
  ``tagToEnum#`` op docs) validate under the mirrored gates and the
  real compiled ``CanonicalValidate`` + ``readAstDoc`` +
  ``ScopeValidate`` probe; fuel/text arithmetic shows no false
  exhaustion on valid 32768-element containers;
* negative (``-``): over-cap wide containers (32769 decoder entries,
  32770 canonical commas), over-depth nests, over-length texts,
  corrupt docs, unknown StaticPtr-ish op/expression shapes, and a
  ``tagToEnum#`` missing its result tycon all refuse
  deterministically with the exact historical needles/classes --
  never ``Pass``, never silent truncation.

No new flags, no ``benchmarks/suite`` changes, no benchmark-name
special-casing (INV-QUAL-006/008): every bound is general and the
evidence is shape-based, never input-name-based.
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
AST_HS = JSTG / "Jstg" / "Ast.hs"
AST_CHECK = JSTG / "AstCheck.hs"
SCHEMA_VALIDATE = JSTG / "SchemaValidate.hs"
SCOPE_VALIDATE = JSTG / "ScopeValidate.hs"
JSON_HS = JSTG / "Jstg" / "Json.hs"

# The exact historical refusal needles. The fix must not rename them:
# over-cap inputs still report these byte-identical diagnostics.
WIDTH_NEEDLE = "canonical container width/token bound exceeded"
DEPTH_NEEDLE = "canonical container depth/token bound exceeded"
TEXT_NEEDLE = "canonical text length bound exceeded"
DECODER_WIDTH_NEEDLE = "AST decoder container width bound exceeded"

# Revised bounds (each asserted verbatim against its owning source).
NEW_WIDTH = 32768
OLD_DECODER_WIDTH = 2049
OLD_CANON_WIDTH = 2048
FUEL = 65536
DEPTH = 2048
TEXT_CAP = 1048576

# Real pinned-frontend width evidence: the largest boot-archive
# module (GHC.Internal.Classes) is 18,508 wide per Jstg/Ast.hs, and
# the live CmmSwitchTest64 case carries 64 switch arms.
BOOT_PEAK_WIDTH = 18508
SWITCH_ARMS = 64


def _wide_trues(entries: int) -> str:
    return "[" + ",".join(["true"] * entries) + "]"


def _preflight(text: str, width: int) -> tuple[str, str]:
    """Mirror ``CanonicalValidate.preflight`` with a width parameter.

    Returns ("pass"|"fail"|"uncovered", reason). Only the bound
    refusals are modeled; malformed docs classify by shape.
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


def _lex_stats(text: str) -> tuple[int, int, int]:
    """Mirror the preflight counter: (max_depth, fuel, max_commas)."""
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


def _decoder_mirror(entries: int, width: int) -> str:
    """Mirror the decoder per-container entry cap (``requires`` PoV)."""
    return "pass" if entries <= width else "uncovered"


# Minimal canonical envelope builders (keys in code-point order, as
# the canonical gate requires). Mirrors the PixelJstgValidatePerfCheck
# validMin shape plus a spliced wide ``requires`` header.
def _global_ident(name: str) -> str:
    return ('{"entity":"binding","module":"M","name":"%s","ns":"v",'
            '"unit":"main"}' % name)


def _top_entry(name: str, body: str) -> str:
    return ('{"binder":{"exported":true,"id":%s,"reps":["lifted"]},'
            '"rhs":{"args":[],"body":%s,"ccs":"dont-care","free":[],'
            '"kind":"closure","update":"reentrant"}}'
            % (_global_ident(name), body))


def _envelope_doc(bindings: str, requires: str) -> str:
    return ('{"bindings":%s,"constructors":[],"externals":[],'
            '"format":"jstg","interface":{"hash":"%s","imports":[]},'
            '"module":{"name":"M","unit":"main"},"opt":"O1",'
            '"opt_flags":[],"producer":{"frontend":"ghc","ghc":"9.14"},'
            '"profile":{"jstg_abi":"jstg-2.2-draft",'
            '"machine_model":"jvm64","profile_id":"p",'
            '"source_profile":"s","word_bits":64},'
            '"requires":%s,"tycons":[],"version":"2.2-draft"}'
            % (bindings, "0" * 32, requires))


_LIT_NULL = '{"e":"lit","lit":{"l":"null-addr"}}'
_MIN_BINDINGS = '[{"binds":[%s],"kind":"bind","rec":false}]' % _top_entry(
    "f", _LIT_NULL)


def _op_body(op: str, args: str, extra: str = "") -> str:
    return ('{"args":%s,"e":"op","op":%s,"result_reps":["lifted"]%s}'
            % (args, op, extra))


_TYCON_T = '{"entity":"tycon","module":"M","name":"T","ns":"t","unit":"main"}'


class PixelW159BoundsRegression(unittest.TestCase):
    """The exact live failure shape now passes; needles are stable."""

    def test_old_decoder_bound_refused_live_shape(self) -> None:
        """A 2050-entry container exceeds the retired 2049 decoder cap."""
        doc = _envelope_doc(_MIN_BINDINGS, _wide_trues(2050))
        self.assertEqual(_preflight(doc, NEW_WIDTH), ("pass", ""))
        self.assertEqual(_decoder_mirror(2050, OLD_DECODER_WIDTH),
                         "uncovered")

    def test_source_pins_new_decoder_width(self) -> None:
        """Both decoder envelopes carry the revised finite width bound."""
        text = AST_HS.read_text(encoding="utf-8")
        self.assertEqual(text.count("envMaxWidth = %d" % NEW_WIDTH), 2)
        self.assertNotIn("envMaxWidth = %d" % OLD_DECODER_WIDTH, text)

    def test_astcheck_legs_track_new_bound(self) -> None:
        """The decoder boundary legs moved 2049/2050 -> 32768/32769."""
        text = AST_CHECK.read_text(encoding="utf-8")
        self.assertIn("width32768-decoder-boundary", text)
        self.assertIn("width32769-decoder-refusal", text)
        self.assertNotIn("width2049-decoder-boundary", text)
        self.assertNotIn("width2050-decoder-refusal", text)

    def test_canonical_note_records_agreement(self) -> None:
        """The width fix is justified in the named Notes (w156 pins kept)."""
        text = CANONICAL_VALIDATE.read_text(encoding="utf-8")
        self.assertIn("Note [Canonical validation bounds]", text)
        self.assertIn("See Note [Canonical validation bounds]", text)
        self.assertIn("CmmSwitchTest64", text)
        self.assertIn("both the default and", text)

    def test_decoder_note_records_fuel_audit(self) -> None:
        """The default envelope documents the fuel-before-width finding."""
        text = AST_HS.read_text(encoding="utf-8")
        self.assertIn("Note [Canonical validation bounds]", text)
        self.assertIn("costs 32768 fuel", text)
        self.assertIn("single documented edge", text)

    def test_refusal_needles_byte_stable(self) -> None:
        """Over-cap inputs report the exact historical diagnostics."""
        canon = CANONICAL_VALIDATE.read_text(encoding="utf-8")
        self.assertIn('Uncovered "%s"' % WIDTH_NEEDLE, canon)
        self.assertIn('Uncovered "%s"' % DEPTH_NEEDLE, canon)
        self.assertIn('Uncovered "%s"' % TEXT_NEEDLE, canon)
        ast = AST_HS.read_text(encoding="utf-8")
        self.assertIn('"%s"' % DECODER_WIDTH_NEEDLE, ast)


class PixelW159BoundsFuelPositive(unittest.TestCase):
    """Fuel/width/depth arithmetic: no false exhaustion on valid docs."""

    def test_max_container_costs_less_than_fuel(self) -> None:
        """A 32768-entry scalar container costs 32768 fuel < 65536."""
        doc = _wide_trues(NEW_WIDTH)
        _, fuel, commas = _lex_stats(doc)
        self.assertEqual(commas, NEW_WIDTH - 1)
        self.assertEqual(fuel, NEW_WIDTH)
        self.assertLess(fuel, FUEL)
        self.assertLess(len(doc), TEXT_CAP)
        self.assertEqual(_preflight(doc, NEW_WIDTH), ("pass", ""))

    def test_cmm_switch_shape_costs_hundreds_of_fuel(self) -> None:
        """The 64-arm CmmSwitchTest64 shape is nowhere near any cap."""
        doc = '{"alts":[%s],"e":"case"}' % ",".join(["0"] * SWITCH_ARMS)
        depth, fuel, commas = _lex_stats(doc)
        self.assertEqual(commas, SWITCH_ARMS - 1)
        self.assertLess(fuel, 1000)
        self.assertLess(depth, 10)
        self.assertEqual(_preflight(doc, NEW_WIDTH), ("pass", ""))

    def test_boot_peak_fits_all_ordinary_caps(self) -> None:
        """The 18,508-wide boot peak fits text, fuel and decoder caps."""
        doc = _wide_trues(BOOT_PEAK_WIDTH)
        _, fuel, _ = _lex_stats(doc)
        self.assertLess(fuel, FUEL)
        self.assertLess(len(doc), TEXT_CAP)
        self.assertEqual(_preflight(doc, NEW_WIDTH), ("pass", ""))
        self.assertEqual(_decoder_mirror(BOOT_PEAK_WIDTH, NEW_WIDTH),
                         "pass")

    def test_fuel_binds_before_width_on_multi_giant(self) -> None:
        """A multi-giant doc exhausts fuel first, with the old needle.

        Two ~32766-entry siblings plus a trailing empty array consume
        exactly the 65536 budget before the trailing ``[`` is scanned,
        so the open itself is refused (depth/fuel needle) while every
        container stays within its width cap and depth stays at 2.
        """
        doc = ("[" + _wide_trues(32767) + ","
               + _wide_trues(32766) + ",[]]")
        _, fuel, _ = _lex_stats(doc)
        self.assertGreater(fuel, FUEL)
        self.assertEqual(_preflight(doc, NEW_WIDTH),
                         ("uncovered", DEPTH_NEEDLE))

    def test_huge_real_module_routes_to_boot_pipeline(self) -> None:
        """A 12.4 MB GHC.Internal.Classes-scale doc trips text, not fuel."""
        self.assertGreater(12 * 1024 * 1024, TEXT_CAP)
        doc = '"' + "a" * (TEXT_CAP + 100 - 2) + '"'
        self.assertGreater(len(doc), TEXT_CAP)
        self.assertEqual(_preflight(doc, NEW_WIDTH),
                         ("uncovered", TEXT_NEEDLE))


PROBE_SOURCE = """-- SPDX-License-Identifier: Apache-2.0
-- | Minimal verdict probe for the w159 bounds triad: prints one
-- verdict line per input file (canonical class, decoder outcome,
-- scope class). Test-only; not shipped.
module Main where

import CanonicalValidate (validateCanonical)
import Jstg.Ast (readAstDoc)
import Jstg.Json (parseJson)
import ScopeValidate (validateScope)
import System.Environment (getArgs)
import System.IO (IOMode (ReadMode), hGetContents', hSetEncoding, stdout, utf8, withFile)
import Validate (Verdict (..))

readText :: FilePath -> IO String
readText path = withFile path ReadMode (\\handle -> hSetEncoding handle utf8 >> hGetContents' handle)

canonClass :: Verdict -> String
canonClass Pass = "pass"
canonClass (Fail message) = "fail:" ++ message
canonClass (Uncovered message) = "uncovered:" ++ message

astClass :: String -> String
astClass text = case parseJson text of
  Left message -> "parse-fail:" ++ message
  Right value -> case readAstDoc value of
    Left message -> "left:" ++ message
    Right _ -> "right"

scopeClass :: String -> String
scopeClass text = case parseJson text of
  Left message -> "parse-fail:" ++ message
  Right value -> canonClass (validateScope value)

report :: FilePath -> IO ()
report path = do
  text <- readText path
  putStrLn (path ++ "|canon=" ++ canonClass (validateCanonical text)
    ++ "|ast=" ++ astClass text ++ "|scope=" ++ scopeClass text)

main :: IO ()
main = do
  hSetEncoding stdout utf8
  getArgs >>= mapM_ report
"""


def _foreign_static_body() -> str:
    return _op_body(
        '{"conv":"capi","is_function":false,"k":"foreign","label":"f",'
        '"safety":"unsafe","target":"static"}', "[]")


def _tag_to_enum_body(with_tycon: bool) -> str:
    extra = ',"result_tycon":%s' % _TYCON_T if with_tycon else ""
    return _op_body('{"k":"primop","name":"tagToEnum#"}',
                    '[{"var":%s}]' % _global_ident("g"), extra)


def _bindings_two(top_f_body: str) -> str:
    entry_g = _top_entry("g", _LIT_NULL)
    entry_f = _top_entry("f", top_f_body)
    return '[{"binds":[%s,%s],"kind":"bind","rec":true}]' % (entry_f, entry_g)


def ghc_binary() -> str | None:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    return shutil.which("ghc")


def build_probe(ghc: str, target: Path, outdir: Path,
                bindir: Path) -> Path:
    env = dict(os.environ)
    binary = bindir / target.stem
    cmd = [ghc, "--make", "-Wall", "-Werror", "-Wcompat",
           "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
           "-Widentities", "-Wredundant-constraints",
           "-hide-all-packages", "-package", "base",
           "-inative-hs/jstg",
           str(target), "-outputdir", str(outdir), "-o", str(binary)]
    proc = subprocess.run(cmd, capture_output=True, text=True, timeout=280,
                          cwd=str(ROOT), env=env)
    assert proc.returncode == 0, (
        "%s fails the lane gate:\\n%s" % (target.name, proc.stderr[-3000:]))
    return binary


class PixelW159BoundsGatePositive(unittest.TestCase):
    """The real compiled gates admit valid wide documents."""

    @classmethod
    def setUpClass(cls) -> None:
        ghc = ghc_binary()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/ghc)")
        cls._tmp = tempfile.TemporaryDirectory(prefix="pixel-w159-bounds-")
        tmp = Path(cls._tmp.name)
        probe = tmp / "W159BoundsProbe.hs"
        probe.write_text(PROBE_SOURCE, encoding="utf-8")
        outdir = tmp / "obj"
        bindir = tmp / "bin"
        docs = tmp / "docs"
        outdir.mkdir()
        bindir.mkdir()
        docs.mkdir()
        fuel_doc = ("[" + _wide_trues(32767) + ","
                    + _wide_trues(32766) + ",[]]")
        cls.cases = {
            "doc-min": _envelope_doc(_MIN_BINDINGS, "[]"),
            "doc-wide-2050": _envelope_doc(_MIN_BINDINGS,
                                           _wide_trues(2050)),
            "doc-wide-18508": _envelope_doc(_MIN_BINDINGS,
                                            _wide_trues(BOOT_PEAK_WIDTH)),
            "doc-wide-32768": _envelope_doc(_MIN_BINDINGS,
                                            _wide_trues(NEW_WIDTH)),
            "doc-op-static": _envelope_doc(_MIN_BINDINGS,
                                           "[]").replace(
                                               _LIT_NULL,
                                               _foreign_static_body(), 1),
            "doc-op-tagToEnum": _envelope_doc(
                _bindings_two(_tag_to_enum_body(True)), "[]"),
            "doc-fuel-multi-giant": fuel_doc,
            "doc-text-cap": '"' + "a" * (TEXT_CAP + 100 - 2) + '"',
            "doc-depth-2049": "[" * (DEPTH + 1) + "]" * (DEPTH + 1),
        }
        paths = []
        for name, text in cls.cases.items():
            path = docs / (name + ".json")
            path.write_text(text, encoding="utf-8")
            paths.append(str(path))
        cls.binary = build_probe(ghc, probe, outdir, bindir)
        proc = subprocess.run([str(cls.binary)] + paths, capture_output=True,
                              text=True, timeout=280, cwd=str(ROOT))
        assert proc.returncode == 0, proc.stderr[-2000:]
        cls.verdicts: dict[str, str] = {}
        for line in proc.stdout.splitlines():
            parts = line.split("|")
            cls.verdicts[Path(parts[0]).stem] = "|".join(parts[1:])

    @classmethod
    def tearDownClass(cls) -> None:
        if hasattr(cls, "_tmp"):
            cls._tmp.cleanup()

    def _verdict_for(self, name: str) -> str:
        self.assertIn(name, self.verdicts, "no probe output for " + name)
        return self.verdicts[name]

    def test_real_gate_admits_min_doc(self) -> None:
        self.assertEqual(self._verdict_for("doc-min"),
                         "canon=pass|ast=right|scope=pass")

    def test_real_gate_admits_live_shape(self) -> None:
        """The 2050-entry doc: refused pre-fix, admitted after."""
        self.assertEqual(self._verdict_for("doc-wide-2050"),
                         "canon=pass|ast=right|scope=pass")

    def test_real_gate_admits_boot_peak(self) -> None:
        self.assertEqual(self._verdict_for("doc-wide-18508"),
                         "canon=pass|ast=right|scope=pass")

    def test_real_gate_admits_max_width(self) -> None:
        self.assertEqual(self._verdict_for("doc-wide-32768"),
                         "canon=pass|ast=right|scope=pass")

    def test_real_gate_admits_foreign_static(self) -> None:
        """Foreign-static info-table ops stay admitted."""
        self.assertEqual(self._verdict_for("doc-op-static"),
                         "canon=pass|ast=right|scope=pass")

    def test_real_gate_admits_tag_to_enum(self) -> None:
        """Unarised tagToEnum# with its result tycon stays admitted."""
        self.assertEqual(self._verdict_for("doc-op-tagToEnum"),
                         "canon=pass|ast=right|scope=pass")

    def test_real_gate_fuel_refusal_matches_mirror(self) -> None:
        """The multi-giant doc trips fuel with the historical needle."""
        verdict = self._verdict_for("doc-fuel-multi-giant")
        self.assertIn("canon=uncovered:" + DEPTH_NEEDLE, verdict)

    def test_real_gate_text_cap_matches_mirror(self) -> None:
        verdict = self._verdict_for("doc-text-cap")
        self.assertIn("canon=uncovered:" + TEXT_NEEDLE, verdict)

    def test_real_gate_depth_refusal_matches_mirror(self) -> None:
        verdict = self._verdict_for("doc-depth-2049")
        self.assertIn("canon=uncovered:" + DEPTH_NEEDLE, verdict)


class PixelW159BoundsGateNegative(unittest.TestCase):
    """Over-cap and unknown-shape inputs refuse deterministically."""

    @classmethod
    def setUpClass(cls) -> None:
        ghc = ghc_binary()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/ghc)")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="pixel-w159-bounds-neg-")
        tmp = Path(cls._tmp.name)
        probe = tmp / "W159BoundsProbeNeg.hs"
        probe.write_text(PROBE_SOURCE, encoding="utf-8")
        outdir = tmp / "obj"
        bindir = tmp / "bin"
        docs = tmp / "docs"
        outdir.mkdir()
        bindir.mkdir()
        docs.mkdir()
        unknown_op = _op_body('{"k":"staticptr","name":"x"}', "[]")
        cls.cases = {
            "doc-wide-32769": _envelope_doc(_MIN_BINDINGS,
                                            _wide_trues(NEW_WIDTH + 1)),
            "doc-wide-32770": _envelope_doc(_MIN_BINDINGS,
                                            _wide_trues(NEW_WIDTH + 2)),
            "doc-op-unknown": _envelope_doc(_MIN_BINDINGS,
                                            "[]").replace(
                                                _LIT_NULL, unknown_op, 1),
            "doc-op-tagToEnum-no-tycon": _envelope_doc(
                _bindings_two(_tag_to_enum_body(False)), "[]"),
            "doc-expr-unknown": _envelope_doc(_MIN_BINDINGS,
                                              "[]").replace(
                                                  _LIT_NULL,
                                                  '{"e":"staticptr"}', 1),
            "doc-dup-keys": '{"bindings":[],"bindings":[]}',
        }
        truncated = _envelope_doc(_MIN_BINDINGS, "[]")[:120]
        cls.cases["doc-truncated"] = truncated
        paths = []
        for name, text in cls.cases.items():
            path = docs / (name + ".json")
            path.write_text(text, encoding="utf-8")
            paths.append(str(path))
        cls.binary = build_probe(ghc, probe, outdir, bindir)
        proc = subprocess.run([str(cls.binary)] + paths, capture_output=True,
                              text=True, timeout=280, cwd=str(ROOT))
        assert proc.returncode == 0, proc.stderr[-2000:]
        cls.verdicts: dict[str, str] = {}
        for line in proc.stdout.splitlines():
            parts = line.split("|")
            cls.verdicts[Path(parts[0]).stem] = "|".join(parts[1:])

    @classmethod
    def tearDownClass(cls) -> None:
        if hasattr(cls, "_tmp"):
            cls._tmp.cleanup()

    def _verdict_for(self, name: str) -> str:
        self.assertIn(name, self.verdicts, "no probe output for " + name)
        return self.verdicts[name]

    def test_decoder_refuses_32769_entries(self) -> None:
        """The single documented edge: preflight admits 32768 commas,
        the entry-counting decoder refuses 32769 entries fail-closed."""
        verdict = self._verdict_for("doc-wide-32769")
        self.assertIn("canon=pass", verdict)
        self.assertIn("ast=left:" + DECODER_WIDTH_NEEDLE, verdict)

    def test_canonical_refuses_32770_entries(self) -> None:
        """32769 commas trip the text gate with the historical needle."""
        verdict = self._verdict_for("doc-wide-32770")
        self.assertIn("canon=uncovered:" + WIDTH_NEEDLE, verdict)
        self.assertIn("ast=left:" + DECODER_WIDTH_NEEDLE, verdict)

    def test_decoder_refuses_unknown_staticptr_op(self) -> None:
        """A StaticPtr-ish info-table op is refused, never admitted."""
        verdict = self._verdict_for("doc-op-unknown")
        self.assertIn("canon=pass", verdict)
        self.assertIn("ast=left:unknown operation kind", verdict)

    def test_decoder_refuses_tag_to_enum_without_tycon(self) -> None:
        """The unarised tagToEnum# coupling is enforced, not advisory."""
        verdict = self._verdict_for("doc-op-tagToEnum-no-tycon")
        self.assertIn("canon=pass", verdict)
        self.assertIn(
            "ast=left:result_tycon is present exactly on tagToEnum#",
            verdict)

    def test_scope_refuses_unknown_staticptr_expr(self) -> None:
        """Scope stays fail-closed on unknown expression kinds."""
        verdict = self._verdict_for("doc-expr-unknown")
        self.assertIn("canon=pass", verdict)
        self.assertIn("ast=left:unknown expression tag", verdict)
        self.assertIn("scope=uncovered:V4.1", verdict)
        self.assertIn("unknown expression kind", verdict)

    def test_corrupt_docs_fail_closed(self) -> None:
        """Duplicate keys and truncation fail, never Pass."""
        dup = self._verdict_for("doc-dup-keys")
        self.assertIn("canon=fail:V1.1:", dup)
        self.assertIn("ast=left:duplicated object key", dup)
        self.assertIn("scope=uncovered:V4.1", dup)
        truncated = self._verdict_for("doc-truncated")
        self.assertIn("canon=fail:V1.1:", truncated)
        self.assertIn("ast=parse-fail:", truncated)
        self.assertIn("scope=parse-fail:", truncated)

    def test_schema_world_stays_closed(self) -> None:
        """SchemaValidate admits no unknown keyword, ref or shape."""
        text = SCHEMA_VALIDATE.read_text(encoding="utf-8")
        for needle in ("unsupported keyword", "unsupported/unresolved $ref",
                       "unsupported pattern", "unsupported type",
                       "schema evaluation step bound exceeded",
                       "input node/depth bound exceeded"):
            self.assertIn(needle, text)
        scope = SCOPE_VALIDATE.read_text(encoding="utf-8")
        self.assertIn("unknown expression kind", scope)
        self.assertIn("unknown rhs kind", scope)
        self.assertIn("V4.1 prerequisite/coverage:", scope)
        refs = JSON_HS.read_text(encoding="utf-8")
        self.assertIn("trailing characters after JSON document", refs)
