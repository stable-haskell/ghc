#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the wave 210 JSTG case/schema totality pass (Goal 0037).

Audit (observed, stripped-code scan of the two owned modules): neither
``CaseValidate.hs`` nor ``SchemaValidate.hs`` calls a partial Prelude
function (no ``head``/``tail``/``init``/``last``/``fromJust``/``!!``/``read``;
``readMaybe`` is total and stays). ``CaseValidate`` already uses the
portable strict-fold idiom (``import qualified Data.List (foldl')`` +
``Data.List.foldl'``). The one genuine defect was in ``SchemaValidate``:
its JSON-number ``decimal`` helper folded with lazy ``foldl`` (thunk
chain on long digit runs), while the sibling convention is strict
qualified ``Data.List.foldl'``; the same module also bound a ``tail'``
local whose name collides with naive ``tail`` scanners.

Fix (owned ``native-hs/jstg/`` files only, semantics preserved):

* ``SchemaValidate.decimal`` goes through ``Data.List.foldl'`` with the
  qualified import (mirrors ``Validate``/``CaseValidate``);
* the ``tail'`` local in ``number`` is renamed to ``rest'`` (same
  binding shape, no Prelude ``tail`` token left in code).

Triad layout (INV-QUAL-007):

* regression: both owned modules compile under the strict gate on BOTH
  GHC 9.8.4 and GHC 9.14 with ``-hidir``/``-odir``/``-outputdir`` inside
  ``tempfile.TemporaryDirectory()`` (zero ``.hi``/``.o`` leaking into
  ``native-hs/``), the qualified-foldl' idiom is present in both files,
  zero bare-``foldl'``/lazy-``foldl``/partial tokens remain, and the
  committed case fixtures keep their exact verdicts;
* positive (``+``): valid case/alt/altcon/alttype fragments pass
  (including the empty-alts ``minItems: 0``, singleton and two-alt
  boundaries and the empty-binders alt), and valid schema fragments
  pass (``const`` incl. numeric-spelling equality, ``enum``,
  object+required+additionalProperties, vacuous ``$defs``-only schema);
* negative (``-``): malformed inputs refuse fail-closed without partial
  crashes (truncated JSON, non-object case, missing/extra keys, unknown
  alt head/type, missing rhs, unknown schema keyword, unresolved
  ``$ref``, document violations, duplicate JSON keys), and the source
  detectors keep refusing partial/bare-fold fixtures.
"""

from __future__ import annotations

import glob
import json
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
JSTG = ROOT / "native-hs" / "jstg"
CASE = JSTG / "CaseValidate.hs"
SCHEMA = JSTG / "SchemaValidate.hs"
OWNED = [CASE, SCHEMA]
CASE_FIXTURES = JSTG / "fixtures" / "case"

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]
STRICT_PACKAGES = ["-hide-all-packages", "-package", "base"]
JSTG_INCLUDE = ["-inative-hs/jstg"]

QUALIFIED_IMPORT = "import qualified Data.List (foldl')"

# A bare foldl' token: not preceded by a qualifier dot, word char or quote.
BARE_FOLDL_RE = re.compile(r"(?<![\w.'])foldl'")
# A lazy foldl token: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])foldl(?![\w'])")
# Partial Prelude tokens (word-shaped; readMaybe/Map lookups never match).
PARTIAL_RE = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
)

PROBE_HS = """-- SPDX-License-Identifier: Apache-2.0
module Main (main) where

import CaseValidate (Recurse, validateAlt, validateAltCon, validateAltType, validateCase)
import Jstg.Json (JVal (..), parseJson)
import SchemaValidate (validateSchema)
import System.Environment (getArgs)
import System.IO (IOMode (ReadMode), hGetContents', hSetEncoding, utf8, withFile)
import Validate (Verdict (..))

stub :: Recurse
stub (JObj kvs) =
  case lookup "e" kvs of
    Just (JStr e)
      | e == "lit" -> Pass
      | e `elem` ["app", "con", "op"] -> Pass
      | e `elem` ["case", "let", "let-no-escape", "tick"] ->
          Uncovered ("stub: recursive shape: " ++ e)
      | otherwise -> Uncovered ("stub: outside expression slice: " ++ e)
    _ -> Uncovered "stub: expression has no string e"
stub _ = Fail "stub: expression is not an object"

dispatch :: String -> JVal -> Verdict
dispatch "case" v = validateCase stub v
dispatch "alt" v = validateAlt stub v
dispatch "altcon" v = validateAltCon v
dispatch "alttype" v = validateAltType v
dispatch mode _ = Uncovered ("unknown mode: " ++ mode)

readDoc :: FilePath -> IO (Either String JVal)
readDoc path = do
  text <- withFile path ReadMode (\\h -> hSetEncoding h utf8 >> hGetContents' h)
  pure (parseJson text)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [mode, path] -> do
      result <- readDoc path
      case result of
        Left message -> putStrLn ("parse-fail: " ++ message)
        Right value -> putStrLn (show (dispatch mode value))
    ["schema", schemaPath, docPath] -> do
      schema <- readDoc schemaPath
      doc <- readDoc docPath
      case (schema, doc) of
        (Right s, Right d) -> putStrLn (show (validateSchema s d))
        (Left message, _) -> putStrLn ("parse-fail-schema: " ++ message)
        (_, Left message) -> putStrLn ("parse-fail-doc: " ++ message)
    _ -> putStrLn "usage: Probe MODE FILE | Probe schema SCHEMA DOC"
"""


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


def _code(path: Path) -> str:
    return strip_noise(path.read_text(encoding="utf-8"))


def _bare_foldl_hits(code: str) -> list[str]:
    return [line for line in code.splitlines()
            if QUALIFIED_IMPORT not in line and BARE_FOLDL_RE.search(line)]


def _lazy_foldl_hits(code: str) -> list[str]:
    return [line for line in code.splitlines() if LAZY_FOLDL_RE.search(line)]


def _partial_hits(code: str) -> list[str]:
    return [line.strip() for line in code.splitlines()
            if PARTIAL_RE.search(line)]


def _bang_hits(code: str) -> list[str]:
    return [line for line in code.splitlines() if "!!" in line]


def _ghcs() -> list[tuple[str, str]]:
    """(label, ghc) for BOTH required toolchains: devshell 9.8 + oracle 9.14."""
    found: list[tuple[str, str]] = []
    primary = shutil.which("ghc")
    if primary is not None:
        found.append(("devshell", primary))
    for cand in sorted(glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")):
        if all(cand != seen for _, seen in found):
            found.append(("oracle-9.14", cand))
    return found


def _ghc_version(ghc: str) -> str:
    try:
        proc = subprocess.run([ghc, "--version"], capture_output=True,
                              text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return "ghc-version-unknown"
    return (proc.stdout.strip() or proc.stderr.strip())


_PROBES: dict[str, dict] = {}


def _probe_for(label: str, ghc: str) -> Path:
    """Build the strict probe once per GHC; objects stay in a tempdir."""
    if label in _PROBES:
        entry = _PROBES[label]
        assert entry["returncode"] == 0, entry["log"][-6000:]
        return entry["binary"]
    tmp = tempfile.TemporaryDirectory(prefix="w210-jstg-total-")
    work = Path(tmp.name)
    (work / "src").mkdir()
    (work / "obj").mkdir()
    (work / "bin").mkdir()
    (work / "src" / "W210Probe.hs").write_text(PROBE_HS, encoding="utf-8")
    binary = work / "bin" / "w210-probe"
    build = subprocess.run(
        [ghc, "--make", "-O1"] + STRICT_FLAGS + STRICT_PACKAGES
        + JSTG_INCLUDE
        + [str(work / "src" / "W210Probe.hs"),
           "-outputdir", str(work / "obj"),
           "-hidir", str(work / "obj"), "-odir", str(work / "obj"),
           "-o", str(binary)],
        capture_output=True, text=True, timeout=900, cwd=str(ROOT))
    entry = {"tmp": tmp, "work": work, "binary": binary,
             "returncode": build.returncode,
             "log": (build.stdout + build.stderr)}
    _PROBES[label] = entry
    assert build.returncode == 0, (
        f"strict probe build failed on {label} ({ghc}):\n"
        + (build.stdout + build.stderr)[-6000:])
    assert binary.exists(), f"probe binary missing on {label}"
    return binary


def _run(binary: Path, *args: str) -> str:
    proc = subprocess.run([str(binary), *args], capture_output=True,
                          text=True, timeout=120, cwd=str(ROOT))
    assert proc.returncode == 0, proc.stderr[-2000:]
    return proc.stdout.strip()


def _scratch(work: Path, name: str, text: str) -> Path:
    path = work / name
    path.write_text(text, encoding="utf-8")
    return path


def _schema_doc(work: Path, name: str, schema: dict, doc) -> tuple[str, str]:
    """Write schema/doc fixtures; a str doc is already raw JSON text."""
    schema_path = _scratch(work, name + ".schema.json",
                           json.dumps(schema, sort_keys=True))
    if isinstance(doc, str):
        doc_path = _scratch(work, name + ".doc.json", doc)
    else:
        doc_path = _scratch(work, name + ".doc.json",
                            json.dumps(doc, sort_keys=True))
    return str(schema_path), str(doc_path)


def _fixture(*parts: str) -> str:
    return str(CASE_FIXTURES.joinpath(*parts))


class StrictMatrixTests(unittest.TestCase):
    def test_both_ghc_families_present(self) -> None:
        """The matrix needs BOTH GHC 9.8 (devshell) and GHC 9.14 (oracle)."""
        entries = _ghcs()
        versions = {label: _ghc_version(ghc) for label, ghc in entries}
        self.assertTrue(any("9.8" in version for version in versions.values()),
                        f"no GHC 9.8 toolchain: {versions}")
        self.assertTrue(any("9.14" in version for version in versions.values()),
                        f"no GHC 9.14 toolchain: {versions}")

    def test_strict_probe_builds_clean_on_both_ghcs(self) -> None:
        """Strict gate (-Wall -Werror + totality flags) builds the real
        modules on each toolchain; objects stay in the tempdir."""
        for label, ghc in _ghcs():
            with self.subTest(ghc=label):
                binary = _probe_for(label, ghc)
                self.assertTrue(binary.exists())

    def test_no_hi_o_under_native_hs(self) -> None:
        for label, ghc in _ghcs():
            with self.subTest(ghc=label):
                _probe_for(label, ghc)
        strays = [str(p) for p in JSTG.rglob("*.hi")] + \
                 [str(p) for p in JSTG.rglob("*.o")]
        self.assertEqual(strays, [])


class PositiveTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.probes = [(label, _probe_for(label, ghc))
                      for label, ghc in _ghcs()]
        assert cls.probes, "no GHC toolchains available"
        cls.work = _PROBES[cls.probes[0][0]]["work"]

    def _each_probe(self):
        for label, binary in self.probes:
            with self.subTest(ghc=label):
                yield binary

    def test_valid_case_fixtures_pass(self) -> None:
        for binary in self._each_probe():
            self.assertEqual(
                _run(binary, "case", _fixture("case-pos-empty-alts.json")),
                "Pass")
            self.assertEqual(
                _run(binary, "case", _fixture("case-pos-multi.json")),
                "Pass")

    def test_alt_boundaries_empty_singleton_and_two(self) -> None:
        multi = json.loads(
            Path(_fixture("case-pos-multi.json")).read_text(encoding="utf-8"))
        self.assertGreaterEqual(len(multi["alts"]), 1)
        work = self.work
        empty = json.loads(
            Path(_fixture("case-pos-empty-alts.json")).read_text(
                encoding="utf-8"))
        self.assertEqual(empty["alts"], [])
        one = dict(multi)
        one["alts"] = multi["alts"][:1]
        two = dict(multi)
        two["alts"] = multi["alts"][:1] * 2
        one_path = _scratch(work, "w210-one-alt.json", json.dumps(one))
        two_path = _scratch(work, "w210-two-alt.json", json.dumps(two))
        for binary in self._each_probe():
            self.assertEqual(_run(binary, "case", str(one_path)), "Pass")
            self.assertEqual(_run(binary, "case", str(two_path)), "Pass")

    def test_valid_fragments_pass(self) -> None:
        for binary in self._each_probe():
            self.assertEqual(
                _run(binary, "alt", _fixture("alt-pos-data.json")), "Pass")
            self.assertEqual(
                _run(binary, "altcon", _fixture("altcon-pos-data.json")),
                "Pass")
            self.assertEqual(
                _run(binary, "alttype", _fixture("alttype-pos-poly.json")),
                "Pass")

    def test_empty_binders_alt_passes(self) -> None:
        alt = json.loads(
            Path(_fixture("alt-pos-data.json")).read_text(encoding="utf-8"))
        alt["binders"] = []
        path = _scratch(self.work, "w210-empty-binders.json",
                        json.dumps(alt))
        for binary in self._each_probe():
            self.assertEqual(_run(binary, "alt", str(path)), "Pass")

    def test_valid_schema_fragments_pass(self) -> None:
        work = self.work
        legs = [
            ("w210-const", {"$defs": {}, "const": 1}, 1),
            ("w210-const-spelling", {"$defs": {}, "const": 1}, 1.0),
            ("w210-enum", {"$defs": {}, "enum": [1, "a", True]}, '"a"'),
            ("w210-obj",
             {"$defs": {}, "type": "object",
              "properties": {"x": {"$defs": {}, "type": "integer"}},
              "required": ["x"], "additionalProperties": False},
             {"x": 3}),
            ("w210-obj-bigint",
             {"$defs": {}, "type": "object",
              "properties": {"x": {"$defs": {}, "type": "integer"}}},
             {"x": 100000}),
            ("w210-vacuous", {"$defs": {}}, {}),
            ("w210-int", {"$defs": {}, "type": "integer"}, 1000),
        ]
        for binary in self._each_probe():
            for name, schema, doc in legs:
                with self.subTest(ghc=binary, leg=name):
                    paths = _schema_doc(work, name, schema, doc)
                    self.assertEqual(_run(binary, "schema", *paths), "Pass")


class NegativeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.probes = [(label, _probe_for(label, ghc))
                      for label, ghc in _ghcs()]
        assert cls.probes, "no GHC toolchains available"
        cls.work = _PROBES[cls.probes[0][0]]["work"]

    def _each_probe(self):
        for label, binary in self.probes:
            with self.subTest(ghc=label):
                yield binary

    def test_malformed_json_never_passes(self) -> None:
        work = self.work
        full = Path(_fixture("case-pos-multi.json")).read_text(
            encoding="utf-8")
        inputs = {
            "w210-empty.json": "",
            "w210-truncated.json": full[: len(full) // 2],
            "w210-array.json": "[0,1]",
        }
        for binary in self._each_probe():
            for name, text in inputs.items():
                with self.subTest(input=name):
                    verdict = _run(binary, "case",
                                   str(_scratch(work, name, text)))
                    self.assertTrue(
                        verdict.startswith("parse-fail")
                        or verdict.startswith("Fail")
                        or verdict.startswith("Uncovered"),
                        (name, verdict))
                    self.assertNotEqual(verdict, "Pass", name)

    def test_wrong_shape_case_refuses(self) -> None:
        for binary in self._each_probe():
            verdict = _run(binary, "case",
                           _fixture("case-neg-missing-alts.json"))
            self.assertTrue(verdict.startswith("Fail"), verdict)
            self.assertIn("missing key: alts", verdict)
            verdict = _run(binary, "case",
                           _fixture("case-neg-extra-key.json"))
            self.assertTrue(verdict.startswith("Fail"), verdict)
            self.assertIn("unexpected key: zzz", verdict)

    def test_wrong_shape_alt_family_refuses(self) -> None:
        for binary in self._each_probe():
            verdict = _run(binary, "altcon",
                           _fixture("altcon-neg-unknown-c.json"))
            self.assertTrue(verdict.startswith("Fail"), verdict)
            self.assertIn("unknown alt head kind", verdict)
            verdict = _run(binary, "alttype",
                           _fixture("alttype-neg-multi-missing-arity.json"))
            self.assertTrue(verdict.startswith("Fail"), verdict)
            self.assertIn("missing key: arity", verdict)
            verdict = _run(binary, "alt",
                           _fixture("alt-neg-missing-rhs.json"))
            self.assertTrue(verdict.startswith("Fail"), verdict)
            self.assertIn("missing key: rhs", verdict)

    def test_schema_refusals_fail_closed(self) -> None:
        work = self.work
        for binary in self._each_probe():
            paths = _schema_doc(work, "w210-neg-const",
                                {"$defs": {}, "const": 1}, 2)
            verdict = _run(binary, "schema", *paths)
            self.assertTrue(verdict.startswith("Fail"), verdict)
            self.assertIn("document violates", verdict)
            paths = _schema_doc(
                work, "w210-neg-required",
                {"$defs": {}, "type": "object", "required": ["x"]}, {})
            verdict = _run(binary, "schema", *paths)
            self.assertTrue(verdict.startswith("Fail"), verdict)
            paths = _schema_doc(work, "w210-neg-type",
                                {"$defs": {}, "type": "integer"}, '"1e3"')
            verdict = _run(binary, "schema", *paths)
            self.assertTrue(verdict.startswith("Fail"), verdict)
            paths = _schema_doc(
                work, "w210-neg-extra",
                {"$defs": {}, "type": "object",
                 "properties": {"x": {"$defs": {}, "type": "integer"}},
                 "additionalProperties": False},
                {"x": 3, "y": 1})
            verdict = _run(binary, "schema", *paths)
            self.assertTrue(verdict.startswith("Fail"), verdict)

    def test_schema_unsupported_stays_uncovered(self) -> None:
        work = self.work
        for binary in self._each_probe():
            paths = _schema_doc(work, "w210-neg-keyword",
                                {"$defs": {}, "futureKeyword": True},
                                {"x": 3})
            verdict = _run(binary, "schema", *paths)
            self.assertTrue(verdict.startswith("Uncovered"), verdict)
            self.assertIn("unsupported keyword futureKeyword", verdict)
            paths = _schema_doc(work, "w210-neg-ref",
                                {"$defs": {},
                                 "$ref": "#/$defs/missing"},
                                {"x": 3})
            verdict = _run(binary, "schema", *paths)
            self.assertTrue(verdict.startswith("Uncovered"), verdict)
            self.assertIn("unsupported/unresolved $ref", verdict)
            paths = _schema_doc(work, "w210-neg-dup",
                                {"$defs": {}, "const": 1},
                                '{"a": 1, "a": 2}')
            verdict = _run(binary, "schema", *paths)
            self.assertTrue(verdict.startswith("Uncovered"), verdict)
            self.assertIn("duplicate JSON keys", verdict)

    def test_detectors_refuse_partial_fixtures(self) -> None:
        self.assertTrue(_partial_hits("value = head xs"))
        self.assertTrue(_partial_hits("rest = tail xs"))
        self.assertTrue(_bang_hits("bad = xs !! k"))
        self.assertTrue(_bare_foldl_hits("bad = foldl' (+) 0 xs"))
        self.assertTrue(_lazy_foldl_hits("bad = foldl (+) 0 xs"))
        # Total lookalikes must NOT trip the detectors.
        self.assertEqual(_partial_hits("target = tailReference defs fields"),
                         [])
        self.assertEqual(_partial_hits("count = countTailReference seen"), [])
        self.assertEqual(
            _partial_hits(
                strip_noise('Left ("unknown alt head kind: " ++ c)')), [])
        self.assertEqual(_partial_hits("value = readMaybe raw"), [])
        self.assertEqual(
            _bare_foldl_hits("ok = Data.List.foldl' (+) 0 xs"), [])
        self.assertEqual(
            _lazy_foldl_hits("ok = Data.List.foldl' (+) 0 xs"), [])


class RegressionTests(unittest.TestCase):
    def test_qualified_foldl_idiom_in_both_modules(self) -> None:
        for path in OWNED:
            with self.subTest(module=path.name):
                text = path.read_text(encoding="utf-8")
                self.assertIn(QUALIFIED_IMPORT, text)
                self.assertIn("Data.List.foldl'", text)

    def test_decimal_uses_strict_fold(self) -> None:
        text = SCHEMA.read_text(encoding="utf-8")
        self.assertIn("decimal = Data.List.foldl'", text)

    def test_zero_bare_foldl(self) -> None:
        for path in OWNED:
            with self.subTest(module=path.name):
                self.assertEqual(_bare_foldl_hits(_code(path)), [])

    def test_zero_lazy_foldl(self) -> None:
        for path in OWNED:
            with self.subTest(module=path.name):
                self.assertEqual(_lazy_foldl_hits(_code(path)), [])

    def test_zero_partial_prelude(self) -> None:
        for path in OWNED:
            with self.subTest(module=path.name):
                self.assertEqual(_partial_hits(_code(path)), [])

    def test_zero_bang(self) -> None:
        for path in OWNED:
            with self.subTest(module=path.name):
                self.assertEqual(_bang_hits(_code(path)), [])

    def test_committed_fixtures_keep_verdicts(self) -> None:
        for label, ghc in _ghcs():
            with self.subTest(ghc=label):
                binary = _probe_for(label, ghc)
                self.assertEqual(
                    _run(binary, "case", _fixture("case-pos-empty-alts.json")),
                    "Pass")
                self.assertTrue(
                    _run(binary, "case",
                         _fixture("case-neg-missing-alts.json")
                         ).startswith("Fail"))
                self.assertTrue(
                    _run(binary, "altcon",
                         _fixture("altcon-neg-unknown-c.json")
                         ).startswith("Fail"))

    def test_zero_hi_o_under_native_hs(self) -> None:
        strays = [str(p) for p in JSTG.rglob("*.hi")] + \
                 [str(p) for p in JSTG.rglob("*.o")]
        self.assertEqual(strays, [])

    def test_harness_pins_tempdir_outputdir(self) -> None:
        text = Path(__file__).read_text(encoding="utf-8")
        for needle in ('"-outputdir"', '"-hidir"', '"-odir"',
                       "tempfile.TemporaryDirectory"):
            self.assertIn(needle, text)

    def test_harness_pins_strict_flags(self) -> None:
        text = Path(__file__).read_text(encoding="utf-8")
        for flag in ('"-Wall"', '"-Werror"', '"-Wcompat"',
                     '"-Wincomplete-uni-patterns"',
                     '"-Wincomplete-record-updates"',
                     '"-Widentities"', '"-Wredundant-constraints"'):
            self.assertIn(flag, text, "strict flag missing: " + flag)


if __name__ == "__main__":
    unittest.main()


