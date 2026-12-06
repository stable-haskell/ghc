#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the pixel JSTG scale P0 fix (w166).

Audit provenance (observed, not inferred): with the pinned GHC 9.14 the
maintained binaries were run green before this test was written --
``ValidateCheck`` (embedded vectors), ``SchemaValidateCheck`` (4 real
documents + 15 boundaries + 657 projected vectors + 208 existing
fixtures), ``ScopeValidateCheck`` (actual + 3 probes + 37 vectors over
``tests/ecosystem-closure/Control.Concurrent.STM.TQueue.jstg.json``),
``TableValidateCheck`` (59 fixtures), ``TickValidateCheck`` (embedded
vectors) and ``LowererCheck`` (``$wplusOne`` worker + 6 mutants).

Finding (verified defects): two more document-scale quadratic scans
survived the w163 ``Validate.findDup`` fix, measured on this host with
the pinned GHC 9.14 probe binary built from the unmodified sources:

* ``ScopeValidate.use`` resolved every global reference with a linear
  walk over ALL top-level binders (plus a linear walk over ALL
  externals): 8000 bindings ~3 s, 16000 ~11 s in V4.1 alone, so a
  32k-binding document would take ~45 s.
* ``TableValidate`` compared every table ID against every earlier ID
  (``sorted`` seen-list), scanned the whole key list per used site
  (``conKeys``/``typeKeys``), and re-scanned the tycon list per site
  (``findType``): 2000 table entries ~10 s, 8000 ~121 s in V9 alone.

The fix (``native-hs/jstg/ScopeValidate.hs`` +
``Note [W166 scope/table scale]``, ``native-hs/jstg/TableValidate.hs``
+ ``See Note [W166 scope/table scale] in ScopeValidate``) stores each
key list once in a balanced search tree keyed by the existing
structural digest refined by a total structural order (one-time
``O(n log n)``) and answers every membership query in ``O(log n)``;
``sorted`` additionally keeps the exact traversal-order first-failure
report (first duplicate index via the w163 traversal-first rule vs
first order-violation index, duplicate winning ties). Post-fix on the
same host: 32k bindings validate scope ``Pass`` in ~8 s and 8k table
entries validate tables ``Pass`` in ~3 s. A 135-case old-vs-new
differential over scale docs, 9 table mutants (dup-only, order-only,
same-index tie, order-beats-dup, dup-beats-order, tycon dup/order,
used-missing, dup-tycon-with-result_tycon), 4 scope mutants,
every committed ``fixtures/tables`` + ``fixtures/scope`` fixture, and
5 real producer documents across all four validators is byte-identical,
so only CPU time changed and malformed inputs still refuse with the
same needles.

The same audit found no defect elsewhere: ``SchemaValidate`` ``nub``
/ ``distinct`` / linear scans sit only over schema-side sets (capped
``$defs``, enum/required spellings) or single-object key lists, never
over document-scale arrays -- the pinned schema carries
``uniqueItems`` only on the tiny ``opt_flags``/``requires`` arrays, and
the 4k-entry memo/observer tables are evaluation caps, not document
walks. ``TickValidate`` has no document-scale loops and ``Lowerer`` is
one gate call. Real GHC 9.14 STG shapes (recursive join points,
unarised multi-rep binders, ``tagToEnum#``/``dataToTag#`` coupling,
canonical literal spellings) stay admitted, verified against real
producer documents and the V6.6 vectors below.

* regression: the 32k-binding scope document and the 8k-entry tables
  document validate promptly (each under a bound the pre-fix binary
  cannot meet), and the sorted-precedence mutants name the exact
  historical site and message;
* positive (``+``): real producer documents (TQueue, int-main,
  MixedLibrary, touch) pass the validate/scope/tables validators (their
  schema admission stays covered by SchemaValidateCheck); nested shadowing
  still passes scope; the V6.6 tagtoenum fixture passes tables; the
  prof-tick envelope passes; the ``$wplusOne`` worker still lowers;
* negative (``-``): duplicate/order table identities, missing used
  constructor/tycon entries, unresolvable/home-module/escaped scope
  references, the schema node bound, the unknown tick kind, and the
  wrong-op lowerer mutant all refuse deterministically with no
  emission.

No new flags, no benchmark special-casing (INV-QUAL-006/008): every
bound is general and every specimen is shape-based.
"""
from __future__ import annotations

import json
import shutil
import subprocess
import tempfile
import time
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
JSTG = ROOT / "native-hs" / "jstg"
SCOPE_HS = JSTG / "ScopeValidate.hs"
TABLE_HS = JSTG / "TableValidate.hs"

TQUEUE = ROOT / "tests" / "ecosystem-closure" / "Control.Concurrent.STM.TQueue.jstg.json"
INT_MAIN = ROOT / "tests" / "e2e" / "fixtures-finished-method" / "int-main.jstg.json"
MIXED_LIB = ROOT / "tests" / "e2e" / "fixtures" / "mixed-unit" / "MixedLibrary.jstg.json"
TOUCH = ROOT / "tests" / "primops" / "fixtures" / "touch-O0.jstg.json"
TAGTOENUM = JSTG / "fixtures" / "tables" / "pos-real-V6.6.pos.synthetic-tagtoenum-bool.json"
TYCON_MISSING = JSTG / "fixtures" / "tables" / "neg-V9.2.neg.tycon-of-constructor-entry-missing.json"

NOTE_TITLE = "Note [W166 scope/table scale]"
SEE_NOTE = "See Note [W166 scope/table scale] in ScopeValidate."
TYCON_MISSING_NEEDLE = ('Fail "V9.2: #/constructors/0/tycon: '
                        'used tycon has no table entry"')
BAD_OP_NEEDLE = "refused: rhs.body.op is not primop +#: primop -#"

DUP_NEEDLE = 'Fail "V9.1: #/constructors/4/id: duplicate table identity"'
ORDER_NEEDLE = 'Fail "V9.1: #/constructors/3/id: table IDs are not in canonical JSON order"'
TIE_NEEDLE = 'Fail "V9.1: #/constructors/8/id: duplicate table identity"'
ORDER_BEATS_DUP_NEEDLE = 'Fail "V9.1: #/constructors/1/id: table IDs are not in canonical JSON order"'
DUP_BEATS_ORDER_NEEDLE = 'Fail "V9.1: #/constructors/1/id: duplicate table identity"'
USED_MISSING_NEEDLE = 'Fail "V9.1: #/bindings/0/binds/0/rhs/con: used constructor has no table entry"'
SCOPE_MISSING_NEEDLE = "global identity is neither a top-level binder nor listed external"
SCOPE_HOME_NEEDLE = "home-module external is not a top-level binder"
SCOPE_ESCAPE_NEEDLE = "local identity is not in scope"
SCHEMA_BOUND_NEEDLE = 'Uncovered "input node/depth bound exceeded"'
TICK_KIND_NEEDLE = 'Fail "R-TICK: unknown tick kind"'

W166_PROBE_SOURCE = """-- SPDX-License-Identifier: Apache-2.0
-- | Minimal verdict probe for the w166 scale triad: five modes.
-- Test-only; not shipped.
module Main where

import Jstg.Json (JVal (..), parseJson)
import Lowerer (lowerPlusOneWorker, renderIr)
import SchemaValidate (validateSchema)
import ScopeValidate (validateScope)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (IOMode (ReadMode), hGetContents', hPutStrLn, hSetEncoding, stderr, stdout, utf8, withFile)
import TableValidate (validateTables)
import TickValidate (Recurse, validateTick)
import Validate (Verdict (..), validateDoc)

-- | Test-double for the frozen tick recursion seam (mirrors the
-- TickValidateCheck stub boundary without depending on its internals).
stub :: Recurse
stub (JObj kvs) =
  case lookup "e" kvs of
    Just (JStr e)
      | e == "lit" -> Pass
      | e `elem` ["app", "con", "op"] -> Pass
      | e `elem` ["case", "let", "let-no-escape", "tick"] -> Uncovered ("stub: recursive: " ++ e)
      | otherwise -> Uncovered ("stub: outside expression slice: " ++ e)
    _ -> Uncovered "stub: expression has no string e"
stub _ = Fail "stub: expression is not an object"

readText :: FilePath -> IO String
readText path = withFile path ReadMode (\\handle -> hSetEncoding handle utf8 >> hGetContents' handle)

reportLower :: FilePath -> IO ()
reportLower path = do
  text <- readText path
  case parseJson text of
    Left message -> putStrLn ("parse-fail: " ++ message)
    Right value -> case lowerPlusOneWorker value of
      Left why -> putStrLn ("refused: " ++ why)
      Right nodes -> putStrLn ("ok " ++ unwords (renderIr nodes))

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  args <- getArgs
  case args of
    ["validate", path] -> readText path >>= \\text ->
      case parseJson text of
        Left message -> putStrLn ("parse-fail: " ++ message)
        Right value -> putStrLn (show (validateDoc value))
    ["scope", path] -> readText path >>= \\text ->
      case parseJson text of
        Left message -> putStrLn ("parse-fail: " ++ message)
        Right value -> putStrLn (show (validateScope value))
    ["tables", path] -> readText path >>= \\text ->
      case parseJson text of
        Left message -> putStrLn ("parse-fail: " ++ message)
        Right value -> putStrLn (show (validateTables value))
    ["schema", schemaPath, path] -> do
      schemaText <- readText schemaPath
      text <- readText path
      case (parseJson schemaText, parseJson text) of
        (Right schema, Right value) -> putStrLn (show (validateSchema schema value))
        _ -> putStrLn "parse-fail"
    ["tick", path] -> readText path >>= \\text ->
      case parseJson text of
        Left message -> putStrLn ("parse-fail: " ++ message)
        Right value -> putStrLn (show (validateTick stub value))
    ["lower", path] -> reportLower path
    _ -> do
      hPutStrLn stderr "usage: Probe validate|scope|tables|tick|lower FILE | schema SCHEMA FILE"
      exitFailure
"""


def ghc_binary() -> str | None:
    pinned = __import__("os").environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    return shutil.which("ghc")


def build_probe(ghc: str, target: Path, outdir: Path,
                bindir: Path) -> Path:
    import os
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
        "%s fails the lane gate:\n%s" % (target.name, proc.stderr[-3000:]))
    return binary


def _global_ident(name: str, module: str = "M",
                  unit: str = "main") -> dict:
    return {"entity": "binding", "module": module, "name": name,
            "ns": "v", "unit": unit}


def _local_ident(name: str, ord: int = 0) -> dict:
    return {"entity": "binding", "name": name, "ns": "v", "ord": ord}


def _lit_number(value: object, type_: str = "int") -> dict:
    return {"lit": {"l": "number", "type": type_, "value": value}}


def _worker_body() -> dict:
    return {"args": [{"var": _local_ident("ww")}, _lit_number("1")],
            "e": "op", "op": {"k": "primop", "name": "+#"},
            "result_reps": ["int"]}


def _worker_rhs(free: list | None = None) -> dict:
    return {"args": [{"id": _local_ident("ww"), "reps": ["int"]}],
            "body": _worker_body(), "ccs": "dont-care",
            "free": [] if free is None else free,
            "kind": "closure", "type_reps": ["int"],
            "update": "reentrant"}


def _bind_item(name: str, free: list | None = None,
               rec: bool = False) -> dict:
    return {"binds": [{"binder": {"exported": True,
                                 "id": _global_ident(name),
                                 "reps": ["lifted"]},
                      "rhs": _worker_rhs(free)}],
            "kind": "bind", "rec": rec}


def _envelope(bindings: list,
              ctors: list | None = None,
              tycons: list | None = None) -> dict:
    return {"bindings": bindings,
            "constructors": [] if ctors is None else ctors,
            "externals": [], "format": "jstg",
            "interface": {"hash": "0" * 32, "imports": []},
            "module": {"name": "M", "unit": "main"}, "opt": "O1",
            "opt_flags": [],
            "producer": {"frontend": "ghc", "ghc": "9.14"},
            "profile": {"jstg_abi": "jstg-2.2-draft",
                        "machine_model": "jvm64", "profile_id": "p",
                        "source_profile": "s", "word_bits": 64},
            "requires": [], "tycons": [] if tycons is None else tycons,
            "version": "2.2-draft"}


def _scale_a(n: int) -> dict:
    items = []
    for i in range(n):
        free = [_global_ident("g%06d" % ((i + 1) % n))]
        items.append(_bind_item("g%06d" % i, free))
    return _envelope(items)


def _ctor(i: int) -> tuple:
    ident = {"entity": "constructor", "module": "M",
             "name": "c%06d" % i, "ns": "d", "unit": "main"}
    tycon = {"entity": "tycon", "module": "M", "name": "t%06d" % i,
             "ns": "t", "unit": "main"}
    row = {"field_reps": ["int"], "id": ident, "rep_arity": 1,
           "tag": 1, "tycon": tycon}
    return row, {"constructors": [{"id": ident, "tag": 1}],
                "id": tycon}, ident


def _scale_b(n: int) -> dict:
    ctors, tycons, items = [], [], []
    for i in range(n):
        row, trow, _ = _ctor(i)
        ctors.append(row)
        tycons.append(trow)
        rhs = {"args": [{"var": _global_ident("g%06d" % ((i + 1) % n))}],
               "ccs": "dont-care",
               "con": dict(row["id"]), "kind": "con"}
        items.append({"binds": [{"binder": {"exported": True,
                                            "id": _global_ident("g%06d" % i),
                                            "reps": ["lifted"]},
                                 "rhs": rhs}],
                      "kind": "bind", "rec": False})
    return _envelope(items, ctors, tycons)


_W166: dict = {}


def _w166_session() -> dict:
    """Build the probe and shared docs once per test-module run."""
    if "binary" in _W166:
        return _W166
    ghc = ghc_binary()
    if ghc is None:
        raise unittest.SkipTest("no GHC available (PINNED_GHC/ghc)")
    tmp = tempfile.TemporaryDirectory(prefix="pixel-w166-scale-")
    tmpdir = Path(tmp.name)
    probe = tmpdir / "W166Probe.hs"
    probe.write_text(W166_PROBE_SOURCE, encoding="utf-8")
    outdir = tmpdir / "obj"
    bindir = tmpdir / "bin"
    docs = tmpdir / "docs"
    outdir.mkdir()
    bindir.mkdir()
    docs.mkdir()
    _W166["binary"] = str(build_probe(ghc, probe, outdir, bindir))
    _W166["docs"] = docs
    _W166["tmp"] = tmp
    return _W166


def _write_doc(docs: Path, name: str, doc: dict) -> str:
    path = docs / (name + ".json")
    path.write_text(json.dumps(doc, sort_keys=True, separators=(",", ":")),
                    encoding="utf-8")
    return str(path)


def _run(binary: str, *args: str, timeout: int = 280) -> str:
    proc = subprocess.run([binary, *args], capture_output=True, text=True,
                          timeout=timeout)
    assert proc.returncode == 0, "probe failed: %s" % proc.stderr[-2000:]
    return proc.stdout.strip()


def _clone(doc: dict) -> dict:
    import copy
    return copy.deepcopy(doc)


def _session_docs() -> dict:
    """Generate the shared scale/corner docs once per session."""
    session = _w166_session()
    if "scale_a" in session:
        return session
    docs = session["docs"]
    session["scale_a"] = _write_doc(docs, "scale-a-32k", _scale_a(32000))
    session["scale_b"] = _write_doc(docs, "scale-b-8k", _scale_b(8000))
    session["smoke_a"] = _write_doc(docs, "smoke-a", _scale_a(8))
    session["smoke_b"] = _write_doc(docs, "smoke-b", _scale_b(8))
    base = _scale_b(8)
    ctors, tycons = base["constructors"], base["tycons"]
    only_dup = ctors[:4] + [dict(ctors[3])] + ctors[4:]
    session["dup_only"] = _write_doc(
        docs, "dup-only", _envelope(base["bindings"], only_dup, tycons))
    swapped = list(ctors)
    swapped[2], swapped[5] = swapped[5], swapped[2]
    session["order_only"] = _write_doc(
        docs, "order-only", _envelope(base["bindings"], swapped, tycons))
    session["tie"] = _write_doc(
        docs, "tie", _envelope(base["bindings"], ctors + [dict(ctors[3])],
                               tycons))
    early = list(ctors)
    early[0], early[1] = early[1], early[0]
    session["order_beats_dup"] = _write_doc(
        docs, "order-beats-dup",
        _envelope(base["bindings"], early + [dict(ctors[5])], tycons))
    late = ctors[:1] + [dict(ctors[0])] + ctors[1:]
    late[7], late[8] = late[8], late[7]
    session["dup_beats_order"] = _write_doc(
        docs, "dup-beats-order", _envelope(base["bindings"], late, tycons))
    missing = _clone(base["bindings"][0])
    missing["binds"][0]["rhs"]["con"] = {
        "entity": "constructor", "module": "M", "name": "zzz",
        "ns": "d", "unit": "main"}
    session["used_missing"] = _write_doc(
        docs, "used-missing",
        _envelope([missing], ctors, tycons))
    ghost_free = _write_doc(
        docs, "ghost-free",
        _envelope([_bind_item("g000000", [{"entity": "binding",
                                           "module": "M", "name": "ghost",
                                           "ns": "v", "unit": "main"}])]))
    session["ghost_free"] = ghost_free
    home_ext = {"entity": "binding", "module": "M", "name": "ext000001",
                "ns": "v", "unit": "main"}
    home_doc = _envelope([_bind_item("g000000", [dict(home_ext)])])
    home_doc["externals"] = [{"arity": 0, "details": "other",
                              "id": dict(home_ext), "lf": "function"}]
    session["home_external"] = _write_doc(docs, "home-external", home_doc)
    escape = _envelope([_bind_item("g000000")])
    escape["bindings"][0]["binds"][0]["rhs"]["body"]["args"][0] = {
        "var": {"entity": "binding", "name": "nope", "ns": "v", "ord": 0}}
    session["escape"] = _write_doc(docs, "escape", escape)
    shadow = _envelope([_bind_item("g000000")])
    ww = {"entity": "binding", "name": "ww", "ns": "v", "ord": 0}
    inner = {"args": [{"var": dict(ww)}, _lit_number("2")],
             "e": "op", "op": {"k": "primop", "name": "+#"},
             "result_reps": ["int"]}
    shadow["bindings"][0]["binds"][0]["rhs"]["body"] = {
        "binds": [{"binder": {"id": dict(ww), "reps": ["int"]},
                   "rhs": {"args": [], "body": dict(inner),
                           "ccs": "dont-care", "free": [],
                           "kind": "closure", "update": "reentrant"}}],
        "body": {"args": [{"var": dict(ww)}, _lit_number("3")],
                 "e": "op", "op": {"k": "primop", "name": "+#"},
                 "result_reps": ["int"]},
        "e": "let", "rec": False}
    session["shadow"] = _write_doc(docs, "shadow", shadow)
    session["tick_ok"] = _write_doc(
        docs, "tick-ok",
        {"body": {"e": "lit",
                  "lit": {"l": "number", "type": "int", "value": "1"}},
         "e": "tick", "tick": "prof"})
    session["tick_kind"] = _write_doc(
        docs, "tick-kind",
        {"body": {"e": "lit",
                  "lit": {"l": "number", "type": "int", "value": "1"}},
         "e": "tick", "tick": "bogus"})
    worker = {"binder": {"exported": True,
                         "id": {"entity": "binding",
                                "module": "ScalarSupport",
                                "name": "$wplusOne", "ns": "v",
                                "unit": "main"},
                         "reps": ["lifted"]},
              "rhs": _worker_rhs()}
    session["worker"] = _write_doc(docs, "worker", worker)
    bad_op = json.loads(json.dumps(worker))
    bad_op["rhs"]["body"]["op"]["name"] = "-#"
    session["worker_bad_op"] = _write_doc(docs, "worker-bad-op", bad_op)
    return session


class W166Regression(unittest.TestCase):
    """The scale defects stay fixed and the ordering report stays put."""

    def test_scope_32k_passes_promptly(self):
        session = _session_docs()
        start = time.monotonic()
        verdict = _run(session["binary"], "scope", session["scale_a"],
                       timeout=120)
        elapsed = time.monotonic() - start
        self.assertEqual(verdict, "Pass")
        self.assertLess(elapsed, 25,
                        "scope 32k took %.1fs (pre-fix ~45s)" % elapsed)

    def test_tables_8k_passes_promptly(self):
        session = _session_docs()
        start = time.monotonic()
        verdict = _run(session["binary"], "tables", session["scale_b"],
                       timeout=120)
        elapsed = time.monotonic() - start
        self.assertEqual(verdict, "Pass")
        self.assertLess(elapsed, 60,
                        "tables 8k took %.1fs (pre-fix ~121s)" % elapsed)

    def test_tie_reports_duplicate(self):
        session = _session_docs()
        self.assertEqual(_run(session["binary"], "tables", session["tie"]),
                         TIE_NEEDLE)

    def test_order_beats_later_duplicate(self):
        session = _session_docs()
        self.assertEqual(_run(session["binary"], "tables",
                              session["order_beats_dup"]),
                         ORDER_BEATS_DUP_NEEDLE)

    def test_duplicate_beats_later_disorder(self):
        session = _session_docs()
        self.assertEqual(_run(session["binary"], "tables",
                              session["dup_beats_order"]),
                         DUP_BEATS_ORDER_NEEDLE)


class W166Positive(unittest.TestCase):
    """Valid shapes -- real and boundary -- keep passing everywhere."""

    def test_notes_present(self):
        self.assertIn(NOTE_TITLE, SCOPE_HS.read_text(encoding="utf-8"))
        self.assertIn(SEE_NOTE, TABLE_HS.read_text(encoding="utf-8"))

    def test_real_tqueue_passes_all_validators(self):
        session = _session_docs()
        for mode in ("validate", "scope", "tables"):
            self.assertEqual(_run(session["binary"], mode, str(TQUEUE)),
                             "Pass", mode)

    def test_real_int_main_passes_all_validators(self):
        session = _session_docs()
        for mode in ("validate", "scope", "tables"):
            self.assertEqual(_run(session["binary"], mode, str(INT_MAIN)),
                             "Pass", mode)

    def test_real_mixed_library_passes_all_validators(self):
        session = _session_docs()
        for mode in ("validate", "scope", "tables"):
            self.assertEqual(_run(session["binary"], mode, str(MIXED_LIB)),
                             "Pass", mode)

    def test_real_touch_passes_all_validators(self):
        session = _session_docs()
        for mode in ("validate", "scope", "tables"):
            self.assertEqual(_run(session["binary"], mode, str(TOUCH)),
                             "Pass", mode)

    def test_smoke_scale_docs_pass_everywhere(self):
        session = _session_docs()
        self.assertEqual(_run(session["binary"], "scope",
                              session["smoke_a"]), "Pass")
        self.assertEqual(_run(session["binary"], "tables",
                              session["smoke_b"]), "Pass")

    def test_nested_shadowing_still_passes_scope(self):
        session = _session_docs()
        self.assertEqual(_run(session["binary"], "scope",
                              session["shadow"]), "Pass")

    def test_tagtoenum_fixture_passes_tables(self):
        session = _session_docs()
        self.assertEqual(_run(session["binary"], "tables", str(TAGTOENUM)),
                         "Pass")

    def test_prof_tick_envelope_passes(self):
        session = _session_docs()
        self.assertEqual(_run(session["binary"], "tick",
                              session["tick_ok"]), "Pass")

    def test_plus_one_worker_still_lowers(self):
        session = _session_docs()
        self.assertEqual(_run(session["binary"], "lower",
                              session["worker"]),
                         "ok 0: Param 0 1: ConstI64 1 2: PrimAddInt(0,1)")


class W166Negative(unittest.TestCase):
    """Malformed shapes refuse deterministically with no emission."""

    def test_duplicate_table_identity(self):
        session = _session_docs()
        self.assertEqual(_run(session["binary"], "tables",
                              session["dup_only"]), DUP_NEEDLE)

    def test_unsorted_table_identity(self):
        session = _session_docs()
        self.assertEqual(_run(session["binary"], "tables",
                              session["order_only"]), ORDER_NEEDLE)

    def test_used_constructor_without_entry(self):
        session = _session_docs()
        self.assertEqual(_run(session["binary"], "tables",
                              session["used_missing"]), USED_MISSING_NEEDLE)

    def test_used_tycon_without_entry(self):
        session = _session_docs()
        self.assertEqual(
            _run(session["binary"], "tables", str(TYCON_MISSING)),
            TYCON_MISSING_NEEDLE)

    def test_unresolvable_global_reference(self):
        session = _session_docs()
        self.assertEqual(
            _run(session["binary"], "scope", session["ghost_free"]),
            'Fail "V4.1: #/bindings/0/binds/0/rhs/free/0: '
            "global identity is neither a top-level binder nor listed "
            'external: JObj [(\\"entity\\",JStr \\"binding\\"),'
            '(\\"module\\",JStr \\"M\\"),(\\"name\\",JStr \\"ghost\\"),'
            '(\\"ns\\",JStr \\"v\\"),(\\"unit\\",JStr \\"main\\")]"')

    def test_home_module_external_reference(self):
        session = _session_docs()
        self.assertEqual(
            _run(session["binary"], "scope", session["home_external"]),
            'Fail "V4.1: #/bindings/0/binds/0/rhs/free/0: '
            "home-module external is not a top-level binder: "
            'JObj [(\\"entity\\",JStr \\"binding\\"),(\\"module\\",JStr \\"M\\"),'
            '(\\"name\\",JStr \\"ext000001\\"),(\\"ns\\",JStr \\"v\\"),'
            '(\\"unit\\",JStr \\"main\\")]"')

    def test_escaped_local_reference(self):
        session = _session_docs()
        self.assertEqual(
            _run(session["binary"], "scope", session["escape"]),
            'Fail "V4.1: #/bindings/0/binds/0/rhs/body/args/0/var: '
            'local identity is not in scope: JObj [(\\"entity\\",'
            'JStr \\"binding\\"),(\\"name\\",JStr \\"nope\\"),'
            '(\\"ns\\",JStr \\"v\\"),(\\"ord\\",JNum \\"0\\")]"')

    def test_schema_node_bound_still_refuses(self):
        # The node/depth bound leg fires before any schema content is
        # consulted, so a minimal well-formed schema suffices here; the
        # full pinned-schema boundaries stay covered by SchemaValidateCheck.
        session = _session_docs()
        deep = "x"
        for _ in range(4100):
            deep = [deep]
        doc = _envelope([_bind_item("g000000")])
        doc["opt_flags"] = deep
        path = _write_doc(session["docs"], "deep-bound", doc)
        schema = _write_doc(session["docs"], "mini-schema",
                            {"$defs": {"x": {"type": "string"}}})
        self.assertEqual(_run(session["binary"], "schema", schema, path),
                         SCHEMA_BOUND_NEEDLE)

    def test_unknown_tick_kind_refuses(self):
        session = _session_docs()
        self.assertEqual(_run(session["binary"], "tick",
                              session["tick_kind"]), TICK_KIND_NEEDLE)

    def test_wrong_op_worker_refuses_without_emission(self):
        session = _session_docs()
        self.assertEqual(
            _run(session["binary"], "lower", session["worker_bad_op"]),
            BAD_OP_NEEDLE)


if __name__ == "__main__":
    unittest.main()
