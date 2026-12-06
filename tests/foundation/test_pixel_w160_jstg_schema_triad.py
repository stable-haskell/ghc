#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the pixel JSTG schema/scope audit P0 fix (w160).

Audit provenance (observed, not inferred): with the pinned GHC 9.14 the
maintained binaries were run green before this test was written --
``ValidateCheck`` (embedded vectors), ``SchemaValidateCheck`` (4 real
documents + 15 boundaries + 657 projected vectors + 208 existing
fixtures against ``schemas/jstg-v2.schema.json``), and
``ScopeValidateCheck`` (a real 2.2-draft producer document with local
``ww`` and 114 externals + 3 probes + 37 vectors). The audit probe
(``SchemaValidate`` + ``ScopeValidate`` + ``Jstg.Ast.readAstDoc`` +
``CanonicalValidate`` over one document) was additionally run over
real GHC 9.14 producer documents:

* ``tests/ecosystem-closure/.../TQueue.jstg.json`` (2.3-draft, recursive
  ``let-no-escape`` join points with ``jumped-to``/``single-entry``
  closures, ``multi`` alt-types, ``unboxed`` constructor entries):
  ``schema=pass|scope=pass|ast=right|canon=pass``;
* ``tests/weak-qual-src/.../Mem.jstg.json`` (2.2-draft, ``type_reps``,
  ``multi``, ``unboxed``): all four layers pass;
* ``tests/primops/fixtures/datatag-*-O0`` / ``tagtoenum-*-O*``
  (2.0/2.1-draft, ``dataToTag`` without ``result_tycon`` /
  ``tagToEnum#`` with it): ``schema=pass|scope=pass|canon=pass`` with
  ``ast`` refusing only on the 2.2-draft version gate (by design);
* large producer documents (> 1 MiB / node bound): the ordinary gates
  refuse fail-closed with the historical needles and the boot pipeline
  (``validateBootSchema`` + boot envelope) owns them.

Finding: no defect in the owned validators. ``SchemaValidate`` admits
the four families through generic constructs only (the ``letExpr`` e
enum covers both let tags, the closure update enum covers all four
updates, ``opExpr`` carries the optional ``result_tycon`` on any op,
certified oneOf dispatch spans every pinned group); ``ScopeValidate``
threads ``let-no-escape`` exactly like ``let`` (rec-aware, matching
``_Semantics.let``); the ``tagToEnum#`` coupling lives in ``Jstg.Ast``
and V6.6, never in schema/scope; StaticPtr has no node in any layer so
unknown op/expression shapes stay refused everywhere. The two added
``Note [W160 ...]`` blocks record this; no refusal string changed.

* regression: real-producer shapes the audit verified end-to-end keep
  passing every layer (recursive join-point groups, unarised
  multi-rep tuples, ``tagToEnum#`` with tycon, ``dataToTag#``
  without), plus the committed TQueue/Mem specimens through the
  compiled probe;
* positive (``+``): valid boundary siblings admitted (``single-entry``
  non-join closure, top-level ``dead_end`` + ``type_reps`` closure,
  ``unboxed`` sum table entry, mini-schema enum/oneOf/optional-field
  fragments mirroring the pinned schema's exact keywords);
* negative (``-``): malformed inputs refuse deterministically at the
  owning layer with the exact historical needles/classes --
  ``tagToEnum#`` without tycon and ``dataToTag#`` with tycon fail the
  reader coupling (schema/scope still admit: the coupling is not
  theirs), unknown op shapes fail schema + reader, unknown expression
  shapes stay ``Uncovered`` at scope, non-recursive join self-use
  fails V4.1, non-empty ``arg_reps`` fails the reader unariser rule.

No new flags, no benchmark special-casing (INV-QUAL-006/008): every
bound is general and every specimen is shape-based.
"""
from __future__ import annotations

import json
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
JSTG = ROOT / "native-hs" / "jstg"
SCHEMA_VALIDATE = JSTG / "SchemaValidate.hs"
SCOPE_VALIDATE = JSTG / "ScopeValidate.hs"
AST_HS = JSTG / "Jstg" / "Ast.hs"
VALIDATE_HS = JSTG / "Validate.hs"

TQUEUE = ROOT / "tests" / "ecosystem-closure" / "Control.Concurrent.STM.TQueue.jstg.json"
MEM = ROOT / "tests" / "weak-qual-src" / "closure" / "GHC.Internal.System.Mem.jstg.json"
DATATAG_SMALL = ROOT / "tests" / "primops" / "fixtures" / "datatag-small-O0.jstg.json"
TAGTOENUM_BOOL = ROOT / "tests" / "primops" / "fixtures" / "tagtoenum-bool-O0.jstg.json"

VERSION_GATE_NEEDLE = "AST reader requires format jstg/version 2.2-draft or 2.3-draft"
TYCON_NEEDLE = "result_tycon is present exactly on tagToEnum#"
ARG_REPS_NEEDLE = "codegen-input constructor arg_reps must be empty"
UNKNOWN_OP_NEEDLE = "unknown operation kind"
UNKNOWN_EXPR_NEEDLE = "unknown expression tag"
SCOPE_UNKNOWN_NEEDLE = "unknown expression kind"


def _global_ident(name: str) -> dict:
    return {"entity": "binding", "module": "M", "name": name,
            "ns": "v", "unit": "main"}


def _local_ident(name: str, ord_: int) -> dict:
    return {"entity": "binding", "name": name, "ns": "v", "ord": ord_}


def _ctor_ident(name: str) -> dict:
    return {"entity": "constructor", "module": "M", "name": name,
            "ns": "d", "unit": "main"}


def _tycon_ident(name: str) -> dict:
    return {"entity": "tycon", "module": "M", "name": name,
            "ns": "t", "unit": "main"}


def _local_binder(name: str, ord_: int, reps: list[str]) -> dict:
    return {"id": _local_ident(name, ord_), "reps": reps}


def _top_entry(name: str, reps: list[str], rhs: dict) -> dict:
    return {"binder": {"exported": True, "id": _global_ident(name),
                       "reps": reps}, "rhs": rhs}


def _closure(args: list[dict], body: dict, update: str = "reentrant",
             ccs: str = "dont-care", free: list[dict] | None = None,
             extra: dict | None = None) -> dict:
    node: dict = {"args": args, "body": body, "ccs": ccs,
                  "free": [] if free is None else free,
                  "kind": "closure", "update": update}
    if extra:
        node.update(extra)
    return node


_LIT_NULL = {"e": "lit", "lit": {"l": "null-addr"}}


def _app(fun: dict, args: list[dict]) -> dict:
    return {"args": args, "e": "app", "fun": fun}


def _var(name: str, ord_: int) -> dict:
    return {"var": _local_ident(name, ord_)}


def _op(name: str, args: list[dict], result_reps: list[str],
        extra_op: dict | None = None,
        result_tycon: dict | None = None) -> dict:
    op: dict = {"k": "primop", "name": name}
    if extra_op:
        op = dict(extra_op)
    node: dict = {"args": args, "e": "op", "op": op,
                  "result_reps": result_reps}
    if result_tycon is not None:
        node["result_tycon"] = result_tycon
    return node


def _case(scrut: dict, binder: dict, alt_type: dict,
          alts: list[dict]) -> dict:
    return {"alt_type": alt_type, "alts": alts, "binder": binder,
            "e": "case", "scrut": scrut}


def _let(tag: str, rec: bool, binds: list[dict], body: dict) -> dict:
    return {"binds": binds, "body": body, "e": tag, "rec": rec}


def _bind(binder: dict, rhs: dict) -> dict:
    return {"binder": binder, "rhs": rhs}


def _envelope(bindings: list[dict], constructors: list[dict] | None = None,
              tycons: list[dict] | None = None) -> str:
    doc = {"bindings": bindings,
           "constructors": [] if constructors is None else constructors,
           "externals": [], "format": "jstg",
           "interface": {"hash": "0" * 32, "imports": []},
           "module": {"name": "M", "unit": "main"}, "opt": "O1",
           "opt_flags": [],
           "producer": {"frontend": "ghc", "ghc": "9.14"},
           "profile": {"jstg_abi": "jstg-2.2-draft",
                       "machine_model": "jvm64", "profile_id": "p",
                       "source_profile": "s", "word_bits": 64},
           "requires": [],
           "tycons": [] if tycons is None else tycons,
           "version": "2.2-draft"}
    return json.dumps(doc, sort_keys=True, separators=(",", ":"))


def _join_doc() -> str:
    """Recursive join-point group mirroring the C4Rec-O0 live shape."""
    j1 = _closure([], _LIT_NULL, update="jumped-to", ccs="current",
                  extra={"type_reps": ["lifted"]})
    j2 = _closure([], _LIT_NULL, update="jumped-to", ccs="current",
                  extra={"type_reps": ["lifted"]})
    binds = [_bind(_local_binder("j1", 0, ["lifted"]), j1),
             _bind(_local_binder("j2", 1, ["lifted"]), j2)]
    body = _let("let-no-escape", True, binds,
                _app(_local_ident("j1", 0), []))
    top = _top_entry("f", ["lifted"], _closure([], body))
    return _envelope([{"binds": [top], "kind": "bind", "rec": False}])


def _unarised_doc() -> str:
    """Multi-rep case over an unboxed tuple, mirroring filepath Main."""
    alt_rhs = _app(_global_ident("g"), [])
    alt = {"binders": [_local_binder("x", 0, ["int"]),
                       _local_binder("y", 1, ["lifted"])],
           "con": {"c": "data", "con": _ctor_ident("(##)")},
           "rhs": alt_rhs}
    case = _case(_LIT_NULL, _local_binder("ds", 2, ["int", "lifted"]),
                 {"arity": 2, "t": "multi"}, [alt])
    f = _top_entry("f", ["lifted"], _closure([], case))
    g = _top_entry("g", ["lifted"], _closure([], _LIT_NULL))
    item = {"binds": [f, g], "kind": "bind", "rec": True}
    ctors = [{"id": _ctor_ident("(##)"), "rep_arity": 2, "tag": 1,
              "tycon": _tycon_ident("T"), "unboxed": "tuple"}]
    tycons = [{"constructors": [{"id": _ctor_ident("(##)"), "tag": 1}],
               "id": _tycon_ident("T")}]
    return _envelope([item], constructors=ctors, tycons=tycons)


def _tag_to_enum_doc(with_tycon: bool = True) -> str:
    """tagToEnum# with its coupled tycon (real annotation shape)."""
    tycon = _tycon_ident("T") if with_tycon else None
    body = _op("tagToEnum#", [_var("n", 0)], ["lifted"],
               result_tycon=tycon)
    f = _top_entry("f", ["lifted"],
                   _closure([_local_binder("n", 0, ["int"])], body))
    g = _top_entry("g", ["lifted"], _closure([], _LIT_NULL))
    ctors = [{"field_reps": [], "id": _ctor_ident("A"), "rep_arity": 0,
              "tag": 1, "tycon": _tycon_ident("T")},
             {"field_reps": [], "id": _ctor_ident("B"), "rep_arity": 0,
              "tag": 2, "tycon": _tycon_ident("T")}]
    tycons = [{"constructors": [{"id": _ctor_ident("A"), "tag": 1},
                                {"id": _ctor_ident("B"), "tag": 2}],
               "id": _tycon_ident("T")}]
    return _envelope([{"binds": [f, g], "kind": "bind", "rec": True}],
                     constructors=ctors, tycons=tycons)


def _data_to_tag_doc(with_tycon: bool = False) -> str:
    """dataToTag# takes no tycon (real annotation shape)."""
    tycon = _tycon_ident("T") if with_tycon else None
    body = _op("dataToTag#", [_var("x", 0)], ["int"],
               result_tycon=tycon)
    f = _top_entry("f", ["lifted"],
                   _closure([_local_binder("x", 0, ["lifted"])], body))
    g = _top_entry("g", ["lifted"], _closure([], _LIT_NULL))
    tycons = [{"constructors": [{"id": _ctor_ident("A"), "tag": 1}],
               "id": _tycon_ident("T")}] if with_tycon else []
    return _envelope([{"binds": [f, g], "kind": "bind", "rec": True}],
                     tycons=tycons)


def _single_entry_doc() -> str:
    """Non-recursive single-entry closure (valid boundary sibling)."""
    rhs = _closure([], _LIT_NULL, update="single-entry")
    binds = [_bind(_local_binder("s", 0, ["lifted"]), rhs)]
    body = _let("let-no-escape", False, binds,
                _app(_local_ident("s", 0), []))
    top = _top_entry("f", ["lifted"], _closure([], body))
    return _envelope([{"binds": [top], "kind": "bind", "rec": False}])


def _dead_end_doc() -> str:
    """Top-level reentrant closure with args, dead_end and type_reps."""
    rhs = _closure([_local_binder("a", 0, ["lifted"])], _LIT_NULL,
                   update="reentrant", ccs="caf",
                   extra={"dead_end": True, "type_reps": ["lifted"]})
    top = _top_entry("h", ["lifted"], rhs)
    return _envelope([{"binds": [top], "kind": "bind", "rec": False}])


def _sum_doc() -> str:
    """Unboxed sum constructor table entry (tuple's valid sibling)."""
    alt = {"binders": [_local_binder("x", 0, ["lifted"])],
           "con": {"c": "data", "con": _ctor_ident("S")},
           "rhs": _app(_global_ident("g"), [])}
    case = _case(_LIT_NULL, _local_binder("ds", 1, ["lifted"]),
                 {"arity": 1, "t": "multi"}, [alt])
    f = _top_entry("f", ["lifted"], _closure([], case))
    g = _top_entry("g", ["lifted"], _closure([], _LIT_NULL))
    ctors = [{"id": _ctor_ident("S"), "rep_arity": 1, "tag": 1,
              "tycon": _tycon_ident("U"), "unboxed": "sum"}]
    tycons = [{"constructors": [{"id": _ctor_ident("S"), "tag": 1}],
               "id": _tycon_ident("U")}]
    return _envelope([{"binds": [f, g], "kind": "bind", "rec": True}],
                     constructors=ctors, tycons=tycons)


def _nonrec_join_self_doc() -> str:
    """Non-recursive join group whose rhs uses its own binder."""
    rhs = _closure([], _app(_local_ident("s", 0), []),
                   update="jumped-to", ccs="current")
    binds = [_bind(_local_binder("s", 0, ["lifted"]), rhs)]
    body = _let("let-no-escape", False, binds, _LIT_NULL)
    top = _top_entry("f", ["lifted"], _closure([], body))
    return _envelope([{"binds": [top], "kind": "bind", "rec": False}])


def _nonempty_arg_reps_doc() -> str:
    """Constructor expression violating the unariser rule (V6.2)."""
    con = {"arg_reps": [["lifted"]], "args": [],
           "con": _ctor_ident("C"), "e": "con"}
    top = _top_entry("f", ["lifted"], _closure([], con))
    ctors = [{"field_reps": [], "id": _ctor_ident("C"), "rep_arity": 0,
              "tag": 1, "tycon": _tycon_ident("T")}]
    tycons = [{"constructors": [{"id": _ctor_ident("C"), "tag": 1}],
               "id": _tycon_ident("T")}]
    return _envelope([{"binds": [top], "kind": "bind", "rec": False}],
                     constructors=ctors, tycons=tycons)


def _unknown_op_doc() -> str:
    """Info-table-shaped unknown op (no StaticPtr node exists)."""
    body = _op("x", [], ["lifted"],
               extra_op={"is_function": True, "k": "staticptr",
                         "label": "l"})
    top = _top_entry("f", ["lifted"], _closure([], body))
    return _envelope([{"binds": [top], "kind": "bind", "rec": False}])


def _unknown_expr_doc() -> str:
    top = _top_entry("f", ["lifted"],
                     _closure([], {"e": "staticptr"}))
    return _envelope([{"binds": [top], "kind": "bind", "rec": False}])


# Mini-schemas mirroring the pinned schema's exact keywords for the
# audited families (closed-world evaluator legs; the full pinned
# schema agreement is established by SchemaValidateCheck, run green).
MINI_JOIN_SCHEMA = {
    "$defs": {
        "etag": {"enum": ["let", "let-no-escape"]},
        "update": {"enum": ["reentrant", "updatable", "single-entry",
                            "jumped-to"]},
        "joinDoc": {
            "type": "object", "additionalProperties": False,
            "required": ["body", "e", "rec", "update"],
            "properties": {
                "body": {"type": "object"},
                "e": {"$ref": "#/$defs/etag"},
                "rec": {"type": "boolean"},
                "update": {"$ref": "#/$defs/update"}}}},
    "allOf": [{"$ref": "#/$defs/joinDoc"}]}

MINI_OP_SCHEMA = {
    "$defs": {
        "primop": {
            "type": "object", "additionalProperties": False,
            "required": ["k", "name"],
            "properties": {"k": {"const": "primop"},
                           "name": {"type": "string"}}},
        "foreignStatic": {
            "type": "object", "additionalProperties": False,
            "required": ["conv", "is_function", "k", "label", "safety",
                         "target"],
            "properties": {
                "k": {"const": "foreign"}, "conv": {"const": "capi"},
                "safety": {"const": "unsafe"},
                "target": {"const": "static"},
                "label": {"type": "string"},
                "is_function": {"type": "boolean"}}},
        "op": {"oneOf": [{"$ref": "#/$defs/primop"},
                         {"$ref": "#/$defs/foreignStatic"}]},
        "opExpr": {
            "type": "object", "additionalProperties": False,
            "required": ["args", "e", "op", "result_reps"],
            "properties": {
                "e": {"const": "op"},
                "op": {"$ref": "#/$defs/op"},
                "args": {"type": "array"},
                "result_reps": {"type": "array"},
                "result_tycon": {"type": "object"}}}},
    "allOf": [{"$ref": "#/$defs/opExpr"}]}

MINI_CTOR_SCHEMA = {
    "$defs": {
        "entry": {
            "type": "object", "additionalProperties": False,
            "required": ["id", "rep_arity", "tag", "tycon"],
            "properties": {
                "id": {"type": "string"},
                "rep_arity": {"type": "integer"},
                "tag": {"type": "integer"},
                "tycon": {"type": "string"},
                "field_reps": {"type": "array"},
                "unboxed": {"enum": ["tuple", "sum"]}},
            "oneOf": [{"required": ["field_reps"],
                       "not": {"required": ["unboxed"]}},
                      {"required": ["unboxed"],
                       "not": {"required": ["field_reps"]}}]}},
    "allOf": [{"$ref": "#/$defs/entry"}]}


def _mini_doc(payload: dict) -> str:
    return json.dumps(payload, sort_keys=True, separators=(",", ":"))


class PixelW160SourcePins(unittest.TestCase):
    """The owned sources name the audited shapes and refusals."""

    def test_notes_record_audit(self) -> None:
        """Both audit Notes exist and reference each other canonically."""
        schema = SCHEMA_VALIDATE.read_text(encoding="utf-8")
        scope = SCOPE_VALIDATE.read_text(encoding="utf-8")
        self.assertIn("Note [W160 real-STG shape audit]", schema)
        self.assertIn("Note [W160 join-point scoping]", scope)
        self.assertIn("See Note [W160 join-point scoping]", schema)
        self.assertIn("See Note [W160 real-STG shape audit]", scope)

    def test_scope_names_join_and_tycon_shapes(self) -> None:
        """Scope threads let-no-escape and passes result_tycon through."""
        text = SCOPE_VALIDATE.read_text(encoding="utf-8")
        self.assertIn('"let-no-escape"', text)
        self.assertIn('"result_tycon"', text)
        self.assertIn("unknown expression kind", text)
        self.assertIn("unknown rhs kind", text)
        self.assertIn("V4.1 prerequisite/coverage:", text)

    def test_reader_owns_tycon_coupling(self) -> None:
        """The reader enforces tagToEnum# exclusivity, not schema/scope."""
        text = AST_HS.read_text(encoding="utf-8")
        self.assertIn("result_tycon is present exactly on tagToEnum#",
                      text)
        self.assertIn('"tuple"', text)
        self.assertIn('"sum"', text)

    def test_no_staticptr_node_in_owned_validators(self) -> None:
        """StaticPtr has no node: unknown shapes stay refused."""
        for path in (SCHEMA_VALIDATE, SCOPE_VALIDATE, AST_HS):
            text = path.read_text(encoding="utf-8")
            self.assertNotIn("staticptr", text.lower(),
                             f"StaticPtr node in {path.name}")

    def test_closure_update_members_pinned(self) -> None:
        """All four closure updates are admitted members (R-CLOSURE)."""
        text = VALIDATE_HS.read_text(encoding="utf-8")
        for member in ("reentrant", "updatable", "single-entry",
                       "jumped-to"):
            self.assertIn('"%s"' % member, text)


SHAPE_PROBE_SOURCE = """-- SPDX-License-Identifier: Apache-2.0
-- | Minimal verdict probe for the w160 schema triad: prints one
-- verdict line per input file (scope class, decoder outcome,
-- canonical class). Test-only; not shipped.
module Main where

import CanonicalValidate (validateCanonical)
import Jstg.Ast (readAstDoc)
import Jstg.Json (JVal (..), parseJson)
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

astClass :: JVal -> String
astClass value = case readAstDoc value of
  Left message -> "left:" ++ message
  Right _ -> "right"

report :: FilePath -> IO ()
report path = do
  text <- readText path
  case parseJson text of
    Left message -> putStrLn (path ++ "|scope=parse-fail:" ++ message
      ++ "|ast=parse-fail:" ++ message ++ "|canon=parse-fail:" ++ message)
    Right value -> putStrLn (path ++ "|scope=" ++ canonClass (validateScope value)
      ++ "|ast=" ++ astClass value ++ "|canon=" ++ canonClass (validateCanonical text))

main :: IO ()
main = do
  hSetEncoding stdout utf8
  getArgs >>= mapM_ report
"""

SCHEMA_PROBE_SOURCE = """-- SPDX-License-Identifier: Apache-2.0
-- | Minimal schema probe for the w160 schema triad: the first argument
-- is the bound schema, the rest are documents. Test-only; not shipped.
module Main where

import Jstg.Json (JVal (..), parseJson)
import SchemaValidate (validateSchema)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (IOMode (ReadMode), hGetContents', hPutStrLn, hSetEncoding, stderr, stdout, utf8, withFile)
import Validate (Verdict (..))

readDoc :: FilePath -> IO JVal
readDoc path = do
  source <- withFile path ReadMode (\\handle -> hSetEncoding handle utf8 >> hGetContents' handle)
  case parseJson source of
    Right value -> pure value
    Left reason -> hPutStrLn stderr (path ++ ": JSON parse failure: " ++ reason) >> exitFailure

classOf :: Verdict -> String
classOf Pass = "pass"
classOf (Fail _) = "fail"
classOf (Uncovered _) = "uncovered"

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  args <- getArgs
  case args of
    (schemaPath : docs) -> do
      schema <- readDoc schemaPath
      mapM_ (\\path -> do
        doc <- readDoc path
        putStrLn (path ++ "|schema=" ++ classOf (validateSchema schema doc))) docs
    _ -> hPutStrLn stderr "usage: W160SchemaProbe SCHEMA DOC..." >> exitFailure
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
        "%s fails the lane gate:\\n%s" % (target.name, proc.stderr[-3000:]))
    return binary


class PixelW160SchemaMiniGate(unittest.TestCase):
    """The closed evaluator on mini-schemas mirroring the pinned defs."""

    @classmethod
    def setUpClass(cls) -> None:
        ghc = ghc_binary()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/ghc)")
        cls._tmp = tempfile.TemporaryDirectory(prefix="pixel-w160-schema-")
        tmp = Path(cls._tmp.name)
        probe = tmp / "W160SchemaProbe.hs"
        probe.write_text(SCHEMA_PROBE_SOURCE, encoding="utf-8")
        outdir = tmp / "obj"
        bindir = tmp / "bin"
        docs = tmp / "docs"
        outdir.mkdir()
        bindir.mkdir()
        docs.mkdir()
        schemas = {
            "join": MINI_JOIN_SCHEMA,
            "op": MINI_OP_SCHEMA,
            "ctor": MINI_CTOR_SCHEMA,
        }
        cls.schema_paths: dict[str, str] = {}
        for name, schema in schemas.items():
            path = docs / ("schema-" + name + ".json")
            path.write_text(_mini_doc(schema), encoding="utf-8")
            cls.schema_paths[name] = str(path)
        cls.cases = [
            # (schema, name, payload, expected class).
            ("join", "join-jumped-to",
             {"body": {}, "e": "let-no-escape", "rec": True,
              "update": "jumped-to"}, "pass"),
            ("join", "join-single-entry",
             {"body": {}, "e": "let", "rec": False,
              "update": "single-entry"}, "pass"),
            ("join", "join-bad-tag",
             {"body": {}, "e": "join", "rec": True,
              "update": "jumped-to"}, "fail"),
            ("join", "join-bad-update",
             {"body": {}, "e": "let", "rec": True,
              "update": "thunk"}, "fail"),
            ("join", "join-nonobject-body",
             {"body": [], "e": "let", "rec": True,
              "update": "reentrant"}, "fail"),
            ("op", "op-tagToEnum-with-tycon",
             {"args": [], "e": "op",
              "op": {"k": "primop", "name": "tagToEnum#"},
              "result_reps": [], "result_tycon": {}}, "pass"),
            ("op", "op-tagToEnum-no-tycon",
             {"args": [], "e": "op",
              "op": {"k": "primop", "name": "tagToEnum#"},
              "result_reps": []}, "pass"),
            ("op", "op-dataToTag-with-tycon",
             {"args": [], "e": "op",
              "op": {"k": "primop", "name": "dataToTag#"},
              "result_reps": [], "result_tycon": {}}, "pass"),
            ("op", "op-dataToTag-no-tycon",
             {"args": [], "e": "op",
              "op": {"k": "primop", "name": "dataToTag#"},
              "result_reps": []}, "pass"),
            ("op", "op-foreign-static",
             {"args": [], "e": "op",
              "op": {"conv": "capi", "is_function": True, "k": "foreign",
                     "label": "f", "safety": "unsafe",
                     "target": "static"},
              "result_reps": []}, "pass"),
            ("op", "op-unknown-kind",
             {"args": [], "e": "op",
              "op": {"is_function": True, "k": "staticptr",
                     "label": "l"},
              "result_reps": []}, "fail"),
            ("ctor", "ctor-tuple",
             {"id": "C", "rep_arity": 2, "tag": 1, "tycon": "T",
              "unboxed": "tuple"}, "pass"),
            ("ctor", "ctor-sum",
             {"id": "C", "rep_arity": 1, "tag": 1, "tycon": "T",
              "unboxed": "sum"}, "pass"),
            ("ctor", "ctor-field-reps",
             {"field_reps": [], "id": "C", "rep_arity": 0, "tag": 1,
              "tycon": "T"}, "pass"),
            ("ctor", "ctor-both",
             {"field_reps": [], "id": "C", "rep_arity": 2, "tag": 1,
              "tycon": "T", "unboxed": "tuple"}, "fail"),
            ("ctor", "ctor-neither",
             {"id": "C", "rep_arity": 0, "tag": 1,
              "tycon": "T"}, "fail"),
        ]
        doc_paths = []
        for schema, name, payload, _ in cls.cases:
            path = docs / (name + ".json")
            path.write_text(_mini_doc(payload), encoding="utf-8")
            doc_paths.append((schema, str(path)))
        cls.binary = build_probe(ghc, probe, outdir, bindir)
        cls.verdicts: dict[str, str] = {}
        for schema, path in doc_paths:
            proc = subprocess.run(
                [str(cls.binary), cls.schema_paths[schema], path],
                capture_output=True, text=True, timeout=280,
                cwd=str(ROOT))
            assert proc.returncode == 0, proc.stderr[-2000:]
            line = proc.stdout.strip()
            cls.verdicts[Path(line.split("|")[0]).stem] = line

    @classmethod
    def tearDownClass(cls) -> None:
        if hasattr(cls, "_tmp"):
            cls._tmp.cleanup()

    def _verdict_for(self, name: str) -> str:
        self.assertIn(name, self.verdicts, "no probe output for " + name)
        return self.verdicts[name]

    def test_mini_join_update_and_tag(self) -> None:
        """Both let tags and all valid updates admit; others refuse."""
        for name in ("join-jumped-to", "join-single-entry"):
            self.assertIn("|schema=pass", self._verdict_for(name))
        for name in ("join-bad-tag", "join-bad-update",
                     "join-nonobject-body"):
            self.assertIn("|schema=fail", self._verdict_for(name))

    def test_mini_op_tycon_position_is_free(self) -> None:
        """Schema admits the tycon on any op: the coupling is not hers."""
        for name in ("op-tagToEnum-with-tycon", "op-tagToEnum-no-tycon",
                     "op-dataToTag-with-tycon", "op-dataToTag-no-tycon",
                     "op-foreign-static"):
            self.assertIn("|schema=pass", self._verdict_for(name))

    def test_mini_op_unknown_kind_refuses(self) -> None:
        """An info-table-shaped unknown op fails the closed world."""
        self.assertIn("|schema=fail",
                      self._verdict_for("op-unknown-kind"))

    def test_mini_ctor_unboxed_xor(self) -> None:
        """Exactly one of field_reps/unboxed admits, as pinned."""
        for name in ("ctor-tuple", "ctor-sum", "ctor-field-reps"):
            self.assertIn("|schema=pass", self._verdict_for(name))
        for name in ("ctor-both", "ctor-neither"):
            self.assertIn("|schema=fail", self._verdict_for(name))


def _shape_case_docs() -> dict[str, str]:
    return {
        "doc-join-recursive": _join_doc(),
        "doc-unarised-multi": _unarised_doc(),
        "doc-tag-to-enum": _tag_to_enum_doc(True),
        "doc-data-to-tag": _data_to_tag_doc(False),
        "doc-single-entry": _single_entry_doc(),
        "doc-dead-end": _dead_end_doc(),
        "doc-unboxed-sum": _sum_doc(),
        "doc-op-tagToEnum-no-tycon": _tag_to_enum_doc(False),
        "doc-op-dataToTag-with-tycon": _data_to_tag_doc(True),
        "doc-op-unknown": _unknown_op_doc(),
        "doc-expr-unknown": _unknown_expr_doc(),
        "doc-join-nonrec-self": _nonrec_join_self_doc(),
        "doc-con-nonempty-arg-reps": _nonempty_arg_reps_doc(),
    }


_SHAPE: dict = {}


def _shape_verdicts() -> dict[str, str]:
    """Build the shape probe once per test-module run; cache verdicts."""
    if "verdicts" in _SHAPE:
        return _SHAPE["verdicts"]
    ghc = ghc_binary()
    if ghc is None:
        raise unittest.SkipTest("no GHC available (PINNED_GHC/ghc)")
    tmp = tempfile.TemporaryDirectory(prefix="pixel-w160-shape-")
    tmpdir = Path(tmp.name)
    probe = tmpdir / "W160ShapeProbe.hs"
    probe.write_text(SHAPE_PROBE_SOURCE, encoding="utf-8")
    outdir = tmpdir / "obj"
    bindir = tmpdir / "bin"
    docs = tmpdir / "docs"
    outdir.mkdir()
    bindir.mkdir()
    docs.mkdir()
    paths = []
    for name, text in _shape_case_docs().items():
        path = docs / (name + ".json")
        path.write_text(text, encoding="utf-8")
        paths.append(str(path))
    binary = build_probe(ghc, probe, outdir, bindir)
    committed = [str(TQUEUE), str(MEM), str(DATATAG_SMALL),
                 str(TAGTOENUM_BOOL)]
    proc = subprocess.run([str(binary)] + paths + committed,
                          capture_output=True, text=True, timeout=280,
                          cwd=str(ROOT))
    assert proc.returncode == 0, proc.stderr[-2000:]
    verdicts: dict[str, str] = {}
    for line in proc.stdout.splitlines():
        parts = line.split("|")
        verdicts[Path(parts[0]).stem] = "|".join(parts[1:])
    _SHAPE["tmp"] = tmp
    _SHAPE["verdicts"] = verdicts
    return verdicts


def tearDownModule() -> None:
    tmp = _SHAPE.pop("tmp", None)
    if tmp is not None:
        tmp.cleanup()


class PixelW160ShapeRegression(unittest.TestCase):
    """Real-producer shapes keep passing every layer end to end."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.verdicts = _shape_verdicts()

    def _verdict_for(self, name: str) -> str:
        self.assertIn(name, self.verdicts, "no probe output for " + name)
        return self.verdicts[name]

    def test_join_recursive_passes_all_layers(self) -> None:
        """Recursive let-no-escape join points: the live C4Rec shape."""
        self.assertEqual(self._verdict_for("doc-join-recursive"),
                         "scope=pass|ast=right|canon=pass")

    def test_unarised_multi_rep_passes_all_layers(self) -> None:
        """Multi-rep binder, multi alt-type, unboxed tuple table."""
        self.assertEqual(self._verdict_for("doc-unarised-multi"),
                         "scope=pass|ast=right|canon=pass")

    def test_tag_to_enum_with_tycon_passes(self) -> None:
        self.assertEqual(self._verdict_for("doc-tag-to-enum"),
                         "scope=pass|ast=right|canon=pass")

    def test_data_to_tag_without_tycon_passes(self) -> None:
        self.assertEqual(self._verdict_for("doc-data-to-tag"),
                         "scope=pass|ast=right|canon=pass")

    def test_committed_join_specimen_passes(self) -> None:
        """TQueue carries live join points, multi alts, unboxed ctors."""
        name = TQUEUE.stem
        self.assertEqual(self._verdict_for(name),
                         "scope=pass|ast=right|canon=pass")

    def test_committed_unarised_specimen_passes(self) -> None:
        """Mem carries live type_reps, multi alts, unboxed ctors."""
        name = MEM.stem
        self.assertEqual(self._verdict_for(name),
                         "scope=pass|ast=right|canon=pass")

    def test_committed_tag_docs_hold_version_gate(self) -> None:
        """Older drafts pass scope but sit outside the reader domain."""
        for path in (DATATAG_SMALL, TAGTOENUM_BOOL):
            verdict = self._verdict_for(path.stem)
            self.assertIn("scope=pass", verdict)
            self.assertIn("canon=pass", verdict)
            self.assertIn("ast=left:" + VERSION_GATE_NEEDLE, verdict)


class PixelW160ShapePositive(unittest.TestCase):
    """Valid boundary siblings of the audited shapes stay admitted."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.verdicts = _shape_verdicts()

    def _verdict_for(self, name: str) -> str:
        self.assertIn(name, self.verdicts, "no probe output for " + name)
        return self.verdicts[name]

    def test_single_entry_non_join_passes(self) -> None:
        self.assertEqual(self._verdict_for("doc-single-entry"),
                         "scope=pass|ast=right|canon=pass")

    def test_dead_end_closure_passes(self) -> None:
        """Top-level reentrant closure with args, dead_end, type_reps."""
        self.assertEqual(self._verdict_for("doc-dead-end"),
                         "scope=pass|ast=right|canon=pass")

    def test_unboxed_sum_passes(self) -> None:
        """The sum layout is the tuple layout's valid sibling."""
        self.assertEqual(self._verdict_for("doc-unboxed-sum"),
                         "scope=pass|ast=right|canon=pass")


class PixelW160ShapeNegative(unittest.TestCase):
    """Malformed inputs refuse at the owning layer, never Pass."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.verdicts = _shape_verdicts()

    def _verdict_for(self, name: str) -> str:
        self.assertIn(name, self.verdicts, "no probe output for " + name)
        return self.verdicts[name]

    def test_tag_to_enum_without_tycon_refused_by_reader(self) -> None:
        """The coupling is the reader's: scope still admits the shape."""
        verdict = self._verdict_for("doc-op-tagToEnum-no-tycon")
        self.assertIn("scope=pass", verdict)
        self.assertIn("canon=pass", verdict)
        self.assertIn("ast=left:" + TYCON_NEEDLE, verdict)

    def test_data_to_tag_with_tycon_refused_by_reader(self) -> None:
        """dataToTag# must not carry a tycon; scope still admits."""
        verdict = self._verdict_for("doc-op-dataToTag-with-tycon")
        self.assertIn("scope=pass", verdict)
        self.assertIn("canon=pass", verdict)
        self.assertIn("ast=left:" + TYCON_NEEDLE, verdict)

    def test_unknown_op_refused_by_reader(self) -> None:
        """No StaticPtr node: scope passes op kinds, the reader refuses."""
        verdict = self._verdict_for("doc-op-unknown")
        self.assertIn("scope=pass", verdict)
        self.assertIn("canon=pass", verdict)
        self.assertIn("ast=left:" + UNKNOWN_OP_NEEDLE, verdict)

    def test_unknown_expr_stays_uncovered_at_scope(self) -> None:
        verdict = self._verdict_for("doc-expr-unknown")
        self.assertIn("scope=uncovered:V4.1", verdict)
        self.assertIn(SCOPE_UNKNOWN_NEEDLE, verdict)
        self.assertIn("ast=left:" + UNKNOWN_EXPR_NEEDLE, verdict)

    def test_nonrec_join_self_use_fails_scope(self) -> None:
        """A non-recursive join rhs cannot see its own binder."""
        verdict = self._verdict_for("doc-join-nonrec-self")
        self.assertIn("scope=fail:V4.1:", verdict)
        self.assertIn("canon=pass", verdict)

    def test_nonempty_arg_reps_refused_by_reader(self) -> None:
        """The unariser rule lives in the reader: scope still admits."""
        verdict = self._verdict_for("doc-con-nonempty-arg-reps")
        self.assertIn("scope=pass", verdict)
        self.assertIn("canon=pass", verdict)
        self.assertIn("ast=left:" + ARG_REPS_NEEDLE, verdict)
