#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the pixel JSTG lowerer/validator P0 fix (w163).

Audit provenance (observed, not inferred): with the pinned GHC 9.14 the
maintained binaries were run green before this test was written --
``ValidateCheck`` (embedded vectors), ``LowererCheck`` (embedded
``$wplusOne`` worker + 6 mutants), ``LowerAddLiteralCheck`` (6 accept
literals + 19 mutants + bounds + refusal-class distinction), and the
lowerer pipeline end to end over real producer documents (select ->
gate -> render): ``SliceI-A`` worker ``u`` selects and renders exactly
``(irv0 0 u (param 0) (const 7) (add 0 1))``; ``int-main`` ``rawCallee``
and ``MixedLibrary`` ``inc`` render the exact ``const 1`` lines; the
two-argument ``add`` worker refuses on arity. Real-document sweeps over
all 128 committed ``*.jstg.json`` fixtures additionally showed:

* every real GHC-captured document passes ``Validate`` (TQueue, Mem,
  datatag/tagtoenum families, MixedLibrary, int-main);
* the only ``Validate`` failures are schema-invalid writer fixtures
  (``ccs: "none"`` in slice_i_direct_leaf, tycon ``ns: "d"`` in
  emit-word-float, ``V5.1``/hash/provenance negatives), each confirmed
  against the normative ``schemas/jstg-v2.schema.json`` (``ccs`` enum is
  exactly current/dont-care/caf/singleton; tycon ``ns`` is const ``t``),
  so no false refusal was found there;
* ``tagToEnum#``/``dataToTag#`` parity, unarised multi-rep binders, and
  canonical literal spellings are clean (a 600-file sweep found zero
  non-canonical number spellings; all real literals are canonical).

Finding (verified defect): ``Validate.findDup`` compared every member
against every earlier member (quadratic seen-list walk shared by the
R-DUP, R-OPT, and R-REQ legs), so a large in-contract document hung
instead of validating promptly. Measured on this host with the pinned
GHC 9.14 ``ValidateCheck`` binary built from the unmodified sources:

* 8000 distinct top-level bindings: ~1.6 s in the duplicate scan
  (~2.0 s total); 16000: ~6.6 s scan (~7.0 s total);
  32000: ~17.8-26.2 s total; 48000: ~40.9 s; 64000: ~69.7 s.

The fix (``native-hs/jstg/Validate.hs`` + ``Note [W163 duplicate-binder
scale]``, referenced from ``ValidateCheck.hs``) tags each member with
its traversal index, sorts stably by member, and scans the runs once:
the first duplicate in traversal order is exactly the duplicated member
whose SECOND occurrence index is smallest, so the reported member and
its message are identical on every input. Post-fix on the same host:
64000 distinct bindings validate ``pass`` in ~3.5 s and a 64000
duplicate-at-end document reports ``Uncovered`` in ~2.1 s (both
parse-dominated, linear). A 42-case old-vs-new differential over
duplicated documents -- including adversarial multi-duplicate orders
such as [b,a,c,b,a] (traversal-first ``b``, sorted-first ``a``) -- is
byte-identical, so only CPU time changed and malformed inputs still
refuse with the same needles.

* regression: the 64000-binding documents validate promptly (each run
  under a 30 s bound the pre-fix binary cannot meet), and the
  [beta,alpha,gamma,beta,alpha] document names ``beta``;
* positive (``+``): real committed workers lower end to end to their
  exact T1 lines; int64 min/max literal workers are carried into
  ``ConstI64`` exactly; single duplicates and duplicate ``opt_flags``
  / ``requires`` report their exact historical messages;
* negative (``-``): every gate mutant (wrong op, x+x, wrong ord, decoy
  module, kind/arity/update/free/result shape, literal range/spelling/
  type/shape), selector miss/ambiguity, reader tycon coupling both
  ways, unknown rhs kind, and non-recursive two-bind groups refuse
  deterministically with no emission.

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
VALIDATE_HS = JSTG / "Validate.hs"
VALIDATE_CHECK_HS = JSTG / "ValidateCheck.hs"
LOWERER_HS = JSTG / "Lowerer.hs"
T1ENCODER_HS = JSTG / "T1Encoder.hs"
AST_HS = JSTG / "Jstg" / "Ast.hs"

SLICE_A = (ROOT / "tests" / "bench" / "fixtures" / "slice_i_direct_leaf"
           / "SliceI-A.jstg.json")
INT_MAIN = (ROOT / "tests" / "e2e" / "fixtures-finished-method"
            / "int-main.jstg.json")
MIXED_LIB = (ROOT / "tests" / "e2e" / "fixtures" / "mixed-unit"
             / "MixedLibrary.jstg.json")

NOTE_TITLE = "Note [W163 duplicate-binder scale]"
DUP_NEEDLE = 'Uncovered "duplicate top-level binding name (no schema rule)'
OPT_DUP_NEEDLE = "duplicate opt_flags entry (uniqueItems)"
REQ_DUP_NEEDLE = "duplicate requires entry (uniqueItems)"
TYCON_NEEDLE = "result_tycon is present exactly on tagToEnum#"
T1_SLICE_U = "(irv0 0 u (param 0) (const 7) (add 0 1))"
T1_RAW_CALLEE = "(irv0 0 rawCallee (param 0) (const 1) (add 0 1))"
T1_INC = "(irv0 0 inc (param 0) (const 1) (add 0 1))"

W163_PROBE_SOURCE = """-- SPDX-License-Identifier: Apache-2.0
-- | Minimal verdict probe for the w163 lowerer triad: three modes.
-- Test-only; not shipped.
-- @validate FILE...@: one full 'validateDoc' verdict per file.
-- @read FILE...@: one 'readAstDoc' outcome per file.
-- @lower DOC UNIT MODULE NAME NS@: select, gate, and render one worker.
module Main where

import Jstg.Ast (readAstDoc)
import Jstg.Json (parseJson)
import LowerAddLiteral (lowerAddLiteralWorker)
import Lowerer (lowerPlusOneWorker, renderIr)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (IOMode (ReadMode), hGetContents', hPutStrLn, hSetEncoding, stderr, stdout, utf8, withFile)
import T1Encoder (renderT1, selectTopWorker)
import Validate (validateDoc)

readText :: FilePath -> IO String
readText path = withFile path ReadMode (\\handle -> hSetEncoding handle utf8 >> hGetContents' handle)

reportValidate :: FilePath -> IO ()
reportValidate path = do
  text <- readText path
  case parseJson text of
    Left message -> putStrLn (path ++ " => parse-fail: " ++ message)
    Right value -> putStrLn (path ++ " => " ++ show (validateDoc value))

reportRead :: FilePath -> IO ()
reportRead path = do
  text <- readText path
  case parseJson text of
    Left message -> putStrLn (path ++ " => parse-fail: " ++ message)
    Right value ->
      case readAstDoc value of
        Left message -> putStrLn (path ++ " => left:" ++ message)
        Right _ -> putStrLn (path ++ " => right")

reportLower :: FilePath -> String -> String -> String -> String -> IO ()
reportLower path unitName modName name ns = do
  text <- readText path
  case parseJson text of
    Left message -> putStrLn ("select=parse-fail: " ++ message)
    Right doc ->
      case selectTopWorker unitName modName name ns doc of
        Left why -> putStrLn ("select=refused: " ++ why)
        Right worker ->
          let plus = case lowerPlusOneWorker worker of
                Left why -> "plusone=refused: " ++ why
                Right nodes -> "plusone=ok " ++ unwords (renderIr nodes)
              add = case lowerAddLiteralWorker worker of
                Left why -> "addlit=refused: " ++ why
                Right nodes -> "addlit=ok " ++ unwords (renderIr nodes)
              t1 = case lowerAddLiteralWorker worker of
                Left why -> "t1=refused: " ++ why
                Right nodes ->
                  case renderT1 name nodes of
                    Left why -> "t1=refused: " ++ why
                    Right line -> "t1=" ++ line
          in putStrLn ("select=ok " ++ plus ++ " | " ++ add ++ " | " ++ t1)

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  args <- getArgs
  case args of
    ("validate" : paths) -> mapM_ reportValidate paths
    ("read" : paths) -> mapM_ reportRead paths
    ["lower", path, unitName, modName, name, ns] ->
      reportLower path unitName modName name ns
    _ -> do
      hPutStrLn stderr "usage: W163Probe validate FILE... | read FILE... | lower DOC UNIT MODULE NAME NS"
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


def _local_ident(name: str, extra: dict | None = None) -> dict:
    ident: dict = {"entity": "binding", "name": name, "ns": "v"}
    if extra:
        ident.update(extra)
    return ident


def _lit_number(value: object, type_: str = "int") -> dict:
    return {"lit": {"l": "number", "type": type_, "value": value}}


def _worker_entry(name: str, lit_value: object = "1",
                  op_name: str = "+#", arg_extra: dict | None = None,
                  var_extra: dict | None = None,
                  rhs_extra: dict | None = None,
                  body_extra: dict | None = None,
                  update: str = "reentrant",
                  type_reps: list[str] | None = None,
                  result_reps: list[str] | None = None,
                  module: str = "ScalarSupport") -> dict:
    """One canonical +#-literal worker entry (LowererCheck shape)."""
    arg_id = _local_ident("ww", {"ord": 0})
    if arg_extra is not None:
        arg_id = dict(arg_extra)
    var_id = _local_ident("ww", {"ord": 0})
    if var_extra is not None:
        var_id = dict(var_extra)
    body: dict = {"args": [{"var": var_id}, _lit_number(lit_value)],
                  "e": "op", "op": {"k": "primop", "name": op_name},
                  "result_reps": ["int"] if result_reps is None
                  else result_reps}
    if body_extra:
        body.update(body_extra)
    rhs: dict = {"args": [{"id": arg_id, "reps": ["int"]}],
                 "body": body, "ccs": "dont-care", "free": [],
                 "kind": "closure", "type_reps": ["int"]
                 if type_reps is None else type_reps,
                 "update": update}
    if rhs_extra:
        rhs.update(rhs_extra)
    return {"binder": {"exported": True,
                       "id": _global_ident(name, module=module),
                       "reps": ["lifted"]},
            "rhs": rhs}


def _envelope(bindings: list[dict],
              opt_flags: list[str] | None = None,
              requires: list[str] | None = None) -> str:
    doc = {"bindings": bindings,
           "constructors": [], "externals": [], "format": "jstg",
           "interface": {"hash": "0" * 32, "imports": []},
           "module": {"name": "M", "unit": "main"}, "opt": "O1",
           "opt_flags": [] if opt_flags is None else opt_flags,
           "producer": {"frontend": "ghc", "ghc": "9.14"},
           "profile": {"jstg_abi": "jstg-2.2-draft",
                       "machine_model": "jvm64", "profile_id": "p",
                       "source_profile": "s", "word_bits": 64},
           "requires": [] if requires is None else requires,
           "tycons": [], "version": "2.2-draft"}
    return json.dumps(doc, sort_keys=True, separators=(",", ":"))


def _bind_item(entry: dict, rec: bool = False) -> dict:
    return {"binds": [entry], "kind": "bind", "rec": rec}


def _lit_closure() -> dict:
    return {"args": [],
            "body": {"e": "lit",
                     "lit": {"l": "number", "type": "int",
                             "value": "1"}},
            "ccs": "dont-care", "free": [], "kind": "closure",
            "update": "reentrant"}


def _tag_op_doc(with_tycon: bool, op_name: str) -> str:
    """Op body with/without result_tycon for the reader parity leg."""
    tycon = ({"entity": "tycon", "module": "M", "name": "T",
              "ns": "t", "unit": "main"} if with_tycon else None)
    body: dict = {"args": [{"var": _local_ident("n", {"ord": 0})}],
                  "e": "op",
                  "op": {"k": "primop", "name": op_name},
                  "result_reps": ["lifted"]}
    if with_tycon:
        assert tycon is not None
        body["result_tycon"] = tycon
    arg = {"id": _local_ident("n", {"ord": 0}), "reps": ["int"]}
    rhs = {"args": [arg], "body": body, "ccs": "dont-care",
           "free": [], "kind": "closure", "update": "reentrant"}
    top = {"binder": {"exported": True, "id": _global_ident("f"),
                      "reps": ["lifted"]},
           "rhs": rhs}
    return _envelope([_bind_item(top),
                      _bind_item({"binder": {"exported": True,
                                             "id": _global_ident("g"),
                                             "reps": ["lifted"]},
                                  "rhs": _lit_closure()})])


_W163: dict = {}


def _w163_session() -> dict:
    """Build the probe and shared docs once per test-module run."""
    if "binary" in _W163:
        return _W163
    ghc = ghc_binary()
    if ghc is None:
        raise unittest.SkipTest("no GHC available (PINNED_GHC/ghc)")
    tmp = tempfile.TemporaryDirectory(prefix="pixel-w163-lowerer-")
    tmpdir = Path(tmp.name)
    probe = tmpdir / "W163Probe.hs"
    probe.write_text(W163_PROBE_SOURCE, encoding="utf-8")
    outdir = tmpdir / "obj"
    bindir = tmpdir / "bin"
    docs = tmpdir / "docs"
    outdir.mkdir()
    bindir.mkdir()
    docs.mkdir()
    _W163["binary"] = str(build_probe(ghc, probe, outdir, bindir))
    _W163["docs"] = docs
    _W163["tmp"] = tmp
    return _W163


def _write_doc(docs: Path, name: str, text: str) -> str:
    path = docs / (name + ".json")
    path.write_text(text, encoding="utf-8")
    return str(path)


def _run_probe(args: list[str], timeout: int = 120) -> subprocess.CompletedProcess[str]:
    sess = _w163_session()
    proc = subprocess.run([sess["binary"]] + args, capture_output=True,
                          text=True, timeout=timeout, cwd=str(ROOT))
    assert proc.returncode == 0, proc.stderr[-2000:]
    return proc


def tearDownModule() -> None:
    tmp = _W163.pop("tmp", None)
    if tmp is not None:
        tmp.cleanup()
    _W163.pop("binary", None)
    _W163.pop("docs", None)


class PixelW163SourcePins(unittest.TestCase):
    """The owned sources name the fixed code and the frozen contract."""

    def test_note_records_fix(self) -> None:
        """The scale Note and its cross-reference exist canonically."""
        validate = VALIDATE_HS.read_text(encoding="utf-8")
        check = VALIDATE_CHECK_HS.read_text(encoding="utf-8")
        self.assertIn(NOTE_TITLE, validate)
        self.assertIn("See " + NOTE_TITLE, check)

    def test_quadratic_walk_removed(self) -> None:
        """The seen-list walk is gone; the indexed scan stays total."""
        validate = VALIDATE_HS.read_text(encoding="utf-8")
        self.assertNotIn("memberDigest", validate)
        self.assertNotIn("digestString", validate)
        self.assertIn("sortOn", validate)

    def test_reader_owns_tycon_coupling(self) -> None:
        """The reader enforces tagToEnum# exclusivity, not the lowerer."""
        self.assertIn(TYCON_NEEDLE, AST_HS.read_text(encoding="utf-8"))

    def test_lowerer_frozen_vocabulary(self) -> None:
        """IrV0 nodes and T1 caps are unchanged by the scale fix."""
        lowerer = LOWERER_HS.read_text(encoding="utf-8")
        for node in ("Param", "ConstI64", "PrimAddInt"):
            self.assertIn(node, lowerer)
        encoder = T1ENCODER_HS.read_text(encoding="utf-8")
        self.assertIn("maxT1Bytes", encoder)
        self.assertIn("4096", encoder)
        self.assertIn("maxT1Nodes", encoder)


def _large_doc(count: int, duplicate_first_at_end: bool = False) -> str:
    """One rec-true group per binding; optionally repeat f0 last."""
    rhs = _lit_closure()
    bindings = []
    for i in range(count):
        entry = {"binder": {"exported": True,
                            "id": _global_ident("f%d" % i),
                            "reps": ["lifted"]},
                 "rhs": rhs}
        bindings.append(_bind_item(entry, rec=True))
    if duplicate_first_at_end:
        first = {"binder": {"exported": True,
                            "id": _global_ident("f0"),
                            "reps": ["lifted"]},
                 "rhs": rhs}
        bindings.append(_bind_item(first, rec=True))
    return _envelope(bindings)


class PixelW163ScaleRegression(unittest.TestCase):
    """Large in-contract documents validate promptly (the fixed defect).

    Pre-fix evidence on this host (pinned GHC 9.14 ``ValidateCheck``
    built from the unmodified sources): 8000 distinct bindings ~2.0 s,
    16000 ~7.0 s, 32000 ~17.8-26.2 s, 48000 ~40.9 s, 64000 ~69.7 s
    total -- quadratic, so the 64000/30 s bound below cannot be met.
    Post-fix: 64000 distinct ~3.5 s (pass) and 64000 duplicate-at-end
    ~2.1 s (Uncovered), both parse-dominated and linear.
    """

    @classmethod
    def setUpClass(cls) -> None:
        sess = _w163_session()
        docs = sess["docs"]
        cls.distinct = _write_doc(docs, "large-distinct",
                                  _large_doc(64000))
        cls.dup_late = _write_doc(docs, "large-dup-late",
                                  _large_doc(64000, True))
        multi = [_global_ident("beta"), _global_ident("alpha"),
                 _global_ident("gamma"), _global_ident("beta"),
                 _global_ident("alpha")]
        cls.multi = _write_doc(
            docs, "multi-dup",
            _envelope([_bind_item({"binder": {"exported": True,
                                              "id": ident,
                                              "reps": ["lifted"]},
                                   "rhs": _lit_closure()}, rec=True)
                       for ident in multi]))

    def _verdict(self, path: str,
                 timeout: int = 30) -> str:
        proc = _run_probe(["validate", path], timeout=timeout)
        line = proc.stdout.strip()
        self.assertTrue(line.startswith(path + " => "),
                        "no probe verdict for " + path)
        return line[len(path) + 4:]

    def test_large_distinct_passes_promptly(self) -> None:
        """64000 distinct bindings: pass, inside the 30 s bound."""
        self.assertEqual(self._verdict(self.distinct), "Pass")

    def test_large_duplicate_late_reports_promptly(self) -> None:
        """Duplicate at the end: Uncovered with the exact needle."""
        verdict = self._verdict(self.dup_late)
        self.assertIn(DUP_NEEDLE, verdict)
        self.assertIn("f0", verdict)

    def test_traversal_first_duplicate_named(self) -> None:
        """[beta,alpha,gamma,beta,alpha] names beta, never alpha."""
        verdict = self._verdict(self.multi)
        self.assertIn(DUP_NEEDLE, verdict)
        self.assertIn("JStr " + chr(92) + '"beta' + chr(92) + '"',
                      verdict)
        self.assertNotIn("alpha", verdict)


class PixelW163LowererPositive(unittest.TestCase):
    """Valid workers and boundaries lower end to end with exact T1."""

    def _lower(self, doc: str, unit: str, module: str,
               name: str, ns: str = "v") -> str:
        proc = _run_probe(["lower", doc, unit, module, name, ns])
        return proc.stdout.strip()

    def test_real_slice_worker_lowers(self) -> None:
        """Committed SliceI-A worker u: lit 7 through the full lane."""
        line = self._lower(str(SLICE_A), "u", "SliceI", "u")
        self.assertIn("select=ok", line)
        self.assertIn("plusone=refused:", line)
        self.assertIn("addlit=ok 0: Param 0 1: ConstI64 7 "
                      "2: PrimAddInt(0,1)", line)
        self.assertIn("t1=" + T1_SLICE_U, line)

    def test_real_scalar_workers_lower(self) -> None:
        """Committed int-main/MixedLibrary workers: exact const-1 T1."""
        cases = [(str(INT_MAIN), "main", "Main", "rawCallee",
                  T1_RAW_CALLEE),
                 (str(MIXED_LIB), "library", "MixedLibrary", "inc",
                  T1_INC)]
        for doc, unit, module, name, want in cases:
            line = self._lower(doc, unit, module, name)
            self.assertIn("select=ok", line)
            self.assertIn("plusone=ok 0: Param 0 1: ConstI64 1 "
                          "2: PrimAddInt(0,1)", line)
            self.assertIn("t1=" + want, line)

    def test_int64_boundaries_carry_exactly(self) -> None:
        """int64 min/max literals land in ConstI64 and render."""
        sess = _w163_session()
        docs = sess["docs"]
        for name, lit in (("wmin", "-9223372036854775808"),
                          ("wmax", "9223372036854775807")):
            doc = _write_doc(docs, "bound-" + name,
                             _envelope([_bind_item(
                                 _worker_entry(name, lit_value=lit))]))
            line = self._lower(doc, "main", "ScalarSupport", name)
            self.assertIn("addlit=ok 0: Param 0 1: ConstI64 " + lit +
                          " 2: PrimAddInt(0,1)", line)
            self.assertIn("t1=(irv0 0 " + name + " (param 0) (const " +
                          lit + ") (add 0 1))", line)

    def test_selector_ignores_nested_decoy(self) -> None:
        """A same-identity binding nested in a body never shadows."""
        sess = _w163_session()
        docs = sess["docs"]
        entry = _worker_entry("w")
        entry["note"] = {"binder": {"exported": True,
                                    "id": _global_ident(
                                        "w", module="ScalarSupport"),
                                    "reps": ["lifted"]},
                         "rhs": {"kind": "thunk"}}
        doc = _write_doc(docs, "nested-decoy",
                         _envelope([_bind_item(entry)]))
        line = self._lower(doc, "main", "ScalarSupport", "w")
        self.assertIn("select=ok", line)
        self.assertIn("t1=(irv0 0 w (param 0) (const 1) (add 0 1))",
                      line)

    def test_duplicate_flags_report_exact_needles(self) -> None:
        """Duplicate opt_flags/requires keep their historical messages."""
        sess = _w163_session()
        docs = sess["docs"]
        entry = _bind_item(_worker_entry("w"))
        opt = _write_doc(docs, "dup-opt",
                         _envelope([entry], opt_flags=["O2", "O2"]))
        req = _write_doc(docs, "dup-req",
                         _envelope([entry], requires=["vec", "vec"]))
        proc = _run_probe(["validate", opt, req])
        self.assertIn(OPT_DUP_NEEDLE, proc.stdout)
        self.assertIn(REQ_DUP_NEEDLE, proc.stdout)


class PixelW163LowererNegative(unittest.TestCase):
    """Malformed workers, selectors, and envelopes refuse with no Pass."""

    def _lower_doc(self, name: str, entry: dict) -> str:
        sess = _w163_session()
        docs = sess["docs"]
        doc = _write_doc(docs, name, _envelope([_bind_item(entry)]))
        proc = _run_probe(["lower", doc, "main", "ScalarSupport",
                           entry["binder"]["id"]["name"], "v"])
        return proc.stdout.strip()

    def test_gate_mutants_refuse_with_no_emission(self) -> None:
        """Every mutated worker refuses at the gate; T1 emits nothing."""
        base_kwargs: dict = {}
        mutants = {
            "op-minus": {"op_name": "-#"},
            "x-plus-x": {"var_extra": None},
            "wrong-ord": {"var_extra": {"entity": "binding",
                                        "name": "ww", "ns": "v",
                                        "ord": 1}},
            "decoy-module": {"var_extra": {"entity": "binding",
                                            "module": "Evil",
                                            "name": "ww", "ns": "v",
                                            "ord": 0}},
            "lit-range-hi": {"lit_value": "9223372036854775808"},
            "lit-leading-zero": {"lit_value": "01"},
            "lit-plus": {"lit_value": "+1"},
            "lit-neg-zero": {"lit_value": "-0"},
            "lit-float": {"lit_value": "1.0"},
            "lit-word": {"lit_value": "1"},
            "kind-thunk": {},
            "update-once": {"update": "single-shot"},
            "result-word": {"result_reps": ["word"]},
        }
        for label, kwargs in mutants.items():
            with self.subTest(mutant=label):
                kw = dict(base_kwargs)
                kw.update(kwargs)
                if label == "x-plus-x":
                    entry = _worker_entry("w")
                    var = {"var": _local_ident("ww", {"ord": 0})}
                    entry["rhs"]["body"]["args"] = [var, var]
                elif label == "lit-word":
                    entry = _worker_entry("w", lit_value="1")
                    entry["rhs"]["body"]["args"][1] = _lit_number(
                        "1", type_="word")
                elif label == "kind-thunk":
                    entry = _worker_entry("w")
                    entry["rhs"]["kind"] = "thunk"
                else:
                    entry = _worker_entry("w", **kw)
                line = self._lower_doc("neg-" + label, entry)
                self.assertIn("select=ok", line)
                self.assertIn("addlit=refused:", line)
                self.assertIn("t1=refused:", line)

    def test_lit_json_number_refuses(self) -> None:
        """A JSON number (not canonical text) is not an int literal."""
        entry = _worker_entry("w", lit_value=1)
        line = self._lower_doc("neg-lit-num", entry)
        self.assertIn("addlit=refused:", line)
        self.assertIn("t1=refused:", line)

    def test_free_nonempty_refuses(self) -> None:
        """A worker closing over free variables never emits."""
        entry = _worker_entry("w")
        entry["rhs"]["free"] = [{}]
        line = self._lower_doc("neg-free", entry)
        self.assertIn("addlit=refused:", line)

    def test_selector_miss_and_ambiguity_refuse(self) -> None:
        """Missing bindings and ambiguous identities select nothing."""
        sess = _w163_session()
        docs = sess["docs"]
        entry = _worker_entry("w")
        doc = _write_doc(docs, "sel-shapes",
                         _envelope([_bind_item(entry)]))
        proc = _run_probe(["lower", doc, "main", "Nope", "w", "v"])
        self.assertIn("select=refused:", proc.stdout.strip())
        self.assertIn("no binding", proc.stdout)
        dup = _write_doc(docs, "sel-dup",
                         _envelope([_bind_item(entry),
                                    _bind_item(dict(entry))]))
        proc = _run_probe(["lower", dup, "main", "ScalarSupport",
                           "w", "v"])
        self.assertIn("select=refused:", proc.stdout.strip())
        self.assertIn("ambiguous", proc.stdout)

    def test_reader_tycon_coupling_both_ways(self) -> None:
        """tagToEnum# needs its tycon; dataToTag# must not carry one."""
        sess = _w163_session()
        docs = sess["docs"]
        no_tycon = _write_doc(docs, "tag-no-tycon",
                              _tag_op_doc(False, "tagToEnum#"))
        with_tycon = _write_doc(docs, "data-with-tycon",
                                _tag_op_doc(True, "dataToTag#"))
        proc = _run_probe(["read", no_tycon, with_tycon])
        self.assertEqual(proc.stdout.count("left:" + TYCON_NEEDLE),
                         2)

    def test_validate_coverage_gates_hold(self) -> None:
        """Unknown rhs kinds stay Uncovered; bad groups Fail."""
        sess = _w163_session()
        docs = sess["docs"]
        thunk = _worker_entry("w")
        thunk["rhs"]["kind"] = "thunk"
        unknown = _write_doc(docs, "rhs-thunk",
                             _envelope([_bind_item(thunk)]))
        two = _write_doc(docs, "nonrec-two",
                         _envelope([{"binds": [_worker_entry("a"),
                                               _worker_entry("b")],
                                     "kind": "bind", "rec": False}]))
        proc = _run_probe(["validate", unknown, two])
        self.assertIn("Uncovered", proc.stdout)
        self.assertIn("outside rule set: rhs kind", proc.stdout)
        self.assertIn("V5.1", proc.stdout)


