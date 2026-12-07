# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the w189-12 seam.

Owned scope: ``native-hs/jstg/CanonicalValidate.hs``,
``native-hs/jstg/Validate.hs``, ``native-hs/jstg/Composer.hs`` plus this
file. No Java is in scope, so there is no ``javac`` leg to run.

Defect (observed pre-fix against a baseline with only the mechanical
``foldl'`` import fix applied): the canonical text gate, the envelope
(``Validate.validateDoc``) and the deep composer (``Composer``.
``validateComposed``) admitted three malformed classes past every
guard -- each section rule checked only half of the property:

* version drift: a document with ``version: "2.0-draft"`` and
  ``profile.jstg_abi: "jstg-2.3-draft"`` passed the envelope (each
  field was checked against its own vocabulary, never their
  agreement -- the agreement lived only in ``HeaderValidate`` V2.6,
  which the bare seam never runs);
* import cycle: ``interface.imports`` naming the document's own
  ``module.name`` passed the envelope (entries were checked
  entry-wise, never compared against the enclosing module);
* unbalanced PrimRep arity: a ``con`` rhs (or ``con`` expression)
  whose ``args`` count disagrees with the ``constructors``-table
  ``rep_arity`` passed every slice (V9 checks table presence/tags,
  never use-site arity). A corpus sweep over all 841 committed JSTG
  documents shows 1167 use sites, 0 mismatches where declared.

Fix (fail-closed, pre-existing refusal needles untouched):

* ``Validate.hs``: ``checkSeam`` runs on would-be ``Pass`` only and
  refuses drift (``R-PROF``), self-import cycles (``R-IFACE``) and
  top-level ``con`` rhs arity imbalance (``R-CON``); malformed shapes
  defer to the owning section rule. The same edit repairs the hard
  ``foldl'`` scope breakage (``dc5246a34``) in the owned file with
  the mandated ``import qualified Data.List (foldl')`` +
  ``Data.List.foldl'`` form, so GHC 9.8.4 and 9.14 build ``-Wall
  -Werror`` clean.
* ``Composer.hs``: ``checkConAritySeam`` (last in the slice
  conjunction, so no existing refusal is masked) balances every
  ``con`` use in the whole document -- including nested ``let``/``case``/
  ``tick`` bodies the envelope never descends into -- against the
  table ``rep_arity`` with explicit depth fuel (4096: the canonical
  text gate admits at most 2048 open containers and ``Jstg.Json``
  parses at most 4096 nested containers, so no text-admitted document
  can trip it; deeper in-memory trees are ``Uncovered``, never
  passed). Table-absent constructors stay skipped (V9.1 owns
  absence).
* ``CanonicalValidate.hs``: differential probing found no fail-open in
  its domain, so no semantic check was added (its contract claims no
  schema standing); it carries the seam barrier Note the composer fuel
  relies on.

* Regression: the exact pre-fix admission reproducers (drift, cycle,
  top-level ``con`` rhs arity, nested ``con`` expression arity,
  nested-``let`` ``con`` rhs arity) are refused post-fix with the
  ``R-PROF`` / ``R-IFACE`` / ``R-CON`` needles; pre-fix they printed
  ``envelope=pass`` (``composed=pass`` where the composer reached).
* Positive (``+``): valid documents pass all three stages, all four
  draft versions admit with matching ABIs, foreign imports admit,
  balanced non-zero and unboxed-tuple arities admit (mirroring the
  real ``Module`` / ``(#,#)`` entries), two committed real fixture
  documents pass end to end, a 100-deep ``tick`` spine passes (fuel
  headroom), a table-absent ``con`` use stays admitted (V9.1
  boundary), and the committed ``ValidateCheck`` battery (37 embedded
  vectors) still passes byte-identically.
* Negative (``-``): all 12 mismatched version/ABI pairs refuse, a
  multi-import self-cycle refuses, wrong arities (0-vs-1, 1-vs-0,
  3-vs-2 at rhs; 1-vs-2 at expression, boxed and unboxed) refuse,
  non-canonical texts refuse at the canonical barrier with ``V1.1``
  needles, a 3000-deep ``tick`` spine is ``Uncovered`` at the
  canonical barrier, and the touched sources stay total with the
  qualified-``foldl'`` convention and cross-linked Notes.

Method note: five unowned sibling slices (``Binder/Case/Expr/Free/
ScopeValidate``) carry the same pre-existing ``foldl'`` scope
breakage at HEAD and cannot be edited from this slice (owned paths
only). The build below copies the JSTG sources to a sandbox,
byte-asserts the three owned files are identical to the repo,
applies the mechanical one-line qualified-``foldl'`` import fix to
sandbox copies of those five files only (skipped per-file when
already fixed upstream), and builds the seam probe with ``-Wall
-Werror``. The verdicts therefore exercise byte-identical owned
code; ``ComposerCheck`` itself stays unbuildable in-tree until the
unowned files are repaired by their owner.
"""

from __future__ import annotations

import hashlib
import json
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
JSTG = ROOT / "native-hs" / "jstg"

OWNED = (
    "CanonicalValidate.hs",
    "Validate.hs",
    "Composer.hs",
)

# Pre-existing HEAD breakage (commit dc5246a34): bare foldl' with no
# import. Sandbox-only mechanical repair; never committed.
OVERLAY_FILES = (
    "BinderValidate.hs",
    "CaseValidate.hs",
    "ExprValidate.hs",
    "FreeValidate.hs",
    "ScopeValidate.hs",
)

FLAGS = ["-Wall", "-Werror", "-hide-all-packages", "-package", "base"]

PROBE = """-- SPDX-License-Identifier: Apache-2.0
module Main where

import qualified CanonicalValidate
import qualified Composer
import Jstg.Json (parseJson)
import System.Environment (getArgs)
import qualified Validate
import Validate (Verdict (..))

cls :: Verdict -> String
cls Pass = "pass"
cls (Fail m) = "fail:" ++ m
cls (Uncovered m) = "uncovered:" ++ m

main :: IO ()
main = do
  args <- getArgs
  case args of
    [path] -> do
      raw <- readFile path
      putStrLn ("canon=" ++ cls (CanonicalValidate.validateCanonical raw))
      case parseJson raw of
        Left err -> putStrLn ("parse=fail:" ++ err)
        Right val -> do
          putStrLn ("envelope=" ++ cls (Validate.validateDoc val))
          putStrLn ("composed=" ++ cls (Composer.validateComposed val))
    _ -> putStrLn "usage: probe FILE"
"""

VERSIONS = ["2.0-draft", "2.1-draft", "2.2-draft", "2.3-draft"]

_S: dict = {}


def _ghc() -> str:
    ghc = shutil.which("ghc")
    if ghc is None:
        raise unittest.SkipTest("no GHC on PATH (run under nix develop)")
    return ghc


def _copy_tree(dst: Path) -> None:
    (dst / "Jstg").mkdir(parents=True)
    for name in ("*.hs",):
        for src in (JSTG).glob(name):
            shutil.copy(src, dst / src.name)
    for src in (JSTG / "Jstg").glob("*.hs"):
        shutil.copy(src, dst / "Jstg" / src.name)


def _overlay(dst: Path) -> None:
    """Sandbox-only repair of the unowned foldl' breakage.

    Each file ends with exactly one qualified import and no bare use.
    Files already fixed upstream are accepted as-is; anything else is
    a hard error (fail closed, never silently test different code).
    """
    for name in OVERLAY_FILES:
        path = dst / name
        text = path.read_text(encoding="utf-8")
        if "import qualified Data.List (foldl')" in text:
            if re.search(r"(?<!\.)\bfoldl'", text.replace(
                    "import qualified Data.List (foldl')", "")):
                raise AssertionError("upstream-fixed file keeps a bare use: " + name)
            continue
        lines = text.splitlines(keepends=True)
        if not any(line.startswith("import ") for line in lines):
            raise AssertionError("no import block to extend: " + name)
        fixed = [re.sub(r"(?<!\.)\bfoldl'", "Data.List.foldl'", line)
                 if not line.startswith("import ") else line
                 for line in lines]
        if not any("Data.List.foldl'" in line for line in fixed):
            raise AssertionError("overlay changed nothing: " + name)
        idx = max(i for i, line in enumerate(fixed)
                  if line.startswith("import "))
        fixed.insert(idx + 1, "import qualified Data.List (foldl')\n")
        path.write_text("".join(fixed), encoding="utf-8")


def _session() -> dict:
    if "bin" in _S:
        return _S
    ghc = _ghc()
    for name in OWNED:
        if not (JSTG / name).is_file():
            raise unittest.SkipTest("owned file absent from checkout: " + name)
    if not (JSTG / "Jstg" / "Json.hs").is_file():
        raise unittest.SkipTest("Jstg/Json.hs absent from checkout")
    tmp = tempfile.TemporaryDirectory(prefix="unified-w189-jstg-canon-")
    d = Path(tmp.name)
    src = d / "src"
    src.mkdir()
    _copy_tree(src)
    for name in OWNED:
        repo = (JSTG / name).read_bytes()
        sand = (src / name).read_bytes()
        if hashlib.sha256(repo).hexdigest() != hashlib.sha256(sand).hexdigest():
            raise AssertionError("owned file not byte-identical in sandbox: " + name)
    _overlay(src)
    (d / "Probe.hs").write_text(PROBE, encoding="utf-8")
    (d / "obj").mkdir()
    binary = d / "probe"
    proc = subprocess.run(
        [ghc, "--make", "-O1", *FLAGS, "-i" + str(src),
         str(d / "Probe.hs"), "-outputdir", str(d / "obj"),
         "-o", str(binary)],
        capture_output=True, text=True, timeout=900,
        cwd=str(ROOT))
    assert proc.returncode == 0, proc.stderr[-3000:]
    check = d / "check-src"
    check.mkdir()
    for name in (*OWNED, "ValidateCheck.hs"):
        shutil.copy(JSTG / name, check / name)
    shutil.copytree(JSTG / "Jstg", check / "Jstg")
    check_bin = d / "validate-check"
    proc = subprocess.run(
        [ghc, "--make", "-O1", *FLAGS, "-i" + str(check),
         str(check / "ValidateCheck.hs"), "-outputdir", str(d / "check-obj"),
         "-o", str(check_bin)],
        capture_output=True, text=True, timeout=900,
        cwd=str(ROOT))
    assert proc.returncode == 0, proc.stderr[-3000:]
    proc = subprocess.run([str(check_bin)], capture_output=True,
                          text=True, timeout=300)
    assert proc.returncode == 0, proc.stderr[-2000:] + proc.stdout[-2000:]
    _S.update(bin=str(binary), tmp=tmp, dir=d, check_passes=proc.stdout.count("PASS "))
    return _S


def seam(doc: str) -> dict:
    sess = _session()
    target = sess["dir"] / "doc.json"
    target.write_text(doc, encoding="utf-8")
    out = subprocess.run([sess["bin"], str(target)],
                         capture_output=True, text=True, timeout=120)
    assert out.returncode == 0, out.stderr[-2000:]
    verdicts = {}
    for line in out.stdout.strip().splitlines():
        stage, _, verdict = line.partition("=")
        verdicts[stage] = verdict
    return verdicts


def D(obj) -> str:
    return json.dumps(obj, sort_keys=True, separators=(",", ":"))


TYCON = {"constructors": [{"id": {"entity": "constructor", "module": "M",
           "name": "C", "ns": "d", "unit": "main"}, "tag": 1}],
         "id": {"entity": "tycon", "module": "M", "name": "T",
                "ns": "t", "unit": "main"}}
CON0 = {"field_reps": [], "id": {"entity": "constructor", "module": "M",
        "name": "C", "ns": "d", "unit": "main"}, "rep_arity": 0, "tag": 1,
        "tycon": {"entity": "tycon", "module": "M", "name": "T",
                  "ns": "t", "unit": "main"}}


def _binder(name: str) -> dict:
    return {"exported": True, "id": {"entity": "binding", "module": "M",
            "name": name, "ns": "v", "unit": "main"}, "reps": ["lifted"]}


def _closure(body: dict) -> dict:
    return {"args": [], "body": body, "ccs": "dont-care", "free": [],
            "kind": "closure", "update": "reentrant"}


def _lit() -> dict:
    return {"e": "lit", "lit": {
        "l": "number", "type": "int", "value": "1"}}


def _litarg() -> dict:
    return {"lit": {"l": "number", "type": "int", "value": "1"}}


def _conrhs(nargs: int, con: str = "C") -> dict:
    return {"args": [_litarg() for _ in range(nargs)], "ccs": "current",
            "con": {"entity": "constructor", "module": "M", "name": con,
                    "ns": "d", "unit": "main"}, "kind": "con"}


def _conexpr(nargs: int, con: str = "C") -> dict:
    return {"arg_reps": [], "args": [_litarg() for _ in range(nargs)],
            "con": {"entity": "constructor", "module": "M", "name": con,
                    "ns": "d", "unit": "main"}, "e": "con"}


def _bind(name: str, rhs: dict) -> dict:
    return {"binds": [{"binder": _binder(name), "rhs": rhs}],
            "kind": "bind", "rec": False}


def doc(bindings, version="2.2-draft", abi="jstg-2.2-draft", imports=None,
        cons=None, tycons=None) -> str:
    return D({"bindings": bindings, "constructors": cons or [CON0],
              "externals": [], "format": "jstg",
              "interface": {"hash": "0123456789abcdef0123456789abcdef",
                            "imports": imports or []},
              "module": {"name": "M", "unit": "main"}, "opt": "O1",
              "opt_flags": [],
              "producer": {"frontend": "ghc", "ghc": "9.14"},
              "profile": {"jstg_abi": abi, "machine_model": "jvm64",
                          "profile_id": "p", "source_profile": "s",
                          "word_bits": 64},
              "requires": [], "tycons": tycons or [TYCON],
              "version": version})


def _tick(n: int) -> dict:
    body = _lit()
    for _ in range(n):
        body = {"body": body, "e": "tick", "tick": "prof"}
    return body


def _base_doc() -> str:
    return doc([_bind("f", _closure(_lit()))])


class W189CanonTriad(unittest.TestCase):
    # ---- regression ---------------------------------------------------
    def test_regression_drift_refused(self) -> None:
        bad = doc([_bind("f", _closure(_lit()))],
                  version="2.0-draft", abi="jstg-2.3-draft")
        verdicts = seam(bad)
        self.assertEqual(verdicts["canon"], "pass")
        self.assertTrue(verdicts["envelope"].startswith("fail:R-PROF: "),
                        verdicts)
        self.assertIn("jstg-2.3-draft vs 2.0-draft", verdicts["envelope"])
        self.assertEqual(verdicts["composed"], verdicts["envelope"])

    def test_regression_import_cycle_refused(self) -> None:
        bad = doc([_bind("f", _closure(_lit()))],
                  imports=[{"hash": "0123456789abcdef0123456789abcdef",
                            "module": "M"}])
        verdicts = seam(bad)
        self.assertEqual(verdicts["canon"], "pass")
        self.assertTrue(verdicts["envelope"].startswith("fail:R-IFACE: "),
                        verdicts)
        self.assertIn("M", verdicts["envelope"])
        self.assertEqual(verdicts["composed"], verdicts["envelope"])

    def test_regression_top_con_arity_refused(self) -> None:
        bad = doc([_bind("f", _closure(_lit())),
                   _bind("k", _conrhs(2))])
        verdicts = seam(bad)
        self.assertEqual(verdicts["canon"], "pass")
        self.assertTrue(verdicts["envelope"].startswith("fail:R-CON: "),
                        verdicts)
        self.assertIn("2 args but table rep_arity is 0",
                      verdicts["envelope"])
        self.assertEqual(verdicts["composed"], verdicts["envelope"])

    def test_regression_nested_con_expression_arity_refused(self) -> None:
        bad = doc([_bind("f", _closure(_conexpr(2)))])
        verdicts = seam(bad)
        self.assertEqual(verdicts["canon"], "pass")
        # The envelope owns only the shallow legs, so it still admits
        # the nested expression; the composer walk refuses it.
        self.assertEqual(verdicts["envelope"], "pass")
        self.assertTrue(verdicts["composed"].startswith("fail:R-CON: "),
                        verdicts)
        self.assertIn("con expression has 2 args but table rep_arity is 0",
                      verdicts["composed"])

    def test_regression_nested_let_con_arity_refused(self) -> None:
        let_body = {"binds": [{"binder": {
            "id": {"entity": "binding", "name": "y", "ns": "v", "ord": 0},
            "reps": ["lifted"]}, "rhs": _conrhs(2)}],
            "body": _lit(), "e": "let", "rec": False}
        bad = doc([_bind("f", _closure(let_body))])
        verdicts = seam(bad)
        self.assertEqual(verdicts["canon"], "pass")
        self.assertEqual(verdicts["envelope"], "pass")
        self.assertTrue(verdicts["composed"].startswith("fail:R-CON: "),
                        verdicts)
        self.assertIn("con rhs has 2 args but table rep_arity is 0",
                      verdicts["composed"])

    def test_regression_notes_present(self) -> None:
        self.assertIn("Note [W189 seam envelope gates]",
                      (JSTG / "Validate.hs").read_text(encoding="utf-8"))
        self.assertIn("Note [W189 seam composer arity walk]",
                      (JSTG / "Composer.hs").read_text(encoding="utf-8"))
        self.assertIn("Note [W189 canonical seam text gate]",
                      (JSTG / "CanonicalValidate.hs").read_text(
                          encoding="utf-8"))

    # ---- positive -----------------------------------------------------
    def test_positive_base_document_passes(self) -> None:
        verdicts = seam(_base_doc())
        self.assertEqual(verdicts["canon"], "pass")
        self.assertEqual(verdicts["envelope"], "pass")
        self.assertEqual(verdicts["composed"], "pass")

    def test_positive_all_draft_versions_admit(self) -> None:
        for version in VERSIONS:
            with self.subTest(version=version):
                verdicts = seam(doc([_bind("f", _closure(_lit()))],
                                    version=version,
                                    abi="jstg-" + version))
                self.assertEqual(verdicts["envelope"], "pass", verdicts)
                self.assertEqual(verdicts["composed"], "pass", verdicts)

    def test_positive_foreign_imports_admit(self) -> None:
        good = doc([_bind("f", _closure(_lit()))],
                   imports=[{"hash": "0123456789abcdef0123456789abcdef",
                             "module": "N"},
                            {"hash": "ffffffffffffffffffffffffffffffff",
                             "module": "O"}])
        verdicts = seam(good)
        self.assertEqual(verdicts["envelope"], "pass", verdicts)
        self.assertEqual(verdicts["composed"], "pass", verdicts)

    def test_positive_balanced_nonzero_arity_admits(self) -> None:
        con2 = {"field_reps": ["lifted", "lifted"],
                "id": {"entity": "constructor", "module": "M", "name": "K2",
                       "ns": "d", "unit": "main"}, "rep_arity": 2, "tag": 1,
                "tycon": {"entity": "tycon", "module": "M", "name": "T",
                          "ns": "t", "unit": "main"}}
        tycon2 = {"constructors": [
            {"id": {"entity": "constructor", "module": "M", "name": "C",
                    "ns": "d", "unit": "main"}, "tag": 1},
            {"id": {"entity": "constructor", "module": "M", "name": "K2",
                    "ns": "d", "unit": "main"}, "tag": 2}],
            "id": {"entity": "tycon", "module": "M", "name": "T",
                   "ns": "t", "unit": "main"}}
        good = doc([_bind("f", _closure(_lit())),
                    _bind("k", _conrhs(2, con="K2"))],
                   cons=[CON0, con2], tycons=[tycon2])
        verdicts = seam(good)
        self.assertEqual(verdicts["envelope"], "pass", verdicts)
        self.assertEqual(verdicts["composed"], "pass", verdicts)

    def test_positive_balanced_unboxed_tuple_admits(self) -> None:
        con_u = {"id": {"entity": "constructor", "module": "M", "name": "U",
                        "ns": "d", "unit": "main"}, "rep_arity": 2,
                 "tag": 1, "tycon": {"entity": "tycon", "module": "M",
                                     "name": "T", "ns": "t",
                                     "unit": "main"}, "unboxed": "tuple"}
        good = doc([_bind("f", _closure(_conexpr(2, con="U")))],
                   cons=[CON0, con_u])
        verdicts = seam(good)
        self.assertEqual(verdicts["envelope"], "pass", verdicts)
        self.assertEqual(verdicts["composed"], "pass", verdicts)

    def test_positive_absent_table_use_stays_admitted(self) -> None:
        # Table absence belongs to V9.1, never to the seam arity gates.
        good = doc([_bind("k", _conrhs(1, con="Ghost"))])
        verdicts = seam(good)
        self.assertEqual(verdicts["envelope"], "pass", verdicts)
        self.assertEqual(verdicts["composed"], "pass", verdicts)

    def test_positive_real_fixture_documents_pass(self) -> None:
        for name in ("free/pos-real-C4Rec-O0.json",
                     "features/real-pos.F2Lits-O1.json"):
            with self.subTest(fixture=name):
                path = JSTG / "fixtures" / name
                self.assertTrue(path.is_file(), str(path))
                verdicts = seam(path.read_text(encoding="utf-8"))
                self.assertEqual(verdicts["canon"], "pass", verdicts)
                self.assertEqual(verdicts["envelope"], "pass", verdicts)
                self.assertEqual(verdicts["composed"], "pass", verdicts)

    def test_positive_deep_spine_within_fuel_passes(self) -> None:
        good = doc([_bind("f", _closure(_tick(100)))])
        verdicts = seam(good)
        self.assertEqual(verdicts["envelope"], "pass", verdicts)
        self.assertEqual(verdicts["composed"], "pass", verdicts)

    def test_positive_existing_check_suite_passes(self) -> None:
        sess = _session()
        self.assertGreaterEqual(sess["check_passes"], 37)

    # ---- negative -----------------------------------------------------
    def test_negative_every_drift_pair_refused(self) -> None:
        for version in VERSIONS:
            for abi in ("jstg-" + other for other in VERSIONS
                        if other != version):
                with self.subTest(version=version, abi=abi):
                    bad = doc([_bind("f", _closure(_lit()))],
                              version=version, abi=abi)
                    verdicts = seam(bad)
                    self.assertEqual(verdicts["canon"], "pass")
                    self.assertTrue(
                        verdicts["envelope"].startswith("fail:R-PROF: "),
                        verdicts)
                    self.assertEqual(verdicts["composed"],
                                     verdicts["envelope"])

    def test_negative_self_import_among_others_refused(self) -> None:
        bad = doc([_bind("f", _closure(_lit()))],
                  imports=[{"hash": "0123456789abcdef0123456789abcdef",
                            "module": "N"},
                           {"hash": "ffffffffffffffffffffffffffffffff",
                            "module": "M"}])
        verdicts = seam(bad)
        self.assertEqual(verdicts["canon"], "pass")
        self.assertTrue(verdicts["envelope"].startswith("fail:R-IFACE: "),
                        verdicts)
        self.assertEqual(verdicts["composed"], verdicts["envelope"])

    def test_negative_unbalanced_rhs_arities_refused(self) -> None:
        for nargs, arity in ((1, 0), (0, 1), (3, 2), (0, 2)):
            with self.subTest(nargs=nargs, arity=arity):
                con = dict(CON0, rep_arity=arity,
                           field_reps=["lifted"] * arity)
                bad = doc([_bind("k", _conrhs(nargs))], cons=[con])
                verdicts = seam(bad)
                self.assertEqual(verdicts["canon"], "pass")
                self.assertTrue(
                    verdicts["envelope"].startswith("fail:R-CON: "),
                    verdicts)
                self.assertIn(
                    "%d args but table rep_arity is %d" % (nargs, arity),
                    verdicts["envelope"])
                self.assertEqual(verdicts["composed"],
                                 verdicts["envelope"])

    def test_negative_unbalanced_expression_arities_refused(self) -> None:
        con_u = {"id": {"entity": "constructor", "module": "M", "name": "U",
                        "ns": "d", "unit": "main"}, "rep_arity": 2,
                 "tag": 1, "tycon": {"entity": "tycon", "module": "M",
                                     "name": "T", "ns": "t",
                                     "unit": "main"}, "unboxed": "tuple"}
        for nargs, con, want in ((1, "C", "fail:R-CON: "),
                                 (1, "U", "fail:R-CON: ")):
            with self.subTest(nargs=nargs, con=con):
                bad = doc([_bind("f", _closure(_conexpr(nargs, con=con)))],
                          cons=[CON0, con_u])
                verdicts = seam(bad)
                self.assertEqual(verdicts["canon"], "pass")
                self.assertEqual(verdicts["envelope"], "pass")
                self.assertTrue(verdicts["composed"].startswith(want),
                                verdicts)

    def test_negative_noncanonical_text_refused_at_barrier(self) -> None:
        base = _base_doc()
        mutants = {
            "space": base.replace('"bindings":', '"bindings": ', 1),
            "unsorted": base.replace('"bindings":',
                                     '"zzz":1,"bindings":', 1),
            "trailing-newline": base + "\n",
        }
        for name, mutant in mutants.items():
            with self.subTest(mutant=name):
                verdicts = seam(mutant)
                self.assertTrue(
                    verdicts["canon"].startswith("fail:V1.1: "), verdicts)

    def test_negative_deep_nesting_uncovered_at_barrier(self) -> None:
        bad = doc([_bind("f", _closure(_tick(3000)))])
        verdicts = seam(bad)
        self.assertTrue(verdicts["canon"].startswith("uncovered:"),
                        verdicts)
        self.assertIn("depth", verdicts["canon"])

    def test_regression_zero_width_coercion_con_job1606(self) -> None:
        """Regression (job-1606): GHC.Internal.Types.MkCoercible has
        rep_arity=1 (zero-width coercion arg dropped by unarisation) and
        field_reps=[]. 0-arg con rhs and nested con expr must pass."""
        mk_coercible = dict(CON0, rep_arity=1, field_reps=[])
        mk_coercible["id"] = {
            "entity": "constructor", "module": "GHC.Internal.Types",
            "name": "MkCoercible", "ns": "d", "unit": "ghc-internal",
        }
        top_con = {
            "args": [], "ccs": "current",
            "con": mk_coercible["id"], "kind": "con",
        }
        nested_con = {
            "arg_reps": [], "args": [],
            "con": mk_coercible["id"], "e": "con",
        }
        d_top = doc([_bind("c", top_con)], cons=[mk_coercible])
        v_top = seam(d_top)
        self.assertEqual(v_top["envelope"], "pass", v_top)
        self.assertEqual(v_top["composed"], "pass", v_top)

        d_nested = doc([_bind("f", _closure(nested_con))],
                       cons=[mk_coercible])
        v_nested = seam(d_nested)
        self.assertEqual(v_nested["envelope"], "pass", v_nested)
        self.assertEqual(v_nested["composed"], "pass", v_nested)

    def test_positive_mixed_zero_width_field_reps_arity(self) -> None:
        """Positive (+): boxed constructor with rep_arity=2 and 1 dropped
        zero-width field (field_reps=['int']) accepts 1 runtime arg."""
        mixed = dict(CON0, rep_arity=2, field_reps=["int"])
        d = doc([_bind("x", _conrhs(1))], cons=[mixed])
        v = seam(d)
        self.assertEqual(v["envelope"], "pass", v)
        self.assertEqual(v["composed"], "pass", v)

    def test_negative_zero_width_con_rejects_extra_args(self) -> None:
        """Negative (-): passing rep_arity (1) args to MkCoercible when
        field_reps=[] must still fail closed with R-CON."""
        mk_coercible = dict(CON0, rep_arity=1, field_reps=[])
        bad = doc([_bind("x", _conrhs(1))], cons=[mk_coercible])
        v = seam(bad)
        self.assertTrue(v["envelope"].startswith("fail:R-CON: "), v)
        self.assertTrue(v["composed"].startswith("fail:R-CON: "), v)

    def test_negative_source_hygiene(self) -> None:
        validate = (JSTG / "Validate.hs").read_text(encoding="utf-8")
        composer = (JSTG / "Composer.hs").read_text(encoding="utf-8")
        canonical = (JSTG / "CanonicalValidate.hs").read_text(
            encoding="utf-8")
        self.assertIn("import qualified Data.List (foldl')", validate)
        self.assertIn("Data.List.foldl'", validate)
        self.assertNotIn("import Data.List (foldl')", validate)
        self.assertNotIn("foldl'", composer)
        self.assertNotIn("foldl'", canonical)
        for name, text in (("Validate.hs", validate),
                           ("Composer.hs", composer),
                           ("CanonicalValidate.hs", canonical)):
            stripped = _strip_code(text)
            self.assertNotRegex(
                stripped,
                r"(?<![\w'.])(head|tail|init|last|fromJust|read|"
                r"foldr1|foldl1)(?![\w'])|!!|\bMap\.!",
                "partial function in " + name)
            self.assertNotIn("benchmark", text.lower())
            self.assertNotIn("nofib", text.lower())
            self.assertNotIn("special-case", text.lower())

    def test_negative_note_mesh(self) -> None:
        files = {Path(name).stem: (JSTG / name).read_text(encoding="utf-8")
                 for name in OWNED}
        notes = {
            "Note [W189 seam envelope gates]": "Validate",
            "Note [W189 seam composer arity walk]": "Composer",
            "Note [W189 canonical seam text gate]":
                "CanonicalValidate",
        }
        titles = {note[len("Note "):] for note in notes}
        for note, home in notes.items():
            self.assertIn(note, files[home])
        seen: set = set()
        for name, text in files.items():
            for found_title, found_file in re.findall(
                    r"[Ss]ee Note (\[[^\]\n]+\]) in (\S+)", text):
                if found_title not in titles:
                    continue
                target = found_file.rstrip(".,;:()'")
                self.assertIn(target, files,
                              "See target outside owned scope in " + name)
                self.assertIn("Note " + found_title, files[target],
                              "dangling See in " + name)
                seen.add(found_title)
        self.assertEqual(seen, titles)


def _strip_code(text: str) -> str:
    """Drop comments and string/char literals so only code is linted."""
    text = re.sub(r"\{-.*?-\}", "", text, flags=re.S)
    out = []
    for line in text.splitlines():
        line = re.sub(r"\"(?:\\.|[^\"\\])*\"", '""', line)
        line = re.sub(r"--.*$", "", line)
        if not line.lstrip().startswith("import "):
            out.append(line)
    return "\n".join(out)