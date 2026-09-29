# SPDX-License-Identifier: Apache-2.0
"""X0b: the frontend derives StgOpApp result_reps per lane (HELLO blocker).

GHC tolerates representation polymorphism in a primop's result position,
so GHC.Internal.Err.error/errorWithoutStackTrace/undefined and
GHC.Internal.Exception.throw end in `raise#` at `a :: TYPE r`, and a
`raiseIO#` can end in `(# State# RealWorld, b #)` with `b :: TYPE r`.
The exporter derived `result_reps` from the whole result type: scalar
rep-var results were refused (rc=3, "representation not known: operation
result") and tuple rep-var results panicked the frontend (rc=1,
`runtimeRepPrimRep`). The fix splits types mentioning variables into
unboxed-tuple lanes: known lanes keep their exact derivation, unknowable
lanes are written as the "lifted" representative the backend Spec carries;
closed types keep the whole-type derivation, byte-identical. Closure
`type_reps` omits the (optional) field when any lane is unknowable.

- OpAppRegression: the preserved reproducer (fixtures/x0b-opapp/
  X0bRaiseLib.hs + X0bRaiseEntry.hs), one Err/Exception-shaped definition
  per failure site. RED on the base frontend (rc=3) at both levels, GREEN
  after the fix. The GHC.Internal.Err/Exception closure export is
  evidence-only (201 shared docs byte-identical, Err+Exception newly
  written, rc=0; see the X0b READY). Replay the base RED for this file by
  building the frontend at base fe196f89 in a scratch worktree and
  running with GHC_JVM_FRONTEND_BIN=<that binary>.
- RaiseIOPanicRegression: the tuple-shaped reproducer
  (fixtures/x0b-opapp/X0bRaiseIO.hs). RED on base (rc=1 panic), GREEN
  after the fix.
- AdjacentPositives: shapes that exported on base and must keep
  exporting byte-identically (void/unit-scrutinized raise#, multi-lane
  tuple results, ordinary Int# ops).
- AdjacentNegatives: the failure taxonomy around the fix (ill-typed:
  exit 1, no document; missing module: nonzero, no document;
  argument-position rep-poly use: GHC-55287, exit 1, no document).
- OpAppDifferential: the reproducer program run natively (oracle GHC)
  and on the JVM must agree. The JVM build also compiles the raiseIO
  module, proving the backend admits the representative lanes. Neither
  side takes the raising branch for the test argument; death behavior
  is owned by the RTS exception slices, not this frontend fix.

Run through `make e2e` (builds the frontend and JARs first), inside
`nix develop`.
"""
from __future__ import annotations

import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

import jsonschema

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- scripts/procgroup.py: a timeout ends the whole process group

FIXTURES = ROOT / "tests" / "e2e" / "fixtures" / "x0b-opapp"
SCHEMA = ROOT / "schemas" / "jstg-v2.schema.json"
DRIVER = ROOT / "scripts" / "ghc_jvm.py"
MANIFEST = ROOT / "artifacts" / "native-ghc" / "manifest.json"
LEVELS = ["-O0", "-O1"]
TIMEOUT = 600

REPRODUCER = ["X0bRaiseLib.hs", "X0bRaiseEntry.hs"]
REPRODUCER_DOCS = ["X0bRaiseEntry.jstg.json", "X0bRaiseLib.jstg.json"]
LIB_OPS = [("raise#", ["lifted"])] * 5
LIB_POLY_CLOSURES = ["myError", "myErrorNoTrace", "myUndef", "myThrow"]
PANIC_MODULE = ["X0bRaiseIO.hs"]
PANIC_OPS = [("raiseIO#", ["lifted"]), ("raiseUnderflow#", ["lifted"])]
PANIC_POLY_CLOSURES = ["myRaiseIO", "myUnderflow"]
POSITIVES = ["X0bConcrete.hs"]
POSITIVE_OPS = [("+#", ["int"]), ("raise#", []), ("timesInt2#", ["int", "int", "int"])]
ENTRY = "X0bRaiseEntry.entry"
DIFF_ARG = "3"
DIFF_EXPECTED = b"18\n"


def frontend_binary() -> Path:
    """The frontend under test: BUILD_ROOT's, unless GHC_JVM_FRONTEND_BIN
    points at another binary (replays the base RED with a pre-fix binary)."""
    override = os.environ.get("GHC_JVM_FRONTEND_BIN", "")
    if override:
        return Path(override)
    return ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"


def oracle() -> Path:
    return Path(json.loads(MANIFEST.read_text(encoding="utf-8"))["nix_output_path"])


def export(work: Path, level: str, modules: list[str], copy: list[str] | None = None) -> subprocess.CompletedProcess:
    """Run the frontend over `modules` in a scratch copy of `copy` (default: modules)."""
    src = work / "src"
    src.mkdir(parents=True, exist_ok=True)
    for m in modules if copy is None else copy:
        shutil.copy(FIXTURES / m, src / m)
    fe = frontend_binary()
    if not fe.is_file():
        raise AssertionError(f"{fe} is missing; run `make frontend`")
    return procgroup.run(
        [str(fe), "--jstg-out", str(work / "jstg"), level, "-no-link",
         "-outputdir", str(work / "out"), *modules],
        cwd=src, capture_output=True, text=True, timeout=TIMEOUT)


def op_nodes(doc: object) -> list[tuple[str, object]]:
    """Every (primop name, result_reps) in a decoded document."""
    found: list[tuple[str, object]] = []

    def visit(x: object) -> None:
        if isinstance(x, dict):
            if x.get("e") == "op":
                op = x.get("op", {})
                found.append((op.get("name"), x.get("result_reps")) if isinstance(op, dict) else ("?", None))
            for v in x.values():
                visit(v)
        elif isinstance(x, list):
            for v in x:
                visit(v)

    visit(doc)
    return found


def closure_type_reps(doc: object) -> dict[str, object]:
    """Top-level closure name -> its type_reps, or "<absent>" when omitted."""
    found: dict[str, object] = {}
    if isinstance(doc, dict):
        for item in doc.get("bindings", []):
            if not isinstance(item, dict):
                continue
            for b in item.get("binds", []):
                rhs = b.get("rhs", {})
                if isinstance(rhs, dict) and rhs.get("kind") == "closure":
                    binder = b.get("binder", {}).get("id", {})
                    found[binder.get("name", "?")] = rhs.get("type_reps", "<absent>")
    return found


class OpAppRegression(unittest.TestCase):
    def test_reproducer_exports_at_both_levels(self) -> None:
        validator = jsonschema.Draft202012Validator(json.loads(SCHEMA.read_text(encoding="utf-8")))
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                work = Path(tmp)
                r = export(work, level, REPRODUCER)
                self.assertEqual(r.returncode, 0, f"frontend failed:\n{r.stderr}")
                docs = sorted((work / "jstg").glob("*.jstg.json"))
                self.assertEqual([p.name for p in docs], REPRODUCER_DOCS)
                for p in docs:
                    validator.validate(json.loads(p.read_bytes()))
                lib = json.loads((work / "jstg" / "X0bRaiseLib.jstg.json").read_bytes())
                self.assertEqual(sorted(op_nodes(lib)), sorted(LIB_OPS))
                reps = closure_type_reps(lib)
                for name in LIB_POLY_CLOSURES:
                    self.assertIn(name, reps)
                    self.assertEqual(reps[name], "<absent>", f"{name} must omit type_reps")
                entry = json.loads((work / "jstg" / "X0bRaiseEntry.jstg.json").read_bytes())
                self.assertEqual(closure_type_reps(entry).get("entry"), ["int"])
                for name, result_reps in op_nodes(entry):
                    self.assertIn(name, ("raise#", "*#"))
                    self.assertEqual(result_reps, ["int"])


class RaiseIOPanicRegression(unittest.TestCase):
    def test_tuple_result_exports_at_both_levels(self) -> None:
        validator = jsonschema.Draft202012Validator(json.loads(SCHEMA.read_text(encoding="utf-8")))
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                work = Path(tmp)
                r = export(work, level, PANIC_MODULE)
                self.assertEqual(r.returncode, 0, f"frontend failed:\n{r.stderr}")
                docs = list((work / "jstg").glob("*.jstg.json"))
                self.assertEqual(len(docs), 1)
                doc = json.loads(docs[0].read_bytes())
                validator.validate(doc)
                self.assertEqual(sorted(op_nodes(doc)), sorted(PANIC_OPS))
                reps = closure_type_reps(doc)
                for name in PANIC_POLY_CLOSURES:
                    self.assertIn(name, reps)
                    self.assertEqual(reps[name], "<absent>", f"{name} must omit type_reps")


class AdjacentPositives(unittest.TestCase):
    def test_concrete_shapes_export_unchanged(self) -> None:
        validator = jsonschema.Draft202012Validator(json.loads(SCHEMA.read_text(encoding="utf-8")))
        for module in POSITIVES:
            for level in LEVELS:
                with self.subTest(module=module, level=level), tempfile.TemporaryDirectory() as tmp:
                    work = Path(tmp)
                    r = export(work, level, [module])
                    self.assertEqual(r.returncode, 0, f"{module} {level} failed:\n{r.stderr}")
                    docs = list((work / "jstg").glob("*.jstg.json"))
                    self.assertEqual(len(docs), 1)
                    doc = json.loads(docs[0].read_bytes())
                    validator.validate(doc)
                    self.assertEqual(sorted(op_nodes(doc)), sorted(POSITIVE_OPS))
                    reps = closure_type_reps(doc)
                    self.assertEqual(reps.get("useRaise"), ["int"])
                    self.assertEqual(reps.get("add3"), ["int"])
                    self.assertEqual(reps.get("mul2"), ["int", "int", "int"])


class AdjacentNegatives(unittest.TestCase):
    def test_ill_typed_module_fails_with_exit_1_and_no_document(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            r = export(work, "-O1", ["X0bIllTyped.hs"])
            self.assertEqual(r.returncode, 1, r.stderr)
            self.assertIn("GHC-83865", r.stderr)
            self.assertEqual(list((work / "jstg").glob("*.jstg.json")), [])

    def test_missing_module_fails_with_no_document(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            r = export(work, "-O1", ["X0DoesNotExist.hs"], copy=[])
            self.assertNotEqual(r.returncode, 0, r.stdout)
            self.assertEqual(list((work / "jstg").glob("*.jstg.json")), [])

    def test_argument_position_rep_poly_use_stays_rejected(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            r = export(work, "-O1", ["X0bRepPolyUse.hs"])
            self.assertEqual(r.returncode, 1, r.stderr)
            self.assertIn("GHC-55287", r.stderr)
            self.assertEqual(list((work / "jstg").glob("*.jstg.json")), [])


class OpAppDifferential(unittest.TestCase):
    def test_jvm_agrees_with_native_at_both_levels(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                work = Path(tmp)
                jvm_out = self.run_jvm(work, level)
                native_out = self.run_native(work, level)
                self.assertEqual(jvm_out, native_out)
                self.assertEqual(native_out, DIFF_EXPECTED)

    def run_jvm(self, work: Path, level: str) -> bytes:
        out = work / "jvm"
        r = procgroup.run(
            [sys.executable, str(DRIVER), "build", "--out", str(out),
             "--entry", ENTRY, level, str(FIXTURES / "X0bRaiseLib.hs"),
             str(FIXTURES / "X0bRaiseEntry.hs"), str(FIXTURES / "X0bRaiseIO.hs")],
            capture_output=True, text=True, timeout=TIMEOUT)
        self.assertEqual(r.returncode, 0, f"jvm build failed:\n{r.stderr}")
        jar = out / "program.jar"
        self.assertTrue(jar.is_file(), "driver built no program.jar")
        r = procgroup.run(
            [sys.executable, str(DRIVER), "run", "--jvm", "-Xmx1g", str(jar), ENTRY, DIFF_ARG],
            capture_output=True, text=True, timeout=TIMEOUT)
        self.assertEqual(r.returncode, 0, f"jvm run failed:\n{r.stderr}")
        return r.stdout.encode()

    def run_native(self, work: Path, level: str) -> bytes:
        src = work / "native"
        src.mkdir(parents=True)
        for m in ("X0bRaiseLib.hs", "X0bRaiseEntry.hs", "Main.hs"):
            shutil.copy(FIXTURES / m, src / m)
        ghc = oracle() / "bin" / "ghc"
        self.assertTrue(ghc.is_file(), f"oracle {ghc} is not realized")
        prog = src / "opapp-native"
        r = procgroup.run(
            [str(ghc), level, "-outputdir", str(src / "out"), "-o", str(prog), "Main.hs"],
            cwd=src, capture_output=True, text=True, timeout=TIMEOUT)
        self.assertEqual(r.returncode, 0, f"native build failed:\n{r.stderr}")
        r = procgroup.run([str(prog), DIFF_ARG], cwd=src, capture_output=True, text=True, timeout=TIMEOUT)
        self.assertEqual(r.returncode, 0, f"native run failed:\n{r.stderr}")
        return r.stdout.encode()


if __name__ == "__main__":
    unittest.main()
