# SPDX-License-Identifier: Apache-2.0
"""CALL-OF-THUNK: admit + lower calls of a top-level THUNK/CAF (AC15 slice).

First AC15 blocker: ``Main.main1 -> stdout -> getLocaleEncoding`` fails at
link because ``Admission.java`` refuses a call whose target is a top-level
THUNK. The fix admits the call and lowers it as enter-then-apply: the CAF
static (a ``Thunk``) goes through ``Apply.applyRef/Word``, which enters it
behind an apply frame (RTS-owned, no RTS change).

Scope (narrow by design): calls whose arguments all carry a runtime
value are admitted, plus -- since HELLO-VOID-APPLY (CT-1) -- the
single-void shape (``StgApp getV [realWorld#]``, the real
``getLocaleEncoding [void#]`` shape), lowered through ``Apply.applyVoid``
(ADR 0018, batch-4 S1). Every other void shape (multi-void, mixed
void+real, local void completion) keeps refusing loudly; those negatives
live in ``test_void_apply.py``.

- CallOfThunkPositive: the user-level repro (fixtures/call-of-thunk/pos:
  ``CotLib.addK``/``addK2`` THUNKs called with 1 and 2 real arguments).
  RED on base (link refused: call of thunk), GREEN after: JVM output
  equals live native (oracle GHC 9.14) equals EXPECTED at -O0 and -O1.
- CallOfThunkShapePremises: the repro is non-vacuous -- the exported
  JSTG really holds StgApp-of-THUNK call sites (1-arg, 2-arg, void-arg)
  at both levels, so a GREEN cannot come from GHC reshaping the input.
- CallOfThunkVoidPositive (flipped by HELLO-VOID-APPLY per the CT-1 fix):
  the AC15 void shape (fixtures/call-of-thunk/neg-void:
  ``StgApp getV [realWorld#]``) now links: JVM output equals live native
  equals EXPECTED (46) at -O0 and -O1. The directory keeps its historical
  ``neg-void`` name; the NATIVE bytes became EXPECTED bytes unchanged.

Run through `make e2e` (builds the frontend and JARs first), inside
`nix develop`.
"""
from __future__ import annotations

import json
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- scripts/procgroup.py: a timeout ends the whole process group

FIX = ROOT / "tests" / "e2e" / "fixtures" / "call-of-thunk"
DRIVER = ROOT / "scripts" / "ghc_jvm.py"
MANIFEST = ROOT / "artifacts" / "native-ghc" / "manifest.json"
LEVELS = ("-O0", "-O1")
TIMEOUT = 600

POS = ("CotEntry.entry", ["CotLib.hs", "CotEntry.hs"])
NEG = ("CotVoidEntry.entry", ["CotVoidLib.hs", "CotVoidEntry.hs"])


def oracle() -> Path:
    return Path(json.loads(MANIFEST.read_text(encoding="utf-8"))["nix_output_path"])


def build_root() -> Path:
    import build_root_guard  # noqa: E402

    return build_root_guard.resolve_build_root(ROOT)


def frontend_binary() -> Path:
    override = __import__("os").environ.get("GHC_JVM_FRONTEND_BIN")
    if override:
        return Path(override)
    return build_root() / "frontend" / "bin" / "ghc-jvm-frontend"


def jvm_build(work: Path, case: str, level: str) -> subprocess.CompletedProcess:
    entry, modules = POS if case == "pos" else NEG
    out = work / f"jvm-{case}{level}"
    return procgroup.run(
        [sys.executable, str(DRIVER), "build", "--out", str(out),
         "--entry", entry, level, *[str(FIX / case / m) for m in modules]],
        capture_output=True, text=True, timeout=TIMEOUT)


def jvm_run(work: Path, case: str, level: str) -> bytes:
    entry, _ = POS if case == "pos" else NEG
    jar = work / f"jvm-{case}{level}" / "program.jar"
    if not jar.is_file():
        raise AssertionError(f"jvm build wrote no program.jar under {jar.parent}")
    args = (FIX / case / "ARGS").read_text(encoding="utf-8").strip()
    r = procgroup.run(
        [sys.executable, str(DRIVER), "run", "--jvm", "-Xmx1g", str(jar), entry, args],
        capture_output=True, text=True, timeout=TIMEOUT)
    if r.returncode != 0:
        raise AssertionError(f"jvm run failed:\n{r.stderr}")
    return r.stdout.encode()


def native_run(work: Path, case: str, level: str) -> bytes:
    entry, modules = POS if case == "pos" else NEG
    _ = entry
    src = work / f"native-{case}{level}"
    src.mkdir(parents=True, exist_ok=True)
    for m in [*modules, "Main.hs"]:
        shutil.copy(FIX / case / m, src / m)
    ghc = oracle() / "bin" / "ghc"
    if not ghc.is_file():
        raise AssertionError(f"oracle {ghc} is not realized")
    prog = src / "native"
    r = procgroup.run(
        [str(ghc), level, "-outputdir", str(src / "out"), "-o", str(prog), "Main.hs"],
        cwd=src, capture_output=True, text=True, timeout=TIMEOUT)
    if r.returncode != 0:
        raise AssertionError(f"native build failed:\n{r.stderr}")
    args = (FIX / case / "ARGS").read_text(encoding="utf-8").strip()
    r = procgroup.run([str(prog), args], cwd=src,
                      capture_output=True, text=True, timeout=TIMEOUT)
    if r.returncode != 0:
        raise AssertionError(f"native run failed:\n{r.stderr}")
    return r.stdout.encode()


def export_jstg(work: Path, case: str, level: str) -> dict[str, object]:
    _, modules = POS if case == "pos" else NEG
    src = work / f"export-{case}{level}" / "src"
    src.mkdir(parents=True, exist_ok=True)
    for m in modules:
        shutil.copy(FIX / case / m, src / m)
    fe = frontend_binary()
    if not fe.is_file():
        raise AssertionError(f"{fe} is missing; run `make frontend`")
    r = procgroup.run(
        [str(fe), "--jstg-out", str(src.parent / "jstg"), level, "-no-link",
         "-outputdir", str(src.parent / "out"), *modules],
        cwd=src, capture_output=True, text=True, timeout=TIMEOUT)
    if r.returncode != 0:
        raise AssertionError(f"frontend export failed:\n{r.stderr}")
    docs = {}
    for p in sorted((src.parent / "jstg").glob("*.jstg.json")):
        docs[p.stem.replace(".jstg", "")] = json.loads(p.read_text(encoding="utf-8"))
    return docs


def thunk_call_shapes(docs: dict[str, object]) -> list[tuple[str, int, tuple[str, ...]]]:
    """(target, nargs, arg-names) for every StgApp of a top-level THUNK."""
    kinds: dict[tuple[str | None, str | None, str | None], str] = {}
    for doc in docs.values():
        assert isinstance(doc, dict)
        for item in doc.get("bindings", []):
            for b in item.get("binds", []):
                bid = b["binder"]["id"]
                rhs = b.get("rhs", {})
                if isinstance(rhs, dict) and rhs.get("kind") == "closure":
                    empty = not rhs.get("args", [])
                    upd = rhs.get("update")
                    kinds[(bid.get("unit"), bid.get("module"), bid.get("name"))] = (
                        "THUNK" if empty and upd in ("updatable", "single-entry") else "OTHER")
    shapes = []

    def walk(e: object) -> None:
        if isinstance(e, dict):
            if e.get("e") == "app":
                fun = e.get("fun", {})
                if isinstance(fun, dict) and "module" in fun and kinds.get(
                        (fun.get("unit"), fun.get("module"), fun.get("name"))) == "THUNK":
                    names = []
                    for a in e.get("args", []):
                        if "var" in a:
                            names.append(a["var"].get("name", "?"))
                        elif "lit" in a:
                            names.append("lit:" + str(a["lit"].get("kind", "?")))
                        else:
                            names.append("?")
                    shapes.append((str(fun.get("module")) + "." + str(fun.get("name")),
                                   len(e.get("args", [])), tuple(names)))
            for v in e.values():
                walk(v)
        elif isinstance(e, list):
            for v in e:
                walk(v)

    for doc in docs.values():
        assert isinstance(doc, dict)
        walk(doc.get("bindings", []))
    return shapes


class CallOfThunkShapePremises(unittest.TestCase):
    def test_pos_exports_thunk_calls_with_one_and_two_real_args(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                shapes = thunk_call_shapes(export_jstg(Path(tmp), "pos", level))
                one = [s for s in shapes if s[0] == "CotLib.addK" and s[1] == 1]
                two = [s for s in shapes if s[0] == "CotLib.addK2" and s[1] == 2]
                self.assertTrue(one, f"no StgApp CotLib.addK [_] at {level}:\n{shapes}")
                self.assertTrue(two, f"no StgApp CotLib.addK2 [_, _] at {level}:\n{shapes}")
                for _, _, names in one + two:
                    for nm in names:
                        self.assertFalse(
                            nm.endswith("#") and not nm.startswith("lit:"),
                            f"pos call takes a token arg at {level}:\n{shapes}")

    def test_neg_exports_a_thunk_call_with_a_zero_width_arg(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                shapes = thunk_call_shapes(export_jstg(Path(tmp), "neg-void", level))
                void = [s for s in shapes
                        if s[0] == "CotVoidLib.getV" and s[1] == 1
                        and s[2] and s[2][0] in ("realWorld#", "void#")]
                self.assertTrue(void, f"no StgApp getV [token] at {level}:\n{shapes}")


class CallOfThunkPositive(unittest.TestCase):
    def test_jvm_agrees_with_native_and_expected_at_both_levels(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                work = Path(tmp)
                b = jvm_build(work, "pos", level)
                self.assertEqual(b.returncode, 0, f"jvm build failed:\n{b.stderr}")
                jvm_out = jvm_run(work, "pos", level)
                native_out = native_run(work, "pos", level)
                self.assertEqual(jvm_out, native_out)
                expected = (FIX / "pos" / f"EXPECTED{level}.out").read_bytes()
                self.assertEqual(native_out, expected)
                self.assertEqual(jvm_out, expected)


class CallOfThunkVoidPositive(unittest.TestCase):
    def test_jvm_agrees_with_native_and_expected_at_both_levels(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                work = Path(tmp)
                b = jvm_build(work, "neg-void", level)
                self.assertEqual(b.returncode, 0, f"jvm build failed:\n{b.stderr}")
                jvm_out = jvm_run(work, "neg-void", level)
                native_out = native_run(work, "neg-void", level)
                self.assertEqual(jvm_out, native_out)
                expected = (FIX / "neg-void" / f"EXPECTED{level}.out").read_bytes()
                self.assertEqual(native_out, expected)
                self.assertEqual(jvm_out, expected)


if __name__ == "__main__":
    unittest.main()
