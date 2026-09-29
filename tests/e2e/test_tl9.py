# SPDX-License-Identifier: Apache-2.0
"""TL-9: ENTER must evaluate a thunk result (XS-R2-ADR-R3 review XR-1).

Defect: a zero-argument application of a local lifted variable in tail
position returned the raw reference without ENTER. The UPDATE frame then
published that unevaluated thunk as the payload, and a later ENTER handed
the raw thunk to a context expecting WHNF (``checkcast Con`` failed with
``ClassCastException``). STG semantics: ``StgApp x []`` in tail position
*enters* ``x``; the compiler ENTERs a tail local that is a thunk at run
time, and returns already-evaluated values (``Con``, ``Pap``, ``Addr#``,
...) raw, exactly as before.

These run the frontend, the compiler and the launcher directly, without
the driver or the validator, so a failure points at the compiler or the
runtime (the ``test_compiler_regressions.py`` pattern).

- Q14 (failing-first): ``c = case g 1# of P _ l -> l`` where ``l`` is a
  heap thunk. Native ``45``/``45``; JVM before the fix faulted with
  ``ClassCastException`` (exit 4) at both levels, and prints ``45`` after.
- Q15 (``tail``-CAF idiom, ``ys0 = case xs of (_ : ys) -> ys`` over
  ``xs = 1 : xs``): native ``6``/``6``. The JVM run is *blocked* in this
  slice on X-statics (the cyclic static link): CAF-XMOD now fills the
  importer's CAF slot, so the run reaches the cyclic ``xs`` static and
  the linker refuses it (exit 3, no stdout), never printing a wrong
  value. X-statics flips this test to the ``6`` positive (scheduled
  flip, review XR-1(b) pattern); the TL-9 fix is necessary for that
  flip (revert-mutant evidence is quoted in the TL-9 READY draft) but
  not sufficient here.
- Q16 (TL-9B failing-first, sibling of q14 via a top-level variable):
  ``c = case g 1# of P _ _ -> other`` where ``other = mk 40#`` is a
  top-level thunk. Native ``45``/``45``; JVM before the fix faulted with
  ``ClassCastException`` (exit 4) at both levels, and prints ``45`` after.
  The -O1 shape was verified, not assumed: the tail is still
  ``App other []`` (only the scrutinee becomes ``$wg``).

- Q17 (T9-3 boundary, reviewer probe P10): ``idA a = a`` over
  ``Addr#``. A ref-lane tail local that is not a closure must RETURN
  raw, never ENTER. Native ``45``/``45``; JVM ``45``/``45`` on the tip
  and on the base. Kills the always-ENTER mutant (unconditional ENTER
  at the ``:1099`` tail-local site), which passes every other test in
  this file but faults here with ``ENTER of non-closure`` (exit 4).
- Q18 (T9-2 DT-2 case-twin, reviewer TQ10CafCase): the q14 shape
  consumed twice via ``case``. Native ``85``/``85``; JVM ``85``/``85``
  on the tip. RED without the ``:1099`` guard (``ClassCastException``,
  exit 4, both levels); GREEN without the ``:1107`` guard. The verbatim
  DT-2 probe consumes through ``dataToTag#``, which is not implemented
  on this tree (HELLO-DATATAG is not integrated); re-run that probe
  once it lands.
- Q19 (T9-2 DT-3 case-twin, reviewer TQ3Case): ``mkBad`` raises under
  ``catch#``, twice, consumed by ``case``. Native ``4747``/``4747``;
  JVM ``4747``/``4747`` on the tip. RED without the ``:1107`` guard at
  -O1 only (the exception is silently lost: ``101``); GREEN without
  the ``:1099`` guard at both levels and without the ``:1107`` guard
  at -O0. The verbatim DT-3 probe consumes through ``dataToTag#``,
  which is not implemented on this tree (HELLO-DATATAG is not
  integrated); re-run that probe once it lands.

The single-hunk revert mutant lives in
``tests/e2e/fixtures/tl9/tl9-revert.patch``: applied to a scratch export
it must turn ``test_q14_jvm_prints_45`` RED (``ClassCastException``,
exit 4, both levels); the X-statics work package re-runs the kill
against q15 once q15 is green. The single-hunk always-ENTER mutant
lives in ``tests/e2e/fixtures/tl9/tl9-always-enter.patch``: applied to
a scratch export it must turn ``test_q17_jvm_prints_45`` RED (``ENTER
of non-closure: ghcjvm.rts.Addr``, exit 4, both levels) while every
other test in this file stays green.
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

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- scripts/procgroup.py: a timeout ends the whole process group
FIXTURES = ROOT / "tests" / "e2e" / "fixtures" / "tl9"
FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
MANIFEST = ROOT / "artifacts" / "native-ghc" / "manifest.json"
LEVELS = ("-O0", "-O1")
TIMEOUT = 600


def java() -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / "java") if home else "java"


def oracle_ghc() -> Path:
    path = json.loads(MANIFEST.read_text(encoding="utf-8"))["nix_output_path"]
    return Path(path) / "bin" / "ghc"


def compile_program(work: Path, sources: list[Path], level: str) -> tuple[subprocess.CompletedProcess, Path, Path]:
    """Frontend then compiler. Returns the compiler's result, the JAR path and the document directory."""
    src, docs = work / "src", work / "jstg"
    src.mkdir(parents=True)
    for s in sources:
        shutil.copy(s, src / s.name)
    fe = procgroup.run([str(FRONTEND), "--jstg-out", str(docs), level, "-no-link", "-outputdir", str(work / "ghc"),
                         *[s.name for s in sources]], cwd=src, capture_output=True, text=True, timeout=TIMEOUT)
    if fe.returncode != 0:
        raise AssertionError(f"frontend failed:\n{fe.stderr}")
    jar = work / "program.jar"
    c = procgroup.run([java(), "-Xmx1g", "-cp", os.pathsep.join([str(COMPILER_JAR), str(RTS_JAR)]), "ghcjvm.compiler.Main",
                        "--jar", str(jar), *sorted(str(p) for p in docs.glob("*.jstg.json"))],
                       capture_output=True, text=True, timeout=TIMEOUT)
    return c, jar, docs


def launch(jar: Path, entry: str, n: str, *options: str) -> subprocess.CompletedProcess:
    return procgroup.run([java(), "-Xmx1g", "-cp", str(RTS_JAR), "ghcjvm.rts.Main", *options, str(jar), entry, n],
                          capture_output=True, text=True, timeout=TIMEOUT)


def closures_of(docs: Path, module: str) -> dict[str, dict]:
    """Binding name -> closure RHS for every closure in a JSTG document."""
    doc = json.loads((docs / f"{module}.jstg.json").read_text(encoding="utf-8"))
    out: dict[str, dict] = {}
    for item in doc["bindings"]:
        if item.get("kind") != "bind":
            continue
        for bind in item["binds"]:
            if bind["rhs"].get("kind") == "closure":
                out[bind["binder"]["id"]["name"]] = bind["rhs"]
    return out


def assert_tail_var_case_shape(test: unittest.TestCase, rhs: dict, what: str, tail_var: str | None = None,
                               scrutinee: str | None = None) -> None:
    """Assert ``<name> = \\u [] case ... of ... -> <var>`` with a zero-arg tail App of a local.

    Names are only pinned when given: q14's scrutinee ``g`` becomes ``$wg``
    and its tail binder ``l`` becomes ``ww1`` under the -O1 worker/wrapper
    split. The load-bearing shape is the tail ``App <var> []`` of a
    case-bound local.
    """
    test.assertEqual(rhs.get("args"), [], f"{what} is not a thunk: {rhs}")
    body = rhs["body"]
    test.assertEqual(body.get("e"), "case", f"{what} body is not a case: {body}")
    scrut = body["scrut"]
    test.assertEqual(scrut.get("e"), "app", f"{what} scrutinee is not an application: {scrut}")
    if scrutinee is not None:
        test.assertEqual(scrut["fun"].get("name"), scrutinee, f"{what} scrutinises {scrut['fun']}, not {scrutinee}")
    tails = [a["rhs"] for a in body["alts"]
             if a["rhs"].get("e") == "app" and a["rhs"].get("args") == []
             and "module" not in a["rhs"]["fun"]
             and (tail_var is None or a["rhs"]["fun"].get("name") == tail_var)]
    want = f"`App {tail_var} []`" if tail_var is not None else "a tail `App <var> []`"
    test.assertTrue(tails, f"{what} has no tail {want} of a local: {body['alts']}")


def assert_tail_top_var_case_shape(test: unittest.TestCase, rhs: dict, what: str, tail_var: str, module: str) -> None:
    """Assert ``<name> = \\u [] case ... of ... -> <topvar>`` with a zero-arg tail App of a top-level.

    The TL-9B sibling of ``assert_tail_var_case_shape``: the tail fun must
    name a top-level binding (it carries a ``module``), here pinned to
    ``other`` in ``B``. The scrutinee is not pinned: q16's ``g`` becomes
    ``$wg`` under the -O1 worker/wrapper split.
    """
    test.assertEqual(rhs.get("args"), [], f"{what} is not a thunk: {rhs}")
    body = rhs["body"]
    test.assertEqual(body.get("e"), "case", f"{what} body is not a case: {body}")
    scrut = body["scrut"]
    test.assertEqual(scrut.get("e"), "app", f"{what} scrutinee is not an application: {scrut}")
    tails = [a["rhs"] for a in body["alts"]
             if a["rhs"].get("e") == "app" and a["rhs"].get("args") == []
             and a["rhs"]["fun"].get("module") == module
             and a["rhs"]["fun"].get("name") == tail_var]
    test.assertTrue(tails, f"{what} has no tail `App {tail_var} []` of top-level {module}: {body['alts']}")


def assert_tail_addr_local_shape(test: unittest.TestCase, rhs: dict, what: str, binder: str) -> None:
    """Assert ``<name> = \\r [<binder>] App <binder> []`` over a ref-lane local.

    The T9-3 q17 shape: a function whose body is a zero-arg tail App of
    its own ref-lane parameter (here ``Addr#``), reaching the ``:1099``
    tail-local site with a value that is not a closure.
    """
    args = rhs.get("args") or []
    test.assertEqual(len(args), 1, f"{what} is not a single-argument function: {rhs}")
    test.assertEqual(args[0].get("reps"), ["addr"], f"{what} argument is not Addr#: {rhs}")
    test.assertEqual(args[0]["id"].get("name"), binder, f"{what} binds {args}, not {binder}")
    body = rhs["body"]
    test.assertEqual(body.get("e"), "app", f"{what} body is not an application: {body}")
    test.assertEqual(body.get("args"), [], f"{what} body takes arguments: {body}")
    test.assertNotIn("module", body["fun"], f"{what} tail is a top-level, not a local: {body['fun']}")
    test.assertEqual(body["fun"].get("name"), binder, f"{what} tail is {body['fun']}, not {binder}")


def assert_raise_caf_tail_shape(test: unittest.TestCase, rhs_all: dict[str, dict], what: str,
                                worker: str, caf: str, module: str) -> None:
    """Assert ``<worker> = \\r [n] case n of {0# -> App <caf> []}`` with a ``raise#`` CAF.

    The T9-2 q19 -O1 shape: the worker/wrapper split floats the branch
    that raises into the CAF ``<caf>``, and the ``0#`` alternative of the
    tail case is a zero-arg App of that top-level thunk, reaching the
    ``:1107`` tail top-level site.
    """
    test.assertIn(worker, rhs_all, f"{what} no longer binds {worker}")
    body = rhs_all[worker]["body"]
    test.assertEqual(body.get("e"), "case", f"{what} {worker} body is not a case: {body}")
    zero = [a["rhs"] for a in body["alts"]
            if a["con"].get("c") == "lit" and a["con"].get("lit", {}).get("value") == "0"]
    test.assertEqual(len(zero), 1, f"{what} {worker} has no single 0# alternative: {body['alts']}")
    alt = zero[0]
    test.assertEqual(alt.get("e"), "app", f"{what} {worker} 0# branch is not an application: {alt}")
    test.assertEqual(alt.get("args"), [], f"{what} {worker} 0# branch takes arguments: {alt}")
    test.assertEqual(alt["fun"].get("module"), module, f"{what} {worker} 0# branch is not top-level: {alt['fun']}")
    test.assertEqual(alt["fun"].get("name"), caf, f"{what} {worker} 0# branch is {alt['fun']}, not {caf}")
    test.assertIn(caf, rhs_all, f"{what} no longer binds the {caf} CAF")
    caf_rhs = rhs_all[caf]
    test.assertEqual(caf_rhs.get("args"), [], f"{what} {caf} is not a thunk: {caf_rhs}")
    test.assertEqual((caf_rhs["body"].get("op") or {}).get("name"), "raise#",
                     f"{what} {caf} body is not raise#: {caf_rhs['body']}")


def assert_inline_raise_shape(test: unittest.TestCase, rhs_all: dict[str, dict], what: str, fun: str) -> None:
    """Assert ``<fun> = \\r [n] case n of {0# -> <raise, inline>}`` with no floated CAF.

    The T9-2 q19 -O0 shape: the ``raise#`` stays inline in the ``0#``
    branch, so the ``:1107`` tail top-level site is not reached at this
    level (the ``:1107`` revert stays green here).
    """
    test.assertIn(fun, rhs_all, f"{what} no longer binds {fun}")
    body = rhs_all[fun]["body"]
    test.assertEqual(body.get("e"), "case", f"{what} {fun} body is not a case: {body}")
    zero = [a["rhs"] for a in body["alts"]
            if a["con"].get("c") == "lit" and a["con"].get("lit", {}).get("value") == "0"]
    test.assertEqual(len(zero), 1, f"{what} {fun} has no single 0# alternative: {body['alts']}")

    def has_raise(node: object) -> bool:
        if isinstance(node, dict):
            return (node.get("op") or {}).get("name") == "raise#" or any(has_raise(v) for v in node.values())
        if isinstance(node, list):
            return any(has_raise(v) for v in node)
        return False

    test.assertTrue(has_raise(zero[0]), f"{what} {fun} 0# branch has no inline raise#: {zero[0]}")


def native_output(sources: list[Path], level: str) -> bytes:
    """Build the fixture's native harness with the pinned oracle and run it."""
    with tempfile.TemporaryDirectory() as tmp:
        work = Path(tmp)
        for s in sources:
            shutil.copy(s, work / s.name)
        build = procgroup.run([str(oracle_ghc()), "--make", level, "-outputdir", "out", "-o", "prog", "Main.hs"],
                              cwd=work, capture_output=True, text=True, timeout=TIMEOUT)
        if build.returncode != 0:
            raise AssertionError(f"oracle build failed:\n{build.stderr}")
        run = procgroup.run([str(work / "prog")], cwd=work, capture_output=True, text=False, timeout=TIMEOUT)
        if run.returncode != 0:
            raise AssertionError(f"native run exited {run.returncode}:\n{run.stderr!r}")
        return run.stdout


class TailThunkResult(unittest.TestCase):
    def test_q14_jvm_prints_45(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, docs = compile_program(Path(tmp), [FIXTURES / "Q14" / "Q14.hs"], level)
                self.assertEqual(c.returncode, 0, c.stderr)
                rhs = closures_of(docs, "Q14")
                self.assertIn("c", rhs, "the fixture no longer binds the c CAF")
                assert_tail_var_case_shape(self, rhs["c"], "Q14.c")
                r = launch(jar, "Q14.entry", "5")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout, "45\n")

    def test_q14_native_differential(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                out = native_output([FIXTURES / "Q14" / "Q14.hs", FIXTURES / "Q14" / "Main.hs"], level)
                self.assertEqual(out, b"45\n")

    def test_q16_jvm_prints_45(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, docs = compile_program(Path(tmp), [FIXTURES / "Q16" / "B.hs"], level)
                self.assertEqual(c.returncode, 0, c.stderr)
                rhs = closures_of(docs, "B")
                self.assertIn("c", rhs, "the fixture no longer binds the c CAF")
                assert_tail_top_var_case_shape(self, rhs["c"], "B.c", "other", "B")
                r = launch(jar, "B.entry", "5")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout, "45\n")

    def test_q16_native_differential(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                out = native_output([FIXTURES / "Q16" / "B.hs", FIXTURES / "Q16" / "Main.hs"], level)
                self.assertEqual(out, b"45\n")

    def test_q17_jvm_prints_45(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, docs = compile_program(Path(tmp), [FIXTURES / "Q17" / "Q17.hs"], level)
                self.assertEqual(c.returncode, 0, c.stderr)
                rhs = closures_of(docs, "Q17")
                self.assertIn("idA", rhs, "the fixture no longer binds idA")
                assert_tail_addr_local_shape(self, rhs["idA"], "Q17.idA", "a")
                r = launch(jar, "Q17.entry", "5")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout, "45\n")

    def test_q17_native_differential(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                out = native_output([FIXTURES / "Q17" / "Q17.hs", FIXTURES / "Q17" / "Main.hs"], level)
                self.assertEqual(out, b"45\n")

    def test_q18_jvm_prints_85(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, docs = compile_program(Path(tmp), [FIXTURES / "Q18" / "Q18.hs"], level)
                self.assertEqual(c.returncode, 0, c.stderr)
                rhs = closures_of(docs, "Q18")
                self.assertIn("c", rhs, "the fixture no longer binds the c CAF")
                assert_tail_var_case_shape(self, rhs["c"], "Q18.c")
                r = launch(jar, "Q18.entry", "5")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout, "85\n")

    def test_q18_native_differential(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                out = native_output([FIXTURES / "Q18" / "Q18.hs", FIXTURES / "Q18" / "Main.hs"], level)
                self.assertEqual(out, b"85\n")

    def test_q19_jvm_prints_4747(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, docs = compile_program(Path(tmp), [FIXTURES / "Q19" / "Q19.hs"], level)
                self.assertEqual(c.returncode, 0, c.stderr)
                rhs = closures_of(docs, "Q19")
                if level == "-O1":
                    assert_raise_caf_tail_shape(self, rhs, "Q19", "$wmkBad", "lvl1", "Q19")
                else:
                    assert_inline_raise_shape(self, rhs, "Q19", "mkBad")
                r = launch(jar, "Q19.entry", "5")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout, "4747\n")

    def test_q19_native_differential(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                out = native_output([FIXTURES / "Q19" / "Q19.hs", FIXTURES / "Q19" / "Main.hs"], level)
                self.assertEqual(out, b"4747\n")

    def test_q15_native_differential(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                out = native_output([FIXTURES / "Q15" / "Q15D.hs", FIXTURES / "Q15" / "Q15E.hs",
                                     FIXTURES / "Q15" / "Main.hs"], level)
                self.assertEqual(out, b"6\n")

    def test_q15_jvm_shape_and_blocked_status(self) -> None:
        # Blocked in the TL-9 slice on X-statics (the cyclic xs static
        # needs the holder link). CAF-XMOD now fills the importer's CAF
        # slot, so the run reaches the cyclic `xs` static and the linker
        # refuses it (exit 3) before any fault. This pins the TL-9-relevant
        # JSTG shape and requires that loud link refusal rather than a
        # wrong value; the X-statics work package flips the run assertions
        # to the `6` positive (the scheduled flip of review XR-1(b)).
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, docs = compile_program(Path(tmp), [FIXTURES / "Q15" / "Q15D.hs", FIXTURES / "Q15" / "Q15E.hs"],
                                               level)
                self.assertEqual(c.returncode, 0, c.stderr)
                rhs = closures_of(docs, "Q15D")
                self.assertIn("ys0", rhs, "the fixture no longer binds the ys0 CAF")
                assert_tail_var_case_shape(self, rhs["ys0"], "Q15D.ys0", tail_var="ys", scrutinee="xs")
                r = launch(jar, "Q15E.entry", "5")
                self.assertEqual(r.returncode, 3, r.stderr)
                self.assertIn("link refused: cyclic top-level constructors: Q15D.xs", r.stderr)
                self.assertEqual(r.stdout, "")


if __name__ == "__main__":
    unittest.main()
