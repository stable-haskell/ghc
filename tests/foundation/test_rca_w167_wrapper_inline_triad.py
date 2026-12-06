# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the w167 RCA slice.

Root cause (``job-1474`` on ``darwin-5``): ``FoldCaseStringArmCheck``
(``w160-slot-01``) failed at ``FAIL fsa: wrapper inline intact`` after
``w164-slot-01`` (``d9f36e2c1``: ``SmallWrapperInlinePass preserves
string-literal actuals``) landed.

Diagnosis, verified against the fixture before any edit: ``H1Pass.f``
is ``f a b i = i +# 100#`` -- both string formals (``a``, ``b``) are
UNUSED in the body, and the entry calls ``f`` with two string
literals. Beta-reduction would delete both string-literal actuals
with the substitution, i.e. delete two static ``Addr`` rows (H1).
``d9f36e2c1`` therefore *correctly* refuses the site (fail closed);
``SmallWrapperInlinePass`` over-blocked nothing. The stale
expectation lived in the check, which still demanded the pre-``w164``
inline to the direct primop.

Fix, all inside the owned files: ``positiveWrapperInlineIntact`` now
covers legitimate inlining with a synthetic all-used ``Int#``
wrapper (non-string formals, inlines to ``+#`` through the default
pipeline) and pins the intentional ``H1Pass`` fail-closed shape
(the entry stays ``App(f, [string, string, n])``). Every H1
admission/refusal assertion is untouched -- zero weakening.

Scope: static pins over the two owned Java files plus fast runtime
legs over ``FoldCaseStringArmCheck`` and ``SmallWrapperInlineCheck``
(each runs in seconds; no new product flags). The full
``CompilerAbiCheck`` run stays a manual gate (``<= 16`` failures, no
H1 legs) and is not re-run here.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the exact ``job-1474`` failure is gone -- the check
  passes end to end with ``wrapper inline intact`` ok, and every H1
  admission/refusal leg still reports ok.
* positive (``+``): legitimate inlining still fires -- the
  synthetic non-string wrapper inlines, ``SmallWrapperInlineCheck``
  is green, the gate trips only on ``"string"`` literals, and the
  surviving ``H1Pass`` entry still evaluates ``i +# 100#``.
* negative (``-``): the string gate still fails closed -- the
  ``H1Pass`` call is preserved verbatim, malformed string arms
  still refuse end to end, and the pass recognizes no workload.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
COMPILER_SRC = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
OPT_SRC = COMPILER_SRC / "opt"
CHECKS = ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"


def read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _java() -> str | None:
    java_home = os.environ.get("JAVA_HOME")
    if java_home:
        cand = Path(java_home) / "bin" / "java"
        if cand.is_file():
            return str(cand)
    return shutil.which("java")


def _built_classes() -> Path | None:
    build = ROOT / ".build" / "jvm"
    probe = (build / "compiler-test" / "ghcjvm" / "compiler"
             / "CompilerAbiCheck.class")
    if probe.is_file():
        return build
    return None


def _run_check(class_name: str, timeout_s: int = 180) -> subprocess.CompletedProcess:
    java = _java()
    build = _built_classes()
    assert java is not None and build is not None
    cp = ":".join(str(build / m) for m in ("rts", "compiler", "compiler-test"))
    cmd = [java, "-Xmx1g", "-cp", cp, "ghcjvm.compiler." + class_name]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=timeout_s)


def _check_stdout(class_name: str, timeout_s: int = 180) -> str:
    proc = _run_check(class_name, timeout_s=timeout_s)
    assert proc.returncode == 0, (
        f"{class_name} failed:\n" + proc.stdout[-2000:] + proc.stderr[-2000:])
    return proc.stdout


class W167RegressionTests(unittest.TestCase):
    """Regression leg: the exact ``job-1474`` failure is gone, unweakened."""

    def test_wrapper_inline_intact_passes(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        out = _check_stdout("FoldCaseStringArmCheck")
        self.assertIn("foldcase-string-arm-cases ok", out)
        self.assertIn("ok fsa: wrapper inline intact", out)
        self.assertNotIn("FAIL fsa: wrapper inline intact", out)

    def test_h1_admission_refusal_legs_intact(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        out = _check_stdout("FoldCaseStringArmCheck")
        for leg in ("ok fsa: H1Alt string arm survives",
                    "ok fsa: refusal recorded",
                    "ok fsa: link refuses",
                    "ok fsa: lit-case string arm stays",
                    "ok fsa: duplicate string arms stay",
                    "ok fsa: number same-rhs still collapses",
                    "ok fsa: lit-match still narrows",
                    "ok fsa: H1 pass returns i +# 100#"):
            self.assertIn(leg, out, f"regression: H1 leg weakened or lost: {leg}")
        self.assertNotIn("FAIL fsa:", out)

    def test_h1pass_unused_string_formals_documented(self) -> None:
        # The RCA root cause, pinned at the source: the check must say
        # WHY the H1Pass call stays a call (unused string formals).
        text = read(CHECKS / "FoldCaseStringArmCheck.java")
        self.assertIn("leaves both string formals unused", text)
        self.assertIn("Note [Wrapper inline preserves string literal actuals]", text)


class W167PositiveTests(unittest.TestCase):
    """Positive leg: legitimate inlining still fires; H1 programs run."""

    def test_small_wrapper_inline_check_passes(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        _check_stdout("SmallWrapperInlineCheck")

    def test_gate_trips_only_on_string_kind(self) -> None:
        # The gate must not widen to scalar literals: only "string"
        # actuals fail closed (covered behaviorally by
        # SmallWrapperInlineCheck; pinned here at the source).
        text = read(OPT_SRC / "SmallWrapperInlinePass.java")
        body = text[text.index("private static boolean dropsStringLiteral"):]
        body = body[:body.index("collectStaticCallees")]
        self.assertIn('"string"', body)
        self.assertNotIn('"number"', body)

    def test_h1pass_entry_still_evaluates(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        out = _check_stdout("FoldCaseStringArmCheck")
        self.assertIn("ok fsa: H1Pass string actuals preserved", out)
        self.assertIn("ok fsa: H1 pass returns i +# 100#", out)


class W167NegativeTests(unittest.TestCase):
    """Negative leg: string evidence still fails closed; no recognition."""

    def test_h1pass_call_preserved_verbatim(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        out = _check_stdout("FoldCaseStringArmCheck")
        # Fail-closed pin: the entry keeps all three actuals, so no
        # static Addr is deleted by the substitution.
        self.assertIn("ok fsa: H1Pass string actuals preserved", out)

    def test_no_benchmark_recognition_in_check(self) -> None:
        text = read(CHECKS / "FoldCaseStringArmCheck.java")
        no_block = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
        lines = [ln.split("//", 1)[0] for ln in no_block.splitlines()]
        code = "\n".join(lines)
        lits = " ".join(re.findall(r'"(?:[^"\\]|\\.)*"', code))
        for token in ("nofib", "benchmark", "sieve", "48656c6c6f"):
            self.assertNotIn(token, lits,
                             f"negative: workload token in check: {token}")


if __name__ == "__main__":
    unittest.main()
