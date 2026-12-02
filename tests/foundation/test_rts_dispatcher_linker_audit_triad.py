# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for lane rts-dispatcher-linker-audit.

Deep audit of ``jvm/rts/src/ghcjvm/rts/Dispatcher.java``
(``unwindThunkUpdates`` / bounce loop / safe-point handling,
``INV-STACK-001..005``) and ``jvm/rts/src/ghcjvm/rts/Linker.java``
(``fillCafs`` / cold-startup linking, ``INV-RTS-003`` ``<clinit>``
immunity), plus the fail-closed repair and its checks.

Genuine defect found and repaired: ``Linker.defineModule`` and the
validating walk of ``Linker.fillOneModule`` compared ``sccOf.get(dep)``
(an ``Integer``) directly against the ``int`` SCC id, so an import naming
no planned module faulted with an unchecked ``NullPointerException`` on
unboxing instead of the declared typed refusal — contradicting the
documented NullPointerException-free refusal contract. The fast-plan walk
already refused that shape explicitly; the repair pins the validating
walk (``Linker.Refused: not a planned module``) and the define path
(``Loader.Rejected: not a planned module``) to the same contract, plus
the adjacent same-SCC-undefined-instance fail-open
(``NullPointerException`` on ``fastOwnerCode(dep).info(...)``), now a
``Refused: not defined before fill``. Zero benchmark, symbol, or
constant special-casing (INV-QUAL-006): every refusal names only the
generic module/import shape. ``benchmarks/suite/**`` is untouched
(INV-TEST-004).

* Regression: the three exact failing-first reproducers failed on the
  pre-fix shape with fail-open ``NullPointerException``s and pass after
  the fix; the source pins guard the repaired hunks.
* Positive (+): valid fill shapes complete exactly — empty imports are a
  no-op, unreachable (null) imports stay blank, same-SCC imports resolve
  to the owner info; a ``RETURN_POINT`` with code is resume currency.
  The JVM check passes green in default and fastRuntime modes under
  ``-Xverify:all`` with the exact pinned summary, and ``SelfCheck`` plus
  ``tests.rts_conc.test_harness_r3`` stay green.
* Negative (-): out-of-contract shapes refuse fail-closed
  deterministically — an unplanned import refuses (fill and define),
  an undefined same-SCC owner refuses, and ``FUNCTION``/``null`` are
  never resume currency; no ``NullPointerException`` escapes.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

CHECK = "ghcjvm.rts.LinkerUnplannedImportRefusalCheck"
JAVA_SRC = (ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
            / "LinkerUnplannedImportRefusalCheck.java")
LINKER_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "Linker.java"
DISPATCHER_SRC = (ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
                  / "Dispatcher.java")

PINNED_JVM_PASSED = 9
PINNED_JVM_REFUSED = 5

LEG_NAMES = (
    "fill-empty-imports-noop",
    "fill-null-dep-skipped",
    "fill-intrascc-resolves",
    "resume-return-point-true",
    "fill-unplanned-dep-refused",
    "fill-intrascc-undefined-refused",
    "define-unplanned-dep-rejected",
    "resume-function-false",
    "resume-null-false",
)

REFUSED_LEGS = (
    "fill-unplanned-dep-refused",
    "fill-intrascc-undefined-refused",
    "define-unplanned-dep-rejected",
    "resume-function-false",
    "resume-null-false",
)

_SUMMARY_RE = re.compile(
    r"^rts-dispatcher-linker-audit ok mode=(default|fast) "
    r"passed=(\d+) refused=(\d+)$")

_CHECK_OUT: dict[str, str] = {}


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _ensure_classes() -> tuple[Path, Path]:
    """Built RTS + RTS-test classes, building once when missing."""
    rts = ROOT / ".build" / "jvm" / "rts"
    rtst = ROOT / ".build" / "jvm" / "rts-test"
    check_class = rtst / "ghcjvm" / "rts" / "LinkerUnplannedImportRefusalCheck.class"
    if check_class.is_file():
        return (rts, rtst)
    proc = subprocess.run(
        ["make", "rts-test-build-fast"],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT, timeout=900, check=False)
    if proc.returncode != 0 or not check_class.is_file():
        raise unittest.SkipTest(
            "RTS classes unavailable (build rc=%d)" % proc.returncode)
    return (rts, rtst)


def _run_check(mode: str, extra: list[str]) -> str:
    """Run the JVM check once per mode; cache stdout for the triad."""
    if mode in _CHECK_OUT:
        return _CHECK_OUT[mode]
    if shutil.which("java") is None:
        raise unittest.SkipTest("no java runtime available")
    rts, rtst = _ensure_classes()
    proc = subprocess.run(
        ["java", "--enable-native-access=ALL-UNNAMED", "-Xverify:all",
         "-Xmx1g"] + extra
        + ["-cp", "%s:%s" % (rts, rtst), CHECK],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "%s mode=%s rc=%d stdout=%s stderr=%s"
            % (CHECK, mode, proc.returncode,
               proc.stdout.decode("utf-8", "replace")[-2000:],
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    out = proc.stdout.decode("utf-8", "replace")
    _CHECK_OUT[mode] = out
    return out


def _parse_summary(stdout: str) -> tuple[dict[str, str], list[str]]:
    """Parse the ``LinkerUnplannedImportRefusalCheck`` summary line."""
    fields: dict[str, str] = {}
    problems: list[str] = []
    for line in stdout.splitlines():
        if line.startswith("FAIL"):
            problems.append("jvm FAIL line: " + line[:160])
            continue
        m = _SUMMARY_RE.match(line)
        if m:
            fields = {"mode": m.group(1), "passed": m.group(2),
                      "refused": m.group(3)}
    if problems:
        return ({}, problems)
    if not fields:
        return ({}, ["jvm summary line missing"])
    if fields["passed"] != str(PINNED_JVM_PASSED):
        problems.append("jvm passed=%s != %d"
                        % (fields["passed"], PINNED_JVM_PASSED))
    if fields["refused"] != str(PINNED_JVM_REFUSED):
        problems.append("jvm refused=%s != %d"
                        % (fields["refused"], PINNED_JVM_REFUSED))
    return (fields, problems)


# ---------------------------------------------------------------------------
# Independent Python oracle for the positive (+) and negative (-) legs.
# ---------------------------------------------------------------------------

class _Refused(Exception):
    """Fail-closed refusal signal (mirrors the linker guards)."""


def resolve_import(dep: str | None, planned: bool, same_scc: bool,
                   defined: bool) -> str:
    """Model of the ``fillOneModule``/``defineModule`` import decision.

    Positive (+) control: a null (unreachable) import stays blank and a
    defined same-SCC owner resolves. Negative (-) control: an unplanned
    import refuses, and an undefined same-SCC owner refuses — never a
    null dereference.
    """
    if dep is None:
        return "skip"
    if not planned:
        raise _Refused("not a planned module")
    if same_scc:
        if not defined:
            raise _Refused("not defined before fill")
        return "resolve"
    return "resolve-extra-scc"


def is_resume_currency(kind: str | None) -> bool:
    """Model of ``Dispatcher.hasResumeNext``: only ``RETURN_POINT`` resumes."""
    if kind is None:
        return False
    return kind == "RETURN_POINT"


class LinkerAuditRegressionTest(unittest.TestCase):
    """Regression: exact failing-first reproducers stay fixed."""

    def test_fill_refuses_unplanned_regression(self) -> None:
        """The validating fill refuses an unplanned import, never NPEs.

        Regression repro: ``Integer depScc = sccOf.get(dep);
        if (depScc == self)`` unboxed a null ``Integer`` for an import
        naming no planned module; the fixed shape refuses with
        ``Linker.Refused: not a planned module``; this test fails on the
        pre-fix shape.
        """
        text = LINKER_SRC.read_text(encoding="utf-8")
        self.assertIn("is not a planned module", text)
        self.assertIn("if (depScc == null)", text)
        self.assertIn('throw new Refused("link: import " + dep + " of " + module',
                      text)

    def test_define_refuses_unplanned_regression(self) -> None:
        """``defineModule`` refuses an unplanned import, never NPEs.

        Regression repro: ``if (dep != null && sccOf.get(dep) != self)``
        unboxed a null ``Integer`` on the same shape, contradicting the
        documented NullPointerException-free refusal contract; the fixed
        shape refuses with ``Loader.Rejected: not a planned module``;
        this test fails on the pre-fix shape.
        """
        text = LINKER_SRC.read_text(encoding="utf-8")
        self.assertIn("NullPointerException-free refusal", text)
        self.assertIn('throw new Loader.Rejected(p.className() + ": import " + dep',
                      text)

    def test_intrascc_undefined_refused_regression(self) -> None:
        """A same-SCC import with no defined instance refuses loudly.

        Regression repro: ``fastOwnerCode(dep).info(...)`` faulted with a
        ``NullPointerException`` when the same-SCC owner had no defined
        instance; the fixed shape refuses with
        ``Refused: not defined before fill``; this test fails on the
        pre-fix shape.
        """
        text = LINKER_SRC.read_text(encoding="utf-8")
        self.assertIn("not defined before fill", text)
        self.assertIn("Code depCode = fastOwnerCode(dep);", text)

    def test_no_benchmark_special_casing_regression(self) -> None:
        """The repaired hunks name only the generic module/import shape.

        Guard (INV-QUAL-006): no benchmark, symbol, or constant
        special-casing may ride along with a defect fix.
        """
        text = LINKER_SRC.read_text(encoding="utf-8")
        for token in ("nofib", "benchmark", "speculative", "hotspot-hint"):
            self.assertNotIn(token, text.lower())

    def test_dispatcher_unwind_pins_regression(self) -> None:
        """``unwindThunkUpdates`` keeps the S-publish collapse contract.

        Audit pin: the FAST collapse loop publishes the completed value
        before completing JFR attribution (so no throwable strands a
        popped-but-unpublished blackhole), faults fail-closed with
        ``null`` on a non-thunk updatee, and the result restores ``r[0]``.
        """
        text = DISPATCHER_SRC.read_text(encoding="utf-8")
        publish_at = text.index("thunk.publish(result);")
        attr_at = text.index("CausalJfrTelemetry.completeForceAttribution(f, attr);")
        self.assertLess(publish_at, attr_at)
        self.assertIn('f.fault("UPDATE frame without a Thunk");', text)
        self.assertIn("f.r[0] = result;", text)


class LinkerAuditPositiveTest(unittest.TestCase):
    """Positive (+): valid fill/resume shapes complete exactly."""

    def test_resolve_decision_table(self) -> None:
        """Null imports skip; defined owners resolve in either SCC."""
        self.assertEqual(resolve_import(None, False, False, False), "skip")
        self.assertEqual(resolve_import("D", True, True, True), "resolve")
        self.assertEqual(resolve_import("E", True, False, True),
                         "resolve-extra-scc")
        self.assertTrue(is_resume_currency("RETURN_POINT"))
        self.assertFalse(is_resume_currency("FUNCTION"))
        self.assertFalse(is_resume_currency(None))

    def test_jvm_check_both_modes_positive(self) -> None:
        """The JVM check passes in default and fastRuntime modes.

        Positive (+) cross-mode parity: the pinned summary carries the
        exact passed/refused counts in both modes under
        ``-Xverify:all`` (fast mode also covers the FAST
        ``unwindThunkUpdates`` collapse path).
        """
        outs = {}
        for mode, extra in (("default", []),
                            ("fast", ["-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            outs[mode] = _run_check(mode, extra)
        for mode, out in outs.items():
            self.assertNotIn("FAIL", out, mode)
            fields, problems = _parse_summary(out)
            self.assertEqual(problems, [], "%s: %s" % (mode, problems))
            self.assertEqual(fields["mode"],
                             "fast" if mode == "fast" else "default")
            self.assertEqual(fields["passed"], str(PINNED_JVM_PASSED))
            self.assertEqual(fields["refused"], str(PINNED_JVM_REFUSED))
        self.assertIn("rts-dispatcher-linker-audit ok", outs["default"])
        self.assertIn("rts-dispatcher-linker-audit ok", outs["fast"])

    def test_jvm_legs_all_present_positive(self) -> None:
        """Every pinned leg prints ``ok`` in both modes."""
        for mode, extra in (("default", []),
                            ("fast", ["-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            out = _run_check(mode, extra)
            for leg in LEG_NAMES:
                self.assertIn("ok " + leg, out, "%s %s" % (mode, leg))

    def test_selfcheck_green_positive(self) -> None:
        """``SelfCheck`` passes with zero failures (dispatcher cover)."""
        if shutil.which("java") is None:
            raise unittest.SkipTest("no java runtime available")
        rts, rtst = _ensure_classes()
        proc = subprocess.run(
            ["java", "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
             "-XX:ActiveProcessorCount=4",
             "-cp", "%s:%s" % (rts, rtst), "ghcjvm.rts.SelfCheck"],
            cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, timeout=900, check=False)
        out = (proc.stdout.decode("utf-8", "replace")
               + proc.stderr.decode("utf-8", "replace"))
        self.assertEqual(proc.returncode, 0, "SelfCheck rc=%d tail=%s"
                         % (proc.returncode, out[-2000:]))
        # SelfCheck's own failure lines start the line ("FAIL ...",
        # "failed: [...]"); expected negative-path probe noise such as
        # "ghc-jvm: load failed: ..." never does.
        bad = [ln for ln in out.splitlines()
               if ln.startswith("FAIL") or ln.startswith("failed:")]
        self.assertEqual(bad, [], "SelfCheck failure lines: %s" % bad[:5])

    def test_harness_r3_green_positive(self) -> None:
        """``tests.rts_conc.test_harness_r3`` passes with no skips."""
        proc = subprocess.run(
            [sys.executable, "-B", "tests/rts_conc/test_harness_r3.py", "-v"],
            cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT, timeout=600, check=False)
        out = proc.stdout.decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0, "harness_r3 rc=%d tail=%s"
                         % (proc.returncode, out[-2000:]))
        self.assertIn("OK", out)
        self.assertNotIn("FAILED", out)
        # Real unittest skips print "... skipped 'reason'"; the harness's
        # declared markers ("appliesWhen skipped=", "SKIPPED-ORACLE-PENDING")
        # are expected output its own legs assert on, not skips.
        self.assertNotRegex(out, r"\.\.\. skipped '")
        self.assertNotIn("OK (skipped=", out)


class LinkerAuditNegativeTest(unittest.TestCase):
    """Negative (-): corrupt shapes refuse fail-closed, never NPE."""

    def test_unplanned_import_refuses(self) -> None:
        """An import naming no planned module refuses (fill + define)."""
        with self.assertRaises(_Refused) as fill_ctx:
            resolve_import("Ghost.Dep", False, False, False)
        self.assertIn("not a planned module", str(fill_ctx.exception))
        with self.assertRaises(_Refused) as define_ctx:
            resolve_import("Ghost.Dep", False, True, False)
        self.assertIn("not a planned module", str(define_ctx.exception))

    def test_undefined_intrascc_owner_refuses(self) -> None:
        """A same-SCC owner with no defined instance refuses."""
        with self.assertRaises(_Refused) as ctx:
            resolve_import("D", True, True, False)
        self.assertIn("not defined before fill", str(ctx.exception))

    def test_resume_currency_closed(self) -> None:
        """``FUNCTION`` and ``null`` are never resume currency."""
        self.assertFalse(is_resume_currency("FUNCTION"))
        self.assertFalse(is_resume_currency("THUNK"))
        self.assertFalse(is_resume_currency(None))
        self.assertFalse(is_resume_currency(""))

    def test_jvm_refusal_legs_negative(self) -> None:
        """All five JVM refusal legs fire in both modes, never NPE.

        Negative (-) closed-link coverage: unplanned imports refuse on
        both the fill and define paths, an undefined same-SCC owner
        refuses, and non-resume descriptors stay refused — each with its
        exact refusal tag and zero ``NullPointerException`` text.
        """
        for mode, extra in (("default", []),
                            ("fast", ["-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            out = _run_check(mode, extra)
            for leg in REFUSED_LEGS:
                self.assertIn("ok " + leg, out, "%s %s" % (mode, leg))
            for tag in ("not a planned module",
                        "not defined before fill"):
                self.assertIn(tag, out, "%s %s" % (mode, tag))
            self.assertNotIn("NullPointerException", out, mode)
            fields, problems = _parse_summary(out)
            self.assertEqual(problems, [], "%s: %s" % (mode, problems))
            self.assertEqual(fields["refused"], str(PINNED_JVM_REFUSED))


if __name__ == "__main__":
    unittest.main()
