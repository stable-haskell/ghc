# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the ``--record-targets``
``$arm`` verdict gap (watchdog job-1127, ``overflow2``).

Defect: ``GHC.Internal.Bignum.Integer: plan-target record has no verdict
for integerRem$arm0_1`` at ``Main.java:2380``. ``ColdArmOutlining``
(Wave 26B) lifts heavy mega-case arms into synthesized
``<fun>$arm<case>_<arm>`` top-level helpers. The helpers are admitted
for emission and get entry labels, but they are NOT entry-document
binders, so ``Main.emitModule``'s ``--record-targets`` rows loop looked
them up in the entry document's verdict map, found nothing, and threw
``Json.Refused`` -- breaking every ``--record-targets`` build of an
affected module even though the module itself compiles cleanly.

Fix (general, zero per-symbol special-casing, zero new flags):
``Codegen.targetLabels()`` now exposes only entry-document binder keys
(snapshotted from the constructor's verdict map before synthesis
extends it; See Note [Plan-target record excludes synthesized helpers]
in Codegen). The rows loop keeps its fail-closed ``Json.Refused``
for a genuinely missing binder-backed verdict, now via the production
helper ``Main.recordTargetVerdict``.

Scope (``INV-TEST-001..004``): source-contract pins plus the new
in-process Java check run under ``-Xverify:all`` in both the default
mode and ``-Xint -Dghcjvm.allowUserFfi=true
-Dghcjvm.rts.counters=true`` (the watchdog ran a clean cluster; both
modes must record cleanly). No network, no installed toolchain needed.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "Codegen.java"
MAIN = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "Main.java"
JAVA_CHECK = ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler" / \
    "PlanTargetSyntheticHelperCheck.java"
AUDIT = ROOT / "scripts" / "audit_flag_sprawl.py"

NOTE_TITLE = "Plan-target record excludes synthesized helpers"

CHECK_CLASS = "ghcjvm.compiler.PlanTargetSyntheticHelperCheck"
CHECK_TIMEOUT_S = 600


def _temurin_java() -> Path | None:
    """Temurin 25 java, preferring the pinned JAVA_HOME."""
    java_home = os.environ.get("JAVA_HOME", "").strip()
    if java_home:
        cand = Path(java_home) / "bin" / "java"
        if cand.is_file():
            return cand
    found = shutil.which("java")
    return Path(found) if found else None


def _build_cp() -> Path | None:
    """Built compiler test classpath root, or None when not yet built."""
    build = ROOT / ".build"
    need = [build / "jvm" / "rts", build / "jvm" / "compiler",
            build / "jvm" / "compiler-test"]
    if all(p.is_dir() for p in need):
        return build
    return None


def _run_check(java: Path, build: Path, extra_flags: list[str]) -> tuple[int, str]:
    """Run the Java check under -Xverify:all plus the given mode flags."""
    cp = ":".join([str(build / "jvm" / "rts"),
                   str(build / "jvm" / "compiler"),
                   str(build / "jvm" / "compiler-test")])
    proc = subprocess.run(
        [str(java), "-Xverify:all", *extra_flags, "-cp", cp, CHECK_CLASS],
        stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True,
        timeout=CHECK_TIMEOUT_S, stdin=subprocess.DEVNULL, cwd=str(ROOT))
    return proc.returncode, proc.stdout


class PlanVerdictRegressionTest(unittest.TestCase):
    """Regression: the exact watchdog failure shape records cleanly."""

    def test_note_definition_is_unique(self):
        """Exactly one Note definition; the title wording is exact."""
        defs = []
        for path in (CODEGEN, MAIN):
            text = path.read_text(encoding="utf-8")
            defs += [line for line in text.splitlines()
                     if "Note [%s]" % NOTE_TITLE in line
                     and not re.search(r"(?i)see\s+note", line)]
        self.assertEqual(len(defs), 1, defs)

    def test_note_references_resolve(self):
        """Every See Note reference names the single definition."""
        seen = []
        for path in (CODEGEN, MAIN, JAVA_CHECK):
            flat = re.sub(r"\s+", " ", path.read_text(encoding="utf-8"))
            flat = re.sub(r" \* ", " ", flat)
            for m in re.finditer(r"See Note \[([^\]]+)\]", flat):
                seen.append(m.group(1).strip())
        self.assertIn(NOTE_TITLE, seen)
        for title in seen:
            if "synthesized helper" in title or "Plan-target record" in title:
                self.assertEqual(title, NOTE_TITLE)

    def test_fix_is_symbol_generic(self):
        """Zero per-symbol special-casing: no code compares symbols.

        The Note names ``$arm`` as the observed instance (documentation,
        backtick-quoted); the executable filter is pure
        entry-document-membership with no symbol literal anywhere.
        """
        for path in (CODEGEN, MAIN):
            text = path.read_text(encoding="utf-8")
            for token in ('"$arm', '"integerRem', '"overflow2'):
                self.assertNotIn(token, text)

    def test_fail_closed_throw_preserved(self):
        """The genuine-missing verdict refusal is still fail-closed."""
        text = MAIN.read_text(encoding="utf-8")
        self.assertIn(
            'throw new Json.Refused(module + ": plan-target record has no verdict for " + key)',
            text)

    def test_java_check_covers_triad(self):
        """The Java check pins regression, positive, and negative legs."""
        self.assertTrue(JAVA_CHECK.is_file())
        src = JAVA_CHECK.read_text(encoding="utf-8")
        for anchor in ("regressionLeg", "positiveLeg", "negativeLeg",
                       "recordTargetVerdict",
                       "plan-target record has no verdict for ",
                       "PlanTargetSyntheticHelperCheck: "):
            self.assertIn(anchor, src)


class PlanVerdictPositiveTest(unittest.TestCase):
    """Positive: valid mega-case records validate end to end, both modes."""

    @classmethod
    def setUpClass(cls):
        cls.java = _temurin_java()
        cls.build = _build_cp()
        if cls.java is None or cls.build is None:
            raise unittest.SkipTest(
                "live legs need Temurin java and .build/jvm/{rts,compiler,compiler-test}")

    def _assert_check_passes(self, mode: str, extra: list[str]):
        code, out = _run_check(self.java, self.build, extra)
        self.assertEqual(
            code, 0, "%s mode failed:\n%s" % (mode, out[-4000:]))
        self.assertIn("PlanTargetSyntheticHelperCheck:", out)
        self.assertIn("checks passed", out)
        self.assertNotIn("FAIL", out)

    def test_records_cleanly_default_mode(self):
        """Mega prim/alg cases record binder-only rows, default JVM."""
        self._assert_check_passes("default", [])

    def test_records_cleanly_interpreted_counters_mode(self):
        """Same record path under -Xint with user-FFI and RTS counters."""
        self._assert_check_passes(
            "interpreted-counters",
            ["-Xint", "-Dghcjvm.allowUserFfi=true",
             "-Dghcjvm.rts.counters=true"])


class PlanVerdictNegativeTest(unittest.TestCase):
    """Negative: missing genuine verdicts refuse; sprawl stays zero."""

    def test_no_new_flags(self):
        """Zero flag sprawl: no new flag or system property was added."""
        codegen = CODEGEN.read_text(encoding="utf-8")
        main = MAIN.read_text(encoding="utf-8")
        for token in ("--record-targets-v2", "--record-targets2",
                      "--include-synthesized",
                      "ghcjvm.codegen." + "recordSynthetic",
                      "ghcjvm.compiler." + "recordTargets2"):
            self.assertNotIn(token, codegen)
            self.assertNotIn(token, main)

    def test_flag_sprawl_registry_in_sync(self):
        """No unregistered flags: every toggle here is in the registry.

        Raw ``--check`` also reports stale/metric drift inside a sparse
        worktree (``native-hs/``/``docs/`` out of scope plus mention
        counts), so this leg asserts the zero-sprawl invariant
        directly: zero ``unregistered flag`` lines. The registry file
        itself is tracked; it is skipped only when the sparse scope
        omits it.
        """
        registry = ROOT / "docs" / "reports" / "flag-sprawl-registry.json"
        if not AUDIT.is_file():
            self.skipTest("no flag-sprawl audit script here")
        if not registry.is_file():
            self.skipTest("flag-sprawl registry outside sparse scope")
        proc = subprocess.run(
            ["python3", str(AUDIT), "--check"],
            stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True,
            timeout=300, stdin=subprocess.DEVNULL, cwd=str(ROOT))
        out = proc.stdout
        unregistered = [line for line in out.splitlines()
                        if "unregistered flag" in line]
        self.assertEqual(unregistered, [], out[-3000:])

    def test_negative_legs_execute_in_check(self):
        """The Java check executes the fail-closed refusal legs live."""
        java = _temurin_java()
        build = _build_cp()
        if java is None or build is None:
            raise unittest.SkipTest(
                "negative legs need Temurin java and built outputs")
        code, out = _run_check(java, build, [])
        self.assertEqual(code, 0, out[-4000:])
        # The negative legs run inside the same check binary; a green run
        # means the tampered-map Json.Refused legs passed.
        self.assertNotIn("negative threw", out)


if __name__ == "__main__":
    unittest.main()
