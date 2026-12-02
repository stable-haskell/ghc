#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the RTS thunk/black-hole/CAF audit lane.

The Java check class under test is
``ghcjvm.rts.RtsThunkBhCafAuditCheck``: it audits the production
single-word claim-publish-revert protocol in ``Thunk.java``
(INV-RTS-004, single evaluation, acquire/release pairing, no lost
wakeup), CAF cell ownership and retryability with no ``<clinit>``
reliance (INV-RTS-003), explicit-stack flatness (INV-STACK-001..005),
and fail-closed refusal of null, unclaimed, and out-of-range operations
— in both default and ``-Dghcjvm.fastRuntime=true`` RTS modes with
identical verdicts. It runs live whenever a JDK plus the RTS sources
are present (otherwise that leg skips loudly instead of faking green).

Regression: the canonical ``Note [Thunk Single-Word
Claim-Publish-Revert]`` anchor is the failing-first pin. Before this
lane the core protocol lived only in class-javadoc prose with no
mechanical ``Note`` anchor while every satellite protocol (ThunkW1,
PrimResult, W42, W43, Stingy) already had one, so no ``See Note``
could reference it and the note linter could not check it. The text
legs fail on the pre-change source (anchor absent in the parent
commit's ``Thunk.java``) and pass after (defined exactly once, with
eight or more ``See Note`` cross-references); the live legs fail when
the claim, publish, revert, CAF, or refusal behavior regresses.

Positive (+): valid boundary and real-corpus inputs across the
audited path — an 8-way raced claim elects exactly one winner and the
losers share the winner's value; 100 publish trials converge every
reader on one payload with intact fields; owner-death revert restores
UNEVALUATED and the re-claim publishes and shares; CAF cells carry the
caf bit (dynamic cells and link holders stay dynamic), memoized
enters share one value, and a published raise stays pinned to the
same cell across retries; five constructor refusals leave the class
unpoisoned for the next valid cell and no static field holds a cell,
map, or collection; 2000 flat enters leave the explicit stack depth
unchanged and 5000 distinct cells enter flat with no Java recursion.

Negative (-): malformed inputs fail closed deterministically — null
``Info`` in all five constructors/factories, a null raise (cell stays
UNEVALUATED), ``updateW1`` on a fresh cell and a second ``updateW1``
after settling, ``link`` without park staging (cell stays black-holed,
then reverts clean), out-of-range lane access, and ``setEnv`` after
claim. No crashes, no stranded cells, no silent state change.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
JAVA_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/RtsThunkBhCafAuditCheck.java"
THUNK_SRC = ROOT / "jvm/rts/src/ghcjvm/rts/Thunk.java"
RTS_SRC = ROOT / "jvm/rts/src"

MARKER = "Note [Thunk Single-Word Claim-Publish-Revert]"

# Exact regression pin: every leg the Java check must print with "ok ".
LEG_NAMES = (
    "claim.single-winner",
    "claim.losers-share",
    "publish.readers-converge",
    "publish.fields-intact",
    "revert.restores-unevaluated",
    "revert.reclaim-publishes",
    "caf.bit-set",
    "caf.dynamic-stays-dynamic",
    "caf.enter-shares",
    "caf.raise-published",
    "caf.raise-retry-same-cell",
    "clinit.refusal-not-poisoned",
    "clinit.no-static-cell-state",
    "stack.enter-depth-flat",
    "stack.many-cells-flat",
    "neg.null-info-refuses",
    "neg.raise-null-refuses",
    "neg.w1-fresh-update-refuses",
    "neg.w1-double-update-refuses",
    "neg.link-without-staging-refuses",
    "neg.lane-access-refuses",
    "neg.setenv-after-claim-refuses",
)

POSITIVE_LEGS = tuple(leg for leg in LEG_NAMES if not leg.startswith("neg."))

NEGATIVE_LEGS = tuple(leg for leg in LEG_NAMES if leg.startswith("neg."))

# Files this lane may never touch (plus the two historical names that
# this tree folds into Thunk.java: they must stay absent, not reappear).
NEVER_EDIT_BASENAMES = (
    "Scheduler.java",
    "Fiber.java",
    "CatchFrame.java",
    "StmTxn.java",
    "MVar.java",
    "BigNatOps.java",
    "Loader.java",
    "RtsCounters.java",
    "BlackHole.java",
    "Caf.java",
)

# The only repo paths this lane may change.
OWNED_PREFIXES = (
    "jvm/rts/src/ghcjvm/rts/Thunk.java",
    "jvm/rts/test/ghcjvm/rts/RtsThunkBhCafAuditCheck.java",
    "tests/foundation/test_rts_thunk_blackhole_caf_audit_triad.py",
)


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _base_ref() -> str:
    """Parent commit before the Note marker landed (HEAD when uncommitted)."""
    proc = subprocess.run(
        ["git", "log", "-n", "1", "--reverse", "--format=%P",
         "-S", MARKER, "--", str(THUNK_SRC.relative_to(ROOT))],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if proc.returncode == 0:
        parents = proc.stdout.strip().split()
        if parents:
            return parents[0]
    return "HEAD"


def _show(ref: str, rel: str) -> str | None:
    proc = subprocess.run(
        ["git", "show", "%s:%s" % (ref, rel)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if proc.returncode != 0:
        return None
    return proc.stdout


def _changed_paths() -> list[str]:
    proc = subprocess.run(
        ["git", "status", "--porcelain", "--", "."],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    paths: list[str] = []
    if proc.returncode != 0:
        return paths
    for line in proc.stdout.splitlines():
        line = line.rstrip()
        if not line or len(line) < 4:
            continue
        path = line[3:].strip().strip('"')
        if " -> " in path:
            path = path.split(" -> ", 1)[1].strip()
        paths.append(path)
    return paths


def _java_runs() -> bool:
    java = shutil.which("java")
    javac = shutil.which("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _run_java_check(extra_args=()):
    """Strict-compile the check against the RTS sources and run it live."""
    check_class = "ghcjvm.rts.RtsThunkBhCafAuditCheck"
    with tempfile.TemporaryDirectory(prefix="thunk-bh-caf-audit-classes-") as tmp:
        classes = Path(tmp) / "classes"
        classes.mkdir()
        build = subprocess.run(
            [shutil.which("javac"), "-Xlint:all", "-Werror",
             "-d", str(classes),
             "--source-path", str(RTS_SRC),
             str(JAVA_CHECK)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=280)
        assert build.returncode == 0, \
            "strict javac failed:\n" + build.stderr[-4000:]
        proc = subprocess.run(
            [shutil.which("java"), *extra_args, "-Xmx1g", "-cp", str(classes),
             check_class],
            cwd=str(ROOT), capture_output=True, text=True, timeout=180)
        return proc


class AuditFiles(unittest.TestCase):
    def test_check_present_with_triad_legs(self) -> None:
        """The check exists and pins every regression/+/− leg by name."""
        self.assertTrue(JAVA_CHECK.is_file(), "missing check: " + str(JAVA_CHECK))
        self.assertTrue(THUNK_SRC.is_file(), "missing source: " + str(THUNK_SRC))
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertIn("RtsThunkBhCafAuditCheck", check)
        for token in (
                "INV-RTS-003",
                "INV-RTS-004",
                "INV-STACK-001",
                "noDuplicate#",
                "invalidateSingleCapability",
                "See Note [Thunk Single-Word Claim-Publish-Revert]",
                "Note [Rts Thunk BH CAF Audit Shapes]",
                "rts-thunk-bh-caf-audit-cases"):
            self.assertIn(token, check, "check leg missing: " + token)
        for leg in LEG_NAMES:
            self.assertIn('"%s"' % leg, check, "leg not pinned: " + leg)

    def test_note_anchor_defined_once_and_referenced(self) -> None:
        """The canonical Note exists exactly once with 8+ See references."""
        text = THUNK_SRC.read_text(encoding="utf-8")
        defs = re.findall(r"(?<!See )" + re.escape(MARKER), text)
        self.assertEqual(len(defs), 1, "Note must be defined exactly once")
        sees = re.findall(
            r"See\s+" + re.escape(MARKER), text)
        self.assertGreaterEqual(len(sees), 8,
                                "need 8+ See cross-references, saw %d" % len(sees))

    def test_no_java_lang_ref_mechanism(self) -> None:
        """INV-HEAP-003: the audit never uses host weak refs (prose excluded)."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        # "java.lang.ref." with the trailing dot: "java.lang.reflect."
        # (used for the <clinit> field scan) must not match.
        self.assertNotIn("java.lang.ref.", check, "host weak-ref import in audit")
        self.assertNotIn("WeakReference", check, "host WeakReference in audit")

    def test_zero_special_casing(self) -> None:
        """INV-QUAL-006: no benchmark, symbol, or posture special-casing."""
        check = JAVA_CHECK.read_text(encoding="utf-8").lower()
        for token in ("nofib", "criterion", "jmh", "benchmark suite", "specialcase"):
            self.assertNotIn(token, check, "special-casing token in audit: " + token)

    def test_zero_new_flags(self) -> None:
        """The audit adds no env reads, no sysprops, and no flags."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertNotIn("System.getenv", check, "new env read in audit")
        for match in re.finditer(r"\"(--[A-Za-z][A-Za-z0-9_-]*)\"", check):
            self.fail("new flag literal in audit: " + match.group(1))

    def test_notes_defined_once_and_cross_referenced(self) -> None:
        check = JAVA_CHECK.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", check)
        self.assertEqual(
            len(re.findall(r"Note \[Rts Thunk BH CAF Audit Shapes\]", bare)),
            1,
            "Java Note defined exactly once")
        self.assertIn("See Note [Rts Thunk BH CAF Audit Shapes]", check)

    def test_companion_file_is_lint_clean(self) -> None:
        findings, _ = lint.lint_roots([JAVA_CHECK, THUNK_SRC])
        self.assertEqual(findings, [], "lint findings on lane files: %r" % (findings,))

    def test_owned_files_only(self) -> None:
        """This lane changes only its owned files, never forbidden ones."""
        for path in _changed_paths():
            self.assertIn(path, OWNED_PREFIXES,
                          "lane touched a file outside its scope: " + path)
            base = path.rsplit("/", 1)[-1]
            self.assertNotIn(base, NEVER_EDIT_BASENAMES,
                             "lane touched a forbidden file: " + path)

    def test_forbidden_names_stay_absent(self) -> None:
        """BlackHole.java / Caf.java stay folded into Thunk.java."""
        rts_dir = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
        for name in ("BlackHole.java", "Caf.java"):
            self.assertFalse((rts_dir / name).is_file(),
                             "forbidden split file reappeared: " + name)


class RegressionAnchor(unittest.TestCase):
    def test_anchor_absent_before_marker_commit(self) -> None:
        """Failing-first pin: the parent commit's Thunk.java lacks the Note."""
        base = _base_ref()
        text = _show(base, str(THUNK_SRC.relative_to(ROOT)))
        self.assertIsNotNone(
            text, "cannot resolve pre-change source at %s: run git fetch?" % base)
        assert text is not None
        self.assertNotIn(MARKER, text,
                         "anchor already present at %s: not a failing-first pin" % base)


class JavaAudit(unittest.TestCase):
    def _assert_green(self, proc, mode: str) -> None:
        errmsg = "Java check failed (%s):\n%s%s" % (
            mode, proc.stdout[-4000:], proc.stderr[-4000:])
        self.assertEqual(proc.returncode, 0, errmsg)
        for leg in LEG_NAMES:
            self.assertIn("ok " + leg, proc.stdout, "missing leg marker: " + leg)
        tally = "rts-thunk-bh-caf-audit-cases %d" % len(LEG_NAMES)
        self.assertIn(tally, proc.stdout.splitlines(),
                      "final tally must be its own line (%s)" % mode)
        self.assertNotIn("FAIL ", proc.stdout, "FAIL marker present (%s)" % mode)

    def test_java_check_runs_green_default_mode(self) -> None:
        """Live run in default mode; skips loudly without a JDK."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: audit run deferred to a JDK gate")
        self._assert_green(_run_java_check(), "default")

    def test_java_check_runs_green_fast_runtime_mode(self) -> None:
        """Live run with -Dghcjvm.fastRuntime=true; identical verdicts."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: audit run deferred to a JDK gate")
        self._assert_green(_run_java_check(extra_args=("-Dghcjvm.fastRuntime=true",)),
                           "fastRuntime")

    def test_positive_legs_cover_all_contracts(self) -> None:
        """The (+) legs span claim, publish, revert, CAF, clinit, and stack."""
        prefixes = {leg.split(".")[0] for leg in POSITIVE_LEGS}
        for required in ("claim", "publish", "revert", "caf", "clinit", "stack"):
            self.assertIn(required, prefixes, "positive contract missing: " + required)
        self.assertEqual(len(POSITIVE_LEGS) + len(NEGATIVE_LEGS), len(LEG_NAMES))

    def test_negative_legs_refuse_closed(self) -> None:
        """The (-) legs pin every fail-closed refusal family."""
        self.assertEqual(len(NEGATIVE_LEGS), 7)
        for required in (
                "neg.null-info-refuses",
                "neg.raise-null-refuses",
                "neg.w1-fresh-update-refuses",
                "neg.w1-double-update-refuses",
                "neg.link-without-staging-refuses",
                "neg.lane-access-refuses",
                "neg.setenv-after-claim-refuses"):
            self.assertIn(required, NEGATIVE_LEGS, "negative family missing: " + required)


if __name__ == "__main__":
    unittest.main()
