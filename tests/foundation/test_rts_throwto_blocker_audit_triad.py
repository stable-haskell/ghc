# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the lane ``rts-throwto-blocker`` audit (Class M).

The Java check class under test is ``ghcjvm.rts.ThrowToBlockerAuditCheck``:
it audits the five lane-owned files (``MessageThrowTo``, ``ThrowToBlocker``,
``ThrowToWaitIndex``, ``HsException``, ``HaskellRuntimeException``) against
INV-RTS-002 (throwTo wait-index lookup/removal, synchronous vs async
propagation, null-safety), INV-RTS-004 (RtsLock/JMM fences plus the
canonical ``Note [ThrowTo wait-index protocol]`` anchor), and INV-QUAL-006
(zero benchmark/symbol special-casing). It runs live whenever a JDK plus
the RTS sources are present (otherwise that leg skips loudly instead of
faking green).

Regression: the exact ``reg.*`` leg names below are the failing-first pin.
Before the fix, ``HaskellRuntimeException`` silently accepted a null tag
(``hsTag() == null``, message ``"tag=null"``), an empty tag, and a null
fault message; all three legs failed with ``no throw`` on unmodified
sources and pass after the fail-closed guards. The suite names the check
class so the Java-gating test observes a whole-token mention.

Positive (+): the structured/unstructured ``HaskellRuntimeException``
shapes; the ``MessageThrowTo``/``ThrowToBlocker`` accessor and
interruptibility shapes; the ``HsException`` tag contract; the wait-index
fast-slot and two-sender map paths; re-park supersede; revoke-wins-once,
second-cancel-lost, and stale-revoke-keeps-newer cancel granularity;
sender release unparks; the death drain drops the edge and clears the
index pointer; and the tolerated null-request blocker shape.

Negative (-): null target/sender/exception/message/scheduler refused at
every fail-closed boundary; null index links refused while null unlinks
stay silent no-ops; indexing without a live park refused instead of
recording a phantom edge; the ``HsException`` null/empty tag refusals.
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
JAVA_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/ThrowToBlockerAuditCheck.java"
RTS_SRC = ROOT / "jvm/rts/src"
OWNED_SRC = (
    RTS_SRC / "ghcjvm/rts/MessageThrowTo.java",
    RTS_SRC / "ghcjvm/rts/ThrowToBlocker.java",
    RTS_SRC / "ghcjvm/rts/ThrowToWaitIndex.java",
    RTS_SRC / "ghcjvm/rts/HsException.java",
    RTS_SRC / "ghcjvm/rts/HaskellRuntimeException.java",
)
FLAG_REGISTRY = ROOT / "docs/reports/flag-sprawl-registry.json"

# Exact regression pin: every leg the Java check must print with "ok ".
LEG_NAMES = (
    "reg.haskell-runtime-null-tag-refused",
    "reg.haskell-runtime-empty-tag-refused",
    "reg.haskell-runtime-null-message-refused",
    "pos.haskell-runtime-structured-carries-tag",
    "pos.haskell-runtime-unstructured-shape",
    "pos.message-throwto-shape",
    "pos.blocker-shape",
    "pos.hs-exception-tag-contract",
    "pos.wait-index-fast-slot",
    "pos.wait-index-map-path-two-senders",
    "pos.wait-index-repark-supersedes",
    "pos.blocker-cancel-revoke-wins",
    "pos.blocker-cancel-second-lost",
    "pos.blocker-cancel-stale-lost-newer-kept",
    "pos.sender-release-unparks",
    "pos.death-drain-drops-edge",
    "pos.blocker-null-request-tolerated",
    "neg.message-throwto-null-target",
    "neg.message-throwto-null-sender",
    "neg.message-throwto-null-exception",
    "neg.blocker-null-scheduler",
    "neg.blocker-null-message",
    "neg.wait-index-link-null",
    "neg.wait-index-link-null-sender",
    "neg.wait-index-link-null-blocker",
    "neg.wait-index-unlink-null-silent",
    "neg.wait-index-link-without-park",
    "neg.hs-exception-null-tag",
    "neg.hs-exception-empty-tag",
)

POSITIVE_LEGS = tuple(leg for leg in LEG_NAMES if leg.startswith("pos."))

NEGATIVE_LEGS = tuple(leg for leg in LEG_NAMES if leg.startswith("neg."))

# INV-QUAL-006: benchmark kernels and suite names that must never appear in
# the owned files or the check (prose included).
BENCHMARK_TOKENS = (
    "nofib",
    "criterion",
    "benchmark",
    "knucleotide",
    "fasta",
    "spectralnorm",
    "mandelbrot",
    "pidigits",
    "binarytrees",
    "threadring",
    "chameneos",
    "meteor",
    "nbody",
    "regexdna",
    "fannkuch",
    "cardano",
)


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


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
    check_class = "ghcjvm.rts.ThrowToBlockerAuditCheck"
    with tempfile.TemporaryDirectory(prefix="throwto-blocker-audit-classes-") as tmp:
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
            [shutil.which("java"), "--enable-native-access=ALL-UNNAMED",
             *extra_args, "-Xmx1g", "-cp", str(classes),
             check_class],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        return proc


class StressFiles(unittest.TestCase):
    def test_check_present_with_triad_legs(self) -> None:
        """The check exists and pins every regression/+/− leg by name."""
        self.assertTrue(JAVA_CHECK.is_file(), "missing check: " + str(JAVA_CHECK))
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertIn("ThrowToBlockerAuditCheck", check)
        for token in (
                "INV-RTS-002", "INV-RTS-004", "ThrowToBlocker",
                "ThrowToWaitIndex", "HaskellRuntimeException",
                "See Note [ThrowTo wait-index protocol]",
                "throwto-blocker-audit-cases"):
            self.assertIn(token, check, "check leg missing: " + token)
        for leg in LEG_NAMES:
            self.assertIn('"%s"' % leg, check, "leg not pinned: " + leg)

    def test_no_java_lang_ref_mechanism(self) -> None:
        """INV-HEAP-003: the audit never uses host weak refs (prose excluded)."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertNotIn("import java.lang.ref", check, "host weak-ref import in audit")
        self.assertNotIn("WeakReference", check, "host WeakReference in audit")

    def test_zero_new_flags(self) -> None:
        """The audit adds no env reads, no sysprops, and no flags."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertNotIn("System.getenv", check, "new env read in audit")
        self.assertNotIn("getProperty", check, "new system property in audit")
        for match in re.finditer(r"\"(--[A-Za-z][A-Za-z0-9_-]*)\"", check):
            self.fail("new flag literal in audit: " + match.group(1))

    def test_zero_benchmark_symbol_specialcasing(self) -> None:
        """INV-QUAL-006: no benchmark/kernel/suite token in owned files or check."""
        haystacks = [JAVA_CHECK.read_text(encoding="utf-8")]
        for src in OWNED_SRC:
            self.assertTrue(src.is_file(), "missing owned source: " + str(src))
            haystacks.append(src.read_text(encoding="utf-8"))
        for haystack in haystacks:
            lowered = haystack.lower()
            for token in BENCHMARK_TOKENS:
                self.assertNotIn(token, lowered,
                                 "benchmark/symbol token in audit scope: " + token)

    def test_flag_sprawl_registry_untouched(self) -> None:
        """The registry records no new flag: this lane adds none."""
        self.assertTrue(FLAG_REGISTRY.is_file(), "flag-sprawl registry missing")
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--", str(FLAG_REGISTRY)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, "git status failed: " + proc.stderr[-1000:])
        self.assertEqual(proc.stdout.strip(), "",
                         "flag-sprawl registry modified: " + proc.stdout.strip())

    def test_notes_defined_once_and_cross_referenced(self) -> None:
        """The protocol Note is defined once and referenced from both sides."""
        bodies = {}
        for src in OWNED_SRC:
            bodies[src] = src.read_text(encoding="utf-8")
        bare = {
            path: re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", text)
            for path, text in bodies.items()
        }
        total = sum(
            len(re.findall(r"Note \[ThrowTo wait-index protocol\]", text))
            for text in bare.values()
        )
        self.assertEqual(total, 1, "Java Note defined exactly once, got %d" % total)
        self.assertIn(
            "Note [ThrowTo wait-index protocol]",
            bare[RTS_SRC / "ghcjvm/rts/ThrowToWaitIndex.java"])
        for path in (
                RTS_SRC / "ghcjvm/rts/ThrowToBlocker.java",
                JAVA_CHECK):
            text = bodies[path] if path in bodies else path.read_text(encoding="utf-8")
            self.assertIn("See Note [ThrowTo wait-index protocol]", text,
                          "missing See Note in " + path.name)

    def test_companion_file_is_lint_clean(self) -> None:
        # The check plus the file defining its protocol Note: the See Note
        # must resolve, and the check itself must carry no other findings.
        findings, _ = lint.lint_roots(
            [JAVA_CHECK, RTS_SRC / "ghcjvm/rts/ThrowToWaitIndex.java"])
        check_findings = [f for f in findings
                          if f.get("path") == str(JAVA_CHECK.relative_to(ROOT))]
        self.assertEqual(check_findings, [],
                         "lint findings on the check: %r" % (check_findings,))

    def test_owned_sources_are_lint_clean(self) -> None:
        # Lane-scoped: the protocol Note this lane pins must be mechanically
        # sound. Other titles (e.g. the pre-existing CostCentre cross-file
        # See Note in HsException, whose definition lives outside this
        # sparse worktree's lint scope) are out of lane.
        findings, _ = lint.lint_roots(list(OWNED_SRC))
        lane_findings = [f for f in findings
                         if f.get("rule") in ("note-dangling", "note-duplicate")
                         and f.get("name") == "ThrowTo wait-index protocol"]
        self.assertEqual(lane_findings, [],
                         "lane note findings on owned sources: %r" % (lane_findings,))


class JavaThrowToBlockerAudit(unittest.TestCase):
    def _assert_green(self, proc, mode: str) -> None:
        errmsg = "Java check failed (%s):\n%s%s" % (
            mode, proc.stdout[-4000:], proc.stderr[-4000:])
        self.assertEqual(proc.returncode, 0, errmsg)
        for leg in LEG_NAMES:
            self.assertIn("ok " + leg, proc.stdout, "missing leg marker: " + leg)
        tally = "throwto-blocker-audit-cases %d" % len(LEG_NAMES)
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
        """The (+) legs span shapes, index paths, cancel, release, and drain."""
        prefixes = {leg.split(":")[0] for leg in POSITIVE_LEGS}
        for required in (
                "pos.haskell-runtime-structured-carries-tag",
                "pos.haskell-runtime-unstructured-shape",
                "pos.message-throwto-shape",
                "pos.blocker-shape",
                "pos.hs-exception-tag-contract",
                "pos.wait-index-fast-slot",
                "pos.wait-index-map-path-two-senders",
                "pos.wait-index-repark-supersedes",
                "pos.blocker-cancel-revoke-wins",
                "pos.blocker-cancel-second-lost",
                "pos.blocker-cancel-stale-lost-newer-kept",
                "pos.sender-release-unparks",
                "pos.death-drain-drops-edge",
                "pos.blocker-null-request-tolerated"):
            self.assertIn(required, prefixes, "positive contract missing: " + required)
        self.assertEqual(len(POSITIVE_LEGS) + len(NEGATIVE_LEGS) + 3, len(LEG_NAMES))

    def test_negative_legs_refuse_closed(self) -> None:
        """The (-) legs pin every fail-closed refusal family."""
        self.assertEqual(len(NEGATIVE_LEGS), 12)
        for required in (
                "neg.message-throwto-null-target",
                "neg.message-throwto-null-sender",
                "neg.message-throwto-null-exception",
                "neg.blocker-null-scheduler",
                "neg.blocker-null-message",
                "neg.wait-index-link-null",
                "neg.wait-index-link-null-sender",
                "neg.wait-index-link-null-blocker",
                "neg.wait-index-unlink-null-silent",
                "neg.wait-index-link-without-park",
                "neg.hs-exception-null-tag",
                "neg.hs-exception-empty-tag"):
            self.assertTrue(any(leg.split(":")[0] == required for leg in NEGATIVE_LEGS),
                            "negative family missing: " + required)


if __name__ == "__main__":
    unittest.main()
