# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for Wave-1
``testsuite-pixel`` cluster [252]: valid STG/JSTG modules refused as
``InvalidDocument`` (bad exit code 3) on the entry collection route.

Defect (live ``temurin-jar``/``graal-jar`` rows, ``normal``/``opt``/``O2``
ways): ``ado:ado-optimal``, ``ado:OrPatStrictness``,
``callarity/should_run:StrictLet``, ``cabal:fileStatus`` (plus
``deSugar/should_run:DsStrictLet`` in the same signature bucket) fail
with ``bad exit code (3)`` while every stock way passes. Exit 3 is the
envelope's invalid-document verdict (``ghc-jvm-module-envelope --help``:
``1`` declined/unsupported, ``3`` invalid document), so valid modules
were reported as self-contradictory instead of out-of-scope.

Root cause (``native-hs/plan/ModuleEnvelope.hs``, entry collection
route ``lowerOne``): the producer (``ModuleProduce.assemblePlanned``)
mints plan-less body alternatives for fourteen STM families and the
router (``isRefBinding``) sends them down the REF lane, but the entry
lowering chain carried no arm for any of them -- unlike the helper
library lane (``helperLowerOrdinary``/``libraryLower``), which lowers
all fourteen. Every such binding fell through to the catch-all, which
reported ``InvalidDocument`` (exit 3). The same catch-all (and its
library mirror) also reported ``InvalidDocument`` for a plan-less
entry with no alternative at all, or whose alternative no lane probe
claims -- again a coverage gap, not a contradiction.

Fix (general, zero per-test special-casing): mirror the fourteen STM
lowering arms into the entry chain (same shared lowerings, same
``contradicts its source shape`` failure verdicts as the library
lane), and reclassify both catch-alls to ``UnsupportedShape`` (exit 1,
``outside the producer scope``). Covered bindings whose lowering fails
stay invalid documents; uncovered-but-valid documents decline. The
assembly re-derivation (``ModuleRefTailJoin.refAdaptEntry``) keeps its
contradiction verdicts: there the pair bridge already proved the
shape. See Note [W154 entry STM coverage] in
``native-hs/plan/ModuleEnvelope.hs``.

Scope (INV-TEST-001..003): only ``native-hs/plan/ModuleEnvelope.hs``
(the fourteen arms, the two catch-alls, the Note) plus this file
change. No upstream ``.T`` file, golden, threshold, or normalizer is
touched; no test name is matched anywhere in the seam (INV-QUAL-006
leg below pins that).

* regression: the pre-change revision (pinned below, loaded via
  ``git show``) carries no entry-chain arm for any of the fourteen
  producer-minted STM shapes and reports the catch-all as
  ``InvalidDocument``; the current tree carries all fourteen arms
  and declines at the catch-all;
* positive (``+``): every mirrored arm lowers through the shared
  lowering with the preserved contradiction verdict on lowering
  failure; genuine contradiction verdicts elsewhere (admission
  duplicates, ambiguous/pair selection, call-result/import
  disagreement, assembly re-derivation) are untouched; the W154 Note
  is defined exactly once with all references resolving;
* negative (``-``): unknown shapes decline (``UnsupportedShape``,
  never ``InvalidDocument``) on both routes; the old contradiction
  spellings are gone from both catch-alls; no cluster test name
  appears in the seam; the slice touches only owned paths.

Execution note: all structural legs are in-process source checks
(milliseconds). The Haskell legs run the repo's own
``module-envelope-check`` binary when this worktree has built it and
skip otherwise (sparse worktrees carry no ``.build`` binaries).
"""

from __future__ import annotations

import importlib.util as _ilu
import os
import subprocess
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
ENVELOPE = REPO / "native-hs" / "plan" / "ModuleEnvelope.hs"
PRODUCE = REPO / "native-hs" / "plan" / "ModuleProduce.hs"
CHECK_BIN = REPO / ".build" / "native-cli" / "bin" / "module-envelope-check"

# Pre-change sources: the commit this slice was cut from. The
# regression legs load the envelope from this revision (via ``git
# show``, no checkout) and assert the exact failing-first shape; the
# current tree must carry the mirrored arms and the decline.
_PRE_CHANGE_COMMIT = "df51062e32e93b9371b50a5e08e43437018bdc82"

NOTE_TITLE = "W154 entry STM coverage"

# The fourteen producer-minted STM families: every one is routed down
# the REF lane (``isRefBinding``) and minted a plan-less alternative
# (``assemblePlanned``), so the entry chain must carry a lowering arm
# for each -- exactly as the library lane already does. Names are
# producer vocabulary (shape probes), never test names.
STM_SHAPES = (
    "stmWriteSeqShape",
    "stmWriteValueShape",
    "entrySeqWorkerShape",
    "stmRaiseCafShape",
    "stmRetryShape",
    "catchRetryAppShape",
    "satNestShape",
    "catchStmAppShape",
    "entrySeqShape",
    "bypassBranchShape",
    "bypassShape",
    "forwardShape",
    "literalShape",
)

# ``isDirectCatchStm`` is a predicate, not a ``*Shape`` spelling, but
# it is the same class: producer-minted, router-routed, lowering-owned.
STM_EXTRA_PROBES = ("isDirectCatchStm",)

# Shared lowerings each mirrored arm must ride (library lane and entry
# lane alike -- one implementation, two call sites).
STM_LOWERINGS = (
    "lowerStmWriteTailMethod",
    "lowerStmWriteValueMethod",
    "lowerStmEntrySeqWorkerMethod",
    "lowerStmRaiseCafMethod",
    "lowerStmRetryMethod",
    "lowerCatchRetryAppMethod",
    "lowerCatchStmDirectMethod",
    "lowerCatchStmSatNestMethod",
    "lowerCatchStmSatMethod",
    "lowerSatTailMethod",
    "lowerStmEntrySeqMethods",
    "lowerBypassBranchMethods",
    "lowerStmEntrySeqBypassMethods",
    "lowerStmEntrySeqForwardMethods",
    "lowerStmEntrySeqLiteralMethods",
)

# Cluster row identities. Test data only: the seam must never match on
# these (INV-QUAL-006 leg pins the absence).
CLUSTER_NAMES = (
    "ado-optimal",
    "OrPatStrictness",
    "StrictLet",
    "DsStrictLet",
    "fileStatus",
)

# Entry-chain guard prefix: the collection ``lowerOne`` plan-less arms
# (``(_, _, Nothing, _) | Just <alt> <- lookupAlt ident, <probe>``).
# The library lane uses ``| [<alt>] <- [...]`` and the ordinary
# fallback uses ``Nothing |``, so this prefix is unambiguous.
_ENTRY_GUARD = "(_, _, Nothing, _) | Just "


def _read_text_at_commit(commit, relpath):
    proc = subprocess.run(
        ["git", "show", "%s:%s" % (commit, relpath)],
        capture_output=True, cwd=str(REPO))
    if proc.returncode != 0:
        raise unittest.SkipTest("git show unavailable: %s" % proc.stderr[:200])
    return proc.stdout.decode("utf-8")


def _entry_guard_probes(text):
    """Probe names carried by entry-chain plan-less guards."""
    probes = set()
    for line in text.splitlines():
        stripped = line.strip()
        if not stripped.startswith(_ENTRY_GUARD.strip()):
            continue
        if "lookupAlt ident, " not in stripped:
            continue
        probe = stripped.split("lookupAlt ident, ", 1)[1]
        probe = probe.split(" doc ident")[0].strip()
        if probe:
            probes.add(probe)
    return probes


def _load_quality_lint():
    spec = _ilu.spec_from_file_location(
        "w154_quality_lint", str(REPO / "scripts" / "lint_ghc_quality.py"))
    mod = _ilu.module_from_spec(spec)
    sys.modules["w154_quality_lint"] = mod
    spec.loader.exec_module(mod)
    return mod


class W154RegressionTest(unittest.TestCase):
    """Regression: the entry chain dropped producer-minted shapes."""

    @classmethod
    def setUpClass(cls):
        cls.current = ENVELOPE.read_text(encoding="utf-8")
        cls.produce = PRODUCE.read_text(encoding="utf-8")

    def test_regression_stm_arms_missing_before_fix(self):
        old = _read_text_at_commit(
            _PRE_CHANGE_COMMIT, "native-hs/plan/ModuleEnvelope.hs")
        old_probes = _entry_guard_probes(old)
        for shape in STM_SHAPES + STM_EXTRA_PROBES:
            self.assertIn(
                shape, old,
                "pre-change tree must route %s (router/producer)" % shape)
            self.assertNotIn(
                shape, old_probes,
                "pre-change entry chain must lack %s" % shape)

    def test_regression_catchall_contradicted_before_fix(self):
        old = _read_text_at_commit(
            _PRE_CHANGE_COMMIT, "native-hs/plan/ModuleEnvelope.hs")
        self.assertIn(
            "collection plan-less entry without a body alternative", old)
        self.assertIn(
            "collection REF alternative disagrees with the AST probe", old)
        self.assertIn(
            "library plan-less entry without a body alternative", old)
        self.assertIn(
            "library REF alternative disagrees with the AST probe", old)

    def test_regression_stm_arms_present_after_fix(self):
        probes = _entry_guard_probes(self.current)
        for shape in STM_SHAPES + STM_EXTRA_PROBES:
            self.assertIn(
                shape, probes,
                "entry chain must lower %s after fix" % shape)

    def test_regression_catchall_declines_after_fix(self):
        self.assertIn(
            "collection plan-less entry is outside the producer scope",
            self.current)
        self.assertIn(
            "collection REF alternative is outside the producer scope",
            self.current)
        self.assertIn(
            "library plan-less entry is outside the producer scope",
            self.current)
        self.assertIn(
            "library REF alternative is outside the producer scope",
            self.current)

    def test_regression_producer_router_cover_stm_shapes(self):
        # The mirrored probes are producer vocabulary: the producer
        # mints alternatives for them and the router sends them down
        # the REF lane, so the entry chain must carry them.
        for shape in STM_SHAPES:
            self.assertIn(shape, self.produce)
        self.assertIn("STM application dispatch is outside the producer scope",
                      self.produce)


class W154PositiveTest(unittest.TestCase):
    """Positive (+): the mirrored lanes and the kept verdicts."""

    @classmethod
    def setUpClass(cls):
        cls.current = ENVELOPE.read_text(encoding="utf-8")

    def test_positive_shared_lowerings_ride_entry_chain(self):
        for lowering in STM_LOWERINGS:
            self.assertIn(
                lowering, self.current,
                "entry chain must ride shared lowering %s" % lowering)
        # The sat-nest join/child/handler checks ride along, as on the
        # library lane.
        for check in ("checkStmSatNestJoin",
                      "lowerNestedPrivateChildMethod",
                      "checkNestedPrivateChildJoin",
                      "lowerNestedPrivateHandlerMethods",
                      "checkNestedPrivateHandlerJoin",
                      "checkStmEntrySeqBypassBranchJoin",
                      "checkStmEntrySeqBypassJoin",
                      "checkStmEntrySeqForwardJoin",
                      "checkStmEntrySeqLiteralJoin"):
            self.assertIn(check, self.current)

    def test_positive_lowering_failure_stays_contradiction(self):
        for fragment in ("collection STM write-seq contradicts its source shape",
                         "collection STM write-value contradicts its source shape",
                         "collection STM entry-seq worker contradicts its source shape",
                         "collection STM raise-CAF contradicts its source shape",
                         "collection STM retry contradicts its source shape",
                         "collection STM catchRetry# contradicts its source shape",
                         "collection STM catchSTM# contradicts its source shape",
                         "collection STM nested-sat contradicts its source shape",
                         "collection STM catchSTM# sat contradicts its source shape",
                         "collection STM retry-bypass branch contradicts its source shape",
                         "collection STM retry-bypass entry contradicts its source shape",
                         "collection STM int-forward wrapper contradicts its source shape",
                         "collection STM literal worker contradicts its source shape",
                         "collection STM entry-seq contradicts its source shape"):
            self.assertIn(fragment, self.current)

    def test_positive_genuine_contradictions_untouched(self):
        # Admission duplicates, ambiguous/pair selection, the import
        # call-result gate, and assembly re-derivation keep reporting
        # invalid documents: only uncovered-but-valid shapes decline.
        for fragment in (
                "envelope admission refuses the top-level inventory",
                "envelope selection is ambiguous across lanes",
                "envelope selection lowering refused",
                "envelope call result disagrees with the external declaration",
                "collection pair binding without exactly one pair entry",
                "collection REF entry does not engage",
                "library REF entry does not engage"):
            self.assertIn(fragment, self.current)

    def test_positive_assembly_rederivation_keeps_contradictions(self):
        # The assembly re-derivation arbiter is untouched: there the
        # pair bridge already proved the shape, so disagreement still
        # contradicts the assembly inputs.
        join = (REPO / "native-hs" / "plan" / "ModuleRefTailJoin.hs"
                ).read_text(encoding="utf-8")
        for fragment in ("assembly REF alternative disagrees with the AST probe",
                         "assembly REF entry does not engage"):
            self.assertIn(fragment, join)

    def test_positive_note_defined_once_and_resolved(self):
        lint = _load_quality_lint()
        definitions, references = lint.scan_notes(ENVELOPE, ENVELOPE.name, ".hs")
        defined = [d for d in definitions if d["title"] == NOTE_TITLE]
        self.assertEqual(
            len(defined), 1,
            "Note [%s] must be defined exactly once" % NOTE_TITLE)
        hits = [r for r in references if r["title"] == NOTE_TITLE]
        self.assertGreaterEqual(
            len(hits), 3,
            "entry arms and both catch-alls must See the Note")
        # Cross-file Notes (e.g. PlanModel's) resolve through the
        # repo-wide hygiene scope, not this file; pin only the W154
        # reference set.
        for ref in hits:
            self.assertEqual(ref["title"], NOTE_TITLE)

    def test_positive_envelope_check_binary(self):
        if not CHECK_BIN.is_file() or not os.access(str(CHECK_BIN), os.X_OK):
            self.skipTest("module-envelope-check not built in this worktree")
        proc = subprocess.run(
            [str(CHECK_BIN)], capture_output=True, text=True,
            timeout=600, cwd="/tmp")
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])


class W154NegativeTest(unittest.TestCase):
    """Negative (-): unknown shapes decline; scope stays tight."""

    @classmethod
    def setUpClass(cls):
        cls.current = ENVELOPE.read_text(encoding="utf-8")

    def test_negative_catchalls_decline_not_contradict(self):
        self.assertNotIn(
            "collection plan-less entry without a body alternative",
            self.current)
        self.assertNotIn(
            "collection REF alternative disagrees with the AST probe",
            self.current)
        self.assertNotIn(
            "library plan-less entry without a body alternative",
            self.current)
        self.assertNotIn(
            "library REF alternative disagrees with the AST probe",
            self.current)
        for fragment in ("collection plan-less entry is outside the producer scope",
                         "collection REF alternative is outside the producer scope",
                         "library plan-less entry is outside the producer scope",
                         "library REF alternative is outside the producer scope"):
            self.assertIn(fragment, self.current)

    def test_negative_no_per_test_special_casing(self):
        # INV-QUAL-006: the fix is shared lane coverage, never a
        # per-test carve-out -- cluster names stay out of the seam.
        for path in (ENVELOPE, PRODUCE):
            text = path.read_text(encoding="utf-8")
            for name in CLUSTER_NAMES:
                self.assertNotIn(
                    name, text,
                    "%s must not match on %s" % (path.name, name))

    def test_negative_slice_touches_only_owned_paths(self):
        proc = subprocess.run(
            ["git", "status", "--short"], capture_output=True, text=True,
            cwd=str(REPO))
        touched = [line[3:].strip().split(" -> ")[-1]
                   for line in proc.stdout.splitlines() if line.strip()]
        allowed_prefixes = ("native-hs/plan/", "native-hs/declscc/",
                            "tests/foundation/test_pixel_w154_exit3_plan_triad.py")
        for path in touched:
            self.assertTrue(
                path.startswith(allowed_prefixes), "unowned path: %s" % path)

    def test_negative_no_upstream_test_edits(self):
        proc = subprocess.run(
            ["git", "status", "--short"], capture_output=True, text=True,
            cwd=str(REPO))
        for line in proc.stdout.splitlines():
            path = line[3:].strip().split(" -> ")[-1]
            self.assertFalse(path.endswith(".T"),
                             "upstream test file touched: %s" % path)
            self.assertFalse("/testsuite/" in path,
                             "upstream testsuite touched: %s" % path)


if __name__ == "__main__":
    unittest.main()
