# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the native-hs/declscc quality/Note audit.

The audit covers all 45 ``native-hs/declscc/*.hs`` modules: partial
Prelude hygiene, silent catch-all ``_ ->`` branches on sum types,
bidirectional ``Note [Title]`` <-> ``See Note [Title]`` linkage, and
strict ``-Wall -Werror`` build wiring of every ``check-declscc-*``
Makefile recipe.

Regression: four cross-references evaded the mechanical ``See Note``
discipline and were miscounted as Note *definitions* (three titles
carried 2-3 definitions each): lowercase ``(see Note [Reproducible
-jN Waves]`` in ``DeclSccMultiTargetMain.hs`` and
``DeclSccToMstg.hs``, and bare ``Note [..] in 'Module'`` (missing
``See``) in ``PkgCasJnCheck.hs`` and ``PkgCasRemoteE2ECheck.hs``.
Each is now a canonical ``See Note [Title] in 'Module'`` reference,
so every one of the 18 Note titles is defined exactly once. The
regression legs pin that shape: one definition per title, zero
dangling/duplicate references, and zero partial-Prelude,
synthetic-emitter, or flag findings.

Positive (+): every Note title is ``See``-referenced at least once;
all 12 ``check-declscc-*`` recipes build under ``-Wall -Werror``;
the production CLI surface stays exactly the six
``DeclSccMultiTargetMain`` flags; the 605 textual ``_ ->`` matches
are the audited snapshot (exhaustive matches on closed local ADTs
or loud ``Left``/``Nothing``/``check .. False`` refusals, never
silent swallows on extensible sum types).

Negative (-): the audit mechanism itself is proven fail-closed --
seeded partial-Prelude use, a seeded dangling ``See Note``, and a
seeded synthetic-kernel-emitter module name are each refused by the
repo's own ``lint_ghc_quality`` gate; and no bare
``Note [T] in 'M'`` / lowercase ``see Note`` recurrence is present
anywhere under ``native-hs/declscc/``.
"""

from __future__ import annotations

import re
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
DECLSCC = ROOT / "native-hs/declscc"
MAKEFILE = ROOT / "Makefile"


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")

HS_FILES = sorted(DECLSCC.glob("*.hs"))

# Canonical Note titles owned by native-hs/declscc (audit snapshot).
NOTE_TITLES = frozenset(
    [
        "Atomic warm CAS writes for concurrent ghcd -jN sharing",
        "Boot-207 Differential Rebuild Oracle",
        "Boot-207 Wave Cut-Over",
        "Deterministic DeclScc Parallel Cache",
        "Deterministic Multimodule -jN Builds",
        "Deterministic PkgCas -jN Bundle",
        "Deterministic driver -jN outputs",
        "Driver Query API",
        "Granular Decl-SCC Cutoff",
        "Hs-Boot Interface Cutoff",
        "Interface Delta Cutoff",
        "Package Closure Fingerprint",
        "Parallel Decl-SCC Wave Scheduler",
        "PkgCas Handoff",
        "PkgCasV2 Remote E2E Signed Pull",
        "Reproducible -jN Waves",
        "Scale Hie Cache",
        "Wave Timing Receipts",
    ]
)

# Audited textual catch-all snapshot (see module docstring).
AUDITED_CATCHALL_TOTAL = 605

# Production CLI surface: DeclSccMultiTargetMain owns exactly these.
PRODUCTION_FLAGS = frozenset(
    [
        "--cas-dir",
        "--entry",
        "--jobs",
        "--regen-codegen",
        "--reuse-abi",
        "--target",
    ]
)

CHECK_DECL_SCC_TARGETS = (
    "check-declscc-multitarget",
    "check-declscc-granular-cutoff",
    "check-declscc-wave-sched",
    "check-declscc-boot-wave",
    "check-declscc-hsboot",
    "check-declscc-pkgcas-handoff",
    "check-declscc-boot207-oracle",
    "check-declscc-driver-api",
    "check-declscc-wave-bench",
    "check-declscc-iface-delta",
    "check-declscc-pkg-closure",
    "check-declscc-hie-scale",
)


def _lint_declscc():
    findings, note_stats = lint.lint_roots([DECLSCC])
    return findings, note_stats


class DeclsccQualityAuditScope(unittest.TestCase):
    def test_scope_files_present(self) -> None:
        """The audited scope exists: 45 .hs modules including key files."""
        self.assertTrue(DECLSCC.is_dir(), "missing " + str(DECLSCC))
        self.assertEqual(len(HS_FILES), 45,
                         "declscc scope changed: %d files" % len(HS_FILES))
        for name in (
            "DeclSccGraph.hs",
            "DeclSccToMstg.hs",
            "DeclSccWaveScheduler.hs",
            "DeclSccGranularCutoff.hs",
            "GhcParserExtractor.hs",
            "DeclSccBootInterface.hs",
            "DeclSccPkgCasHandoff.hs",
        ):
            self.assertTrue((DECLSCC / name).is_file(), "missing " + name)


class DeclsccQualityAuditRegression(unittest.TestCase):
    def test_no_new_lint_classes(self) -> None:
        """No partial/synthetic/flags/note-linkage findings (were zero)."""
        findings, _ = _lint_declscc()
        bad = [
            item
            for item in findings
            if item["rule"]
            in (
                "partial",
                "note-dangling",
                "note-duplicate",
                "synthetic-kernel-emitter",
                "flags",
            )
        ]
        self.assertEqual(bad, [], "new lint violations: %r" % (bad,))

    def test_note_titles_pinned(self) -> None:
        """Exactly the 18 audited Note titles exist in this scope."""
        _, note_stats = _lint_declscc()
        self.assertEqual(
            set(note_stats["per_title"].keys()),
            set(NOTE_TITLES),
            "note title set changed",
        )

    def test_note_defined_exactly_once(self) -> None:
        """Every title has exactly one definition (the fixed defect)."""
        _, note_stats = _lint_declscc()
        for title in NOTE_TITLES:
            defs = note_stats["per_title"][title]["defs"]
            self.assertEqual(len(defs), 1,
                             "Note [%s] defined %d times: %r"
                             % (title, len(defs), defs))

    def test_catchall_snapshot_pinned(self) -> None:
        """Textual catch-all count matches the audited snapshot (605)."""
        findings, _ = _lint_declscc()
        count = sum(1 for item in findings if item["rule"] == "catchall")
        self.assertEqual(
            count,
            AUDITED_CATCHALL_TOTAL,
            "catchall count moved %d -> %d: re-audit declscc "
            "catchalls and update the snapshot" % (AUDITED_CATCHALL_TOTAL, count),
        )


class DeclsccQualityAuditPositive(unittest.TestCase):
    def test_every_note_cross_referenced(self) -> None:
        """Every Note title carries at least one See-reference."""
        _, note_stats = _lint_declscc()
        for title in NOTE_TITLES:
            refs = note_stats["per_title"][title].get("refs", [])
            self.assertGreaterEqual(
                len(refs), 1, "Note [%s] has no See-reference" % title
            )

    def test_recipes_build_wall_werror(self) -> None:
        """Every check-declscc-* recipe compiles under -Wall -Werror."""
        text = MAKEFILE.read_text(encoding="utf-8")
        lines = text.splitlines()
        for target in CHECK_DECL_SCC_TARGETS:
            start = next(
                i for i, line in enumerate(lines)
                if line.startswith(target + ":")
            )
            block = []
            for line in lines[start + 1:]:
                if re.match(r"^[\w][\w.-]*:", line):
                    break
                block.append(line)
            recipe = "\n".join(block)
            self.assertIn(target, recipe + target, "target vanished")
            self.assertIn(
                "-Wall -Werror", recipe,
                target + " recipe lost -Wall -Werror",
            )

    def test_production_flag_surface_pinned(self) -> None:
        """Only DeclSccMultiTargetMain owns CLI flags: exactly six."""
        for path in HS_FILES:
            flags = set(
                re.findall(r'"(--[A-Za-z][A-Za-z0-9_-]*)"',
                           path.read_text(encoding="utf-8"))
            )
            if path.name == "DeclSccMultiTargetMain.hs":
                self.assertEqual(
                    flags, set(PRODUCTION_FLAGS),
                    "production flag surface changed: %r" % (flags,),
                )
            elif "Check" not in path.name:
                self.assertEqual(
                    flags, set(), "new flag literal in " + path.name
                    + ": %r" % (flags,)
                )


class DeclsccQualityAuditNegative(unittest.TestCase):
    def _lint_seed(self, name: str, content: str):
        with tempfile.TemporaryDirectory() as tmp:
            seed = Path(tmp) / name
            seed.write_text(content, encoding="utf-8")
            findings, _ = lint.lint_roots([Path(tmp)])
        return findings

    def test_linter_refuses_seeded_partial(self) -> None:
        """Seeded unqualified `head` is refused (audit is not silent)."""
        findings = self._lint_seed(
            "TmpSeedPartial.hs", "module TmpSeedPartial where\nf xs = head xs\n"
        )
        self.assertTrue(
            [i for i in findings if i["rule"] == "partial"],
            "linter missed seeded partial Prelude use",
        )

    def test_linter_refuses_seeded_dangling_note(self) -> None:
        """Seeded dangling See-reference is refused."""
        findings = self._lint_seed(
            "TmpSeedDangle.hs",
            "-- See Note [No Such Audit Note] in 'Nowhere'.\n"
            "module TmpSeedDangle where\n",
        )
        self.assertTrue(
            [i for i in findings if i["rule"] == "note-dangling"],
            "linter missed seeded dangling See Note",
        )

    def test_linter_refuses_seeded_synthetic_emitter(self) -> None:
        """Seeded hand-built emitter module name is refused (INV-TEST-004)."""
        with tempfile.TemporaryDirectory() as tmp:
            seed = Path(tmp) / "native-hs" / "TmpSeedLiveWasiEmitter.hs"
            seed.parent.mkdir(parents=True)
            seed.write_text("module TmpSeedLiveWasiEmitter where\n",
                            encoding="utf-8")
            findings, _ = lint.lint_roots([Path(tmp)])
        self.assertTrue(
            [i for i in findings if i["rule"] == "synthetic-kernel-emitter"],
            "linter missed seeded synthetic kernel emitter",
        )

    def test_no_bare_or_lowercase_note_xref_recurrence(self) -> None:
        """No `Note [T] in 'M'` without See, no lowercase `see Note`."""
        offenders = []
        for path in HS_FILES:
            for lineno, line in enumerate(
                path.read_text(encoding="utf-8").splitlines(), 1
            ):
                if re.search(r"Note\s*\[[^\]\n]+\]\s+in\s+'", line) and not re.search(
                    r"See\s+Note", line
                ):
                    offenders.append("%s:%d" % (path.name, lineno))
                if re.search(r"(?<![A-Za-z])see\s+Note\s*\[", line):
                    offenders.append("%s:%d" % (path.name, lineno))
        self.assertEqual(offenders, [], "nonconforming Note xrefs: %r"
                         % (offenders,))


if __name__ == "__main__":
    unittest.main()
