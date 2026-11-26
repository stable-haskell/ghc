#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 19 Slot 1B triad: stale-path repairs plus fold-closure proof.

Two pre-existing defects (noted untouched in the Batch 18 log) are repaired
by this slot's folds:

1. ``check-mstg-canonical-rts`` compiled ``MstgCanonicalRtsCheck`` (which
   reaches ``WayErasure`` via ``UnifiedCliFlags``) without any ``-i`` dir
   carrying ``WayErasure``. Folding the ABI island into ``native-hs/mstg/``
   repairs it: the recipe's existing ``-inative-hs/mstg`` now covers the
   module. Failing-first evidence pre-fix: the closure resolver below
   reported the recipe's ``-i`` set as not containing the island dir that
   carried ``WayErasure.hs``.
2. The package-scanner test pointed at the removed ``plan-model`` scan
   root, so ``scan_directory`` raised ``ValueError`` (fail-closed).
   Failing-first evidence pre-fix: ``test_real_repo_comment_only_ffi_is_pure``
   errored with ``scan root does not exist``. The folded heir is
   ``native-hs/plan/`` (commit ``c99e5db00`` folded 146 ``plan-*`` islands,
   including ``plan-model``, into it), which still documents FFI calls only
   inside Haskell comments and scans ``unchanged-pure``.

Triad layout: regression tests fail on the pre-fix tree and pass now;
positive tests exercise valid general inputs across the repaired paths;
negative tests verify fail-closed refusal on missing roots and
unresolvable modules.
"""
from __future__ import annotations

import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

IMPORT_RE = re.compile(r"^import\s+(?:qualified\s+)?([A-Z][\w.']*)", re.M)
BOOT_TOPS = frozenset(
    {
        "Control",
        "Data",
        "System",
        "Text",
        "Numeric",
        "Foreign",
        "GHC",
        "Prelude",
        # Package-provided (`-package ghc` on the recipe lines; verified
        # against the pinned GHC 9.14 package db exposing
        # Language.Haskell.Syntax.Module.Name).
        "Language",
    }
)


def _recipe_include_dirs(target: str) -> list[list[str]]:
    """Return the ``-i`` dir list of every ``ghc --make`` command in ``target``.

    Flags live on ``\\``-continuation lines, so a command's closure is the
    ``-i`` flags accumulated from its ``PINNED_GHC`` line up to the next
    command start.
    """
    text = (ROOT / "Makefile").read_text(encoding="utf-8")
    m = re.search(rf"^{target}:.*?\n((?:\t.*\n)+)", text, re.M)
    assert m is not None, f"Makefile target missing: {target}"
    groups: list[list[str]] = []
    for line in m.group(1).splitlines():
        if "PINNED_GHC" in line:
            groups.append([])
        if groups:
            groups[-1].extend(re.findall(r"-i([^\s]+)", line))
    return [g for g in groups if g]


def _module_path(dotted: str, inc_dirs: list[str]) -> Path:
    """Resolve a (possibly hierarchical) module against ``-i`` dirs.

    Fail closed with ``LookupError``: mirrors ``ghc --make`` source search
    (dots map to path separators) without naming any retired island.
    """
    rel = Path(*dotted.split(".")).with_suffix(".hs")
    for d in inc_dirs:
        cand = ROOT / d / rel
        if cand.is_file():
            return cand
    raise LookupError(f"unresolvable module {dotted!r} under {inc_dirs}")


def _transitive_imports(entry: Path, inc_dirs: list[str]) -> set[str]:
    """Dotted imports reachable from ``entry`` following in-repo modules."""
    seen: set[str] = set()
    stack = [entry]
    while stack:
        hs = stack.pop()
        for imp in IMPORT_RE.findall(hs.read_text(encoding="utf-8")):
            if imp.split(".")[0] in BOOT_TOPS or imp in seen:
                continue
            seen.add(imp)
            try:
                found = _module_path(imp, inc_dirs)
            except LookupError:
                continue
            stack.append(found)
    return seen


class CanonicalRtsClosureTests(unittest.TestCase):
    def test_regression_recipe_covers_haskell_closure(self) -> None:
        # Failing-first: pre-fix, WayErasure lived outside every -i dir on
        # these recipe lines (and the driver entry additionally reached
        # ghcd/hs-cpp/pkg-cas modules with no -i dir), so this lookup
        # raised LookupError.
        entries = [
            ROOT / "native-hs" / "mstg" / "MstgCanonicalRtsCheck.hs",
            ROOT / "native-hs" / "mstg" / "UnifiedMstgDriverMain.hs",
        ]
        for inc_dirs in _recipe_include_dirs("check-mstg-canonical-rts"):
            for entry in entries:
                missing = []
                for imp in sorted(_transitive_imports(entry, inc_dirs)):
                    try:
                        _module_path(imp, inc_dirs)
                    except LookupError:
                        missing.append(imp)
                with self.subTest(entry=entry.name):
                    self.assertEqual(missing, [])

    def test_positive_way_erasure_lives_under_unified_dir(self) -> None:
        self.assertTrue((ROOT / "native-hs" / "mstg" / "WayErasure.hs").is_file())
        self.assertTrue(
            (ROOT / "native-hs" / "mstg" / "ArtifactAbi.hs").is_file()
        )

    def test_positive_touched_recipes_cover_their_entries(self) -> None:
        for target, main in (
            ("check-artifact-abi", "native-hs/mstg/ArtifactAbiCheck.hs"),
            ("check-declscc-multitarget", "native-hs/declscc/DeclSccMultiTargetCheck.hs"),
        ):
            for inc_dirs in _recipe_include_dirs(target):
                got = _transitive_imports(ROOT / main, inc_dirs) & {
                    "WayErasure",
                    "ArtifactAbi",
                    "AbiReusePlanner",
                }
                self.assertTrue(got, f"{target}: folded ABI modules unreachable")
                for top in sorted(got):
                    with self.subTest(target=target, top=top):
                        _module_path(top, inc_dirs)

    def test_negative_unresolvable_module_refused(self) -> None:
        inc_dirs = _recipe_include_dirs("check-mstg-canonical-rts")[0]
        with self.assertRaises(LookupError):
            _module_path("NoSuchFoldedModuleXYZ", inc_dirs)

    def test_negative_narrowed_closure_refused(self) -> None:
        # Removing the unified dir from the closure must fail closed for a
        # module that only it carries (the pre-fix gap shape).
        inc_dirs = [
            d
            for d in _recipe_include_dirs("check-mstg-canonical-rts")[0]
            if d != "native-hs/mstg"
        ]
        with self.assertRaises(LookupError):
            _module_path("WayErasure", inc_dirs)


class ScannerRootRepairTests(unittest.TestCase):
    def test_regression_scan_roots_exist(self) -> None:
        # Failing-first: pre-fix this found a scan root that no longer
        # exists on disk (scan_directory raises ValueError fail-closed).
        text = (
            ROOT / "tests" / "packages" / "test_package_overlay_and_scanner.py"
        ).read_text(encoding="utf-8")
        roots = re.findall(r'ROOT\s*/\s*"native-hs"\s*/\s*"([\w-]+)"', text)
        self.assertGreater(len(roots), 0)
        for root in roots:
            with self.subTest(root=root):
                self.assertTrue(
                    (ROOT / "native-hs" / root).is_dir(),
                    f"scan root missing: native-hs/{root}",
                )

    def test_positive_folded_plan_scans_pure(self) -> None:
        import sys

        sys.path.insert(0, str(ROOT / "scripts"))
        from package_surface_scanner import scan_directory

        report = scan_directory(ROOT / "native-hs" / "plan")
        self.assertEqual(report["classification"], "unchanged-pure")
        self.assertGreater(report["files_scanned"], 700)

    def test_negative_missing_root_refused(self) -> None:
        import sys

        sys.path.insert(0, str(ROOT / "scripts"))
        from package_surface_scanner import scan_directory

        with self.assertRaises(ValueError):
            scan_directory(ROOT / "native-hs" / "no-such-island-xyz")


if __name__ == "__main__":
    unittest.main()
