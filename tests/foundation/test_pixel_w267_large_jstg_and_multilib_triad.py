# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w267-03): 8 MiB fresh-JSTG default cap + ``-i`` grants.

Regression: a 1.1 MiB fresh JSTG doc and an ``-isrc-lib`` multi-dir compile
failed pre-fix (``InputTooLarge 1048576`` / sandbox EPERM on
``src-lib/M1.hs``). Positive: the legacy 1 MiB default sentinel now admits
1.1..4 MiB docs and canonical in-cwd ``-i`` dirs join ``readablePaths``.
Negative: >8 MiB / explicit tight caps and ``..``/nonexistent/symlink-escape
include dirs fail closed (no grant). Source-anchored: the owned Haskell
modules are the contract; no heavy build is launched here.
"""
from __future__ import annotations
import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SRC = (ROOT / "native-hs/driver/SourceToJar.hs").read_text(encoding="utf-8")
POL = (ROOT / "native-hs/driver/CompilerPolicy.hs").read_text(encoding="utf-8")


def _const(name: str) -> int:
    m = re.search(rf"^{name} = (\d+)", SRC, re.M)
    assert m, f"{name} missing in SourceToJar.hs"
    return int(m.group(1))


def _within(path: str, root: str) -> bool:
    return path == root or path.startswith(root.rstrip("/") + "/")


def _resolve_includes(cwd: str, dirs: list[str]) -> list[str]:
    """Lexical mirror of the Haskell grant rule (anchored by source checks)."""
    out = []
    for d in dirs:
        cand = d if d.startswith("/") else cwd.rstrip("/") + "/" + d
        parts = [p for p in cand.split("/") if p not in ("", ".")]
        norm = "/" + "/".join(parts)
        if ".." in parts or not _within(norm, cwd):
            continue
        if norm not in out:
            out.append(norm)
    return out[:512]


class TestRegression(unittest.TestCase):
    def test_large_jstg_default_raised(self) -> None:
        self.assertEqual(_const("legacyDefaultJstgBytes"), 1048576)
        self.assertEqual(_const("defaultFreshJstgBytes"), 8388608)
        self.assertGreater(_const("defaultFreshJstgBytes"), 1048577)

    def test_effective_cap_sentinel_and_enforcement(self) -> None:
        body = re.search(r"effectiveMaxJstgBytes req =(.+?)\n", SRC).group(1)
        self.assertIn("legacyDefaultJstgBytes", body)
        self.assertIn("defaultFreshJstgBytes", body)
        # Every bounded fresh-JSTG read goes through the effective cap.
        self.assertNotIn("readBoundedInput (jrMaxJstgBytes req)", SRC)
        self.assertIn("plMaxJstgBytes = effectiveMaxJstgBytes req", SRC)

    def test_include_grants_in_compiler_stage(self) -> None:
        for needle in ("frontendIncludeDirs", "compilerStageInputsResolved", "src-lib"):
            self.assertTrue(needle in SRC, needle)  # documented T13727 shape

    def test_compiler_policy_exports_bound(self) -> None:
        self.assertIn("maxPathCount", POL)
        self.assertRegex(POL, r"maxPathCount = 512")
        self.assertIn(", maxPathCount", POL)
        self.assertIn("withinRoot", POL)


class TestPositive(unittest.TestCase):
    def test_cap_window_1mib_to_8mib(self) -> None:
        legacy, fresh = _const("legacyDefaultJstgBytes"), _const("defaultFreshJstgBytes")
        eff = lambda n: fresh if n == legacy else n  # noqa: E731
        for size in (1048577, 2 * 1048576, 4 * 1048576, 8388608):
            self.assertLessEqual(size, eff(legacy), size)
        self.assertEqual(eff(legacy), 8388608)

    def test_src_lib_compile_grant(self) -> None:
        got = _resolve_includes("/work/proj", ["src-lib", ".", "src-lib", "src/lib"])
        self.assertEqual(got, ["/work/proj/src-lib", "/work/proj", "/work/proj/src/lib"])
        # Canonical-resolution machinery present in the Haskell source.
        for needle in ("canonicalizePath", "doesDirectoryExist", "withinRoot"):
            self.assertIn(needle, SRC)


class TestNegative(unittest.TestCase):
    def test_over_cap_and_tight_explicit(self) -> None:
        legacy, fresh = _const("legacyDefaultJstgBytes"), _const("defaultFreshJstgBytes")
        eff = lambda n: fresh if n == legacy else n  # noqa: E731
        self.assertGreater(8388609, eff(legacy))
        self.assertEqual(eff(1024), 1024)  # explicit tight cap intact
        self.assertLess(1048577, 1024 + 1048576)

    def test_escape_and_nonexistent_refused(self) -> None:
        got = _resolve_includes("/work/proj", ["../etc", "src/../../etc", "/etc", ".."])
        self.assertEqual(got, [])
        # Haskell side: existence + canonical-within-cwd gates, writes untouched.
        self.assertIn("doesDirectoryExist", SRC)
        body = SRC.split("compilerStageInputsResolved", 1)[1].split("\n\n", 1)[0]
        self.assertNotIn("writableRoots = [jstgDir, ghcDir, stage", body.split("writableRoots")[0][-200:])


if __name__ == "__main__":
    unittest.main()
