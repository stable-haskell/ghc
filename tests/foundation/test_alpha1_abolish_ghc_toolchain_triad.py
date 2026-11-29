#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Alpha.1 abolish-ghc-toolchain triad: declarative platform-toolchain plan.

Covers ``scripts/alpha1_toolchain_plan.py``,
``native-hs/driver/toolchain/PlatformToolchain.hs``,
``patches/stable-ghc-alpha1/abolish-system-cxx-std-lib-ghc-toolchain.patch``
and ``docs/architecture/ALPHA1-ABOLISH-GHC-TOOLCHAIN.md``.

INV-QUAL-007 triad mapping (all legs in this module):

* regression: a pre-fix configure fragment carrying the fake
  ``system-cxx-std-lib`` unit and a legacy ``ghc-toolchain`` configure
  dependency is detected by ``contains_legacy`` (the pre-fix check fails);
  post-fix, every emitted settings text and ``check_repo`` stay abolished,
  and the upstream patch removes exactly the marker lines and adds the
  declarative replacements.
* positive (+): all seven declarative cross targets resolve, validate
  against the settings schema invariants (Note [Settings schema
  invariants]), and survive an emit/parse round-trip; the Haskell mirror
  covers the same seven triples; a live ``ghc --info`` differential leg
  (skipped when no ``ghc`` is installed) asserts the oracle carries no
  legacy unit either.
* negative (-): unknown arch/OS triples, conflicting C++ runtime
  injection, empty ``cc``/``ld``/``ar`` paths, malformed settings text,
  and out-of-vocabulary link words all fail closed deterministically via
  ``ToolchainError`` (never a probe, never a default, never a crash).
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
sys.path.insert(0, str(ROOT / "scripts"))

import alpha1_toolchain_plan as plan

SEVEN = (
    "aarch64-darwin",
    "x86_64-darwin",
    "aarch64-linux",
    "x86_64-linux",
    "armv6-linux-gnueabihf",
    "s390x-linux-gnu",
    "ppc64-linux-gnu",
)

# Representative pre-fix configure fragment: the fake unit plus a legacy
# configure-time prober dependency.  This is what the pre-fix check must
# flag and what the post-fix tree must never emit.
PREFIX_CONFIGURE_FRAGMENT = """\
configure: probing C++ standard library
run: ghc-toolchain --info
registerFakeUnit "system-cxx-std-lib"
linkSettings pkg = "system-cxx-std-lib" : depUnits pkg
"""

PATCH_REL = Path(
    "patches/stable-ghc-alpha1/abolish-system-cxx-std-lib-ghc-toolchain.patch"
)


def parse_patch_segments(text: str):
    """Split a unified diff into (path, kind, hunks) segments.

    Returns a list of ``(path, deleted, [(old_start, old_lines)])`` where
    ``old_lines`` are the minus/context body lines with their prefix
    stripped.  Pure structural parse; raises ``AssertionError`` on any
    malformed header or line-count mismatch.
    """
    segments: list = []
    current = None
    hunks = None
    for line in text.splitlines():
        if line.startswith("diff --git "):
            parts = line.split(" ")
            path = parts[2][2:]
            current = [path, False, []]
            segments.append(current)
            hunks = current[2]
        elif line.startswith("deleted file mode"):
            current[1] = True
        elif line.startswith("@@ "):
            match = re.match(r"@@ -(\d+),?(\d*) \+(\d+),?(\d*) @@", line)
            assert match, f"malformed hunk header: {line!r}"
            old_start = int(match.group(1))
            old_count = int(match.group(2) or "1")
            new_count = int(match.group(4) or "1")
            hunks.append([old_start, old_count, new_count, []])
        elif current is not None and hunks and not line.startswith(("---", "+++", "diff ")):
            if line.startswith((" ", "-", "+")) or line == "":
                body = line[1:] if line[:1] in (" ", "-", "+") else ""
                hunks[-1][3].append((line[:1] if line else " ", body))
    for path, deleted, file_hunks in segments:
        for old_start, old_count, new_count, body in file_hunks:
            old_side = [b for mark, b in body if mark in (" ", "-")]
            new_side = [b for mark, b in body if mark in (" ", "+")]
            assert len(old_side) == old_count, (
                f"{path}: hunk @{old_start} old count {len(old_side)} != {old_count}"
            )
            assert len(new_side) == new_count, (
                f"{path}: hunk @{old_start} new count {len(new_side)} != {new_count}"
            )
    return segments


class RegressionLegacyAbolished(unittest.TestCase):
    def test_prefix_fragment_detected(self):
        """Pre-fix text carrying either marker fails the legacy check."""
        self.assertTrue(plan.contains_legacy(PREFIX_CONFIGURE_FRAGMENT))
        self.assertIn("system-cxx-std-lib", PREFIX_CONFIGURE_FRAGMENT)
        self.assertIn("ghc-toolchain", PREFIX_CONFIGURE_FRAGMENT)

    def test_post_fix_emission_clean_all_targets(self):
        """Post-fix emitted settings stay abolished on every target."""
        for triple in SEVEN:
            text = plan.emit_settings_text(plan.resolve(triple))
            self.assertFalse(
                plan.contains_legacy(text), f"legacy marker emitted for {triple}"
            )

    def test_check_repo_clean(self):
        self.assertEqual(plan.check_repo(ROOT), [])

    def test_patch_direction(self):
        """Removed lines carry the markers; added lines carry the fix."""
        text = (ROOT / PATCH_REL).read_text(encoding="utf-8")
        segments = parse_patch_segments(text)
        self.assertEqual(len(segments), 4)
        removed = [
            b
            for _, _, file_hunks in segments
            for _, _, _, body in file_hunks
            for mark, b in body
            if mark == "-"
        ]
        added = [
            b
            for _, _, file_hunks in segments
            for _, _, _, body in file_hunks
            for mark, b in body
            if mark == "+"
        ]
        self.assertTrue(
            any("system-cxx-std-lib" in line for line in removed),
            "patch must remove the fake unit",
        )
        self.assertTrue(
            any("ghc-toolchain" in line or "probe" in line.lower() for line in removed),
            "patch must remove prober references",
        )
        self.assertFalse(
            any(
                "system-cxx-std-lib" in line or "ghc-toolchain" in line
                for line in added
            ),
            "patch must not add legacy markers",
        )
        self.assertTrue(
            any("toolchainCxxLibs" in line or "cxxStdLibFor" in line for line in added),
            "patch must add the declarative replacement",
        )
        for issue in ("#10", "#20", "#18", "#13"):
            self.assertIn(issue, text, f"patch must reference {issue}")

    def test_patch_applies_to_representative_preimage(self):
        """The patch is self-consistent: it applies to its own pre-image."""
        if shutil.which("git") is None:
            self.skipTest("git not installed")
        text = (ROOT / PATCH_REL).read_text(encoding="utf-8")
        segments = parse_patch_segments(text)
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            for path, deleted, file_hunks in segments:
                old_lines: dict[int, str] = {}
                last = 0
                for old_start, old_count, _, body in file_hunks:
                    side = [b for mark, b in body if mark in (" ", "-")]
                    for offset, content in enumerate(side):
                        old_lines[old_start + offset] = content
                    last = max(last, old_start + len(side) - 1)
                target = base / path
                target.parent.mkdir(parents=True, exist_ok=True)
                if deleted:
                    # A deletion hunk must match the file byte-exactly:
                    # no filler padding on either side.
                    content = "\n".join(
                        old_lines[n] for n in range(1, last + 1)
                    )
                else:
                    content = "\n".join(
                        old_lines.get(n, f"-- pad {n}") for n in range(1, last + 2)
                    )
                target.write_text(content + "\n", encoding="utf-8")
            proc = subprocess.run(
                ["git", "apply", "--check", "-p1"],
                input=text.encode("utf-8"),
                cwd=tmp,
                capture_output=True,
            )
            self.assertEqual(
                proc.returncode,
                0,
                f"patch does not apply to its pre-image: {proc.stderr.decode()}",
            )


class PositiveDeclarativeTargets(unittest.TestCase):
    def test_supported_set_exact(self):
        self.assertEqual(tuple(sorted(plan.TARGETS)), tuple(sorted(SEVEN)))

    def test_all_targets_resolve_validate_roundtrip(self):
        """Every target emits schema-valid settings (Note invariants)."""
        for triple in SEVEN:
            settings = plan.resolve(triple)
            self.assertEqual(plan.validate_settings(settings), [])
            text = plan.emit_settings_text(settings)
            back = plan.parse_settings_text(text)
            self.assertEqual(back, settings)
            for key in plan.REQUIRED_KEYS:
                self.assertTrue(settings[key].strip(), f"{triple}: {key} empty")
            self.assertIn(settings["merge-objs"], ("YES", "NO"))
            words = settings["cxx-runtime-libs"].split(";")
            self.assertTrue(words)
            for word in words:
                self.assertIn(word, plan.CXX_VOCAB)

    def test_darwin_vs_gnu_cxx_runtime(self):
        for triple in ("aarch64-darwin", "x86_64-darwin"):
            libs = plan.resolve(triple)["cxx-runtime-libs"].split(";")
            self.assertEqual(libs, ["-lc++"])
            self.assertEqual(plan.resolve(triple)["merge-objs"], "NO")
        for triple in (
            "aarch64-linux",
            "x86_64-linux",
            "armv6-linux-gnueabihf",
            "s390x-linux-gnu",
            "ppc64-linux-gnu",
        ):
            libs = plan.resolve(triple)["cxx-runtime-libs"].split(";")
            self.assertIn("-lstdc++", libs)
            self.assertEqual(plan.resolve(triple)["merge-objs"], "YES")

    def test_gnu_tool_prefix_matches_triple(self):
        """Cross tool names carry the target prefix (never host tools)."""
        for triple in SEVEN:
            if triple in ("aarch64-darwin", "x86_64-darwin", "x86_64-linux"):
                continue
            settings = plan.resolve(triple)
            prefix = triple.split("-")[0]
            self.assertTrue(
                settings["c-compiler"].startswith(prefix)
                or settings["c-compiler"].startswith(
                    {"aarch64": "aarch64", "armv6": "arm", "s390x": "s390x", "ppc64": "powerpc64"}[prefix]
                ),
                f"{triple}: unexpected cc {settings['c-compiler']}",
            )

    def test_haskell_mirror_covers_same_triples(self):
        src = (ROOT / "native-hs" / "driver" / "toolchain" / "PlatformToolchain.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn("resolvePlan", src)
        self.assertIn("validatePlan", src)
        for triple in SEVEN:
            self.assertIn(f'"{triple}"', src)

    def test_ghc_info_carries_no_legacy_unit(self):
        """Differential oracle leg: installed ghc reports no fake unit."""
        ghc = shutil.which("ghc")
        if ghc is None:
            self.skipTest("no ghc on PATH")
        proc = subprocess.run(
            [ghc, "--info"], capture_output=True, text=True, timeout=120
        )
        self.assertEqual(proc.returncode, 0)
        self.assertNotIn("system-cxx-std-lib", proc.stdout)


class NegativeFailClosed(unittest.TestCase):
    def test_unknown_arch_os_refused(self):
        for triple in (
            "mips-unknown-elf",
            "aarch64-windows",
            "riscv64-linux",
            "x86_64",
            "",
        ):
            with self.assertRaises(plan.ToolchainError, msg=triple):
                plan.resolve(triple if triple else "empty-triple")

    def test_conflicting_cxx_injection_refused(self):
        with self.assertRaises(plan.ToolchainError):
            plan.resolve(
                "x86_64-linux",
                {"cxx-runtime-libs": "system-cxx-std-lib"},
            )
        with self.assertRaises(plan.ToolchainError):
            plan.resolve(
                "x86_64-linux",
                {"c-linker": "ghc-toolchain"},
            )
        with self.assertRaises(plan.ToolchainError):
            plan.resolve(
                "x86_64-linux",
                {"cxx-runtime-libs": "-lc++-bogus"},
            )

    def test_missing_tool_paths_refused(self):
        for key in ("c-compiler", "c-linker", "ar", "nm", "ranlib"):
            with self.assertRaises(plan.ToolchainError, msg=key):
                plan.resolve("x86_64-linux", {key: ""})
            with self.assertRaises(plan.ToolchainError, msg=key):
                plan.resolve("x86_64-linux", {key: "   "})

    def test_non_tool_override_refused(self):
        with self.assertRaises(plan.ToolchainError):
            plan.resolve("x86_64-linux", {"target-triple": "aarch64-linux"})
        with self.assertRaises(plan.ToolchainError):
            plan.resolve("x86_64-linux", {"bogus-key": "x"})

    def test_malformed_settings_text_refused(self):
        with self.assertRaises(plan.ToolchainError):
            plan.parse_settings_text('not a settings line\n')
        with self.assertRaises(plan.ToolchainError):
            plan.emit_settings_text({"c-compiler": "gcc"})
        bad = dict(plan.resolve("x86_64-linux"))
        bad["merge-objs"] = "MAYBE"
        errors = plan.validate_settings(bad)
        self.assertTrue(any("merge-objs" in error for error in errors))
        empty: dict[str, str] = {}
        self.assertGreaterEqual(len(plan.validate_settings(empty)), len(plan.REQUIRED_KEYS))

    def test_resolver_never_spawns_prober(self):
        """The resolver module imports no subprocess facility at all."""
        src = (ROOT / "scripts" / "alpha1_toolchain_plan.py").read_text(
            encoding="utf-8"
        )
        self.assertNotRegex(src, r"(?m)^\s*(?:import|from)\s+subprocess\b")
        self.assertNotIn("Popen", src)
        self.assertNotIn("os.system", src)


if __name__ == "__main__":
    unittest.main()
