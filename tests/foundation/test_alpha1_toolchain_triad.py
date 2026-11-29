#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the unified ``check-alpha1-toolchain`` gate.

Wires the three alpha.1 toolchain slices together at the gate level:

* standalone ``liblink`` (``native-hs/driver/liblink/LibLink.c/.h``,
  stable-haskell/ghc PR #202 equivalent,
  ``patches/stable-ghc-alpha1/pr202-liblink-standalone.patch``),
* ``TimerManager`` strict queue is covered behaviourally by
  ``test_alpha1_liblink_timermanager_triad``; here the gate pins its
  ``-Wall -Werror`` compile-clean leg,
* declarative platform-toolchain plan (``scripts/alpha1_toolchain_plan.py``
  + ``native-hs/driver/toolchain/PlatformToolchain.hs``,
  ``patches/stable-ghc-alpha1/abolish-system-cxx-std-lib-ghc-toolchain.patch``
  for issues #10/#20/#18/#13).

INV-QUAL-007 triad mapping (all legs in this module):

* regression: a corrupted patch fails ``git apply --check`` against its
  synthetic pre-image (the applicability check is not vacuous); a pre-fix
  configure fragment carrying the fake ``system-cxx-std-lib`` unit is
  detected; an RTS-coupled TU (``stgMallocBytes`` caller) fails the
  standalone host link while ``LibLink.o`` carries no RTS undefineds.
* positive (+): both patches satisfy their structural invariants (segment
  counts, paths, issue refs, hunk line counts) and apply cleanly
  (``pr202`` at the repo root; both against synthetic pre-images; plus
  read-only pinned-tree path probes when ``GHC_JVM_SRC`` names the pinned
  tree, with a clean skip-with-message otherwise, and a hermetic
  repo-tree invariant pinning every abolish target outside this
  repository); ``LibLink.c`` compiles warning-free under ``cc`` and ``clang``;
  ``PlatformToolchain.hs`` and ``StrictTimeoutQueue.hs`` typecheck under
  the pinned GHC with ``-Wall -Werror``; all seven declarative targets
  resolve, validate, and round-trip.
* negative (-): unknown triples, conflicting C++ runtime injection, empty
  tool paths, malformed settings text, and truncated patches all fail
  closed deterministically.
"""

from __future__ import annotations

import os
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

LIBLINK = ROOT / "native-hs" / "driver" / "liblink"
TOOLCHAIN = ROOT / "native-hs" / "driver" / "toolchain"
TIMERMANAGER = ROOT / "native-hs" / "driver" / "timermanager"

PR202_REL = Path("patches/stable-ghc-alpha1/pr202-liblink-standalone.patch")
ABOLISH_REL = Path(
    "patches/stable-ghc-alpha1/abolish-system-cxx-std-lib-ghc-toolchain.patch"
)

SEVEN = (
    "aarch64-darwin",
    "x86_64-darwin",
    "aarch64-linux",
    "x86_64-linux",
    "armv6-linux-gnueabihf",
    "s390x-linux-gnu",
    "ppc64-linux-gnu",
)

STRICT_GHC_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

HUNK_RE = re.compile(r"@@ -(\d+),?(\d*) \+(\d+),?(\d*) @@")

PREFIX_CONFIGURE_FRAGMENT = """\
configure: probing C++ standard library
run: ghc-toolchain --info
registerFakeUnit "system-cxx-std-lib"
linkSettings pkg = "system-cxx-std-lib" : depUnits pkg
"""


def ghc_binary() -> str:
    pinned = os.environ.get("PINNED_GHC", "")
    if pinned and Path(pinned).exists():
        return pinned
    found = shutil.which("ghc")
    if found is None:
        raise unittest.SkipTest("no GHC available on PATH")
    return found


def cc_binary() -> str:
    found = shutil.which("cc") or shutil.which("gcc")
    if found is None:
        raise unittest.SkipTest("no C compiler available on PATH")
    return found


def run(cmd: list[str], timeout: int, **kwargs) -> subprocess.CompletedProcess[str]:
    return subprocess.run(cmd, text=True, capture_output=True, timeout=timeout, **kwargs)


def parse_patch(text: str):
    """Split a unified diff into segments with verified hunk counts.

    Returns ``[(path, is_new, is_deleted, hunks)]`` where each hunk is
    ``(old_start, old_count, new_count, body)`` and ``body`` holds
    ``(mark, line)`` pairs. Raises ``AssertionError`` on any malformed
    header or line-count mismatch.
    """
    segments: list = []
    current = None
    for line in text.splitlines():
        # The format-patch mail signature ends the diff data; anything
        # after it (version stanza, trailing blank line) is not a hunk.
        if line == "-- " or line.startswith("-- "):
            break
        if line.startswith("diff --git "):
            parts = line.split(" ")
            current = [parts[2][2:], False, False, []]
            segments.append(current)
        elif line.startswith("new file mode"):
            current[1] = True
        elif line.startswith("deleted file mode"):
            current[2] = True
        elif line.startswith("@@ "):
            match = HUNK_RE.match(line)
            assert match, f"malformed hunk header: {line!r}"
            old_start = int(match.group(1))
            old_count = int(match.group(2) or "1")
            new_count = int(match.group(4) or "1")
            current[3].append([old_start, old_count, new_count, []])
        elif current is not None and current[3] and not line.startswith(
            ("---", "+++", "diff ")
        ):
            # Body lines carry a mark; a truly-empty line is an empty
            # context line. Metadata (index lines, the trailing "-- "
            # version signature) is ignored. Count verification below
            # keeps the parse strict.
            if line == "":
                current[3][-1][3].append((" ", ""))
            elif line[:1] not in (" ", "+", "-"):
                continue
            else:
                current[3][-1][3].append((line[:1], line[1:]))
    for path, is_new, is_deleted, hunks in segments:
        assert hunks, f"{path}: segment carries no hunks"
        for old_start, old_count, new_count, body in hunks:
            old_side = [b for mark, b in body if mark in (" ", "-")]
            new_side = [b for mark, b in body if mark in (" ", "+")]
            # New-file hunks use -0,0; deleted-file hunks use +0,0.
            if not (is_new and old_count == 0):
                assert len(old_side) == old_count, (
                    f"{path}: hunk @{old_start} old count "
                    f"{len(old_side)} != {old_count}"
                )
            if not (is_deleted and new_count == 0):
                assert len(new_side) == new_count, (
                    f"{path}: hunk @{old_start} new count "
                    f"{len(new_side)} != {new_count}"
                )
    return [(p, n, d, h) for p, n, d, h in segments]


def apply_check_to_preimage(patch_text: str, segments) -> None:
    """Reconstruct each segment's pre-image in a scratch dir and check."""
    with tempfile.TemporaryDirectory() as tmp:
        base = Path(tmp)
        for path, is_new, is_deleted, hunks in segments:
            if is_new:
                target = base / path
                assert not target.exists(), f"new file pre-exists: {path}"
                target.parent.mkdir(parents=True, exist_ok=True)
                continue
            old_lines: dict[int, str] = {}
            last = 0
            for old_start, _old_count, _new_count, body in hunks:
                side = [b for mark, b in body if mark in (" ", "-")]
                for offset, content in enumerate(side):
                    old_lines[old_start + offset] = content
                last = max(last, old_start + len(side) - 1)
            target = base / path
            target.parent.mkdir(parents=True, exist_ok=True)
            if is_deleted:
                content = "\n".join(old_lines[n] for n in range(1, last + 1))
            else:
                content = "\n".join(
                    old_lines.get(n, f"-- pad {n}") for n in range(1, last + 2)
                )
            target.write_text(content + "\n", encoding="utf-8")
        proc = run(["git", "apply", "--check", "-p1"],
                   timeout=120, input=patch_text, cwd=tmp)
        assert proc.returncode == 0, (
            f"patch does not apply to its pre-image: {proc.stderr}"
        )


def pinned_tree() -> Path | None:
    """Resolve the pinned stable-haskell/ghc source tree, or ``None``.

    Discovery order: the dev-shell tree binding (exported by the
    ``nix develop`` shell from the ``ghc-src`` flake input) validated as
    a genuine GHC tree by its ``rts/linker`` directory, which every real
    source checkout carries. Callers must ``skipTest`` with a message
    when this returns ``None``; the hermetic legs (synthetic pre-image
    apply, repo-tree invariant) still run everywhere.
    """
    src = os.environ.get("GHC_JVM_SRC", "").strip()
    if not src:
        return None
    root = Path(src)
    if not root.is_dir():
        return None
    if not (root / "rts" / "linker").is_dir():
        return None
    if not (root / "m4" / "fp_find_cxx_std_lib.m4").is_file():
        return None
    return root


class RegressionGateFailsFirst(unittest.TestCase):
    def test_corrupt_patch_rejected_against_preimage(self) -> None:
        """A corrupted hunk count must break applicability (non-vacuous)."""
        if shutil.which("git") is None:
            self.skipTest("git not installed")
        text = (ROOT / PR202_REL).read_text(encoding="utf-8")
        bad = text.replace("@@ -0,0 +1,66 @@", "@@ -0,0 +1,65 @@", 1)
        self.assertNotEqual(bad, text, "anchor hunk header not found")
        with tempfile.TemporaryDirectory() as tmp:
            proc = run(["git", "apply", "--check", "-p1"],
                       timeout=120, input=bad, cwd=tmp)
            # The corruption either fails structurally or fails to apply;
            # either way it must not verify clean.
            try:
                parse_patch(bad)
            except AssertionError:
                return
            self.assertNotEqual(
                proc.returncode, 0,
                "corrupted patch verified clean: check is vacuous",
            )

    def test_prefix_fragment_detected(self) -> None:
        """Pre-fix configure text carrying either marker fails the check."""
        self.assertTrue(plan.contains_legacy(PREFIX_CONFIGURE_FRAGMENT))

    def test_rts_coupling_fails_standalone_link(self) -> None:
        """RTS-coupled TU cannot link standalone; liblink has no RTS undefs."""
        cc = cc_binary()
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            main_c = work / "linkmain.c"
            main_c.write_text(
                "extern void *rts_coupled_alloc(unsigned long n);\n"
                "int main(void){return rts_coupled_alloc(8)?0:1;}\n"
            )
            obj = work / "rts_coupled.o"
            self.assertEqual(
                run([cc, "-O2", "-c",
                     str(LIBLINK / "fixtures" / "rts_coupled.c"),
                     "-o", str(obj)], timeout=120).returncode, 0)
            main_o = work / "linkmain.o"
            self.assertEqual(
                run([cc, "-O2", "-c", str(main_c), "-o", str(main_o)],
                    timeout=120).returncode, 0)
            link = run([cc, str(obj), str(main_o), "-o", str(work / "prog")],
                       timeout=120)
            self.assertNotEqual(link.returncode, 0)
            self.assertIn("stgMallocBytes", link.stderr)
            liblink_o = work / "LibLink.o"
            self.assertEqual(
                run([cc, "-O2", "-c", str(LIBLINK / "LibLink.c"),
                     "-o", str(liblink_o)], timeout=120).returncode, 0)
            nm = run(["nm", "-u", str(liblink_o)], timeout=60)
            self.assertEqual(nm.returncode, 0)
            for line in nm.stdout.splitlines():
                sym = line.strip().split()[-1]
                self.assertNotIn("stg", sym, f"RTS symbol leaked: {sym}")
                self.assertNotIn("Rts", sym, f"RTS symbol leaked: {sym}")


class PositiveGateGreen(unittest.TestCase):
    def test_pr202_patch_applies_cleanly(self) -> None:
        """Standalone-liblink patch: 3 new files, counts hold, applies."""
        if shutil.which("git") is None:
            self.skipTest("git not installed")
        text = (ROOT / PR202_REL).read_text(encoding="utf-8")
        segments = parse_patch(text)
        self.assertEqual(len(segments), 3)
        for path, is_new, _is_deleted, _hunks in segments:
            self.assertTrue(is_new, f"{path}: pr202 must only create files")
            self.assertTrue(
                path.startswith("rts/linker/standalone/"),
                f"{path}: outside the standalone linker dir",
            )
        self.assertIn("#202", text, "patch must reference PR #202")
        apply_check_to_preimage(text, segments)
        at_root = run(["git", "apply", "--check", "-p1", str(PR202_REL)],
                      timeout=120, cwd=str(ROOT))
        self.assertEqual(
            at_root.returncode, 0,
            f"pr202 patch does not apply cleanly at repo root: {at_root.stderr}",
        )
        tree = pinned_tree()
        if tree is None:
            self.skipTest(
                "pinned GHC tree unavailable (dev-shell tree binding "
                "unset): live-tree extraction-source probe skipped; "
                "synthetic pre-image leg above still ran"
            )
        self.assertTrue(
            (tree / "rts" / "linker" / "LoadNativeObjPosix.c").is_file(),
            "pinned tree lacks the documented extraction source",
        )

    def test_abolish_patch_invariants(self) -> None:
        """Abolish-toolchain patch: 4 segments, issue refs, pre-image OK.

        Hermetic legs (structural parse, synthetic pre-image apply, and
        the repo-root absence invariant) always run; the live pinned-tree
        existence probe runs under ``nix develop`` and skips with a message
        when no validated tree is exported.
        """
        if shutil.which("git") is None:
            self.skipTest("git not installed")
        text = (ROOT / ABOLISH_REL).read_text(encoding="utf-8")
        segments = parse_patch(text)
        self.assertEqual(len(segments), 4)
        paths = [p for p, _n, _d, _h in segments]
        self.assertIn(
            "libraries/system-cxx-std-lib/system-cxx-std-lib.cabal", paths)
        for issue in ("#10", "#20", "#18", "#13"):
            self.assertIn(issue, text, f"patch must reference {issue}")
        removed = [
            b for _p, _n, _d, hunks in segments
            for _s, _c, _nc, body in hunks
            for mark, b in body if mark == "-"
        ]
        self.assertTrue(any("system-cxx-std-lib" in line for line in removed))
        added = [
            b for _p, _n, _d, hunks in segments
            for _s, _c, _nc, body in hunks
            for mark, b in body if mark == "+"
        ]
        self.assertFalse(any("system-cxx-std-lib" in line for line in added))
        self.assertFalse(any("ghc-toolchain" in line for line in added))
        apply_check_to_preimage(text, segments)
        # Repo-tree invariant (hermetic, always runs): abolish targets name
        # files of the pinned GHC tree, never of this repository. A patch
        # path resolving under ROOT means the target was misattributed.
        for path in paths:
            self.assertFalse(
                (ROOT / path).exists(),
                f"abolish target must not live in the repo root: {path}",
            )
        tree = pinned_tree()
        if tree is None:
            self.skipTest(
                "pinned GHC tree unavailable (dev-shell tree binding "
                "unset): live-tree abolish-target probe skipped; "
                "synthetic pre-image and repo-tree legs above still ran"
            )
        for path in paths:
            if path == "libraries/system-cxx-std-lib/system-cxx-std-lib.cabal":
                continue
            self.assertTrue(
                (tree / path).is_file(),
                f"pinned tree lacks abolish target: {path}",
            )

    def test_liblink_compiles_cc_and_clang(self) -> None:
        """LibLink.c compiles warning-free under cc and (when present) clang."""
        cc = cc_binary()
        compilers = [cc]
        clang = shutil.which("clang")
        if clang is not None and Path(clang).resolve() != Path(cc).resolve():
            compilers.append(clang)
        header = (LIBLINK / "LibLink.h").read_text(encoding="utf-8")
        source = (LIBLINK / "LibLink.c").read_text(encoding="utf-8")
        for api in ("liblink_load", "liblink_resolve", "liblink_unload"):
            self.assertIn(api, header, f"API missing from header: {api}")
            self.assertIn(api, source, f"API missing from source: {api}")
        with tempfile.TemporaryDirectory() as tmp:
            for compiler in compilers:
                out = Path(tmp) / (Path(compiler).name + ".o")
                proc = run([compiler, "-O2", "-Wall", "-Wextra", "-Werror",
                            "-c", str(LIBLINK / "LibLink.c"),
                            "-o", str(out)], timeout=180)
                self.assertEqual(
                    proc.returncode, 0,
                    f"{compiler} rejects LibLink.c:\n{proc.stderr}",
                )

    def test_haskell_strict_checks(self) -> None:
        """Gate Haskell sources typecheck under pinned GHC -Wall -Werror."""
        ghc = ghc_binary()
        with tempfile.TemporaryDirectory() as tmp:
            for src in (TOOLCHAIN / "PlatformToolchain.hs",
                        TIMERMANAGER / "StrictTimeoutQueue.hs"):
                proc = run([ghc, "--make", *STRICT_GHC_FLAGS, "-fno-code",
                            "-outputdir", tmp, str(src)], timeout=300,
                           cwd=str(src.parent))
                self.assertEqual(
                    proc.returncode, 0,
                    f"{src.name} fails strict checks:\n{proc.stderr}",
                )

    def test_all_targets_resolve_validate_roundtrip(self) -> None:
        """Every declarative target emits schema-valid settings text."""
        self.assertEqual(tuple(sorted(plan.TARGETS)), tuple(sorted(SEVEN)))
        for triple in SEVEN:
            settings = plan.resolve(triple)
            self.assertEqual(plan.validate_settings(settings), [])
            self.assertFalse(plan.contains_legacy(
                plan.emit_settings_text(settings)))
            self.assertEqual(
                plan.parse_settings_text(plan.emit_settings_text(settings)),
                settings,
            )


class NegativeFailClosed(unittest.TestCase):
    def test_unknown_triples_refused(self) -> None:
        for triple in ("mips-unknown-elf", "aarch64-windows",
                       "riscv64-linux", "x86_64", ""):
            with self.assertRaises(plan.ToolchainError, msg=triple):
                plan.resolve(triple if triple else "empty-triple")

    def test_conflicting_cxx_injection_refused(self) -> None:
        with self.assertRaises(plan.ToolchainError):
            plan.resolve("x86_64-linux",
                         {"cxx-runtime-libs": "system-cxx-std-lib"})
        with self.assertRaises(plan.ToolchainError):
            plan.resolve("x86_64-linux", {"c-linker": "ghc-toolchain"})
        with self.assertRaises(plan.ToolchainError):
            plan.resolve("x86_64-linux", {"cxx-runtime-libs": "-lc++-bogus"})

    def test_missing_tool_paths_refused(self) -> None:
        for key in ("c-compiler", "c-linker", "ar", "nm", "ranlib"):
            with self.assertRaises(plan.ToolchainError, msg=key):
                plan.resolve("x86_64-linux", {key: ""})
            with self.assertRaises(plan.ToolchainError, msg=key):
                plan.resolve("x86_64-linux", {key: "   "})

    def test_malformed_settings_text_refused(self) -> None:
        with self.assertRaises(plan.ToolchainError):
            plan.parse_settings_text("not a settings line\n")
        with self.assertRaises(plan.ToolchainError):
            plan.emit_settings_text({"c-compiler": "gcc"})
        bad = dict(plan.resolve("x86_64-linux"))
        bad["merge-objs"] = "MAYBE"
        errors = plan.validate_settings(bad)
        self.assertTrue(any("merge-objs" in error for error in errors))

    def test_truncated_patch_rejected(self) -> None:
        """A truncated patch is structurally rejected, never half-applied."""
        text = (ROOT / PR202_REL).read_text(encoding="utf-8")
        # Cut mid-hunk: the first hunk promises 66 new lines it no longer
        # delivers, so the structural check must refuse it.
        truncated = "\n".join(text.splitlines()[:30]) + "\n"
        with self.assertRaises(AssertionError):
            parse_patch(truncated)

    def test_resolver_never_spawns_prober(self) -> None:
        src = (ROOT / "scripts" / "alpha1_toolchain_plan.py").read_text(
            encoding="utf-8")
        self.assertNotRegex(src, r"(?m)^\s*(?:import|from)\s+subprocess\b")
        self.assertNotIn("Popen", src)


if __name__ == "__main__":
    unittest.main()
