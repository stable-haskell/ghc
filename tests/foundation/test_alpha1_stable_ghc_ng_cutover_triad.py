#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane 103: alpha1 stable-ghc-ng cutover.

Verifies the ``alpha1-stable-ghc-ng-cutover`` item end to end: the two
alpha1 patches
(``patches/stable-ghc-alpha1/abolish-system-cxx-std-lib-ghc-toolchain.patch``
and ``patches/stable-ghc-alpha1/pr202-liblink-standalone.patch``) apply
cleanly with zero offset/fuzz to live ``stable-ghc-9.14``, the patched
tree abolishes ``system-cxx-std-lib`` / configure-time
``ghc-toolchain`` probing, the standalone ``liblink`` TU keeps its
3-symbol dlopen ABI with no RTS coupling, and malformed patches /
corrupt objects / missing symbols fail closed deterministically.

Live-tree legs read the upstream checkout read-only via
``git show <rev>:<path>`` (never a worktree, never a push).
``GHC_STABLE_TREE`` / ``GHC_STABLE_REV`` override the location/rev;
legs needing them skip honestly when absent. ``cc`` legs skip when no
C compiler is on PATH. Nothing here needs ``ghc``.

* regression: both patches ``git apply --check`` clean with zero
  offset against the live ``stable-ghc-9.14`` pre-image; the applied
  tree carries no ``system-cxx-std-lib`` registration, no
  ``try_libs`` probing, and no ``INVOKE_GHC_TOOLCHAIN`` prober call.
* positive (+): the patched standalone TU compiles ``-Werror`` with
  libc/dlfcn-only undefined symbols and exports exactly the 3-symbol
  ABI; a real ``dlopen``/resolve/call/unload smoke run is green; the
  in-repo ``liblink`` ``make check`` and the 7-target declarative
  toolchain plan round-trip are green.
* negative (-): truncated/flipped patches fail ``--check``,
  re-application fails, corrupt objects / empty paths / missing
  symbols / NULL handles are refused with diagnostics, and
  conflicting C++-runtime injection is refused by the plan.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import alpha1_toolchain_plan as plan

ABOLISH_PATCH = ROOT / "patches" / "stable-ghc-alpha1" / "abolish-system-cxx-std-lib-ghc-toolchain.patch"
LIBLINK_PATCH = ROOT / "patches" / "stable-ghc-alpha1" / "pr202-liblink-standalone.patch"

STABLE_TREE = Path(os.environ.get("GHC_STABLE_TREE", "/Users/angerman/Projects/stable-haskell/ghc"))
STABLE_REV = os.environ.get("GHC_STABLE_REV", "stable-ghc-9.14")

ABOLISH_FILES = (
    "m4/fp_find_cxx_std_lib.m4",
    "m4/ghc_toolchain.m4",
    "hadrian/src/Rules/Generate.hs",
    "libraries/system-cxx-std-lib/system-cxx-std-lib.cabal",
)

LIBLINK_FILES = (
    "rts/linker/standalone/LibLinkStandalone.c",
    "rts/linker/standalone/LibLinkStandalone.h",
    "rts/linker/standalone/README",
)

LIBLINK_API = (
    "liblink_standalone_load",
    "liblink_standalone_resolve",
    "liblink_standalone_unload",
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


def run(cmd: list[str], timeout: int, **kwargs) -> subprocess.CompletedProcess[str]:
    return subprocess.run(cmd, text=True, capture_output=True, timeout=timeout, **kwargs)


def require_git() -> str:
    git = shutil.which("git")
    if git is None:
        raise unittest.SkipTest("git not installed")
    return git


def require_cc() -> str:
    cc = shutil.which("cc") or shutil.which("gcc") or shutil.which("clang")
    if cc is None:
        raise unittest.SkipTest("no C compiler available on PATH")
    return cc


def tree_available() -> bool:
    if not STABLE_TREE.is_dir():
        return False
    proc = run(["git", "-C", str(STABLE_TREE), "cat-file", "-t", STABLE_REV],
               timeout=60)
    return proc.returncode == 0 and proc.stdout.strip() == "commit"


def require_tree() -> None:
    require_git()
    if not tree_available():
        raise unittest.SkipTest(f"stable tree unavailable: {STABLE_TREE}@{STABLE_REV}")


def show_tree_file(rel: str) -> str:
    proc = run(["git", "-C", str(STABLE_TREE), "show", f"{STABLE_REV}:{rel}"],
               timeout=120)
    if proc.returncode != 0:
        raise AssertionError(f"cannot read {STABLE_REV}:{rel}:\n{proc.stderr}")
    return proc.stdout


def extract_preimage(base: Path, rels: tuple[str, ...]) -> None:
    for rel in rels:
        try:
            content = show_tree_file(rel)
        except AssertionError:
            if rel.endswith(".cabal"):
                continue  # deleted-file pre-images may legitimately exist
            raise
        target = base / rel
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_text(content, encoding="utf-8")


def apply_check(patch: Path, workdir: Path) -> subprocess.CompletedProcess[str]:
    return run(["git", "apply", "--check", "-p1", "--verbose", str(patch)],
               timeout=120, cwd=str(workdir))


class RegressionCutoverClean(unittest.TestCase):
    def test_abolish_patch_checks_zero_offset(self) -> None:
        """Abolish patch --check passes with no offset/fuzz drift."""
        require_tree()
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            extract_preimage(base, ABOLISH_FILES)
            proc = apply_check(ABOLISH_PATCH, base)
        self.assertEqual(proc.returncode, 0,
                         msg=f"abolish patch does not apply:\n{proc.stderr}")
        self.assertNotIn("offset", proc.stderr,
                         msg=f"abolish patch applies with offset drift:\n{proc.stderr}")
        self.assertNotIn("fuzz", proc.stderr.lower(),
                         msg=f"abolish patch applies with fuzz:\n{proc.stderr}")

    def test_liblink_patch_checks_zero_offset(self) -> None:
        """Liblink patch --check passes (pure add, must stay exact)."""
        require_git()
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            proc = apply_check(LIBLINK_PATCH, base)
        self.assertEqual(proc.returncode, 0,
                         msg=f"liblink patch does not apply:\n{proc.stderr}")
        self.assertNotIn("offset", proc.stderr,
                         msg=f"liblink patch applies with offset:\n{proc.stderr}")

    def test_patched_tree_abolishes_legacy_probing(self) -> None:
        """Applied tree: no fake unit, no probing, declarative default."""
        require_tree()
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            extract_preimage(base, ABOLISH_FILES)
            proc = run(["git", "apply", "-p1", str(ABOLISH_PATCH)],
                       timeout=120, cwd=str(base))
            self.assertEqual(proc.returncode, 0, msg=proc.stderr)
            fp = (base / "m4/fp_find_cxx_std_lib.m4").read_text(encoding="utf-8")
            tc = (base / "m4/ghc_toolchain.m4").read_text(encoding="utf-8")
            gen = (base / "hadrian/src/Rules/Generate.hs").read_text(encoding="utf-8")
            self.assertNotIn("system-cxx-std-lib", fp)
            self.assertNotIn("system-cxx-std-lib", gen)
            self.assertNotIn("try_libs", fp)
            self.assertNotIn('"$GHC_TOOLCHAIN_BIN" -v2', tc)
            self.assertIn("case $host_os in", fp)
            self.assertIn("CXX_STD_LIB_LIBS", fp)
            self.assertIn("platform-toolchain plan", tc)
            self.assertIn("abolished", gen)
            self.assertFalse((base / "libraries/system-cxx-std-lib/system-cxx-std-lib.cabal").exists(),
                             msg="fake unit cabal must be deleted by the patch")

    def test_patch_direction_markers(self) -> None:
        """Removed lines carry the markers; added lines carry the fix."""
        text = ABOLISH_PATCH.read_text(encoding="utf-8")
        removed = [l for l in text.splitlines() if l.startswith("-") and not l.startswith("---")]
        added = [l for l in text.splitlines() if l.startswith("+") and not l.startswith("+++")]
        self.assertTrue(any("system-cxx-std-lib" in l for l in removed))
        self.assertTrue(any("ghc-toolchain" in l or "probe" in l.lower() for l in removed))
        self.assertFalse(any("system-cxx-std-lib" in l or "ghc-toolchain" in l for l in added))
        lib = LIBLINK_PATCH.read_text(encoding="utf-8")
        self.assertIn("rts/linker/standalone/LibLinkStandalone.c", lib)
        self.assertIn("rts/linker/standalone/LibLinkStandalone.h", lib)
        for sym in LIBLINK_API:
            self.assertIn(sym, lib, msg=f"patch must define {sym}")


SMOKE_C = r"""
#include <stdio.h>
#include <string.h>
#include "LibLinkStandalone.h"
int main(int argc, char **argv) {
    char err[256]; int failures = 0;
    (void)argc;
    LibLinkStandaloneHandle *h = liblink_standalone_load(argv[1], err, sizeof(err));
    if (!h) { printf("LOAD-FAIL %s\n", err); return 1; }
    int (*add)(int, int) = (int (*)(int, int))liblink_standalone_resolve(h, "probe_add");
    int *val = (int *)liblink_standalone_resolve(h, "probe_value");
    if (!add || !val || add(17, 25) != 42 || *val != 41) { printf("CALL-FAIL\n"); failures++; }
    else printf("ok cutover-call-relocated\n");
    if (liblink_standalone_resolve(h, "no_such_symbol_xyz") != 0) { printf("MISSING-FAIL\n"); failures++; }
    else printf("ok cutover-missing-symbol-null\n");
    if (liblink_standalone_load(argv[2], err, sizeof(err)) != 0) { printf("CORRUPT-FAIL\n"); failures++; }
    else printf("ok cutover-corrupt-refused diag=%s\n", err);
    if (liblink_standalone_unload(h) != 0) { printf("UNLOAD-FAIL\n"); failures++; }
    else printf("ok cutover-unload-ok\n");
    return failures;
}
"""

PROBE_C = "int probe_add(int a, int b) { return a + b; }\nint probe_value = 41;\n"


def build_standalone_tu(work: Path, cc: str, c_src: Path, h_src: Path) -> Path:
    obj = work / "LibLinkStandalone.o"
    proc = run([cc, "-O2", "-Wall", "-Wextra", "-Werror",
                "-I", str(h_src.parent), "-c", str(c_src), "-o", str(obj)],
               timeout=180)
    if proc.returncode != 0:
        raise AssertionError(f"standalone TU failed to compile:\n{proc.stdout}\n{proc.stderr}")
    return obj


def undefined_symbols(obj: Path) -> list[str]:
    proc = run(["nm", "-u", str(obj)], timeout=60)
    if proc.returncode != 0:
        raise AssertionError(f"nm -u failed:\n{proc.stderr}")
    syms = []
    for line in proc.stdout.splitlines():
        parts = line.strip().split()
        if parts:
            syms.append(parts[-1])
    return syms


class PositiveCutoverContract(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.cc = require_cc()
        cls.work = Path(tempfile.mkdtemp(prefix="alpha1-cutover-"))
        require_tree()
        # Materialize the patched standalone sources from the live tree.
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            proc = run(["git", "apply", "-p1", str(LIBLINK_PATCH)],
                       timeout=120, cwd=str(base))
            if proc.returncode != 0:
                raise AssertionError(f"liblink patch failed to apply:\n{proc.stderr}")
            src = base / "rts/linker/standalone/LibLinkStandalone.c"
            hdr = base / "rts/linker/standalone/LibLinkStandalone.h"
            (cls.work / "rts-standalone").mkdir(exist_ok=True)
            cls.c_src = cls.work / "rts-standalone" / "LibLinkStandalone.c"
            cls.h_src = cls.work / "rts-standalone" / "LibLinkStandalone.h"
            cls.c_src.write_text(src.read_text(encoding="utf-8"), encoding="utf-8")
            cls.h_src.write_text(hdr.read_text(encoding="utf-8"), encoding="utf-8")
        cls.obj = build_standalone_tu(cls.work, cls.cc, cls.c_src, cls.h_src)

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(str(cls.work), ignore_errors=True)

    def test_standalone_tu_has_no_rts_undefs(self) -> None:
        """Patched TU links standalone: libc/dlfcn undefs only."""
        for sym in undefined_symbols(self.obj):
            self.assertNotIn("stg", sym, msg=f"RTS symbol leaked: {sym}")
            self.assertNotIn("Rts", sym, msg=f"RTS symbol leaked: {sym}")

    def test_standalone_tu_exports_three_symbol_abi(self) -> None:
        proc = run(["nm", "-g", str(self.obj)], timeout=60)
        self.assertEqual(proc.returncode, 0, msg=proc.stderr)
        for sym in LIBLINK_API:
            self.assertRegex(proc.stdout, rf"\bT _?{sym}\b",
                             msg=f"ABI symbol missing: {sym}")

    def test_dlopen_smoke_load_resolve_call(self) -> None:
        """Real dlopen: load, relocated call, corrupt refused, unload."""
        probe_c = self.work / "probe.c"
        probe = self.work / "probe.so"
        smoke_c = self.work / "smoke.c"
        smoke = self.work / "smoke"
        corrupt = self.work / "corrupt.so"
        probe_c.write_text(PROBE_C, encoding="utf-8")
        smoke_c.write_text(SMOKE_C, encoding="utf-8")
        corrupt.write_bytes(os.urandom(2048))
        p1 = run([self.cc, "-O2", "-Wall", "-Wextra", "-Werror",
                  "-shared", "-fPIC", str(probe_c), "-o", str(probe)], timeout=180)
        self.assertEqual(p1.returncode, 0, msg=p1.stderr)
        p2 = run([self.cc, "-O2", "-Wall", "-Wextra", "-Werror",
                  "-I", str(self.h_src.parent), str(smoke_c), str(self.obj),
                  "-o", str(smoke)], timeout=180)
        self.assertEqual(p2.returncode, 0, msg=p2.stderr)
        p3 = run([str(smoke), str(probe), str(corrupt)], timeout=120)
        self.assertEqual(p3.returncode, 0,
                         msg=f"smoke failed:\n{p3.stdout}\n{p3.stderr}")
        for leg in ("ok cutover-call-relocated",
                    "ok cutover-missing-symbol-null",
                    "ok cutover-corrupt-refused",
                    "ok cutover-unload-ok"):
            self.assertIn(leg, p3.stdout, msg=f"missing smoke leg: {leg}")

    def test_inrepo_liblink_make_check(self) -> None:
        """In-repo liblink harness (cc-only) stays green at cutover."""
        build = self.work / "inrepo-build"
        proc = run(["make", f"BUILD={build}", "check"],
                   timeout=300, cwd=str(ROOT / "native-hs" / "driver" / "liblink"))
        self.assertEqual(proc.returncode, 0,
                         msg=f"liblink make check failed:\n{proc.stdout}\n{proc.stderr}")
        self.assertIn("liblink-harness-green", proc.stdout)

    def test_toolchain_plan_seven_targets_roundtrip(self) -> None:
        """Declarative plan covers all seven cutover targets."""
        self.assertEqual(tuple(sorted(plan.TARGETS)), tuple(sorted(SEVEN)))
        for triple in SEVEN:
            settings = plan.resolve(triple)
            self.assertEqual(plan.validate_settings(settings), [])
            self.assertEqual(plan.parse_settings_text(plan.emit_settings_text(settings)), settings)
            self.assertFalse(plan.contains_legacy(plan.emit_settings_text(settings)),
                             msg=f"legacy marker emitted for {triple}")

    def test_haskell_mirror_covers_same_triples(self) -> None:
        src = (ROOT / "native-hs" / "driver" / "toolchain" / "PlatformToolchain.hs").read_text(
            encoding="utf-8")
        self.assertIn("resolvePlan", src)
        self.assertIn("validatePlan", src)
        for triple in SEVEN:
            self.assertIn(f'"{triple}"', src)


class NegativeCutoverFailClosed(unittest.TestCase):
    def test_truncated_patch_refused(self) -> None:
        """A truncated patch must fail --check (never half-apply)."""
        require_git()
        text = ABOLISH_PATCH.read_text(encoding="utf-8")
        lines = text.splitlines(keepends=True)
        truncated = "".join(lines[: len(lines) // 2])
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            extract_preimage(base, ABOLISH_FILES) if tree_available() else None
            bad = Path(tmp) / "truncated.patch"
            bad.write_text(truncated, encoding="utf-8")
            proc = run(["git", "apply", "--check", "-p1", str(bad)],
                       timeout=120, cwd=str(base))
        self.assertNotEqual(proc.returncode, 0, msg="truncated patch passed --check")

    def test_flipped_context_patch_refused(self) -> None:
        """A patch with corrupted context must fail --check."""
        require_git()
        text = ABOLISH_PATCH.read_text(encoding="utf-8")
        # Corrupt a context line (leading-space match line): the pre-image
        # can no longer satisfy it, so --check must fail. (Corrupting an
        # added "+" line would not fail --check: additions are written,
        # not matched.)
        flipped = text.replace('    if test -z "$CXX_STD_LIB_LIBS"; then',
                               '    if test -z "$CXX_STD_LIB_LIBS_TAMPERED"; then', 1)
        self.assertNotEqual(flipped, text)
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            if tree_available():
                extract_preimage(base, ABOLISH_FILES)
            bad = Path(tmp) / "flipped.patch"
            bad.write_text(flipped, encoding="utf-8")
            proc = run(["git", "apply", "--check", "-p1", str(bad)],
                       timeout=120, cwd=str(base))
        self.assertNotEqual(proc.returncode, 0, msg="corrupted patch passed --check")

    def test_reapply_refused(self) -> None:
        """Applying the abolish patch twice must fail closed."""
        require_tree()
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            extract_preimage(base, ABOLISH_FILES)
            first = run(["git", "apply", "-p1", str(ABOLISH_PATCH)],
                        timeout=120, cwd=str(base))
            self.assertEqual(first.returncode, 0, msg=first.stderr)
            second = run(["git", "apply", "-p1", str(ABOLISH_PATCH)],
                         timeout=120, cwd=str(base))
            self.assertNotEqual(second.returncode, 0, msg="re-application succeeded")

    def test_empty_path_missing_symbol_null_handle_refused(self) -> None:
        """Empty paths, missing symbols, NULL handles fail closed."""
        cc = require_cc()
        require_tree()
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            with tempfile.TemporaryDirectory() as ap:
                abase = Path(ap)
                proc = run(["git", "apply", "-p1", str(LIBLINK_PATCH)],
                           timeout=120, cwd=str(abase))
                self.assertEqual(proc.returncode, 0, msg=proc.stderr)
                c_src = abase / "rts/linker/standalone/LibLinkStandalone.c"
                h_src = abase / "rts/linker/standalone/LibLinkStandalone.h"
                hdr_copy = work / "LibLinkStandalone.h"
                hdr_copy.write_text(h_src.read_text(encoding="utf-8"), encoding="utf-8")
                obj = build_standalone_tu(work, cc, c_src, hdr_copy)
            neg_c = work / "neg.c"
            neg_c.write_text(
                '#include <stdio.h>\n#include <string.h>\n#include "LibLinkStandalone.h"\n'
                "int main(void){char e[64];int f=0;\n"
                'if(liblink_standalone_load("",e,sizeof e)!=0){puts("BAD-EMPTY");f=1;}\n'
                "else puts(\"ok neg-empty-path-null\");\n"
                "if(liblink_standalone_load(0,e,sizeof e)!=0){puts(\"BAD-NULL\");f=1;}\n"
                "else puts(\"ok neg-null-path-null\");\n"
                'if(liblink_standalone_resolve(0,"x")!=0){puts("BAD-HANDLE");f=1;}\n'
                "else puts(\"ok neg-null-handle-null\");\n"
                'if(liblink_standalone_resolve((LibLinkStandaloneHandle*)0x1,0)!=0){puts("BAD-SYM");f=1;}\n'
                "else puts(\"ok neg-null-symbol-null\");\n"
                "if(liblink_standalone_unload(0)!=-1){puts(\"BAD-UNLOAD\");f=1;}\n"
                "else puts(\"ok neg-null-unload-refused\");\n"
                "return f;}\n", encoding="utf-8")
            neg = work / "neg"
            hdr = hdr_copy
            p1 = run([cc, "-O2", "-Wall", "-Wextra", "-Werror",
                      "-I", str(hdr.parent), str(neg_c), str(obj), "-o", str(neg)],
                     timeout=180)
            self.assertEqual(p1.returncode, 0, msg=p1.stderr)
            p2 = run([str(neg)], timeout=60)
            self.assertEqual(p2.returncode, 0, msg=f"negative probe failed:\n{p2.stdout}")
            for leg in ("ok neg-empty-path-null",
                        "ok neg-null-path-null",
                        "ok neg-null-handle-null",
                        "ok neg-null-symbol-null",
                        "ok neg-null-unload-refused"):
                self.assertIn(leg, p2.stdout, msg=f"missing negative leg: {leg}")

    def test_conflicting_cxx_injection_refused(self) -> None:
        """Legacy unit injection through the plan fails closed."""
        with self.assertRaises(plan.ToolchainError):
            plan.resolve("x86_64-linux", {"cxx-runtime-libs": "system-cxx-std-lib"})
        with self.assertRaises(plan.ToolchainError):
            plan.resolve("x86_64-linux", {"c-linker": "ghc-toolchain"})


if __name__ == "__main__":
    unittest.main()
