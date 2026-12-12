#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037: stage2 must be TRUE self-host (stage1 exe:ghc only).

Regression: CABAL_FLAGS_2 used the pinned GHC (--with-compiler=$(GHC)),
so "stage2" was a second deterministic pinned build mislabeled
self-hosting; stage1's --print-libdir without GHC_JVM_GHC_LIBDIR also
prints a nonexistent exe-relative libdir.
Positive (+): dry-run stage2 uses --with-compiler=<stage1>/ghc only,
hc-pkg/libdir derived from that libdir, fresh dist-stage2, provenance.
Negative (-): deterministic rebuild keeps pinned compiler under its
own disjoint dirs and is never called selfhosting; stage2 guards fail
closed (stage1==pinned, missing settings/package.conf.d/ghc-pkg).
Hermetic: stub GHC answers --print-libdir; make -n only, no builds.
"""
from __future__ import annotations
import os, re, stat, subprocess, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MK = ROOT / "mk/goal0037-stage12.mk"


class Stage2TrueSelfhostTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        work = tempfile.TemporaryDirectory(prefix="g37-selfhost-")
        cls.addClassCleanup(work.cleanup)
        cls.tmp = Path(work.name).resolve()
        # Fake pinned libdir <tmp>/lib/ghc-9.14.1/lib (+bin sibling).
        cls.libdir = cls.tmp / "lib/ghc-9.14.1/lib"
        (cls.libdir / "package.conf.d").mkdir(parents=True)
        (cls.libdir / "settings").write_text("fake\n")
        (cls.tmp / "bin").mkdir()
        cls.fake_pkg = cls.tmp / "bin/ghc-pkg"
        cls.stub = cls.tmp / "ghc"
        cls.stub.write_text(
            '#!/bin/sh\ncase "$1" in\n'
            f'  --print-libdir) echo "{cls.libdir}" ;;\n'
            '  --numeric-version) echo "9.14.1" ;;\n(*) exit 1 ;;\nesac\n')
        cls.stub.chmod(cls.stub.stat().st_mode | stat.S_IEXEC)

    def dry(self, target, *opts):
        r = subprocess.run(
            ["make", "-f", "mk/goal0037-stage12.mk", "-n", target,
             f"GHC={self.stub}", *opts], cwd=str(ROOT), capture_output=True, text=True,
            env={k: v for k, v in os.environ.items() if k != "GHC_PKG_914"}, timeout=30)
        self.assertEqual(r.returncode, 0, r.stderr[-2000:])
        return r.stdout

    def flagline(self, var):
        for line in MK.read_text().splitlines():
            if line.startswith(var + " "):
                return line
        self.fail(f"{var} not found")

    def test_both_executables_declare_backend_modules(self):
        # A clean build with the actual -Werror profile failed GHC-32850.
        text = (ROOT / "native-hs/ghcd/ghcd.cabal").read_text()
        sections = re.split(r"^executable (?:ghc|ghcd)\s*$", text, flags=re.M)[1:]
        self.assertEqual(len(sections), 2)
        required = {"DualWireCodec", "PhaseIrs", "UnifiedBackendPipeline",
                    "GHC.Driver.Backend", "GHC.Driver.NativeSession"}
        required.update("GHC.Driver.Backend." + suffix
                        for suffix in ("CLR", "JVM", "LLVM", "NCG", "WasmGC"))
        for section in sections:
            modules = {line.strip(" ,") for line in section.splitlines()}
            self.assertFalse(required - modules, required - modules)
        self.assertNotIn("-Wno-missing-home-modules", MK.read_text())

    def test_regression_flags2_not_pinned(self):
        f2 = self.flagline("CABAL_FLAGS_2")
        self.assertRegex(f2, r"--with-compiler=\$\(STAGE1_GHC_BIN\)")
        self.assertNotIn("--with-compiler=$(GHC)", f2)
        self.assertNotIn("--with-hc-pkg=$(GHC_PKG)", f2)
        self.assertIn("--with-compiler=$(GHC)", self.flagline("CABAL_FLAGS_DET"))

    def test_plus_stage2_dryrun_stage1_only(self):
        out = self.dry("stage2")
        s1 = str(ROOT / ".build/goal0037/stage1/ghc")
        self.assertIn(f"--with-compiler={s1}", out)
        self.assertIn(f"--with-hc-pkg={self.fake_pkg}", out)
        self.assertRegex(out, r'GHC_JVM_GHC_LIBDIR="?' + re.escape(str(self.libdir)))
        self.assertIn("provenance.txt", out)
        self.assertRegex(out, r"sha256sum|shasum -a 256")
        rmpos = out.index(f'rm -rf "{ROOT}/.build/goal0037/dist-stage2"')
        buildpos = out.index(f"--with-compiler={s1}")
        self.assertLess(rmpos, buildpos)  # fresh dir before build

    def test_linux_separate_package_tool(self):
        path = self.tmp / "distribution/bin/ghc-pkg"
        out = self.dry("stage2", f"GHC_PKG_914={path}")
        self.assertIn(f"--with-hc-pkg={path}", out)
        self.assertIn(f"--with-compiler={ROOT}/.build/goal0037/stage1/ghc", out)

    def test_minus_deterministic_disjoint_and_guards(self):
        out = self.dry("stage2-deterministic-rebuild")
        self.assertIn(f"--with-compiler={self.stub}", out)
        self.assertIn("dist-stage2-deterministic", out)
        self.assertIn("stage2-deterministic/ghc", out)
        self.assertNotIn(f"--with-compiler={ROOT / '.build/goal0037/stage1/ghc'}", out)
        block = MK.read_text().split("stage2: stage1", 1)[1].split("\n\n", 1)[0]
        for needle in ('!= "$(GHC)"', "settings", "package.conf.d",
                       "GHC_JVM_GHC_LIBDIR", "provenance.txt"):
            self.assertIn(needle, block, needle)
        self.assertNotIn("ln -s ", block)  # no wrapper/symlink cheat
        self.assertNotIn("--with-compiler=$(GHC)", block)


if __name__ == "__main__":
    unittest.main()
