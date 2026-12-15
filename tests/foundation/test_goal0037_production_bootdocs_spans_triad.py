#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 bootdocs spans: production_boot_docs.sh pinned-relative capture.

Regression (failing-first): the capture compiler must run from the pinned
GHC source root with source-tree ghc-internal targets spelled
``libraries/ghc-internal/src/...`` (and that tree as a relative ``-i``), so
SrcSpan/HasCallStack strings baked into boot docs record the real pinned
relative paths instead of an absolute Nix store source prefix. Before the
fix the script passed absolute ``${PINNED_SRC}/libraries/...`` targets and
``-i`` from the caller's cwd, baking the store prefix into every span.

Positive (+): both pinned profiles (9.14 oracle/-O1 and 9.14.1 release/-O2)
capture from a *moved* caller cwd using relative --out/exe/libdir/pinned-src
paths; generated-root targets/``-i``/``-I``/``-optP``, ``--jstg-out``,
``-outputdir`` and ``--ghc-libdir`` stay absolute and resolve under the
caller/oracle trees exactly as before (outside spans intact).

Negative (-): missing pinned ghc-internal src tree and a refusing producer
fail closed with no output and (for the missing tree) no producer call.
"""
from __future__ import annotations
import json, os, stat, subprocess, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/production_boot_docs.sh"
MODULES = (ROOT / "scripts/production_boot_modules.txt").read_text(encoding="utf-8").splitlines()
PANIC = "GHC.Internal.Prim.Panic"
SRC_REL = "libraries/ghc-internal/src"
SCRUB = ("GHC_JVM_EXE_GHC", "GHC_JVM_GHC_LIBDIR", "GHC_PINNED_SRC", "GHC_JVM_SANDBOX_PROFILE",
         "GHC_JVM_CAPTURE_LIBDIR", "FAKE_RECORD", "FAKE_MODE")
PRODUCER = r'''#!/usr/bin/env python3
import json, os, sys
from pathlib import Path
argv = sys.argv[1:]
if argv == ["--numeric-version"]:
    print(os.environ.get("FAKE_VERSION", "9.14")); sys.exit(0)
rec = os.environ["FAKE_RECORD"]
Path(rec).write_text(json.dumps({"cwd": os.getcwd(), "argv": argv}))
if os.environ.get("FAKE_MODE") == "refuse":
    print("fake producer refusal", file=sys.stderr); sys.exit(3)
stage = Path(argv[argv.index("--jstg-out") + 1])
for tok in argv:
    if not tok.endswith(".hs"): continue
    path = Path(tok); assert path.is_file(), tok
    mod = path.read_text().strip(); assert mod.startswith("GHC.Internal."), mod
    data = {"format": "jstg", "version": "2.3-draft" if mod == "GHC.Internal.Prim.Panic" else "2.2-draft",
            "module": {"name": mod, "unit": "ghc-internal"}, "bindings": [],
            "interface": {"hash": "ab" * 16, "imports": []}}
    (stage / (mod + ".jstg.json")).write_text(json.dumps(data, separators=(",", ":")))
'''


class BootDocsSpansTriadTest(unittest.TestCase):
    def setUp(self):
        td = tempfile.TemporaryDirectory(prefix="g37-bootdocs-spans-"); self.addCleanup(td.cleanup)
        self.dir = Path(td.name).resolve()
        self.caller = self.dir / "moved caller" / "sub"; self.caller.mkdir(parents=True)
        self.oracle = self.dir / "oracle"; self.libdir = self.oracle / "lib"
        host = "aarch64-apple-darwin"; self.host = host
        (self.libdir / host / "rts-1.0.3/include").mkdir(parents=True)
        (self.libdir / "settings").write_text("settings")
        odb = self.libdir / "package.conf.d"; odb.mkdir()
        (odb / "package.cache").touch()
        (odb / "ghc-internal-9.1400.0.conf").write_text(
            "name: ghc-internal\nversion: 9.1400.0\nid: ghc-internal-9.1400.0\n")
        self.gen = self.oracle / "stage2/build/host" / host / "ghc-internal-9.1400.0/build"
        (self.gen / "include").mkdir(parents=True); (self.gen / "autogen").mkdir()
        (self.gen / "autogen/cabal_macros.h").touch()
        (self.gen / "GHC/Internal").mkdir(parents=True)
        (self.gen / "GHC/Internal/Prim.hs").write_text("GHC.Internal.Prim")
        (self.gen / "GHC/Internal/Prim").mkdir(parents=True, exist_ok=True)
        (self.gen / "GHC/Internal/Prim/Panic.hs").write_text(PANIC)
        self.src = self.dir / "pinned-src"
        pkg = self.src / "libraries/ghc-internal"
        (pkg / "include").mkdir(parents=True); (pkg / "src").mkdir()
        for mod in MODULES:
            if mod == "GHC.Internal.Prim": continue  # generated-first (GEN_BUILD)
            p = pkg / "src" / (mod.replace(".", "/") + ".hs")
            p.parent.mkdir(parents=True, exist_ok=True); p.write_text(mod)
        self.exe = self.dir / "fake-exe"; self.exe.write_text(PRODUCER)
        self.exe.chmod(self.exe.stat().st_mode | stat.S_IEXEC)
        self.record = self.dir / "record.json"

    def _release(self, version):
        """9.14.1 profile: release capture libdir + fake ghc on PATH."""
        release = self.dir / "release lib"; db = release / "package.conf.d"; db.mkdir(parents=True)
        (release / "settings").write_text("settings"); (db / "package.cache").touch()
        (db / "ghc-internal-9.1401.0-ab12.conf").write_text(
            "name: ghc-internal\nversion: 9.1401.0\nid: ghc-internal-9.1401.0-ab12\n")
        bindir = self.dir / "bin"; bindir.mkdir()
        ghc = bindir / "ghc"
        ghc.write_text('#!/bin/sh\ncase "$1" in\n'
                       '  --numeric-version) echo 9.14.1 ;;\n'
                       f'  --print-libdir) echo "{release}" ;;\n'
                       '  *) exit 2 ;;\nesac\n')
        ghc.chmod(0o700)
        return release, {"PATH": str(bindir) + os.pathsep + os.environ["PATH"], "FAKE_VERSION": version}

    def run_docs(self, out_rel="capture-out", version="9.14", extra=None, drop_src=False):
        env = {k: v for k, v in os.environ.items() if k not in SCRUB}
        env.update({"FAKE_RECORD": str(self.record)})
        rel = lambda p: os.path.relpath(p, self.caller)
        env.update({"GHC_JVM_EXE_GHC": rel(self.exe), "GHC_JVM_GHC_LIBDIR": rel(self.libdir),
                    "GHC_PINNED_SRC": rel(self.src)})
        if version == "9.14.1":
            _, prof = self._release(version); env.update(prof)
        else:
            env["FAKE_VERSION"] = "9.14"
        if extra: env.update(extra)
        if drop_src:
            import shutil; shutil.rmtree(self.src / "libraries/ghc-internal/src")
        return subprocess.run(["bash", str(SCRIPT), "--out", out_rel], cwd=self.caller, env=env,
                              capture_output=True, text=True, timeout=120)

    def _assert_capture(self, version):
        argv = json.loads(self.record.read_text())["argv"]
        cwd = Path(json.loads(self.record.read_text())["cwd"])
        self.assertEqual(cwd, self.src.resolve())
        hs = [a for a in argv if a.endswith(".hs")]
        # Source-tree targets relative under the pinned root; generated absolute.
        rel_t = [a for a in hs if a.startswith(SRC_REL + "/")]
        gen_t = [a for a in hs if a.startswith(str(self.gen) + "/")]
        self.assertEqual(len(rel_t) + len(gen_t), len(hs), hs[:3])
        self.assertIn(f"{SRC_REL}/GHC/Internal/Base.hs", rel_t)
        self.assertIn(str(self.gen / "GHC/Internal/Prim/Panic.hs"), gen_t)
        self.assertIn(str(self.gen / "GHC/Internal/Prim.hs"), gen_t)
        for tok in hs + [a for a in argv if a.startswith("-i")]:
            self.assertNotIn(str(self.src), tok)
        self.assertIn(f"-i{SRC_REL}", argv)
        self.assertIn(f"-i{self.gen}", argv)
        self.assertIn(f"-i{self.gen}/autogen", argv)
        # Output/compiler/generated-include paths stay absolute, caller-resolved.
        def val(flag): return argv[argv.index(flag) + 1]
        self.assertTrue(Path(val("--jstg-out")).is_absolute())
        self.assertTrue(str(Path(val("--jstg-out")).resolve()).startswith(str(self.caller)))
        self.assertTrue(Path(val("-outputdir")).is_absolute())
        self.assertTrue(Path(val("--ghc-libdir")).is_absolute())
        incs = {a[2:] for a in argv if a.startswith("-I")}
        self.assertEqual(incs, {str(self.src / "libraries/ghc-internal/include"),
                                str(self.gen / "include"),
                                str(self.libdir / self.host / "rts-1.0.3/include")})
        optp = [a for a in argv if a.startswith("-optP") and a.endswith("cabal_macros.h")]
        self.assertEqual(optp, [f"-optP{self.gen}/autogen/cabal_macros.h"])
        want_lib = str(self.dir / "release lib") if version == "9.14.1" else str(self.libdir)
        self.assertEqual(val("--ghc-libdir"), want_lib)
        self.assertIn("-O2" if version == "9.14.1" else "-O1", argv)

    def test_regression_positive_pinned_relative_spans_both_profiles(self):
        for version in ("9.14", "9.14.1"):
            with self.subTest(version=version):
                self.record.unlink(missing_ok=True)
                out_rel = f"capture-out-{version}"
                out = self.caller / out_rel
                res = self.run_docs(out_rel=out_rel, version=version)
                self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
                self.assertTrue((out / "docs/GHC.Internal.Base.jstg.json").is_file())
                self._assert_capture(version)

    def test_missing_relative_capture_dir_refused_before_chdir(self):
        (self.libdir / "package.conf.d/package.cache").unlink()
        res = self.run_docs(extra={"GHC_JVM_CAPTURE_LIBDIR": "absent"})
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("capture libdir", res.stderr)
        self.assertFalse(self.record.exists())
        self.assertFalse((self.caller / "capture-out").exists())

    def test_negative_missing_pinned_src_tree_fail_closed(self):
        res = self.run_docs(drop_src=True)
        self.assertNotEqual(res.returncode, 0, res.stdout + res.stderr)
        self.assertFalse(self.record.exists())
        self.assertFalse((self.caller / "capture-out").exists())

    def test_negative_refusing_producer_fail_closed_no_output(self):
        res = self.run_docs(extra={"FAKE_MODE": "refuse"})
        self.assertNotEqual(res.returncode, 0, res.stdout + res.stderr)
        self.assertTrue(self.record.is_file())
        self.assertFalse((self.caller / "capture-out").exists())


if __name__ == "__main__":
    unittest.main()
