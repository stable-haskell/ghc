#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (jarargs81): production_jar_hello.sh argv/asset/stage1 guards.
Regression: unknown argv (e.g. --main-is) was silently ignored and ran a
default build; a partial explicit asset set was silently overwritten by
prepare_production_assets.sh; a valid prebuilt default stage1 exe:ghc was
rebuilt unconditionally. Positive: -h/--help exit 0 with usage; a complete
explicit asset set plus preserved FIXTURE=othermain/MAIN_IS=Other.start and
OPT routing reach exe:ghc unchanged; a present default stage1 exe is reused
with no make invocation. Negative: unknown argv and partial assets fail
closed before any build, preserving pre-existing JAR_OUT. Temp writes only.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
SCRIPT = "scripts/production_jar_hello.sh"
ASSETS = ("GHC_JVM_RTS_CLASSES", "GHC_JVM_BCPROV_JAR", "GHC_JVM_NATIVE_DIR", "GHC_JVM_LICENSES_DIR")
STRIP = ("JAR_OUT", "OPT", "FIXTURE", "MAIN_IS", "JARHELLO_FIXTURE_DIR", "BUILD_ROOT",
         "GHC_JVM_EXE_GHC", "GHC_JVM_EXE", "GHC_JVM_PRODUCTION_BOOT_JAR", "JAVA_HOME", *ASSETS)
class ProductionJarArgs81TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        tmp = tempfile.TemporaryDirectory(prefix="g37-jarargs81-")
        cls.addClassCleanup(tmp.cleanup)
        cls.t = Path(tmp.name).resolve()
        cls.jdk = cls.t / "jdk"; (cls.jdk / "bin").mkdir(parents=True)
        java = cls.jdk / "bin/java"; java.write_text("#!/bin/sh\nexit 0\n"); java.chmod(0o755)
        cls.fix = cls.t / "hello"; cls.fix.mkdir()
        (cls.fix / "Main.hs").write_text("module Main where\nmain = pure ()\n")
        cls.boot = cls.t / "boot.jar"; cls.boot.write_bytes(b"boot")
        cls.assets = {ASSETS[0]: str(cls.t / "rts"), ASSETS[1]: str(cls.t / "bcprov.jar"),
                      ASSETS[2]: str(cls.t / "native"), ASSETS[3]: str(cls.t / "licenses")}
        (cls.t / "rts").mkdir(); (cls.t / "native").mkdir(); (cls.t / "licenses").mkdir()
        Path(cls.assets[ASSETS[1]]).write_bytes(b"bcprov")
        cls.stub_log = cls.t / "stub.argv"
        cls.stub = cls.t / "stub-ghc"
        cls.stub.write_text("#!/bin/sh\nprintf '%s\\n' \"$@\" > \"" + str(cls.stub_log) + "\"\n"
                            "out=''; prev=''\nfor a in \"$@\"; do if [ \"$prev\" = '-o' ]; then out=\"$a\"; fi; prev=\"$a\"; done\n"
                            "printf 'stub-jar\\n' > \"$out\"\n")
        cls.stub.chmod(0o755)
        cls.make_hits = cls.t / "make.hits"
        shim = cls.t / "shims"; shim.mkdir()
        mk = shim / "make"; mk.write_text(f"#!/bin/sh\necho \"$@\" >> {cls.make_hits}\nexit 99\n"); mk.chmod(0o755)
        cls.shimdir = shim
        cls.build = cls.t / "build"
    def env(self, **kw):
        e = dict(os.environ)
        for k in STRIP: e.pop(k, None)
        e.update(JAVA_HOME=str(self.jdk), OPT="O1", FIXTURE="hello", MAIN_IS="",
                 JARHELLO_FIXTURE_DIR=str(self.fix), BUILD_ROOT=str(self.build),
                 GHC_JVM_EXE_GHC=str(self.stub), GHC_JVM_PRODUCTION_BOOT_JAR=str(self.boot))
        e.update(kw)
        return e
    def invoke(self, args, env, timeout=120, cwd=ROOT):
        return subprocess.run(["bash", SCRIPT, *args], cwd=cwd, env=env, timeout=timeout,
                              capture_output=True, text=True)
    def test_positive_help_and_complete_assets_preserve_fixture_options(self):
        for flag in ("-h", "--help"):
            res = self.invoke([flag], self.env())
            self.assertEqual(res.returncode, 0, res.stderr)
            self.assertIn("usage: production_jar_hello.sh", res.stdout)
            self.assertIn("JAR_OUT", res.stdout)
        out = self.t / "Out.jar"
        res = self.invoke([], self.env(JAR_OUT=str(out), FIXTURE="othermain",
                                    MAIN_IS="Other.start", OPT="O0", **self.assets))
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertEqual(out.read_bytes(), b"stub-jar\n")
        argv = self.stub_log.read_text().splitlines()
        for needle in ("--entry", "main", "-main-is", "Other.start", "-O0"):
            self.assertIn(needle, argv)
        self.assertFalse((self.build / "production-stage").exists(),
                         "complete explicit assets must not be re-staged")
    def test_regression_unknown_argv_refused_before_build(self):
        out = self.t / "Keep.jar"; out.write_bytes(b"keep")
        for args in (["--main-is", "Foo.start"], ["Extra.hs"], ["-O2"], ["--help", "x"]):
            if self.stub_log.exists(): self.stub_log.unlink()
            res = self.invoke(args, self.env(JAR_OUT=str(out), **self.assets))
            self.assertEqual(res.returncode, 2, (args, res.stdout, res.stderr))
            self.assertIn(f"unexpected argument: {args[0]}", res.stderr)
            self.assertIn("usage: production_jar_hello.sh", res.stderr)
            self.assertEqual(out.read_bytes(), b"keep")
            self.assertFalse(self.stub_log.exists(), f"compiler invoked for {args}")
    def test_negative_partial_assets_fail_closed_without_override(self):
        out = self.t / "Partial.jar"; out.write_bytes(b"keep")
        subsets = [{ASSETS[0]: self.assets[ASSETS[0]]},
                   {ASSETS[0]: self.assets[ASSETS[0]], ASSETS[1]: self.assets[ASSETS[1]]},
                   {k: self.assets[k] for k in ASSETS[:3]}]
        for given in subsets:
            missing = [k for k in ASSETS if k not in given][0]
            if self.stub_log.exists(): self.stub_log.unlink()
            res = self.invoke([], self.env(JAR_OUT=str(out), **given))
            self.assertEqual(res.returncode, 2, res.stderr)
            self.assertIn("partial production asset set", res.stderr)
            self.assertIn(missing, res.stderr)
            self.assertEqual(out.read_bytes(), b"keep")
            self.assertFalse(self.stub_log.exists())
            self.assertFalse((self.build / "production-stage").exists(),
                             "prepare_production_assets.sh overrode explicit assets")
    def test_stage1_only_reused_when_fresh(self):
        root = self.t / "source"
        (root / "scripts").mkdir(parents=True)
        for name in (SCRIPT, "scripts/_entrypoint_common.sh"):
            shutil.copyfile(ROOT / name, root / name)
        (root / "native-hs").mkdir()
        for name in ("Driver", "GhcCompatAdapter", "Export", "Json"):
            path = root / "frontend" / ("app" if name == "Driver" else "src") / "GhcJvm/Frontend" / (name + ".hs")
            path.parent.mkdir(parents=True, exist_ok=True)
            path.touch()
        exe = root / ".build/goal0037/stage1/ghc"
        exe.parent.mkdir(parents=True)
        env = self.env(PATH=f"{self.shimdir}:{os.environ['PATH']}",
                       JAR_OUT=str(self.t / "Stage1.jar"), GHC_JVM_EXE_GHC="", **self.assets)
        for state in ("absent", "fresh", "stale"):
            with self.subTest(state=state):
                self.make_hits.unlink(missing_ok=True)
                if state == "fresh":
                    shutil.copy(self.stub, exe)
                if state == "stale":
                    os.utime(exe, (1, 1))
                res = self.invoke([], env, cwd=root)
                self.assertEqual(self.make_hits.exists(), state != "fresh", res.stderr)
                self.assertEqual(res.returncode == 0, state == "fresh", res.stderr)
