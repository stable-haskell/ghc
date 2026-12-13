#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 wave84: perf-wave JVM legs default to exe-ghc production.

Regression: a default JVM leg required the legacy boot-archive
receipt even though the bench runner defaults to unified stage1/ghc.
Positive: complete stub production tree (exe, boot jar, RTS/bcprov/
native/licenses, Temurin-25 JDK) and NO receipt -> actual run reaches
the runner with --use-exe-ghc + production env; dry-run prints the
resolution and invokes nothing. Negative: pinned missing exe,
incomplete RTS set, explicit legacy without receipt, flag conflict
and bogus GHC_JVM_USE_EXE_GHC words all fail closed before the
runner. Precedence (documented): flag > env > default exe-ghc.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
STUB_RUNNER = ("import os,sys\n"
               "f=open(os.environ['PERF_STUB_LOG'],'a')\n"
               "f.write(repr(sys.argv[1:])+'\\n')\n"
               "for k in ('GHC_JVM_USE_EXE_GHC','GHC_JVM_PRODUCTION_BOOT_JAR','GHC_JVM_RTS_CLASSES'):\n"
               "    f.write(k+'='+os.environ.get(k,'')+'\\n')\n")


class Harness:
    def __init__(self):
        self.tmp = Path(tempfile.mkdtemp(prefix="perf-wave84-"))
        self.repo, self.build, self.bin = self.tmp/"repo", self.tmp/"build", self.tmp/"bin"
        (self.repo/"scripts").mkdir(parents=True); self.bin.mkdir()
        for n in ("perf-wave.sh", "_entrypoint_common.sh"):
            shutil.copy2(ROOT/"scripts"/n, self.repo/"scripts"/n)
        for n in ("run_native_vs_jvm_bench.py", "run_canonical_multibackend_suite35.py"):
            (self.repo/"scripts"/n).write_text(STUB_RUNNER)
        for rel in ("native-hs/Dummy.hs", "jvm/rts/src/Dummy.java",
                    "frontend/app/GhcJvm/Frontend/Driver.hs",
                    "frontend/src/GhcJvm/Frontend/Json.hs",
                    "frontend/src/GhcJvm/Frontend/Export.hs",
                    "frontend/src/GhcJvm/Frontend/GhcCompatAdapter.hs"):
            self.w(self.repo/rel, "-- stub\n")
        self.git("init", "-q"); self.git("add", "-A"); self.git("commit", "-qm", "init")
        self.head = self.git("rev-parse", "HEAD")
        s = self.build/"production-stage"
        self.w(s/"rts-classes/ghcjvm/rts/JarMain.class", "x")
        self.w(s/"deps/bcprov-jdk18on-1.83.jar", "x")
        self.w(s/"nativedir/native.json", "{}")
        self.w(s/"licenses/LICENSE", "x")
        self.w(self.build/"production-boot.jar", "x")
        self.exe = self.build/"stage1-ghc"; self.w(self.exe, "#!/bin/sh\nexit 0\n", 0o755)
        self.w(self.build/"native-cli/bin/canonical-multibackend-compile", "#!/bin/sh\nexit 0\n", 0o755)
        for t in ("opt", "llc", "clang"):
            self.w(self.bin/t, "#!/bin/sh\nexit 0\n", 0o755)
        self.jdk = self.tmp/"jdk"
        self.w(self.jdk/"bin/java", "#!/bin/sh\n"
               "if [ \"$1\" = \"-version\" ]; then echo 'openjdk version \"25\" Temurin-25' >&2; fi\nexit 0\n", 0o755)
        self.log = self.tmp/"stub.log"

    @staticmethod
    def w(path, text, mode=None):
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
        if mode: path.chmod(mode)

    def git(self, *args):
        env = dict(os.environ, GIT_CONFIG_NOSYSTEM="1", GIT_AUTHOR_NAME="t",
                   GIT_AUTHOR_EMAIL="t@t", GIT_COMMITTER_NAME="t", GIT_COMMITTER_EMAIL="t@t")
        p = subprocess.run(["git", "-c", "init.defaultBranch=master", *args], cwd=self.repo,
                           env=env, capture_output=True, text=True, timeout=120, check=False)
        assert p.returncode == 0, p.stderr
        return p.stdout.strip()

    def run(self, args, **over):
        env = dict(os.environ)
        env["PATH"] = str(self.bin) + os.pathsep + env.get("PATH", "")
        env.update({"ENTRYPOINT_BUILD_ROOT": str(self.build), "JAVA_HOME": str(self.jdk),
                    "PERF_STUB_LOG": str(self.log), "GHC_JVM_EXE_GHC": str(self.exe)})
        for k in ("GHC_JVM_EXE", "GHC_JVM_USE_EXE_GHC", "GHC_JVM_PRODUCTION_BOOT_JAR",
                  "GHC_JVM_RTS_CLASSES", "GHC_JVM_BCPROV_JAR", "GHC_JVM_NATIVE_DIR",
                  "GHC_JVM_LICENSES_DIR"):
            env.pop(k, None)
        env.update(over)
        return subprocess.run([str(self.repo/"scripts"/"perf-wave.sh"), *args],
                              cwd=self.repo, env=env, capture_output=True, text=True,
                              timeout=180, check=False)

    def cleanup(self):
        shutil.rmtree(self.tmp, ignore_errors=True)


class PerfWave84Test(unittest.TestCase):
    def setUp(self): self.h = Harness()
    def tearDown(self): self.h.cleanup()

    def test_regression_default_production_without_legacy_receipt(self):
        h = self.h
        self.assertFalse((h.build/"boot-archive").exists())
        p = h.run([f"temurin@{h.head}", "warm", "--out-dir", str(h.tmp/"out")])
        self.assertEqual(p.returncode, 0, p.stderr)
        log = h.log.read_text()
        self.assertIn("--use-exe-ghc", log); self.assertNotIn("--no-use-exe-ghc", log)
        self.assertIn("GHC_JVM_USE_EXE_GHC=1", log)
        self.assertIn(f"GHC_JVM_PRODUCTION_BOOT_JAR={h.build}/production-boot.jar", log)
        self.assertIn("production-stage/rts-classes", log)

    def test_positive_dry_run_and_non_jvm_preserved(self):
        h = self.h
        p = h.run([f"temurin@{h.head}", "all", "--dry-run"])
        self.assertEqual(p.returncode, 0, p.stderr)
        self.assertIn("BACKEND_DRIVER=exe-ghc", p.stdout)
        self.assertIn("--use-exe-ghc", p.stdout)
        self.assertIn("production-boot.jar", p.stdout)
        self.assertFalse(h.log.exists())
        p = h.run([f"llvm@{h.head}", "warm", "--dry-run"])
        self.assertEqual(p.returncode, 0, p.stderr)
        self.assertIn("--targets llvm-pb", p.stdout)

    def test_negative_missing_pinned_exe_fails_closed(self):
        h = self.h
        p = h.run([f"temurin@{h.head}", "warm", "--out-dir", str(h.tmp/"out")],
                  GHC_JVM_EXE_GHC=str(h.tmp/"missing-ghc"))
        self.assertNotEqual(p.returncode, 0)
        self.assertIn("stage1 exe:ghc is not executable", p.stderr)
        self.assertFalse(h.log.exists())

    def test_negative_incomplete_rts_legacy_and_conflict(self):
        h = self.h
        empty = h.tmp/"empty-rts"; empty.mkdir()
        p = h.run([f"temurin@{h.head}", "warm", "--out-dir", str(h.tmp/"out")],
                  GHC_JVM_RTS_CLASSES=str(empty))
        self.assertNotEqual(p.returncode, 0)
        self.assertIn("incomplete exe-ghc production asset set", p.stderr)
        p = h.run([f"temurin@{h.head}", "warm", "--no-use-exe-ghc", "--out-dir", str(h.tmp/"out")])
        self.assertNotEqual(p.returncode, 0)
        self.assertIn("no boot-archive receipt", p.stderr)
        p = h.run([f"temurin@{h.head}", "warm", "--use-exe-ghc", "--no-use-exe-ghc"])
        self.assertNotEqual(p.returncode, 0)
        self.assertIn("conflicts", p.stderr)
        self.assertFalse(h.log.exists())
    def test_precedence_flag_over_env_and_bogus_refuses(self):
        h = self.h; p = h.run([f"temurin@{h.head}", "warm", "--use-exe-ghc", "--out-dir", str(h.tmp/"out")], GHC_JVM_USE_EXE_GHC="0")
        self.assertEqual(p.returncode, 0, p.stderr); self.assertIn("--use-exe-ghc", h.log.read_text()); self.assertIn("GHC_JVM_USE_EXE_GHC=1", h.log.read_text()); h.log.unlink()
        p = h.run([f"temurin@{h.head}", "warm", "--no-use-exe-ghc", "--out-dir", str(h.tmp/"out")], GHC_JVM_USE_EXE_GHC="1"); self.assertNotEqual(p.returncode, 0); self.assertIn("no boot-archive receipt", p.stderr); self.assertFalse(h.log.exists())
        for b in ("bogus", "yes", "true", "exe-ghc"): p = h.run([f"temurin@{h.head}", "warm", "--use-exe-ghc"], GHC_JVM_USE_EXE_GHC=b); self.assertNotEqual(p.returncode, 0, b); self.assertIn("must be '1' or '0'", p.stderr)
        self.assertFalse(h.log.exists())


if __name__ == "__main__":
    unittest.main()
