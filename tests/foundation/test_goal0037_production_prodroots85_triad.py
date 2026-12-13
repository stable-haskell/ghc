#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: shared production-stage discovery helper.

``entry_resolve_production_assets`` now does the exe:ghc discovery
formerly copied in nofib.sh/perf-wave.sh; wrappers keep their own
fail-closed validation and dry-run gating. Regression: helper under
`set -u` (bash 3.2) unstaged resolves empty (no unbound arrays).
Positive (+): staged production-stage + stage1 resolves via helper
and both --dry-run outputs; relative env pin wins verbatim.
Negative (-): unstaged, nofib --dry-run refuses on missing stage1
and perf-wave refuses before creating any output directory.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
BASH = "/bin/bash" if os.access("/bin/bash", os.X_OK) else "bash"
ENV0 = {k: v for k, v in os.environ.items() if not k.startswith(("GHC_JVM_", "ENTRYPOINT_"))}
GIT_ENV = dict(ENV0, GIT_CONFIG_NOSYSTEM="1", GIT_AUTHOR_NAME="t", GIT_AUTHOR_EMAIL="t@t",
               GIT_COMMITTER_NAME="t", GIT_COMMITTER_EMAIL="t@t")


def run(cmd, cwd, env):
    return subprocess.run(cmd, cwd=str(cwd), env=env, capture_output=True,
                          text=True, timeout=120)


def git(cwd, *args):
    p = run(["git", "-c", "init.defaultBranch=master", *args], cwd, GIT_ENV)
    assert p.returncode == 0, p.stderr
    return p.stdout.strip()


def write(path, body="x\n", mode=0o644):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(body, encoding="utf-8")
    path.chmod(mode)
    return path


class Harness:
    def __init__(self, staged=True):
        self.tmp = Path(tempfile.mkdtemp(prefix="prodroots85-"))
        self.repo = self.tmp / "repo"; self.repo.mkdir()
        (self.repo / "scripts").symlink_to(SCRIPTS, target_is_directory=True)
        self.build = self.tmp / "build"; self.bin = self.tmp / "bin"
        self.bin.mkdir()
        write(self.bin / "df", "#!/bin/sh\n"
              "echo 'Filesystem 1024-blocks Used Available Capacity Mounted on'\n"
              "echo '/dev/x 999999999 1 999999998 1% /'\n", 0o755)
        jdk = self.tmp / "jdk"
        write(jdk / "bin" / "java", "#!/bin/sh\n[ \"$1\" = \"-version\" ] && "
              "echo 'Temurin-25.0.3 25' >&2\nexit 0\n", 0o755)
        self.stage = self.build / "production-stage"
        self.boot_jar = self.build / "production-boot.jar"
        self.stage1 = self.repo / ".build" / "goal0037" / "stage1" / "ghc"
        if staged:
            for rel in ("rts-classes/ghcjvm/rts/JarMain.class",
                        "deps/bcprov-jdk18on-1.83.jar",
                        "nativedir/native.json", "licenses/LICENSE"):
                write(self.stage / rel, "{}\n" if rel.endswith("native.json") else "x\n")
            write(self.boot_jar)
            write(self.stage1, "#!/bin/sh\nexit 0\n", 0o755)
        git(self.repo, "init", "-q"); git(self.repo, "add", "-A"); git(self.repo, "commit", "-qm", "init")
        self.head = git(self.repo, "rev-parse", "HEAD")
        self.env = dict(GIT_ENV, PATH=f"{self.bin}:{GIT_ENV['PATH']}", JAVA_HOME=str(jdk),
                        ENTRYPOINT_BUILD_ROOT=str(self.build), TMPDIR=str(self.tmp / "tmpd"))
        (self.tmp / "tmpd").mkdir()

    def cleanup(self): shutil.rmtree(self.tmp, ignore_errors=True)

    def helper(self, extra=None):
        snippet = (f'source "{SCRIPTS}/_entrypoint_common.sh"; '
                   'entry_resolve_production_assets "$1"; '
                   'printf "EXE=%s\\nBOOT=%s\\nRTS=%s\\nBC=%s\\nNAT=%s\\nLIC=%s\\n" '
                   '"$ENTRY_PROD_EXE_GHC" "$ENTRY_PROD_BOOT_JAR" "$ENTRY_PROD_RTS_CLASSES" '
                   '"$ENTRY_PROD_BCPROV_JAR" "$ENTRY_PROD_NATIVE_DIR" "$ENTRY_PROD_LICENSES_DIR"')
        return run([BASH, "-u", "-c", snippet, "bash", str(self.repo)],
                   self.repo, dict(self.env, **(extra or {})))

    def wrapper(self, name, args, extra=None):
        return run([BASH, str(self.repo / "scripts" / name), *args],
                   self.repo, dict(self.env, **(extra or {})))


class Triad(unittest.TestCase):
    def setUp(self):
        self.h = Harness()

    def tearDown(self):
        self.h.cleanup()

    def test_regression_empty_discovery_under_set_u(self):
        h = Harness(staged=False)
        try:
            for name in ("nofib.sh", "perf-wave.sh"):
                self.assertIn("set -euo pipefail",
                              (SCRIPTS / name).read_text().splitlines(), name)
            p = h.helper()
            self.assertEqual(p.returncode, 0, p.stderr)
            self.assertIn("EXE=\nBOOT=\nRTS=\nBC=\nNAT=\nLIC=\n", p.stdout)
        finally:
            h.cleanup()

    def test_positive_staged_discovery_both_wrappers(self):
        h = self.h
        p = h.helper()
        self.assertEqual(p.returncode, 0, p.stderr)
        for needle in (f"EXE={h.stage1}\n", f"BOOT={h.boot_jar}\n",
                       f"RTS={h.stage}/rts-classes\n",
                       f"BC={h.stage}/deps/bcprov-jdk18on-1.83.jar\n",
                       f"NAT={h.stage}/nativedir\n",
                       f"LIC={h.stage}/licenses\n"):
            self.assertIn(needle, p.stdout)
        p = h.helper({"GHC_JVM_BCPROV_JAR": "rel/bc.jar"})
        self.assertIn(f"BC={h.repo}/rel/bc.jar\n", p.stdout)
        p = h.wrapper("nofib.sh", [f"temurin@{h.head}", "fast", "--dry-run", "--allow-dirty"])
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        self.assertIn(f"GHC_JVM_PRODUCTION_BOOT_JAR={h.boot_jar}", p.stdout)
        self.assertIn(f"GHC_JVM_RTS_CLASSES={h.stage}/rts-classes", p.stdout)
        self.assertIn("--use-exe-ghc", p.stdout)
        p = h.wrapper("perf-wave.sh", [f"temurin@{h.head}", "all", "--dry-run", "--allow-dirty"])
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        self.assertIn(f"GHC_JVM_PRODUCTION_BOOT_JAR={h.boot_jar}", p.stdout)
        self.assertIn("--mode cold", p.stdout)
        self.assertIn("--mode warm", p.stdout)
        self.assertIn("--use-exe-ghc", p.stdout)

    def test_negative_unstaged_refuses_before_runner(self):
        h = Harness(staged=False)
        try:
            p = h.wrapper("nofib.sh", [f"temurin@{h.head}", "fast", "--dry-run", "--allow-dirty"])
            self.assertNotEqual(p.returncode, 0, p.stdout)
            self.assertIn("stage1 exe:ghc is not executable", p.stdout + p.stderr)
            self.assertNotIn("dry-run (nothing executed)", p.stdout)
            out = h.tmp / "tmpd/perf-wave-out/wave-temurin-all"
            p = h.wrapper("perf-wave.sh", [f"temurin@{h.head}", "all", "--allow-dirty"])
            self.assertNotEqual(p.returncode, 0, p.stdout)
            self.assertIn("exe-ghc production lane but stage1 exe:ghc "
                          "is not executable", p.stdout + p.stderr)
            self.assertFalse(out.exists())
        finally:
            h.cleanup()


if __name__ == "__main__": unittest.main()
