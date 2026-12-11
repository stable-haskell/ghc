#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""w280-s5c triad: perf-wave preflight (job-1808/1809 RCA class).
Regression: ambient other-flavor JAVA_HOME hard-failed the graal
leg (``all`` needs both flavors); Temurin-21 passed by path
substring; boot freshness missed boot-snapshot receipts.
Positive (+): matching JAVA_HOME wins; a jsonschema nix python
beats system python3. Negative (-): no JDK/python/receipt.
"""

from __future__ import annotations

import os, shutil, stat, subprocess, tempfile, unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
COMMON = REPO / "scripts" / "_entrypoint_common.sh"


def write_exe(path: Path, body: str) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(body, encoding="utf-8")
    path.chmod(path.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP)
    return path


def make_jdk(root: Path, name: str, banner: str) -> Path:
    java = write_exe(root / name / "bin" / "java",
                     '#!/bin/sh\nif [ "$1" = "-version" ]; then echo "'
                     + banner + '" >&2; exit 0; fi\nexit 0\n')
    return java.parent.parent


def make_python(root: Path, ok: bool) -> Path:
    return write_exe(root / "python3", '#!/bin/sh\ncase "$*" in '
                     '*jsonschema*) exit ' + ("0" if ok else "1")
                     + ";; esac\nexit 0\n")


class Harness:
    def __init__(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="w280-"))
        self.repo = self.tmp / "repo"
        (self.repo / "jvm").mkdir(parents=True)
        (self.repo / "README").write_text("x\n", encoding="utf-8")
        self.build = self.tmp / "build"
        (self.build / "boot-archive").mkdir(parents=True)
        env = dict(os.environ, GIT_CONFIG_NOSYSTEM="1",
                   GIT_AUTHOR_NAME="t", GIT_AUTHOR_EMAIL="t@t",
                   GIT_COMMITTER_NAME="t", GIT_COMMITTER_EMAIL="t@t")
        git = ["git", "-c", "init.defaultBranch=main", "-c", "user.name=t",
               "-c", "user.email=t@t"]
        for a in (["init", "-q"], ["add", "-A"], ["commit", "-qm", "x"]):
            subprocess.run(git + a, cwd=self.repo, env=env, check=True,
                           capture_output=True, timeout=60)
        self.head = subprocess.run(
            git + ["rev-parse", "HEAD"], cwd=self.repo, env=env, check=True,
            capture_output=True, text=True).stdout.strip()
        self.temurin = make_jdk(self.tmp, "temurin-25", 'openjdk "25.0.3" Temurin-25.0.3')
        self.graal = make_jdk(self.tmp, "graalvm-25", 'openjdk "25" GraalVM 25+2')

    def cleanup(self) -> None:
        shutil.rmtree(self.tmp, ignore_errors=True)

    def sh(self, snippet: str, extra: dict | None = None):
        env = {"PATH": "/usr/bin:/bin", "HOME": str(self.tmp),
               "ENTRYPOINT_BUILD_ROOT": str(self.build),
               "ENTRYPOINT_BOOT_SNAPSHOTS": "",
               "ENTRYPOINT_NIX_STORE": str(self.tmp / "nostore"),
               "ENTRYPOINT_JVM_DIR": str(self.tmp / "nojvm")}
        env.update(extra or {})
        return subprocess.run(["bash", "-c", f'. "{COMMON}"; {snippet}'],
                              cwd=self.repo, env=env, capture_output=True,
                              text=True, timeout=60)


class Triad(unittest.TestCase):
    def setUp(self) -> None:
        self.h = Harness()

    def tearDown(self) -> None:
        self.h.cleanup()


    def test_regression_mismatched_java_home_falls_through(self):
        h = self.h
        proc = h.sh("entry_resolve_jdk graal", {"JAVA_HOME": str(h.temurin),
                     "PATH": str(h.graal / "bin") + ":/usr/bin:/bin"})
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.strip(), str(h.graal))

    def test_regression_wrong_major_java_home_rejected(self):
        h = self.h
        jdk21 = make_jdk(h.tmp, "temurin-21",
                         'openjdk version "21.0.5" Temurin-21.0.5')
        proc = h.sh("entry_resolve_jdk temurin", {"JAVA_HOME": str(jdk21),
                     "PATH": str(h.temurin / "bin") + ":/usr/bin:/bin"})
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.strip(), str(h.temurin))

    def test_positive_matching_java_home_and_nix_python(self):
        h = self.h
        bad = make_python(h.tmp / "sys", ok=False)
        good = make_python(h.tmp / "nix", ok=True)
        proc = h.sh("entry_resolve_jdk temurin", {"JAVA_HOME": str(h.temurin)})
        self.assertEqual(proc.stdout.strip(), str(h.temurin))
        proc = h.sh("entry_resolve_python", {"PATH": str(bad.parent) + ":/usr/bin:/bin",
                     "PYTHON": str(good)})
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.strip(), str(good))

    def test_positive_boot_discover_snapshot_and_commit_pin(self):
        h = self.h
        snap = h.tmp / "d3-boot-snap"
        snap.mkdir()
        (snap / "validation-receipt.json").write_text(
            '{"commit": "%s"}\n' % h.head, encoding="utf-8")
        proc = h.sh("entry_check_jvm_build_fresh", {"ENTRYPOINT_BOOT_SNAPSHOTS": str(snap)})
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("boot-snap", proc.stderr)

    def test_negative_no_jdk_anywhere_fails_closed(self):
        proc = self.h.sh("entry_resolve_jdk temurin", {"JAVA_HOME": "/nonexistent-jdk-25"})
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("JAVA_HOME", proc.stderr)
        self.assertIn("no bin/java", proc.stderr)
        self.assertIn("temurin 25 JDK", proc.stderr)

    def test_negative_no_jsonschema_python_and_stale_boot(self):
        h = self.h
        bad = make_python(h.tmp / "bin", ok=False)
        proc = h.sh("entry_resolve_python", {"PATH": str(bad.parent) + ":/usr/bin:/bin"})
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("jsonschema", proc.stderr)
        receipt = h.build / "boot-archive" / "validation-receipt.json"
        receipt.write_text('{"commit": "pending"}\n', encoding="utf-8")
        (h.repo / "jvm" / "new.java").write_text("// x\n", encoding="utf-8")
        os.utime(receipt, (1000000000, 1000000000))
        proc = h.sh("entry_check_jvm_build_fresh")
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("stale build", proc.stderr)

if __name__ == "__main__":
    unittest.main()
