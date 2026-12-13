#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 bootpres98: prepare-boot-archive-data preservation triad.

Behavioural only via public `make prepare-boot-archive-data` with mock
production scripts in a tempdir. Regression: the old recipe published
with `rm -rf $$OUT` (destroying any pre-existing output), stamped the
unrelated testsuite-closure directory, and mutated under `make -n`
via its $(MAKE) line. Positive (+): a managed layout is replaced only
after its predecessor is preserved at a unique same-filesystem backup,
with no closure stamp. Negative (-): unknown entries, symlinks, a
regular-file output, heavy-build failure and dry-run fail closed
before publishing, leaving prior output byte-identical (rollback).
"""
from __future__ import annotations
import hashlib, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
SCRUB = ("PRODUCTION_BOOT_CAPTURE", "GHC_JVM_EXE_GHC", "EXE_GHC", "JAVA_HOME", "PRODUCTION_BOOT_DOCS_SH",
         "PRODUCTION_BOOT_JAR_SH", "PRODUCTION_BOOT_OUT", "GHC_JVM_GHC_LIBDIR",
         "GHC_PINNED_SRC", "GHC_JVM_SANDBOX_PROFILE", "PRODUCTION_BOOT_TIMEOUT")
DOCS_MOCK = """#!/bin/sh
set -eu
out=
while [ $# -gt 0 ]; do case "$1" in --out) out=$2; shift 2 ;; --out=*) out=${1#--out=}; shift ;; *) exit 9 ;; esac; done
[ -n "$out" ] || exit 9
mkdir -p "$out/docs"; printf '{}\\n' > "$out/GHC.Internal.Prim.Panic.jstg.json"
printf '{}\\n' > "$out/docs/GHC.Base.jstg.json"
"""
JAR_MOCK = """#!/bin/sh
set -eu
d=$(dirname "$0"); printf 'exe=%s\\n' "${GHC_JVM_EXE_GHC-}" > "$d/jar-env.txt"
out=
while [ $# -gt 0 ]; do case "$1" in --out) out=$2; shift 2 ;; --out=*) out=${1#--out=}; shift ;; *) exit 9 ;; esac; done
[ -n "$out" ] && [ ! -e "$out" ] || exit 9
[ ! -e "$d/jar-fail" ] || exit 5
printf 'production-jar-bytes\\n' > "$out"
"""
MANAGED = ("boot-archive.jar", "boot-archive.jar.sha256",
           "producer-evidence.txt", "production-boot-producer-receipt.sha256")
def snapshot(root):
    out = {}
    for p in sorted(root.rglob("*")):
        rel = str(p.relative_to(root))
        out[rel] = ("link", os.readlink(p)) if p.is_symlink() else \
            ("dir", "") if p.is_dir() else ("file", p.read_bytes())
    return out
class BootPres98PreservationTriadTest(unittest.TestCase):
    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory(prefix="bootpres98-")
        self.addCleanup(self._tmp.cleanup); self.dir = Path(self._tmp.name)
        self.build_root = self.dir / "build"; self.out = self.build_root / "boot-archive"
        self.exe = self.dir / "stage1-ghc"
        self.exe.write_text("#!/bin/sh\nexit 0\n"); self.exe.chmod(0o755)
        self.docs_sh, self.jar_sh = self.dir / "docs.sh", self.dir / "jar.sh"
        for path, text in ((self.docs_sh, DOCS_MOCK), (self.jar_sh, JAR_MOCK)):
            path.write_text(text); path.chmod(0o755)
        (self.dir / "libdir").mkdir(); (self.dir / "src").mkdir()
    def invoke(self, dry=False, capture=None):
        env = {k: v for k, v in os.environ.items() if k not in SCRUB}
        env.update(GHC_JVM_EXE_GHC=str(self.exe), PRODUCTION_BOOT_DOCS_SH=str(self.docs_sh),
                   PRODUCTION_BOOT_JAR_SH=str(self.jar_sh),
                   GHC_JVM_GHC_LIBDIR=str(self.dir / "libdir"), GHC_PINNED_SRC=str(self.dir / "src"))
        cmd = ["make", "--no-print-directory"] + (["-n"] if dry else []) + \
              ["prepare-boot-archive-data", f"BUILD_ROOT={self.build_root}"]
        if capture is not None:
            cmd.append(f"PRODUCTION_BOOT_CAPTURE={capture}")
        return subprocess.run(cmd, cwd=ROOT, env=env, capture_output=True, text=True, timeout=120)
    def test_regression_remote_capture_reaches_nested_make(self):
        capture = self.dir / "pixel inputs"
        result = self.invoke(capture=capture)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertTrue((capture / "docs/GHC.Base.jstg.json").is_file())
        self.assertTrue((capture / "GHC.Internal.Prim.Panic.jstg.json").is_file())
        before = snapshot(self.build_root)
        refused = self.invoke(capture=capture)
        self.assertNotEqual(refused.returncode, 0)
        self.assertIn("already exists", refused.stderr)
        self.assertEqual(snapshot(self.build_root), before)
    def leftovers(self):
        return [p.name for p in self.build_root.iterdir() if p.name.startswith(".boot-archive.")] \
            if self.build_root.exists() else []
    def backups(self):
        return sorted(self.build_root.glob(".boot-archive-backup.*")) if self.build_root.exists() else []
    def test_regression_unknown_output_refused_before_heavy_untouched(self):
        # Fail-first repro: old `rm -rf $$OUT` destroyed this tree.
        self.out.mkdir(parents=True)
        (self.out / "keep-me.txt").write_text("precious\n")
        (self.out / "boot-archive.jar").write_bytes(b"old-jar\n")
        before = snapshot(self.out); res = self.invoke()
        self.assertNotEqual(res.returncode, 0); self.assertIn("unknown entry", res.stderr)
        self.assertEqual(snapshot(self.out), before)
        self.assertFalse((self.dir / "jar-env.txt").exists())  # heavy never ran
        self.assertEqual(self.leftovers(), []); self.assertEqual(self.backups(), [])
    def test_negative_symlink_output_entry_and_file_output_refused(self):
        target = self.dir / "elsewhere"; target.mkdir()
        (target / "data.txt").write_text("elsewhere\n"); self.build_root.mkdir(parents=True)
        self.out.symlink_to(target, target_is_directory=True); res = self.invoke()
        self.assertNotEqual(res.returncode, 0); self.assertTrue(self.out.is_symlink())
        self.assertEqual((target / "data.txt").read_text(), "elsewhere\n")
        self.assertFalse((self.dir / "jar-env.txt").exists()); self.out.unlink()
        self.out.mkdir(); (self.out / "producer-evidence.txt").write_text("old\n")
        (self.out / "boot-archive.jar").symlink_to(target / "data.txt")
        before = snapshot(self.out); res = self.invoke()
        self.assertNotEqual(res.returncode, 0); self.assertEqual(snapshot(self.out), before)
        self.assertFalse((self.dir / "jar-env.txt").exists())
        shutil.rmtree(self.out); self.out.write_text("not a dir\n"); res = self.invoke()
        self.assertNotEqual(res.returncode, 0); self.assertEqual(self.out.read_text(), "not a dir\n")
        self.assertFalse((self.dir / "jar-env.txt").exists())
    def test_positive_managed_layout_replaced_with_backup_no_closure_stamp(self):
        res = self.invoke(); self.assertEqual(res.returncode, 0, res.stderr)
        self.assertFalse((self.build_root / "testsuite-closure").exists())
        (self.out / ".boot-epoch.sha256").write_text("old-epoch")
        old = {n: (self.out / n).read_bytes() for n in MANAGED}
        closure = self.build_root / "testsuite-closure"; closure.mkdir()
        (closure / "sentinel.txt").write_text("closure-sentinel\n")
        self.exe.write_text("#!/bin/sh\nexit 0 # v2\n"); self.exe.chmod(0o755)
        res = self.invoke(); self.assertEqual(res.returncode, 0, res.stderr)
        self.assertNotEqual((self.out / "producer-evidence.txt").read_bytes(), old["producer-evidence.txt"])
        self.assertEqual(sorted(p.name for p in self.out.iterdir()), sorted(MANAGED))
        backups = self.backups(); self.assertEqual(len(backups), 1, backups)
        preserved = backups[0] / "boot-archive"
        self.assertEqual({n: (preserved / n).read_bytes() for n in MANAGED}, old)
        self.assertEqual(snapshot(closure), {"sentinel.txt": ("file", b"closure-sentinel\n")})
    def test_negative_heavy_failure_rolls_back_managed_output(self):
        self.assertEqual(self.invoke().returncode, 0); before = snapshot(self.out)
        (self.dir / "jar-fail").write_text("x"); res = self.invoke()
        self.assertNotEqual(res.returncode, 0); self.assertEqual(snapshot(self.out), before)
        self.assertEqual(self.leftovers(), []); self.assertEqual(self.backups(), [])
    def test_regression_dry_run_mutates_nothing(self):
        # Fail-first repro: $(MAKE) line executed under `make -n`.
        self.out.mkdir(parents=True); (self.out / "keep-me.txt").write_text("precious\n")
        before = snapshot(self.build_root); res = self.invoke(dry=True)
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("dry-run", (res.stderr + res.stdout).lower())
        self.assertEqual(snapshot(self.build_root), before)
        self.assertFalse((self.dir / "jar-env.txt").exists()); self.assertEqual(self.leftovers(), [])
if __name__ == "__main__":
    unittest.main()
