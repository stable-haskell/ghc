#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 arch90: prepare-boot-archive(-data) production triad.

Behavioural only via public `make prepare-boot-archive-data` /
`make prepare-boot-archive` with mock production docs/jar scripts in a
tempdir (no real exe:ghc/JVM build). Regression (fail-first on the old
recipe): the old data build demanded demo-bootlib index +
ghc-jvm-compiler.jar/rts.jar/bcprov and ran the retired Java bootstrap
ghcjvm.compiler.Main; the repointed build needs only an executable
exe:ghc and delegates to production-boot-jar. Positive (+): production
jar published with production producer evidence/receipt bound to the
exe and archive hashes; no legacy boot-archive-manifest/2 manifest or
legacy producer receipt is emitted or claimed. Negative (-): missing
or non-executable exe, production build failure, and the retired
legacy native-receipt mint all fail closed with nothing published as
validated.
"""
from __future__ import annotations

import hashlib, os, subprocess, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRUB = ("GHC_JVM_EXE_GHC", "EXE_GHC", "JAVA_HOME", "PRODUCTION_BOOT_DOCS_SH",
         "PRODUCTION_BOOT_JAR_SH", "PRODUCTION_BOOT_OUT", "GHC_JVM_GHC_LIBDIR",
         "GHC_PINNED_SRC", "GHC_JVM_SANDBOX_PROFILE", "PRODUCTION_BOOT_TIMEOUT")

DOCS_MOCK = """#!/bin/sh
set -eu
out=
while [ $# -gt 0 ]; do case "$1" in --out) out=$2; shift 2 ;; --out=*) out=${1#--out=}; shift ;; *) exit 9 ;; esac; done
[ -n "$out" ] || exit 9
[ ! -e "$(dirname "$0")/docs-fail" ] || exit 3
mkdir -p "$out/docs"
printf '{}\\n' > "$out/GHC.Internal.Prim.Panic.jstg.json"
printf '{}\\n' > "$out/docs/GHC.Base.jstg.json"
"""

JAR_MOCK = """#!/bin/sh
set -eu
d=$(dirname "$0")
printf 'exe=%s\\n' "${GHC_JVM_EXE_GHC-}" > "$d/jar-env.txt"
out=
while [ $# -gt 0 ]; do case "$1" in --out) out=$2; shift 2 ;; --out=*) out=${1#--out=}; shift ;; *) exit 9 ;; esac; done
[ -n "$out" ] && [ ! -e "$out" ] || exit 9
[ ! -e "$d/jar-fail" ] || exit 5
printf 'production-jar-bytes\\n' > "$out"
"""


def sha256(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


class ProductionArch90BootArchiveTriadTest(unittest.TestCase):
    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory(prefix="arch90-")
        self.addCleanup(self._tmp.cleanup)
        self.dir = Path(self._tmp.name)
        self.build_root = self.dir / "build"
        self.out = self.build_root / "boot-archive"
        self.exe = self.dir / "stage1-ghc"
        self.exe.write_text("#!/bin/sh\nexit 0\n"); self.exe.chmod(0o755)
        self.docs_sh, self.jar_sh = self.dir / "docs.sh", self.dir / "jar.sh"
        for path, text in ((self.docs_sh, DOCS_MOCK), (self.jar_sh, JAR_MOCK)):
            path.write_text(text); path.chmod(0o755)
        (self.dir / "libdir").mkdir(); (self.dir / "src").mkdir()

    def invoke(self, target="prepare-boot-archive-data", exe=None):
        env = {k: v for k, v in os.environ.items() if k not in SCRUB}
        if exe is not None:
            env["GHC_JVM_EXE_GHC"] = str(exe)
        env.update(PRODUCTION_BOOT_DOCS_SH=str(self.docs_sh),
                   PRODUCTION_BOOT_JAR_SH=str(self.jar_sh),
                   GHC_JVM_GHC_LIBDIR=str(self.dir / "libdir"),
                   GHC_PINNED_SRC=str(self.dir / "src"))
        cmd = ["make", "--no-print-directory", target, f"BUILD_ROOT={self.build_root}"]
        return subprocess.run(cmd, cwd=ROOT, env=env, capture_output=True, text=True, timeout=120)

    def test_regression_positive_production_only_no_legacy_inputs(self):
        # Fail-first repro: no demo-bootlib index, no compiler/rts/bcprov
        # jars and no JAVA_HOME exist here; the old Java-bootstrap recipe
        # exited 2 demanding them. The production build must succeed.
        self.assertFalse((self.build_root / "demo-bootlib").exists())
        self.assertFalse((self.build_root / "jvm" / "ghc-jvm-compiler.jar").exists())
        res = self.invoke(exe=self.exe)
        self.assertEqual(res.returncode, 0, res.stderr)
        jar = self.out / "boot-archive.jar"
        self.assertEqual(jar.read_bytes(), b"production-jar-bytes\n")
        evidence = (self.out / "producer-evidence.txt").read_text()
        self.assertIn("producer=production-boot-jar", evidence)
        self.assertIn(f"exe_ghc_sha256: {sha256(self.exe)}", evidence)
        self.assertIn(f"archive_sha256: {sha256(jar)}", evidence)
        self.assertNotIn("reference-java-bootstrap", evidence)
        self.assertNotIn("ghcjvm.compiler.Main", evidence)
        self.assertEqual((self.out / "boot-archive.jar.sha256").read_text().strip(), sha256(jar))
        receipt = self.out / "production-boot-producer-receipt.sha256"
        self.assertEqual(receipt.read_text().strip(), sha256(self.out / "producer-evidence.txt"))
        # Obsolete legacy format is separate: never emitted, never claimed.
        for legacy in ("boot-archive-manifest.json", "boot-archive-producer-receipt.sha256",
                       "boot-native-receipt.json", "bootlib.index.json"):
            self.assertFalse((self.out / legacy).exists(), legacy)
        self.assertEqual((self.dir / "jar-env.txt").read_text().strip(), f"exe={self.exe}")
        self.assertEqual(sorted(p.name for p in self.out.iterdir()),
                         ["boot-archive.jar", "boot-archive.jar.sha256",
                          "producer-evidence.txt", "production-boot-producer-receipt.sha256"])

    def test_negative_missing_exe_refused_no_output(self):
        res = self.invoke(exe=None)
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("GHC_JVM_EXE_GHC", res.stderr)
        self.assertFalse(self.out.exists())

    def test_negative_non_executable_exe_refused_no_output(self):
        self.exe.chmod(0o644)
        res = self.invoke(exe=self.exe)
        self.assertNotEqual(res.returncode, 0)
        self.assertFalse(self.out.exists())
        self.assertFalse((self.dir / "jar-env.txt").exists())

    def test_negative_production_build_failure_publishes_nothing(self):
        (self.dir / "jar-fail").write_text("x")
        res = self.invoke(exe=self.exe)
        self.assertNotEqual(res.returncode, 0)
        self.assertFalse(self.out.exists())
        leftovers = [p.name for p in self.build_root.iterdir()
                     if p.name.startswith(".boot-archive.")] if self.build_root.exists() else []
        self.assertEqual(leftovers, [])

    def test_negative_prepare_boot_archive_refuses_legacy_mint(self):
        res = self.invoke(target="prepare-boot-archive", exe=self.exe)
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("legacy", res.stderr.lower())
        self.assertIn("obsolete", res.stderr.lower())
        # Data prerequisite built the production archive, but no legacy or
        # native receipt was minted or claimed valid.
        self.assertTrue((self.out / "boot-archive.jar").is_file())
        self.assertFalse((self.out / "boot-native-receipt.json").exists())
        self.assertFalse((self.out / "boot-archive-manifest.json").exists())
        self.assertFalse((self.out / "boot-archive-producer-receipt.sha256").exists())


if __name__ == "__main__":
    unittest.main()
