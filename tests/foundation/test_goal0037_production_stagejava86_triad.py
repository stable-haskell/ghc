#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 stagejava86 triad for scripts/build_production_rts.sh.

Behavioral fixture (temp parent owns staging; fake javac on the public
JAVA_HOME path records argv instead of compiling). Regression: the only
production RTS leg was the Python jvm_module_build_fast.py, so a pure
shell caller could not build RTS classes without Python, and a naive
shell leg could overwrite/follow an existing --out. (+): a new absolute
--out receives exactly the compiled classes with the exact rts javac
argv over every real jvm/rts/src/**/*.java, and no jar. (-): existing
dir, symlink, relative --out, bcprov hash mismatch/missing, javac
failure, and unknown flags fail closed, publish nothing, preserve any
sentinel byte-for-byte, and leave no staging behind.
"""
from __future__ import annotations

import hashlib, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "build_production_rts.sh"
def sha256(p: Path) -> str:
    return hashlib.sha256(p.read_bytes()).hexdigest()
def snapshot(d: Path) -> dict[str, str]:
    return {str(p.relative_to(d)): sha256(p) for p in sorted(d.rglob("*")) if p.is_file()}
FAKE_JAVAC = """#!/bin/sh
printf '%s\\n' "$@" >> "$FAKE_JAVAC_LOG"
if [ "${FAKE_JAVAC_FAIL:-}" = "1" ]; then exit 3; fi
out=""; prev=""
for a in "$@"; do if [ "$prev" = "-d" ]; then out="$a"; fi; prev="$a"; done
mkdir -p "$out/ghcjvm/rts"
printf fake-jar-main > "$out/ghcjvm/rts/JarMain.class"
printf fake-code > "$out/ghcjvm/rts/Code.class"
"""
class Fixture:
    def __init__(self, tc: unittest.TestCase) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="prod-stagejava86-"))
        tc.addCleanup(lambda: shutil.rmtree(self.tmp, ignore_errors=True))
        self.parent = self.tmp / "stage-parent"; self.parent.mkdir(parents=True)
        self.out = self.parent / "rts-classes"
        self.bcprov = self.tmp / "bcprov-fixture.jar"
        shutil.copyfile(os.environ.get("G37_BCPROV_JAR", ROOT / ".build/deps/bcprov-jdk18on-1.83.jar"), self.bcprov)
        self.fakebin = self.tmp / "bin"; self.fakebin.mkdir()
        self.javac = self.fakebin / "javac"
        self.javac.write_text(FAKE_JAVAC); self.javac.chmod(0o755)
        self.log = self.tmp / "javac-argv.log"
    def run(self, out=None, bcprov=None, fail=False, extra=()):
        args = ["bash", str(SCRIPT), "--out", str(self.out if out is None else out),
                "--bcprov-jar", str(self.bcprov if bcprov is None else bcprov),
                *extra]
        env = {**os.environ, "JAVA_HOME": str(self.tmp), "FAKE_JAVAC_LOG": str(self.log)}
        if fail: env["FAKE_JAVAC_FAIL"] = "1"
        return subprocess.run(args, capture_output=True, text=True, env=env, timeout=60)
    def leftovers(self) -> list[str]:
        return sorted(p.name for p in self.parent.glob(".build-production-rts.*"))
    def argv(self) -> list[str]:
        return self.log.read_text().splitlines()
class TestProductionStagejava86Triad(unittest.TestCase):
    def test_regression_existing_out_and_symlink_preserved(self) -> None:
        fx = Fixture(self)
        fx.out.mkdir(parents=True)
        (fx.out / "sentinel.txt").write_text("keep-me\n")
        before = snapshot(fx.out)
        r = fx.run()
        self.assertNotEqual(r.returncode, 0)
        self.assertIn("already exists", r.stderr)
        self.assertEqual(snapshot(fx.out), before)
        self.assertFalse(fx.log.exists())
        self.assertEqual(fx.leftovers(), [])
        target = fx.tmp / "link-target"; target.mkdir()
        (target / "sentinel.txt").write_text("keep-me-too\n")
        link = fx.parent / "rts-link"; link.symlink_to(target, target_is_directory=True)
        r = fx.run(out=link)
        self.assertNotEqual(r.returncode, 0)
        self.assertTrue(link.is_symlink())
        self.assertEqual((target / "sentinel.txt").read_text(), "keep-me-too\n")
        self.assertFalse(fx.log.exists())
        self.assertEqual(fx.leftovers(), [])

    def test_positive_exact_argv_classes_no_jar(self) -> None:
        fx = Fixture(self)
        r = fx.run()
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual((fx.out / "ghcjvm/rts/JarMain.class").read_bytes(), b"fake-jar-main")
        self.assertEqual((fx.out / "ghcjvm/rts/Code.class").read_bytes(), b"fake-code")
        self.assertEqual(list(fx.out.rglob("*.jar")), [])
        self.assertEqual(fx.leftovers(), [])
        self.assertIn("class_files=2", r.stdout)
        argv = fx.argv()
        expected_sources = [str(p) for p in sorted(
            (ROOT / "jvm/rts/src").rglob("*.java"), key=lambda p: p.as_posix()) if p.is_file()]
        self.assertGreater(len(expected_sources), 0)
        self.assertEqual(argv[:7], ["-J-Xmx1g", "-J-XX:ActiveProcessorCount=4",
                                    "--release", "25", "-Xlint:all", "-Werror", "-d"])
        stage_classes = argv[7]
        self.assertTrue(stage_classes.startswith(str(fx.parent) + "/.build-production-rts."),
                        stage_classes)
        self.assertTrue(stage_classes.endswith("/classes"), stage_classes)
        self.assertEqual(argv[8:11], ["-cp", str(fx.bcprov), expected_sources[0]])
        self.assertEqual(argv[10:], expected_sources)

    def test_negative_relative_out_missing_parent_and_unknown_flag(self) -> None:
        fx = Fixture(self)
        r = fx.run(out=Path("relative-rts-classes"))
        self.assertNotEqual(r.returncode, 0)
        self.assertIn("must be an absolute path", r.stderr)
        self.assertFalse((Path.cwd() / "relative-rts-classes").exists())
        r = fx.run(out=fx.parent / "no-such-parent" / "rts-classes")
        self.assertNotEqual(r.returncode, 0)
        self.assertIn("caller owns the staging parent", r.stderr)
        self.assertFalse((fx.parent / "no-such-parent").exists())
        r = fx.run(extra=("--bogus-flag",))
        self.assertNotEqual(r.returncode, 0)
        self.assertFalse(fx.out.exists())
        self.assertFalse(fx.log.exists())
        self.assertEqual(fx.leftovers(), [])

    def test_negative_bcprov_hash_missing_and_symlink(self) -> None:
        fx = Fixture(self)
        fx.bcprov.write_bytes(b"tampered")
        r = fx.run()
        self.assertNotEqual(r.returncode, 0)
        self.assertIn("pinned artifact required", r.stderr)
        r = fx.run(bcprov=fx.tmp / "missing-bcprov.jar")
        self.assertNotEqual(r.returncode, 0)
        link = fx.tmp / "bcprov-link.jar"; link.symlink_to(fx.bcprov)
        r = fx.run(bcprov=link)
        self.assertNotEqual(r.returncode, 0)
        self.assertIn("not a symlink", r.stderr)
        self.assertFalse(fx.out.exists())
        self.assertFalse(fx.log.exists())
        self.assertEqual(fx.leftovers(), [])

    def test_negative_javac_failure_publishes_nothing(self) -> None:
        fx = Fixture(self)
        r = fx.run(fail=True)
        self.assertNotEqual(r.returncode, 0)
        self.assertIn("javac failed", r.stderr)
        self.assertTrue(fx.log.exists())
        self.assertFalse(fx.out.exists())
        self.assertEqual(fx.leftovers(), [])

if __name__ == "__main__":
    unittest.main()
