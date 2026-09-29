# SPDX-License-Identifier: Apache-2.0
"""Device v3: wrong-behaviour mutants go RED under ghcjvm.rts.DeviceCheck.

Each patch under scripts/rts_mutations/device-*.patch is applied to a
scratch export of jvm/rts (production tree untouched), rebuilt with host
javac (--release 25 -Xlint:all -Werror, mirroring
scripts/rts_mutation_check.py), and run against ghcjvm.rts.DeviceCheck. The
mutant is killed only when DeviceCheck exits non-zero AND prints the named
FAIL line. Patches must be a single hunk touching only Main.java or the new
Device* shims. FAMILY-CHECKS item 4; the rts_mutation_check.py MUTANTS table
is a shared file owned by the governor (fold-in recorded as follow-up), so
this suite carries its own table and loop.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PATCH_DIR = ROOT / "scripts" / "rts_mutations"

# Mutant -> FAIL substring that must appear with a non-zero exit.
MUTANTS: dict[str, str] = {
    "device-write-route-fd2": "FAIL write: fd2 bytes reach stderr",
    "device-write-badfd-errno": "FAIL write: bad fd returns -1 with EBADF",
    "device-write-epipe-ebadf": "FAIL write: errno mapping vectors",
    "device-write-default-epipe": "FAIL write: errno mapping vectors",
    "device-isatty-pipe-tty": "FAIL isatty: piped fds answer 0 with ENOTTY",
    "device-fdready-write-zero": "FAIL fdready: write-poll fd1 answers 1",
    "device-locale-ascii": "FAIL locale: NUL-terminated UTF-8",
    "device-boundthreads-false": "FAIL boundthreads: threaded profile",
    "device-errno-zero": "FAIL errno: thread-local",
    "device-errno-nobind": "FAIL errno: per-fiber cells across a scheduler yield",
    "device-exit-noflush": "FAIL exit: hsExit flushes stdout and stderr",
    "device-exit-done-noflush": "FAIL exit: DONE path flushes stdout and stderr",
}

ALLOWED_PREFIXES = (
    "jvm/rts/src/ghcjvm/rts/Device",
    "jvm/rts/src/ghcjvm/rts/Main.java",
)


def build_root() -> Path:
    raw = os.environ.get("BUILD_ROOT")
    if raw:
        p = Path(raw)
        return p if p.is_absolute() else ROOT / p
    return ROOT / ".build"


def java_tool(name: str) -> str:
    home = os.environ.get("JAVA_HOME")
    assert home, "JAVA_HOME is not set"
    return str(Path(home) / "bin" / name)


class DeviceMutations(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        missing = [name for name in MUTANTS if not (PATCH_DIR / f"{name}.patch").is_file()]
        assert not missing, f"missing patches: {missing}"
        cls.br = build_root()
        rts, rts_test = cls.br / "jvm" / "rts", cls.br / "jvm" / "rts-test"
        assert rts.is_dir(), f"RTS classes missing: {rts}"
        assert rts_test.is_dir(), f"RTS test classes missing: {rts_test}"

    def test_mutant_table_is_not_empty(self) -> None:
        self.assertGreaterEqual(len(MUTANTS), 8)

    def test_mutant_table_matches_device_patches_on_disk(self) -> None:
        on_disk = {p.stem for p in PATCH_DIR.glob("device-*.patch")}
        self.assertEqual(set(MUTANTS), on_disk)

    def test_patches_are_single_hunk_and_slice_local(self) -> None:
        for name in MUTANTS:
            with self.subTest(mutant=name):
                text = (PATCH_DIR / f"{name}.patch").read_text(encoding="utf-8")
                self.assertTrue(text, "empty patch")
                hunks = [ln for ln in text.splitlines() if ln.startswith("@@")]
                self.assertEqual(len(hunks), 1, f"expected one hunk, got {len(hunks)}")
                touched = [
                    ln[6:]
                    for ln in text.splitlines()
                    if ln.startswith("+++ b/") and ln != "+++ /dev/null"
                ]
                self.assertTrue(touched, "patch touches no file")
                for path in touched:
                    self.assertTrue(
                        path.startswith(ALLOWED_PREFIXES),
                        f"mutant escapes the device slice: {path}",
                    )

    def test_baseline_device_check_is_green(self) -> None:
        rc, out = self.run_device_check(self.br / "jvm" / "rts", self.br / "jvm" / "rts-test")
        self.assertEqual(rc, 0, out)
        self.assertNotIn("FAIL ", out)

    def run_mutant(self, name: str) -> tuple[int, str]:
        mut_root = self.br / "device-mutants" / name
        if mut_root.exists():
            shutil.rmtree(mut_root)
        shutil.copytree(ROOT / "jvm" / "rts", mut_root / "jvm" / "rts")
        r = subprocess.run(
            ["patch", "-p1", "--forward", "--batch", "-i", str(PATCH_DIR / f"{name}.patch")],
            cwd=mut_root,
            capture_output=True,
            text=True,
            timeout=60,
        )
        if r.returncode != 0:
            raise AssertionError(f"patch failed for {name}:\n{r.stdout}\n{r.stderr}")
        out_rts = mut_root / "out-rts"
        out_test = mut_root / "out-test"
        self.compile_tree(mut_root, out_rts, out_test)
        rc, out = self.run_device_check(out_rts, out_test)
        (self.br / "device-mutants" / f"{name}.log").write_text(out, encoding="utf-8")
        (self.br / "device-mutants" / f"{name}.rc").write_text(f"{rc}\n", encoding="utf-8")
        return rc, out

    def compile_tree(self, mut_root: Path, out_rts: Path, out_test: Path) -> None:
        javac = java_tool("javac")
        srcs = sorted((mut_root / "jvm" / "rts" / "src").rglob("*.java"))
        tests = sorted((mut_root / "jvm" / "rts" / "test").rglob("*.java"))
        self.assertTrue(srcs and tests, f"missing sources under {mut_root}")
        out_rts.mkdir(parents=True, exist_ok=True)
        out_test.mkdir(parents=True, exist_ok=True)
        subprocess.run(
            [javac, "--release", "25", "-Xlint:all", "-Werror", "-d", str(out_rts), *map(str, srcs)],
            check=True,
            cwd=mut_root,
            capture_output=True,
            text=True,
            timeout=300,
        )
        subprocess.run(
            [javac, "--release", "25", "-Xlint:all", "-Werror", "-cp", str(out_rts),
             "-d", str(out_test), *map(str, tests)],
            check=True,
            cwd=mut_root,
            capture_output=True,
            text=True,
            timeout=300,
        )

    def run_device_check(self, out_rts: Path, out_test: Path) -> tuple[int, str]:
        java = java_tool("java")
        proc = subprocess.run(
            [java, "-Xmx1g", "-cp", f"{out_rts}:{out_test}", "ghcjvm.rts.DeviceCheck"],
            stdin=subprocess.DEVNULL,
            capture_output=True,
            text=True,
            timeout=300,
        )
        return proc.returncode, (proc.stdout or "") + (proc.stderr or "")


def _make_red_test(name: str, expect_fail: str):
    def red(self: DeviceMutations) -> None:
        rc, out = self.run_mutant(name)
        self.assertNotEqual(rc, 0, f"mutant {name} stayed green\n{out}")
        self.assertIn(expect_fail, out, f"mutant {name} missed its named check\n{out}")

    red.__name__ = f"test_red_{name.replace('-', '_')}"
    red.__doc__ = f"Mutant {name} goes RED with {expect_fail!r}."
    return red


# One method per mutant so a bounded run can select a subset (-k); the full
# suite still runs every mutant.
for _mutant_name, _mutant_fail in MUTANTS.items():
    setattr(
        DeviceMutations,
        f"test_red_{_mutant_name.replace('-', '_')}",
        _make_red_test(_mutant_name, _mutant_fail),
    )
