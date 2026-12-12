#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 pxmerge41: production_boot_closure triad.

Regression: archives sharing a path used to be mergeable by overwriting;
combine_boot_closure must refuse the collision and publish nothing.
Positive (+): disjoint STORED paired archives merge into one sorted,
deterministic companion jar (data verbatim, epoch dates, STORED, no
directory/Zip64 entries), byte-identical on rerun, via API and CLI.
Negative (-): compressed, unpaired, invalid-path, duplicate, aliased and
identical inputs refuse fail-closed (ValueError) with output untouched.
Behavioural only through the public API/CLI; no Java, no builds.
"""
from __future__ import annotations

import subprocess, sys, tempfile, unittest, warnings, zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import production_boot_closure as comp  # noqa: E402

SCRIPT = ROOT / "scripts/production_boot_closure.py"
B = "hs/ghc-internal/GHC/Internal/Base"
C = "hs/ghc-internal/GHC/Internal/Prim.Panic"


def pair(stem, data=b"class-bytes", link=b"{}"):
    return [(stem + ".link.json", link, zipfile.ZIP_STORED),
            (stem + ".class", data, zipfile.ZIP_STORED)]


def write_jar(path, entries):
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        with zipfile.ZipFile(path, "w") as zf:
            for name, data, ctype in entries:
                zf.writestr(name, data, compress_type=ctype)
    return path


class ProductionBootClosureTriadTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="pxmerge41-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = write_jar(self.dir / "boot.jar", pair(B, b"boot-class"))
        self.closure = write_jar(self.dir / "closure.jar", pair(C, b"panic-class"))
        self.out = self.dir / "one.jar"
        self.want = sorted([B + ".class", B + ".link.json",
                            C + ".class", C + ".link.json"])

    def test_positive_merge_sorted_stored_deterministic(self):
        self.assertEqual(
            comp.combine_boot_closure(self.boot, self.closure, self.out), self.out)
        with zipfile.ZipFile(self.out) as zf:
            self.assertEqual(zf.namelist(), self.want)
            self.assertEqual(zf.read(B + ".class"), b"boot-class")
            self.assertEqual(zf.read(C + ".class"), b"panic-class")
            for info in zf.infolist():
                self.assertEqual(info.compress_type, zipfile.ZIP_STORED)
                self.assertEqual(info.date_time, (1980, 1, 1, 0, 0, 0))
                self.assertFalse(info.is_dir())
        again = self.dir / "again.jar"
        comp.combine_boot_closure(self.boot, self.closure, again)
        self.assertEqual(again.read_bytes(), self.out.read_bytes())

    def test_positive_cli_positional_order(self):
        cli_out = self.dir / "cli.jar"
        res = subprocess.run(
            [sys.executable, str(SCRIPT), str(self.boot), str(self.closure),
             str(cli_out)], capture_output=True, text=True, timeout=60)
        self.assertEqual(res.returncode, 0, res.stderr)
        comp.combine_boot_closure(self.boot, self.closure, self.out)
        self.assertEqual(cli_out.read_bytes(), self.out.read_bytes())

    def test_regression_collision_publishes_nothing(self):
        clash = write_jar(self.dir / "clash.jar", pair(B, b"other-class"))
        self.out.write_bytes(b"keep-me")
        before = sorted(p.name for p in self.dir.iterdir())
        with self.assertRaises(ValueError):
            comp.combine_boot_closure(self.boot, clash, self.out)
        self.assertEqual(self.out.read_bytes(), b"keep-me")
        self.assertEqual(sorted(p.name for p in self.dir.iterdir()), before)

    def test_negative_refusals_fail_closed(self):
        deflated = [(n, d, zipfile.ZIP_DEFLATED) for n, d, _ in pair(C)]
        cases = {
            "compressed": write_jar(self.dir / "deflated.jar", deflated),
            "unpaired-class": write_jar(self.dir / "half.jar", [pair(C)[1]]),
            "unpaired-link": write_jar(self.dir / "half2.jar", [pair(C)[0]]),
            "outside-hs": write_jar(self.dir / "bad1.jar", pair("other/X")),
            "dotdot": write_jar(self.dir / "bad2.jar", pair("hs/../evil/X")),
            "bad-suffix": write_jar(self.dir / "bad3.jar",
                                    [("hs/ghc-internal/X.txt", b"x",
                                      zipfile.ZIP_STORED)]),
            "directory": write_jar(self.dir / "bad4.jar",
                                   pair(C) + [("hs/ghc-internal/",
                                               b"", zipfile.ZIP_STORED)]),
            "duplicate": write_jar(self.dir / "bad5.jar",
                                   pair(C) + pair(C)),
        }
        for label, bad in cases.items():
            with self.subTest(label=label):
                self.out.write_bytes(b"keep-me")
                with self.assertRaises(ValueError):
                    comp.combine_boot_closure(self.boot, bad, self.out)
                self.assertEqual(self.out.read_bytes(), b"keep-me")
        self.out.write_bytes(b"keep-me")
        with self.assertRaises(ValueError):  # identical inputs, not distinct
            comp.combine_boot_closure(self.boot, self.boot, self.out)
        with self.assertRaises(ValueError):  # output would replace an input
            comp.combine_boot_closure(self.boot, self.closure, self.boot)
        with self.assertRaises(ValueError):  # missing archive
            comp.combine_boot_closure(self.dir / "nope.jar", self.closure, self.out)
        self.assertEqual(self.out.read_bytes(), b"keep-me")


if __name__ == "__main__":
    unittest.main()
