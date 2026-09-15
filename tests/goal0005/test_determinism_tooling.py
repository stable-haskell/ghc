# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 freeze §10: controls for the determinism check, without builds.

`scripts/goal0005_determinism.py` runs the builds in `make goal0005-heavy`.
Here, on a synthetic build output:
- an identical copy matches;
- a planted change of one JSTG byte, of one class byte, and of the JAR's entry
  order each make the comparison fail, and only at the keys that changed;
  entry order is seen only by the JAR's own digest;
- a different exit status, and a build present on one side only, are reported.

Also:
- the subset choice picks the lexically first program of each category and the
  first three positive programs with two or more modules;
- the 20 variations change every dimension the freeze names, and build 0 has no
  unique flags;
- `ghc_jvm.py build --initial-unique N --unique-increment M` passes
  `-dinitial-unique=N` and `-dunique-increment=M` to the frontend, right after
  the optimisation level.

Not covered: the builds themselves (`make goal0005-heavy`, whose records are in
oracle/0005/evidence/), the clone setup, and the R2 choice, which classifies
real builds.
"""
from __future__ import annotations

import argparse
import importlib.util
import shutil
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def _load(name: str):
    spec = importlib.util.spec_from_file_location(name, ROOT / "scripts" / f"{name}.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


det = _load("goal0005_determinism")
driver = _load("ghc_jvm")

ENTRIES = (("hs/main/X.class", b"\xca\xfe\xba\xbe class X"), ("hs/main/X.link.json", b'{"module":"X"}'))


def write_jar(path: Path, entries) -> None:
    path.unlink(missing_ok=True)
    with zipfile.ZipFile(path, "w") as z:
        for name, data in entries:
            info = zipfile.ZipInfo(name, date_time=(2000, 1, 1, 0, 0, 0))
            z.writestr(info, data)


def output(base: Path, name: str) -> Path:
    out = base / name
    (out / "jstg").mkdir(parents=True)
    (out / "jstg" / "X.jstg.json").write_bytes(b'{"module":"X","version":"2"}')
    write_jar(out / "program.jar", ENTRIES)
    return out


class Comparison(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = tempfile.TemporaryDirectory()
        self.base = Path(self.tmp.name)
        self.ref = {"X-O1": det.record(output(self.base, "ref"), 0)}

    def tearDown(self) -> None:
        self.tmp.cleanup()

    def test_an_identical_copy_matches(self) -> None:
        self.assertEqual(det.compare(self.ref, {"X-O1": det.record(output(self.base, "same"), 0)}), [])
        self.assertEqual(sorted(self.ref["X-O1"]), ["jar/hs/main/X.class", "jar/hs/main/X.link.json",
                                                    "jstg/X.jstg.json", "program.jar", "status"])

    def test_one_jstg_byte_is_seen(self) -> None:
        out = output(self.base, "jstg")
        doc = out / "jstg" / "X.jstg.json"
        doc.write_bytes(doc.read_bytes().replace(b'"2"', b'"3"'))
        self.assertEqual(det.compare(self.ref, {"X-O1": det.record(out, 0)}), ["X-O1 jstg/X.jstg.json"])

    def test_one_class_byte_is_seen(self) -> None:
        out = output(self.base, "class")
        write_jar(out / "program.jar", ((ENTRIES[0][0], ENTRIES[0][1][:-1] + b"Y"), ENTRIES[1]))
        self.assertEqual(det.compare(self.ref, {"X-O1": det.record(out, 0)}), ["X-O1 jar/hs/main/X.class", "X-O1 program.jar"])

    def test_the_jar_entry_order_is_seen(self) -> None:
        out = output(self.base, "order")
        write_jar(out / "program.jar", tuple(reversed(ENTRIES)))
        self.assertEqual(det.compare(self.ref, {"X-O1": det.record(out, 0)}), ["X-O1 program.jar"])

    def test_a_status_and_a_missing_build_are_seen(self) -> None:
        self.assertEqual(det.compare(self.ref, {"X-O1": det.record(self.base / "none", 4)}),
                         ["X-O1 jar/hs/main/X.class", "X-O1 jar/hs/main/X.link.json", "X-O1 jstg/X.jstg.json",
                          "X-O1 program.jar", "X-O1 status"])
        self.assertEqual(det.compare(self.ref, {}), ["X-O1: only in the reference"])


class Choice(unittest.TestCase):
    def test_the_subset_choice(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp) / "oracle" / "0005" / "corpus"
            layout = {"P01B": ("P01", 1), "P01A": ("P01", 1), "P12Z": ("P12", 2), "P12Y": ("P12", 3),
                      "P05Two": ("P05", 2), "N01Two": ("N01", 2), "P12X": ("P12", 2)}
            for name, (cat, mods) in layout.items():
                (base / name).mkdir(parents=True)
                (base / name / "CATEGORY").write_text(cat + "\n")
                (base / name / "Main.hs").write_text("")
                for m in range(mods):
                    (base / name / f"{name}M{m}.hs").write_text("")
            programs = det.corpus(Path(tmp))
            self.assertEqual([p.name for p in det.category_firsts(programs)], ["P01A", "P05Two", "P12X"])
            self.assertEqual([p.name for p in det.multi_module(programs)], ["P05Two", "P12X", "P12Y"])

    def test_the_variations_change_every_named_dimension(self) -> None:
        vs = [det.variation(b) for b in range(20)]
        self.assertIsNone(vs[0]["uniques"])
        self.assertTrue(all(v["uniques"] is not None for v in vs[1:]))
        for key in ("cwd", "rotate", "reverse", "PYTHONHASHSEED", "LC_ALL", "TZ", "umask", "uniques"):
            with self.subTest(dimension=key):
                self.assertGreater(len({repr(v[key]) for v in vs}), 1)
        self.assertEqual(len({repr(v["uniques"]) for v in vs[1:]}), 19)


class DriverUniques(unittest.TestCase):
    def test_the_unique_options_reach_the_frontend(self) -> None:
        seen = []

        def step(name, argv, cwd, timeout):
            seen.append((name, argv))
            return subprocess.CompletedProcess(argv, 1, "", "")
        original = driver.step
        driver.step = step
        try:
            with tempfile.TemporaryDirectory() as tmp:
                mod = Path(tmp) / "M.hs"
                mod.write_text("module M where\n")
                args = argparse.Namespace(out=str(Path(tmp) / "out"), entry="M.entry", opt="-O1", timeout=60.0,
                                          initial_unique=5, unique_increment=3, modules=[str(mod)])
                self.assertEqual(driver.build(args), 1)
        finally:
            driver.step = original
        self.assertEqual(seen[0][0], "frontend")
        argv = seen[0][1]
        at = argv.index("-O1")
        self.assertEqual(argv[at + 1:at + 3], ["-dinitial-unique=5", "-dunique-increment=3"])

    def test_without_the_options_no_unique_flag_is_passed(self) -> None:
        """Control."""
        seen = []
        original = driver.step
        driver.step = lambda name, argv, cwd, timeout: seen.append(argv) or subprocess.CompletedProcess(argv, 1, "", "")
        try:
            with tempfile.TemporaryDirectory() as tmp:
                mod = Path(tmp) / "M.hs"
                mod.write_text("module M where\n")
                args = argparse.Namespace(out=str(Path(tmp) / "out"), entry="M.entry", opt="-O1", timeout=60.0,
                                          initial_unique=None, unique_increment=None, modules=[str(mod)])
                driver.build(args)
        finally:
            driver.step = original
        self.assertFalse(any(a.startswith("-dinitial-unique") or a.startswith("-dunique-increment") for a in seen[0]))


if __name__ == "__main__":
    unittest.main()
