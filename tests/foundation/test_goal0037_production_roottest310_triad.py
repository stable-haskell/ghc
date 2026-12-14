#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 roottest310: production ``--make -c`` one-load root graph.

Positive (+): ``Foo.hs`` declaring ``module Actual`` plus shared
``Dep`` load in one installed-compiler invocation; outputs are the
real per-root stem jars (``Foo.jar`` holding ``hs/main/Actual.class``
and ``hs/main/Dep.class``, ``Dep.jar`` holding ``hs/main/Dep.class``)
and ``--hidir`` writes one header per module (``Actual.hi``,
``Dep.hi``) -- never stem-named ``Foo`` artifacts.
Regression: two roots in separate directories with distinct module
names but the same source basename (``a/Foo.hs``, ``b/Foo.hs``) claim
one stem output, so the load refuses the output collision before
writing any jar or ``.hi``.
Negative (-): the implicit stem output or an explicit ``-o`` aliased
to (or naming) a source file refuses, preserving every source byte.
"""
from __future__ import annotations
import os, subprocess, unittest, zipfile
from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

DEP = "module Dep where\ndep :: Int\ndep = 41\n"
ACTUAL = "module Actual (answer) where\nimport Dep (dep)\nanswer :: Int\nanswer = dep + 1\n"
ALPHA = "module Alpha where\nalpha :: Int\nalpha = 1\n"
BETA = "module Beta where\nbeta :: Int\nbeta = 2\n"
CAFE = b"\xca\xfe\xba\xbe"


class RootTest310(InstalledCompilerFixture):
    def launch(self, land, roots, extra=()):
        argv = ["--make", "-c", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.libexec / "boot.jar"), "-v0",
                "-hidir", "hi", *extra, *roots]
        res = subprocess.run([str(self.ghc), *argv], cwd=land, env=self.child,
                             timeout=900, capture_output=True)
        self.assertFalse(self.hits.exists(), "poisoned tool invoked")
        self.assertEqual(res.stdout, b"", res.stdout[:200])
        return res

    def land_with(self, name, files):
        land = self.workdir(name)
        (land / "Hello.hs").unlink()
        for rel, src in files.items():
            path = land / rel
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(src, encoding="utf-8")
        return land

    def jar_classes(self, jar):
        with zipfile.ZipFile(jar) as z:
            names = z.namelist()
            for entry in names:
                if entry.endswith(".class"):
                    self.assertEqual(z.read(entry)[:4], CAFE, entry)
        return names

    def test_positive_foo_declares_actual_shared_dep_one_load(self):
        land = self.land_with("pos", {"Foo.hs": ACTUAL, "Dep.hs": DEP})
        res = self.launch(land, ["Foo.hs", "Dep.hs"])
        self.assertEqual(res.returncode, 0, res.stderr[-1500:])
        foo = self.jar_classes(land / "Foo.jar")
        self.assertIn("hs/main/Actual.class", foo)
        self.assertIn("hs/main/Dep.class", foo)
        self.assertNotIn("hs/main/Foo.class", foo)
        dep = self.jar_classes(land / "Dep.jar")
        self.assertIn("hs/main/Dep.class", dep)
        self.assertIn(b"module: Actual\n", (land / "hi/Actual.hi").read_bytes())
        self.assertIn(b"module: Dep\n", (land / "hi/Dep.hi").read_bytes())
        self.assertFalse((land / "hi/Foo.hi").exists())

    def test_regression_same_basename_roots_refuse_collision(self):
        land = self.land_with("reg", {"a/Foo.hs": ALPHA, "b/Foo.hs": BETA})
        before = {p: p.read_bytes() for p in (land / "a/Foo.hs", land / "b/Foo.hs")}
        res = self.launch(land, ["a/Foo.hs", "b/Foo.hs"])
        self.assertNotEqual(res.returncode, 0, res.stderr[-1000:])
        self.assertIn(b"collision", res.stderr.lower(), res.stderr[-1500:])
        self.assertIn(b"Foo", res.stderr)
        self.assertEqual(list(land.rglob("*.jar")), [])
        self.assertEqual(list(land.rglob("*.hi")), [])
        for path, data in before.items():
            self.assertEqual(path.read_bytes(), data)

    def test_negative_output_aliasing_source_preserves_bytes(self):
        cases = ("stem-symlink", "stem-hardlink", "dash-o-source", "dash-o-alias")
        for tag in cases:
            with self.subTest(tag=tag):
                land = self.land_with(f"neg-{tag}", {"Foo.hs": ACTUAL, "Dep.hs": DEP})
                src, dep = land / "Foo.hs", land / "Dep.hs"
                before = (src.read_bytes(), dep.read_bytes())
                extra = ()
                if tag == "stem-symlink":
                    (land / "Foo.jar").symlink_to("Foo.hs")
                elif tag == "stem-hardlink":
                    os.link(src, land / "Foo.jar")
                elif tag == "dash-o-source":
                    extra = ("-o", "Foo.hs")
                else:
                    (land / "out.jar").symlink_to("Foo.hs")
                    extra = ("-o", "out.jar")
                res = self.launch(land, ["Foo.hs"], extra)
                self.assertNotEqual(res.returncode, 0, res.stderr[-1000:])
                self.assertEqual((src.read_bytes(), dep.read_bytes()), before)
                self.assertEqual(list(land.rglob("*.hi")), [])


if __name__ == "__main__":
    unittest.main()
