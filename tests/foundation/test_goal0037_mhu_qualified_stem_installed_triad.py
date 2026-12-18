#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 installed MHU qualified-name jar-stem triad.

Regression: two roots of ONE home unit whose files share a
basename -- ``x/X/Helper.hs`` (``module X.Helper``) and
``y/Y/Helper.hs`` (``module Y.Helper``) -- plus a second unit's
``Z`` importing both.  The old per-root stem was
``unit ++ "-" ++ basename(source)``, so both roots mapped to
``a-Helper`` and publication refused with "output collision"
before writing any jar.  The stem is now derived from the unit
id and the full qualified module name (dots retained, never a
path): ``a-X.Helper.jar``, ``a-Y.Helper.jar``, ``b-Z.jar``,
each carrying only its own root closure's markers.

Positive (+): simple unqualified module names keep their
existing output names exactly (``a-Plain.jar``, ``b-Top.jar``),
as pinned by the earlier MHU installed tests.

Negative (-): the same qualified graph refuses behaviourally
(with no jars published) when the sibling -package-id edge is
dropped, and when the file found for target ``X.Helper``
declares a different module.  Invalid stem halves (unqualified
rows, path separators, hyphens in module names) cannot be
produced through the pinned capture, which only reports valid
names; those refuse fail-closed at publication as defence in
depth (see Note [MHU per-root jar stems from qualified module
names] in GhcdMain.hs) and are not source-asserted here.

Run through the installed unified ``ghc`` only; no generated
program is executed, jar bytes carry the evidence.
"""
from __future__ import annotations

import os
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
from tests.foundation.test_goal0037_mhu_graph_installed_triad import jar_literals  # noqa: E402
from tests.foundation.test_goal0037_production_installedcold78_triad import (  # noqa: E402
    InstalledCompilerFixture,
)

MARKER_X = b"mhu-x-helper-marker-31c7"
MARKER_Y = b"mhu-y-helper-marker-74d2"
MARKER_PLAIN = b"mhu-plain-marker-58e9"
MARKER_TOP = b"mhu-top-marker-06ab"


def _src(name: str, marker: bytes) -> str:
    return f'{name} = "{marker.decode()}"\n'


class MhuQualifiedStemInstalledTriad(InstalledCompilerFixture):
    def _land(self, name):
        land = self.cwd / name
        land.mkdir(parents=True, exist_ok=True)
        return land

    @staticmethod
    def _write(land, rel, text):
        path = land / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text, encoding="utf-8")

    def _regression_sources(self, land, edge=True):
        self._write(land, "x/X/Helper.hs",
                    "module X.Helper where\n" + _src("xMarker", MARKER_X))
        self._write(land, "y/Y/Helper.hs",
                    "module Y.Helper where\n" + _src("yMarker", MARKER_Y))
        self._write(land, "p/Plain.hs",
                    "module Plain where\n" + _src("plainMarker", MARKER_PLAIN))
        self._write(land, "z/Z.hs",
                    "module Z where\nimport X.Helper\nimport Y.Helper\n"
                    "zx = xMarker\nzy = yMarker\n")
        self._write(land, "unitA",
                    "-i -ix -iy -ip X.Helper Y.Helper Plain -this-unit-id a\n")
        pkg = " -package-id a" if edge else ""
        self._write(land, "unitB", f"-i -iz Z{pkg} -this-unit-id b\n")

    def _elaborate(self, land, units):
        argv = ["--make"]
        for unit in units:
            argv += ["-unit", "@" + unit]
        argv.append("-fhide-source-paths")
        old = Path.cwd()
        os.chdir(land)
        try:
            translated = adapter._mhu_elaborate(
                argv, self.libexec / "boot.jar")
        finally:
            os.chdir(old)
        # One same-session graph invocation, never per-unit lanes.
        self.assertEqual(len(translated), 1, translated)
        return translated[0]

    def _run_installed(self, land, argv):
        if self.hits.exists():
            self.hits.unlink()
        res = subprocess.run([str(self.ghc), *argv], cwd=land,
                             env=self.child, timeout=900,
                             capture_output=True)
        self.assertFalse(self.hits.exists())
        return res

    def _jar_names(self, land):
        return {p.name for p in land.glob("*.jar")}

    # --- regression: same-basename qualified roots in one unit ---
    def test_regression_same_basename_qualified_roots_publish_distinct_jars(self):
        land = self._land("mhu-qualified-stem")
        self._regression_sources(land, edge=True)
        argv = self._elaborate(land, ["unitA", "unitB"])
        res = self._run_installed(land, argv)
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertEqual(self._jar_names(land), {
            "a-X.Helper.jar", "a-Y.Helper.jar", "a-Plain.jar", "b-Z.jar"})
        x_jar = jar_literals(land / "a-X.Helper.jar")
        self.assertIn(MARKER_X, x_jar)
        self.assertNotIn(MARKER_Y, x_jar)
        y_jar = jar_literals(land / "a-Y.Helper.jar")
        self.assertIn(MARKER_Y, y_jar)
        self.assertNotIn(MARKER_X, y_jar)
        z_jar = jar_literals(land / "b-Z.jar")
        self.assertIn(MARKER_X, z_jar)
        self.assertIn(MARKER_Y, z_jar)

    # --- positive: simple names keep their existing stems ---
    def test_positive_simple_module_names_keep_existing_stems(self):
        land = self._land("mhu-simple-stems")
        self._write(land, "p/Plain.hs",
                    "module Plain where\n" + _src("plainMarker", MARKER_PLAIN))
        self._write(land, "t/Top.hs",
                    "module Top where\nimport Plain\n"
                    "top = plainMarker\n" + _src("topMarker", MARKER_TOP))
        self._write(land, "unitA", "-i -ip Plain -this-unit-id a\n")
        self._write(land, "unitB",
                    "-i -it Top -package-id a -this-unit-id b\n")
        argv = self._elaborate(land, ["unitA", "unitB"])
        res = self._run_installed(land, argv)
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertEqual(self._jar_names(land), {"a-Plain.jar", "b-Top.jar"})
        self.assertIn(MARKER_PLAIN, jar_literals(land / "a-Plain.jar"))
        top_jar = jar_literals(land / "b-Top.jar")
        self.assertIn(MARKER_TOP, top_jar)
        self.assertIn(MARKER_PLAIN, top_jar)

    # --- negative: broken qualified graph refuses, no jars ---
    def test_negative_broken_qualified_graph_refuses_no_jars(self):
        land = self._land("mhu-qualified-no-edge")
        self._regression_sources(land, edge=False)
        argv = self._elaborate(land, ["unitA", "unitB"])
        res = self._run_installed(land, argv)
        self.assertNotEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertIn(b"X.Helper", res.stderr + res.stdout)
        self.assertEqual(self._jar_names(land), set())

        land = self._land("mhu-qualified-mismatch")
        self._write(land, "x/X/Helper.hs",
                    "module X.Other where\n" + _src("xMarker", MARKER_X))
        self._write(land, "z/Z.hs",
                    "module Z where\nimport X.Helper\nzx = xMarker\n")
        self._write(land, "unitA", "-i -ix X.Helper -this-unit-id a\n")
        self._write(land, "unitB", "-i -iz Z -package-id a -this-unit-id b\n")
        argv = self._elaborate(land, ["unitA", "unitB"])
        res = self._run_installed(land, argv)
        self.assertNotEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertEqual(self._jar_names(land), set())


if __name__ == "__main__":
    unittest.main()
