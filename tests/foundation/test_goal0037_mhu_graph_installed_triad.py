#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 installed MHU same-session graph triad.

Mirrors upstream ``driver/multipleHomeUnits`` ``import_order``:
two home units each carrying modules ``A``/``B`` (``unitOrder1`` /
``unitOrder2``, the second with ``-package-id order-matters1``),
where the second unit's ``B`` must resolve ``A`` in its own home
unit, never the sibling's.  Distinct string markers stand in for
upstream's ``a1``/``a2``.  A third module, ``Shared``, exists only
in the first unit and is a root there; the second unit's ``B``
imports it, so the sibling ``-package-id`` edge is load-bearing
through the product invocation, not merely frozen in argv.

Regression: the sibling-edge graph elaborated by
``adapter._mhu_elaborate`` in a temporary cwd and run through the
installed unified ``ghc`` (Python-poisoned child env from
``InstalledCompilerFixture``) must publish one jar per root whose
bytes carry the home unit's marker and, for the cross-unit import,
the sibling's ``Shared`` marker -- never the sibling's ``A``.
Positive (+): disjoint units (upstream ``multipleHomeUnits001``
shape, ``unitA``/``unitB`` with no edge) publish independent jars.
Negative (-): dropping the sibling edge makes the installed
invocation refuse with no jars; an unknown ``-package-id`` and a
unit dependency cycle refuse at elaboration before anything runs.
No generated program is executed; jar bytes carry the evidence.

Reset triad: a bare ``-i`` in each unit file is pinned GHC's
OptPrefix reset (``addImportPath ""`` clears every import path,
outer ones included).  With a decoy ``A`` module in the outer
``-ishared`` path, reset units must capture only
``unit1src``'s ``A`` (regression; the positive variant puts a glued
decoy path before the reset, which expansion already removes);
dropping the reset lets a decoy win and the sibling import of
``real`` refuses (negative).
"""
from __future__ import annotations

import json
import os
import subprocess
import sys
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
from tests.foundation.test_goal0037_production_installedcold78_triad import (  # noqa: E402
    InstalledCompilerFixture,
)

MARKER1 = b"mhu-unit1-marker-7f3a"
MARKER2 = b"mhu-unit2-marker-9c1e"
SHARED = b"mhu-shared-marker-5b2d"
MARKER_A = b"mhu-disjoint-a-marker-1a11"
MARKER_B = b"mhu-disjoint-b-marker-2b22"
RESET_DECOY = b"mhu-reset-decoy-marker-cc01"
RESET_REAL = b"mhu-reset-real-marker-aa02"
RESET_B = b"mhu-reset-b-marker-bb03"


def _src(marker: bytes) -> bytes:
    return b'marker = "' + marker + b'"\n'


def jar_literals(jar):
    """Read the exact byte literals encoded in the emitted link manifests."""
    with zipfile.ZipFile(jar) as z:
        names = set(z.namelist())
        literals = set()
        for path in names:
            if path.endswith(".link.json"):
                peer = path.removesuffix(".link.json") + ".class"
                if peer not in names or z.read(peer)[:4] != b"\xca\xfe\xba\xbe":
                    raise AssertionError(f"missing emitted module {peer}")
                for binding in json.loads(z.read(path))["bindings"]:
                    if binding["kind"] == "addr" and "bytes" in binding:
                        literals.add(bytes.fromhex(binding["bytes"]))
        return literals


class MhuGraphInstalledTriad(InstalledCompilerFixture):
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
        self._write(land, "om1/A.hs", "module A where\n" + _src(MARKER1).decode())
        self._write(land, "om1/B.hs",
                    "module B where\nimport A\nfoo = marker\n")
        self._write(land, "om1/Shared.hs",
                    "module Shared where\n" + _src(SHARED).decode().replace(
                        "marker =", "sharedMarker ="))
        self._write(land, "om2/A.hs", "module A where\n" + _src(MARKER2).decode())
        self._write(land, "om2/B.hs",
                    "module B where\nimport A\nimport Shared\n"
                    "foo = marker\nbar = sharedMarker\n")
        self._write(land, "unitOrder1",
                    "-i -iom1 A B Shared -this-unit-id order1\n")
        pkg = " -package-id order1" if edge else ""
        self._write(land, "unitOrder2",
                    f"-i -iom2 A B{pkg} -this-unit-id order2\n")

    def _reset_sources(self, land, *, reset=True, preceding=False):
        decoy = "module A where\n" + _src(RESET_DECOY).decode().replace(
            "marker =", "decoyMarker =")
        self._write(land, "shared/A.hs", decoy)
        self._write(land, "before/A.hs", decoy)
        self._write(land, "unit1src/A.hs",
                    "module A where\nreal = 1\n"
                    + _src(RESET_REAL).decode().replace(
                        "marker =", "realMarker ="))
        self._write(land, "unit2src/B.hs",
                    "module B where\nimport A\nbval = real\n"
                    + _src(RESET_B).decode().replace(
                        "marker =", "bMarker ="))
        pre = "-ibefore " if preceding else ""
        rst = "-i " if reset else ""
        self._write(land, "unitA",
                    f"{pre}{rst}-iunit1src A -this-unit-id a\n")
        self._write(land, "unitB",
                    f"{rst}-iunit2src B -package-id a "
                    "-this-unit-id b\n")

    def _elaborate(self, land, units, extra_outer=()):
        argv = ["--make", *extra_outer]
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

    # --- regression: upstream import_order + load-bearing sibling edge ---
    def test_regression_import_order_home_first_and_sibling_shared(self):
        land = self._land("mhu-import-order")
        self._regression_sources(land, edge=True)
        argv = self._elaborate(land, ["unitOrder1", "unitOrder2"])
        res = self._run_installed(land, argv)
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertEqual(self._jar_names(land), {
            "order1-A.jar", "order1-B.jar", "order1-Shared.jar",
            "order2-A.jar", "order2-B.jar"})
        home1 = jar_literals(land / "order1-B.jar")
        self.assertIn(MARKER1, home1)          # own A, upstream a1
        self.assertNotIn(MARKER2, home1)
        self.assertNotIn(SHARED, home1)        # Shared is not unit1-B's dep
        home2 = jar_literals(land / "order2-B.jar")
        self.assertIn(MARKER2, home2)          # home-first A, upstream a2
        self.assertNotIn(MARKER1, home2)
        self.assertIn(SHARED, home2)           # sibling edge via -package-id
        self.assertIn(SHARED, jar_literals(land / "order1-Shared.jar"))
        self.assertIn(MARKER1, jar_literals(land / "order1-A.jar"))
        self.assertIn(MARKER2, jar_literals(land / "order2-A.jar"))

    # --- positive: valid disjoint units (upstream multipleHomeUnits001) ---
    def test_positive_disjoint_units_publish_independently(self):
        land = self._land("mhu-disjoint")
        self._write(land, "a/A.hs", "module A where\nfoo = ()\n"
                    + _src(MARKER_A).decode().replace("marker =", "markerA ="))
        self._write(land, "b/B.hs", "module B where\nfoo = ()\n"
                    + _src(MARKER_B).decode().replace("marker =", "markerB ="))
        self._write(land, "unitA", "-i -i./a A -this-unit-id a\n")
        self._write(land, "unitB",
                    "-i -i./b B -this-unit-id b -this-package-name b\n")
        argv = self._elaborate(land, ["unitA", "unitB"])
        res = self._run_installed(land, argv)
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertEqual(self._jar_names(land), {"a-A.jar", "b-B.jar"})
        only_a = jar_literals(land / "a-A.jar")
        self.assertIn(MARKER_A, only_a)
        self.assertNotIn(MARKER_B, only_a)
        only_b = jar_literals(land / "b-B.jar")
        self.assertIn(MARKER_B, only_b)
        self.assertNotIn(MARKER_A, only_b)

    # --- negative: without the sibling edge the graph must refuse ---
    def test_negative_missing_sibling_edge_refuses_no_jars(self):
        land = self._land("mhu-no-edge")
        self._regression_sources(land, edge=False)
        argv = self._elaborate(land, ["unitOrder1", "unitOrder2"])
        res = self._run_installed(land, argv)
        self.assertNotEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertIn(b"Shared", res.stderr + res.stdout)
        self.assertEqual(self._jar_names(land), set())

    # --- negative: unknown package-id / cycle refuse at elaboration ---
    def test_negative_unknown_package_and_cycle_refuse_elaboration(self):
        land = self._land("mhu-unknown-package")
        self._regression_sources(land, edge=True)
        self._write(land, "unitOrder2",
                    "-i -iom2 A B -package-id nowhere -this-unit-id order2\n")
        with self.assertRaises(adapter.AdapterError):
            self._elaborate(land, ["unitOrder1", "unitOrder2"])
        self.assertEqual(self._jar_names(land), set())

        land = self._land("mhu-cycle")
        self._write(land, "Foo.hs", "module Foo where\nx = 1\n")
        self._write(land, "unitP1", "-this-unit-id p1-0 -package-id p2-0 Foo\n")
        self._write(land, "unitP2", "-this-unit-id p2-0 -package-id p1-0 Foo\n")
        with self.assertRaises(adapter.GhcCliError) as ctx:
            self._elaborate(land, ["unitP1", "unitP2"])
        _, text = adapter.render_cli_error(ctx.exception)
        self.assertIn("dependency cycle", text)
        self.assertEqual(self._jar_names(land), set())

    # --- regression: bare -i reset excludes outer decoy paths ---
    def test_regression_bare_i_reset_excludes_decoy_paths(self):
        land = self._land("mhu-reset-decoy")
        self._reset_sources(land)
        argv = self._elaborate(land, ["unitA", "unitB"],
                               extra_outer=["-ishared"])
        res = self._run_installed(land, argv)
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertEqual(self._jar_names(land), {"a-A.jar", "b-B.jar"})
        only_a = jar_literals(land / "a-A.jar")
        self.assertIn(RESET_REAL, only_a)
        self.assertNotIn(RESET_DECOY, only_a)
        only_b = jar_literals(land / "b-B.jar")
        self.assertIn(RESET_B, only_b)
        self.assertNotIn(RESET_DECOY, only_b)

    # --- positive: glued path before the reset is already removed ---
    def test_positive_reset_after_glued_path_clears_outer(self):
        land = self._land("mhu-reset-preceding")
        self._reset_sources(land, preceding=True)
        argv = self._elaborate(land, ["unitA", "unitB"],
                               extra_outer=["-ishared"])
        res = self._run_installed(land, argv)
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertEqual(self._jar_names(land), {"a-A.jar", "b-B.jar"})
        only_a = jar_literals(land / "a-A.jar")
        self.assertIn(RESET_REAL, only_a)
        self.assertNotIn(RESET_DECOY, only_a)
        self.assertIn(RESET_B, jar_literals(land / "b-B.jar"))

    def test_negative_cwd_target_wins_even_with_reset(self):
        # Pinned guessTarget tries a literal A.hs beside the unit
        # file before looking up module A on the import path.
        land = self._land("mhu-explicit-cwd-target")
        self._reset_sources(land)
        (land / "A.hs").write_bytes((land / "shared/A.hs").read_bytes())
        argv = self._elaborate(land, ["unitA", "unitB"],
                               extra_outer=["-ishared"])
        res = self._run_installed(land, argv)
        self.assertNotEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertIn(b"GHC-88464", res.stderr)
        self.assertIn(b"real", res.stderr)
        self.assertEqual(self._jar_names(land), set())

    # --- negative: without the reset a decoy wins and B refuses ---
    def test_negative_no_reset_decoy_wins_refuses_no_jars(self):
        land = self._land("mhu-no-reset-decoy")
        self._reset_sources(land, reset=False)
        argv = self._elaborate(land, ["unitA", "unitB"],
                               extra_outer=["-ishared"])
        res = self._run_installed(land, argv)
        self.assertNotEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertIn(b"real", res.stderr + res.stdout)
        self.assertEqual(self._jar_names(land), set())


if __name__ == "__main__":
    unittest.main()
