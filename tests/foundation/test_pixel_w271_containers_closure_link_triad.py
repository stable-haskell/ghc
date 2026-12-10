#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad w271-s1b: ``tcrun021`` containers link refusal.

Live Pixel row: ``call of Data.Map.Internal.fromList from unit
containers-0.8, which is not in the program`` although the closure
archive builds. Root cause: the installed ``bootlib.index.json``
snapshot (207 docs) carries no containers modules, so the Java
resident-worker's program (boot docs + fresh docs) can never link a
``-package containers`` compile; only the cold native CLI honors the
``GHC_JVM_EXTRA_CLOSURE_*`` opt-in (docs as ``--ref-doc``, archive
merged as a further ``--program``). The adapter nevertheless routed
staged containers compiles to the worker (socket skipped, one-shot
spawned), which refused exactly as quoted.

* Regression: tcrun021-shaped argv (``-package containers``) never
  reaches the resident socket; it falls back cold.
* Positive (+): every closure-backed bare unit (the w269-03 five) in
  both spellings and the renaming shape falls back cold; the adapter
  mirror set equals ``PACKAGE_UNIT_IDS``; non-closure packages and
  package-free compiles still serve via the worker verbatim.
* Negative (-): disabled route stays disabled; versioned
  ``containers-0.8`` is not a bare unit and refuses; a stale
  ``Data.Map.Internal`` document lacking the ``fromList`` wrapper
  marks the whole containers unit stale (canary), so a fresh batch
  rebuilds instead of suppressing forever.
"""
from __future__ import annotations

import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))

import build_testsuite_closure as closure  # noqa: E402
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402

TARGET = adapter.InstalledTarget(Path("/tmp/prefix/bin/j"), Path("/tmp/prefix"),
                                 Path("/tmp/jdk"), "9.14", "a" * 64, "b" * 64, "25")
SOCK = "/tmp/w271-absent.sock"
TCRUN021 = ["tcrun021.hs", "-o", "tcrun021.jar", "-package", "containers"]


def _clean(**over: str) -> dict[str, str]:
    env = {adapter.RESIDENT_WORKER_ENV: SOCK}
    env.update(over)
    return env


class W271TriadTests(unittest.TestCase):
    def _route(self, argv, clean):
        calls = []
        def fake(*a):  # socket stand-in: records, never spawns
            calls.append(a)
            return (0, "served", "")
        with mock.patch.object(adapter, "_run_via_resident_socket", fake):
            out = adapter.maybe_run_via_resident_worker(list(argv), clean, TARGET)
        return out, calls

    def test_regression_tcrun021_never_takes_worker(self):
        out, calls = self._route(TCRUN021, _clean())
        self.assertIsNone(out)          # cold fallback: native CLI sees the closure env
        self.assertEqual(calls, [])     # socket never attempted

    def test_positive_spellings_units_and_mirror(self):
        self.assertEqual(adapter._CLOSURE_BACKED_PACKAGES,
                         frozenset(closure.PACKAGE_UNIT_IDS))
        for unit in closure.PACKAGE_UNIT_IDS:
            for argv in (["Main.hs", "-package", unit], ["Main.hs", "-package=" + unit]):
                with self.subTest(argv=argv):
                    self.assertEqual(adapter._closure_backed_package_units(argv),
                                     frozenset({unit}))
                    out, calls = self._route(argv, _clean())
                    self.assertIsNone(out)
                    self.assertEqual(calls, [])
        # Renaming shape strips to its bare unit, like _staged_package_units.
        renamed = ["Main.hs", "-package", "containers (Data.Map as Map)"]
        self.assertEqual(adapter._closure_backed_package_units(renamed),
                         frozenset({"containers"}))
        # Closure specs cover the defining modules tcrun021-style programs call.
        mods = {s[3] for s in closure.CLOSURE_SPECS if s[1] == "containers-0.8"}
        for m in ("Data.Map", "Data.Map.Internal", "Data.Set", "Data.Set.Internal",
                  "Data.IntMap", "Data.IntMap.Internal", "Data.Sequence",
                  "Data.Sequence.Internal"):
            self.assertIn(m, mods)

    def test_positive_nonclosure_still_served(self):
        for argv in (["Main.hs", "-package", "bytestring"], ["Main.hs", "-package=base"],
                     ["Main.hs"]):
            with self.subTest(argv=argv):
                out, calls = self._route(argv, _clean())
                self.assertEqual(out, (0, "served", ""))
                self.assertEqual(len(calls), 1)

    def test_negative_disabled_versioned_and_spawn_env(self):
        out, calls = self._route(TCRUN021, {})   # route disabled: unchanged
        self.assertIsNone(out)
        self.assertEqual(calls, [])
        with self.assertRaises(adapter.AdapterError):
            adapter._closure_backed_package_units(["Main.hs", "-package", "containers-0.8"])
        with self.assertRaises(adapter.AdapterError):
            adapter._closure_backed_package_units(["Main.hs", "-package"])
        for key in ("GHC_JVM_EXTRA_CLOSURE_DOCS_DIR", "GHC_JVM_EXTRA_CLOSURE_JAR"):
            self.assertIn(key, adapter._WORKER_SPAWN_ENV_KEYS)

    def test_canary_stale_map_internal_rebuilds_unit(self):
        markers = closure.OOT_REQUIRED_CONTENT["containers-0.8"]
        names = {fn for fn, _ in markers}
        for fn in ("containers-0.8_Data.Map.Internal.jstg.json",
                   "containers-0.8_Data.Set.Internal.jstg.json",
                   "containers-0.8_Data.Sequence.Internal.jstg.json"):
            self.assertIn(fn, names)
        with tempfile.TemporaryDirectory() as tmp:
            td = Path(tmp)
            for fn, marker in markers:  # every canary satisfied except fromList wrappers
                text = marker if "fromList1" in marker else ""
                (td / fn).write_text(text, encoding="utf-8")
            self.assertIn("containers-0.8", closure._stale_batch_units(td))
            for fn, _ in markers:       # all markers present: healthy, no rebuild
                (td / fn).write_text(dict(markers)[fn], encoding="utf-8")
            self.assertNotIn("containers-0.8", closure._stale_batch_units(td))


if __name__ == "__main__":
    unittest.main()
