#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 MHU publication-identity triad (installed compiler).

Multi-home-unit publication writes one jar per (unit, module) pair.
That publication step must refuse *before writing anything* when two
pairs would land on the same output identity, reject non-regular
destinations, and refuse case-only-distinct unit names on a
case-insensitive volume -- while still rewriting genuinely
independent pre-existing outputs and publishing one shared source
under two units (upstream ``multipleHomeUnits_shared``:
``A[shared1]`` + ``A[shared2]`` over a single ``A.hs``).

Regression: two pre-existing outputs that are hardlink aliases of
one sentinel inode must refuse with the sentinel byte-identical.
Positive (+): independent pre-existing outputs are rewritten with
each unit's own distinct marker; the upstream shared source
publishes under both units; case-only units publish both outputs
on a case-sensitive volume.  Negative (-): case-only units refuse
with no artifacts on a case-insensitive volume, and directory /
symlink destinations refuse without touching their target or
publishing the sibling jar.

No generated program is executed; jar bytes carry the evidence.
All writes stay inside the fixture-owned temp directory.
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
from tests.foundation.test_goal0037_mhu_graph_installed_triad import (  # noqa: E402
    jar_literals,
)
from tests.foundation.test_goal0037_production_installedcold78_triad import (  # noqa: E402
    InstalledCompilerFixture,
)

MARKER_ALPHA = b"mhu-publish-alpha-marker-31c7"
MARKER_BETA = b"mhu-publish-beta-marker-84d2"
MARKER_SHARED = b"mhu-publish-shared-marker-5e90"
SENTINEL = b"mhu-publish-sentinel-do-not-touch\n"


def _src(marker: bytes) -> bytes:
    return b'marker = "' + marker + b'"\n'


class MhuPublicationTriad(InstalledCompilerFixture):
    def _land(self, name):
        land = self.cwd / name
        land.mkdir(parents=True, exist_ok=True)
        return land

    @staticmethod
    def _write(land, rel, text):
        path = land / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text, encoding="utf-8")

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

    def _attempt(self, land, units):
        """Elaborate + run; an elaboration refusal is a refusal too.

        Returns ``(result, combined_output)`` where ``result`` is
        ``None`` when elaboration itself refused.
        """
        try:
            argv = self._elaborate(land, units)
        except adapter.GhcCliError as err:
            _, text = adapter.render_cli_error(err)
            return None, text.encode()
        except adapter.AdapterError as err:
            return None, str(err).encode()
        res = self._run_installed(land, argv)
        return res, res.stderr + res.stdout

    def _assert_refused(self, land, units, needles):
        res, out = self._attempt(land, units)
        if res is not None:
            self.assertNotEqual(res.returncode, 0, out[-2000:])
        self.assertTrue(out.strip(), "refusal carried no diagnostic")
        lowered = out.lower()
        self.assertTrue(
            any(needle in lowered for needle in needles),
            f"diagnostic names none of {needles}: {out[-1000:]!r}")
        return res

    def _jar_names(self, land):
        return {p.name for p in land.glob("*.jar")}

    @staticmethod
    def _identity(path):
        st = Path(path).stat()
        return (st.st_dev, st.st_ino)

    def _shared_sources(self, land, unit1, unit2, marker=MARKER_SHARED):
        # Upstream multipleHomeUnits_shared shape: one A.hs, two units.
        self._write(land, "A.hs",
                    "module A where\n" + _src(marker).decode())
        self._write(land, "unit1",
                    f"-i A -this-unit-id {unit1}\n")
        self._write(land, "unit2",
                    f"-i A -this-unit-id {unit2}\n")
        return ["unit1", "unit2"]

    def _volume_case_insensitive(self, land):
        probe = land / "CaseProbePub"
        probe.write_bytes(b"probe\n")
        folded = land / "caseprobepub"
        insensitive = (folded.exists()
                       and os.path.samefile(probe, folded))
        probe.unlink()
        self.assertFalse(probe.exists())
        return insensitive

    # --- regression: same output identity refuses before writing ---
    def test_regression_hardlink_alias_outputs_refused_sentinel_kept(self):
        land = self._land("mhu-publish-hardlink-alias")
        units = self._shared_sources(land, "alpha", "beta")
        first = land / "alpha-A.jar"
        second = land / "beta-A.jar"
        first.write_bytes(SENTINEL)
        os.link(first, second)
        self.assertTrue(os.path.samefile(first, second))
        self._assert_refused(
            land, units,
            (b"hardlink", b"same output", b"output", b"alias",
             b"identity"))
        # Nothing was written through either alias.
        self.assertEqual(first.read_bytes(), SENTINEL)
        self.assertEqual(second.read_bytes(), SENTINEL)
        self.assertTrue(os.path.samefile(first, second))
        self.assertEqual(self._jar_names(land),
                         {"alpha-A.jar", "beta-A.jar"})

    # --- positive: independent existing outputs rewrite distinctly ---
    def test_positive_independent_existing_outputs_rewritten(self):
        land = self._land("mhu-publish-independent-rewrite")
        self._write(land, "one/A.hs",
                    "module A where\n"
                    + _src(MARKER_ALPHA).decode().replace(
                        "marker =", "markerAlpha ="))
        self._write(land, "two/A.hs",
                    "module A where\n"
                    + _src(MARKER_BETA).decode().replace(
                        "marker =", "markerBeta ="))
        self._write(land, "unitAlpha",
                    "-i -ione A -this-unit-id alpha\n")
        self._write(land, "unitBeta",
                    "-i -itwo A -this-unit-id beta\n")
        alpha_jar = land / "alpha-A.jar"
        beta_jar = land / "beta-A.jar"
        alpha_jar.write_bytes(b"stale-alpha-not-a-jar\n")
        beta_jar.write_bytes(b"stale-beta-not-a-jar\n")
        self.assertNotEqual(self._identity(alpha_jar),
                            self._identity(beta_jar))
        argv = self._elaborate(land, ["unitAlpha", "unitBeta"])
        res = self._run_installed(land, argv)
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertEqual(self._jar_names(land),
                         {"alpha-A.jar", "beta-A.jar"})
        self.assertNotEqual(self._identity(alpha_jar),
                            self._identity(beta_jar))
        only_alpha = jar_literals(alpha_jar)
        self.assertIn(MARKER_ALPHA, only_alpha)
        self.assertNotIn(MARKER_BETA, only_alpha)
        self.assertNotIn(b"stale-alpha-not-a-jar", only_alpha)
        only_beta = jar_literals(beta_jar)
        self.assertIn(MARKER_BETA, only_beta)
        self.assertNotIn(MARKER_ALPHA, only_beta)
        self.assertNotIn(b"stale-beta-not-a-jar", only_beta)

    # --- positive: upstream multipleHomeUnits_shared, one source ---
    def test_positive_shared_source_publishes_under_both_units(self):
        land = self._land("mhu-publish-shared")
        units = self._shared_sources(land, "shared1", "shared2")
        argv = self._elaborate(land, units)
        res = self._run_installed(land, argv)
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertEqual(self._jar_names(land),
                         {"shared1-A.jar", "shared2-A.jar"})
        first = land / "shared1-A.jar"
        second = land / "shared2-A.jar"
        self.assertNotEqual(self._identity(first), self._identity(second))
        self.assertIn(MARKER_SHARED, jar_literals(first))
        self.assertIn(MARKER_SHARED, jar_literals(second))

    # --- negative: case-only units on a case-insensitive volume ---
    def test_negative_case_only_units_refused_case_insensitive(self):
        land = self._land("mhu-publish-case-insensitive")
        if not self._volume_case_insensitive(land):
            self.skipTest("case-sensitive volume: collision impossible")
        units = self._shared_sources(land, "alpha", "ALPHA")
        self._assert_refused(
            land, units,
            (b"case", b"collid", b"same output", b"output",
             b"alias", b"identity"))
        # Fail closed without artifacts: neither spelling published.
        self.assertEqual(self._jar_names(land), set())
        self.assertFalse((land / "alpha-A.jar").exists())

    # --- positive: case-only units on a case-sensitive volume ---
    def test_positive_case_only_units_publish_case_sensitive(self):
        land = self._land("mhu-publish-case-sensitive")
        if self._volume_case_insensitive(land):
            self.skipTest("case-insensitive volume: outputs collide")
        units = self._shared_sources(land, "alpha", "ALPHA")
        argv = self._elaborate(land, units)
        res = self._run_installed(land, argv)
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertEqual(self._jar_names(land),
                         {"alpha-A.jar", "ALPHA-A.jar"})
        lower = land / "alpha-A.jar"
        upper = land / "ALPHA-A.jar"
        self.assertTrue(lower.is_file())
        self.assertTrue(upper.is_file())
        self.assertNotEqual(self._identity(lower), self._identity(upper))
        self.assertIn(MARKER_SHARED, jar_literals(lower))
        self.assertIn(MARKER_SHARED, jar_literals(upper))

    # --- negative: non-regular destinations refuse before writing ---
    def test_negative_nonregular_destination_refused(self):
        for kind in ("directory", "symlink"):
            with self.subTest(kind=kind):
                land = self._land(f"mhu-publish-nonregular-{kind}")
                units = self._shared_sources(land, "alpha", "beta")
                dest = land / "alpha-A.jar"
                victim = None
                if kind == "directory":
                    dest.mkdir()
                else:
                    victim = land / "victim.txt"
                    victim.write_bytes(SENTINEL)
                    dest.symlink_to("victim.txt")
                self._assert_refused(
                    land, units,
                    (b"non-regular", b"nonregular", b"regular",
                     b"directory", b"symbolic link", b"symlink",
                     b"output", b"destination"))
                # The sibling jar was not published either.
                self.assertEqual(
                    {n for n in self._jar_names(land) if n != "alpha-A.jar"},
                    set())
                self.assertFalse((land / "beta-A.jar").exists())
                if kind == "directory":
                    self.assertTrue(dest.is_dir())
                    self.assertEqual(list(dest.iterdir()), [])
                else:
                    self.assertTrue(dest.is_symlink())
                    self.assertEqual(victim.read_bytes(), SENTINEL)


if __name__ == "__main__":
    unittest.main()
