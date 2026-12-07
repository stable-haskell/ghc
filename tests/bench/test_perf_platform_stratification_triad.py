# SPDX-License-Identifier: Apache-2.0
"""Platform stratification triad: darwin vs linux never mix (INV-QUAL-007).

``x86_64-linux-9`` (Hetzner i9-9900K) joins the same-source ``.hs`` perf
comparison suite, so history and dashboard MUST stratify by canonical
platform (``scripts/ingest_wave_results.py`` stamps it;
``scripts/render_perf_dashboard.py`` groups by it).

Test triad (INV-QUAL-007):

* Regression: a mixed history (``aarch64-darwin-3`` snapshots followed
  by an ``x86_64-linux-9`` snapshot) keeps the ``aarch64-darwin`` latest
  snapshot/trendline intact and never diffs the Linux snapshot against a
  Darwin one.
* Positive (+): ingesting an ``x86_64-linux-9`` receipt stamps
  ``"platform": "x86_64-linux"``; a legacy Darwin snapshot without
  ``"platform"`` infers ``"aarch64-darwin"``; rendering emits both
  platform sections plus a ``"platforms"`` payload.
* Negative (-): invalid explicit ``--platform`` values
  (``"mips-plan9"``, ``""``, ``"../etc"``) are refused fail-closed with
  a non-zero exit and no output file; malformed/missing host+platform
  never crashes rendering (lands in ``"unknown"``).
"""

from __future__ import annotations

import atexit
import hashlib
import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ingest_wave_results as ingest
import render_perf_dashboard as render
import run_canonical_multibackend as cmb


def _make_suite(tmp: Path) -> tuple[Path, Path, Path, str]:
    """Minimal hermetic canonical suite; returns (root, manifest, src, sha)."""
    suite = tmp / "suite"
    family = suite / "tiny-bench"
    family.mkdir(parents=True)
    src = family / "Main.hs"
    src.write_text(
        "module Main where\nmain = print (sum [1..100 :: Int])\n",
        encoding="utf-8",
    )
    (family / "bench.json").write_text(
        json.dumps({"id": "tiny-bench", "source": "Main.hs",
                    "variants": ["default"]}),
        encoding="utf-8",
    )
    manifest = suite / "manifest.json"
    manifest.write_text(
        json.dumps({"families": [{"id": "tiny-bench",
                                  "path": "tiny-bench"}]}),
        encoding="utf-8",
    )
    return suite, manifest, src, hashlib.sha256(
        src.read_bytes()).hexdigest()


_SHARED_TMP: tempfile.TemporaryDirectory | None = None
_SHARED_SUITE: tuple[Path, Path, Path, str] | None = None


def _shared_suite() -> tuple[Path, Path, Path, str]:
    global _SHARED_TMP, _SHARED_SUITE
    if _SHARED_SUITE is None:
        _SHARED_TMP = tempfile.TemporaryDirectory(
            prefix="perf-platform-strat-")
        atexit.register(_SHARED_TMP.cleanup)
        _SHARED_SUITE = _make_suite(Path(_SHARED_TMP.name))
    assert _SHARED_SUITE is not None
    return _SHARED_SUITE


def _paired_receipt(src: Path, digest: str) -> dict:
    seed1 = 7
    seed2 = cmb.canary_seed(seed1)
    return {
        "schema": ingest.RECEIPT_SCHEMA,
        "counts": {"cells": 1},
        "cells": [{
            "benchmark": "tiny-bench",
            "variant": "default",
            "target": "jvm",
            "source": str(src),
            "status": cmb.STATUS_PAIRED,
            "native_source_sha256": digest,
            "target_source_sha256": digest,
            "canonical_source_sha256": digest,
            "same_argv": True,
            "stdout_byte_identical": True,
            "seeded_canary_passed": True,
            "seeded_canary_seeds": [seed1, seed2],
            "native_ms": 10.0,
            "target_ms": 15.0,
            "ratio_target_over_native": 1.5,
        }],
    }


def _snap(snap_id: str, host: object, geo: float,
          platform: object = None) -> dict:
    snap: dict = {
        "id": snap_id,
        "timestamp": snap_id[:10] + "T00:00:00Z",
        "commit": "abc123",
        "label": snap_id,
        "host": host,
        "suite_summary": {"geomean_warm_ratio": geo, "paired_cells": 2},
        "cells": {},
    }
    if platform is not None:
        snap["platform"] = platform
    return snap


def _mixed_history() -> dict:
    """Darwin wave pair followed by a Linux snapshot (legacy: no stamp)."""
    return {
        "schema_version": 1,
        "scale": "log10",
        "snapshots": [
            _snap("2026-11-10-post-wave2", "aarch64-darwin-3", 56.0),
            _snap("2026-11-11-post-wave3", "aarch64-darwin-3", 48.0),
            _snap("2026-11-12-post-wave4", "x86_64-linux-9", 50.0),
        ],
    }


class RegressionMixedHistoryTests(unittest.TestCase):
    """regression leg: Linux snapshots never disturb Darwin series."""

    def test_linux_snapshot_does_not_overwrite_darwin_latest(self) -> None:
        history = _mixed_history()
        groups = render.stratify_snapshots(history)
        self.assertEqual(set(groups), {"aarch64-darwin", "x86_64-linux"})
        darwin_ids = [s["id"] for s in groups["aarch64-darwin"]]
        self.assertEqual(
            darwin_ids,
            ["2026-11-10-post-wave2", "2026-11-11-post-wave3"])
        self.assertEqual(groups["aarch64-darwin"][-1]["id"],
                         "2026-11-11-post-wave3")
        self.assertEqual(groups["x86_64-linux"][-1]["id"],
                         "2026-11-12-post-wave4")

    def test_darwin_trendline_unchanged_by_linux_append(self) -> None:
        before = render.platform_trendline(
            render.stratify_snapshots(_mixed_history())["aarch64-darwin"])
        history = _mixed_history()
        history["snapshots"].append(
            _snap("2026-11-13-post-wave5", "x86_64-linux-9", 49.0))
        after = render.platform_trendline(
            render.stratify_snapshots(history)["aarch64-darwin"])
        self.assertEqual(before, after)

    def test_deltas_never_cross_platforms(self) -> None:
        history = _mixed_history()
        history["snapshots"].append(
            _snap("2026-11-13-post-wave5", "x86_64-linux-9", 49.0))
        groups = render.stratify_snapshots(history)
        linux_delta = render.platform_delta(groups["x86_64-linux"])
        assert linux_delta is not None
        # Same-platform diff: 50.0 -> 49.0, never against Darwin's 48.0.
        self.assertEqual(linux_delta["old_snapshot_id"],
                         "2026-11-12-post-wave4")
        self.assertEqual(linux_delta["new_snapshot_id"],
                         "2026-11-13-post-wave5")
        self.assertAlmostEqual(linux_delta["delta_pct"], -2.0)
        darwin_delta = render.platform_delta(groups["aarch64-darwin"])
        assert darwin_delta is not None
        self.assertEqual(darwin_delta["old_snapshot_id"],
                         "2026-11-10-post-wave2")


class PositiveStratificationTests(unittest.TestCase):
    """positive (+) leg: stamps, inference, and per-platform rendering."""

    def test_ingest_linux_receipt_stamps_platform(self) -> None:
        suite, manifest, src, digest = _shared_suite()
        with tempfile.TemporaryDirectory(
                prefix="perf-platform-pos-") as tmp:
            receipt = Path(tmp) / "receipt.json"
            out = Path(tmp) / "verdict.json"
            receipt.write_text(json.dumps(_paired_receipt(src, digest)),
                               encoding="utf-8")
            rc = ingest.main([
                "--receipt", str(receipt), "--out", str(out),
                "--suite", str(suite), "--manifest", str(manifest),
                "--platform", "x86_64-linux", "--host", "x86_64-linux-9",
            ])
            self.assertEqual(rc, 0)
            doc = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual(doc["platform"], "x86_64-linux")
            self.assertEqual(doc["cells"][0]["verdict"], "ok")

    def test_ingest_infers_darwin_from_host(self) -> None:
        suite, manifest, src, digest = _shared_suite()
        with tempfile.TemporaryDirectory(
                prefix="perf-platform-pos-") as tmp:
            receipt = Path(tmp) / "receipt.json"
            out = Path(tmp) / "verdict.json"
            receipt.write_text(json.dumps(_paired_receipt(src, digest)),
                               encoding="utf-8")
            rc = ingest.main([
                "--receipt", str(receipt), "--out", str(out),
                "--suite", str(suite), "--manifest", str(manifest),
                "--host", "aarch64-darwin-3",
            ])
            self.assertEqual(rc, 0)
            doc = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual(doc["platform"], "aarch64-darwin")

    def test_legacy_darwin_snapshot_infers_platform(self) -> None:
        snap = _snap("2026-11-10-post-wave2", "aarch64-darwin-3", 56.0)
        self.assertNotIn("platform", snap)
        self.assertEqual(render.snapshot_platform(snap), "aarch64-darwin")

    def test_render_emits_both_platform_sections_and_payload(self) -> None:
        history = _mixed_history()
        md = render.render_stratification_markdown(history)
        self.assertIn("## Platform Stratification", md)
        self.assertIn("`aarch64-darwin`", md)
        self.assertIn("`x86_64-linux`", md)
        html = render.render_stratification_html(history)
        self.assertIn('id="platform-stratification"', html)
        self.assertIn('id="platform-selector"', html)
        self.assertIn('data-platform="aarch64-darwin"', html)
        self.assertIn('data-platform="x86_64-linux"', html)
        payload = render.platform_payload(history)
        self.assertIn("platforms", payload)
        darwin = payload["platforms"]["aarch64-darwin"]
        self.assertEqual(darwin["snapshot_count"], 2)
        self.assertEqual(darwin["latest_snapshot_id"],
                         "2026-11-11-post-wave3")
        self.assertEqual(darwin["latest_host"], "aarch64-darwin-3")
        self.assertAlmostEqual(darwin["latest_geomean_warm_ratio"], 48.0)
        linux = payload["platforms"]["x86_64-linux"]
        self.assertEqual(linux["snapshot_count"], 1)
        self.assertEqual(linux["latest_host"], "x86_64-linux-9")
        # Single-snapshot platform: no previous, hence no delta.
        self.assertIsNone(
            linux["delta_pct_vs_previous_same_platform"])


class NegativeRefusalTests(unittest.TestCase):
    """negative (-) leg: garbage platforms refused, garbage hosts safe."""

    def test_invalid_explicit_platform_refused_fail_closed(self) -> None:
        suite, manifest, src, digest = _shared_suite()
        for bad in ("mips-plan9", "", "../etc"):
            with self.subTest(platform=bad), tempfile.TemporaryDirectory(
                    prefix="perf-platform-neg-") as tmp:
                receipt = Path(tmp) / "receipt.json"
                out = Path(tmp) / "verdict.json"
                receipt.write_text(json.dumps(_paired_receipt(src, digest)),
                                   encoding="utf-8")
                rc = ingest.main([
                    "--receipt", str(receipt), "--out", str(out),
                    "--suite", str(suite), "--manifest", str(manifest),
                    "--platform", bad, "--host", "x86_64-linux-9",
                ])
                self.assertNotEqual(rc, 0)
                self.assertFalse(out.exists())

    def test_malformed_host_never_crashes_rendering(self) -> None:
        for bad_host in (None, "", 123, "../etc", "mips-plan9"):
            with self.subTest(host=bad_host):
                snap = _snap("2026-11-10-post-wave2", bad_host, 56.0)
                self.assertEqual(render.snapshot_platform(snap), "unknown")
        history = {
            "schema_version": 1,
            "scale": "log10",
            "snapshots": [
                _snap("2026-11-10-post-wave2", None, 56.0),
                _snap("2026-11-11-post-wave3", "aarch64-darwin-3", 48.0),
                {"not": "a snapshot"},
            ],
        }
        groups = render.stratify_snapshots(history)
        self.assertIn("unknown", groups)
        # Rendering stays total: md, html, and payload all succeed.
        self.assertIn("`unknown`",
                      render.render_stratification_markdown(history))
        self.assertIn("data-platform=\"unknown\"",
                      render.render_stratification_html(history))
        payload = render.platform_payload(history)
        # Both the hostless snapshot and the non-object-shaped entry land
        # in "unknown" without crashing.
        self.assertEqual(payload["platforms"]["unknown"]["snapshot_count"],
                         2)
        self.assertEqual(
            payload["platforms"]["aarch64-darwin"]["snapshot_count"], 1)


if __name__ == "__main__":
    unittest.main()
