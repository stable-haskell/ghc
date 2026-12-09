#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the w259 flagship sub-card decomposition.

Defects under test (per INV-TEST-005 skeptical audit):

1. ``render_project_dashboard.py --check`` failed fail-closed in worktrees
   without a ``native-hs/`` checkout: the ``island-retirement``
   enrichment fabricated ``engine_pct``/``prod_pct`` 105.6 (228 retired
   of a 216-dir span when zero dirs are observed), outside the 0..100
   validation range. Live enrichment must never invent progress from an
   absent source, and must clamp into range regardless.
2. ``flagship-apps`` was a monolithic ACTIVE/P1 row (85/10) with no
   per-app visibility, while ``flagship-probes`` (DONE, probe-scoped)
   carried ``end-to-end`` wording in its delivered list -- an accidental
   misrepresentation of probe state as shipped product.
3. ``qual-consolidation`` raw 100/100 ACTIVE is the accepted by-design
   re-pin target (live enrichment decides; pinned by
   ``test_qual_w256_tracks_consolidation_triad``), so the audit MEDIUM
   ``full-100-non-done`` advisory must remain while HIGH stays 0.

Regression: the exact pre-fix failure shapes (fabricated 105.6 flagged
with the reported lines; probe DONE track with end-to-end wording)
are reproduced against the real validator/audit keyword accounting.

Positive (+): nine explicit ``flagship:<app>`` sub-cards render in
HTML/MD/snapshot with honest per-app pcts, the parent 85/10 stays the
truthful aggregate (never the card mean), both ``--check`` gates pass,
and the TODO sync mirror stays byte-clean.

Negative (-): corrupt sub-cards (out-of-range pcts, unknown status,
missing keys, id collisions), dishonest DONE closures, over-folded
layouts, and unescaped markup all fail closed deterministically.
"""

from __future__ import annotations

import copy
import importlib.util
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
TRACKS = ROOT / "docs" / "reports" / "project-tracks.json"
TODO = ROOT / "TODO.md"

FLAGSHIP_ID = "flagship-apps"
PROBES_ID = "flagship-probes"
QUAL_ID = "qual-consolidation"

EXPECTED_SUB_IDS = (
    "flagship:alex",
    "flagship:happy",
    "flagship:hscolour",
    "flagship:pandoc",
    "flagship:postgrest",
    "flagship:xmonad",
    "flagship:aura",
    "flagship:agda",
    "flagship:cardano-node",
)
NO_RECEIPT_SUB_IDS = (
    "flagship:postgrest",
    "flagship:xmonad",
    "flagship:aura",
    "flagship:agda",
)


def _load(name: str):
    spec = importlib.util.spec_from_file_location(
        name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


renderer = _load("render_project_dashboard")
audit_mod = _load("audit_tracks_truthfulness")
sync = _load("sync_todo_tracks")


def _tracks() -> list[dict]:
    """Live tracks from the canonical JSON source (deep copy)."""
    data = json.loads(TRACKS.read_text(encoding="utf-8"))
    assert data.get("schema_version") == 1
    return copy.deepcopy(data["tracks"])


def _track(tracks: list[dict], tid: str) -> dict:
    for track in tracks:
        if track.get("id") == tid:
            return track
    raise AssertionError(f"{tid} missing from project-tracks.json")


def _subs(track: dict) -> list[dict]:
    subs = track.get("sub_tracks", [])
    assert isinstance(subs, list), "sub_tracks must be a list"
    return subs


def _absent_source_ctx() -> dict:
    """Enrichment ctx as observed in a worktree without native-hs/."""
    return {"islands": {"current": 0, "peak": renderer.PEAK_NATIVE_HS,
                        "retired_pct": 105.6, "source_present": False},
            "perf": {"warm_geomean": None},
            "pixel": {"stock_pass": 0}}


def _present_source_ctx(dirs: int) -> dict:
    """Real collect_islands against a fixture native-hs/ layout."""
    with tempfile.TemporaryDirectory() as tmp:
        native = Path(tmp) / "native-hs"
        native.mkdir()
        for i in range(dirs):
            (native / f"home{i:02d}").mkdir()
        islands = renderer.collect_islands(Path(tmp))
    assert islands["current"] == dirs
    assert islands.get("source_present") is True
    return {"islands": islands,
            "perf": {"warm_geomean": None},
            "pixel": {"stock_pass": 0}}


def _keyword_hits(track: dict) -> tuple[int, int]:
    delivered = track.get("delivered") or []
    probe = sum(
        1 for d in delivered
        if any(k in str(d).lower() for k in audit_mod.PROBE_KEYWORDS))
    e2e = sum(
        1 for d in delivered
        if any(k in str(d).lower() for k in audit_mod.E2E_KEYWORDS))
    return probe, e2e


class SubCardRegressionTest(unittest.TestCase):
    """Exact pre-fix failure shapes reproduce against the real gates."""

    def test_absent_source_enrichment_never_emits_out_of_range(self):
        tracks = _tracks()
        enriched = renderer.enrich_tracks(tracks, _absent_source_ctx())
        got = _track(enriched, QUAL_ID)
        for key in ("engine_pct", "prod_pct"):
            self.assertGreaterEqual(
                got[key], 0, f"enriched {key} below range: {got[key]}")
            self.assertLessEqual(
                got[key], 100, f"enriched {key} above range: {got[key]}")
        problems = renderer.validate_tracks(enriched)
        self.assertEqual(
            [p for p in problems if QUAL_ID in p], [],
            "absent native-hs/ source must keep the raw re-pin target, "
            "never fabricate out-of-range pcts")

    def test_old_fabricated_output_is_still_flagged_with_reported_lines(self):
        tracks = _tracks()
        qual = _track(tracks, QUAL_ID)
        qual["engine_pct"] = 105.6
        qual["prod_pct"] = 105.6
        problems = renderer.validate_tracks(tracks)
        self.assertIn(
            f"{QUAL_ID}: engine_pct 105.6 not in 0..100", problems,
            "validator must report the exact pre-fix failure line")
        self.assertIn(
            f"{QUAL_ID}: prod_pct 105.6 not in 0..100", problems)

    def test_probe_done_track_carries_no_end_to_end_wording(self):
        probes = _track(_tracks(), PROBES_ID)
        blob = " ".join(probes.get("delivered", [])).lower()
        for phrase in ("end-to-end", "differential acceptance",
                       "full upstream", "full qualification",
                       "live loopback", "live smp",
                       "end-to-end builds", "end-to-end cli"):
            self.assertNotIn(
                phrase, blob,
                "DONE probe-scoped track must not read as shipped "
                "end-to-end product (INV-TEST-005 accidental "
                f"misrepresentation): {phrase!r}")
        probe, _e2e = _keyword_hits(probes)
        self.assertGreater(
            probe, 0,
            "probe scope must stay explicit after the rewording")
        self.assertIn("PROBE-SCOPED", probes.get("evidence", ""))
        self.assertIn("flagship-apps", probes.get("blocker", ""))


class SubCardPositiveTest(unittest.TestCase):
    """Decomposed per-app visibility renders with truthful aggregates."""

    def test_nine_explicit_sub_cards(self):
        subs = _subs(_track(_tracks(), FLAGSHIP_ID))
        self.assertEqual([s.get("id") for s in subs],
                         list(EXPECTED_SUB_IDS))

    def test_sub_cards_honest_shape(self):
        tracks = _tracks()
        top_ids = {t.get("id") for t in tracks}
        for sub in _subs(_track(tracks, FLAGSHIP_ID)):
            self.assertIn(sub.get("status"), renderer.STATUSES)
            for key in ("engine_pct", "prod_pct"):
                self.assertIsInstance(sub.get(key), (int, float))
                self.assertGreaterEqual(sub[key], 0)
                self.assertLessEqual(sub[key], 100)
            for key in ("id", "title", "evidence", "blocker"):
                self.assertTrue(str(sub.get(key, "")).strip(),
                                f"sub-card {sub.get('id')} needs {key}")
            self.assertNotEqual(sub.get("status"), "DONE",
                                "no sub-card may claim shipped product")
            self.assertNotIn(sub.get("id"), top_ids,
                             "sub-card id must not collide with a track id")

    def test_parent_pct_truthful_and_not_the_card_mean(self):
        parent = _track(_tracks(), FLAGSHIP_ID)
        self.assertEqual(parent["engine_pct"], 85)
        self.assertEqual(parent["prod_pct"], 10)
        subs = _subs(parent)
        mean_eng = sum(float(s["engine_pct"]) for s in subs) / len(subs)
        mean_prod = sum(float(s["prod_pct"]) for s in subs) / len(subs)
        self.assertNotAlmostEqual(mean_eng, parent["engine_pct"], places=0)
        self.assertNotAlmostEqual(mean_prod, parent["prod_pct"], places=0)

    def test_new_apps_zero_without_receipts(self):
        subs = {s["id"]: s for s in _subs(_track(_tracks(), FLAGSHIP_ID))}
        for sid in NO_RECEIPT_SUB_IDS:
            sub = subs[sid]
            self.assertEqual(sub["status"], "UNSTARTED")
            self.assertEqual(sub["engine_pct"], 0)
            self.assertEqual(sub["prod_pct"], 0)
            blob = (str(sub.get("evidence", "")) + " "
                    + str(sub.get("blocker", ""))).lower()
            self.assertIn("no live receipt", blob)

    def test_grounded_apps_cite_dashboard_receipt(self):
        subs = {s["id"]: s for s in _subs(_track(_tracks(), FLAGSHIP_ID))}
        for sid in ("flagship:alex", "flagship:happy", "flagship:hscolour",
                    "flagship:pandoc", "flagship:cardano-node"):
            blob = (str(subs[sid].get("evidence", "")) + " "
                    + str(subs[sid].get("blocker", ""))).lower()
            self.assertIn("flagship-dashboard.json", blob,
                          f"{sid} must ground its claim in the live receipt")

    def test_present_source_still_recomputes_live(self):
        tracks = _tracks()
        enriched = renderer.enrich_tracks(tracks, _present_source_ctx(17))
        got = _track(enriched, QUAL_ID)
        self.assertAlmostEqual(got["engine_pct"], 97.7, places=1)
        self.assertEqual(renderer.validate_tracks(enriched), [])

    def test_qual_status_reconciled_not_closed(self):
        qual = _track(_tracks(), QUAL_ID)
        self.assertEqual((qual["status"], qual["priority"]), ("ACTIVE", "P1"))
        self.assertEqual(qual.get("compute"), "island-retirement")
        self.assertTrue(qual["missing_to_100"])
        for sl in qual["missing_to_100"]:
            self.assertIn(sl["state"], renderer.STATES)
            self.assertIn(sl["resource_class"], renderer.RESOURCE_CLASSES)
            self.assertIsInstance(sl["est_min"], int)
            self.assertGreater(sl["est_min"], 0)
        self.assertIn("re-pin target", qual.get("evidence", ""))

    def test_render_emits_sub_cards_without_new_track_rows(self):
        tracks = renderer.enrich_tracks(_tracks(), _absent_source_ctx())
        ctx = {"tracks": tracks,
               "breakdown": {"in_flight": 0, "ready_parallel": 0,
                             "dep_gated": 0, "incomplete_tracks": 0}}
        html_text = renderer.render_tracks(ctx)
        for sid in EXPECTED_SUB_IDS:
            self.assertIn(sid, html_text)
        self.assertIn("not their mean", html_text)
        self.assertEqual(html_text.count('class="track-row"'), len(tracks))

    def test_write_to_tmpdir_renders_sub_cards(self):
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            proc = subprocess.run(
                [sys.executable, str(SCRIPTS / "render_project_dashboard.py"),
                 "--repo-root", str(ROOT),
                 "--out-html", str(tmp_path / "project-dashboard.html"),
                 "--out-md", str(tmp_path / "PROJECT-DASHBOARD.md"),
                 "--out-json", str(tmp_path / "project-dashboard.json")],
                capture_output=True, text=True, timeout=300)
            self.assertEqual(proc.returncode, 0,
                             f"render --write failed:\n{proc.stdout}\n"
                             f"{proc.stderr}")
            html_text = (tmp_path / "project-dashboard.html").read_text(
                encoding="utf-8")
            md_text = (tmp_path / "PROJECT-DASHBOARD.md").read_text(
                encoding="utf-8")
            snapshot = json.loads((tmp_path / "project-dashboard.json")
                                  .read_text(encoding="utf-8"))
            for sid in EXPECTED_SUB_IDS:
                self.assertIn(sid, html_text)
                self.assertIn(sid, md_text)
            snap_subs = _subs(next(
                t for t in snapshot["tracks"]
                if t.get("id") == FLAGSHIP_ID))
            self.assertEqual([s.get("id") for s in snap_subs],
                             list(EXPECTED_SUB_IDS))

    def test_audit_check_high_zero(self):
        proc = subprocess.run(
            [sys.executable, str(SCRIPTS / "audit_tracks_truthfulness.py"),
             "--check"],
            capture_output=True, text=True, timeout=120, cwd=str(ROOT))
        self.assertEqual(proc.returncode, 0,
                         f"audit --check failed:\n{proc.stdout}\n"
                         f"{proc.stderr}")
        self.assertIn("HIGH=0", proc.stdout)

    def test_render_check_clean(self):
        proc = subprocess.run(
            [sys.executable, str(SCRIPTS / "render_project_dashboard.py"),
             "--check"],
            capture_output=True, text=True, timeout=300, cwd=str(ROOT))
        self.assertEqual(proc.returncode, 0,
                         f"render --check failed:\n{proc.stdout}\n"
                         f"{proc.stderr}")
        self.assertIn("--check OK", proc.stdout)

    def test_todo_sync_mirror_untouched(self):
        self.assertEqual(sync.check_todo(TRACKS, TODO), [])


class SubCardNegativeTest(unittest.TestCase):
    """Corrupt shapes fail closed; thresholds never weaken."""

    def _flagship_with_sub(self, sub: dict) -> list[dict]:
        tracks = [t for t in _tracks() if t.get("id") != FLAGSHIP_ID]
        parent = _track(_tracks(), FLAGSHIP_ID)
        parent["sub_tracks"] = [sub]
        tracks.append(parent)
        return tracks

    def _good_sub(self) -> dict:
        return {"id": "flagship:probe-x", "title": "Probe X end-to-end",
                "status": "ACTIVE", "engine_pct": 10, "prod_pct": 0,
                "evidence": "no live receipt", "blocker": "not attempted"}

    def test_sub_card_out_of_range_fails_closed(self):
        for bad in (-1, 100.1, 105.6):
            tracks = self._flagship_with_sub(
                {**self._good_sub(), "engine_pct": bad})
            problems = renderer.validate_tracks(tracks)
            self.assertTrue(
                any(FLAGSHIP_ID in p and "sub_tracks" in p for p in problems),
                f"sub engine_pct={bad!r} must fail closed")

    def test_sub_card_bad_status_or_keys_fail_closed(self):
        bad_status = self._flagship_with_sub(
            {**self._good_sub(), "status": "SHIPPED"})
        self.assertTrue(any(
            FLAGSHIP_ID in p and "sub_tracks" in p
            for p in renderer.validate_tracks(bad_status)))
        missing_key = self._good_sub()
        del missing_key["evidence"]
        self.assertTrue(any(
            FLAGSHIP_ID in p and "sub_tracks" in p
            for p in renderer.validate_tracks(
                self._flagship_with_sub(missing_key))))
        not_a_list = _track(_tracks(), FLAGSHIP_ID)
        not_a_list["sub_tracks"] = {"id": "flagship:probe-x"}
        self.assertTrue(any(
            FLAGSHIP_ID in p and "sub_tracks" in p
            for p in renderer.validate_tracks(
                [t for t in _tracks() if t.get("id") != FLAGSHIP_ID]
                + [not_a_list])))

    def test_sub_card_id_collision_fails_closed(self):
        tracks = self._flagship_with_sub(
            {**self._good_sub(), "id": "cas-declscc"})
        problems = renderer.validate_tracks(tracks)
        self.assertTrue(
            any(FLAGSHIP_ID in p and "sub_tracks" in p for p in problems),
            "sub-card id colliding with a track id must fail closed")

    def test_done_with_missing_slices_stays_high(self):
        data = {"schema_version": 1, "tracks": _tracks()}
        qual = _track(data["tracks"], QUAL_ID)
        qual["status"] = "DONE"
        qual["priority"] = "DONE"
        findings = audit_mod.audit_tracks(data, ROOT, todo_path=TODO)
        rules = [(f.severity, f.rule) for f in findings
                 if f.track == QUAL_ID]
        self.assertIn(("HIGH", "done-with-missing"), rules,
                      "closing qual-consolidation with slices left "
                      "must stay HIGH (INV-TEST-005)")

    def test_overfolded_layout_clamps_to_hundred(self):
        tracks = _tracks()
        enriched = renderer.enrich_tracks(tracks, _present_source_ctx(10))
        got = _track(enriched, QUAL_ID)
        self.assertEqual(got["engine_pct"], 100.0)
        self.assertEqual(got["prod_pct"], 100.0)
        self.assertEqual(renderer.validate_tracks(enriched), [])

    def test_sub_card_markup_escaped(self):
        tracks = self._flagship_with_sub(
            {**self._good_sub(),
             "evidence": "<script>alert(1)</script> & probes"})
        ctx = {"tracks": tracks,
               "breakdown": {"in_flight": 0, "ready_parallel": 0,
                             "dep_gated": 0, "incomplete_tracks": 0}}
        html_text = renderer.render_tracks(ctx)
        self.assertNotIn("<script>alert(1)</script>", html_text)
        self.assertIn("&lt;script&gt;alert(1)&lt;/script&gt;", html_text)


if __name__ == "__main__":
    unittest.main()
