# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for Lane 96.

Defect under test (split-brain between machine and human views):
``docs/reports/project-tracks.json`` (canonical source of truth for
Milestones, Tracks, and schedulable Gantt Slices) and ``TODO.md`` (the
human-readable single document) could drift silently -- a Track closed
or a Slice added in JSON never reached the prose, and no gate noticed.
``scripts/sync_todo_tracks.py`` fixes this with a mechanical
``<!-- BEGIN:TRACKS-SYNC --> ... <!-- END:TRACKS-SYNC -->`` mirror;
this triad locks the sync so a future drift fails here.

Scope (``INV-TEST-001``): no oracle, golden, or threshold is touched --
the triad shells out to the committed scripts and reads the live files.

Coverage contract (``INV-QUAL-007``):
regression (live ``TODO.md`` passes ``--check``, lists every open
track/slice, and keeps all human-authored entries),
positive (``+``: temp-copy sync is idempotent and picks up added /
modified slices),
negative (``-``: missing/unclosed sentinels, drifted content, and
corrupt/missing JSON all fail closed with ``TODO.md`` uncorrupted).
"""

import copy
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SYNC = REPO / "scripts" / "sync_todo_tracks.py"
TRACKS = REPO / "docs" / "reports" / "project-tracks.json"
TODO = REPO / "TODO.md"
BEGIN = "<!-- BEGIN:TRACKS-SYNC -->"
END = "<!-- END:TRACKS-SYNC -->"

# Human-authored TODO.md entries the sync must never disturb.
HUMAN_MARKERS = (
    "conc-substrate.pdf",
    "Safe C",
    "Testsuite Driver Consolidation",
)


def _run(*argv: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [sys.executable, str(SYNC), *argv],
        capture_output=True, text=True, cwd=str(REPO),
    )


def _live_open_tracks() -> list[dict]:
    data = json.loads(TRACKS.read_text(encoding="utf-8"))
    return [t for t in data["tracks"] if t.get("status") != "DONE"]


class RegressionLiveSync(unittest.TestCase):
    """Live ``TODO.md`` matches the deterministic render of live JSON."""

    def test_live_check_passes(self) -> None:
        proc = _run("--check")
        self.assertEqual(proc.returncode, 0, msg=proc.stderr)

    def test_block_markers_present_once(self) -> None:
        text = TODO.read_text(encoding="utf-8")
        self.assertEqual(text.count(BEGIN), 1)
        self.assertEqual(text.count(END), 1)
        self.assertLess(text.index(BEGIN), text.index(END))

    def test_block_near_top_before_human_sections(self) -> None:
        text = TODO.read_text(encoding="utf-8")
        self.assertLess(text.index(BEGIN), text.index("## "))

    def test_all_open_tracks_listed(self) -> None:
        text = TODO.read_text(encoding="utf-8")
        block = text[text.index(BEGIN):text.index(END)]
        for track in _live_open_tracks():
            self.assertIn(f"`{track['id']}`", block,
                          msg=f"open track {track['id']} missing")

    def test_stackage_slices_and_flagships_listed(self) -> None:
        text = TODO.read_text(encoding="utf-8")
        block = text[text.index(BEGIN):text.index(END)]
        for slice_id in ("stackage-l0-core-71", "stackage-l1-app-closure-300",
                         "stackage-l2-midtier-1000", "stackage-l3-full-3500",
                         "flagship:alex", "flagship:cardano-node"):
            self.assertIn(f"`{slice_id}`", block,
                          msg=f"open slice {slice_id} missing")

    def test_summary_counts_match_json(self) -> None:
        data = json.loads(TRACKS.read_text(encoding="utf-8"))
        total = len(data["tracks"])
        open_ = [t for t in data["tracks"] if t.get("status") != "DONE"]
        text = TODO.read_text(encoding="utf-8")
        block = text[text.index(BEGIN):text.index(END)]
        self.assertIn(
            f"Active Tracks: {len(open_)}/{total} open "
            f"({total - len(open_)}/{total} DONE)", block)

    def test_human_entries_preserved(self) -> None:
        text = TODO.read_text(encoding="utf-8")
        for marker in HUMAN_MARKERS:
            self.assertIn(marker, text, msg=f"human entry lost: {marker}")

    def test_dashboard_todo_parsing_compatible(self) -> None:
        """Sync block adds no checkboxes/``##`` sections to the count."""
        import importlib.util
        spec = importlib.util.spec_from_file_location(
            "render_project_dashboard",
            REPO / "scripts" / "render_project_dashboard.py")
        mod = importlib.util.module_from_spec(spec)
        sys.modules["render_project_dashboard"] = mod
        spec.loader.exec_module(mod)
        live = mod.collect_todo(REPO)
        with tempfile.TemporaryDirectory() as tmp:
            stripped = TODO.read_text(encoding="utf-8")
            head, _, tail = stripped.split(BEGIN)[0], BEGIN, None
            end_at = stripped.index(END) + len(END)
            # Drop the whole block plus one trailing newline, as --sync
            # would leave the file had markers never been inserted.
            no_block = stripped[:stripped.index(BEGIN)] + \
                stripped[end_at + 1 if stripped[end_at:end_at + 1] == "\n"
                         else end_at:]
            _ = head, tail  # silence linters; split above is structural
            Path(tmp, "TODO.md").write_text(no_block, encoding="utf-8")
            without = mod.collect_todo(Path(tmp))
        self.assertEqual((live["done"], live["total"]), (147, 188))
        self.assertEqual((without["done"], without["total"]),
                         (live["done"], live["total"]))
        self.assertEqual(len(without["open_items"]), len(live["open_items"]))


class PositiveTempSync(unittest.TestCase):
    """``+``: temp-copy sync is idempotent and tracks JSON edits."""

    def _stage(self, tmp: str) -> tuple[Path, Path]:
        tracks = Path(tmp, "tracks.json")
        todo = Path(tmp, "TODO.md")
        tracks.write_text(TRACKS.read_text(encoding="utf-8"), encoding="utf-8")
        todo.write_text(TODO.read_text(encoding="utf-8"), encoding="utf-8")
        return tracks, todo

    def test_sync_twice_byte_identical(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tracks, todo = self._stage(tmp)
            first = _run("--sync", "--tracks", str(tracks), "--todo", str(todo))
            self.assertEqual(first.returncode, 0, msg=first.stderr)
            snap = todo.read_bytes()
            second = _run("--sync", "--tracks", str(tracks), "--todo", str(todo))
            self.assertEqual(second.returncode, 0, msg=second.stderr)
            self.assertEqual(todo.read_bytes(), snap)
            check = _run("--check", "--tracks", str(tracks), "--todo", str(todo))
            self.assertEqual(check.returncode, 0, msg=check.stderr)

    def test_added_slice_syncs_cleanly(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tracks, todo = self._stage(tmp)
            data = json.loads(tracks.read_text(encoding="utf-8"))
            probe = {"id": "probe-slice-xyz", "title": "Probe slice",
                     "state": "READY_PARALLEL", "resource_class": "L",
                     "est_min": 15, "dep": "none"}
            for track in data["tracks"]:
                if track.get("id") == "toolchain-liblink-alpha1":
                    track["missing_to_100"].append(probe)
            tracks.write_text(json.dumps(data, indent=2), encoding="utf-8")
            proc = _run("--sync", "--tracks", str(tracks), "--todo", str(todo))
            self.assertEqual(proc.returncode, 0, msg=proc.stderr)
            block = todo.read_text(encoding="utf-8")
            self.assertIn("`probe-slice-xyz`", block)
            check = _run("--check", "--tracks", str(tracks), "--todo", str(todo))
            self.assertEqual(check.returncode, 0, msg=check.stderr)

    def test_outside_lines_byte_preserved(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tracks, todo = self._stage(tmp)
            before = todo.read_text(encoding="utf-8")
            before_outside = before[:before.index(BEGIN)] + \
                before[before.index(END) + len(END):]
            data = json.loads(tracks.read_text(encoding="utf-8"))
            data["tracks"][0]["engine_pct"] = 42
            tracks.write_text(json.dumps(data, indent=2), encoding="utf-8")
            proc = _run("--sync", "--tracks", str(tracks), "--todo", str(todo))
            self.assertEqual(proc.returncode, 0, msg=proc.stderr)
            after = todo.read_text(encoding="utf-8")
            after_outside = after[:after.index(BEGIN)] + \
                after[after.index(END) + len(END):]
            self.assertEqual(after_outside, before_outside)


class NegativeFailClosed(unittest.TestCase):
    """``-``: bad markers, drift, and bad JSON fail closed, no corruption."""

    def _stage(self, tmp: str) -> tuple[Path, Path]:
        tracks = Path(tmp, "tracks.json")
        todo = Path(tmp, "TODO.md")
        tracks.write_text(TRACKS.read_text(encoding="utf-8"), encoding="utf-8")
        todo.write_text(TODO.read_text(encoding="utf-8"), encoding="utf-8")
        return tracks, todo

    def test_missing_markers_check_fails(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tracks, todo = self._stage(tmp)
            text = todo.read_text(encoding="utf-8")
            todo.write_text(text.replace(BEGIN, "").replace(END, ""),
                            encoding="utf-8")
            proc = _run("--check", "--tracks", str(tracks), "--todo", str(todo))
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("markers missing", proc.stderr)

    def test_unclosed_marker_check_fails(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tracks, todo = self._stage(tmp)
            text = todo.read_text(encoding="utf-8")
            todo.write_text(text.replace(END, ""), encoding="utf-8")
            proc = _run("--check", "--tracks", str(tracks), "--todo", str(todo))
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("unclosed", proc.stderr)

    def test_drifted_content_check_fails_with_diff(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tracks, todo = self._stage(tmp)
            text = todo.read_text(encoding="utf-8")
            todo.write_text(text.replace("Open Slices:", "Open SLICES:",
                                         1), encoding="utf-8")
            proc = _run("--check", "--tracks", str(tracks), "--todo", str(todo))
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("drifted", proc.stderr)

    def test_corrupt_json_fails_closed_without_touching_todo(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tracks, todo = self._stage(tmp)
            snap = todo.read_bytes()
            tracks.write_text("{ not valid json", encoding="utf-8")
            for flag in ("--check", "--sync"):
                proc = _run(flag, "--tracks", str(tracks), "--todo", str(todo))
                self.assertNotEqual(proc.returncode, 0, msg=flag)
            self.assertEqual(todo.read_bytes(), snap)

    def test_missing_json_fails_closed_without_touching_todo(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tracks, todo = self._stage(tmp)
            snap = todo.read_bytes()
            tracks.unlink()
            for flag in ("--check", "--sync"):
                proc = _run(flag, "--tracks", str(tracks), "--todo", str(todo))
                self.assertNotEqual(proc.returncode, 0, msg=flag)
            self.assertEqual(todo.read_bytes(), snap)

    def test_missing_markers_sync_inserts_at_top(self) -> None:
        """Fresh ``TODO.md`` without markers gains the block after ``#``."""
        with tempfile.TemporaryDirectory() as tmp:
            tracks = Path(tmp, "tracks.json")
            todo = Path(tmp, "TODO.md")
            tracks.write_text(TRACKS.read_text(encoding="utf-8"),
                              encoding="utf-8")
            todo.write_text("# TODO\n\n## Human Section\n\n- [ ] kept\n",
                            encoding="utf-8")
            proc = _run("--sync", "--tracks", str(tracks), "--todo", str(todo))
            self.assertEqual(proc.returncode, 0, msg=proc.stderr)
            text = todo.read_text(encoding="utf-8")
            self.assertLess(text.index(BEGIN), text.index("## Human Section"))
            self.assertIn("- [ ] kept", text)
            check = _run("--check", "--tracks", str(tracks), "--todo", str(todo))
            self.assertEqual(check.returncode, 0, msg=check.stderr)


if __name__ == "__main__":
    unittest.main()
