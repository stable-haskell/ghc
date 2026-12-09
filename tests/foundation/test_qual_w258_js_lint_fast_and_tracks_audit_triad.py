# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 + / - / regression triad for w258-19.

Defect under test (JS): ``scripts/check_dashboard_js.py`` spawned one cold
``node --check`` subprocess per ``<script>`` block (~44 across 7
dashboards), timing out past 300s under fleet CPU load. The fix batches
every block of a run into ONE ``node`` invocation (``node -e`` harness
over stdin/stdout, zero temp files) using the real V8 ``vm.Script``
parser per INV-QUAL-002, with per-block ``node --check`` kept as the
infra-failure fallback.

Feature under test (tracks): ``scripts/audit_tracks_truthfulness.py``
(INV-TEST-005) audits ``docs/reports/project-tracks.json`` against live
receipts and prints skeptical findings, distinguishing probe-only from
end-to-end shipped state. It must never modify the tracks file: writes
happen only under an explicit ``--write`` receipt path.

Positive (+): many valid blocks lint clean in exactly one node spawn;
the real tracks file audits to zero HIGH findings and ``--check`` passes.
Negative (-): a syntax error in one block of many names file+block+line;
unbalanced tags / external src still fail closed; premature DONE claims
(DONE below 100, DONE on a <50% dependency) fail ``--check``.
Regression: the exact stray-brace shape is attributed to its own block
index when buried among valid blocks; all shipped dashboards share one
node spawn; default audit runs write nothing and ``--write`` leaves the
tracks file byte-identical.
"""

from __future__ import annotations

import copy
import hashlib
import json
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))

import audit_tracks_truthfulness as audit  # noqa: E402
import check_dashboard_js as jslint  # noqa: E402

TRACKS = ROOT / "docs" / "reports" / "project-tracks.json"

# Exact regression shape from the dashboard-js gate history: a stray
# trailing '}' that once silently disabled dashboard hover/tooltips.
STRAY_BRACE = (
    "document.addEventListener('DOMContentLoaded',function(){"
    "try{var x=1;}catch(e){}})}"
)


def _counting_run(counter: list):
    import subprocess as _sp
    real_run = _sp.run

    def counting(*args, **kwargs):
        argv = args[0] if args else kwargs.get("args", [])
        if argv and str(argv[0]).endswith("node"):
            counter.append(list(argv))
        return real_run(*args, **kwargs)

    return counting


def _synthetic_tracks() -> dict:
    """Minimal tracks doc with one premature DONE and one honest ACTIVE."""
    return {
        "schema_version": 1,
        "tracks": [
            {
                "id": "foundation-half-built",
                "status": "ACTIVE",
                "priority": "P0",
                "engine_pct": 35,
                "prod_pct": 0,
                "title": "Foundation",
                "short_title": "Foundation",
                "depends_on": [],
                "missing_to_100": [{"id": "f:rest", "title": "rest"}],
                "delivered": [],
                "evidence": "",
                "checks": [],
            },
            {
                "id": "premature-e2e",
                "status": "DONE",
                "priority": "DONE",
                "engine_pct": 100,
                "prod_pct": 100,
                "title": "Full End-to-End Release",
                "short_title": "E2E Release",
                "depends_on": ["foundation-half-built"],
                "missing_to_100": [],
                "delivered": ["admission probe harness scaffold"],
                "evidence": "probe-only",
                "checks": [],
            },
        ],
    }


class JsBatchTriadTest(unittest.TestCase):
    def test_positive_many_valid_blocks_single_node_invocation(self):
        blocks = "".join(
            f"<script>var v{i} = {i}; function f{i}(x){{return x+v{i};}}"
            f"</script>"
            for i in range(12)
        )
        html = f"<!doctype html><html><body>{blocks}</body></html>"
        calls: list = []
        with mock.patch("subprocess.run",
                        side_effect=_counting_run(calls)):
            self.assertEqual(
                jslint.lint_html_js(html, label="many.html"), [])
        node_calls = [c for c in calls if c[:2] == [c[0], "-e"]
                      or "node" in str(c[0])]
        self.assertEqual(len(calls), 1,
                         f"expected ONE node spawn, got {len(calls)}")
        self.assertTrue(node_calls)

    def test_negative_middle_block_error_names_file_block_and_line(self):
        html = (
            "<html><body>"
            "<script>var a = 1;</script>"
            "<script>var b = ;</script>"
            "<script>var c = 3;</script>"
            "<script>var d = 4;</script>"
            "</body></html>"
        )
        errs = jslint.lint_html_js(html, label="m.html")
        self.assertEqual(len(errs), 1)
        self.assertIn("m.html", errs[0])
        self.assertIn("script[1]", errs[0])
        self.assertRegex(errs[0], r":\d+")

    def test_negative_unbalanced_and_external_src_fail_closed(self):
        unclosed = "<html><body><script>var x = 1;</body></html>"
        errs = jslint.lint_html_js(unclosed, label="unclosed.html")
        self.assertTrue(any("unbalanced <script>" in e for e in errs))

        ext = ('<html><body><script src="https://cdn.example/x.js">'
               "</script></body></html>")
        errs2 = jslint.lint_html_js(ext, label="ext.html")
        self.assertTrue(any("external HTTP(S) src" in e for e in errs2))

    def test_regression_stray_brace_attributed_and_dashboards_one_spawn(self):
        html = (
            "<html><body>"
            "<script>var ok = 1;</script>"
            f"<script>{STRAY_BRACE}</script>"
            "<script>var alsoOk = 2;</script>"
            "</body></html>"
        )
        errs = jslint.lint_html_js(html, label="repro.html")
        self.assertEqual(len(errs), 1)
        self.assertIn("repro.html", errs[0])
        self.assertIn("script[1]", errs[0])
        self.assertIn("JS syntax error", errs[0])

        existing = [ROOT / p for p in jslint.DEFAULT_DASHBOARDS
                    if (ROOT / p).is_file()]
        self.assertGreaterEqual(len(existing), 4,
                                "expected shipped dashboards on disk")
        pairs = [(str(p), p.read_text(encoding="utf-8")) for p in existing]
        calls: list = []
        with mock.patch("subprocess.run",
                        side_effect=_counting_run(calls)):
            by_label = jslint.lint_many_html(
                [(label, text) for label, text in pairs])
        for label, _ in pairs:
            self.assertEqual(by_label.get(label, "MISSING"), [],
                             f"{label} failed JS lint: "
                             f"{by_label.get(label)}")
        self.assertEqual(len(calls), 1,
                         f"all dashboards must share ONE node spawn, "
                         f"got {len(calls)} (pre-fix: ~44)")


class TracksAuditTriadTest(unittest.TestCase):
    def test_positive_real_tracks_pass_check_and_write_nothing(self):
        before = TRACKS.read_bytes()
        data = audit.load_tracks(TRACKS)
        findings = audit.audit_tracks(data, ROOT)
        high = [f for f in findings if f.severity == "HIGH"]
        self.assertEqual(high, [])
        self.assertEqual(audit.main(["--check"]), 0)
        self.assertEqual(TRACKS.read_bytes(), before)
        # Default runs print only: auditing a temp copy with a temp
        # repo root must create no files at all.
        with tempfile.TemporaryDirectory() as tmpd:
            tracks_path = Path(tmpd) / "tracks.json"
            tracks_path.write_text(json.dumps(data), encoding="utf-8")
            rc = audit.main(["--tracks", str(tracks_path),
                             "--repo-root", tmpd,
                             "--todo", str(Path(tmpd) / "TODO.md")])
            self.assertEqual(rc, 0)
            self.assertEqual(sorted(p.name for p in Path(tmpd).iterdir()),
                             ["tracks.json"])

    def test_negative_premature_done_fails_check(self):
        data = _synthetic_tracks()
        with tempfile.TemporaryDirectory() as tmpd:
            tracks_path = Path(tmpd) / "tracks.json"
            tracks_path.write_text(json.dumps(data), encoding="utf-8")
            findings = audit.audit_tracks(
                copy.deepcopy(data), Path(tmpd),
                todo_path=Path(tmpd) / "TODO.md")
            rules = {(f.severity, f.rule) for f in findings}
            self.assertIn(("HIGH", "done-depends-open"), rules)
            rc = audit.main(["--check", "--tracks", str(tracks_path),
                             "--repo-root", tmpd,
                             "--todo", str(Path(tmpd) / "TODO.md")])
            self.assertEqual(rc, 1)

            low_done = copy.deepcopy(data)
            low_done["tracks"][1]["engine_pct"] = 80
            low_done["tracks"][1]["depends_on"] = []
            low_path = Path(tmpd) / "low.json"
            low_path.write_text(json.dumps(low_done), encoding="utf-8")
            rc2 = audit.main(["--check", "--tracks", str(low_path),
                              "--repo-root", tmpd,
                              "--todo", str(Path(tmpd) / "TODO.md")])
            self.assertEqual(rc2, 1)
            findings2 = audit.audit_tracks(
                low_done, Path(tmpd),
                todo_path=Path(tmpd) / "TODO.md")
            self.assertIn("done-below-100",
                          {f.rule for f in findings2
                           if f.severity == "HIGH"})

    def test_regression_write_receipt_leaves_tracks_byte_identical(self):
        data = _synthetic_tracks()
        with tempfile.TemporaryDirectory() as tmpd:
            tracks_path = Path(tmpd) / "tracks.json"
            tracks_path.write_text(json.dumps(data), encoding="utf-8")
            before = tracks_path.read_bytes()
            digest = hashlib.sha256(before).hexdigest()
            receipt = Path(tmpd) / "audit-receipt.json"
            rc = audit.main(["--tracks", str(tracks_path),
                             "--repo-root", tmpd,
                             "--todo", str(Path(tmpd) / "TODO.md"),
                             "--write", str(receipt)])
            self.assertEqual(rc, 0)
            self.assertEqual(tracks_path.read_bytes(), before)
            saved = json.loads(receipt.read_text(encoding="utf-8"))
            self.assertEqual(saved["tracks_sha256"], digest)
            self.assertGreater(len(saved["findings"]), 0)


if __name__ == "__main__":
    unittest.main()
