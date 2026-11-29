#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Mandatory +/-/Regression test triad (INV-QUAL-007) for the 10-Chapter
GHC-NG Technical Manual renderer and mechanical source-citation verifier.

Covers:
  - Positive (+): renders HTML dashboard + companion Markdown, verifies all 10
    chapters, 4 inline SVG diagrams (including 7-Axis North Star radar),
    Chapter 1 interactive registry search/filter, 100% verified on-disk source
    paths under --check, and external node --check JS lint.
  - Negative (-): nonexistent source path in registry.json or chapter prose,
    missing chapter, or malformed manifest fails closed without writing partial
    output.
  - Regression: deterministic byte-identical re-render, zero uninterpolated or
    banned tokens, and honest flagship-apps / release-distribution /
    dependent-haskell status reporting.
"""

from __future__ import annotations

import json
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
RENDERER = REPO / "scripts" / "render_ghc_ng_docs.py"
JS_LINTER = REPO / "scripts" / "check_dashboard_js.py"
MANUAL_DIR = REPO / "docs" / "architecture" / "ghc-ng-manual"
HTML_OUT = REPO / "docs" / "reports" / "ghc-ng-architecture.html"
MD_OUT = REPO / "docs" / "architecture" / "GHC-NG-TECHNICAL-MANUAL.md"


def _run(*args: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [sys.executable, *args],
        cwd=str(REPO),
        capture_output=True,
        text=True,
        timeout=60,
    )


class TestGhcNgDocsTriad(unittest.TestCase):
    # ------------------------------------------------------------------
    # Positive (+) tests
    # ------------------------------------------------------------------

    def test_positive_render_check_and_js_lint(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_dir = Path(tmp)
            html_p = tmp_dir / "ghc-ng-architecture.html"
            md_p = tmp_dir / "GHC-NG-TECHNICAL-MANUAL.md"

            res = _run(
                str(RENDERER),
                "--repo-root", str(REPO),
                "--manual-dir", str(MANUAL_DIR),
                "--html-out", str(html_p),
                "--md-out", str(md_p),
            )
            self.assertEqual(res.returncode, 0, msg=res.stderr)
            self.assertTrue(html_p.is_file())
            self.assertTrue(md_p.is_file())

            html_doc = html_p.read_text(encoding="utf-8")
            md_doc = md_p.read_text(encoding="utf-8")

            # All 10 chapters present with anchors
            for i in range(10):
                self.assertIn(f'id="ch{i:02d}"', html_doc)
                self.assertIn(f"## Chapter {i} ", md_doc)

            # 6 inline SVG diagrams including concentric lineage, 7-Axis North Star radar, stage-by-stage pipeline diff, and RTS/toolchain decoupling
            self.assertGreaterEqual(html_doc.count('<svg class="arch-svg"'), 6)
            self.assertIn("7-AXIS NORTH STAR PROFILE", html_doc)
            self.assertIn("INNERMOST CORE", html_doc)
            self.assertIn("MIDDLE LAYER", html_doc)
            self.assertIn("OUTER LAYER", html_doc)
            self.assertIn("ELIMINATED: cc -E", html_doc)
            self.assertIn("ELIMINATED: iserv", html_doc)
            self.assertIn("ELIMINATED: .s/.ll/as/ld", html_doc)
            self.assertIn("H_sem CAS Hit", html_doc)
            self.assertIn("H_mstg CAS Hit", html_doc)
            self.assertIn("Standalone liblink", html_doc)
            self.assertIn("system-cxx-std-lib", html_doc)
            self.assertIn("ghc-toolchain", html_doc)
            self.assertIn("PlatformToolchain.hs", html_doc)
            self.assertIn("LibLink.h", html_doc)

            # Chapter 1 interactive search/filter controls & registry rows
            for elem_id in ("regSearch", "regSubsystem", "regStatus", "regClear", "regCount", "regTable"):
                self.assertIn(f'id="{elem_id}"', html_doc)
            self.assertGreaterEqual(html_doc.count('class="reg-row"'), 25)

            # --check passes cleanly
            chk = _run(
                str(RENDERER),
                "--repo-root", str(REPO),
                "--manual-dir", str(MANUAL_DIR),
                "--html-out", str(html_p),
                "--md-out", str(md_p),
                "--check",
            )
            self.assertEqual(chk.returncode, 0, msg=chk.stderr)
            self.assertIn("ghc-ng-docs CHECK OK", chk.stdout)

            # External node --check JS lint passes
            js = _run(str(JS_LINTER), str(html_p))
            self.assertEqual(js.returncode, 0, msg=js.stderr)
            self.assertIn("js-lint OK", js.stdout)

    # ------------------------------------------------------------------
    # Negative (-) tests
    # ------------------------------------------------------------------

    def test_negative_nonexistent_registry_source_path_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_dir = Path(tmp)
            copy_dir = tmp_dir / "manual"
            shutil.copytree(MANUAL_DIR, copy_dir)
            reg_path = copy_dir / "registry.json"
            reg = json.loads(reg_path.read_text(encoding="utf-8"))
            reg["entries"][0]["paths"].append("native-hs/does-not-exist/GhostModule.hs")
            reg_path.write_text(json.dumps(reg, indent=2), encoding="utf-8")

            html_p = tmp_dir / "out.html"
            md_p = tmp_dir / "out.md"
            res = _run(
                str(RENDERER),
                "--repo-root", str(REPO),
                "--manual-dir", str(copy_dir),
                "--html-out", str(html_p),
                "--md-out", str(md_p),
            )
            self.assertNotEqual(res.returncode, 0)
            self.assertIn("does not exist on disk", res.stderr)
            self.assertFalse(html_p.exists(), "must not write partial HTML on failure")
            self.assertFalse(md_p.exists(), "must not write partial MD on failure")

    def test_negative_nonexistent_chapter_src_citation_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_dir = Path(tmp)
            copy_dir = tmp_dir / "manual"
            shutil.copytree(MANUAL_DIR, copy_dir)
            ch0 = copy_dir / "ch00-overview.md"
            ch0.write_text(
                ch0.read_text(encoding="utf-8")
                + "\n\nBogus citation: `src:does/not/exist/Fake.hs`.\n",
                encoding="utf-8",
            )
            res = _run(
                str(RENDERER),
                "--repo-root", str(REPO),
                "--manual-dir", str(copy_dir),
                "--check",
            )
            self.assertNotEqual(res.returncode, 0)
            self.assertIn("does/not/exist/Fake.hs", res.stderr)

    def test_negative_missing_chapter_and_malformed_manifest_fail_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_dir = Path(tmp)
            copy_dir = tmp_dir / "manual"
            shutil.copytree(MANUAL_DIR, copy_dir)

            # Drop Chapter 9 -> must fail closed
            ch_manifest = copy_dir / "chapters.json"
            data = json.loads(ch_manifest.read_text(encoding="utf-8"))
            data["chapters"] = data["chapters"][:-1]
            ch_manifest.write_text(json.dumps(data, indent=2), encoding="utf-8")

            html_p = tmp_dir / "out.html"
            md_p = tmp_dir / "out.md"
            res = _run(
                str(RENDERER),
                "--repo-root", str(REPO),
                "--manual-dir", str(copy_dir),
                "--html-out", str(html_p),
                "--md-out", str(md_p),
            )
            self.assertNotEqual(res.returncode, 0)
            self.assertIn("chapter IDs mismatch", res.stderr)
            self.assertFalse(html_p.exists())
            self.assertFalse(md_p.exists())

            # Corrupt JSON manifest -> must fail closed
            ch_manifest.write_text("{not valid json", encoding="utf-8")
            res2 = _run(
                str(RENDERER),
                "--repo-root", str(REPO),
                "--manual-dir", str(copy_dir),
                "--html-out", str(html_p),
                "--md-out", str(md_p),
            )
            self.assertNotEqual(res2.returncode, 0)
            self.assertFalse(html_p.exists())

    # ------------------------------------------------------------------
    # Regression tests
    # ------------------------------------------------------------------

    def test_regression_deterministic_hygiene_and_honest_status(self) -> None:
        # On-disk generated artifacts must pass --check directly
        chk = _run(str(RENDERER), "--check")
        self.assertEqual(chk.returncode, 0, msg=chk.stderr)

        with tempfile.TemporaryDirectory() as tmp:
            tmp_dir = Path(tmp)
            h1, m1 = tmp_dir / "a.html", tmp_dir / "a.md"
            h2, m2 = tmp_dir / "b.html", tmp_dir / "b.md"
            for hp, mp in ((h1, m1), (h2, m2)):
                r = _run(
                    str(RENDERER),
                    "--repo-root", str(REPO),
                    "--manual-dir", str(MANUAL_DIR),
                    "--html-out", str(hp),
                    "--md-out", str(mp),
                )
                self.assertEqual(r.returncode, 0, msg=r.stderr)

            html_1 = h1.read_text(encoding="utf-8")
            html_2 = h2.read_text(encoding="utf-8")
            md_1 = m1.read_text(encoding="utf-8")
            md_2 = m2.read_text(encoding="utf-8")
            self.assertEqual(html_1, html_2, "HTML render must be byte-identical")
            self.assertEqual(md_1, md_2, "Markdown render must be byte-identical")
            self.assertEqual(HTML_OUT.read_text(encoding="utf-8"), html_1)
            self.assertEqual(MD_OUT.read_text(encoding="utf-8"), md_1)

            # Zero uninterpolated / banned / bare bad tokens
            visible = re.sub(
                r"<(?:script|style)\b[^>]*>.*?</(?:script|style)>",
                "",
                html_1,
                flags=re.IGNORECASE | re.DOTALL,
            )
            self.assertNotIn("{_esc(", visible)
            self.assertIsNone(re.search(r"\{\{[A-Z0-9_:\-]+\}\}", visible))
            self.assertIsNone(re.search(r"<td\b[^>]*>\s*(?:NaN|undefined|None)\s*</td>", visible))
            self.assertIsNone(re.search(r"(?:linear-gradient|radial-gradient|backdrop-filter)", html_1, re.IGNORECASE))

            # Honest status reporting (INV-TEST-005)
            self.assertIn("flagship-apps", html_1)
            self.assertIn("PROBES ONLY", html_1)
            self.assertIn("dependent-haskell", html_1)
            self.assertIn("ISOLATED", html_1)
            self.assertIn("release-distribution", html_1)
            self.assertIn("75%", html_1)

            # Pass-3 source-truth regressions (M1-M5)
            self.assertNotIn("UNENTERED", html_1)
            self.assertIn("UNEVALUATED", html_1)
            self.assertIn("INDIRECTION", html_1)
            self.assertIn("RtsLock", html_1)
            self.assertIn("MAX_JVM_DIRECT_DEPTH = 1024", html_1)
            self.assertIn("MAX_THUNK_DIRECT_DEPTH = 640", html_1)
            self.assertIn("defineHiddenClassWithClassData(bytes, casClassData, false)", html_1)
            self.assertNotIn("defineHiddenClassWithClassData(bytes, verifiedDeps, true)", html_1)
            self.assertIn("2026-11-29-post-wave43-darwin3", html_1)
            self.assertIn("darwin-3", html_1)

            # Pass-4 editorial polish regressions: clickable footnotes, natural links, zero process jargon
            self.assertIn('class="footnotes-block"', html_1)
            self.assertIn('class="fn-ref"', html_1)
            self.assertIn('class="fn-back"', html_1)
            self.assertIn('class="doc-link"', html_1)
            jargon = re.findall(
                r"(?:\bINV-[A-Z]+-\d+\b|\bWO-[A-Z0-9-]+\b|\bBatch\s+\d+\b|\bSlot\s+\d+\b|\bLane\s+\d+\b|\bGoal\s+\d{4}\b)",
                visible,
            )
            self.assertEqual(jargon, [], f"process jargon leaked into reader-facing HTML: {jargon}")


if __name__ == "__main__":
    unittest.main()
