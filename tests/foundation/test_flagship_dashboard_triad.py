# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Lane 54 ``flagship-dashboard``.

Positive (+): a synthetic 9-app status document with recorded build
stdout blocks, on-disk build products (real size + SHA-256), and
test-suite run logs renders all 9 apps, the KPI strip, the build-product
table, and the expandable log viewers; ``--check`` passes
deterministically (identical inputs render byte-identical HTML).

Negative (-): a missing status JSON fails closed (``--check`` exits
nonzero, no traceback); corrupt JSON fails closed the same way;
hostile ``<script>`` markup inside build/test logs renders escaped
(never as a live element); missing artifact files render as
``not built locally`` instead of crashing or inventing digests.

Regression: the real ``docs/reports/flagship-apps-status.json`` renders
all 9 apps deterministically, passes ``--check``, and passes the
external ``node --check`` gate in ``scripts/check_dashboard_js.py``.
"""

from __future__ import annotations

import importlib.util
import json
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


render = _load("render_flagship_dashboard")

NAMES = list(render.EXPECTED_APPS)


def _probe(name, verdict="pass", detail="byte-identical stdout"):
    return {
        "probe": name,
        "verdict": verdict,
        "detail": detail,
        "compile_rc": 0,
        "run_rc": 0,
        "source_sha256": "ab" * 32,
        "stdout": f"{name} ok vectors=4\n",
    }


def _synthetic_doc(hostile: bool = False):
    """Nine apps: six live probes, three drivers; optionally hostile logs."""
    log_extra = "<script>alert('xss')</script>" if hostile else ""
    probes = [
        _probe("cabal-solver"),
        _probe("ghcup-plan"),
        _probe("pandoc-render"),
        _probe("simplex-stm-queue"),
        _probe("simplex-smp-frame"),
        _probe("simplex-ratchet"),
        _probe("cardano-cbor-frame"),
        _probe("cardano-whnf"),
        _probe("cardano-ledger"),
        _probe("shellcheck-lint"),
    ]
    if hostile:
        probes[0] = dict(probes[0], stdout="cabal-solver ok\n" + log_extra)
        probes[-1] = dict(probes[-1], stdout=log_extra + "\nshellcheck ok\n")
    by_app = {
        "cabal-install": ["cabal-solver"],
        "ghcup": ["ghcup-plan"],
        "pandoc": ["pandoc-render"],
        "simplex-chat": ["simplex-stm-queue", "simplex-smp-frame",
                         "simplex-ratchet"],
        "cardano-node": ["cardano-cbor-frame", "cardano-whnf",
                         "cardano-ledger"],
        "alex": [],
        "happy": [],
        "hscolour": [],
        "ShellCheck": ["shellcheck-lint"],
    }
    apps = [
        {
            "name": name,
            "package": name,
            "version": "9.9",
            "kind": ("live-probe" if by_app[name] else "library-driver"),
            "status": ("probed-pass" if by_app[name] else "driver-evidence"),
            "blocker": f"honest blocker for {name}",
            "probes": by_app[name],
        }
        for name in NAMES
    ]
    return {"apps": apps, "probes": probes}


def _write_repo(files: dict[str, str]) -> Path:
    """Create a scratch repo dir with the given relative files; return it."""
    tmp = Path(tempfile.mkdtemp(prefix="flagship-dash-"))
    for rel, text in files.items():
        path = tmp / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text, encoding="utf-8")
    return tmp


class PositiveTest(unittest.TestCase):
    """Synthetic recorded data renders every required surface cleanly."""

    def test_nine_apps_kpis_products_and_logs(self):
        repo = _write_repo({
            "docs/reports/flagship-apps-status.json":
                json.dumps(_synthetic_doc()),
            "scripts/eco_cabal_install.py": "INSTALL_VERSION = 1\n",
        })
        try:
            generated, records, summary, snapshot, html_text = render.build(
                repo)
            self.assertEqual(summary["apps_total"], 9)
            self.assertEqual(summary["apps_passing"], 9)
            self.assertEqual(summary["probe_pass"], 10)
            self.assertEqual(summary["probe_total"], 10)
            self.assertEqual(summary["cli_byte_identical_apps"], 6)
            names = [r["name"] for r in records]
            self.assertEqual(names, NAMES)
            for name in NAMES:
                self.assertIn(name, html_text)
            for token in ("Executive KPIs", "Per-App Summary Matrix",
                          "Per-App Dossiers", "Build products", "Build log",
                          "Test-suite run log", "Check commands",
                          "cabal-solver ok vectors=4",
                          "shellcheck-lint", "cockpit-nav-wrap",
                          "ghc_jvm_theme", "scrollbar-gutter: stable",
                          "max-width: 1440px"):
                self.assertIn(token, html_text)
            # On-disk product carries its real size and SHA-256 prefix.
            cabal = next(r for r in records if r["name"] == "cabal-install")
            eco = next(p for p in cabal["products"]
                       if p["path"] == "scripts/eco_cabal_install.py")
            self.assertTrue(eco["present"])
            self.assertEqual(eco["size_bytes"], len("INSTALL_VERSION = 1\n"))
            self.assertEqual(len(eco["sha_prefix"]), 12)
            self.assertEqual(len(eco["sha_full"]), 64)
            # Every recorded stdout block is shown, escaped, in a log viewer.
            self.assertIn("<pre class=\"log\">", html_text)
            self.assertIn("cabal-solver ok vectors=4", html_text)
            # No scope claim beyond probe/admission honesty.
            self.assertNotIn("Full Upstream", html_text)
            problems = render.check_outputs(html_text, snapshot, records)
            self.assertEqual(problems, [])
        finally:
            import shutil
            shutil.rmtree(repo, ignore_errors=True)

    def test_check_passes_deterministically(self):
        repo = _write_repo({
            "docs/reports/flagship-apps-status.json":
                json.dumps(_synthetic_doc()),
        })
        try:
            args = {"repo-root": str(repo), "status-json":
                    "docs/reports/flagship-apps-status.json",
                    "out-html": "docs/reports/flagship-dashboard.html",
                    "out-json": "docs/reports/flagship-dashboard.json",
                    "out-md": "docs/reports/FLAGSHIP-DASHBOARD.md"}
            first = render.build(repo)
            second = render.build(repo)
            self.assertEqual(first[4], second[4])
            self.assertEqual(first[2], second[2])
            self.assertEqual(render.main(["--repo-root", str(repo),
                                          "--check"]), 0)
            self.assertEqual(render.main(["--repo-root", str(repo),
                                          "--check"]), 0)
        finally:
            import shutil
            shutil.rmtree(repo, ignore_errors=True)


class NegativeTest(unittest.TestCase):
    """Corrupt inputs and hostile logs fail closed; never crash or inject."""

    def test_missing_json_fails_closed(self):
        repo = _write_repo({})
        try:
            self.assertEqual(render.main(["--repo-root", str(repo),
                                          "--check"]), 1)
        finally:
            import shutil
            shutil.rmtree(repo, ignore_errors=True)

    def test_corrupt_json_fails_closed(self):
        repo = _write_repo({
            "docs/reports/flagship-apps-status.json": "{not json{{{",
        })
        try:
            self.assertEqual(render.main(["--repo-root", str(repo),
                                          "--check"]), 1)
        finally:
            import shutil
            shutil.rmtree(repo, ignore_errors=True)

    def test_hostile_logs_escape_cleanly(self):
        repo = _write_repo({
            "docs/reports/flagship-apps-status.json":
                json.dumps(_synthetic_doc(hostile=True)),
        })
        try:
            generated, records, summary, snapshot, html_text = render.build(
                repo)
            self.assertNotIn("<script>alert('xss')</script>", html_text)
            self.assertIn("&lt;script&gt;alert(", html_text)
            problems = render.check_inline_js(html_text)
            self.assertEqual(problems, [])
            # Hostile text must not break the JS gate either.
            self.assertEqual(render.main(["--repo-root", str(repo),
                                          "--check"]), 0)
        finally:
            import shutil
            shutil.rmtree(repo, ignore_errors=True)

    def test_missing_artifacts_fail_closed(self):
        repo = _write_repo({
            "docs/reports/flagship-apps-status.json":
                json.dumps(_synthetic_doc()),
        })
        try:
            _, records, _, _, html_text = render.build(repo)
            cabal = next(r for r in records if r["name"] == "cabal-install")
            self.assertTrue(all(not p["present"]
                                for p in cabal["products"]))
            self.assertIn("not built locally", html_text)
            self.assertNotIn("sha_prefix-placeholder", html_text)
        finally:
            import shutil
            shutil.rmtree(repo, ignore_errors=True)


class RegressionTest(unittest.TestCase):
    """The real matrix status renders deterministically and passes all gates."""

    def test_real_status_renders_and_passes(self):
        status = REPO / "docs/reports/flagship-apps-status.json"
        self.assertTrue(status.is_file(), "real status JSON must exist")
        first = render.build(REPO)
        second = render.build(REPO)
        self.assertEqual(first[4], second[4])
        _, records, summary, snapshot, html_text = first
        self.assertEqual([r["name"] for r in records], NAMES)
        self.assertEqual(summary["apps_total"], 9)
        self.assertEqual(summary["probe_pass"], 10)
        self.assertEqual(summary["probe_total"], 10)
        problems = render.check_outputs(html_text, snapshot, records)
        self.assertEqual(problems, [])
        self.assertEqual(render.main(["--repo-root", str(REPO),
                                      "--check"]), 0)

    def test_real_html_passes_node_gate(self):
        html_path = REPO / "docs/reports/flagship-dashboard.html"
        self.assertTrue(html_path.is_file(), "rendered HTML must exist")
        checker = _load("check_dashboard_js")
        errors = checker.lint_file(html_path)
        self.assertEqual(errors, [])


if __name__ == "__main__":
    unittest.main()
