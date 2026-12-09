# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 + / - / regression triad for the Lane 82 Live Agent Quotas."""

from __future__ import annotations

import json
import os
import socket
import stat
import subprocess
import sys
import tempfile
import threading
import time
import unittest
import urllib.error
import urllib.request
from http.server import ThreadingHTTPServer
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))

import agent_quotas as aq  # noqa: E402
import check_dashboard_js as jslint  # noqa: E402
import cockpit_server as cockpit  # noqa: E402
import dashboard_chrome as chrome  # noqa: E402
import render_project_dashboard as rpd  # noqa: E402

# Note [Agent quota fixtures]: realistic CodexBarCLI payload shapes captured
# from the live binary, with account identity replaced by example.com
# placeholders (real PII never belongs in fixtures either).
CLAUDE_PAYLOAD = json.dumps([{
    "source": "web",
    "provider": "claude",
    "usage": {
        "updatedAt": "2026-11-30T01:29:52Z",
        "primary": None,
        "secondary": {
            "windowMinutes": 10080,
            "resetsAt": "2026-12-04T18:00:00Z",
            "usedPercent": 49,
            "resetDescription": "Dec 5 at 3:00AM",
        },
        "tertiary": None,
        "extraRateWindows": [{
            "title": "Fable only",
            "id": "claude-weekly-scoped-fable",
            "window": {
                "windowMinutes": 10080,
                "resetsAt": "2026-12-04T18:00:00Z",
                "usedPercent": 63,
            },
        }],
        "accountEmail": "tester@example.com",
        "accountOrganization": "Example Org",
        "loginMethod": "Claude Max 20x",
        "identity": {
            "providerID": "claude",
            "accountEmail": "tester@example.com",
            "accountOrganization": "Example Org",
            "loginMethod": "Claude Max 20x",
        },
    },
    "pace": {
        "secondary": {
            "expectedUsedPercent": 33,
            "stage": "farAhead",
            "deltaPercent": 16,
            "willLastToReset": False,
            "etaSeconds": 207949,
            "summary": "16% in deficit | Expected 33% used | Runs out in 2d 9h",
        },
    },
    "rateWindowLabels": {"secondary": "Weekly"},
}])

CODEX_PAYLOAD = json.dumps([{
    "provider": "codex",
    "source": "oauth",
    "usage": {
        "updatedAt": "2026-11-30T01:31:08Z",
        "primary": None,
        "secondary": {
            "usedPercent": 100,
            "resetDescription": "Dec 5 at 10:03 AM",
            "resetsAt": "2026-12-05T01:03:26Z",
            "windowMinutes": 10080,
        },
        "tertiary": None,
        "accountEmail": "tester@example.com",
        "loginMethod": "self_serve_business_prolite",
        "planObservation": {
            "observedAt": "2026-11-30T01:31:08Z",
            "source": "usage_response",
            "rawPlan": "self_serve_business_prolite",
        },
        "identity": {
            "providerID": "codex",
            "accountEmail": "tester@example.com",
            "loginMethod": "self_serve_business_prolite",
        },
    },
    "rateWindowLabels": {"secondary": "Weekly"},
}])

ANTIGRAVITY_PAYLOAD = json.dumps([{
    "provider": "antigravity",
    "source": "cli",
    "usage": {
        "updatedAt": "2026-11-30T01:30:24Z",
        "primary": {
            "resetsAt": "2026-12-03T07:18:27Z",
            "usedPercent": 21.3376522064209,
            "windowMinutes": 10080,
            "resetDescription": "Weekly refresh in 3 days, 5 hours.",
        },
        "secondary": {
            "resetsAt": "2026-12-03T00:55:12Z",
            "usedPercent": 100,
            "windowMinutes": 10080,
            "resetDescription": "Weekly limit hit, refreshes in 2 days.",
        },
        "tertiary": None,
        "extraRateWindows": [{
            "id": "ag-gemini-5h",
            "title": "Gemini 5-hour",
            "window": {
                "windowMinutes": 300,
                "resetsAt": "2026-11-30T06:18:27Z",
                "usedPercent": 1.5676558017730713,
                "resetDescription": "5-hour refresh in 4 hours.",
            },
        }],
        "identity": {"providerID": "antigravity"},
    },
    "rateWindowLabels": {
        "primary": "Gemini Models",
        "secondary": "Claude and GPT",
    },
}])

MUSE_ERROR_PAYLOAD = json.dumps([{
    "provider": "muse",
    "source": "auto",
    "error": {
        "code": 1,
        "kind": "provider",
        "message": "Muse Code credentials are in Keychain, but CodexBar "
                   "is not allowed to read them.",
    },
}])


class AgentQuotasPositiveTest(unittest.TestCase):
    """Positive (+): realistic payloads normalize; routes serve; panel renders."""

    def test_positive_claude_secondary_extra_windows_and_pace(self) -> None:
        out = aq.parse_codexbar_payload(CLAUDE_PAYLOAD,
                                        provider_fallback="claude")
        self.assertEqual(len(out), 1)
        card = out[0]
        self.assertEqual(card["provider"], "claude")
        self.assertEqual(card["label"], "Claude")
        self.assertEqual(card["status"], "ok")
        self.assertIsNone(card["error"])
        self.assertEqual(card["plan"], "Claude Max 20x")
        names = [w["name"] for w in card["windows"]]
        self.assertEqual(names, ["Weekly", "Fable only"])
        for window in card["windows"]:
            self.assertAlmostEqual(window["remaining_pct"],
                                   100.0 - window["used_pct"])
        weekly = card["windows"][0]
        self.assertEqual(weekly["used_pct"], 49.0)
        self.assertEqual(weekly["remaining_pct"], 51.0)
        self.assertEqual(weekly["resets_at"], "2026-12-04T18:00:00Z")
        self.assertEqual(weekly["reset_desc"], "Dec 5 at 3:00AM")
        self.assertIn("Runs out in 2d 9h", card["pace"])
        self.assertTrue(card["updated_at"])

    def test_positive_codex_weekly_exhausted(self) -> None:
        out = aq.parse_codexbar_payload(CODEX_PAYLOAD,
                                        provider_fallback="codex")
        self.assertEqual(len(out), 1)
        card = out[0]
        self.assertEqual(card["provider"], "codex")
        self.assertEqual(card["label"], "Codex")
        self.assertEqual(card["status"], "ok")
        self.assertEqual(len(card["windows"]), 1)
        self.assertEqual(card["windows"][0]["used_pct"], 100.0)
        self.assertEqual(card["windows"][0]["remaining_pct"], 0.0)
        self.assertTrue(card["plan"])

    def test_positive_antigravity_primary_secondary_extra(self) -> None:
        out = aq.parse_codexbar_payload(ANTIGRAVITY_PAYLOAD,
                                        provider_fallback="antigravity")
        self.assertEqual(len(out), 1)
        card = out[0]
        self.assertEqual(card["provider"], "antigravity")
        self.assertEqual(card["label"], "Antigravity")
        self.assertEqual(card["status"], "ok")
        names = [w["name"] for w in card["windows"]]
        self.assertEqual(names, ["Gemini Models", "Gemini 5-hour"])
        for window in card["windows"]:
            self.assertAlmostEqual(window["remaining_pct"],
                                   100.0 - window["used_pct"])

    def test_positive_muse_keychain_error_card(self) -> None:
        out = aq.parse_codexbar_payload(MUSE_ERROR_PAYLOAD,
                                        provider_fallback="muse")
        self.assertEqual(len(out), 1)
        card = out[0]
        self.assertEqual(card["provider"], "muse")
        self.assertEqual(card["label"], "Muse")
        self.assertEqual(card["status"], "error")
        self.assertIn("Keychain", card["error"] or "")
        self.assertLessEqual(len(card["error"] or ""), 220)

    def test_positive_api_quotas_returns_200_json(self) -> None:
        canned = {
            "probed": True,
            "probed_at": "2026-11-30T00:00:00Z",
            "cli_found": True,
            "providers": aq.parse_codexbar_payload(
                CLAUDE_PAYLOAD, provider_fallback="claude"),
        }
        cockpit.CockpitHandler.state = cockpit.CockpitState(ROOT)
        cockpit.CockpitHandler.state.quotas = canned
        server = ThreadingHTTPServer(("127.0.0.1", 0),
                                     cockpit.CockpitHandler)
        port = server.server_address[1]
        thread = threading.Thread(target=server.serve_forever,
                                  kwargs={"poll_interval": 0.05},
                                  daemon=True)
        thread.start()
        try:
            deadline = time.time() + 10.0
            while time.time() < deadline:
                try:
                    with socket.create_connection(("127.0.0.1", port),
                                                  timeout=1):
                        break
                except OSError:
                    time.sleep(0.05)
            with urllib.request.urlopen(
                    f"http://127.0.0.1:{port}/api/quotas",
                    timeout=15) as resp:
                self.assertEqual(resp.status, 200)
                self.assertIn("application/json",
                              resp.headers.get("Content-Type", ""))
                payload = json.loads(resp.read().decode("utf-8"))
            self.assertTrue(payload["probed"])
            self.assertEqual(len(payload["providers"]), 1)
            self.assertEqual(payload["providers"][0]["provider"], "claude")
            with urllib.request.urlopen(
                    f"http://127.0.0.1:{port}/api/live",
                    timeout=15) as resp2:
                live = json.loads(resp2.read().decode("utf-8"))
            self.assertIn("quotas", live)
            self.assertEqual(live["quotas"]["providers"][0]["label"],
                             "Claude")
        finally:
            server.shutdown()
            thread.join(timeout=10)
            server.server_close()

    def test_positive_api_quotas_refresh_triggers_probe(self) -> None:
        cockpit.CockpitHandler.state = cockpit.CockpitState(ROOT)
        sentinel = {
            "probed": True, "probed_at": "2026-11-30T00:00:00Z",
            "cli_found": False, "providers": [],
        }

        def _fake_probe(state: cockpit.CockpitState) -> None:
            with state.lock:
                state.quotas = sentinel

        server = ThreadingHTTPServer(("127.0.0.1", 0),
                                     cockpit.CockpitHandler)
        port = server.server_address[1]
        thread = threading.Thread(target=server.serve_forever,
                                  kwargs={"poll_interval": 0.05},
                                  daemon=True)
        thread.start()
        try:
            with mock.patch.object(cockpit, "probe_quotas",
                                   side_effect=_fake_probe):
                with urllib.request.urlopen(
                        f"http://127.0.0.1:{port}/api/quotas?refresh=1",
                        timeout=15) as resp:
                    self.assertEqual(resp.status, 200)
                    payload = json.loads(resp.read().decode("utf-8"))
            self.assertEqual(payload, sentinel)
        finally:
            server.shutdown()
            thread.join(timeout=10)
            server.server_close()

    def test_positive_render_emits_quota_panel(self) -> None:
        html = rpd.render_quotas_panel()
        self.assertIn('id="agent-quotas-panel"', html)
        self.assertIn('id="quotaRefreshBtn"', html)
        self.assertIn("/api/quotas?refresh=1", chrome.live_client_js())
        for prov, label in (("muse", "Muse"),
                            ("antigravity", "Antigravity"),
                            ("claude", "Claude"),
                            ("codex", "Codex")):
            self.assertIn(f'data-quota-provider="{prov}"', html)
            self.assertIn(label, html)
        self.assertIn("live via cockpit_server.py", html)
        self.assertIn("patchQuotas", chrome.live_client_js())
        # Note [w254 grok quota split]: the ``grok`` provider (label
        # ``Grok``) is probed/normalized by ``agent_quotas`` while the
        # static panel chips stay owned by slot-12.
        self.assertIn("grok", aq.DEFAULT_PROVIDERS)
        self.assertEqual(aq.PROVIDER_LABELS.get("grok"), "Grok")
        self.assertEqual(len(aq.DEFAULT_PROVIDERS), 5)


class AgentQuotasNegativeTest(unittest.TestCase):
    """Negative (-): malformed input, missing CLI, timeouts, errors, PII."""

    def test_negative_malformed_json_never_raises(self) -> None:
        for raw in ("", "not json at all", "[1,2", '{"a": 1}', "null",
                    "[null, 42, \"x\"]"):
            try:
                out = aq.parse_codexbar_payload(raw, provider_fallback="x")
            except Exception as exc:  # noqa: BLE001 - must never raise
                self.fail(f"parse raised on {raw!r}: {exc}")
            self.assertIsInstance(out, list)
            blob = json.dumps(out)
            self.assertNotIn("tester@example.com", blob)

    def test_negative_missing_cli_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            env = {"CODEXBAR_CLI": os.path.join(tmp, "no-such-cli"),
                   "PATH": tmp}
            with mock.patch.dict(os.environ, env, clear=False), \
                 mock.patch.object(aq, "_PTY_FALLBACK_BIN_DIRS", ()), \
                 mock.patch.object(aq, "LKG_PATH", Path(tmp) / "no-lkg.json"):
                self.assertIsNone(aq.find_cli())
                result = aq.probe_agent_quotas(timeout_s=2.0)
        self.assertFalse(result["probed"])
        self.assertFalse(result["cli_found"])
        self.assertEqual(len(result["providers"]), 5)
        self.assertEqual([c["provider"] for c in result["providers"]],
                         ["muse", "antigravity", "claude", "codex", "grok"])
        for card in result["providers"]:
            self.assertEqual(card["status"], "unavailable")
            self.assertTrue(card["error"])

    def test_negative_timeout_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            fake = Path(tmp) / "CodexBarCLI"
            fake.write_text("#!/bin/sh\nsleep 30\n", encoding="utf-8")
            fake.chmod(fake.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP
                       | stat.S_IXOTH)
            with mock.patch.object(aq, "LKG_PATH", Path(tmp) / "no-lkg.json"):
                result = aq.probe_agent_quotas(providers=["claude"],
                                               timeout_s=1.0,
                                               cli_path=str(fake))
        self.assertTrue(result["probed"])
        self.assertTrue(result["cli_found"])
        card = result["providers"][0]
        self.assertEqual(card["status"], "error")
        self.assertIn("timed out", card["error"] or "")

    def test_negative_provider_error_object_and_truncation(self) -> None:
        long_msg = "E" * 500
        raw = json.dumps([{"provider": "codex",
                            "error": {"code": 7, "message": long_msg}}])
        out = aq.parse_codexbar_payload(raw, provider_fallback="codex")
        self.assertEqual(out[0]["status"], "error")
        self.assertLessEqual(len(out[0]["error"] or ""), 220)

    def test_negative_pii_never_leaves_module(self) -> None:
        for raw, prov in ((CLAUDE_PAYLOAD, "claude"),
                          (CODEX_PAYLOAD, "codex"),
                          (ANTIGRAVITY_PAYLOAD, "antigravity"),
                          (MUSE_ERROR_PAYLOAD, "muse")):
            blob = json.dumps(aq.parse_codexbar_payload(
                raw, provider_fallback=prov))
            for secret in ("tester@example.com", "Example Org", "identity",
                           "accountEmail", "accountOrganization"):
                self.assertNotIn(secret, blob,
                                 f"PII leak for {prov}: {secret!r}")

    def test_negative_snapshot_file_is_pii_free(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            fake = Path(tmp) / "CodexBarCLI"
            fake.write_text(
                "#!/bin/sh\ncat <<'EOF'\n" + CLAUDE_PAYLOAD + "\nEOF\n",
                encoding="utf-8")
            fake.chmod(fake.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP
                       | stat.S_IXOTH)
            result = aq.probe_agent_quotas(providers=["claude"],
                                           timeout_s=10.0,
                                           cli_path=str(fake))
        self.assertEqual(result["providers"][0]["status"], "ok")
        snap = aq.SNAPSHOT_PATH.read_text(encoding="utf-8")
        for secret in ("tester@example.com", "Example Org", "identity",
                       "accountEmail", "accountOrganization"):
            self.assertNotIn(secret, snap,
                             f"PII leak in snapshot: {secret!r}")


class AgentQuotasRegressionTest(unittest.TestCase):
    """Regression: JS lint green on all dashboards; render deterministic."""

    def test_regression_check_dashboard_js_passes_all_dashboards(self) -> None:
        proc = subprocess.run(
            [sys.executable, "scripts/check_dashboard_js.py"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        self.assertEqual(proc.returncode, 0,
                         f"check_dashboard_js failed:\n{proc.stdout}\n"
                         f"{proc.stderr}")

    def test_regression_new_live_js_passes_node_check(self) -> None:
        errs = jslint.lint_html_js(
            "<!doctype html><html><body><script>"
            + chrome.live_client_js()
            + "</script></body></html>",
            label="live_client_js")
        self.assertEqual(errs, [])

    def test_regression_quota_panel_quota_css_present(self) -> None:
        css = chrome.chrome_css()
        for token in (".quota-grid", ".quota-card", ".quota-bar",
                      ".quota-refresh", "#agent-quotas-panel",
                      "patchQuotas"):
            haystack = css + chrome.live_client_js()
            self.assertIn(token, haystack, f"missing {token}")
        first = rpd.render_quotas_panel()
        second = rpd.render_quotas_panel()
        self.assertEqual(first, second)

    def test_regression_render_check_stays_deterministic(self) -> None:
        proc = subprocess.run(
            [sys.executable, "scripts/render_project_dashboard.py",
             "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        combined = proc.stdout + proc.stderr
        self.assertNotIn("not deterministic", combined,
                         "render lost determinism:\n" + combined)


if __name__ == "__main__":
    unittest.main()
