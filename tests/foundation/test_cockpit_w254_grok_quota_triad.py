# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 + / - / regression triad for w254 native quota probes.

Covers 5-provider ``/usage`` probing in ``scripts/agent_quotas.py``:
native headless PTY probes (fast print mode for ``claude``/``antigravity``,
interactive-TUI ``/usage`` keystrokes for ``grok``/``codex``/``muse`` under
``pty.openpty`` with a bounded non-blocking read), PII-free parsing of the
grok ``SuperGrok Heavy 39%`` / ``Weekly limit`` shapes, deterministic
codexbar-then-PTY-then-LKG fallback, and backward compatibility of the
4-provider codexbar path.
"""

from __future__ import annotations

import json
import os
import shutil
import stat
import sys
import tempfile
import time
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))

import agent_quotas as aq  # noqa: E402

# Note [w254 quota PTY fixtures]: realistic shapes captured from live runs
# (``claude -p /usage``, ``agy -p /usage``) plus the grok TUI ``/usage``
# shape; account identity is an example.com placeholder (real PII never
# belongs in fixtures either).
GROK_TUI_FIXTURE = (
    "Grok Code - interactive session\n"
    "\n"
    "Weekly limit\n"
    "SuperGrok Heavy 39% Resets: December 10, 12:00\n"
    "user tester@example.com logged in\n"
)

CLAUDE_PRINT_FIXTURE = (
    "You are currently using your subscription to power your Claude Code usage\n"
    "\n"
    "Current week (all models): 51% used \u00b7 resets Dec 14 at 6:59am (Asia/Seoul)\n"
    "Current week (Fable): 10% used \u00b7 resets Dec 14 at 6:59am (Asia/Seoul)\n"
)

AGY_TSV_FIXTURE = (
    "Gemini Models\tWeekly Limit Remaining\t54%\t2026-12-12T21:51:57Z\n"
    "Gemini Models\tFive Hour Limit Remaining\t87%\t2026-12-09T00:51:57Z\n"
    "Claude and GPT models\tWeekly Limit Remaining\t100%\t1970-01-01T00:00:00Z\n"
)

CODEX_TUI_FIXTURE = "TestPlanAlpha 12% Resets: tomorrow at noon\n"

MUSE_TUI_FIXTURE = "Weekly limit remaining 77%\n"


def _write_shim(tmp: str, name: str, body: str) -> str:
    fake = Path(tmp) / name
    fake.write_text(body, encoding="utf-8")
    fake.chmod(fake.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP
               | stat.S_IXOTH)
    return str(fake)


def _pty_env(tmp: str, bodies: dict[str, str]) -> dict[str, str]:
    """Map providers to hermetic shim binaries (never touches PATH)."""
    env: dict[str, str] = {}
    for provider, body in bodies.items():
        key = ("AGENT_QUOTAS_PTY_BIN_"
               + "".join(c if c.isalnum() else "_"
                         for c in provider).upper())
        if body.lstrip().startswith(("cat ", "printf ", "echo ", "sleep",
                                      "exit", "#!")):
            script = "#!/bin/sh\n" + body
        else:
            script = ("#!/bin/sh\ncat <<'SHIMEOF'\n" + body
                      + "\nSHIMEOF\n")
        env[key] = _write_shim(tmp, "pty-" + provider, script)
    env.pop("AGENT_QUOTAS_NO_PTY", None)
    return env


class W254PositiveTest(unittest.TestCase):
    """Positive (+): 5-provider PTY fixtures parse; end-to-end via shims."""

    def test_positive_grok_fixture_parses(self) -> None:
        card = aq.parse_pty_usage("grok", GROK_TUI_FIXTURE)
        self.assertEqual(card["provider"], "grok")
        self.assertEqual(card["label"], "Grok")
        self.assertEqual(card["status"], "ok")
        self.assertIsNone(card["error"])
        self.assertEqual(card["plan"], "SuperGrok Heavy")
        self.assertEqual(len(card["windows"]), 1)
        window = card["windows"][0]
        self.assertEqual(window["name"], "SuperGrok Heavy")
        self.assertEqual(window["used_pct"], 39.0)
        self.assertEqual(window["remaining_pct"], 61.0)
        self.assertEqual(window["reset_desc"], "December 10, 12:00")
        self.assertIsNotNone(card["weekly"])
        blob = json.dumps(card)
        self.assertNotIn("tester@example.com", blob)

    def test_positive_claude_print_fixture_parses(self) -> None:
        card = aq.parse_pty_usage("claude", CLAUDE_PRINT_FIXTURE)
        self.assertEqual(card["status"], "ok")
        self.assertEqual(card["label"], "Claude")
        by_name = {w["name"]: w for w in card["windows"]}
        self.assertEqual(by_name["Weekly"]["used_pct"], 51.0)
        self.assertEqual(by_name["Fable"]["used_pct"], 10.0)
        self.assertIn("Dec 14", by_name["Weekly"]["reset_desc"])

    def test_positive_agy_tsv_fixture_parses(self) -> None:
        card = aq.parse_pty_usage("antigravity", AGY_TSV_FIXTURE)
        self.assertEqual(card["status"], "ok")
        self.assertEqual(card["plan"], "Gemini Models")
        by_name = {w["name"]: w for w in card["windows"]}
        # Remaining 54% weekly -> 46% used; epoch-zero resets dropped.
        self.assertEqual(by_name["Weekly"]["used_pct"], 46.0)
        self.assertEqual(by_name["Weekly"]["resets_at"],
                         "2026-12-12T21:51:57Z")
        self.assertEqual(by_name["Weekly"]["window_minutes"], 10080.0)
        self.assertEqual(by_name["Five Hour"]["used_pct"], 13.0)
        self.assertNotIn("1970", json.dumps(card))

    def test_positive_five_providers_end_to_end_via_shims(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            lkg = str(Path(tmp) / "lkg.json")
            bodies = {
                "muse": MUSE_TUI_FIXTURE,
                "antigravity": AGY_TSV_FIXTURE,
                "claude": CLAUDE_PRINT_FIXTURE,
                "codex": CODEX_TUI_FIXTURE,
                "grok": GROK_TUI_FIXTURE,
            }
            snap_before = None
            try:
                snap_before = aq.SNAPSHOT_PATH.read_bytes()
            except OSError:
                snap_before = None

            def _restore() -> None:
                try:
                    if snap_before is None:
                        aq.SNAPSHOT_PATH.unlink(missing_ok=True)
                    else:
                        aq.SNAPSHOT_PATH.write_bytes(snap_before)
                except OSError:
                    pass

            self.addCleanup(_restore)
            with mock.patch.dict(os.environ, _pty_env(tmp, bodies),
                                 clear=False):
                result = aq.probe_agent_quotas(
                    timeout_s=10.0,
                    cli_path=os.path.join(tmp, "no-codexbar"),
                    lkg_path=lkg)
            self.assertFalse(result["cli_found"])
            self.assertTrue(result["probed"])
            self.assertEqual(len(result["providers"]), 5)
            by_prov = {c["provider"]: c for c in result["providers"]}
            self.assertEqual(set(by_prov),
                             {"muse", "antigravity", "claude", "codex",
                              "grok"})
            for card in result["providers"]:
                self.assertEqual(card["status"], "ok", card["provider"])
                self.assertTrue(card["windows"])
            self.assertEqual(by_prov["grok"]["plan"], "SuperGrok Heavy")
            self.assertEqual(
                by_prov["grok"]["windows"][0]["used_pct"], 39.0)
            self.assertEqual(
                by_prov["claude"]["windows"][0]["used_pct"], 51.0)
            self.assertEqual(
                by_prov["antigravity"]["windows"][0]["used_pct"], 46.0)
            snap = json.loads(aq.SNAPSHOT_PATH.read_text(
                encoding="utf-8"))
            self.assertTrue(snap["probed"])
            self.assertNotIn("tester@example.com", json.dumps(snap))

    def test_positive_pty_runner_returns_cleanly_live(self) -> None:
        if shutil.which("grok") is None:
            self.skipTest("grok CLI not installed")
        start = time.monotonic()
        try:
            text = aq._run_headless_pty(["grok"], "/usage\r", 5.0)
        except Exception as exc:  # noqa: BLE001 - must never raise
            self.fail(f"_run_headless_pty raised: {exc}")
        elapsed = time.monotonic() - start
        self.assertIsInstance(text, str)
        # Bounded: returns cleanly in ~5s even when the TUI stays mute.
        self.assertLess(elapsed, 15.0)


class W254NegativeTest(unittest.TestCase):
    """Negative (-): malformed/timeout PTY fails closed to codexbar/LKG."""

    def test_negative_malformed_pty_never_raises(self) -> None:
        for raw in ("", "\x1b[?25h]0;grok\x07\r\n", "not usage at all",
                    "100% of nothing", "Resets: never",
                    "user tester@example.com\nid 12345\n",
                    None, 42, ["x"], {"usedPercent": "nan"}):
            try:
                card = aq.parse_pty_usage("grok", raw)
            except Exception as exc:  # noqa: BLE001 - must never raise
                self.fail(f"parse_pty_usage raised on {raw!r}: {exc}")
            self.assertIsInstance(card, dict)
            self.assertEqual(card["provider"], "grok")
            self.assertEqual(card["label"], "Grok")
            self.assertIn(card["status"], ("error", "unavailable", "ok"))
            if card["status"] != "ok":
                self.assertFalse(card["windows"])
            blob = json.dumps(card)
            self.assertNotIn("tester@example.com", blob)
            self.assertNotIn("accountEmail", blob)
            self.assertNotIn("identity", blob)

    def test_negative_hanging_pty_shim_fails_closed_fast(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            bodies = {"grok": "sleep 30\n"}
            env = _pty_env(tmp, bodies)
            env["AGENT_QUOTAS_PTY_TIMEOUT_S"] = "1"
            with mock.patch.dict(os.environ, env, clear=False):
                start = time.monotonic()
                try:
                    card = aq._probe_pty("grok", timeout_s=2.0)
                except Exception as exc:  # noqa: BLE001
                    self.fail(f"_probe_pty raised: {exc}")
                elapsed = time.monotonic() - start
            self.assertIsNone(card)
            self.assertLess(elapsed, 10.0)

    def test_negative_missing_everything_is_unavailable(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            env = {"AGENT_QUOTAS_NO_PTY": "1",
                   "CODEXBAR_CLI": os.path.join(tmp, "no-such-cli"),
                   "PATH": tmp}
            with mock.patch.dict(os.environ, env, clear=False), \
                 mock.patch.object(aq, "LKG_PATH",
                                   Path(tmp) / "no-lkg.json"):
                self.assertIsNone(aq.find_cli())
                self.assertIsNone(aq._probe_pty("grok", timeout_s=1.0))
                result = aq.probe_agent_quotas(timeout_s=2.0)
        self.assertFalse(result["probed"])
        self.assertFalse(result["cli_found"])
        self.assertEqual(len(result["providers"]), 5)
        for card in result["providers"]:
            self.assertEqual(card["status"], "unavailable")
            self.assertFalse(card.get("stale"))

    def test_negative_pty_error_keeps_codexbar_card_then_lkg(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            lkg = str(Path(tmp) / "lkg.json")
            good = _write_shim(
                tmp, "CodexBarCLI",
                "#!/bin/sh\ncat <<'EOF'\n"
                + json.dumps([{
                    "provider": "claude",
                    "usage": {
                        "primary": {
                            "usedPercent": 39,
                            "resetsAt": "2026-12-10T12:00:00Z",
                            "windowMinutes": 10080,
                            "resetDescription": "December 10, 12:00",
                        },
                    },
                    "rateWindowLabels": {"primary": "Weekly"},
                }]) + "\nEOF\n")
            first = aq.probe_agent_quotas(
                providers=["claude"], timeout_s=10.0,
                cli_path=good, lkg_path=lkg)
            self.assertEqual(first["providers"][0]["status"], "ok")
            slow = _write_shim(tmp, "SlowCLI", "#!/bin/sh\nsleep 30\n")
            env = {"AGENT_QUOTAS_NO_PTY": "1"}
            with mock.patch.dict(os.environ, env, clear=False):
                second = aq.probe_agent_quotas(
                    providers=["claude"], timeout_s=1.0,
                    cli_path=slow, lkg_path=lkg)
            card = second["providers"][0]
            self.assertEqual(card["status"], "ok")
            self.assertTrue(card.get("stale"))
            self.assertIn("timed out", card.get("stale_reason") or "")
            self.assertEqual(card["windows"][0]["used_pct"], 39.0)


class W254RegressionTest(unittest.TestCase):
    """Regression: grok addition preserves codexbar behavior + budgets."""

    def test_regression_default_providers_stable(self) -> None:
        self.assertEqual(aq.DEFAULT_PROVIDERS,
                         ("muse", "antigravity", "claude", "codex",
                          "grok"))
        for provider in aq.DEFAULT_PROVIDERS:
            label = aq.PROVIDER_LABELS.get(provider)
            self.assertTrue(label, provider)
            self.assertNotIn("@", label)
        self.assertEqual(aq.PROVIDER_LABELS["grok"], "Grok")

    def test_regression_codexbar_paths_unchanged(self) -> None:
        raw = json.dumps([{
            "provider": "claude",
            "usage": {
                "secondary": {"usedPercent": 49, "windowMinutes": 10080,
                              "resetsAt": "2026-12-04T18:00:00Z"},
                "accountEmail": "tester@example.com",
            },
            "rateWindowLabels": {"secondary": "Weekly"},
        }])
        out = aq.parse_codexbar_payload(raw, provider_fallback="claude")
        self.assertEqual(len(out), 1)
        card = out[0]
        self.assertEqual(card["provider"], "claude")
        self.assertEqual(card["status"], "ok")
        self.assertEqual(card["windows"][0]["used_pct"], 49.0)
        self.assertNotIn("tester@example.com", json.dumps(out))
        # Unknown-provider PTY text still parses without a known label.
        other = aq.parse_pty_usage(
            "grok", "Weekly limit remaining 61%\n")
        self.assertEqual(other["status"], "ok")
        self.assertEqual(other["windows"][0]["used_pct"], 39.0)

    def test_positive_grok_live_tui_bar_shape_and_skips_codexbar(self) -> None:
        raw_bar = (
            "⠙Weekly limit (SuperGrok Heavy)"
            "████████████░░░░░░░░░░░░░░░░░░40%"
            "Resets: December 10, 12:00⠹⠸"
        )
        card = aq.parse_pty_usage("grok", raw_bar)
        self.assertEqual(card["status"], "ok")
        self.assertEqual(card["plan"], "SuperGrok Heavy")
        self.assertEqual(card["windows"][0]["used_pct"], 40.0)
        self.assertEqual(card["windows"][0]["remaining_pct"], 60.0)
        self.assertEqual(card["windows"][0]["reset_desc"], "December 10, 12:00")
        with mock.patch.object(aq, "_probe_codexbar",
                               side_effect=AssertionError("must skip codexbar")), \
                mock.patch.object(aq, "_probe_pty", return_value=card):
            got = aq._probe_one("codexbar", "grok", 9.0)
        self.assertEqual(got["status"], "ok")
        self.assertEqual(got["plan"], "SuperGrok Heavy")

    def test_positive_resolve_pty_cmd_fallback_bindir(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            fake = _write_shim(tmp, "grok", "#!/bin/sh\nexit 0\n")
            with mock.patch.dict(os.environ, {}, clear=False):
                os.environ.pop("AGENT_QUOTAS_PTY_BIN_GROK", None)
                with mock.patch.object(aq._shutil, "which", return_value=None), \
                        mock.patch.object(aq, "_PTY_FALLBACK_BIN_DIRS", (tmp,)):
                    self.assertEqual(
                        aq._resolve_pty_cmd("grok", ("grok",)), (fake,))

    def test_positive_cockpit_renders_five_quota_cards_with_grok(self) -> None:
        import importlib.util as _ilu
        import threading as _th

        def _load(name: str):
            spec = _ilu.spec_from_file_location(
                name, ROOT / "scripts" / (name + ".py"))
            mod = _ilu.module_from_spec(spec)
            sys.modules[name] = mod
            spec.loader.exec_module(mod)
            return mod

        rpd = _load("render_project_dashboard")
        srv = _load("cockpit_server")
        five = ["muse", "antigravity", "claude", "codex", "grok"]
        self.assertEqual([p for p, _, _ in rpd._QUOTA_STATIC_PROVIDERS], five)
        html = rpd.render_quotas_panel()
        for prov in five:
            self.assertIn('data-quota-provider="%s"' % prov, html)
        self.assertEqual(html.count("data-quota-provider="), 5)

        calls: dict = {}

        class _AQ:
            @staticmethod
            def probe_agent_quotas(**kwargs):
                calls.update(kwargs)
                return {"providers": [
                    {"provider": p} for p in kwargs.get("providers", [])]}

        state = srv.CockpitState.__new__(srv.CockpitState)
        state.lock = _th.Lock()
        state.quotas = {}
        state.last_quota_probe = 0.0
        saved = sys.modules.get("scripts.agent_quotas")
        parent = sys.modules.get("scripts")
        saved_attr = getattr(parent, "agent_quotas", None) if parent else None
        sys.modules["scripts.agent_quotas"] = _AQ  # type: ignore[assignment]
        if parent is not None:
            parent.agent_quotas = _AQ  # type: ignore[attr-defined]
        try:
            srv.probe_quotas(state)
        finally:
            if saved is not None:
                sys.modules["scripts.agent_quotas"] = saved
            else:
                sys.modules.pop("scripts.agent_quotas", None)
            if parent is not None and saved_attr is not None:
                parent.agent_quotas = saved_attr  # type: ignore[attr-defined]
        self.assertEqual(list(calls.get("providers", [])), five)
        self.assertEqual([p["provider"] for p in state.quotas["providers"]], five)

    def test_regression_all_hanging_probes_stay_bounded(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            lkg = str(Path(tmp) / "lkg.json")
            bodies = {p: "sleep 30\n" for p in aq.DEFAULT_PROVIDERS}
            env = _pty_env(tmp, bodies)
            env["AGENT_QUOTAS_PTY_TIMEOUT_S"] = "1"
            with mock.patch.dict(os.environ, env, clear=False):
                start = time.monotonic()
                try:
                    result = aq.probe_agent_quotas(
                        timeout_s=3.0,
                        cli_path=os.path.join(tmp, "no-codexbar"),
                        lkg_path=lkg)
                except Exception as exc:  # noqa: BLE001
                    self.fail(f"probe_agent_quotas raised: {exc}")
                elapsed = time.monotonic() - start
        self.assertLess(elapsed, 25.0)
        self.assertFalse(result["cli_found"])
        self.assertEqual(len(result["providers"]), 5)
        for card in result["providers"]:
            self.assertEqual(card["status"], "unavailable")


if __name__ == "__main__":
    unittest.main()
