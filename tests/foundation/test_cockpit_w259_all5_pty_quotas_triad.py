# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 + / - / regression triad for w259 all-5 PTY quota probes.

Live ``/tmp/jvm-ghc-events/agent-quotas.json`` showed ``grok`` (and
intermittently ``codex``) falling back to
``stale: true, stale_reason: 'pty probe failed or timed out'`` while
``muse``/``antigravity``/``claude`` succeeded: their TUIs boot slower and
swallow the single early ``/usage`` keystroke. ``scripts/agent_quotas.py``
now gives ``grok``/``codex`` roomier budgets, later first keystrokes and
``/usage`` re-sends until output settles, strips a wider ANSI/``\\r`` range,
reaps PTY children via ``SIGTERM``-then-``SIGKILL`` (no zombies), and
resolves ``/etc/profiles/per-user/angerman/bin/...`` without ``HOME``.

This triad drives synthetic PTY responders (a slow grok TUI that swallows
the first ``/usage``, a codex TUI, claude/agy print modes, a muse TUI)
through the real ``pty.openpty`` path and asserts parsing of the live grok
shape (``SuperGrok Heavy 39% Resets: December 10, 12:00``), timeout refusal,
and byte-shape compatibility of ``--self-test``/JSON output with
``cockpit_server.probe_quotas``.
"""

from __future__ import annotations

import json
import os
import shutil
import stat
import subprocess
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

# Note [w259 responder fixtures]: synthetic TUI shapes modeled on the live
# captures (grok ``SuperGrok Heavy 39% Resets: December 10, 12:00`` line, the
# codex ``<plan> <pct>% Resets:`` line, claude ``Current week`` print mode,
# agy TSV print mode, muse ``Weekly limit remaining`` TUI). PII below is an
# example.com placeholder; real account identity never belongs in fixtures.
GROK_PLAN = "SuperGrok Heavy"
GROK_LINE = "SuperGrok Heavy 39% Resets: December 10, 12:00"
CODEX_LINE = "TestPlanAlpha 12% Resets: tomorrow at noon"
CLAUDE_PRINT = (
    "You are using your subscription now\n"
    "Current week (all models): 51% used \u00b7 resets Dec 14 at 6:59am\n"
)
AGY_TSV = "Gemini Models\tWeekly Limit Remaining\t54%\t2026-12-12T21:51:57Z\n"
MUSE_LINE = "Weekly limit remaining 77%\n"


def _write_exe(tmp: str, name: str, body: str) -> str:
    fake = Path(tmp) / name
    fake.write_text(body, encoding="utf-8")
    fake.chmod(fake.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP
               | stat.S_IXOTH)
    return str(fake)


def _tui_responder(body: str, boot_delay: str = "0.5",
                   swallow_first: bool = False) -> str:
    """Python TUI responder: boots slowly, answers ``/usage``, then lingers.

    When *swallow_first* is true the first ``/usage`` line is ignored
    (slow-boot splash swallowing keystrokes, the live grok failure) and the
    fixture is printed only from the second ``/usage`` on — the w259
    re-send path is what settles this responder.
    """
    return (
        "#!/usr/bin/env python3\n"
        "import sys, time\n"
        "time.sleep(%s)\n"
        "seen = 0\n"
        "for _line in sys.stdin:\n"
        "    if '/usage' in _line:\n"
        "        seen += 1\n"
        "        if seen >= (%d):\n"
        "            sys.stdout.write(%r)\n"
        "            sys.stdout.flush()\n"
        "            break\n"
        "time.sleep(20)\n"
    ) % (boot_delay, 2 if swallow_first else 1, body)


def _print_responder(body: str) -> str:
    """Fast print-mode responder: prints the fixture and exits."""
    # The body travels as a printf *argument* (never the format string) so
    # quota payloads containing ``%`` (``54%``) survive verbatim.
    return ("#!/bin/sh\nprintf '%%s' '%s'\n"
            % body.replace("'", "'\\''"))


def _pty_env(tmp: str, bodies: dict[str, str]) -> dict[str, str]:
    """Map providers to hermetic responder binaries (never touches PATH)."""
    env: dict[str, str] = {}
    for provider, body in bodies.items():
        key = ("AGENT_QUOTAS_PTY_BIN_"
               + "".join(c if c.isalnum() else "_"
                         for c in provider).upper())
        env[key] = _write_exe(tmp, "pty-" + provider, body)
    env.pop("AGENT_QUOTAS_NO_PTY", None)
    return env


def _snapshot_guard(test: unittest.TestCase) -> None:
    try:
        before = aq.SNAPSHOT_PATH.read_bytes()
    except OSError:
        before = None

    def _restore() -> None:
        try:
            if before is None:
                aq.SNAPSHOT_PATH.unlink(missing_ok=True)
            else:
                aq.SNAPSHOT_PATH.write_bytes(before)
        except OSError:
            pass

    test.addCleanup(_restore)


def _live_commands() -> str:
    try:
        proc = subprocess.run(["ps", "-ax", "-o", "command="],
                              capture_output=True, text=True, timeout=10.0)
    except (OSError, subprocess.SubprocessError):
        return ""
    return proc.stdout if proc.returncode == 0 else ""


class W259PositiveTest(unittest.TestCase):
    """Positive (+): all-5 synthetic responders settle through real PTYs."""

    def test_positive_grok_swallowed_first_usage_still_settles(self) -> None:
        # The live grok failure: the TUI splash swallows the first
        # ``/usage``. The responder answers only from the second one, so a
        # single-shot sender would time out; the w259 re-send settles it.
        body = ("\x1b[1;36mWeekly limit\x1b[0m\n" + GROK_LINE + "\n"
                "tester tester@example.com\n")
        with tempfile.TemporaryDirectory() as tmp:
            env = _pty_env(tmp, {"grok": _tui_responder(
                body, boot_delay="0.5", swallow_first=True)})
            env["AGENT_QUOTAS_PTY_TIMEOUT_S"] = "12"
            with mock.patch.dict(os.environ, env, clear=False):
                try:
                    card = aq._probe_pty("grok", timeout_s=12.0)
                except Exception as exc:  # noqa: BLE001 - must never raise
                    self.fail(f"_probe_pty raised: {exc}")
            self.assertIsNotNone(card)
            assert card is not None
            self.assertEqual(card["provider"], "grok")
            self.assertEqual(card["status"], "ok")
            self.assertEqual(card["plan"], GROK_PLAN)
            window = card["windows"][0]
            self.assertEqual(window["used_pct"], 39.0)
            self.assertEqual(window["remaining_pct"], 61.0)
            self.assertEqual(window["reset_desc"], "December 10, 12:00")
            self.assertIsNotNone(card["weekly"])
            blob = json.dumps(card)
            self.assertNotIn("tester@example.com", blob)
            # No zombie PTY child lingers after the probe.
            self.assertNotIn("pty-grok", _live_commands())

    def test_positive_all5_end_to_end_via_responders(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            bodies = {
                "muse": _tui_responder(MUSE_LINE),
                "antigravity": _print_responder(AGY_TSV),
                "claude": _print_responder(CLAUDE_PRINT),
                "codex": _tui_responder(CODEX_LINE + "\n"),
                "grok": _tui_responder(
                    "Weekly limit\n" + GROK_LINE + "\n"),
            }
            lkg = str(Path(tmp) / "lkg.json")
            _snapshot_guard(self)
            with mock.patch.dict(os.environ, _pty_env(tmp, bodies),
                                 clear=False):
                try:
                    result = aq.probe_agent_quotas(
                        timeout_s=10.0,
                        cli_path=os.path.join(tmp, "no-codexbar"),
                        lkg_path=lkg)
                except Exception as exc:  # noqa: BLE001 - must never raise
                    self.fail(f"probe_agent_quotas raised: {exc}")
            self.assertFalse(result["cli_found"])
            self.assertTrue(result["probed"])
            self.assertEqual(len(result["providers"]), 5)
            by_prov = {c["provider"]: c for c in result["providers"]}
            self.assertEqual(set(by_prov),
                             {"muse", "antigravity", "claude", "codex",
                              "grok"})
            for provider, card in by_prov.items():
                self.assertEqual(card["status"], "ok", provider)
                self.assertTrue(card["windows"], provider)
                self.assertFalse(card.get("stale"), provider)
            self.assertEqual(by_prov["grok"]["plan"], GROK_PLAN)
            self.assertEqual(by_prov["grok"]["windows"][0]["used_pct"], 39.0)
            self.assertEqual(
                by_prov["grok"]["windows"][0]["reset_desc"],
                "December 10, 12:00")
            self.assertEqual(by_prov["codex"]["windows"][0]["used_pct"],
                             12.0)
            self.assertEqual(by_prov["claude"]["windows"][0]["used_pct"],
                             51.0)
            self.assertEqual(
                by_prov["antigravity"]["windows"][0]["used_pct"], 46.0)
            self.assertEqual(by_prov["muse"]["windows"][0]["used_pct"], 23.0)
            snap = json.loads(aq.SNAPSHOT_PATH.read_text(encoding="utf-8"))
            self.assertTrue(snap["probed"])
            self.assertEqual(len(snap["providers"]), 5)
            # No responder process survives the full sweep.
            live = _live_commands()
            for provider in by_prov:
                self.assertNotIn("pty-" + provider, live)
            # LKG cache now holds the fresh ok cards for the next outage.
            cached = json.loads(Path(lkg).read_text(encoding="utf-8"))
            self.assertEqual(set(cached["providers"]),
                             {"muse", "antigravity", "claude", "codex",
                              "grok"})

    def test_positive_cr_overwritten_bars_parse(self) -> None:
        # ``\r``-repainted progress bars arrive as one fused blob; the
        # stripper splits them so the settled (last) reading wins.
        raw = (b"\x1b[?25lWeekly limit (SuperGrok Heavy)"
               b"\xe2\x96\x88\xe2\x96\x88 39%\r"
               b"Weekly limit (SuperGrok Heavy)"
               b"\xe2\x96\x88\xe2\x96\x88\xe2\x96\x88 40%"
               b"Resets: December 10, 12:00\x1b[0m")
        card = aq.parse_pty_usage("grok", aq._strip_pty_text(raw))
        self.assertEqual(card["status"], "ok")
        self.assertEqual(card["plan"], GROK_PLAN)
        self.assertEqual(card["windows"][0]["used_pct"], 40.0)
        self.assertEqual(card["windows"][0]["reset_desc"],
                         "December 10, 12:00")


class W259NegativeTest(unittest.TestCase):
    """Negative (-): timeouts and corrupt PTY output refuse fail-closed."""

    def test_negative_hanging_grok_tui_refuses_fast(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            bodies = {"grok": "#!/bin/sh\nsleep 30\n"}
            env = _pty_env(tmp, bodies)
            env["AGENT_QUOTAS_PTY_TIMEOUT_S"] = "2"
            with mock.patch.dict(os.environ, env, clear=False):
                start = time.monotonic()
                try:
                    text = aq._run_headless_pty(
                        [env["AGENT_QUOTAS_PTY_BIN_GROK"]],
                        "/usage\r", 2.0, 0.5)
                    card = aq._probe_pty("grok", timeout_s=2.0)
                except Exception as exc:  # noqa: BLE001
                    self.fail(f"PTY helpers raised: {exc}")
                elapsed = time.monotonic() - start
            self.assertEqual(text, "")
            self.assertIsNone(card)
            self.assertLess(elapsed, 12.0)
            self.assertNotIn("pty-grok", _live_commands())

    def test_negative_missing_binary_and_malformed_never_raise(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            env = {"AGENT_QUOTAS_PTY_BIN_CODEX":
                   os.path.join(tmp, "no-such-codex")}
            with mock.patch.dict(os.environ, env, clear=False):
                self.assertIsNone(aq._resolve_pty_cmd("codex", ("codex",)))
                try:
                    card = aq._probe_pty("codex", timeout_s=1.0)
                except Exception as exc:  # noqa: BLE001
                    self.fail(f"_probe_pty raised: {exc}")
                self.assertIsNone(card)
            for raw in ("", "\x1b[?25h\x1b(B\x9b0m\r\n",
                        "spinner \u280b blocks \u2588 no numbers here",
                        "100% of nothing", "Resets: never",
                        "user tester@example.com\nid 12345\n",
                        None, 42, ["x"], {"usedPercent": "nan"}):
                try:
                    parsed = aq.parse_pty_usage("codex", raw)
                except Exception as exc:  # noqa: BLE001
                    self.fail(f"parse_pty_usage raised on {raw!r}: {exc}")
                self.assertEqual(parsed["provider"], "codex")
                self.assertIn(parsed["status"],
                              ("error", "unavailable", "ok"))
                if parsed["status"] != "ok":
                    self.assertFalse(parsed["windows"])
                blob = json.dumps(parsed)
                self.assertNotIn("tester@example.com", blob)
                self.assertNotIn("accountEmail", blob)

    def test_negative_headless_fallback_dirs_without_home(self) -> None:
        # launchd agents often run with a minimal PATH and no HOME: the
        # per-user profile bindirs must still resolve.
        with tempfile.TemporaryDirectory() as tmp:
            fake = _write_exe(tmp, "grok", "#!/bin/sh\nexit 0\n")
            with mock.patch.dict(os.environ, {}, clear=False):
                os.environ.pop("AGENT_QUOTAS_PTY_BIN_GROK", None)
                os.environ.pop("HOME", None)
                with mock.patch.object(aq._shutil, "which",
                                       return_value=None), \
                     mock.patch.object(aq, "_PTY_FALLBACK_BIN_DIRS", (tmp,)):
                    resolved = aq._resolve_pty_cmd("grok", ("grok",))
                self.assertEqual(resolved, (fake,))
                # ``~`` never leaks through unresolved, HOME or not.
                expanded = aq._expand_headless_path("~/bin/grok")
                self.assertFalse(expanded.startswith("~"))
                self.assertTrue(expanded.endswith("bin/grok"))

    def test_negative_epoch_zero_tsv_rows_are_refused(self) -> None:
        # An epoch-zero reset clock means "no live quota data": the row must
        # be refused, never emitted as a fake ``used 0.0%`` window that
        # would clobber the genuine ``Weekly`` window while settling.
        junk = ("Claude and GPT models\tWeekly Limit Remaining\t100%\t"
                "1970-01-01T00:00:00Z\n")
        try:
            card = aq.parse_pty_usage("antigravity", junk)
        except Exception as exc:  # noqa: BLE001 - must never raise
            self.fail(f"parse_pty_usage raised: {exc}")
        self.assertEqual(card["status"], "error")
        self.assertFalse(card["windows"])

    def test_negative_all_hanging_probes_stay_unavailable(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            bodies = {p: "#!/bin/sh\nsleep 30\n"
                      for p in aq.DEFAULT_PROVIDERS}
            lkg = str(Path(tmp) / "lkg.json")
            env = _pty_env(tmp, bodies)
            env["AGENT_QUOTAS_PTY_TIMEOUT_S"] = "2"
            _snapshot_guard(self)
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
            self.assertLess(elapsed, 30.0)
            self.assertFalse(result["cli_found"])
            self.assertEqual(len(result["providers"]), 5)
            for card in result["providers"]:
                self.assertEqual(card["status"], "unavailable")
                self.assertFalse(card.get("stale"))


class W259RegressionTest(unittest.TestCase):
    """Regression: provider set, budgets, and Cockpit schema stay stable."""

    def test_regression_all5_providers_and_budgets(self) -> None:
        self.assertEqual(aq.DEFAULT_PROVIDERS,
                         ("muse", "antigravity", "claude", "codex", "grok"))
        for provider in aq.DEFAULT_PROVIDERS:
            self.assertTrue(aq.PROVIDER_LABELS.get(provider), provider)
        # grok/codex get the roomier w259 caps; the rest share the default.
        with mock.patch.dict(os.environ, {}, clear=False):
            os.environ.pop("AGENT_QUOTAS_PTY_TIMEOUT_S", None)
            self.assertEqual(aq._pty_budget_s(25.0, "grok"), 14.0)
            self.assertEqual(aq._pty_budget_s(25.0, "codex"), 12.0)
            self.assertEqual(aq._pty_budget_s(25.0, "muse"), 9.0)
            self.assertEqual(aq._pty_budget_s(25.0, "claude"), 9.0)
            self.assertEqual(aq._pty_budget_s(25.0, "antigravity"), 9.0)
            self.assertGreater(aq._pty_send_delay_s("grok"),
                               aq._pty_send_delay_s("muse"))
            self.assertGreater(aq._pty_send_delay_s("codex"),
                               aq._pty_send_delay_s("muse"))
            # Garbage input fails closed to the provider cap, never raises.
            self.assertEqual(aq._pty_budget_s("soon", "grok"), 14.0)
            self.assertEqual(aq._pty_send_delay_s(None),
                             aq._PTY_SEND_DELAY_S)

    def test_regression_snapshot_schema_matches_cockpit(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            bodies = {
                "muse": _tui_responder(MUSE_LINE),
                "antigravity": _print_responder(AGY_TSV),
                "claude": _print_responder(CLAUDE_PRINT),
                "codex": _tui_responder(CODEX_LINE + "\n"),
                "grok": _tui_responder(
                    "Weekly limit\n" + GROK_LINE + "\n"),
            }
            _snapshot_guard(self)
            with mock.patch.dict(os.environ, _pty_env(tmp, bodies),
                                 clear=False):
                result = aq.probe_agent_quotas(
                    timeout_s=10.0,
                    cli_path=os.path.join(tmp, "no-codexbar"),
                    lkg_path=str(Path(tmp) / "lkg.json"))
        # Top-level keys are exactly what cockpit_server consumes.
        self.assertEqual(set(result),
                         {"probed", "probed_at", "cli_found", "providers"})
        self.assertEqual(
            [c["provider"] for c in result["providers"]],
            ["muse", "antigravity", "claude", "codex", "grok"])
        for card in result["providers"]:
            self.assertEqual(
                set(card),
                {"provider", "label", "status", "error", "plan",
                 "windows", "pace", "updated_at", "stale", "weekly",
                 "cached_at"})
            for window in card["windows"]:
                self.assertEqual(
                    set(window),
                    {"name", "used_pct", "remaining_pct", "resets_at",
                     "reset_desc", "window_minutes"})
            weekly = card["weekly"]
            self.assertIsNotNone(weekly)
            self.assertEqual(
                set(weekly),
                {"used_pct", "remaining_pct", "expected_used_pct",
                 "burn_delta", "pace_status", "name"})

    def test_regression_self_test_schema_and_cli(self) -> None:
        probe = {"probed": True, "probed_at": "2026-12-10T00:00:00Z",
                 "cli_found": False,
                 "providers": [
                     {"provider": "grok", "label": "Grok", "status": "ok",
                      "error": None, "plan": GROK_PLAN,
                      "windows": [{"name": "Weekly", "used_pct": 39.0,
                                   "remaining_pct": 61.0, "resets_at": "",
                                   "reset_desc": "December 10, 12:00",
                                   "window_minutes": 10080.0}],
                      "pace": "", "updated_at": "2026-12-10T00:00:00Z",
                      "stale": False, "weekly": None}]}
        with mock.patch.object(aq, "probe_agent_quotas",
                               return_value=dict(probe)):
            summary = aq.self_test()
        self.assertTrue(summary["probed"])
        self.assertIn("self_test", summary)
        self.assertTrue(summary["self_test"]["ok"])
        self.assertEqual(summary["self_test"]["providers"], {"grok": "ok"})
        # ``--self-test`` prints the same schema as ``--json`` (plus the
        # ``self_test`` summary) and never raises on a dead backend.
        with mock.patch.object(aq, "probe_agent_quotas",
                               side_effect=RuntimeError("dead backend")):
            dead = aq.self_test()
        self.assertFalse(dead["probed"])
        self.assertFalse(dead["self_test"]["ok"])
        self.assertEqual(dead["providers"], [])

    def test_regression_cockpit_probe_quotas_never_crashes(self) -> None:
        import importlib.util as _ilu
        import threading as _th

        spec = _ilu.spec_from_file_location(
            "cockpit_server", ROOT / "scripts" / "cockpit_server.py")
        assert spec is not None and spec.loader is not None
        srv = _ilu.module_from_spec(spec)
        sys.modules["cockpit_server"] = srv
        spec.loader.exec_module(srv)
        stale_snap = {"probed": True, "probed_at": "2026-12-09T08:41:44Z",
                      "cli_found": True,
                      "providers": [
                          {"provider": "grok", "label": "Grok",
                           "status": "ok", "error": None,
                           "plan": GROK_PLAN, "windows": [],
                           "pace": "", "updated_at": "",
                           "stale": True,
                           "stale_reason": "pty probe failed or timed out",
                           "weekly": None}]}

        class _AQ:
            @staticmethod
            def probe_agent_quotas(**kwargs):
                assert (list(kwargs.get("providers", ())) ==
                        ["muse", "antigravity", "claude", "codex", "grok"])
                return stale_snap

        state = srv.CockpitState.__new__(srv.CockpitState)
        state.lock = _th.Lock()
        state.quotas = {}
        state.last_quota_probe = 0.0
        saved = sys.modules.get("scripts.agent_quotas")
        parent = sys.modules.get("scripts")
        saved_attr = (getattr(parent, "agent_quotas", None)
                      if parent else None)
        sys.modules["scripts.agent_quotas"] = _AQ  # type: ignore[assignment]
        if parent is not None:
            parent.agent_quotas = _AQ  # type: ignore[attr-defined]
        try:
            srv.probe_quotas(state)
        except Exception as exc:  # noqa: BLE001 - must never raise
            self.fail(f"probe_quotas raised: {exc}")
        finally:
            if saved is not None:
                sys.modules["scripts.agent_quotas"] = saved
            else:
                sys.modules.pop("scripts.agent_quotas", None)
            if parent is not None and saved_attr is not None:
                parent.agent_quotas = saved_attr  # type: ignore[attr-defined]
        try:
            snap = srv.quota_snapshot(state)
        except Exception as exc:  # noqa: BLE001
            self.fail(f"quota_snapshot raised: {exc}")
        self.assertEqual(snap["providers"][0]["stale"], True)


if __name__ == "__main__":
    unittest.main()
