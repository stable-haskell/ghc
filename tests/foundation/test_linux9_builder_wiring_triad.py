#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the ``x86_64-linux-9`` builder wiring.

(+) Positive: the linux-9 alias rewrites cleanly for exec/``--bg``/``--rsync``
    with ``-i ~/.ssh/id_rsa``; ``linux-pool``/``any-linux`` and explicit
    ``--host x86_64-linux-9`` route onto the Linux builder; the preflight
    probe covers ``/build/jvm-ghc-linux9-clean``, ``df -k /build`` and
    ``os_arch``; the cockpit polls/displays/dispatches linux-9 with a
    portable (nproc-first, sysctl-fallback) probe; the supervisor monitors
    linux-9 disk against the 30 GiB floor.
(-) Negative: raw IPv4 stays refused (the mapped builder IP is not a
    bypass); ``mac-pool`` jobs never land on linux-9 and ``linux-pool``
    jobs never on a Mac; cross-family ``host_satisfies_job`` placements
    refuse with ``os_arch_mismatch``; unreachable/low-disk/unparseable
    probes fail closed.
(regression): ``aarch64-darwin-{3,4,5}.lan`` SSH/rsync argv stay
    byte-identical (no ``-i``, no rewrite); ``MAC_POOL_HOSTS`` stays the
    strict Darwin triple; ``REMOTE_MACS`` stays the strict Darwin triple;
    old caps without ``os_arch`` behave exactly as before.

100% hermetic: SSH/disk/subprocess transports are stubbed or captured;
zero live network calls.
"""

from __future__ import annotations

import json
import os
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
if str(REPO) not in sys.path:
    sys.path.insert(0, str(REPO))

from scripts import remote_ssh as rssh
from scripts import remote_queue as rq
from scripts import remote_preflight as rp
from scripts import cockpit_server as cs
from scripts import supervisor_daemon as sd

LINUX = "x86_64-linux-9"
LINUX_TARGET = "angerman@88.198.57.139"
D3 = "aarch64-darwin-3.lan"
D4 = "aarch64-darwin-4.lan"
D5 = "aarch64-darwin-5.lan"

EXPECTED_KEY = os.path.expanduser("~/.ssh/id_rsa")


def _capture_ssh():
    """Patch ``run_bounded_process_group``; return (calls, stopper)."""
    calls: list = []

    def fake(argv, timeout_secs):
        calls.append((list(argv), timeout_secs))
        return 0

    stopper = mock.patch.object(rssh, "run_bounded_process_group",
                                side_effect=fake)
    stopper.start()
    return calls, stopper


class RemoteSshLinux9Triad(unittest.TestCase):
    # --- Regression: Darwin behavior byte-identical ---

    def test_regression_darwin_exec_argv_unchanged(self) -> None:
        calls, stopper = _capture_ssh()
        try:
            self.assertEqual(rssh.main([D3, "echo hi"]), 0)
        finally:
            stopper.stop()
        self.assertEqual(len(calls), 1)
        argv, _ = calls[0]
        self.assertEqual(argv, ["ssh", "-n", *rssh.SSH_KEEPALIVE_OPTS,
                               D3, "echo hi"])
        self.assertNotIn("-i", argv)
        self.assertNotIn(LINUX_TARGET, argv)

    def test_regression_darwin_rsync_argv_unchanged(self) -> None:
        calls, stopper = _capture_ssh()
        try:
            self.assertEqual(rssh.main(
                ["--rsync", "-az", D4 + ":/build/x/", "/local/"]), 0)
        finally:
            stopper.stop()
        self.assertEqual(len(calls), 1)
        argv, _ = calls[0]
        self.assertEqual(argv[0], "rsync")
        self.assertIn(D4 + ":/build/x/", argv)
        transport = argv[argv.index("-e") + 1]
        self.assertNotIn("-i", transport)
        self.assertNotIn("StrictHostKeyChecking", transport)

    # --- Positive (+) ---

    def test_positive_exec_rewrites_linux9_with_key(self) -> None:
        calls, stopper = _capture_ssh()
        try:
            self.assertEqual(rssh.main([LINUX, "make check"]), 0)
        finally:
            stopper.stop()
        argv, _ = calls[0]
        self.assertIn(LINUX_TARGET, argv)
        self.assertNotIn(LINUX, argv)
        self.assertIn("-i", argv)
        self.assertIn(EXPECTED_KEY, argv)
        self.assertIn("StrictHostKeyChecking=accept-new", argv)
        self.assertIn("-o", argv)
        self.assertIn("BatchMode=yes", argv)
        self.assertIn("ConnectTimeout=10", argv)

    def test_positive_short_alias_normalizes_to_canonical(self) -> None:
        calls, stopper = _capture_ssh()
        try:
            self.assertEqual(rssh.main(["linux-9", "make check"]), 0)
        finally:
            stopper.stop()
        argv, _ = calls[0]
        self.assertIn(LINUX_TARGET, argv)
        self.assertNotIn("linux-9", " ".join(argv))

    def test_positive_bg_rewrites_linux9_with_key(self) -> None:
        calls, stopper = _capture_ssh()
        try:
            self.assertEqual(rssh.main(
                ["--bg", "/tmp/linux9.log", LINUX, "make check"]), 0)
        finally:
            stopper.stop()
        argv, _ = calls[0]
        self.assertIn(LINUX_TARGET, argv)
        self.assertIn("-i", argv)
        self.assertIn(EXPECTED_KEY, argv)
        payload = argv[-1]
        self.assertIn("REMOTE_PID", payload)
        self.assertIn("/tmp/linux9.log", payload)

    def test_positive_rsync_rewrites_both_token_shapes(self) -> None:
        cases = ((["--rsync", "-az", LINUX + ":/build/foo/", "/local/"],
                  LINUX_TARGET + ":/build/foo/"),
                 (["--rsync", "/local/", LINUX + ":/path"],
                  LINUX_TARGET + ":/path"),
                 (["--rsync", "-az", "linux-9:/build/foo/", "/local/"],
                  LINUX_TARGET + ":/build/foo/"))
        for args, want_token in cases:
            calls, stopper = _capture_ssh()
            try:
                self.assertEqual(rssh.main(args), 0, msg=str(args))
            finally:
                stopper.stop()
            argv, _ = calls[0]
            self.assertIn(want_token, argv)
            self.assertFalse(any(tok.startswith(LINUX + ":")
                                 or tok.startswith("linux-9:")
                                 for tok in argv))
            transport = argv[argv.index("-e") + 1]
            self.assertIn("-i", transport)
            self.assertIn(EXPECTED_KEY, transport)
            self.assertIn("StrictHostKeyChecking=accept-new", transport)

    # --- Negative (-) ---

    def test_negative_raw_ipv4_still_refused(self) -> None:
        calls, stopper = _capture_ssh()
        try:
            self.assertEqual(rssh.main(["10.0.0.34", "echo hi"]), 2)
            self.assertEqual(rssh.main(
                ["--rsync", "-az", "10.1.2.3:/x", "/y"]), 2)
        finally:
            stopper.stop()
        self.assertEqual(calls, [])

    def test_negative_helpers_reject_garbage(self) -> None:
        self.assertFalse(rssh.is_linux_builder_host(D3))
        self.assertFalse(rssh.is_linux_builder_host("10.0.0.34"))
        self.assertEqual(rssh.normalize_host_alias(D3), D3)
        tok, changed = rssh.rewrite_rsync_host_token(D5 + ":/x")
        self.assertEqual((tok, changed), (D5 + ":/x", False))
        tok2, changed2 = rssh.rewrite_rsync_host_token("linux-9:/x")
        self.assertEqual((tok2, changed2), (LINUX_TARGET + ":/x", True))


def _make_state_file(tmpdir: Path, jobs: list) -> Path:
    sf = tmpdir / "remote-queue.json"
    sf.write_text(json.dumps({"schema_version": 1, "updated_at": 1700000000.0,
                              "jobs": jobs}), encoding="utf-8")
    return sf


def _queued(job_id: str, label: str, affinity: str) -> dict:
    return {"id": job_id, "label": label, "cmd": "echo hi",
            "host_affinity": affinity, "priority": "P1",
            "status": "queued", "assigned_host": None, "remote_log": None,
            "enqueued_at": 1.0, "started_at": None, "finished_at": None,
            "rc": None, "timeout_s": 600}


def _running(job_id: str, host: str) -> dict:
    return {"id": job_id, "label": "busy", "cmd": "echo hi",
            "host_affinity": host, "priority": "P1",
            "status": "running", "assigned_host": host,
            "remote_log": None, "enqueued_at": 1.0, "started_at": 1.0,
            "finished_at": None, "rc": None, "timeout_s": 600}


class RemoteQueueLinuxPoolTriad(unittest.TestCase):
    # --- Regression: mac-pool stays Darwin-only ---

    def test_regression_mac_pool_hosts_strict_darwin_triple(self) -> None:
        self.assertEqual(rq.MAC_POOL_HOSTS, (D3, D4, D5))
        self.assertEqual(list(rq.MAC_POOL_DEFAULT), [D3, D4, D5])
        with mock.patch.dict(os.environ, {"REMOTE_MAC_POOL": ""}):
            self.assertEqual(rq.mac_pool_candidates(), [D3, D4, D5])
        for alias in ("mac-pool", "any-mac"):
            for host in (D3, D4, D5):
                self.assertTrue(rq._pool_eligible(alias, host),
                                f"{alias} must stay eligible on {host}")
            self.assertFalse(rq._pool_eligible(alias, LINUX))

    def test_regression_mac_pool_job_never_lands_on_linux(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            jobs = [_queued("job-0001", "pixel-suite", "mac-pool")]
            sf = _make_state_file(tmp, jobs)
            launched: list = []
            hosts = [{"host": LINUX, "state": "idle",
                      "disk_avail_gb": 1800.0}]
            with mock.patch.dict(os.environ, {"REMOTE_MAC_POOL": ""}):
                assigned = rq.dispatch_once(
                    hosts, state_file=sf,
                    launcher=lambda _s, j, h: launched.append((j["id"], h))
                    or True)
            self.assertEqual(assigned, [])
            self.assertEqual(launched, [])
            st = json.loads(sf.read_text(encoding="utf-8"))
            self.assertEqual(st["jobs"][0]["status"], "queued")
            self.assertIsNone(st["jobs"][0]["assigned_host"])

    # --- Positive (+) ---

    def test_positive_linux_pool_aliases_and_hosts(self) -> None:
        self.assertEqual(rq.LINUX_POOL_HOSTS, (LINUX,))
        with mock.patch.dict(os.environ, {"REMOTE_LINUX_POOL": ""}):
            self.assertEqual(rq.linux_pool_candidates(), [LINUX])
        with mock.patch.dict(os.environ,
                             {"REMOTE_LINUX_POOL": "  "}):
            self.assertEqual(rq.linux_pool_candidates(), [LINUX])
        # Both linux aliases validate and route only to linux-9.
        for alias in ("linux-pool", "any-linux"):
            self.assertIsNone(rq._validate_enqueue("l", "true", alias,
                                                   "P1", 60))
            self.assertTrue(rq._pool_eligible(alias, LINUX))
            for mac in (D3, D4, D5):
                self.assertFalse(rq._pool_eligible(alias, mac),
                                 f"{alias} must never match {mac}")
        self.assertIsNone(rq._validate_enqueue("l", "true", LINUX,
                                               "P1", 60))
        self.assertIn(LINUX, rq.REMOTE_HOSTS)
        self.assertIn(LINUX, rq._REMOTE_HOSTS_SET)

    def test_positive_linux_pool_dispatch_prefers_linux_builder(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            jobs = [_queued("job-0002", "linux-hadrian", "linux-pool")]
            sf = _make_state_file(tmp, jobs)
            launched: list = []
            hosts = [{"host": LINUX, "state": "idle",
                      "disk_avail_gb": 1800.0},
                     {"host": D3, "state": "idle", "disk_avail_gb": 60.0}]
            with mock.patch.dict(os.environ, {"REMOTE_LINUX_POOL": ""}):
                assigned = rq.dispatch_once(
                    hosts, state_file=sf,
                    launcher=lambda _s, j, h: launched.append((j["id"], h))
                    or True)
            self.assertEqual(len(assigned), 1)
            self.assertEqual(assigned[0]["host"], LINUX)
            self.assertEqual(launched, [("job-0002", LINUX)])
            st = json.loads(sf.read_text(encoding="utf-8"))
            self.assertEqual(st["jobs"][0]["assigned_host"], LINUX)

    def test_positive_explicit_linux_host_dispatch(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            jobs = [_queued("job-0003", "linux-smoke", LINUX)]
            sf = _make_state_file(tmp, jobs)
            launched: list = []
            hosts = [{"host": LINUX, "state": "idle",
                      "disk_avail_gb": 1800.0}]
            assigned = rq.dispatch_once(
                hosts, state_file=sf,
                launcher=lambda _s, j, h: launched.append((j["id"], h))
                or True)
            self.assertEqual(assigned[0]["host"], LINUX)
            st = json.loads(sf.read_text(encoding="utf-8"))
            self.assertEqual(st["jobs"][0]["status"], "running")

    def test_positive_enqueue_accepts_linux_affinities(self) -> None:
        import argparse as _argparse
        with tempfile.TemporaryDirectory() as td:
            for affinity in ("linux-pool", "any-linux", LINUX):
                sf = Path(td) / ("q-" + affinity.replace("/", "_")
                                 + ".json")
                args = _argparse.Namespace(
                    label="l", cmd="echo hi", host=affinity,
                    priority="P1", timeout_s=600, skip_preflight=True,
                    quiet_on_success=False, state_file=str(sf))
                self.assertEqual(rq.cmd_enqueue(args), 0)
                st = json.loads(sf.read_text(encoding="utf-8"))
                self.assertEqual(st["jobs"][0]["host_affinity"], affinity)

    def test_positive_linux_disk_mount_selection(self) -> None:
        self.assertEqual(rq._disk_mount_for_host(LINUX), "/build")
        for mac in ("aarch64-darwin-1.lan", D3, D4, D5):
            self.assertEqual(rq._disk_mount_for_host(mac), "/tmp")

    # --- Negative (-) ---

    def test_negative_linux_pool_never_lands_on_mac(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            jobs = [_queued("job-0004", "linux-hadrian", "linux-pool")]
            sf = _make_state_file(tmp, jobs)
            launched: list = []
            hosts = [{"host": D3, "state": "idle", "disk_avail_gb": 60.0},
                     {"host": D4, "state": "idle", "disk_avail_gb": 70.0}]
            with mock.patch.dict(os.environ, {"REMOTE_LINUX_POOL": ""}):
                assigned = rq.dispatch_once(
                    hosts, state_file=sf,
                    launcher=lambda _s, j, h: launched.append((j["id"], h))
                    or True)
            self.assertEqual(assigned, [])
            self.assertEqual(launched, [])

    def test_negative_linux_pool_low_disk_refuses_fail_closed(self) -> None:
        host, reason = rq.select_pool_host(
            {"jobs": []}, [LINUX], disk_probe_fn=lambda h: 12.5,
            pool_label="linux")
        self.assertIsNone(host)
        self.assertIn("fail-closed", reason)
        self.assertIn("30.0", reason)

    def test_negative_bogus_affinities_rejected(self) -> None:
        for bad in ("linuxpool", "any_linux", "macpool", "linux-9-pool"):
            self.assertIsNotNone(rq._validate_enqueue("l", "true", bad,
                                                      "P1", 60),
                                 f"{bad} must be rejected")


LINUX_PROBE_STDOUT = """repo_dir=/build/jvm-ghc-linux9-clean
boot_snap=/build/linux9-boot-snap
disk_kb=1992294400
os_arch=x86_64-linux
has_ghc_914=1
has_frontend=1
has_native_oracle=1
has_temurin=1
has_graal=0
stale_index_lock=0
"""


def _linux_caps(**over: object) -> dict:
    caps = {"reachable": True, "disk_avail_gb": 1900.0,
            "repo_dir": "/build/jvm-ghc-linux9-clean",
            "boot_snap": "/build/linux9-boot-snap",
            "os_arch": "x86_64-linux",
            "has_ghc_914": True, "has_frontend": True,
            "has_native_oracle": True, "has_temurin": True,
            "has_graal": True, "stale_index_lock": False}
    caps.update(over)
    return caps


class RemotePreflightLinux9Triad(unittest.TestCase):
    # --- Regression ---

    def test_regression_darwin_candidates_and_fallback_kept(self) -> None:
        for cand in ("/private/tmp/jvm-ghc-d3-clean",
                     "/private/tmp/jvm-ghc-d4-clean",
                     "/private/tmp/jvm-ghc-d5-clean",
                     "/private/tmp/d3-boot-snap"):
            self.assertIn(cand, list(rp.REMOTE_REPO_CANDIDATES)
                          + list(rp.BOOT_SNAP_CANDIDATES))
        script = rp._probe_script()
        self.assertIn("/private/tmp", script)

    def test_regression_caps_without_os_arch_behave_as_before(self) -> None:
        caps = _linux_caps()
        del caps["os_arch"]
        ok, missing = rp.host_satisfies_job(
            caps, {"label": "linux-hadrian", "cmd": "hadrian build"})
        self.assertTrue(ok)
        self.assertEqual(missing, [])

    # --- Positive (+) ---

    def test_positive_linux_paths_registered(self) -> None:
        self.assertIn("/build/jvm-ghc-linux9-clean",
                      rp.REMOTE_REPO_CANDIDATES)
        self.assertIn("/build/linux9-boot-snap", rp.BOOT_SNAP_CANDIDATES)

    def test_positive_probe_script_probes_build_and_os_arch(self) -> None:
        script = rp._probe_script()
        self.assertIn("df -k /build", script)
        self.assertIn("os_arch=", script)
        self.assertIn("uname -m", script)
        self.assertIn("uname -s", script)

    def test_positive_linux_probe_parses_repo_snap_disk_arch(self) -> None:
        parsed = rp._parse_probe_output(LINUX_PROBE_STDOUT)
        self.assertTrue(parsed["reachable"])
        self.assertEqual(parsed["repo_dir"],
                         "/build/jvm-ghc-linux9-clean")
        self.assertEqual(parsed["boot_snap"], "/build/linux9-boot-snap")
        self.assertEqual(parsed["os_arch"], "x86_64-linux")
        self.assertAlmostEqual(parsed["disk_avail_gb"],
                               1992294400 / 1048576.0)
        self.assertTrue(parsed["has_temurin"])

    def test_positive_linux_caps_satisfy_jvm_hadrian_jobs(self) -> None:
        for job in ({"label": "hadrian-build", "cmd": "hadrian --version"},
                    {"label": "linux-jvm-smoke",
                     "cmd": "scripts/pixel.sh temurin-jar"},
                    {"label": "multibackend-matrix",
                     "cmd": "make check-multibackend",
                     "host_affinity": "linux-pool"}):
            ok, missing = rp.host_satisfies_job(_linux_caps(), job)
            self.assertTrue(ok, f"{job} must pass, got {missing}")
            self.assertEqual(missing, [])

    # --- Negative (-) ---

    def test_negative_cross_family_placements_refuse(self) -> None:
        darwin_caps = _linux_caps(os_arch="arm64-darwin",
                                  repo_dir="/private/tmp/jvm-ghc-d3-clean",
                                  boot_snap="/private/tmp/d3-boot-snap")
        ok, missing = rp.host_satisfies_job(
            darwin_caps, {"label": "linux-hadrian", "cmd": "hadrian x",
                          "host_affinity": "linux-pool"})
        self.assertFalse(ok)
        self.assertTrue(any("os_arch_mismatch" in m for m in missing))
        ok2, missing2 = rp.host_satisfies_job(
            _linux_caps(),
            {"label": "d3-pixel", "cmd": "echo hi",
             "host_affinity": "aarch64-darwin-3.lan"})
        self.assertFalse(ok2)
        self.assertTrue(any("os_arch_mismatch" in m for m in missing2))

    def test_negative_cmd_mentioning_other_fleet_is_not_a_claim(self) -> None:
        # A linux job whose command merely *names* a Mac (fan-out/sync)
        # must not count as a darwin-family claim.
        ok, _ = rp.host_satisfies_job(
            _linux_caps(),
            {"label": "linux-sync",
             "cmd": "scripts/remote_ssh.sh aarch64-darwin-3.lan 'make x'"})
        self.assertTrue(ok)


class CockpitSupervisorLinux9Triad(unittest.TestCase):
    # --- Regression ---

    def test_regression_darwin_fleets_unchanged(self) -> None:
        self.assertEqual(sd.REMOTE_MACS, (D3, D4, D5))
        self.assertEqual(cs.REMOTE_HOSTS[:4],
                         ("aarch64-darwin-1.lan", D3, D4, D5))
        self.assertNotIn(LINUX, sd.REMOTE_MACS)
        self.assertNotIn(LINUX, rq.MAC_POOL_HOSTS)

    def test_regression_darwin_short_names_unchanged(self) -> None:
        self.assertEqual(cs._SHORT_HOST_RE.sub(r"mac-\1", D3), "mac-3")

    def test_regression_canonical_mac_still_maps_darwin(self) -> None:
        self.assertEqual(sd._canonical_mac(D3), "darwin-3")
        self.assertEqual(sd._canonical_mac("any"), "any")
        self.assertIsNone(sd._canonical_mac("unknown-host"))

    # --- Positive (+) ---

    def test_positive_cockpit_lists_and_short_names_linux9(self) -> None:
        self.assertIn(LINUX, cs.REMOTE_HOSTS)
        self.assertEqual(cs._SHORT_LINUX_HOST_RE.sub(r"linux-\1", LINUX),
                         "linux-9")
        # Darwin short names still flow through untouched.
        self.assertEqual(cs._SHORT_LINUX_HOST_RE.sub(r"linux-\1", D3), D3)

    def test_positive_direct_probe_parses_linux_and_mac(self) -> None:
        linux_out = ("HOST_UP\n"
                     "DISK_KB:1992294400:100000000:1892294400:5%\n"
                     " 12:00:00 up 5 days, load average: 2.10, 1.50\n"
                     "NCPU:16")
        entry = cs._parse_direct_probe(LINUX, linux_out)
        self.assertEqual(entry["state"], "idle")
        self.assertAlmostEqual(entry["disk_avail_gb"],
                               round(1892294400 / 1048576.0, 1))
        self.assertEqual(entry["disk_used_pct"], 5)
        mac_out = ("HOST_UP\n"
                   "DISK_KB:488245288:400000000:88245288:82%\n"
                   "12:00AM up 3 days, load averages: 2.10 1.50\n"
                   "NCPU:10")
        mac_entry = cs._parse_direct_probe(D3, mac_out)
        self.assertEqual(mac_entry["state"], "idle")
        self.assertEqual(mac_entry["disk_used_pct"], 82)
        busy_out = linux_out + "\nroot 123 99.0 ghc --make Main.hs"
        busy = cs._parse_direct_probe(LINUX, busy_out)
        self.assertEqual(busy["state"], "active")
        self.assertIn("ghc", busy["detail"])

    def test_positive_probe_command_is_portable(self) -> None:
        cmd = cs._REMOTE_PROBE_CMD
        # nproc first (Linux), sysctl only as a macOS fallback.
        self.assertIn("nproc", cmd)
        self.assertIn("sysctl -n hw.ncpu", cmd)
        self.assertIn("df -Pk /build", cmd)
        self.assertIn("/tmp", cmd)
        self.assertIn("ps auxww", cmd)
        import subprocess as _sp
        proc = _sp.run(["sh", "-n"], input=cmd, capture_output=True,
                       text=True, timeout=10)
        self.assertEqual(proc.returncode, 0, msg=proc.stderr[:200])

    def test_positive_probe_remotes_merges_missing_linux9(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            repo = Path(td)
            (repo / "docs" / "reports").mkdir(parents=True)
            (repo / "docs" / "reports"
             / "project-live-remotes.json").write_text(json.dumps(
                 {"hosts": [{"host": D3, "state": "idle", "detail": "ok",
                             "progress_pct": None, "eta": "",
                             "disk_used_pct": 10, "disk_avail_gb": 400.0,
                             "disk_total_gb": 465.0,
                             "disk_used_gb": 65.0}]}),
                encoding="utf-8")
            st = cs.CockpitState(repo, dispatch_queue=False)
            probed = {"host": LINUX, "state": "idle",
                      "detail": "reachable, queue idle (ncpu=16)",
                      "progress_pct": None, "eta": "",
                      "disk_used_pct": 5, "disk_avail_gb": 1804.6,
                      "disk_total_gb": 1900.0, "disk_used_gb": 95.4}
            with mock.patch.object(cs, "_probe_remote_direct",
                                   return_value=dict(probed)), \
                    mock.patch("subprocess.run"):
                cs.probe_remotes(st)
            by_host = {r["host"]: r for r in st.remotes}
            self.assertIn(D3, by_host)
            self.assertIn(LINUX, by_host)
            self.assertEqual(by_host[LINUX]["state"], "idle")

    def test_positive_dispatch_accepts_idle_linux9(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            jobs = [_queued("job-0005", "linux-hadrian", "linux-pool")]
            sf = _make_state_file(tmp, jobs)
            hosts = [{"host": LINUX, "state": "idle",
                      "disk_avail_gb": 1800.0}]
            assigned = rq.dispatch_once(
                hosts, state_file=sf,
                launcher=lambda _s, j, h: True)
            self.assertEqual(assigned,
                             [{"id": "job-0005", "host": LINUX,
                               "dry_run": False}])

    def test_positive_supervisor_monitors_linux9_disk(self) -> None:
        self.assertIn(LINUX, sd.REMOTE_LINUX_HOSTS)
        self.assertEqual(sd.DISK_FLOOR_GIB, 30.0)
        healthy = ("Filesystem 1024-blocks Used Available Capacity "
                   "Mounted on\n"
                   "/dev/nvme0n1p1 1992294400 100000000 1892294400 5% "
                   "/build")
        seen: list = []

        def fake_run_check(argv, timeout_s):
            seen.append((list(argv), timeout_s))
            return 0, healthy

        with mock.patch.object(sd, "run_check", side_effect=fake_run_check):
            self.assertEqual(sd.probe_remote_disks(Path("/tmp")), [])
        probed = [(argv[3], argv[argv.index("df") + 2]) for argv, _ in seen]
        self.assertIn((LINUX, "/build"), probed)
        for mac in (D3, D4, D5):
            self.assertIn((mac, "/"), probed)

    # --- Negative (-) ---

    def test_negative_offline_or_garbage_probe_is_offline(self) -> None:
        self.assertEqual(cs._parse_direct_probe(LINUX, "")["state"],
                         "offline")
        self.assertEqual(cs._parse_direct_probe(LINUX, "noise")["state"],
                         "offline")
        bad_disk = ("HOST_UP\n"
                    "DISK_KB:not-a-number\n"
                    "NCPU:16")
        entry = cs._parse_direct_probe(LINUX, bad_disk)
        self.assertEqual(entry["state"], "idle")
        self.assertIsNone(entry["disk_avail_gb"])

    def test_negative_supervisor_disk_failures_name_linux9(self) -> None:
        low = ("Filesystem 1024-blocks Used Available Capacity "
               "Mounted on\n"
               "/dev/nvme0n1p1 1992294400 1991294400 1000000 99% /build")

        def fake_low(argv, timeout_s):
            if argv[3] == LINUX:
                return 0, low
            return 0, ("Filesystem 1024-blocks Used Available Capacity "
                       "Mounted on\n"
                       "/dev/disk1s1 488245288 40000000 448245288 9% /")

        with mock.patch.object(sd, "run_check", side_effect=fake_low):
            warns = sd.probe_remote_disks(Path("/tmp"))
        self.assertTrue(any(w.startswith("DISK_LOW") and LINUX in w
                            for w in warns),
                        f"expected DISK_LOW for {LINUX}, got {warns}")

        def fake_down(argv, timeout_s):
            if argv[3] == LINUX:
                return 1, ""
            return 0, ("Filesystem 1024-blocks Used Available Capacity "
                       "Mounted on\n"
                       "/dev/disk1s1 488245288 40000000 448245288 9% /")

        with mock.patch.object(sd, "run_check", side_effect=fake_down):
            warns2 = sd.probe_remote_disks(Path("/tmp"))
        self.assertTrue(any(w.startswith("DISK_PROBE_FAILED")
                            and LINUX in w for w in warns2),
                        f"expected DISK_PROBE_FAILED, got {warns2}")

    def test_regression_remote_probe_cmd_excludes_nixos_system_daemons(self) -> None:
        cmd = cs._REMOTE_PROBE_CMD
        self.assertNotIn("|[n]ix|", cmd)
        self.assertIn("[n]ix (develop|build)", cmd)
        self.assertIn("systemd|nix-daemon", cmd)


if __name__ == "__main__":
    unittest.main()
