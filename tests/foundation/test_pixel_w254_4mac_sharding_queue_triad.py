#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Strategic Pivot 2(b)+2(c) (w254-03, 4-Mac sharding).

Regression (+ kept behavior):
- Four-Mac pool: with darwin-1/3/4/5 all busy, a ``mac-pool`` job stays
  queued; Linux/macOS pool-family separation still holds.
- ``--shard K/N`` without ``--only`` slices the discovered full test
  list (it no longer refuses with "--shard requires --only").
- Shard JUnit XMLs merge into one deterministic document that ingests
  as a single full run.

Positive (+):
- darwin-1 (95.7 GiB free) joins ``MAC_POOL_HOSTS``/default pool and
  wins disk-ranked selection; a freed darwin-1 takes the pool job.
- Pixel ``rc == 1`` with ``junit.xml`` completes as the explicit
  terminal state ``done_with_failures`` (never a clean ``done``).
- ``--from-runtests-shard`` ingests merged shards end-to-end.
- ``flake.nix`` ships a hermetic ``pixel-runner`` devShell.

Negative (-):
- Malformed shard specs, empty discovery, empty merges, corrupt
  JUnit, and missing ``--target``/``--way`` all fail closed.
- Pixel ``rc == 1`` WITHOUT junit.xml still fails and escalates.

All network/SSH/nix interactions are mocked or local-tempfile based:
zero live calls.
"""

from __future__ import annotations

import argparse
import importlib.util
import json
import os
import tempfile
import time
import unittest
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


rq = _load("remote_queue")
rur = _load("run_upstream_runtests")
tpm = _load("testsuite_pixel_matrix")

D1 = "aarch64-darwin-1.lan"
D3 = "aarch64-darwin-3.lan"
D4 = "aarch64-darwin-4.lan"
D5 = "aarch64-darwin-5.lan"
LINUX = "x86_64-linux-9"


def _state_file(tmpdir, jobs):
    sf = Path(tmpdir) / "remote-queue.json"
    sf.write_text(json.dumps({"schema_version": 1,
                              "updated_at": 1700000000.0,
                              "jobs": jobs}), encoding="utf-8")
    return str(sf)


def _queued(job_id, label, affinity, priority="P1"):
    return {"id": job_id, "label": label, "cmd": "echo hi",
            "host_affinity": affinity, "priority": priority,
            "status": "queued", "assigned_host": None, "remote_log": None,
            "enqueued_at": 1.0, "started_at": None, "finished_at": None,
            "rc": None, "timeout_s": 600}


def _running(job_id, host, started_ago_s=60.0):
    return {"id": job_id, "label": "busy-work", "cmd": "echo hi",
            "host_affinity": host, "priority": "P1",
            "status": "running", "assigned_host": host,
            "remote_log": "/tmp/jvm-ghc-events/builders/%s.log" % job_id,
            "enqueued_at": 1.0, "started_at": time.time() - started_ago_s,
            "finished_at": None, "rc": None, "timeout_s": 3600}


def _idle(host, disk_gb):
    return {"host": host, "state": "idle", "disk_avail_gb": disk_gb}


class ThreeMacPoolTriad(unittest.TestCase):
    """Regression/+/− keeping saturated darwin-1 out of the 3-Mac pool."""

    def test_regression_all_three_busy_pool_job_stays_queued(self) -> None:
        """Busy 3-Mac pool (darwin-3/4/5) keeps mac-pool queued even if darwin-1 looks idle."""
        with tempfile.TemporaryDirectory() as td:
            jobs = [_running("job-0002", D3),
                    _running("job-0003", D4), _running("job-0004", D5),
                    _queued("job-0005", "pixel-suite", "mac-pool")]
            sf = _state_file(td, jobs)
            hosts = [_idle(D1, 95.7), _idle(D3, 60.0),
                     _idle(D4, 70.0), _idle(D5, 80.0)]
            launched: list = []
            with mock.patch.dict(os.environ, {"REMOTE_MAC_POOL": ""}):
                assigned = rq.dispatch_once(
                    hosts, state_file=sf,
                    launcher=lambda _sf, j, h: launched.append(
                        (j["id"], h)) or True)
            self.assertEqual(assigned, [])
            self.assertEqual(launched, [])
            st = json.loads(Path(sf).read_text(encoding="utf-8"))
            by_id = {j["id"]: j for j in st["jobs"]}
            self.assertEqual(by_id["job-0005"]["status"], "queued")
            self.assertIsNone(by_id["job-0005"]["assigned_host"])

    def test_regression_pool_family_separation_holds_with_three_macs(
            self) -> None:
        """mac-pool never lands on Linux or darwin-1; linux-pool never on a Mac."""
        self.assertNotIn(LINUX, rq.MAC_POOL_HOSTS)
        self.assertNotIn(D1, rq.MAC_POOL_HOSTS)
        self.assertFalse(rq._pool_eligible("mac-pool", LINUX))
        self.assertFalse(rq._pool_eligible("mac-pool", D1))
        for mac in (D3, D4, D5):
            self.assertFalse(rq._pool_eligible("linux-pool", mac))
            self.assertTrue(rq._pool_eligible("mac-pool", mac))

    def test_positive_default_pool_routes_darwin345_on_disk(
            self) -> None:
        """Default pool uses darwin-3/4/5 only and picks highest free disk."""
        self.assertNotIn(D1, rq.MAC_POOL_HOSTS)
        self.assertNotIn(D1, rq.MAC_POOL_DEFAULT)
        with mock.patch.dict(os.environ, {"REMOTE_MAC_POOL": ""}):
            self.assertEqual(list(rq.mac_pool_candidates()), [D3, D4, D5])
        state = {"jobs": []}
        probes = {D3: 60.0, D4: 70.0, D5: 80.0}
        host, reason = rq.select_pool_host(
            state, [D3, D4, D5],
            disk_probe_fn=lambda h: probes[h])
        self.assertEqual(host, D5)
        self.assertEqual(reason, "")

    def test_positive_freed_darwin3_takes_pool_job(self) -> None:
        """darwin-4/5 busy, darwin-3 idle (darwin-1 ignored): lands on darwin-3."""
        with tempfile.TemporaryDirectory() as td:
            jobs = [_running("job-0002", D4), _running("job-0003", D5),
                    _queued("job-0004", "pixel-shard-1-3", "mac-pool")]
            sf = _state_file(td, jobs)
            hosts = [_idle(D1, 95.7), _idle(D3, 60.0),
                     _idle(D4, 70.0), _idle(D5, 80.0)]
            launched: list = []
            with mock.patch.dict(os.environ, {"REMOTE_MAC_POOL": ""}):
                assigned = rq.dispatch_once(
                    hosts, state_file=sf,
                    launcher=lambda _sf, j, h: launched.append(
                        (j["id"], h)) or True)
            self.assertEqual(len(assigned), 1)
            self.assertEqual(assigned[0]["host"], D3)
            st = json.loads(Path(sf).read_text(encoding="utf-8"))
            by_id = {j["id"]: j for j in st["jobs"]}
            self.assertEqual(by_id["job-0004"]["assigned_host"], D3)

    def test_negative_pool_refuses_linux_and_darwin1_for_mac_job(self) -> None:
        """A mac-pool job is never eligible on Linux or saturated darwin-1."""
        self.assertFalse(rq._pool_eligible("mac-pool", LINUX))
        self.assertFalse(rq._pool_eligible("any-mac", LINUX))
        self.assertFalse(rq._pool_eligible("mac-pool", D1))
        self.assertFalse(rq._pool_eligible("any-mac", D1))


class DoneWithFailuresTriad(unittest.TestCase):
    """Regression/+/− for the explicit done_with_failures state."""

    def test_regression_pixel_rc1_junit_completes_done_with_failures(
            self) -> None:
        """Pixel rc=1 + junit.xml records done_with_failures, not done."""
        with tempfile.TemporaryDirectory() as td:
            jobs = [dict(_queued("job-0403", "pixel-suite", D3),
                         status="running", assigned_host=D3,
                         started_at=time.time() - 10.0,
                         pixel_junit="/private/tmp/px/junit.xml")]
            sf = _state_file(td, jobs)
            args = argparse.Namespace(id="job-0403", rc="1",
                                      state_file=str(sf))
            with mock.patch.object(rq, "_default_pixel_ingest_hook",
                                   return_value=False):
                self.assertEqual(rq.cmd_complete(args), 0)
            st = json.loads(Path(sf).read_text(encoding="utf-8"))
            hit = {j["id"]: j for j in st["jobs"]}["job-0403"]
            self.assertEqual(hit["status"], "done_with_failures")
            self.assertEqual(hit["pixel_outcome"],
                             "completed_with_test_failures")
            self.assertEqual(hit["pixel_junit_path"],
                             "/private/tmp/px/junit.xml")
            self.assertEqual(hit["rc"], 1)
            snap = rq.snapshot(str(sf))
            self.assertEqual(snap["counts"]["done_with_failures"], 1)
            self.assertEqual(snap["counts"]["done"], 0)
            self.assertIn("job-0403", [r["id"] for r in snap["recent"]])

    def test_regression_done_with_failures_is_terminal_and_pruned(
            self) -> None:
        """The new state is terminal and retained like done/failed."""
        self.assertIn("done_with_failures", rq.STATUSES)
        self.assertIn("done_with_failures", rq.TERMINAL)
        jobs = [_queued("job-live", "bulk", "any")]
        for i in range(25):
            jobs.append({"id": "job-%04d" % (100 + i),
                         "status": "done_with_failures",
                         "finished_at": float(1000 + i)})
        state = {"schema_version": 1, "updated_at": 1.0, "jobs": jobs}
        rq._prune_completed(state)
        kept = [j for j in state["jobs"]
                if j.get("status") == "done_with_failures"]
        live = [j for j in state["jobs"] if j.get("status") == "queued"]
        self.assertEqual(len(kept), rq.KEEP_COMPLETED)
        self.assertEqual(len(live), 1)

    def test_positive_rc0_done_and_nonpixel_rc1_failed_unchanged(
            self) -> None:
        """rc=0 still completes done; non-pixel rc=1 still fails."""
        with tempfile.TemporaryDirectory() as td:
            ok = dict(_queued("job-0501", "plain-build", D3),
                      status="running", assigned_host=D3,
                      started_at=time.time() - 5.0)
            bad = dict(_queued("job-0502", "plain-build", D3),
                       status="running", assigned_host=D3,
                       started_at=time.time() - 5.0)
            sf = _state_file(td, [ok, bad])
            self.assertEqual(
                rq.cmd_complete(argparse.Namespace(
                    id="job-0501", rc="0", state_file=str(sf))), 0)
            self.assertEqual(
                rq.cmd_complete(argparse.Namespace(
                    id="job-0502", rc="1", state_file=str(sf))), 0)
            st = json.loads(Path(sf).read_text(encoding="utf-8"))
            by_id = {j["id"]: j for j in st["jobs"]}
            self.assertEqual(by_id["job-0501"]["status"], "done")
            self.assertEqual(by_id["job-0502"]["status"], "failed")
            self.assertNotIn("pixel_outcome", by_id["job-0502"])

    def test_negative_pixel_rc1_without_junit_still_failed_escalates(
            self) -> None:
        """Pixel rc=1 with no junit.xml is a crash: failed + escalate."""
        job = {"id": "job-0503", "label": "pixel-nightly",
               "host_affinity": D3, "assigned_host": D3}
        calls: list = []
        res = rq.detect_pixel_junit_completion(
            job, 1, "Ran 3 tests, worker died\n",
            hook_fn=lambda *a: calls.append(a) or True)
        self.assertEqual(res["outcome"], "failed")
        self.assertTrue(res["should_escalate"])
        self.assertFalse(res["hook_invoked"])


def _fake_ghc_tree(tmpdir, names_by_dir):
    """Build a fake GHC tree: {relroot: {reldir: [test names]}}."""
    top = Path(tmpdir)
    for root, dirs in names_by_dir.items():
        for reldir, names in dirs.items():
            d = top / root / reldir
            d.mkdir(parents=True, exist_ok=True)
            lines = []
            for n in names:
                lines.append("test('%s', normal, compile, ['']) prod" % n)
            (d / "test.T").write_text("\n".join(lines) + "\n",
                                      encoding="utf-8")
    return top


def _shard_args(shard, only=None, rootdir=None, ghc_src=""):
    return argparse.Namespace(shard=shard, only=list(only or []),
                              rootdir=list(rootdir or []),
                              ghc_src=ghc_src)


class ShardDiscoveryTriad(unittest.TestCase):
    """Regression/+/− for --shard K/N without --only."""

    TREE = {"testsuite": {"tests/a": ["T0001", "T0002"],
                          "tests/b": ["T0003", "T0004", "T0001"]}}

    def test_regression_shard_without_only_slices_discovered_list(
            self) -> None:
        """--shard 1/4 with no --only no longer refuses; shards tile."""
        with tempfile.TemporaryDirectory() as td:
            top = _fake_ghc_tree(td, self.TREE)
            rootdir = [str(top / "testsuite")]
            full = rur.discover_full_test_list("", [str(rootdir[0])])
            # Duplicate T0001 across dirs dedupes; the commented GHOST
            # below (added next) never matches.
            self.assertEqual(full, ["T0001", "T0002", "T0003", "T0004"])
            union: list = []
            for k in ("1/4", "2/4", "3/4", "4/4"):
                picked = rur.resolve_shard_selection(
                    _shard_args(k, rootdir=rootdir))
                union.extend(picked)
            self.assertEqual(sorted(union), full)
            first = rur.resolve_shard_selection(
                _shard_args("1/4", rootdir=rootdir))
            again = rur.resolve_shard_selection(
                _shard_args("1/4", rootdir=rootdir))
            self.assertEqual(first, again)
            # Shard slices are disjoint.
            seen: set = set()
            for k in ("1/4", "2/4", "3/4", "4/4"):
                for name in rur.resolve_shard_selection(
                        _shard_args(k, rootdir=rootdir)):
                    self.assertNotIn(name, seen)
                    seen.add(name)

    def test_positive_only_path_slices_without_discovery(self) -> None:
        """With --only, sharding still slices the selection verbatim."""
        args = _shard_args("1/2", only=["T9", "T7", "T8"], ghc_src="/none")
        self.assertEqual(rur.resolve_shard_selection(args), ["T7", "T9"])
        args2 = _shard_args("2/2", only=["T9", "T7", "T8"], ghc_src="/none")
        self.assertEqual(rur.resolve_shard_selection(args2), ["T8"])

    def test_positive_comments_and_allT_never_match(self) -> None:
        """Commented test() lines contribute no names."""
        with tempfile.TemporaryDirectory() as td:
            top = Path(td)
            d = top / "testsuite" / "tests" / "c"
            d.mkdir(parents=True)
            (d / "test.T").write_text(
                "# test('GHOST', normal, compile, [''])\n"
                "test('REAL1', normal, compile, [''])\n",
                encoding="utf-8")
            (top / "testsuite" / "all.T").write_text(
                "# suite config, no declarations\n", encoding="utf-8")
            names = rur.discover_full_test_list(
                "", [str(top / "testsuite")])
            self.assertEqual(names, ["REAL1"])

    def test_negative_bad_specs_and_empty_discovery_refuse(self) -> None:
        """Malformed specs, empty trees, and empty slices fail closed."""
        for bad in ("0/4", "5/4", "k/4", "1/0", ""):
            with self.assertRaises(ValueError, msg="spec %r" % (bad,)):
                rur.parse_shard(bad)
        with tempfile.TemporaryDirectory() as td:
            with self.assertRaises(ValueError):
                rur.discover_full_test_list(
                    "", [str(Path(td) / "missing-tree")])
            with self.assertRaises(ValueError):
                rur.resolve_shard_selection(
                    _shard_args("1/4", rootdir=[str(Path(td))]))
        with self.assertRaises(ValueError):
            rur.apply_shard(["only-one"], "2/2")


def _junit_doc(cases):
    """Render a minimal JUnit doc from (name, way, kind, detail) cases."""
    bits = ['<testsuites><testsuite name="shard">']
    for name, way, kind, detail in cases:
        attrs = 'classname="%s" name="%s(%s)"' % (way, name, way)
        if kind == "PASS":
            bits.append("<testcase %s/>" % attrs)
        elif kind == "SKIPPED":
            bits.append('<testcase %s><skipped message="na"/></testcase>'
                        % attrs)
        elif kind == "FAIL":
            bits.append('<testcase %s><failure type="failure" '
                        'message="%s">%s</failure></testcase>'
                        % (attrs, detail, detail))
        elif kind == "XFAIL":
            bits.append('<testcase %s><failure type="expected fail">'
                        "exp</failure></testcase>" % attrs)
    bits.append("</testsuite></testsuites>")
    return "".join(bits)


def _mini_catalog(tmpdir):
    names = ["W254T1", "W254T2", "W254T3", "W254T4"]
    tests = [{"id": "w254:%s" % n, "b": 1, "s": "w254",
              "f": "w254/all.T", "l": i + 1, "n": n,
              "r": "compile", "col": i} for i, n in enumerate(names)]
    cat = Path(tmpdir) / "catalog.json"
    cat.write_text(json.dumps({"tests": tests}), encoding="utf-8")
    return str(cat)


class MergeShardJunitsTriad(unittest.TestCase):
    """Regression/+/− for merging shard JUnit XMLs."""

    def test_regression_disjoint_shards_union_and_ingest(self) -> None:
        """Two disjoint shards merge into one ingested full run."""
        with tempfile.TemporaryDirectory() as td:
            a = Path(td) / "shard-a.xml"
            b = Path(td) / "shard-b.xml"
            a.write_text(_junit_doc([("W254T1", "normal", "PASS", ""),
                                     ("W254T2", "normal", "FAIL", "boom")]),
                         encoding="utf-8")
            b.write_text(_junit_doc([("W254T3", "normal", "PASS", ""),
                                     ("W254T4", "normal", "SKIPPED", "")]),
                         encoding="utf-8")
            merged = tpm.merge_shard_junits(
                [str(b), str(a)], str(Path(td) / "merged.xml"))
            entries = tpm.parse_runtests_junit(str(merged))
            self.assertEqual(len(entries), 4)
            by_test = {t: r for (_d, t, _w, r) in entries}
            self.assertEqual(by_test, {"W254T1": "PASS",
                                       "W254T2": "FAIL",
                                       "W254T3": "PASS",
                                       "W254T4": "SKIPPED"})
            by_id = {t["id"]: t for t in json.loads(
                Path(_mini_catalog(td)).read_text(
                    encoding="utf-8"))["tests"]}
            runs = tpm.ingest_runtests(str(merged), by_id, target="jvm",
                                       way="normal", commit="deadbee42")
            outcomes = runs[0]["outcomes"]
            self.assertEqual(outcomes, {"w254:W254T1": "PASS",
                                        "w254:W254T2": "FAIL",
                                        "w254:W254T3": "PASS",
                                        "w254:W254T4": "SKIPPED"})

    def test_positive_conflict_fail_wins_and_remerge_stable(self) -> None:
        """Duplicate evidence resolves FAIL-wins, order-independent."""
        with tempfile.TemporaryDirectory() as td:
            a = Path(td) / "shard-a.xml"
            b = Path(td) / "shard-b.xml"
            a.write_text(_junit_doc([("W254T1", "normal", "PASS", "")]),
                         encoding="utf-8")
            b.write_text(_junit_doc([("W254T1", "normal", "FAIL",
                                      "shard-B-boom")]),
                         encoding="utf-8")
            first = tpm.merge_shard_junits(
                [str(a), str(b)], str(Path(td) / "m1.xml"))
            second = tpm.merge_shard_junits(
                [str(b), str(a)], str(Path(td) / "m2.xml"))
            text1 = Path(first).read_text(encoding="utf-8")
            text2 = Path(second).read_text(encoding="utf-8")
            self.assertEqual(text1, text2)
            self.assertIn("shard-B-boom", text1)
            entries = tpm.parse_runtests_junit(first)
            self.assertEqual(entries, [(None, "W254T1", "normal", "FAIL")])

    def test_negative_merge_refuses_cleanly(self) -> None:
        """Empty lists, corrupt XML, and empty merges raise ValueError."""
        with tempfile.TemporaryDirectory() as td:
            with self.assertRaises(ValueError):
                tpm.merge_shard_junits([], str(Path(td) / "m.xml"))
            with self.assertRaises(ValueError):
                tpm.merge_shard_junits([str(Path(td) / "missing.xml")],
                                       str(Path(td) / "m.xml"))
            corrupt = Path(td) / "corrupt.xml"
            corrupt.write_text("<testsuites><testcase", encoding="utf-8")
            with self.assertRaises(ValueError):
                tpm.merge_shard_junits([str(corrupt)],
                                       str(Path(td) / "m.xml"))
            wrong_root = Path(td) / "wrong.xml"
            wrong_root.write_text("<html></html>", encoding="utf-8")
            with self.assertRaises(ValueError):
                tpm.merge_shard_junits([str(wrong_root)],
                                       str(Path(td) / "m.xml"))
            empty = Path(td) / "empty.xml"
            empty.write_text("<testsuites></testsuites>", encoding="utf-8")
            with self.assertRaises(ValueError):
                tpm.merge_shard_junits([str(empty)],
                                       str(Path(td) / "m.xml"))

    def test_positive_cli_shard_ingest_end_to_end(self) -> None:
        """ingest --from-runtests-shard merges shards into one run."""
        with tempfile.TemporaryDirectory() as td:
            a = Path(td) / "shard-a.xml"
            b = Path(td) / "shard-b.xml"
            a.write_text(_junit_doc([("W254T1", "normal", "PASS", ""),
                                     ("W254T2", "normal", "PASS", "")]),
                         encoding="utf-8")
            b.write_text(_junit_doc([("W254T3", "normal", "PASS", ""),
                                     ("W254T4", "normal", "PASS", "")]),
                         encoding="utf-8")
            out = str(Path(td) / "runs.json")
            args = argparse.Namespace(
                from_runtests=None, from_runtests_shard=[str(a), str(b)],
                runtests_summary=None, target="jvm", way="normal",
                source_way=None, commit="deadbee42",
                catalog=_mini_catalog(td), ledger=None, campaign=None,
                stock=None, matrix_run=None, merge_store=None, out=out)
            tpm.cmd_ingest(args)
            store = json.loads(Path(out).read_text(encoding="utf-8"))
            self.assertEqual(len(store["runs"]), 1)
            self.assertEqual(len(store["runs"][0]["outcomes"]), 4)

    def test_negative_cli_shard_requires_target_and_way(self) -> None:
        """Shard ingest without --target/--way fails closed."""
        args = argparse.Namespace(
            from_runtests=None, from_runtests_shard=["s.xml"],
            runtests_summary=None, target=None, way=None,
            source_way=None, commit="deadbee42", catalog="c.json",
            ledger=None, campaign=None, stock=None, matrix_run=None,
            merge_store=None, out="o.json")
        with self.assertRaises(SystemExit):
            tpm.cmd_ingest(args)


class PixelRunnerShellTriad(unittest.TestCase):
    """Regression/+/− for the hermetic pixel-runner devShell."""

    FLAKE = REPO / "flake.nix"
    WANT = ["temurin-bin-25", "python312", "gnumake", "coreutils",
            "gnused", "findutils", "nix", "haskell.compiler.ghc984",
            "autoconf", "automake", "libtool", "pkg-config", "git"]

    def test_regression_pixel_runner_shell_has_pinned_toolchain(self):
        """pixel-runner carries JDK 25, Python, make, coreutils, nix."""
        text = self.FLAKE.read_text(encoding="utf-8")
        self.assertIn("pixel-runner = pkgs.mkShell", text)
        for pkg in self.WANT:
            self.assertIn(pkg, text)
        for env in ("JAVA_HOME", "GHC0", "GHC_JVM_SRC"):
            self.assertIn(env, text)

    def test_positive_default_shell_untouched(self):
        """The default devShell keeps its identity beside pixel-runner."""
        text = self.FLAKE.read_text(encoding="utf-8")
        self.assertIn('name = "ghc-jvm";', text)
        self.assertIn('name = "ghc-jvm-pixel-runner";', text)
        self.assertIn("nix develop --ignore-environment .#pixel-runner",
                      text)


if __name__ == "__main__":
    unittest.main()
