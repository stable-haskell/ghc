#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the 3-Mac sharded
Pixel orchestrator (w255-07, ``scripts/pixel_3mac_orchestrator.py``).

Scope: strictly 3-way ``--shard k/3`` Pixel dispatch across
``aarch64-darwin-{3,4,5}.lan`` with JUnit merge + auto-ingest.
``aarch64-darwin-1.lan`` (saturated VM host) MUST remain excluded.

Regression (exact failing-first behavior the slice pins):

* ``dispatch`` emits queue labels
  ``pixel-<target>-<way>-shard-k-3-<sha>`` for ``k = 1..3`` pinned to
  darwin-3/4/5 in shard order -- never darwin-1, never a 4th shard.
* Every shard remote command runs inside ``.#pixel-runner``,
  heap-bounds the ``ResidentSourceWorker`` pool JVM with ``-Xmx4g``,
  and carries ``--shard k/3`` through ``scripts/pixel.sh``.
* ``collect`` merges three disjoint shard JUnit XMLs into one
  deterministic document via
  ``testsuite_pixel_matrix.merge_shard_junits`` (all cases present).
* ``--dry-run`` runs zero subprocesses on both subcommands.

Positive (+):

* Boundary/general inputs across the repaired path: FAIL-wins on a
  duplicated ``(test, way)`` key, union of disjoint shards, hermetic
  ``--shard-xml`` collect with ``--no-ingest``, and dry-run plan text
  naming every host, label, and shard file.

Negative (-):

* Any host mentioning ``darwin-1`` refuses fail-closed (exit 2),
  including a ``darwin-1`` entry smuggled into an otherwise valid
  3-host list and a bare ``darwin-1`` short name.
* Shard/host counts other than 3 (2 hosts, 4 hosts, 2 or 4
  ``--shard-xml`` files, duplicated hosts) refuse fail-closed.
* Missing, empty, malformed, nameless-testcase, and zero-testcase
  shard XMLs refuse fail-closed before any merge or ingest.

All SSH/queue/ingest side effects are mocked or local-tempfile based:
zero live calls.
"""

from __future__ import annotations

import importlib.util
import subprocess
import sys
import unittest
import xml.etree.ElementTree as ET
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
ORCH = SCRIPTS / "pixel_3mac_orchestrator.py"


def _load_orch():
    spec = importlib.util.spec_from_file_location(
        "pixel_3mac_orchestrator", ORCH)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


orch = _load_orch()

D1 = "aarch64-darwin-1.lan"
D3 = "aarch64-darwin-3.lan"
D4 = "aarch64-darwin-4.lan"
D5 = "aarch64-darwin-5.lan"

REV = "0123456789abcdef0123456789abcdef01234567"


def _shard_xml(path: Path, cases) -> Path:
    """Write a minimal runtests-style JUnit file; return the path."""
    suite = ET.Element("testsuite", {"name": "shard"})
    for name, outcome in cases:
        tc = ET.SubElement(suite, "testcase",
                           {"classname": "normal", "name": name})
        if outcome == "FAIL":
            ET.SubElement(tc, "failure",
                          {"type": "failure"}).text = "boom"
        elif outcome == "unexpected_pass":
            ET.SubElement(tc, "failure",
                          {"type": "UnexpectedPass"}).text = "xp"
        elif outcome == "SKIPPED":
            ET.SubElement(tc, "skipped")
    suite.set("tests", str(len(cases)))
    doc = ET.Element("testsuites")
    doc.append(suite)
    ET.ElementTree(doc).write(str(path), encoding="utf-8",
                              xml_declaration=True)
    return path


def _dispatch_args(**over):
    kw = {"target": "temurin-jar", "way": "normal", "rev": REV,
          "hosts": None, "remote_dir": "~/jvm-ghc-pixel-012345678",
          "priority": "P1", "timeout_s": 21600, "no_sync": False,
          "allow_dirty": True, "dry_run": True}
    kw.update(over)
    return type("Args", (), kw)()


def _collect_args(shard_xml, **over):
    kw = {"target": "temurin-jar", "way": "normal", "hosts": None,
          "remote_dir": None, "shard_xml": shard_xml, "out_dir": None,
          "commit": None, "no_ingest": True,
          "skip_dashboard_refresh": True, "dry_run": False}
    kw.update(over)
    return type("Args", (), kw)()


class DryRunCommandLine(unittest.TestCase):
    def test_regression_documented_dispatch_never_syncs_or_enqueues(self):
        import io
        argv = ["--dry-run", "dispatch", "--target", "temurin-jar",
                "--way", "normal", "--allow-dirty"]
        with mock.patch.object(orch, "resolve_rev", return_value="a" * 40), \
                mock.patch.object(orch, "check_tree_clean"), \
                mock.patch.object(sys, "stdout", io.StringIO()) as out, \
                mock.patch.object(subprocess, "run",
                                  side_effect=AssertionError("unexpected transport")):
            self.assertEqual(orch.main(argv), 0)
        self.assertEqual(out.getvalue().count("ENQUEUE:"), 3)

    def test_positive_both_flag_positions_and_live_default(self):
        for action in ("dispatch", "collect"):
            argv = [action, "--target", "temurin-jar", "--way", "normal"]
            parse = orch.build_parser().parse_args
            self.assertFalse(parse(argv).dry_run)
            self.assertTrue(parse(["--dry-run", *argv]).dry_run)
            self.assertTrue(parse([*argv, "--dry-run"]).dry_run)

    def test_negative_collect_cannot_fetch_overwrite_or_ingest(self):
        import io
        import tempfile
        with tempfile.TemporaryDirectory() as td, \
                mock.patch.object(sys, "stdout", io.StringIO()), \
                mock.patch.object(subprocess, "run",
                                  side_effect=AssertionError("unexpected transport")):
            out = Path(td) / "results"
            argv = ["--dry-run", "collect", "--target", "temurin-jar",
                    "--way", "normal", "--out-dir", str(out)]
            self.assertEqual(orch.main([*argv, "--remote-dir", "~/pixel"]), 0)
            self.assertFalse(out.exists())
            out.mkdir()
            prior = out / "merged-junit.xml"
            prior.write_bytes(b"previous run")
            shards = [str(_shard_xml(Path(td) / f"s{k}.xml",
                                    [(f"t{k}(normal)", "PASS")]))
                      for k in (1, 2, 3)]
            self.assertEqual(orch.main([*argv, "--shard-xml", *shards]), 0)
            self.assertEqual(prior.read_bytes(), b"previous run")
            prior.unlink()
            self.assertEqual(orch.main([*argv, "--shard-xml", *shards]), 0)
            self.assertEqual(len(list(ET.parse(prior).iter("testcase"))), 3)
            with self.assertRaises(SystemExit):
                orch.main([*argv, "--shard-xml", *shards[:2]])


class DispatchRegression(unittest.TestCase):
    """Regression: exact 3-way labels, hosts, and remote commands."""

    def test_regression_labels_pin_three_shards_no_darwin1(self) -> None:
        labels = [orch.shard_label("temurin-jar", "normal", k, REV)
                  for k in (1, 2, 3)]
        self.assertEqual(labels,
                         ["pixel-temurin-jar-normal-shard-1-3-012345678",
                          "pixel-temurin-jar-normal-shard-2-3-012345678",
                          "pixel-temurin-jar-normal-shard-3-3-012345678"])
        for label in labels:
            self.assertNotIn("darwin-1", label)

    def test_regression_default_hosts_are_strictly_darwin_345(self) -> None:
        self.assertEqual(list(orch.MAC_HOSTS), [D3, D4, D5])
        self.assertEqual(orch.N_SHARDS, 3)
        self.assertEqual(orch.check_hosts(list(orch.MAC_HOSTS)),
                         [D3, D4, D5])

    def test_regression_remote_cmd_carries_runner_worker_xmx_shard(
            self) -> None:
        for k in (1, 2, 3):
            cmd = orch.build_remote_cmd("temurin-jar", "normal", REV, k,
                                        "~/jvm-ghc-pixel-012345678")
            self.assertIn(".#pixel-runner", cmd)
            self.assertIn("ResidentSourceWorker", cmd)
            self.assertIn("-Xmx4g", cmd)
            self.assertIn("--shard %d/3" % k, cmd)
            self.assertIn("pixel.sh", cmd)

    def test_regression_dry_run_dispatch_runs_zero_subprocesses(self) -> None:
        # Note [Dry-run seam]: the read-only clean-tree probe is
        # neutralized so the assertion pins the contract -- dry-run
        # performs zero sync/enqueue side effects.
        with mock.patch.object(orch, "check_tree_clean") as clean, \
                mock.patch.object(subprocess, "run") as run:
            rc = orch.cmd_dispatch(_dispatch_args())
        self.assertEqual(rc, 0)
        clean.assert_called_once()
        run.assert_not_called()

    def test_regression_dry_run_collect_runs_zero_subprocesses(
            self) -> None:
        import tempfile
        with tempfile.TemporaryDirectory() as td:
            shards = [str(_shard_xml(Path(td) / ("s%d.xml" % k),
                                     [("t%d(normal)" % k, "PASS")]))
                      for k in (1, 2, 3)]
            args = _collect_args(shards, out_dir=td, dry_run=False,
                                 no_ingest=True)
            with mock.patch.object(subprocess, "run") as run:
                rc = orch.cmd_collect(args)
            self.assertEqual(rc, 0)
            run.assert_not_called()
            merged = Path(td) / "merged-junit.xml"
            self.assertTrue(merged.is_file())

    def test_regression_merge_three_disjoint_shards_unions_all(
            self) -> None:
        import tempfile
        with tempfile.TemporaryDirectory() as td:
            shards = [
                _shard_xml(Path(td) / "s1.xml",
                           [("arith001(normal)", "PASS")]),
                _shard_xml(Path(td) / "s2.xml",
                           [("tcrun025(normal)", "FAIL")]),
                _shard_xml(Path(td) / "s3.xml",
                           [("dsrun014(normal)", "SKIPPED")]),
            ]
            out = str(Path(td) / "merged.xml")
            orch.merge_shards([str(p) for p in shards], out)
            root = ET.fromstring(Path(out).read_bytes())
            names = sorted(t.get("name") for t in root.iter("testcase"))
            self.assertEqual(names, ["arith001(normal)",
                                     "dsrun014(normal)",
                                     "tcrun025(normal)"])


class CollectPositive(unittest.TestCase):
    """Positive (+): boundary and general inputs across the merge path."""

    def test_positive_fail_wins_on_duplicated_key(self) -> None:
        import tempfile
        with tempfile.TemporaryDirectory() as td:
            s1 = _shard_xml(Path(td) / "s1.xml",
                            [("arith001(normal)", "PASS")])
            s2 = _shard_xml(Path(td) / "s2.xml",
                            [("arith001(normal)", "FAIL")])
            s3 = _shard_xml(Path(td) / "s3.xml",
                            [("arith001(normal)", "SKIPPED")])
            out = str(Path(td) / "merged.xml")
            orch.merge_shards([str(s1), str(s2), str(s3)], out)
            root = ET.fromstring(Path(out).read_bytes())
            cases = list(root.iter("testcase"))
            self.assertEqual(len(cases), 1)
            self.assertIsNotNone(cases[0].find("failure"))

    def test_positive_shard_completeness_counts_each_file(self) -> None:
        import tempfile
        with tempfile.TemporaryDirectory() as td:
            shards = [str(_shard_xml(
                Path(td) / ("s%d.xml" % k),
                [("t%da(normal)" % k, "PASS"),
                 ("t%db(normal)" % k, "PASS")])) for k in (1, 2, 3)]
            checked = orch.check_shard_completeness(shards)
            self.assertEqual([n for _p, n in checked], [2, 2, 2])

    def test_positive_dry_run_collect_prints_full_plan(self) -> None:
        import io
        args = _collect_args(None, remote_dir="~/jvm-ghc-pixel-abc",
                             dry_run=True)
        buf = io.StringIO()
        with mock.patch.object(sys, "stdout", buf):
            rc = orch.cmd_collect(args)
        self.assertEqual(rc, 0)
        plan = buf.getvalue()
        for host in (D3, D4, D5):
            self.assertIn(host, plan)
        self.assertIn("merged-junit.xml", plan)
        self.assertIn("INGEST", plan)

    def test_positive_dry_run_dispatch_names_every_label(self) -> None:
        import io
        buf = io.StringIO()
        with mock.patch.object(sys, "stdout", buf):
            rc = orch.cmd_dispatch(_dispatch_args())
        self.assertEqual(rc, 0)
        plan = buf.getvalue()
        for k in (1, 2, 3):
            self.assertIn("shard-%d-3" % k, plan)
        for host in (D3, D4, D5):
            self.assertIn(host, plan)

    def test_positive_enqueue_argv_routes_through_remote_queue(
            self) -> None:
        argv = orch.build_enqueue_argv("pixel-t-w-shard-1-3-abc", D3,
                                       "echo hi", "P1", 600)
        self.assertEqual(argv[1], str(orch.REMOTE_QUEUE))
        self.assertIn("enqueue", argv)
        self.assertIn(D3, argv)
        self.assertNotIn(D1, " ".join(argv))


class FailClosedNegative(unittest.TestCase):
    """Negative (-): darwin-1, wrong shard counts, corrupt XML refuse."""

    def test_negative_darwin1_in_hosts_refuses(self) -> None:
        with self.assertRaises(SystemExit) as ctx:
            orch.check_hosts([D3, D4, D1])
        self.assertEqual(ctx.exception.code, 2)

    def test_negative_bare_darwin1_short_name_refuses(self) -> None:
        with self.assertRaises(SystemExit) as ctx:
            orch.check_hosts(["darwin-1", D3, D4])
        self.assertEqual(ctx.exception.code, 2)

    def test_negative_two_hosts_refuse(self) -> None:
        with self.assertRaises(SystemExit) as ctx:
            orch.check_hosts([D3, D4])
        self.assertEqual(ctx.exception.code, 2)

    def test_negative_four_hosts_refuse(self) -> None:
        with self.assertRaises(SystemExit) as ctx:
            orch.check_hosts([D1, D3, D4, D5])
        self.assertEqual(ctx.exception.code, 2)

    def test_negative_duplicated_hosts_refuse(self) -> None:
        with self.assertRaises(SystemExit) as ctx:
            orch.check_hosts([D3, D3, D4])
        self.assertEqual(ctx.exception.code, 2)

    def test_negative_two_shard_xmls_refuse(self) -> None:
        import tempfile
        with tempfile.TemporaryDirectory() as td:
            shards = [str(_shard_xml(Path(td) / ("s%d.xml" % k),
                                     [("t%d(normal)" % k, "PASS")]))
                      for k in (1, 2)]
            with self.assertRaises(SystemExit) as ctx:
                orch.cmd_collect(_collect_args(shards, out_dir=td))
            self.assertEqual(ctx.exception.code, 2)

    def test_negative_malformed_shard_xml_refuses(self) -> None:
        import tempfile
        with tempfile.TemporaryDirectory() as td:
            bad = Path(td) / "bad.xml"
            bad.write_text("<testsuite><testcase name='x'", encoding="utf-8")
            good = [_shard_xml(Path(td) / ("g%d.xml" % k),
                               [("t%d(normal)" % k, "PASS")])
                    for k in (1, 2)]
            with self.assertRaises(SystemExit) as ctx:
                orch.check_shard_completeness(
                    [str(bad)] + [str(p) for p in good])
            self.assertEqual(ctx.exception.code, 2)

    def test_negative_empty_and_zero_case_shards_refuse(self) -> None:
        import tempfile
        with tempfile.TemporaryDirectory() as td:
            empty = Path(td) / "empty.xml"
            empty.write_text("", encoding="utf-8")
            with self.assertRaises(ValueError):
                orch.validate_shard_xml(empty)
            nocases = Path(td) / "nocases.xml"
            nocases.write_text(
                '<?xml version="1.0"?><testsuites><testsuite name="s" '
                'tests="0"/></testsuites>', encoding="utf-8")
            with self.assertRaises(ValueError):
                orch.validate_shard_xml(nocases)

    def test_negative_nameless_testcase_refuses(self) -> None:
        import tempfile
        with tempfile.TemporaryDirectory() as td:
            nameless = Path(td) / "nameless.xml"
            nameless.write_text(
                '<?xml version="1.0"?><testsuites><testsuite name="s">'
                '<testcase classname="normal"/></testsuite></testsuites>',
                encoding="utf-8")
            with self.assertRaises(ValueError):
                orch.validate_shard_xml(nameless)

    def test_negative_missing_shard_file_refuses(self) -> None:
        import tempfile
        with tempfile.TemporaryDirectory() as td:
            good = [_shard_xml(Path(td) / ("g%d.xml" % k),
                               [("t%d(normal)" % k, "PASS")])
                    for k in (1, 2)]
            missing = str(Path(td) / "no-such-shard.xml")
            with self.assertRaises(SystemExit) as ctx:
                orch.check_shard_completeness(
                    [str(p) for p in good] + [missing])
            self.assertEqual(ctx.exception.code, 2)

    def test_negative_dirty_tree_refuses_without_allow_dirty(self) -> None:
        dirty = mock.Mock(returncode=0, stdout=" M scripts/foo.py\n",
                          stderr="")
        with mock.patch.object(subprocess, "run",
                               return_value=dirty):
            with self.assertRaises(SystemExit) as ctx:
                orch.cmd_dispatch(_dispatch_args(allow_dirty=False))
            self.assertEqual(ctx.exception.code, 2)

    def test_negative_unknown_target_and_way_refuse(self) -> None:
        with self.assertRaises(SystemExit) as ctx:
            orch.check_target_way("clr", "normal")
        self.assertEqual(ctx.exception.code, 2)
        with self.assertRaises(SystemExit) as ctx:
            orch.check_target_way("temurin-jar", "bogus-way")
        self.assertEqual(ctx.exception.code, 2)


if __name__ == "__main__":
    unittest.main()
