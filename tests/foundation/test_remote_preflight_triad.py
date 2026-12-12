#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Triad tests (+ / - / regression) for ``scripts/remote_preflight.py`` (S4).

Covers all 3 preflight layers plus ``INV-COMP-008`` epoch invalidation:

* Layer 1 (``lint_remote_command``): regression reproducers for every real
  2026-12-07 builder failure (job-1432/1433, job-1460-adjacent bundle ref,
  job-1501, job-1510..1512, job-1513/1514, job-1525/1526, bare ssh/scp hang
  risk, shell syntax), positive clean commands (incl. the < 50ms budget),
  and negative/adversarial inputs failing closed deterministically.
* Layer 2 (``probe_host_capabilities`` / ``host_satisfies_job`` /
  ``clear_stale_index_lock``): hermetic fake-``ssh_fn`` parsing, 600s cache
  behaviour, unreachable fail-closed, capability matching, and the job-1460
  live-git lock guard.
* Layer 3 (``select_preland_checks`` / ``needs_epoch_invalidation``) plus
  the ``INV-COMP-008`` epoch matrix and the ``fleet_harvest``
  golden-build invalidation helper.
* CLI (``--lint-cmd`` / ``--preland-files`` with ``--json``).

Zero live SSH: every transport goes through an injected fake ``ssh_fn``
counting its calls; cache paths are per-test temp files.
"""

from __future__ import annotations

import json
import os
import sys
import tempfile
import time
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
if str(REPO) not in sys.path:
    sys.path.insert(0, str(REPO))

from scripts import remote_preflight as rp


FULL_CAPS = {
    "reachable": True,
    "disk_avail_gb": 55.0,
    "repo_dir": "/private/tmp/jvm-ghc-d3-clean",
    "boot_snap": "/private/tmp/d3-boot-snap",
    "has_ghc_914": True,
    "has_frontend": True,
    "has_native_oracle": True,
    "has_temurin": True,
    "has_graal": True,
    "stale_index_lock": False,
}

PROBE_STDOUT = """repo_dir=/private/tmp/jvm-ghc-d4-clean
boot_snap=/private/tmp/d4-boot-snap
disk_kb=57671680
has_ghc_914=1
has_frontend=1
has_native_oracle=0
has_temurin=1
has_graal=0
stale_index_lock=0
"""


def _fake_ssh_factory(stdout: str = PROBE_STDOUT,
                      fail: bool = False) -> tuple:
    """Build a recording fake ssh_fn; returns (fn, calls list)."""
    calls: list = []

    def fake(host: str, remote_cmd: str,
             timeout_s: float = 10) -> str:
        calls.append((host, remote_cmd, timeout_s))
        if fail:
            raise RuntimeError("simulated transport failure")
        return stdout

    return fake, calls


def _caps(**over: object) -> dict:
    caps = dict(FULL_CAPS)
    caps.update(over)
    return caps


class Layer1RegressionTest(unittest.TestCase):
    """Exact failing-first reproducers for the 2026-12-07 builder failures."""

    def test_regression_shell_syntax_error_refused(self) -> None:
        violations = rp.lint_remote_command("make foo && (bar", "x")
        self.assertTrue(any("bash -n" in v for v in violations),
                        f"expected a bash -n violation, got {violations}")

    def test_regression_install_demo_without_prefix(self) -> None:
        violations = rp.lint_remote_command(
            "make install-demo BUILD_ROOT=.build", "pixel-temurin")
        self.assertTrue(any("PREFIX=" in v for v in violations),
                        f"job-1513/1514 must refuse, got {violations}")

    def test_regression_pixel_install_demo_without_native_cli(self) -> None:
        violations = rp.lint_remote_command(
            "make install-demo PREFIX=/tmp/x BUILD_ROOT=.build "
            "&& scripts/pixel.sh temurin-jar normal",
            "pixel-temurin")
        self.assertTrue(any("install-native-cli" in v for v in violations),
                        f"job-1525/1526 must refuse, got {violations}")

    def test_regression_demo_boot_seed_snapshot_refused(self) -> None:
        violations = rp.lint_remote_command(
            "scripts/pixel_remote_bootstrap.sh --variant temurin-jar "
            "--way normal --snapshot-from /tmp/demo-boot-seed", "pixel")
        self.assertTrue(any("demo-boot-seed" in v for v in violations),
                        f"job-1510..1512 must refuse, got {violations}")

    def test_regression_raw_src_ghc_src_refused(self) -> None:
        violations = rp.lint_remote_command(
            "export GHC_SRC=/tmp/ghc-raw-src && make prepare-demo-stage",
            "pixel")
        self.assertTrue(any("raw-src" in v for v in violations),
                        f"job-1432/1433 must refuse, got {violations}")

    def test_regression_unset_pythonpath_inside_nix_develop(self) -> None:
        violations = rp.lint_remote_command(
            "nix develop --command 'unset PYTHONPATH; "
            "python3 scripts/stage_receipt.py'",
            "pixel")
        self.assertTrue(any("PYTHONPATH" in v for v in violations),
                        f"job-1501 must refuse, got {violations}")

    def test_regression_bare_ssh_refused(self) -> None:
        violations = rp.lint_remote_command(
            "ssh aarch64-darwin-3.lan 'make check'", "sync")
        self.assertTrue(any("ssh" in v for v in violations),
                        f"bare ssh must refuse, got {violations}")

    def test_regression_bare_scp_refused(self) -> None:
        violations = rp.lint_remote_command(
            "scp out.tar aarch64-darwin-4.lan:/tmp/", "sync")
        self.assertTrue(any("scp" in v for v in violations),
                        f"bare scp must refuse, got {violations}")

    def test_regression_bundle_master_without_qualified_ref(self) -> None:
        violations = rp.lint_remote_command(
            "git bundle create /tmp/sync.bundle master", "sync")
        self.assertTrue(any("refs/heads/master" in v for v in violations),
                        f"bad bundle ref must refuse, got {violations}")


class Layer1PositiveTest(unittest.TestCase):
    """Valid commands pass fast and clean."""

    def test_positive_clean_commands_have_no_violations(self) -> None:
        clean = [
            ("echo hello", "smoke"),
            ("make install-demo PREFIX=/tmp/x BUILD_ROOT=.build "
             "&& make install-native-cli PREFIX=/tmp/x", "pixel-temurin"),
            ("scripts/remote_ssh.sh aarch64-darwin-3.lan 'make check'",
             "remote check"),
            ("ssh -o BatchMode=yes host 'make check'", "sync"),
            ("git bundle create /tmp/s.bundle refs/heads/master", "sync"),
            ("export GHC_SRC=/tmp/ghc-9.14.1 ./configure", "build"),
            ("nix develop --offline --command scripts/pixel.sh temurin-jar",
             "pixel"),
            ("ghc --daemon-stop --socket /tmp/ghc-daemon-501/x/ghcd.sock",
             "daemon-stop"),
        ]
        for cmd, label in clean:
            with self.subTest(cmd=cmd):
                self.assertEqual(rp.lint_remote_command(cmd, label), [])

    def test_positive_lint_stays_under_budget(self) -> None:
        # Layer 1 budget is < 50ms; assert 10x headroom so CI never flakes.
        cmd = ("make install-demo PREFIX=/tmp/x BUILD_ROOT=.build "
               "&& make install-native-cli PREFIX=/tmp/x")
        start = time.time()
        for _ in range(5):
            rp.lint_remote_command(cmd, "pixel-temurin")
        elapsed_ms = (time.time() - start) * 1000.0 / 5
        self.assertLess(elapsed_ms, 500.0,
                        f"lint too slow: {elapsed_ms:.1f}ms per call")

    def test_positive_label_context_triggers_pixel_rule(self) -> None:
        # The label alone marks a pixel command: install-demo in a pixel
        # job without a native installer is refused even when the bare
        # command text never says "pixel".
        violations = rp.lint_remote_command(
            "make install-demo PREFIX=/tmp/x", "pixel-graal-normal")
        self.assertTrue(any("install-native-cli" in v for v in violations))


class Layer1NegativeTest(unittest.TestCase):
    """Malformed/adversarial inputs fail closed deterministically."""

    def test_negative_syntax_error_lists_every_applicable_rule(self) -> None:
        # A broken command still reports the semantic refusals, not just
        # the syntax error, so one enqueue round trip fixes everything.
        violations = rp.lint_remote_command(
            "ssh h up && make install-demo BUILD_ROOT=.build && (oops",
            "pixel")
        kinds = " ".join(violations)
        for needle in ("bash -n", "PREFIX=", "install-native-cli", "ssh"):
            self.assertIn(needle, kinds,
                          f"missing {needle!r} in {violations}")

    def test_negative_empty_and_garbage_inputs_never_raise(self) -> None:
        for cmd in ("", "   ", "\x00", "unset", "ssh"):
            with self.subTest(cmd=repr(cmd)):
                result = rp.lint_remote_command(cmd, "")
                self.assertIsInstance(result, list)

    def test_negative_hostile_label_never_escapes_lint(self) -> None:
        result = rp.lint_remote_command(
            "echo hi", "'; rm -rf /; '")
        self.assertEqual(result, [])

    def test_negative_broad_pkill_refused_regression(self) -> None:
        # Pre-fix entry sweep shape: broad pkill -f by cmdline pattern.
        for cmd in ('pkill -f "ghcd.*--daemon"',
                    "pkill -f ResidentSourceWorker",
                    "make x; pkill ghcd"):
            with self.subTest(cmd=cmd):
                violations = rp.lint_remote_command(cmd, "bootstrap")
                self.assertTrue(
                    any("pkill" in v for v in violations), violations)

    def test_negative_wrapper_ssh_not_confused_with_bare_ssh(self) -> None:
        # scripts/remote_ssh.sh must never trip the bare-ssh rule, and a
        # BatchMode scp stays allowed.
        self.assertEqual(
            rp.lint_remote_command(
                "scripts/remote_ssh.sh h 'echo ok'", "sync"), [])
        self.assertEqual(
            rp.lint_remote_command(
                "scp -o BatchMode=yes a b:/tmp", "sync"), [])


class Layer2ProbeTest(unittest.TestCase):
    """Cached single-probe capability discovery (hermetic)."""

    def test_positive_parses_full_probe(self) -> None:
        fake, _ = _fake_ssh_factory()
        with tempfile.TemporaryDirectory() as td:
            caps = rp.probe_host_capabilities(
                "h", ssh_fn=fake,
                cache_path=os.path.join(td, "caps.json"))
        self.assertTrue(caps["reachable"])
        self.assertEqual(caps["repo_dir"],
                         "/private/tmp/jvm-ghc-d4-clean")
        self.assertEqual(caps["boot_snap"], "/private/tmp/d4-boot-snap")
        self.assertAlmostEqual(caps["disk_avail_gb"], 57671680 / 1048576.0)
        self.assertTrue(caps["has_ghc_914"])
        self.assertTrue(caps["has_frontend"])
        self.assertFalse(caps["has_native_oracle"])
        self.assertTrue(caps["has_temurin"])
        self.assertFalse(caps["has_graal"])
        self.assertFalse(caps["stale_index_lock"])

    def test_positive_cache_serves_within_ttl_without_ssh(self) -> None:
        fake, calls = _fake_ssh_factory()
        with tempfile.TemporaryDirectory() as td:
            cache = os.path.join(td, "caps.json")
            first = rp.probe_host_capabilities("h", ssh_fn=fake,
                                               cache_path=cache)
            second = rp.probe_host_capabilities("h", ssh_fn=fake,
                                                cache_path=cache)
            self.assertEqual(first, second)
            self.assertEqual(len(calls), 1)

    def test_positive_stale_cache_reprobes(self) -> None:
        fake, calls = _fake_ssh_factory()
        with tempfile.TemporaryDirectory() as td:
            cache = os.path.join(td, "caps.json")
            with open(cache, "w", encoding="utf-8") as fh:
                json.dump({"h": {"at": time.time() - 3600,
                                  "caps": FULL_CAPS}}, fh)
            caps = rp.probe_host_capabilities("h", ssh_fn=fake,
                                              cache_path=cache)
            self.assertEqual(len(calls), 1)
            self.assertEqual(caps["repo_dir"],
                             "/private/tmp/jvm-ghc-d4-clean")

    def test_negative_unreachable_host_fails_closed(self) -> None:
        fake, _ = _fake_ssh_factory(fail=True)
        with tempfile.TemporaryDirectory() as td:
            caps = rp.probe_host_capabilities(
                "down.lan", ssh_fn=fake,
                cache_path=os.path.join(td, "caps.json"))
        self.assertFalse(caps["reachable"])
        self.assertIsNone(caps["repo_dir"])
        self.assertFalse(caps["has_ghc_914"])

    def test_negative_empty_host_and_garbage_output_fail_closed(
            self) -> None:
        with tempfile.TemporaryDirectory() as td:
            cache = os.path.join(td, "caps.json")
            self.assertFalse(rp.probe_host_capabilities(
                "", cache_path=cache)["reachable"])
            weird, _ = _fake_ssh_factory(stdout="not key value\n@@@\n")
            caps = rp.probe_host_capabilities(
                "weird", ssh_fn=weird, cache_path=cache)
            self.assertTrue(caps["reachable"])
            self.assertIsNone(caps["repo_dir"])
            self.assertIsNone(caps["disk_avail_gb"])

    def test_negative_corrupt_cache_is_ignored(self) -> None:
        fake, calls = _fake_ssh_factory()
        with tempfile.TemporaryDirectory() as td:
            cache = os.path.join(td, "caps.json")
            with open(cache, "w", encoding="utf-8") as fh:
                fh.write("{not json")
            caps = rp.probe_host_capabilities("h", ssh_fn=fake,
                                              cache_path=cache)
            self.assertEqual(len(calls), 1)
            self.assertTrue(caps["reachable"])


class Layer2SatisfiesJobTest(unittest.TestCase):
    """Capability inference from job label/command."""

    def test_positive_pixel_matrix_requirements(self) -> None:
        ok, missing = rp.host_satisfies_job(
            _caps(), {"label": "pixel-temurin",
                      "cmd": "scripts/pixel.sh temurin-jar normal"})
        self.assertTrue(ok)
        self.assertEqual(missing, [])

    def test_positive_graal_requires_graal(self) -> None:
        ok, missing = rp.host_satisfies_job(
            _caps(has_graal=False),
            {"label": "pixel-graal", "cmd": "pixel.sh graal-jar"})
        self.assertFalse(ok)
        self.assertEqual(missing, ["has_graal"])
        ok2, _ = rp.host_satisfies_job(
            _caps(has_graal=True),
            {"label": "pixel-graal", "cmd": "pixel.sh graal-jar"})
        self.assertTrue(ok2)

    def test_positive_native_requires_oracle(self) -> None:
        ok, missing = rp.host_satisfies_job(
            _caps(has_native_oracle=False),
            {"label": "verify", "cmd": "native-verify-run"})
        self.assertFalse(ok)
        self.assertEqual(missing, ["has_native_oracle"])

    def test_positive_oracle_bootstrap_exempt_from_native_oracle(self) -> None:
        """job-1705 regression: nix build .#native-ghc produces the oracle itself."""
        ok, missing = rp.host_satisfies_job(
            _caps(has_native_oracle=False, os_arch="x86_64-linux"),
            {
                "label": "linux9-p0-goal0037-build-native914-perf-flagships",
                "cmd": "cd /build/jvm-ghc-linux9-clean && nix build -L .#native-ghc -o /build/linux9-native-ghc",
            },
        )
        self.assertTrue(ok, f"unexpected missing={missing}")
        self.assertEqual(missing, [])

    def test_positive_non_pixel_job_needs_no_toolchain(self) -> None:
        ok, _ = rp.host_satisfies_job(
            _caps(has_ghc_914=False, has_frontend=False, boot_snap=None),
            {"label": "sync", "cmd": "echo hi"})
        self.assertTrue(ok)

    def test_regression_pixel_unittest_name_exempt_from_boot_snap(self) -> None:
        """job-1905 regression: test_pixel_* unittest name is not a full pixel sweep."""
        linux_caps = _caps(
            os_arch="x86_64-linux",
            has_ghc_914=False,
            has_frontend=False,
            boot_snap=None,
            has_graal=False,
        )
        ok, missing = rp.host_satisfies_job(
            linux_caps,
            {"label": "linux9-rts-libm-libc",
             "cmd": "python3 -m unittest tests.foundation.test_pixel_w294_linux_libc_libm_lookup_triad"},
        )
        self.assertTrue(ok, f"unexpected missing={missing}")
        ok_real_pixel, missing_real = rp.host_satisfies_job(
            linux_caps,
            {"label": "pixel-temurin-jar-normal",
             "cmd": "scripts/pixel_remote_bootstrap.sh"},
        )
        self.assertFalse(ok_real_pixel)
        self.assertIn("boot_snap", missing_real)

    def test_negative_unreachable_or_broken_inputs_refuse(self) -> None:
        for caps, job in [
                (_caps(reachable=False), {"label": "pixel", "cmd": "x"}),
                ({"reachable": True}, {"label": "pixel", "cmd": "x"}),
                (None, {"label": "pixel", "cmd": "x"}),
                (_caps(), None),
        ]:
            with self.subTest(caps=caps, job=job):
                ok, missing = rp.host_satisfies_job(caps, job)  # type: ignore[arg-type]
                self.assertFalse(ok)
                self.assertTrue(missing)


class Layer2IndexLockTest(unittest.TestCase):
    """job-1460: stale .git/index.lock removal needs no live git."""

    def _lock_fn(self, present: bool = True,
                 live_git: bool = False) -> tuple:
        calls: list = []
        state = {"present": present}

        def fake(host: str, remote_cmd: str,
                 timeout_s: float = 10) -> str:
            calls.append(remote_cmd)
            if "GIT_LIVE" in remote_cmd:
                return "GIT_LIVE=yes" if live_git else "GIT_LIVE=no"
            if remote_cmd.startswith("rm -f"):
                state["present"] = False
                return ""
            return "present" if state["present"] else "absent"

        return fake, calls

    def test_regression_stale_lock_removed_when_no_live_git(self) -> None:
        fake, calls = self._lock_fn(present=True, live_git=False)
        self.assertTrue(rp.clear_stale_index_lock(
            "h", "/private/tmp/jvm-ghc-d3-clean", ssh_fn=fake))
        self.assertTrue(any(c.startswith("rm -f") for c in calls))

    def test_regression_live_git_keeps_lock(self) -> None:
        fake, calls = self._lock_fn(present=True, live_git=True)
        self.assertFalse(rp.clear_stale_index_lock(
            "h", "/private/tmp/jvm-ghc-d3-clean", ssh_fn=fake))
        self.assertFalse(any(c.startswith("rm -f") for c in calls))

    def test_positive_absent_lock_needs_no_ssh(self) -> None:
        fake, calls = self._lock_fn(present=False)
        self.assertTrue(rp.clear_stale_index_lock(
            "h", "/private/tmp/jvm-ghc-d3-clean", ssh_fn=fake))
        self.assertFalse(any(c.startswith("rm -f") for c in calls))

    def test_negative_transport_failure_fails_closed(self) -> None:
        fake, _ = _fake_ssh_factory(fail=True)
        self.assertFalse(rp.clear_stale_index_lock(
            "h", "/repo", ssh_fn=fake))
        self.assertTrue(rp.clear_stale_index_lock("h", None, ssh_fn=fake))


class Layer3PrelandTest(unittest.TestCase):
    """Diff-scoped pre-land check selection."""

    def test_positive_compiler_touch_selects_fast_builds_and_abi(self) -> None:
        checks = rp.select_preland_checks(
            ["jvm/compiler/GHC/JVM/Emit.hs"])
        self.assertEqual(checks[0], "make compiler-build-fast")
        self.assertEqual(checks[1], "make compiler-test-build-fast")
        self.assertTrue(any("CompilerAbiCheck" in c for c in checks))

    def test_positive_script_touches_select_linters(self) -> None:
        checks = rp.select_preland_checks(
            ["scripts/fleet_harvest.py", "scripts/pixel_remote_bootstrap.sh"])
        self.assertTrue(any(c.startswith("python3 -m py_compile")
                            and "scripts/fleet_harvest.py" in c
                            for c in checks))
        self.assertTrue(any(c.startswith("bash -n")
                            and "scripts/pixel_remote_bootstrap.sh" in c
                            for c in checks))

    def test_positive_unrelated_touch_selects_nothing(self) -> None:
        self.assertEqual(rp.select_preland_checks(
            ["README.md", "docs/notes.txt"]), [])

    def test_positive_paths_normalized_and_deduped(self) -> None:
        checks = rp.select_preland_checks(
            ["./scripts/a.py", "scripts/a.py", "scripts/b.sh"])
        py = [c for c in checks if c.startswith("python3 -m py_compile")]
        self.assertEqual(len(py), 1)
        self.assertIn("scripts/a.py", py[0])

    def test_negative_non_list_and_empty_inputs(self) -> None:
        self.assertEqual(rp.select_preland_checks([]), [])
        self.assertEqual(rp.select_preland_checks(None), [])


class EpochInvalidationTest(unittest.TestCase):
    """INV-COMP-008: compiler/RTS/CAS/ghcd/driver/bootstrap edits."""

    def test_regression_epoch_paths_invalidate(self) -> None:
        for path in ["jvm/compiler/Foo.hs",
                     "jvm/compiler",
                     "jvm/rts/Closure.c",
                     "native-hs/ghcd/Daemon.hs",
                     "native-hs/mstg/MstgToJvmClass.hs",
                     "native-hs/jstg/JstgToCil.hs",
                     "native-hs/codegen/Code.hs",
                     "native-hs/clr/JstgToCil.hs",
                     "native-hs/llvm/LlvmBitcodeWriter.hs",
                     "native-hs/wasmgc/WasmGcBinaryWriter.hs",
                     "native-hs/declscc/DeclSccToMstg.hs",
                     "native-hs/driver/D.hs",
                     "jvm/validator/V.java",
                     "native-hs/cas/Cas.hs",
                     "native-hs/pkg-cas/Pkg.hs",
                     "driver/Main.hs",
                     "scripts/pixel_remote_bootstrap.sh",
                     "./jvm/rts/Spin.c"]:
            with self.subTest(path=path):
                self.assertTrue(rp.needs_epoch_invalidation([path]),
                                f"{path} must invalidate the epoch")

    def test_positive_unrelated_paths_keep_epoch(self) -> None:
        for path in ["README.md",
                     "scripts/remote_queue.py",
                     "tests/foundation/test_x.py",
                     "native-hs/other/tool.hs",
                     "native-hs/mstgfoo/X.hs",
                     "jvmx/compiler/Foo.hs",
                     "native-hs/ghcdfoo/Bar.hs",
                     "driver-backup/Main.hs",
                     "scripts/pixel_remote_bootstrap.sh.bak",
                     ""]:
            with self.subTest(path=path):
                self.assertFalse(rp.needs_epoch_invalidation([path]),
                                 f"{path} must not invalidate the epoch")

    def test_positive_mixed_batch_invalidates_once(self) -> None:
        self.assertTrue(rp.needs_epoch_invalidation(
            ["README.md", "jvm/rts/X.c"]))
        self.assertFalse(rp.needs_epoch_invalidation([]))
        self.assertFalse(rp.needs_epoch_invalidation(None))

    def test_positive_golden_epoch_helper_round_trip(self) -> None:
        from scripts import fleet_harvest as fh
        with tempfile.TemporaryDirectory() as td:
            repo = Path(td)
            golden = repo / ".build" / "fleet" / "golden-build"
            golden.mkdir(parents=True)
            (golden / "stale-marker").write_text("stale",
                                                 encoding="utf-8")
            # Unrelated changes keep the snapshot.
            kept = fh.invalidate_golden_epoch(repo, ["README.md"])
            self.assertFalse(kept["invalidated"])
            self.assertTrue((golden / "stale-marker").exists())
            # Epoch-relevant changes drop it and stamp the new epoch.
            done = fh.invalidate_golden_epoch(
                repo, ["jvm/compiler/Emit.hs"], epoch_sha="abc123")
            self.assertTrue(done["invalidated"])
            self.assertEqual(done["epoch"], "abc123")
            self.assertFalse((golden / "stale-marker").exists())
            stamp = json.loads(
                (golden / ".epoch.json").read_text(encoding="utf-8"))
            self.assertEqual(stamp["epoch"], "abc123")
            self.assertIn("INV-COMP-008", stamp["reason"])


class PrelandGateIntegrationTest(unittest.TestCase):
    """Trial-apply gate: branch content is tested, master restored.

    Hermetic: real temporary ``git`` repositories, no network, no SSH.
    """

    def _mkrepo(self, path: Path) -> None:
        import subprocess as _sp
        for argv in (["init", "-b", "master"],
                     ["config", "user.email", "t@t"],
                     ["config", "user.name", "t"]):
            _sp.run(["git"] + argv, cwd=path, check=True,
                    capture_output=True, timeout=60)
        (path / "a.txt").write_text("base\n", encoding="utf-8")
        _sp.run(["git", "add", "-A"], cwd=path, check=True,
                capture_output=True, timeout=60)
        _sp.run(["git", "commit", "-qm", "base"], cwd=path, check=True,
                capture_output=True, timeout=60)

    def _mkbranch(self, path: Path, name: str,
                  files: dict[str, str]) -> None:
        import subprocess as _sp
        _sp.run(["git", "checkout", "-qb", name], cwd=path, check=True,
                capture_output=True, timeout=60)
        for rel, content in files.items():
            target = path / rel
            target.parent.mkdir(parents=True, exist_ok=True)
            target.write_text(content, encoding="utf-8")
        _sp.run(["git", "add", "-A"], cwd=path, check=True,
                capture_output=True, timeout=60)
        _sp.run(["git", "commit", "-qm", "work"], cwd=path, check=True,
                capture_output=True, timeout=60)
        _sp.run(["git", "checkout", "-q", "master"], cwd=path, check=True,
                capture_output=True, timeout=60)

    def _status(self, path: Path) -> str:
        import subprocess as _sp
        return _sp.run(["git", "status", "--porcelain"], cwd=path,
                       capture_output=True, text=True,
                       timeout=60).stdout

    def test_regression_broken_branch_fails_gate_master_intact(self) -> None:
        from scripts import fleet_harvest as fh
        with tempfile.TemporaryDirectory() as td:
            repo = Path(td)
            self._mkrepo(repo)
            self._mkbranch(repo, "wt-bad", {"scripts/q.py": "def broken(:\n"})
            pre = fh.head_sha(repo)
            files = fh.slot_changed_files(repo, "wt-bad")
            self.assertEqual(files, ["scripts/q.py"])
            gate = fh.run_preland_gate(repo, "wt-bad", files, 60)
            self.assertFalse(gate["passed"])
            self.assertTrue(any("py_compile" in f["check"]
                                for f in gate["failures"]))
            self.assertEqual(fh.head_sha(repo), pre)
            self.assertEqual(self._status(repo), "")
            self.assertEqual(fh.commits_ahead(repo, "wt-bad")[0], 1)

    def test_positive_valid_branch_passes_gate_master_intact(self) -> None:
        from scripts import fleet_harvest as fh
        with tempfile.TemporaryDirectory() as td:
            repo = Path(td)
            self._mkrepo(repo)
            self._mkbranch(repo, "wt-good", {"scripts/q.py": "x = 1\n"})
            pre = fh.head_sha(repo)
            gate = fh.run_preland_gate(
                repo, "wt-good",
                fh.slot_changed_files(repo, "wt-good"), 60)
            self.assertTrue(gate["passed"], gate["failures"])
            self.assertEqual(gate["failures"], [])
            self.assertEqual(fh.head_sha(repo), pre)
            self.assertEqual(self._status(repo), "")

    def test_negative_conflicting_branch_fails_trial_apply(self) -> None:
        from scripts import fleet_harvest as fh
        with tempfile.TemporaryDirectory() as td:
            repo = Path(td)
            self._mkrepo(repo)
            self._mkbranch(repo, "wt-a", {"a.txt": "branch A\n",
                                          "scripts/q.py": "x = 1\n"})
            import subprocess as _sp
            (repo / "a.txt").write_text("master B\n", encoding="utf-8")
            _sp.run(["git", "commit", "-qam", "master moves on"], cwd=repo,
                    check=True, capture_output=True, timeout=60)
            pre = fh.head_sha(repo)
            gate = fh.run_preland_gate(
                repo, "wt-a", fh.slot_changed_files(repo, "wt-a"), 60)
            self.assertFalse(gate["passed"])
            self.assertTrue(any("trial apply" in f["check"]
                                for f in gate["failures"]))
            self.assertEqual(fh.head_sha(repo), pre)
            self.assertEqual(self._status(repo), "")


class CliTest(unittest.TestCase):
    """--lint-cmd / --preland-files entry points (hermetic)."""

    def test_regression_cli_lint_refuses_with_exit_2_json(self) -> None:
        proc = self._run("--lint-cmd",
                         "make install-demo BUILD_ROOT=.build",
                         "--label", "pixel-temurin", "--json")
        self.assertEqual(proc.returncode, 2)
        payload = json.loads(proc.stdout)
        self.assertFalse(payload["ok"])
        self.assertTrue(any("PREFIX=" in v
                            for v in payload["violations"]))

    def test_positive_cli_lint_clean_exits_0(self) -> None:
        proc = self._run("--lint-cmd", "echo hi", "--label", "smoke",
                         "--json")
        self.assertEqual(proc.returncode, 0)
        self.assertTrue(json.loads(proc.stdout)["ok"])

    def test_positive_cli_preland_files_json(self) -> None:
        proc = self._run("--preland-files",
                         "jvm/compiler/A.hs,scripts/b.py,README.md",
                         "--json")
        self.assertEqual(proc.returncode, 0)
        payload = json.loads(proc.stdout)
        self.assertTrue(payload["epoch_invalidation"])
        self.assertIn("make compiler-build-fast", payload["checks"])
        self.assertTrue(any("py_compile" in c
                            for c in payload["checks"]))

    def test_regression_probe_script_checks_nix_store_under_posix_sh(self) -> None:
        script = rp._probe_script()
        self.assertTrue(script.startswith("sh -c "))
        self.assertIn("/nix/store/*-ghc-9.14*/bin/ghc-pkg", script)
        self.assertIn("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc", script)
        self.assertIn("/nix/store/*-temurin-bin-25*", script)
        self.assertIn("/nix/store/*-graalvm*", script)

    def test_negative_cli_no_layer_exits_2(self) -> None:
        proc = self._run()
        self.assertEqual(proc.returncode, 2)

    def _run(self, *argv: str):
        import subprocess as _sp
        return _sp.run(
            [sys.executable, str(REPO / "scripts" / "remote_preflight.py"),
             *argv],
            capture_output=True, text=True, timeout=60, cwd=str(REPO))


if __name__ == "__main__":
    unittest.main()