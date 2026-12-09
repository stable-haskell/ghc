# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: pixel ghcd boot speedup (P0 slice).

Slice A (fallback boot-archive reuse): fallback compiles used to
silently re-read/re-compile every boot JSTG document when the install
tree shipped no usable precompiled boot archive. The driver lanes now
report *why* reuse did not fire (``inspect_boot_archive`` /
``inspect_checkout_boot_archive``) and ``GHC_JVM_TEST_REQUIRE_BOOT_ARCHIVE``
opts managed runs into fail-closed discipline (refuse instead of the
silent full-compile fallback); the native lane mirrors it in
``SourceToJar.attemptBootArchiveReuse`` (Note [Required bound boot
archive]).

Slice B (resident daemon wiring): the installed native compiler
already self-routes through its persistent daemon when the operator
opts in; this slice adds the pixel-path lifecycle --
``scripts/ghc_daemon_lifecycle.py`` (per-run socket/state dir under
caller temp, bounded readiness, graceful shutdown, deterministic cold
fallback), ``run_upstream_runtests`` auto-management around the
driver run, and adapter-side daemon env validation plus a bounded
readiness probe with cold fallback.

Triad map (INV-QUAL-007):

* regression: the legacy silent fallback is preserved by default
  (``boot_archive_for_link`` still returns None, never raises, and
  the full compile owns the docs), while the require-gate refuses
  exactly the previously-silent cases; the pre-fix fallback shape is
  witnessed in history (content search, never a hash, so the check
  survives cherry-picks);
* positive (+): valid archives bind; daemon lifecycle starts clean,
  stays sandbox-compatible (socket/state under caller TMPDIR, length
  bounded), routes the identical compile command (pass-through
  parity), and shuts down removing every owned artifact across
  multiple sequential uses;
* negative (-): corrupt/mismatched/malformed archives, stale or
  invalid sockets, invalid daemon env, and unreadable checkouts fail
  closed deterministically -- a refusal or a cold fallback, never a
  hang, never altered artifacts, never an exception leaking out of a
  pure helper.

No real toolchain, JDK, GHC, or committed report is touched: archive
fixtures are synthetic temp trees and the daemon is a stub binary
speaking the ``--daemon-serve``/``--daemon-status``/``--daemon-stop``
surface. Full compile-and-run stdout parity of the real lanes is
covered by ``ResidentSourceWorkerCheck`` (warm == cold) and the live
pixel runs, not here.
"""
from __future__ import annotations

import hashlib
import importlib.util
import io
import json
import os
import stat
import subprocess
import sys
import tempfile
import time
import unittest
from contextlib import redirect_stderr
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lifecycle = _load("ghc_daemon_lifecycle")
adapter = _load("ghc_testsuite_compiler_adapter")
ghc_jvm = _load("ghc_jvm")

# The runner module is imported lazily: it is only needed for the
# lifecycle-management tests, and its import must never break the
# archive-gate tests above.
_runner = None


def _runner_mod():
    global _runner
    if _runner is None:
        _runner = _load("run_upstream_runtests")
    return _runner


STUB_COMPILER = """\
#!/usr/bin/env python3
import os, signal, sys, time
def main():
    args = sys.argv[1:]
    sock = None
    if "--socket" in args:
        sock = args[args.index("--socket") + 1]
    if sock is None:
        # Like the real binary, fall back to the env-resolved socket.
        sock = os.environ.get("GHC_DAEMON_SOCKET") or os.environ.get(
            "GHC_JVM_DAEMON_SOCKET")
    if "--daemon-serve" in args:
        if not sock:
            print("need --socket", file=sys.stderr)
            return 2
        with open(sock, "w") as fh:
            fh.write(str(os.getpid()))
        signal.signal(signal.SIGTERM, lambda *a: sys.exit(0))
        while True:
            time.sleep(1)
    elif "--daemon-status" in args:
        try:
            with open(sock or "") as fh:
                pid = int(fh.read().strip())
            os.kill(pid, 0)
        except Exception:
            print("daemon is not running", file=sys.stderr)
            return 1
        print('{"ok": true, "served": 0}')
        return 0
    elif "--daemon-stop" in args:
        try:
            with open(sock or "") as fh:
                pid = int(fh.read().strip())
            os.kill(pid, signal.SIGTERM)
        except Exception:
            pass
        try:
            os.unlink(sock or "")
        except OSError:
            pass
        return 0
    print("stub: refusing argv %r" % (args,), file=sys.stderr)
    return 2
if __name__ == "__main__":
    raise SystemExit(main())
"""


def _write_stub(directory: Path, name: str = "stub-compiler") -> Path:
    path = directory / name
    path.write_text(STUB_COMPILER, encoding="utf-8")
    path.chmod(path.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    return path


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _make_install(tmp: Path, *, with_archive: bool = True,
                  tamper: str | None = None) -> dict:
    """Synthetic install tree; returns the ``tools`` dict for ghc_jvm.

    ``tamper`` is one of None, ``"jar"``, ``"sha"``, ``"manifest"``,
    ``"index"``, ``"producer"``, ``"manifest-shape"`` (a valid-JSON
    non-object manifest, which the old code would choke on with
    ``AttributeError``).
    """
    share = tmp / "share" / "ghc-jvm"
    libexec = tmp / "libexec" / "ghc-jvm" / "jvm"
    share.mkdir(parents=True, exist_ok=True)
    libexec.mkdir(parents=True, exist_ok=True)
    index_docs = [{"path": "docs/Boot%03d.jstg.json" % n,
                   "sha256": _sha(b"doc-%d" % n)} for n in range(7)]
    index = {"schema": 1, "profile": {"ghc_version": "9.14"},
             "docs": index_docs}
    (share / "bootlib.index.json").write_text(json.dumps(index), encoding="utf-8")
    compiler_jar = libexec / "ghc-jvm-compiler.jar"
    rts_jar = libexec / "ghc-jvm-rts.jar"
    bcprov_jar = tmp / "bcprov.jar"
    compiler_jar.write_bytes(b"compiler")
    rts_jar.write_bytes(b"rts")
    bcprov_jar.write_bytes(b"bcprov")
    tools = {"bootlib_index": share / "bootlib.index.json",
             "compiler_jar": compiler_jar, "rts_jar": rts_jar,
             "bcprov_jar": bcprov_jar}
    if with_archive:
        jar = share / "boot-archive.jar"
        jar.write_bytes(b"fake-boot-archive")
        jar_sha = _sha(jar.read_bytes())
        (share / "boot-archive.jar.sha256").write_text(jar_sha + "\n", encoding="utf-8")
        manifest = {
            "manifest": "boot-archive-manifest/2",
            "archive": {"sha256": jar_sha},
            "index": {"sha256": _sha((share / "bootlib.index.json").read_bytes())},
            "producer_inputs": [
                {"name": "compiler.jar", "sha256": _sha(b"compiler")},
                {"name": "rts.jar", "sha256": _sha(b"rts")},
                {"name": "bcprov.jar", "sha256": _sha(b"bcprov")},
            ],
        }
        (share / "boot-archive-manifest.json").write_text(
            json.dumps(manifest), encoding="utf-8")
    if tamper == "jar":
        (share / "boot-archive.jar").write_bytes(b"tampered-bytes")
    elif tamper == "sha":
        (share / "boot-archive.jar.sha256").write_text("0" * 64 + "\n", encoding="utf-8")
    elif tamper == "manifest":
        (share / "boot-archive-manifest.json").write_text("{broken", encoding="utf-8")
    elif tamper == "manifest-shape":
        (share / "boot-archive-manifest.json").write_text("[1, 2]", encoding="utf-8")
    elif tamper == "index":
        (share / "bootlib.index.json").write_text(
            json.dumps({"schema": 1, "profile": {}, "docs": []}), encoding="utf-8")
    elif tamper == "producer":
        (libexec / "ghc-jvm-rts.jar").write_bytes(b"rebuilt-rts")
    elif tamper == "drop-manifest":
        (share / "boot-archive-manifest.json").unlink()
    return tools


def _installed_target(compiler: Path) -> object:
    return adapter.InstalledTarget(
        compiler=compiler, prefix=compiler.parent.parent,
        java_home=Path("/nonexistent-jdk"),
        ghc_version="9.14", compiler_sha256="0" * 64,
        index_sha256="0" * 64, java_version="25.0.0")


def _native_target(compiler: Path) -> object:
    return adapter.NativeTarget(
        compiler=compiler, prefix=compiler.parent.parent,
        ghc_version="9.14", compiler_sha256="0" * 64,
        harness_variant="ghc-ng-ncg", backend="ncg",
        platform="aarch64-darwin", os_name="darwin", arch="aarch64",
        wordsize="64", libdir="/nonexistent-libdir")


class RegressionFallbackGateTest(unittest.TestCase):
    """Pre-fix fallback stays byte-identical by default; the gate refuses."""

    def test_legacy_silent_fallback_preserved_by_default(self):
        with tempfile.TemporaryDirectory() as tmpd:
            tmp = Path(tmpd)
            # No archive at all: the pre-fix code path silently fell
            # back to the full compile; the default must keep doing so
            # (None verdict, no exception, legacy fallback intact).
            tools = _make_install(tmp, with_archive=False)
            self.assertIsNone(ghc_jvm.boot_archive_for_link(tools))
            archive, reason = ghc_jvm.inspect_boot_archive(tools)
            self.assertIsNone(archive)
            self.assertIn("absent", reason)
            # ... and the require-gate stays off unless opted in.
            self.assertFalse(ghc_jvm.require_boot_archive({}))

    def test_require_gate_refuses_previously_silent_cases(self):
        with tempfile.TemporaryDirectory() as tmpd:
            tmp = Path(tmpd)
            for case_name in ("jar", "sha", "manifest", "index",
                              "producer", "drop-manifest", "absent"):
                with self.subTest(tamper=case_name):
                    # Fresh tree per case: tamper states must not leak
                    # across cases (e.g. a rebuilt producer jar).
                    case = tmp / ("case-%s" % case_name)
                    case.mkdir()
                    if case_name == "absent":
                        tools = _make_install(case, with_archive=False)
                    else:
                        tools = _make_install(case, tamper=case_name)
                    archive, reason = ghc_jvm.inspect_boot_archive(tools)
                    self.assertIsNone(archive, case_name)
                    self.assertTrue(reason, case_name)
                    env = {ghc_jvm.REQUIRE_BOOT_ARCHIVE_ENV: "1"}
                    self.assertTrue(ghc_jvm.require_boot_archive(env))

    def test_require_gate_truthy_spellings_mirror_native_lane(self):
        for raw, want in (("1", True), (" true ", True), ("YES", True),
                          ("On", True), ("", False), ("0", False),
                          ("no", False), ("2", False)):
            with self.subTest(raw=raw):
                self.assertEqual(
                    ghc_jvm.require_boot_archive(
                        {ghc_jvm.REQUIRE_BOOT_ARCHIVE_ENV: raw}), want)

    def test_prefold_fallback_shape_in_history(self):
        # The silent ordinary-compile fallback predates this slice (the
        # bug being fixed): witness it by content search, never by
        # hash, so the check survives cherry-picks. Skipped when git
        # history is unavailable.
        try:
            proc = subprocess.run(
                ["git", "log", "--oneline", "-S", "BootReuseAbsent",
                 "--", "native-hs/driver/SourceToJar.hs"],
                capture_output=True, text=True, timeout=60, check=False,
                cwd=str(REPO))
        except (OSError, subprocess.SubprocessError):
            self.skipTest("git history unavailable")
        if proc.returncode != 0:
            self.skipTest("git log unavailable: %s" % (proc.stderr.strip(),))
        self.assertTrue(proc.stdout.strip(),
                        "expected pre-fix BootReuseAbsent fallback history")


class PositiveArchiveAndDaemonTest(unittest.TestCase):
    """Valid archives bind; the daemon lifecycle is clean end to end."""

    def test_valid_archive_binds_with_empty_reason(self):
        with tempfile.TemporaryDirectory() as tmpd:
            tools = _make_install(Path(tmpd))
            archive, reason = ghc_jvm.inspect_boot_archive(tools)
            self.assertEqual(reason, "")
            self.assertEqual(archive, tools["bootlib_index"].parent / "boot-archive.jar")
            self.assertEqual(ghc_jvm.boot_archive_for_link(tools), archive)

    def test_lifecycle_start_status_stop_cleanup(self):
        with tempfile.TemporaryDirectory() as tmpd:
            tmp = Path(tmpd)
            stub = _write_stub(tmp)
            daemon = lifecycle.ManagedDaemon(
                str(stub), {"GHC_JVM_USE_DAEMON": "1"},
                tmpdir=str(tmp), start_timeout_s=20.0, stop_timeout_s=10.0)
            try:
                sock = daemon.start()
            except lifecycle.DaemonUnavailable as exc:
                self.fail("stub daemon failed to start: %s" % (exc,))
            try:
                # Sandbox-compatible: socket/state live under caller
                # temp, with a bounded path.
                self.assertTrue(sock.startswith(str(tmp)),
                                "socket %r not under caller temp %r" % (sock, tmp))
                self.assertLessEqual(len(sock.encode("utf-8")),
                                     lifecycle.MAX_SOCKET_PATH_BYTES)
                self.assertTrue(Path(sock).is_file())
                self.assertTrue(lifecycle.probe_daemon([str(stub)], daemon._child_env()))
                # Sequential reuses share the run (second start is a no-op).
                self.assertEqual(daemon.start(), sock)
            finally:
                daemon.stop()
            self.assertFalse(Path(sock).exists())
            self.assertFalse(daemon.state_dir is not None
                             and daemon.state_dir.exists())
            serve = daemon._serve_proc
            if serve is not None:
                self.assertIsNotNone(serve.poll())

    def test_adapter_passes_through_healthy_daemon_command(self):
        # Parity by construction: a healthy daemon returns the env
        # object unchanged, so the exact same compile command runs
        # cold or resident (byte-identical argv, flags, and goldens).
        with tempfile.TemporaryDirectory() as tmpd:
            tmp = Path(tmpd)
            stub = _write_stub(tmp)
            serve = subprocess.Popen(
                [str(stub), "--daemon-serve", "--socket", str(tmp / "d.sock")],
                stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL, start_new_session=True)
            try:
                target = _installed_target(stub)
                clean = {"PATH": "/bin:/usr/bin", "GHC_JVM_USE_DAEMON": "1",
                         "GHC_DAEMON_SOCKET": str(tmp / "d.sock")}
                # Bounded readiness wait: the serve child needs a
                # process spawn before its pid file answers status;
                # probing immediately races it (flaky
                # pass-through). Mirrors the lifecycle's own
                # readiness discipline, never unbounded.
                deadline = time.monotonic() + 20.0
                while not lifecycle.probe_daemon([str(stub)], clean):
                    if time.monotonic() >= deadline:
                        self.fail("stub daemon never answered status")
                    time.sleep(0.1)
                with redirect_stderr(io.StringIO()) as err:
                    routed = adapter.maybe_route_via_daemon(
                        clean, [str(stub)], target)
                self.assertIs(routed, clean)
                self.assertEqual(err.getvalue(), "")
            finally:
                serve.terminate()
                try:
                    serve.wait(timeout=10)
                except subprocess.SubprocessError:
                    serve.kill()

    def test_adapter_leaves_native_routes_untouched(self):
        # Stock GHC has no daemon client: never probe, never strip,
        # even with daemon env set (uses an unusable prefix to prove
        # no subprocess is spawned).
        target = _native_target(Path("/nonexistent-compiler"))
        clean = {"GHC_USE_DAEMON": "1"}
        with redirect_stderr(io.StringIO()) as err:
            routed = adapter.maybe_route_via_daemon(
                clean, ["/nonexistent-probe"], target)
        self.assertIs(routed, clean)
        self.assertEqual(err.getvalue(), "")

    def test_runner_manages_per_run_daemon(self):
        runner = _runner_mod()
        with tempfile.TemporaryDirectory() as tmpd:
            tmp = Path(tmpd)
            stub = _write_stub(tmp)
            args = type("Args", (), {})()
            args.target = "temurin-jar"
            args.hc = str(stub)
            env = {"PATH": "/bin:/usr/bin", "GHC_JVM_USE_DAEMON": "1",
                   "TMPDIR": str(tmp)}
            daemon, managed = runner.maybe_start_managed_daemon(args, dict(env))
            self.assertIsNotNone(daemon)
            try:
                self.assertTrue(managed["GHC_DAEMON_SOCKET"].startswith(str(tmp)))
                self.assertNotIn("GHC_JVM_DAEMON_SOCKET", managed)
                self.assertTrue(Path(managed["GHC_DAEMON_SOCKET"]).exists())
            finally:
                daemon.stop()
            self.assertFalse(Path(managed["GHC_DAEMON_SOCKET"]).exists())

    def test_runner_leaves_disabled_and_native_runs_alone(self):
        runner = _runner_mod()
        args = type("Args", (), {})()
        args.target = "temurin-jar"
        args.hc = "/nonexistent"
        daemon, env = runner.maybe_start_managed_daemon(args, {"PATH": "/x"})
        self.assertIsNone(daemon)
        args.target = "ghc-ng-ncg"
        daemon, env = runner.maybe_start_managed_daemon(
            args, {"PATH": "/x", "GHC_JVM_USE_DAEMON": "1"})
        self.assertIsNone(daemon)


class NegativeFailClosedTest(unittest.TestCase):
    """Corrupt, stale, and invalid inputs refuse or fall back cold."""

    def test_malformed_manifest_never_raises(self):
        # A valid-JSON non-object manifest used to escape the old
        # except clause as AttributeError; it must fail closed with a
        # reason, like every other binding failure.
        with tempfile.TemporaryDirectory() as tmpd:
            tools = _make_install(Path(tmpd), tamper="manifest-shape")
            archive, reason = ghc_jvm.inspect_boot_archive(tools)
            self.assertIsNone(archive)
            self.assertIn("malformed", reason)

    def test_stale_socket_fails_bounded_readiness(self):
        # A socket file with no live listener never hangs the
        # readiness wait: it expires on the bound and raises.
        with tempfile.TemporaryDirectory() as tmpd:
            tmp = Path(tmpd)
            stub = _write_stub(tmp)
            dead = tmp / "dead.sock"
            dead.write_text("not-a-pid", encoding="utf-8")
            daemon = lifecycle.ManagedDaemon(
                str(stub),
                {"GHC_JVM_USE_DAEMON": "1",
                 "GHC_DAEMON_SOCKET": str(dead)},
                start_timeout_s=3.0)
            started = time.monotonic()
            with self.assertRaises(lifecycle.DaemonUnavailable):
                daemon.start()
            self.assertLess(time.monotonic() - started, 60.0)
            daemon.stop()

    def test_unservable_compiler_fails_fast(self):
        with tempfile.TemporaryDirectory() as tmpd:
            daemon = lifecycle.ManagedDaemon(
                "/bin/false", {"GHC_JVM_USE_DAEMON": "1"},
                tmpdir=tmpd, start_timeout_s=3.0, stop_timeout_s=5.0)
            with self.assertRaises(lifecycle.DaemonUnavailable):
                daemon.start()
            daemon.stop()

    def test_adapter_rejects_invalid_socket_fail_closed(self):
        target = _installed_target(Path("/bin/stub"))
        with self.assertRaises(adapter.AdapterError):
            adapter.maybe_route_via_daemon(
                {"GHC_JVM_USE_DAEMON": "1", "GHC_DAEMON_SOCKET": "relative.sock"},
                ["/bin/stub"], target)

    def test_adapter_falls_back_cold_when_daemon_dead(self):
        # Deterministic cold fallback: QUIET (upstream compares the
        # adapter stderr byte-for-byte against goldens, so nothing may
        # be written there; the opt-in diag log / verbose gate carries
        # the record instead), daemon keys stripped, every other env
        # entry preserved, command unchanged.
        target = _installed_target(Path("/bin/stub"))
        clean = {"PATH": "/bin:/usr/bin", "GHC_JVM_USE_DAEMON": "1",
                 "GHC_DAEMON_SOCKET": "/tmp/px-ghcd-dead-test.sock",
                 "KEEP": "yes"}
        with redirect_stderr(io.StringIO()) as err:
            routed = adapter.maybe_route_via_daemon(clean, ["/bin/false"], target)
        self.assertEqual(err.getvalue(), "")
        self.assertNotIn("GHC_JVM_USE_DAEMON", routed)
        self.assertNotIn("GHC_DAEMON_SOCKET", routed)
        self.assertEqual(routed["PATH"], "/bin:/usr/bin")
        self.assertEqual(routed["KEEP"], "yes")
        # The input env is never mutated by the fallback.
        self.assertIn("GHC_JVM_USE_DAEMON", clean)

    def test_runner_warns_and_continues_cold_on_lifecycle_failure(self):
        # Pivot Item 2(a) contract (6f9c0219c): a requested-but-dead
        # managed daemon warns once and continues with a
        # daemon-stripped env copy (cold fallback) instead of keeping
        # the daemon keys and dialing a dead daemon. Every return also
        # carries the shared runner-JVM heap default.
        runner = _runner_mod()
        args = type("Args", (), {})()
        args.target = "temurin-jar"
        args.hc = "/bin/false"
        env = {"GHC_JVM_USE_DAEMON": "1", "KEEP": "yes"}
        with redirect_stderr(io.StringIO()):
            daemon, kept = runner.maybe_start_managed_daemon(args, dict(env))
        self.assertIsNone(daemon)
        self.assertNotIn("GHC_JVM_USE_DAEMON", kept)
        self.assertNotIn("GHC_DAEMON_SOCKET", kept)
        self.assertNotIn("GHC_JVM_DAEMON_SOCKET", kept)
        self.assertNotIn("GHC_JVM_USE_GHCD", kept)
        self.assertEqual(kept.get("KEEP"), "yes")
        self.assertEqual(kept.get(runner.RUNNER_JVM_HEAP_ENV), "-Xmx4g")
        # The caller's env is never mutated by the failure path.
        self.assertEqual(env, {"GHC_JVM_USE_DAEMON": "1", "KEEP": "yes"})

    def test_lifecycle_self_check_green(self):
        self.assertEqual(lifecycle.main(["--self-check"]), 0)


if __name__ == "__main__":
    unittest.main()
