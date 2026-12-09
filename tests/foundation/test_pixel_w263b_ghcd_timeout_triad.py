#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: live ghcd 120s timeout + resident warm fallback (w263b).

Job-1706/1707: ``daemon did not answer within 120s on ghcd.sock``
because runDaemonServe preloaded the boot cache BEFORE listen, so the
socket did not exist for the whole (load-sensitive) preload.

* regression: PureCompilerDaemon binds+listens before the forked
  preload (status answers while warming; compiles block on the
  boot-cache MVar, rc-1 fail-closed on preload failure); a second
  ResidentSourceWorker on a live-owned socket exits 2 instead of
  unlinking the owner's socket (INV-COMP-008 epoch refusal).
* positive (+): sharded jar bootstrap dry-run arms
  GHC_JVM_RESIDENT_WORKER=1 with JAVA_TOOL_OPTIONS=-Xmx4g; ping on a
  second connection answers during a first compile; a stale (dead)
  socket file is still reclaimed and served.
* negative (-): unsharded/non-jar bootstrap runs leave the resident
  worker unset; a caller-pinned worker value is never overwritten.
"""
from __future__ import annotations
import importlib.util, os, shutil, socket, stat, subprocess, sys
import tempfile, threading, time, unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
sys.path.insert(0, str(REPO))
from tests.foundation import _jvm_test_cache as jtc  # noqa: E402

def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS/(name+".py"))
    mod = importlib.util.module_from_spec(spec); sys.modules[name] = mod
    spec.loader.exec_module(mod); return mod

warm = _load("testsuite_warm_worker")
BOOT = SCRIPTS / "pixel_remote_bootstrap.sh"
MAIN = "ghcjvm.compiler.driver.ResidentSourceWorker"
WJAVA = REPO/"jvm/compiler/src/ghcjvm/compiler/driver/ResidentSourceWorker.java"
DAEMON_HS = REPO/"native-hs/codegen/PureCompilerDaemon.hs"
BUILD = REPO/".build/jvm"

def _exe(p: Path, body: str) -> None:
    p.write_text(body); p.chmod(p.stat().st_mode | stat.S_IXUSR)

class BootstrapBase(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp(prefix="w263b-"))
        self.addCleanup(shutil.rmtree, self.tmp, True)
        env = dict(os.environ, GIT_CONFIG_GLOBAL=os.devnull, GIT_CONFIG_SYSTEM=os.devnull)
        subprocess.run(["git", "init", "-q", str(self.tmp)], check=True, capture_output=True, env=env, timeout=60)
        subprocess.run(["git", "-C", str(self.tmp), "-c", "user.name=t", "-c", "user.email=t@t",
                        "commit", "-q", "--allow-empty", "-m", "i"], check=True, capture_output=True, env=env, timeout=60)
        (self.tmp/"VERSION").write_text("9.14.1\n")
        bindir = self.tmp/"bin"; bindir.mkdir()
        _exe(bindir/"ghc-pkg", "#!/bin/sh\necho 'version 9.14.1'\n")
        self.env = dict(os.environ); self.env["PATH"] = str(bindir)+os.pathsep+self.env.get("PATH", "")
        self.env["GHC_SRC"] = str(self.tmp); self.env.pop("GHC_PKG", None)
        self.env.pop("IN_NIX_SHELL", None); self.env.pop("GHC_JVM_RESIDENT_WORKER", None)
        self.env.pop("JAVA_TOOL_OPTIONS", None)
    def dry(self, *a, **kw):
        e = dict(self.env); e.update(kw.get("env", {}))
        return subprocess.run(["bash", str(BOOT), *a, "--dry-run"], cwd=str(self.tmp),
                              env=e, capture_output=True, text=True, timeout=120)

class BootstrapArmTest(BootstrapBase):
    def test_sharded_jar_arms_resident_worker_xmx4g(self):  # +
        p = self.dry("--variant", "temurin-jar", "--way", "normal", "--shard", "1/3")
        self.assertEqual(p.returncode, 0, p.stderr)
        self.assertIn("RESIDENT_WORKER=1", p.stdout)
        self.assertIn("JAVA_TOOL_OPTIONS=-Xmx4g", p.stdout)
    def test_unsharded_and_nonjar_leave_unset(self):  # -
        p = self.dry("--variant", "temurin-jar", "--way", "normal")
        self.assertIn("RESIDENT_WORKER=<unset>", p.stdout)
        p = self.dry("--variant", "stock", "--way", "normal", "--shard", "1/3")
        self.assertIn("RESIDENT_WORKER=<unset>", p.stdout)
    def test_caller_pinned_worker_value_wins(self):  # -
        p = self.dry("--variant", "graal-jar", "--way", "normal", "--shard", "2/3",
                     env={"GHC_JVM_RESIDENT_WORKER": "/tmp/pinned-w.sock"})
        self.assertEqual(p.returncode, 0, p.stderr)
        self.assertIn("RESIDENT_WORKER=/tmp/pinned-w.sock", p.stdout)

def _classpath():
    parts = [BUILD/n for n in ("compiler", "rts", "validator")]
    for part in parts: assert part.is_dir(), f"built classpath missing: {part}"
    return os.pathsep.join([str(jtc.cached_javac([WJAVA], classpath=[str(p) for p in parts]))] + [str(p) for p in parts])

def _java():
    h = Path(os.environ.get("JAVA_HOME", ""))/"bin/java"
    return str(h) if h.is_file() else shutil.which("java")

class JavaSocketTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.mkdtemp(prefix="w263b-", dir="/tmp")
        self.addCleanup(shutil.rmtree, self.tmp, True)
        self.cp, self.sock = _classpath(), str(Path(self.tmp)/"w.sock")
        assert _java(), "java required (nix develop)"
    def _start(self):
        d = warm.start_socket_worker(self.sock, java=_java(), classpath=self.cp,
                                     heap="-Xmx512m", startup_timeout_s=120.0)
        self.addCleanup(d.stop); return d
    def test_second_worker_refused_live_owned_socket(self):  # regression/- epoch
        d = self._start(); assert d.client().ping()["ok"]
        p = subprocess.run([_java(), "-cp", self.cp, MAIN, "--socket", self.sock],
                           capture_output=True, text=True, timeout=60)
        self.assertEqual(p.returncode, 2, p.stderr)
        self.assertIn("live-owned", p.stderr)
        self.assertTrue(d.alive()); assert d.client().ping()["ok"]
    def test_ping_during_first_compile(self):  # +
        d = self._start(); cwd = str(Path(self.tmp).resolve()); out = {}
        t = threading.Thread(target=lambda: out.update(rc=d.client().compile(["--help"], cwd, 60000)[0]))
        t.start(); t0 = time.monotonic(); ok = d.client().ping()["ok"]
        self.assertTrue(ok); self.assertLess(time.monotonic()-t0, 20.0)
        t.join(timeout=120); self.assertEqual(out.get("rc"), 0)
    def test_stale_dead_socket_reclaimed(self):  # +
        s = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM); s.bind(self.sock); s.close()
        d = self._start(); assert d.client().ping()["ok"]; d.stop()

class GhcdEarlyListenSourceTest(unittest.TestCase):  # regression pin
    def test_listen_precedes_preload_and_status_while_warming(self):
        src = DAEMON_HS.read_text(encoding="utf-8")
        self.assertLess(src.index("listenFd <-"), src.index("try (preloadBootCache"))
        self.assertIn("readMVar bootCacheVar", src)
        self.assertIn("warmRef", src)
        self.assertEqual(jtc.find_banned_git_log_s([Path(__file__)]), [])

if __name__ == "__main__":
    unittest.main()
