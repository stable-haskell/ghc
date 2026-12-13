# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""daemon239: --daemon epochs rediscover the live artifact set.

Regression: startup captured the discovered @(role,path)@ list once
and every epoch/compile rehashed that captured list, so adding a
consumed RTS class or retargeting a configured symlink to a twin
tree (old canonical target surviving) left the epoch unchanged.
Fix: each epoch/warmCompile boundary rediscovers via
daemonToolchainArtifacts, compares the discovered list with the
startup list and the digest with the startup fingerprint, and
refuses drift with no reseal. Positive: unchanged set keeps one
stable epoch. Negative: class addition/removal/byte change,
symlink retarget, and startup discovery failure all refuse.
Behavioral probe: real installed --daemon over stdin lines.
"""
import hashlib, os, re, select, shutil, subprocess, time, unittest
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

ROOT = Path(__file__).resolve().parents[2]
MAIN = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
DAEMON = (ROOT / "native-hs/ghcd/GHC/Driver/Daemon.hs").read_text()
DRIFT = "error: daemon epoch refused: toolchain drift since startup; restart the daemon"
VALID = ("{-# LANGUAGE MagicHash #-}\nmodule WarmSafe where\n"
         "import GHC.Exts (Int(I#))\n{-# NOINLINE entry #-}\nentry :: Int\nentry = I# 1#\n")

def _after(pattern, text):
    return re.search(pattern, text).group(1)

def fresh_fp(exe_hex):
    hdr = _after(r'daemonEpochPayload i =\s*\n\s*"([^"]*)"', DAEMON).replace("\\n", "\n")
    abi = _after(r'deiRtsAbi = "([^"]*)" \+\+ exeHex', MAIN) + exe_hex
    fields = ["ghc-9.14.1", abi, _after(r'daemonOptTier = "([^"]*)"', MAIN), "aarch64-apple-darwin"]
    return hashlib.sha256((hdr + "".join(f"{len(f)}:{f}\n" for f in fields)).encode()).hexdigest()

def epoch_gate(exe_hex):  # Mirrors daemonEpochForExeHex well-formed gate.
    ok = len(exe_hex) == 64 and all(c in "0123456789abcdef" for c in exe_hex)
    return fresh_fp(exe_hex) if ok else None


class Daemon239Source(unittest.TestCase):
    def test_regression_rediscovery_at_both_boundaries_no_reseal(self):
        # epoch command and warmCompile both take the checked path.
        self.assertEqual(MAIN.count("checkLiveDaemonEpoch artifacts startupFp mtarget"), 2)
        self.assertIn("liveE <- daemonToolchainArtifacts", MAIN)
        self.assertIn("liveArtifacts /= startupArtifacts", MAIN)
        self.assertIn("liveFp /= startupFp", MAIN)
        self.assertIn("discoverJvmArtifacts exe", MAIN)
        self.assertNotIn("rebindWarmCacheEpoch oldCache", MAIN)
        self.assertNotIn("rebindWarmCacheEpoch,", MAIN)

    def test_positive_v3_epoch_deterministic_and_traced(self):
        tpl = _after(r'deiRtsAbi = "([^"]*)" \+\+ exeHex', MAIN)
        self.assertIn("ghc-jvm-link/v3", tpl); self.assertNotIn("ghc-jvm-link/v2", tpl)
        self.assertTrue(tpl.endswith("+toolchain-sha256:"))
        self.assertEqual(fresh_fp("a" * 64), fresh_fp("a" * 64))
        self.assertNotEqual(fresh_fp("a" * 64), fresh_fp("b" * 64))
        stale_v2 = "jvm-rts/v1+exe-sha256:" + "a" * 64
        self.assertNotEqual(hashlib.sha256(stale_v2.encode()).hexdigest(), fresh_fp("a" * 64))

    def test_negative_malformed_digest_refuses_no_placeholder(self):
        for bad in ("unavailable", "", "A" * 64, "a" * 63, "g" * 64):
            self.assertIsNone(epoch_gate(bad), bad)
        self.assertIn("validDaemonEpochFingerprint exeHex", MAIN)
        self.assertIn("daemon epoch refused: unreadable executable", MAIN)
        self.assertIn("daemon epoch refused: unreadable toolchain artifact", MAIN)


class Daemon239Installed(InstalledCompilerFixture):
    def spawn(self, land, **env):
        err = open(land / "daemon.stderr", "wb")
        proc = subprocess.Popen([str(self.ghc), "--daemon"], cwd=land, env={**self.child, **env},
                                stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=err)
        self.addCleanup(err.close); self.addCleanup(self.stop, proc); return proc

    @staticmethod
    def stop(proc):
        proc.stdin.close()
        try: proc.wait(timeout=15)
        except subprocess.TimeoutExpired: proc.kill(); proc.wait(timeout=15)
        finally: proc.stdout.close()

    def ask(self, proc, line, want=1, timeout=180):
        proc.stdin.write((line + "\n").encode()); proc.stdin.flush()
        buf = getattr(proc, "_buf", b""); fd = proc.stdout.fileno(); deadline = time.monotonic() + timeout
        while buf.count(b"\n") < want:
            ready, _, _ = select.select([fd], [], [], max(0, deadline - time.monotonic()))
            self.assertTrue(ready, f"daemon silent after {line!r}")
            chunk = os.read(fd, 4096); self.assertTrue(chunk, f"daemon EOF after {line!r}"); buf += chunk
            if buf.startswith(b"error:") and b"\n" in buf: break
        lines = buf.split(b"\n"); proc._buf = b"\n".join(lines[want:])
        return [ln.decode() for ln in lines[:want]]

    def epoch_ok(self, proc):
        line = self.ask(proc, "epoch")[0]
        self.assertRegex(line, r"^epoch: [0-9a-f]{64}$"); return line

    def drift_case(self, stem, mutate, restore, env=None, compile_too=False):
        land = self.workdir(stem); (land / "WarmSafe.hs").write_text(VALID)
        proc = self.spawn(land, **(env or {})); first = self.epoch_ok(proc)
        self.assertEqual(self.epoch_ok(proc), first)
        try:
            mutate()
            self.assertEqual(self.ask(proc, "epoch"), [DRIFT])
            self.assertEqual(self.ask(proc, "epoch"), [DRIFT])  # refused again: no reseal
            self.assertEqual(self.ask(proc, "ping"), ["pong"]); self.assertIsNone(proc.poll())
            if compile_too:
                self.assertEqual(self.ask(proc, "compile WarmSafe.hs"), [DRIFT]); self.assertIsNone(proc.poll())
        finally: restore()
        self.assertEqual(self.epoch_ok(proc), first)  # restored set matches startup identity

    def test_positive_unchanged_epoch_stable(self):
        land = self.workdir("stable"); proc = self.spawn(land); first = self.epoch_ok(proc)
        self.assertEqual(self.epoch_ok(proc), first); self.assertEqual(self.ask(proc, "ping"), ["pong"])

    def test_regression_added_class_refused_at_epoch_and_compile(self):
        added = self.libexec / "rts-classes/ghcjvm/rts/Added239.class"
        self.drift_case("added", lambda: added.write_bytes(b"added-v1\n"),
                        lambda: added.unlink(missing_ok=True), compile_too=True)

    def test_negative_removed_and_byte_changed_class_refused(self):
        victim = self.libexec / "rts-classes/ghcjvm/rts/JarMain.class"; orig = victim.read_bytes()
        self.drift_case("removed", victim.unlink, lambda: victim.write_bytes(orig))
        self.drift_case("bytechg", lambda: victim.write_bytes(orig + b"x\n"), lambda: victim.write_bytes(orig))

    def test_regression_symlink_retarget_refused(self):
        real = self.libexec / "rts-classes"; alt = self.cwd / "alt239-rts"; link = self.cwd / "link239-rts"
        if alt.exists(): shutil.rmtree(alt)
        shutil.copytree(real, alt, symlinks=True)
        def point(target):
            if os.path.lexists(link): link.unlink()
            link.symlink_to(target, target_is_directory=True)
        point(real)
        try: self.drift_case("retarget", lambda: point(alt), lambda: point(real),
                             env={"GHC_JVM_RTS_CLASSES": str(link)})
        finally: point(real)

    def test_negative_startup_discovery_failure_exits_nonzero(self):
        land = self.workdir("startfail")
        res = subprocess.run([str(self.ghc), "--daemon"], cwd=land, timeout=120, input=b"ping\n",
                             capture_output=True, env={**self.child, "GHC_JVM_RTS_CLASSES": str(land / "missing-rts")})
        self.assertNotEqual(res.returncode, 0, res.stderr[-1000:])
        self.assertIn(b"error:", res.stderr); self.assertNotIn(b"pong", res.stdout); self.assertNotIn(b"epoch:", res.stdout)


if __name__ == "__main__":
    unittest.main()
