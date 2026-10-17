# SPDX-License-Identifier: Apache-2.0
"""Packaged stdin-wakeup proof E2E (native adaptation UNRUN until qualification).

Proves park-before-readiness for a packaged jar: the guest's stderr RDY
marker is gated on an OBSERVED fd-0 park (parent polls the FROZEN
`threadStatus#` until the reader child reads `BlockedOnRead`), and the
host feeds ONE stdin byte only after RDY. Pass requires, in order:
RDY observed on stderr with NO stdout byte before the feed (the
ready-without-park tripwire), then exactly `wakeup:ok\\n` (10B) on
stdout after the feed, then exit 0.

Fixture: tests/e2e/fixtures/source-to-jar-demo/stdin-wakeup/Main.hs
(raw State# corpus in the scheduling-accept/mythreadid style: fork# a
reader child whose sole block is waitRead# 0#, awaitPark via
threadStatus# == 3#, RDY via the errorBelch2 belch row, takeMVar#
rendezvous; no sleep/timeout/cap in the guest).

Protocol (one leg, real execution when run):

  01  fresh Main.hs outside checkout -> installed compile -> ONLY the
      jar copied elsewhere -> live-pipe `java -jar` (stdin held OPEN,
      never EOF-before-marker): scan stderr for the pinned `RDY\\n`
      bytes; feed exactly one byte only after RDY; assert stdout ==
      `wakeup:ok\\n`, `RDY\\n` in stderr, rc 0, and event ordering
      t_rdy < t_feed <= t_first_stdout. Marker wait and exit wait are
      bounded and fail loudly (a timeout/missing-marker is NOT a pass).

The legacy leg carries `--enable-native-access=ALL-UNNAMED` (FdWaitOps
uses FFM). The native leg runs PLAIN java -jar, qualifying packaged grant
resolution without a manual flag. The one feed
byte is never consumed (waitRead# only observes readiness); EOF-after-
byte at drain time is irrelevant (the child has already woken).

Infrastructure mirrors test_source_to_jar_demo.py: prepared install
selected by GHC_JVM_WAKEUP_INSTALL_HOME (required, else LOUD skip --
a skip is NOT acceptance). GHC_JVM_WAKEUP_COMPILER is the CLOSED selector
legacy (default) or native. Both require the exact canonical selected-prefix
command; only legacy requires driver byte-equality and compile GHC_JVM_HOME.
Native uses installed default discovery with no resource/tool overrides and
no GHC_JVM_HOME/JAVA_HOME/PYTHONPATH. Java comes from jdk-home.txt. Both use
owned work dirs outside the checkout,
scripts/agent_env.py sanitize_env + owned
TMPDIR/HOME, deny-default sandbox-exec prefix for the `java -jar`
spawn, procgroup parity for the live child (own session; group kill +
reap on cleanup/timeout), exact per-leg log dir (argv/cwd/stdout/
stderr/rc + event timeline). No network.

OWED for the native adaptation: compile + live-pipe run + independent
pinned-native comparison in a controlled heavy window. Pure selector and
marker regression checks do not qualify the installed native/JAR leg.
"""
from __future__ import annotations

import hashlib
import os
import re
import shutil
import signal
import subprocess
import sys
import tempfile
import threading
import time
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- scripts/procgroup.py: group kill + reap parity
from agent_env import sanitize_env  # noqa: E402  -- scripts/agent_env.py: clean child env

FIXTURE_DIR = ROOT / "tests" / "e2e" / "fixtures" / "source-to-jar-demo" / "stdin-wakeup"

INSTALL_HOME = os.environ.get("GHC_JVM_WAKEUP_INSTALL_HOME")
COMPILER_MODE = os.environ.get("GHC_JVM_WAKEUP_COMPILER", "legacy")
COMPILER_NAMES = {"legacy": "jvm-unknown-java25-ghc",
                  "native": "jvm-unknown-java25-ghc-native"}

COMPILE_TIMEOUT = 1800
MARKER_TIMEOUT = 120
EXIT_TIMEOUT = 120
POLL_SLICE = 0.01

# Drift pin for the fixture (update ONLY with an approved fixture edit).
FIXTURE_SHA256 = "b825eb1bcf3cfaa1541bca155fd7c0f1a13fb667ba0d4d032561573a9015fd9f"
# Load-bearing tokens: the observation predicate, the park, the marker.
FIXTURE_TOKENS = ("threadStatus#", "waitRead#", "yield#", "RDY", "wakeup:ok",
                  "errorBelch2", "takeMVar#")

WAKEUP_OUT = b"wakeup:ok\n"
assert len(WAKEUP_OUT) == 10
RDY_NEEDLE = b"RDY\n"
FEED_BYTE = b"x"
assert len(FEED_BYTE) == 1

_LOG_ROOT: Path | None = None


def log_root() -> Path:
    """Session log root (created lazily; printed once)."""
    global _LOG_ROOT
    if _LOG_ROOT is None:
        _LOG_ROOT = Path(tempfile.mkdtemp(prefix="wakeup-e2e-"))
        print(f"[wakeup] LOG_ROOT={_LOG_ROOT}", flush=True)
    return _LOG_ROOT


def case_log(test: unittest.TestCase) -> Path:
    """Fresh per-leg log dir; its path is printed and asserted with."""
    base = log_root() / f"{type(test).__name__}.{test._testMethodName}"
    path, n = base, 0
    while path.exists():
        n += 1
        path = base.parent / f"{base.name}-{n}"
    path.mkdir(parents=True)
    print(f"[wakeup] case log: {path}", flush=True)
    return path


def write_run_log(logdir: Path, name: str, *, argv: list[str],
                  cwd: Path, returncode: object, stdout: bytes,
                  stderr: bytes, events: list[str] | None = None,
                  env: dict[str, str] | None = None) -> None:
    """Write the FULL record of one child run + its event timeline."""
    logdir.mkdir(parents=True, exist_ok=True)
    (logdir / f"{name}.command.txt").write_text(
        " ".join(argv) + f"\nreturncode: {returncode}\n"
        f"cwd: {cwd}\nstdout_bytes: {len(stdout)}\n"
        f"stderr_bytes: {len(stderr)}\n", encoding="utf-8")
    (logdir / f"{name}.stdout.bin").write_bytes(stdout)
    (logdir / f"{name}.stderr.bin").write_bytes(stderr)
    if events is not None:
        (logdir / f"{name}.events.txt").write_text(
            "\n".join(events) + "\n", encoding="utf-8")
    if env is not None:
        (logdir / f"{name}.env-keys.txt").write_text(
            "\n".join(sorted(env)) + "\n", encoding="utf-8")


def need_install(test: unittest.TestCase) -> Path:
    """The prepared install home, or a LOUD skip (a skip is NOT acceptance)."""
    test.assertIn(COMPILER_MODE, COMPILER_NAMES,
                  "GHC_JVM_WAKEUP_COMPILER must be legacy or native")
    if not INSTALL_HOME:
        msg = ("SKIP (NOT ACCEPTANCE): GHC_JVM_WAKEUP_INSTALL_HOME unset; "
               "prepare the install first")
        print(f"[wakeup] {msg}", flush=True)
        test.skipTest(msg)
    assert INSTALL_HOME is not None
    home = Path(INSTALL_HOME)
    cmd = home / "bin" / COMPILER_NAMES[COMPILER_MODE]
    test.assertTrue(cmd.is_file(), f"install cmd missing: {cmd}")
    cmd_root = cmd.resolve().parent.parent
    test.assertEqual(cmd_root, home.resolve(),
                     f"install root != GHC_JVM_WAKEUP_INSTALL_HOME: {cmd_root}")
    if COMPILER_MODE == "native":
        test.assertEqual(cmd.resolve(), home.resolve() / "bin" / COMPILER_NAMES["native"],
                         "native command must be canonical within the selected prefix")
    if COMPILER_MODE == "legacy":
        driver = home / "libexec" / "ghc-jvm" / "ghc_jvm.py"
        test.assertTrue(driver.is_file(), f"install driver missing: {driver}")
        drv_root = driver.resolve().parent.parent.parent
        test.assertEqual(cmd_root, drv_root,
                         f"install roots differ: {cmd_root} vs {drv_root}")
        committed = (ROOT / "scripts" / "ghc_jvm.py").read_bytes()
        test.assertEqual(driver.read_bytes(), committed,
                         f"installed driver is stale vs scripts/ghc_jvm.py: {driver}")
    return home


def install_java(home: Path) -> str:
    """The install's java (never ambient JAVA_HOME/PATH)."""
    record = home / "libexec" / "ghc-jvm" / "jdk-home.txt"
    assert record.is_file(), f"jdk-home.txt missing: {record}"
    java = Path(record.read_text(encoding="utf-8").strip()) / "bin" / "java"
    assert java.is_file(), f"install java missing: {java}"
    return str(java)


def fresh_work(test: unittest.TestCase, prefix: str) -> Path:
    """Fresh work dir OUTSIDE the checkout (asserted), removed on cleanup."""
    work = Path(tempfile.mkdtemp(prefix=prefix)).resolve()
    test.addCleanup(shutil.rmtree, work, ignore_errors=True)
    test.assertFalse(work == ROOT or ROOT in work.parents,
                     f"work dir inside checkout: {work}")
    test.assertFalse(work in ROOT.parents,
                     f"checkout inside work dir: {work}")
    return work


def check_fixture(test: unittest.TestCase) -> Path:
    """The fixture, drift-pinned by sha256 + load-bearing tokens."""
    src = FIXTURE_DIR / "Main.hs"
    test.assertTrue(src.is_file(), f"fixture missing: {src}")
    data = src.read_bytes()
    digest = hashlib.sha256(data).hexdigest()
    test.assertEqual(digest, FIXTURE_SHA256,
                     f"fixture drifted: {src} sha256={digest} "
                     f"(update FIXTURE_SHA256 only with an approved edit)")
    text = data.decode("utf-8")
    for token in FIXTURE_TOKENS:
        test.assertIn(token, text, f"fixture lost load-bearing token: {token}")
    return src


def clean_env(*, tmpdir: Path, homedir: Path,
              ghc_jvm_home: Path | None = None) -> dict[str, str]:
    """Minimal child env: sanitized, owned TMPDIR/HOME, no dev overrides."""
    env = sanitize_env()
    for var in ("GHC_JVM_HOME", "GHC_JVM_SRC", "GHC_JVM_PROFILE"):
        env.pop(var, None)
    if ghc_jvm_home is not None:
        env["GHC_JVM_HOME"] = str(ghc_jvm_home)
    env.pop("PYTHONPATH", None)
    env.pop("JAVA_HOME", None)
    env["TMPDIR"] = str(tmpdir)
    env["HOME"] = str(homedir)
    env["XDG_CONFIG_HOME"] = str(homedir / ".config")
    env["XDG_CACHE_HOME"] = str(homedir / ".cache")
    for key in env:
        assert not key.upper().startswith("HELLO"), f"HELLO_* leaked: {key}"
        assert key not in ("CLASSPATH", "JAVA_TOOL_OPTIONS",
                           "JDK_JAVA_OPTIONS", "_JAVA_OPTIONS"), key
    return env


def jdk_home_of(java: str, logdir: Path, env: dict[str, str]) -> Path | None:
    """The JDK's home, observed from the binary itself (never inherited)."""
    proc = procgroup.run([java, "-XshowSettings:properties", "-version"],
                         capture_output=True, text=True,
                         timeout=60, env=env)
    (logdir / "jdk-home.stdout.txt").write_text(proc.stdout or "",
                                                encoding="utf-8")
    (logdir / "jdk-home.stderr.txt").write_text(proc.stderr or "",
                                                encoding="utf-8")
    combined = (proc.stderr or "") + "\n" + (proc.stdout or "")
    for line in combined.splitlines():
        match = re.match(r"\s*java\.home\s*=\s*(.+?)\s*$", line)
        if match:
            return Path(match.group(1)).resolve()
    return None


def sandboxed_argv(test: unittest.TestCase, logdir: Path, name: str,
                   argv: list[str], cwd: Path,
                   env: dict[str, str]) -> list[str]:
    """Prefix a `java -jar` spawn with its deny-profile sandbox wrapper."""
    import jvm_sandbox  # noqa: E402  -- scripts/jvm_sandbox.py, sandbox branch only
    java = argv[0]
    if not os.path.isabs(java):
        found = shutil.which(java)
        test.assertIsNotNone(found, f"{name}: cannot resolve {java!r} on "
                                   f"PATH for the profile exec rule\n"
                                   f"log: {logdir}")
        assert found is not None
        java = found
    jdk = jdk_home_of(argv[0], logdir, env)
    test.assertIsNotNone(jdk, f"{name}: cannot observe java.home for "
                             f"{argv[0]}\nlog: {logdir}")
    assert jdk is not None
    jar_at = argv.index("-jar")
    if jar_at + 1 >= len(argv):
        test.fail(f"{name}: `-jar` without a jar in {argv}\nlog: {logdir}")
    jar = Path(argv[jar_at + 1])
    if not jar.is_absolute():
        jar = cwd / jar
    text = jvm_sandbox.profile(work=Path(env["TMPDIR"]).resolve(),
                               executable=Path(java).resolve(),
                               readable=[jar.resolve()], jdk=jdk,
                               literals=(cwd.resolve(),))
    profile_path = logdir / f"{name}.sb"
    profile_path.write_text(text, encoding="utf-8")
    return [jvm_sandbox.SANDBOX_EXEC, "-f", str(profile_path), *argv]


def kill_group_and_reap(proc: subprocess.Popen) -> int | str:
    """End an owned live child's process group and reap it (procgroup parity).

    The child runs in its own session; the group is SIGKILLed and the
    direct child reaped within CLEANUP_TIMEOUT, else
    ProcessGroupNotReapedError. Returns the exit status once reaped.
    """
    try:
        os.killpg(proc.pid, signal.SIGKILL)
    except ProcessLookupError:
        pass
    try:
        return proc.wait(timeout=procgroup.CLEANUP_TIMEOUT)
    except subprocess.TimeoutExpired as exc:
        raise procgroup.ProcessGroupNotReapedError(proc.pid) from exc


class StreamTap:
    """Timestamped byte tap for one child pipe (reader-thread owned)."""

    def __init__(self) -> None:
        self._lock = threading.Lock()
        self._chunks: list[tuple[float, bytes]] = []
        self._buf = bytearray()

    def feed(self, data: bytes) -> None:
        with self._lock:
            self._chunks.append((time.monotonic(), data))
            self._buf += data

    def snapshot(self) -> bytes:
        with self._lock:
            return bytes(self._buf)

    def first_at(self) -> float | None:
        with self._lock:
            for at, data in self._chunks:
                if data:
                    return at
            return None


def _pump(stream, tap: StreamTap) -> None:
    # read1, not read: BufferedReader.read(n) blocks until n bytes or
    # EOF, hiding an already-emitted tiny marker while the child still
    # holds stdin open; read1 returns available bytes promptly (empty
    # only at EOF). Regressed by StreamTapPumpRegression below.
    try:
        while True:
            data = stream.read1(65536)
            if not data:
                return
            tap.feed(data)
    except (OSError, ValueError):
        return


class StreamTapPumpRegression(unittest.TestCase):
    """Pure pump regression (no Java, no install): a stub child emits a
    tiny flushed stderr marker while holding stdin open; the tap must
    surface the marker BEFORE the host feeds, then feed/reap cleanly.
    Guards the read1 pump against BufferedReader.read(n), which would
    hide the marker until EOF/exit."""

    def test_marker_visible_before_feed(self) -> None:
        stub = (
            "import sys;"
            "sys.stderr.write('RDY\\n');sys.stderr.flush();"
            "data=sys.stdin.read(1);"
            "sys.stdout.write('woke:'+data+'\\n');sys.stdout.flush()"
        )
        proc = subprocess.Popen(
            [sys.executable, "-c", stub],
            stdin=subprocess.PIPE, stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, start_new_session=True)
        self.addCleanup(self._reap_stub, proc)
        out_tap, err_tap = StreamTap(), StreamTap()
        threads = []
        for stream, tap in ((proc.stdout, out_tap),
                            (proc.stderr, err_tap)):
            thread = threading.Thread(target=_pump, args=(stream, tap),
                                      daemon=True)
            thread.start()
            threads.append(thread)
        deadline = time.monotonic() + 30
        seen = False
        while time.monotonic() < deadline:
            if RDY_NEEDLE in err_tap.snapshot():
                seen = True
                break
            self.assertIsNone(
                proc.poll(), "stub exited before the marker surfaced")
            time.sleep(POLL_SLICE)
        self.assertTrue(
            seen, "marker not visible pre-feed within 30s (pump hid it)")
        self.assertEqual(out_tap.snapshot(), b"",
                         "stub stdout before feed")
        assert proc.stdin is not None
        proc.stdin.write(FEED_BYTE)
        proc.stdin.flush()
        proc.stdin.close()
        try:
            rc = proc.wait(timeout=30)
        except subprocess.TimeoutExpired:
            self.fail("stub did not exit within 30s after the feed")
            raise AssertionError("unreachable")
        for thread in threads:
            thread.join(timeout=30)
        self.assertEqual(rc, 0, f"stub rc={rc}")
        self.assertEqual(out_tap.snapshot(), b"woke:x\n")
        self.assertIn(RDY_NEEDLE, err_tap.snapshot())

    @staticmethod
    def _reap_stub(proc: subprocess.Popen) -> None:
        if proc.poll() is None:
            try:
                os.killpg(proc.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            try:
                proc.wait(timeout=procgroup.CLEANUP_TIMEOUT)
            except subprocess.TimeoutExpired:
                pass


class PackagedStdinWakeup(unittest.TestCase):
    maxDiff = 4096

    def test_01_park_gated_wakeup(self) -> None:
        """Live pipe: RDY (park-observed) -> feed one byte -> wakeup bytes.

        RDY must arrive with NO stdout byte before the feed (the
        ready-without-park tripwire); after the feed, stdout is exactly
        `wakeup:ok\\n`, stderr contains `RDY\\n`, rc is 0, and
        t_rdy < t_feed <= t_first_stdout.
        """
        install_home = need_install(self)
        cmd = str(install_home / "bin" / COMPILER_NAMES[COMPILER_MODE])
        logdir = case_log(self)
        compiler = Path(cmd).resolve()
        compiler_sha = hashlib.sha256(compiler.read_bytes()).hexdigest()
        (logdir / "compiler-binding.txt").write_text(
            f"mode: {COMPILER_MODE}\ncommand: {compiler}\nsha256: {compiler_sha}\n", encoding="utf-8")
        events: list[str] = []
        t0 = time.monotonic()

        def note(kind: str, detail: str = "") -> None:
            events.append(f"{time.monotonic() - t0:9.3f}s {kind}"
                          + (f" {detail}" if detail else ""))

        src = check_fixture(self)
        work = fresh_work(self, "wakeup-src-")
        tmp = fresh_work(self, "wakeup-tmp-")
        home = fresh_work(self, "wakeup-home-")
        shutil.copy(src, work / "Main.hs")
        env = clean_env(tmpdir=tmp, homedir=home,
                        ghc_jvm_home=install_home if COMPILER_MODE == "legacy" else None)

        note("compile-start", cmd)
        cpl = procgroup.run([cmd, "Main.hs"], timeout=COMPILE_TIMEOUT,
                            cwd=str(work), env=env, text=False,
                            capture_output=True)
        assert isinstance(cpl.stdout, bytes) and isinstance(cpl.stderr, bytes)
        write_run_log(logdir, "compile", argv=[cmd, "Main.hs"], cwd=work,
                      returncode=cpl.returncode, stdout=cpl.stdout,
                      stderr=cpl.stderr, env=env)
        note("compile-rc", str(cpl.returncode))
        self.assertEqual(Path(cmd).resolve(), compiler, "compiler identity changed")
        self.assertEqual(hashlib.sha256(compiler.read_bytes()).hexdigest(),
                         compiler_sha, "bound compiler bytes changed")
        self.assertEqual(cpl.returncode, 0,
                         f"compile rc={cpl.returncode}\nlog: {logdir}")
        jar = work / "Main.jar"
        self.assertTrue(jar.is_file(),
                        f"Main.jar missing after rc 0\nlog: {logdir}")
        shutil.copy(jar, logdir / "compile.retained-Main.jar")

        elsewhere = fresh_work(self, "wakeup-run-")
        shutil.copy(jar, elsewhere / "Main.jar")
        run_env = clean_env(tmpdir=tmp, homedir=home)
        argv = [install_java(install_home)]
        if COMPILER_MODE == "legacy":
            argv.append("--enable-native-access=ALL-UNNAMED")
        argv.extend(["-jar", "Main.jar"])
        exec_argv = sandboxed_argv(self, logdir, "run", argv, elsewhere,
                                   run_env)
        note("spawn", " ".join(exec_argv))
        proc = subprocess.Popen(
            exec_argv, cwd=str(elsewhere), env=run_env,
            stdin=subprocess.PIPE, stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, start_new_session=True)
        self.addCleanup(lambda: kill_group_and_reap(proc)
                        if proc.poll() is None else proc.poll())
        assert proc.stdin is not None
        assert proc.stdout is not None and proc.stderr is not None
        out_tap, err_tap = StreamTap(), StreamTap()
        pump_threads: list[threading.Thread] = []
        for stream, tap in ((proc.stdout, out_tap), (proc.stderr, err_tap)):
            thread = threading.Thread(target=_pump, args=(stream, tap),
                                      daemon=True)
            thread.start()
            pump_threads.append(thread)

        # Await the park-gated marker with stdin held OPEN (EOF here
        # would observe ready-without-park and must fail, never pass).
        deadline = time.monotonic() + MARKER_TIMEOUT
        t_rdy: float | None = None
        while time.monotonic() < deadline:
            if RDY_NEEDLE in err_tap.snapshot():
                t_rdy = time.monotonic()
                break
            if proc.poll() is not None:
                break
            time.sleep(POLL_SLICE)
        if t_rdy is None:
            rc = proc.poll()
            if rc is None:
                rc = kill_group_and_reap(proc)
            out, err = out_tap.snapshot(), err_tap.snapshot()
            write_run_log(logdir, "run", argv=exec_argv, cwd=elsewhere,
                          returncode=rc, stdout=out, stderr=err,
                          events=events, env=run_env)
            note("marker-missing", f"rc={rc}")
            self.fail(f"RDY never observed within {MARKER_TIMEOUT}s "
                      f"(rc={rc}, stdout={out!r}, stderr={err!r}); the "
                      f"guest never reported a park -- NOT a pass\n"
                      f"log: {logdir}")
        assert t_rdy is not None
        note("marker", f"RDY at +{t_rdy - t0:.3f}s")

        # Tripwire: no stdout byte may precede the feed.
        pre_out = out_tap.snapshot()
        self.assertEqual(
            pre_out, b"",
            f"stdout before RDY/feed: {pre_out!r} -- ready-without-park "
            f"(stale byte or EOF stdin); the park gate did not hold\n"
            f"log: {logdir}")
        note("tripwire", "stdout empty at RDY")

        # Feed exactly one byte, only after the marker.
        t_feed = time.monotonic()
        try:
            proc.stdin.write(FEED_BYTE)
            proc.stdin.flush()
        except (OSError, ValueError) as exc:
            self.fail(f"feed failed: {exc}\nlog: {logdir}")
        note("feed", f"{FEED_BYTE!r} at +{t_feed - t0:.3f}s")

        # Post-feed stdin is no longer needed: close it (EOF-after-byte
        # is irrelevant -- the child has already woken) so no writer
        # lingers, then wait for exit. The pump threads are the SOLE
        # stdout/stderr readers (communicate() here would split bytes
        # with them); join them boundedly after the child is reaped
        # (pumps exit at EOF) and assert on the tap snapshots.
        try:
            proc.stdin.close()
        except (OSError, ValueError):
            pass
        try:
            rc = proc.wait(timeout=EXIT_TIMEOUT)
        except subprocess.TimeoutExpired:
            rc = kill_group_and_reap(proc)
            out, err = out_tap.snapshot(), err_tap.snapshot()
            write_run_log(logdir, "run", argv=exec_argv, cwd=elsewhere,
                          returncode=f"TIMEOUT(reaped={rc})", stdout=out,
                          stderr=err, events=events, env=run_env)
            self.fail(f"child did not exit within {EXIT_TIMEOUT}s after "
                      f"the feed (reaped rc={rc}) -- wakeup did not "
                      f"complete\nlog: {logdir}")
            raise AssertionError("unreachable")
        for thread in pump_threads:
            thread.join(timeout=EXIT_TIMEOUT)
        out, err = out_tap.snapshot(), err_tap.snapshot()
        note("exit", f"rc={rc}")
        write_run_log(logdir, "run", argv=exec_argv, cwd=elsewhere,
                      returncode=rc, stdout=out, stderr=err,
                      events=events, env=run_env)

        t_woke = out_tap.first_at()
        self.assertIsNotNone(t_woke, "no stdout bytes at all\n"
                                    f"log: {logdir}")
        assert t_woke is not None
        note("wakeup", f"first stdout at +{t_woke - t0:.3f}s")
        self.assertEqual(out, WAKEUP_OUT, f"stdout={out!r}\nlog: {logdir}")
        self.assertIn(RDY_NEEDLE, err, f"stderr={err!r}\nlog: {logdir}")
        self.assertEqual(proc.returncode, 0,
                         f"run rc={proc.returncode}\nlog: {logdir}")
        self.assertLess(t_rdy, t_feed, "marker/feed order\n"
                                       f"log: {logdir}")
        self.assertLessEqual(t_feed, t_woke, "feed/wakeup order\n"
                                             f"log: {logdir}")


if __name__ == "__main__":
    unittest.main()
