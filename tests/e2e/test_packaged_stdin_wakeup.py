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

Protocol (native mode has two real execution legs when run):

  00  the SAME fresh Main.hs -> pinned native GHC -O1, default non-threaded
      SELECT I/O manager -> strict live-pipe run with the protocol below.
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

Native mode also requires GHC_JVM_WAKEUP_NATIVE_GHC (the exact pinned binary)
and GHC_JVM_WAKEUP_COMPILER_PROFILE (an absolute caller-bound compiler sandbox
profile). The trusted test controller runs OUTSIDE a sandbox under the owned
complete-tree CPU/RSS/process/log/wall/host guard. Each compiler, Java probe and
native-profile-builder child gets that explicit profile; each guest gets its
own runtime profile exactly once. Never put this whole test inside a compiler
sandbox: Darwin rejects nested sandbox application. The caller binds the full
prefix/tool/profile/helper closure and checks owned-group/temp cleanup.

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
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- scripts/procgroup.py: group kill + reap parity
from agent_env import sanitize_env  # noqa: E402  -- scripts/agent_env.py: clean child env

FIXTURE_DIR = ROOT / "tests" / "e2e" / "fixtures" / "source-to-jar-demo" / "stdin-wakeup"

INSTALL_HOME = os.environ.get("GHC_JVM_WAKEUP_INSTALL_HOME")
COMPILER_MODE = os.environ.get("GHC_JVM_WAKEUP_COMPILER", "legacy")
COMPILER_NAMES = {"legacy": "jvm-unknown-java25-ghc",
                  "native": "jvm-unknown-java25-ghc"}
COMPILER_PROFILE = os.environ.get("GHC_JVM_WAKEUP_COMPILER_PROFILE")
NATIVE_GHC = os.environ.get("GHC_JVM_WAKEUP_NATIVE_GHC")
PINNED_GHC = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")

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


def compiler_argv(argv: list[str], profile: Path | None) -> list[str]:
    """Explicit compiler/control role, never inferred from argv or output."""
    return (["/usr/bin/sandbox-exec", "-f", str(profile), *argv]
            if profile is not None else list(argv))


def native_prerequisites(test: unittest.TestCase) -> tuple[Path | None, Path | None]:
    """Keep legacy optional; native proof requires both immutable bindings."""
    if COMPILER_MODE == "native" and (not COMPILER_PROFILE or not NATIVE_GHC):
        test.skipTest("SKIP (NOT ACCEPTANCE): native wakeup requires "
                      "GHC_JVM_WAKEUP_COMPILER_PROFILE and GHC_JVM_WAKEUP_NATIVE_GHC")
    profile = Path(COMPILER_PROFILE) if COMPILER_PROFILE else None
    if profile is not None:
        test.assertTrue(profile.is_absolute() and profile.is_file(),
                        "compiler profile must be an absolute existing file")
        profile = profile.resolve()
    ghc = Path(NATIVE_GHC) if COMPILER_MODE == "native" and NATIVE_GHC else None
    if ghc is not None:
        test.assertEqual(ghc, PINNED_GHC, "exact pinned native GHC required")
        test.assertTrue(ghc.is_file(), f"pinned native GHC missing: {ghc}")
    return profile, ghc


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


def jdk_home_of(java: str, logdir: Path, env: dict[str, str],
                compiler_profile: Path | None) -> Path | None:
    """The JDK's home, observed from the binary itself (never inherited)."""
    argv = compiler_argv([java, "-XshowSettings:properties", "-version"], compiler_profile)
    proc = procgroup.run(argv,
                         capture_output=True, text=True,
                         timeout=60, env=env)
    (logdir / "jdk-home.stdout.txt").write_text(proc.stdout or "",
                                                encoding="utf-8")
    (logdir / "jdk-home.stderr.txt").write_text(proc.stderr or "",
                                                encoding="utf-8")
    combined = (proc.stderr or "") + "\n" + (proc.stdout or "")
    (logdir / "jdk-home.command.txt").write_text(repr(argv), encoding="utf-8")
    for line in combined.splitlines():
        match = re.match(r"\s*java\.home\s*=\s*(.+?)\s*$", line)
        if match:
            return Path(match.group(1)).resolve()
    return None


def sandboxed_argv(test: unittest.TestCase, logdir: Path, name: str,
                   argv: list[str], cwd: Path,
                   env: dict[str, str], compiler_profile: Path | None) -> list[str]:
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
    jdk = jdk_home_of(argv[0], logdir, env, compiler_profile)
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


def native_sandboxed_argv(test: unittest.TestCase, logdir: Path, binary: Path,
                          cwd: Path, env: dict[str, str],
                          compiler_profile: Path) -> list[str]:
    """Use the existing profile/native_inputs builder in a confined child."""
    profile_path = logdir / "native-run.sb"
    script = (
        "import sys; from pathlib import Path; "
        "sys.path.insert(0, sys.argv[1]); "
        "from jvm_sandbox import profile, native_inputs; "
        "exe,work,cwd,out=map(Path,sys.argv[2:]); "
        "out.write_text(profile(work,exe,native_inputs(exe),None,literals=(cwd,)))"
    )
    argv = compiler_argv([sys.executable, "-I", "-B", "-c", script,
                          str(ROOT / "scripts"), str(binary), env["TMPDIR"],
                          str(cwd), str(profile_path)], compiler_profile)
    result = procgroup.run(argv, timeout=60, cwd=str(cwd), env=env,
                           text=False, capture_output=True)
    write_run_log(logdir, "native-profile", argv=argv, cwd=cwd,
                  returncode=result.returncode, stdout=result.stdout,
                  stderr=result.stderr, env=env)
    test.assertEqual((result.returncode, result.stdout, result.stderr), (0, b"", b""),
                     f"native profile construction failed; log: {logdir}")
    return ["/usr/bin/sandbox-exec", "-f", str(profile_path), str(binary),
            "+RTS", "-M64m", "-RTS"]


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


class NativeWakeupSetupRegression(unittest.TestCase):
    """Pure role/selector controls: no compiler, guest or child process."""

    def test_compiler_profile_is_explicit_and_preserves_tool_argv(self) -> None:
        argv = ["/owned/bin/jvm-unknown-java25-ghc", "Main.hs"]
        self.assertEqual(compiler_argv(argv, None), argv)
        self.assertEqual(compiler_argv(argv, Path("/owned/compiler.sb")),
                         ["/usr/bin/sandbox-exec", "-f", "/owned/compiler.sb", *argv])
        self.assertEqual(argv, ["/owned/bin/jvm-unknown-java25-ghc", "Main.hs"])

    def test_native_prerequisites_are_required_and_pinned(self) -> None:
        with mock.patch.dict(globals(), COMPILER_MODE="native",
                             COMPILER_PROFILE=None, NATIVE_GHC=None):
            with self.assertRaises(unittest.SkipTest):
                native_prerequisites(self)
        with mock.patch.dict(globals(), COMPILER_MODE="native",
                             COMPILER_PROFILE="/owned/compiler.sb", NATIVE_GHC=str(PINNED_GHC)), \
                mock.patch.object(Path, "is_file", return_value=True):
            self.assertEqual(native_prerequisites(self), (Path("/owned/compiler.sb"), PINNED_GHC))
            with mock.patch.dict(globals(), NATIVE_GHC="/unbound/ghc"):
                with self.assertRaises(AssertionError):
                    native_prerequisites(self)
            with mock.patch.dict(globals(), COMPILER_PROFILE="relative.sb"):
                with self.assertRaises(AssertionError):
                    native_prerequisites(self)
        with mock.patch.dict(globals(), COMPILER_MODE="legacy", COMPILER_PROFILE=None):
            self.assertEqual(native_prerequisites(self), (None, None))

    def test_native_selects_actual_canonical_command_without_python_driver(self) -> None:
        with tempfile.TemporaryDirectory(prefix="wakeup-selector-") as owned:
            home = Path(owned).resolve()
            (home / "bin").mkdir()
            (home / "bin/jvm-unknown-java25-ghc").write_bytes(b"bound native command")
            with mock.patch.dict(globals(), COMPILER_MODE="native", INSTALL_HOME=str(home)):
                self.assertEqual(need_install(self), home)
            self.assertFalse((home / "bin/jvm-unknown-java25-ghc-native").exists())
            self.assertFalse((home / "libexec/ghc-jvm/ghc_jvm.py").exists())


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
        compiler_profile, native_ghc = native_prerequisites(self)
        compiler = Path(cmd).resolve()
        compiler_sha = hashlib.sha256(compiler.read_bytes()).hexdigest()
        (logdir / "compiler-binding.txt").write_text(
            f"mode: {COMPILER_MODE}\ncommand: {compiler}\nsha256: {compiler_sha}\n", encoding="utf-8")
        bound_paths = [compiler, *([compiler_profile] if compiler_profile else []),
                       *([native_ghc] if native_ghc else [])]
        before = [(str(path), hashlib.sha256(path.read_bytes()).hexdigest()) for path in bound_paths]
        (logdir / "tool-bindings.before.txt").write_text(repr(before) + "\n", encoding="utf-8")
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
        shutil.copy(work / "Main.hs", logdir / "compile.retained-Main.hs")
        env = clean_env(tmpdir=tmp, homedir=home,
                        ghc_jvm_home=install_home if COMPILER_MODE == "legacy" else None)

        native_output: bytes | None = None
        if native_ghc is not None:
            assert compiler_profile is not None
            obj = work / "native objects"
            obj.mkdir()
            binary = work / "wakeup-native"
            # Raw waitRead# requires the non-threaded SELECT I/O manager.
            # Do not use -threaded or substitute a high-level wait wrapper.
            native_argv = compiler_argv(
                [str(native_ghc), "--make", "-O1", "-fforce-recomp", "-rtsopts",
                 str(work / "Main.hs"), "-outputdir", str(obj), "-o", str(binary)],
                compiler_profile)
            note("native-compile-start", str(native_ghc))
            native_cpl = procgroup.run(native_argv, timeout=COMPILE_TIMEOUT,
                                       cwd=str(work), env=env, text=False,
                                       capture_output=True)
            write_run_log(logdir, "native-compile", argv=native_argv, cwd=work,
                          returncode=native_cpl.returncode, stdout=native_cpl.stdout,
                          stderr=native_cpl.stderr, env=env)
            note("native-compile-rc", str(native_cpl.returncode))
            self.assertEqual(native_cpl.returncode, 0, f"native compile failed; log: {logdir}")
            self.assertTrue(binary.is_file(), f"native binary missing; log: {logdir}")
            shutil.copy(binary, logdir / "native.retained-executable")
            native_log = logdir / "native live pipe"
            native_log.mkdir()
            native_exec = native_sandboxed_argv(self, native_log, binary, work, env, compiler_profile)
            native_output, _ = self._live_pipe_run(native_log, native_exec, work, env, [], time.monotonic())

        note("compile-start", cmd)
        compile_argv = compiler_argv([cmd, "Main.hs"], compiler_profile)
        cpl = procgroup.run(compile_argv, timeout=COMPILE_TIMEOUT,
                            cwd=str(work), env=env, text=False,
                            capture_output=True)
        assert isinstance(cpl.stdout, bytes) and isinstance(cpl.stderr, bytes)
        write_run_log(logdir, "compile", argv=compile_argv, cwd=work,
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
                                   run_env, compiler_profile)
        actual = self._live_pipe_run(logdir, exec_argv, elsewhere, run_env, events, t0)
        if native_output is not None:
            self.assertEqual(actual[0], native_output,
                             "copied JAR differs from the same fresh native source")
        after = [(str(path), hashlib.sha256(path.read_bytes()).hexdigest()) for path in bound_paths]
        (logdir / "tool-bindings.after.txt").write_text(repr(after) + "\n", encoding="utf-8")
        self.assertEqual(before, after, "bound compiler/profile/native GHC changed")
        self.assertEqual((work / "Main.hs").read_bytes(), src.read_bytes(),
                         "same fresh source changed across native/JVM compilation")

    def _live_pipe_run(self, logdir: Path, exec_argv: list[str], elsewhere: Path,
                       run_env: dict[str, str], events: list[str], t0: float
                       ) -> tuple[bytes, bytes]:
        """The SAME park/open-pipe/feed assertions for native and copied JAR."""
        def note(kind: str, detail: str = "") -> None:
            events.append(f"{time.monotonic() - t0:9.3f}s {kind}"
                          + (f" {detail}" if detail else ""))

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
        return out, err


if __name__ == "__main__":
    unittest.main()
