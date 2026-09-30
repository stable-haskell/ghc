# SPDX-License-Identifier: Apache-2.0
"""Device v3: each shim against the pinned native oracle.

For every ADR 0015 version-3 row, a Haskell probe built by the pinned GHC
(-O0 and -O1, threaded RTS) runs next to the matching ghcjvm.rts.DeviceCheck
probe verb (DeviceWrite, DeviceTty, DevicePoll, DeviceLocale,
DeviceThreads, DeviceErrno) under IDENTICAL redirections, and the two
outputs must be byte-identical. The probes print the same line format; the
write probes emit the same marker bytes on the same fds.

Runs are argv-style with timeouts (no shell). The sandbox helper cannot wire
the varied stdin/stdout wirings this differential needs (empty live pipe,
data pipe, /dev/null, pty, mixed redirection) or the per-case locale
environment, so this module drives subprocess.Popen directly with a
sanitized environment (scripts/agent_env.py); the native binaries are built
from committed fixtures by the pinned oracle. No network is involved.

One documented version-3 boundary is asserted as an explicit (native,
java) pair, marked BOUNDARY: read-poll of an EOF stdin (/dev/null answers
0 on Java where C answers 1). isatty per-fd accuracy in mixed
terminal/pipe cases is TARGET-DEFINED by the operator decision of
2026-09-29 (heuristic, no subprocess): exact on Linux via
/proc/self/fd link targets, approximate on macOS via the process-wide
System.console() bit after the exact seekability probe. Mixed-case
differentials pin both sides and classify the divergence
target-defined, not a failure (INV-TEST-002).
"""

from __future__ import annotations

import contextlib
import errno as host_errno
import importlib.util
import json
import os
import pty
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
FIXTURES = ROOT / "tests" / "conformance" / "device_v3"

LEVELS = ("-O0", "-O1")
LOCALE_ENVS = ("C.UTF-8", "C", "POSIX", "en_US.UTF-8", "en_SG.ISO8859-1", "en_US.US-ASCII", None)

# The Java heuristic consults /proc/self/fd link targets where they exist
# (Linux: exact per fd) and falls back to the process-wide
# System.console() bit elsewhere (macOS: approximate in mixed cases).
HAS_PROC_FD = Path("/proc/self/fd").is_dir()


def load_module(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    module = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


def oracle_ghc(root: Path) -> Path:
    manifest = json.loads((root / "artifacts" / "native-ghc" / "manifest.json").read_text(encoding="utf-8"))
    return Path(manifest["nix_output_path"]) / "bin" / "ghc"


def build_root() -> Path:
    raw = os.environ.get("BUILD_ROOT")
    if raw:
        p = Path(raw)
        return p if p.is_absolute() else ROOT / p
    return ROOT / ".build"


def _close_stderr_before_exec() -> None:
    """preexec_fn for run_pty_stderr_closed: close fd 2 in the child."""
    try:
        os.close(2)
    except OSError:
        pass


class Runner:
    """Argv-style bounded runs with a sanitized environment."""

    def __init__(self, agent_env) -> None:
        self.agent_env = agent_env

    def env(self, extra: dict[str, str] | None = None, drop: tuple[str, ...] = ()) -> dict[str, str]:
        e = self.agent_env.sanitize_env()
        for key in drop:
            e.pop(key, None)
        if extra:
            e.update(extra)
        return e

    def run(self, argv: list[str], stdin=None, env=None, timeout: int = 60, cwd=None):
        proc = subprocess.Popen(
            argv,
            stdin=stdin,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            env=env if env is not None else self.env(),
            cwd=cwd,
            start_new_session=True,
        )
        try:
            out, err = proc.communicate(timeout=timeout)
        except subprocess.TimeoutExpired:
            proc.kill()
            out, err = proc.communicate()
            raise AssertionError(f"timed out: {argv}")
        return proc.returncode, out, err

    def run_pty(self, argv: list[str], env=None, timeout: int = 60) -> tuple[int, bytes]:
        """Run with stdin/stdout/stderr all on one pty; CR/LF normalised."""
        master, slave = pty.openpty()
        proc = subprocess.Popen(
            argv,
            stdin=slave,
            stdout=slave,
            stderr=slave,
            env=env if env is not None else self.env(),
            close_fds=True,
        )
        os.close(slave)
        out = b""
        try:
            while True:
                try:
                    chunk = os.read(master, 65536)
                except OSError:
                    break
                if not chunk:
                    break
                out += chunk
        finally:
            os.close(master)
        try:
            rc = proc.wait(timeout=timeout)
        except subprocess.TimeoutExpired:
            proc.kill()
            raise AssertionError(f"pty timed out: {argv}")
        return rc, out.replace(b"\r\n", b"\n")

    def run_pty_stderr_closed(
        self, argv: list[str], env=None, timeout: int = 60
    ) -> tuple[int, bytes]:
        """Run with stdin/stdout on one pty and fd 2 closed before exec.

        Mirrors run_pty, except stderr is closed in the child (via
        preexec_fn, after the stdio wiring, before exec) instead of
        sharing the pty: the probes report on stdout, so closing fd 2
        loses nothing. CR/LF normalised. Returns (rc, pty bytes).
        """
        master, slave = pty.openpty()
        proc = subprocess.Popen(
            argv,
            stdin=slave,
            stdout=slave,
            stderr=subprocess.PIPE,
            env=env if env is not None else self.env(),
            close_fds=True,
            preexec_fn=_close_stderr_before_exec,
        )
        os.close(slave)
        assert proc.stderr is not None
        try:
            out = b""
            try:
                while True:
                    try:
                        chunk = os.read(master, 65536)
                    except OSError:
                        break
                    if not chunk:
                        break
                    out += chunk
            finally:
                os.close(master)
            try:
                rc = proc.wait(timeout=timeout)
            except subprocess.TimeoutExpired:
                proc.kill()
                raise AssertionError(f"pty timed out: {argv}")
            rest = proc.stderr.read()
        finally:
            proc.stderr.close()
        if rest != b"":
            raise AssertionError(f"child stderr not empty: {rest!r}")
        return rc, out.replace(b"\r\n", b"\n")

    def run_pty_wiring(
        self,
        argv: list[str],
        stdin,
        stdout,
        stderr,
        env=None,
        timeout: int = 60,
    ) -> tuple[int, bytes]:
        """Single-pty run with per-fd wiring.

        Each of stdin/stdout/stderr is "pty" (the shared pty slave),
        "null" (/dev/null), or an open binary file (redirection target;
        the caller reads it back). Returns (rc, pty bytes, CR/LF
        normalised); the probes print their report on stdout wherever it
        points, so a file-wired stdout leaves the pty silent.
        """
        master, slave = pty.openpty()

        def wire(which):
            if which == "pty":
                return slave
            if which == "null":
                return subprocess.DEVNULL
            return which

        proc = subprocess.Popen(
            argv,
            stdin=wire(stdin),
            stdout=wire(stdout),
            stderr=wire(stderr),
            env=env if env is not None else self.env(),
            close_fds=True,
        )
        os.close(slave)
        out = b""
        try:
            while True:
                try:
                    chunk = os.read(master, 65536)
                except OSError:
                    break
                if not chunk:
                    break
                out += chunk
        finally:
            os.close(master)
        try:
            rc = proc.wait(timeout=timeout)
        except subprocess.TimeoutExpired:
            proc.kill()
            raise AssertionError(f"pty timed out: {argv}")
        return rc, out.replace(b"\r\n", b"\n")


    def run_matrix(
        self,
        argv: list[str],
        stdin: str,
        stdout: str,
        stderr: str,
        env=None,
        timeout: int = 60,
    ) -> tuple[int, bytes, bytes | None, bytes | None]:
        """Run with per-fd wiring; one pty shared by the pty-wired fds.

        Each spec is "pty" (the shared pty slave), "pipe" (a fresh
        os.pipe: stdin passes the read end with the writer held open,
        stdout/stderr pass the write end and are read back), "file" (a
        fresh temporary file, read back), or "null" (/dev/null).
        Returns (rc, out, err, pty) where out is the child-stdout bytes
        from wherever stdout points (pty bytes CR/LF normalised), err is
        the child-stderr capture (None when stderr shares the pty, where
        the two mix; the isatty probe never writes to stderr), and pty
        is the raw pty-master capture (None when no fd uses the pty).
        """
        master, slave = -1, -1
        if "pty" in (stdin, stdout, stderr):
            master, slave = pty.openpty()
        stdin_pipe = os.pipe() if stdin == "pipe" else None
        stdout_pipe = os.pipe() if stdout == "pipe" else None
        stderr_pipe = os.pipe() if stderr == "pipe" else None
        stdin_file = tempfile.TemporaryFile() if stdin == "file" else None
        stdout_file = tempfile.TemporaryFile() if stdout == "file" else None
        stderr_file = tempfile.TemporaryFile() if stderr == "file" else None

        def wire(which: str, spec: str):
            if spec == "pty":
                return slave
            if spec == "null":
                return subprocess.DEVNULL
            if spec == "pipe":
                ends = {"stdin": stdin_pipe, "stdout": stdout_pipe, "stderr": stderr_pipe}[which]
                assert ends is not None
                r, w = ends
                return r if which == "stdin" else w
            files = {"stdin": stdin_file, "stdout": stdout_file, "stderr": stderr_file}[which]
            assert files is not None
            return files

        proc = subprocess.Popen(
            argv,
            stdin=wire("stdin", stdin),
            stdout=wire("stdout", stdout),
            stderr=wire("stderr", stderr),
            env=env if env is not None else self.env(),
            close_fds=True,
        )
        if slave != -1:
            os.close(slave)
        # The parent keeps only the ends it reads or holds: stdin's
        # writer stays open for the run; stdout/stderr writers close now.
        if stdin_pipe is not None:
            os.close(stdin_pipe[0])
        for ends in (stdout_pipe, stderr_pipe):
            if ends is not None:
                os.close(ends[1])
        out_master = b""
        if master != -1:
            try:
                while True:
                    try:
                        chunk = os.read(master, 65536)
                    except OSError:
                        break
                    if not chunk:
                        break
                    out_master += chunk
            finally:
                os.close(master)
        try:
            rc = proc.wait(timeout=timeout)
        except subprocess.TimeoutExpired:
            proc.kill()
            raise AssertionError(f"matrix timed out: {argv}")
        finally:
            if stdin_pipe is not None:
                os.close(stdin_pipe[1])
        out_master = out_master.replace(b"\r\n", b"\n")

        def read_pipe(ends) -> bytes:
            assert ends is not None
            r, _ = ends
            chunks = b""
            try:
                while True:
                    chunk = os.read(r, 65536)
                    if not chunk:
                        break
                    chunks += chunk
            except OSError:
                pass
            finally:
                os.close(r)
            return chunks

        def read_file(f) -> bytes:
            assert f is not None
            try:
                f.seek(0)
                return f.read()
            finally:
                f.close()

        if stdout == "pty":
            out = out_master
        elif stdout == "pipe":
            out = read_pipe(stdout_pipe)
        elif stdout == "file":
            out = read_file(stdout_file)
        else:
            out = b""
        if stderr == "pty":
            err: bytes | None = None
        elif stderr == "pipe":
            err = read_pipe(stderr_pipe)
        elif stderr == "file":
            err = read_file(stderr_file)
        else:
            err = b""
        for f in (stdin_file,):
            if f is not None:
                f.close()
        return rc, out, err, (out_master if master != -1 else None)


    def run_gated_pty_stdin(
        self,
        argv: list[str],
        env=None,
        timeout: int = 60,
    ) -> tuple[int, bytes, bytes, bytes]:
        """Gated probe run with pty stdin; stdout/stderr piped.

        Writes b"hello\\n" to the pty master (it sits in the slave
        input queue; the probe only polls), reads the one-line gate on
        stderr, then drains stdout to EOF. Returns (rc, gate, out,
        rest). Mirrors DeviceCheck forkGated line for line.
        """
        master, slave = pty.openpty()
        proc = subprocess.Popen(
            argv,
            stdin=slave,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            env=env if env is not None else self.env(),
            close_fds=True,
        )
        os.close(slave)
        assert proc.stderr is not None and proc.stdout is not None
        os.write(master, b"hello\n")
        try:
            gate = proc.stderr.readline()
            out = proc.stdout.read()
            try:
                rc = proc.wait(timeout=timeout)
            except subprocess.TimeoutExpired:
                proc.kill()
                raise AssertionError(f"gated timed out: {argv}")
            rest = proc.stderr.read()
        finally:
            proc.stdout.close()
            proc.stderr.close()
            os.close(master)
        return rc, gate, out, rest


class ProbeBed:
    """Module-singleton bed: oracle GHC, Java, and build-once native probes."""

    def __init__(self) -> None:
        sys.path.insert(0, str(SCRIPTS))
        self.procgroup = load_module("procgroup_dv3", SCRIPTS / "procgroup.py")
        agent_env = load_module("agent_env_dv3", SCRIPTS / "agent_env.py")
        self.runner = Runner(agent_env)
        self.ghc = oracle_ghc(ROOT)
        assert self.ghc.is_file(), f"oracle ghc missing: {self.ghc}"
        java_home = os.environ.get("JAVA_HOME")
        assert java_home, "JAVA_HOME is not set"
        self.java = str(Path(java_home) / "bin" / "java")
        br = build_root()
        rts, rts_test = br / "jvm" / "rts", br / "jvm" / "rts-test"
        assert rts.is_dir(), f"RTS classes missing: {rts} (run make rts-build-fast rts-test-build-fast)"
        assert rts_test.is_dir(), f"RTS test classes missing: {rts_test}"
        self.cp = os.pathsep.join([str(rts), str(rts_test)])
        self.work = Path(tempfile.mkdtemp(prefix="device-v3-"))
        self.progs: dict[tuple[str, str], Path] = {}
        for name in ("ProbeWrite", "ProbeTty", "ProbePoll", "ProbeLocale", "ProbeThreads",
                     "ProbeBroken", "ProbeEpipeExit", "ProbePartial"):
            for level in LEVELS:
                self.progs[(name, level)] = self._build(name, level)

    def _build(self, name: str, level: str) -> Path:
        outdir = self.work / f"{name}-{level}"
        outdir.mkdir(parents=True, exist_ok=True)
        shutil.copy(FIXTURES / f"{name}.hs", outdir / f"{name}.hs")
        prog = outdir / "prog"
        build = self.procgroup.run(
            [str(self.ghc), "--make", level, "-threaded", "-outputdir", "out", "-o", str(prog), f"{name}.hs"],
            cwd=outdir,
            timeout=180,
            env=self.runner.env(),
        )
        assert build.returncode == 0, f"{name} {level} build failed\n{build.stderr}"
        return prog

    def cleanup(self) -> None:
        shutil.rmtree(self.work, ignore_errors=True)


_BED: ProbeBed | None = None


def bed() -> ProbeBed:
    global _BED
    if _BED is None:
        _BED = ProbeBed()
        import atexit

        atexit.register(_BED.cleanup)
    return _BED


class DifferentialBase(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.bed = bed()
        cls.runner = cls.bed.runner
        cls.progs = cls.bed.progs
        cls.java = cls.bed.java
        cls.cp = cls.bed.cp

    def java_probe(self, op: str, stdin=None, env=None, timeout: int = 60):
        return self.runner.run(
            [self.java, "-Xmx1g", "-cp", self.cp, "ghcjvm.rts.DeviceCheck", "probe", op],
            stdin=stdin,
            env=env,
            timeout=timeout,
        )

    @contextlib.contextmanager
    def empty_pipe(self):
        """A live pipe with no data: read end for the child, writer reaped after."""
        writer = subprocess.Popen(
            ["/bin/sleep", "120"], stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, start_new_session=True
        )
        assert writer.stdout is not None
        try:
            yield writer.stdout
        finally:
            writer.stdout.close()
            writer.kill()
            writer.wait(timeout=60)


class WriteDifferential(DifferentialBase):
    def test_fd_routing_bytes_and_errno_match(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                nrc, nout, nerr = self.runner.run(
                    [str(self.progs[("ProbeWrite", level)])], stdin=subprocess.DEVNULL
                )
                jrc, jout, jerr = self.java_probe("write", stdin=subprocess.DEVNULL)
                self.assertEqual(nrc, 0)
                self.assertEqual(jrc, 0)
                self.assertEqual(jout, nout)
                self.assertEqual(jerr, nerr)
                self.assertEqual(nout, b"out\nfd=99 ret=-1 errno=9\nfd=1 ret=4 errno=9\nfd=2 ret=4 errno=9\n")
                self.assertEqual(nerr, b"err\n")

    def broken_argv(self, level: str) -> tuple[list[str], list[str]]:
        native = [str(self.progs[("ProbeBroken", level)])]
        java = [self.java, "-Xmx1g", "-cp", self.cp, "ghcjvm.rts.DeviceCheck", "probe", "write-broken"]
        return native, java

    def run_stdout_gone(self, argv: list[str], env) -> tuple[int, bytes]:
        """Stdout into a pipe with no reader; returns (rc, stderr bytes).

        The read end is closed before spawn, so the first write fails
        (EPIPE on both runtimes: GHC and the JVM both ignore SIGPIPE).
        The probes report (ret, errno) on stderr, which is captured.
        """
        r, w = os.pipe()
        os.close(r)
        try:
            proc = subprocess.Popen(
                argv,
                stdin=subprocess.DEVNULL,
                stdout=w,
                stderr=subprocess.PIPE,
                env=env,
                close_fds=True,
            )
            try:
                _, err = proc.communicate(timeout=60)
            except subprocess.TimeoutExpired:
                proc.kill()
                _, err = proc.communicate()
                raise AssertionError(f"timed out: {argv}")
            return proc.returncode, err
        finally:
            os.close(w)

    def run_stdout_full_nonblocking(self, argv: list[str], env) -> tuple[int, bytes]:
        """Stdout into a full nonblocking pipe; returns (rc, stderr bytes).

        The pipe is filled to EAGAIN before spawn and nobody reads it, so
        the first write fails with EAGAIN on both runtimes.
        """
        r, w = os.pipe()
        os.set_blocking(w, False)
        chunk = b"x" * 65536
        try:
            while True:
                os.write(w, chunk)
        except BlockingIOError:
            pass
        try:
            proc = subprocess.Popen(
                argv,
                stdin=subprocess.DEVNULL,
                stdout=w,
                stderr=subprocess.PIPE,
                env=env,
                close_fds=True,
            )
            try:
                _, err = proc.communicate(timeout=60)
            except subprocess.TimeoutExpired:
                proc.kill()
                _, err = proc.communicate()
                raise AssertionError(f"timed out: {argv}")
            return proc.returncode, err
        finally:
            os.close(w)
            os.close(r)

    def run_stdout_empty_nonblocking(self, argv: list[str], env) -> tuple[int, bytes, bytes]:
        """Stdout into an empty nonblocking pipe; returns (rc, stderr, drained stdout).

        Two fixed writes larger than half the pipe capacity force the
        second write to be accepted partially: the call reports a short
        count, not -1. The probes report each (ret, errno) on stderr,
        which is captured; the pipe itself is drained after exit so the
        test can prove the accepted bytes arrived exactly once.
        """
        r, w = os.pipe()
        os.set_blocking(w, False)
        try:
            try:
                proc = subprocess.Popen(
                    argv,
                    stdin=subprocess.DEVNULL,
                    stdout=w,
                    stderr=subprocess.PIPE,
                    env=env,
                    close_fds=True,
                )
                try:
                    _, err = proc.communicate(timeout=60)
                except subprocess.TimeoutExpired:
                    proc.kill()
                    _, err = proc.communicate()
                    raise AssertionError(f"timed out: {argv}")
                rc = proc.returncode
            finally:
                os.close(w)
            # The child has exited and our write end is closed: drain to EOF.
            data = b""
            while True:
                chunk = os.read(r, 65536)
                if not chunk:
                    break
                data += chunk
            return rc, err, data
        finally:
            os.close(r)

    def test_partial_write_short_count_matches(self) -> None:
        # DVF-3: two 40000-byte writes into an empty nonblocking pipe
        # (capacity 65536). The second is accepted partially: native
        # write(2) returns the short count 25536 with errno preserved
        # (EBADF from the bad-first write), and Java must report exactly
        # that. Returning -1 would make the Haskell retry layer re-send
        # the whole buffer, duplicating the accepted bytes. Pipe
        # capacity 65536 and the exact want bytes are measured on
        # Darwin; the Linux re-measure is owed with the strerror/EDQUOT
        # items (see the fix3 evidence notes).
        want = b"call=0 ret=40000 errno=9\ncall=1 ret=25536 errno=9\n"
        for level in LEVELS:
            with self.subTest(level=level):
                native = [str(self.progs[("ProbePartial", level)])]
                java = [self.java, "-Xmx1g", "-cp", self.cp,
                        "ghcjvm.rts.DeviceCheck", "probe", "write-partial"]
                env = self.runner.env()
                nrc, nerr, ndata = self.run_stdout_empty_nonblocking(native, env)
                jrc, jerr, jdata = self.run_stdout_empty_nonblocking(java, env)
                self.assertEqual((nrc, jrc), (0, 0))
                self.assertEqual(jerr, nerr)
                self.assertEqual(nerr, want)
                # End-to-end no-duplication: the pipe holds exactly the
                # sum of the reported counts (40000 + 25536), all 'x'
                # (both probes fill with 120), on both sides.
                self.assertEqual(ndata, b"x" * (40000 + 25536))
                self.assertEqual(jdata, ndata)

    def test_broken_pipe_errno_matches(self) -> None:
        # DV-2: a write into a readerless pipe is EPIPE (32) natively;
        # GHC's TopHandler exits 0 silently on exactly this error, so the
        # Java row must report 32, not the old blanket EBADF. Both probes
        # survive (no SIGPIPE kill) and name the same (ret, errno).
        for level in LEVELS:
            with self.subTest(level=level):
                native, java = self.broken_argv(level)
                env = self.runner.env()
                nrc, nerr = self.run_stdout_gone(native, env)
                jrc, jerr = self.run_stdout_gone(java, env)
                self.assertEqual((nrc, jrc), (0, 0))
                self.assertEqual(jerr, nerr)
                self.assertEqual(nerr, b"fd=1 ret=-1 errno=32\n")

    def test_eagain_errno_matches(self) -> None:
        # DV-7: a write into a full nonblocking pipe is EAGAIN on both
        # runtimes; the Haskell layer waits and retries, so the shim
        # returns -1 without blocking. EAGAIN is platform-valued (11 on
        # Linux, 35 on Darwin); both sides must name the host value.
        want = f"fd=1 ret=-1 errno={host_errno.EAGAIN}\n".encode("ascii")
        for level in LEVELS:
            with self.subTest(level=level):
                native, java = self.broken_argv(level)
                env = self.runner.env()
                nrc, nerr = self.run_stdout_full_nonblocking(native, env)
                jrc, jerr = self.run_stdout_full_nonblocking(java, env)
                self.assertEqual((nrc, jrc), (0, 0))
                self.assertEqual(jerr, nerr)
                self.assertEqual(nerr, want)

    def pipe_buf(self) -> int:
        """The host PIPE_BUF for pipes (512 on Darwin, 4096 on Linux)."""
        r, w = os.pipe()
        try:
            return os.fpathconf(w, "PC_PIPE_BUF")
        finally:
            os.close(r)
            os.close(w)

    def fill_leave_free(self, free: int) -> tuple[int, int, int]:
        """A nonblocking pipe filled to capacity minus `free`.

        Returns (read fd, write fd, total capacity). The pipe holds
        `total - free` fill bytes (b'f'); `free` bytes are free. The
        caller owns both fds.
        """
        r, w = os.pipe()
        os.set_blocking(w, False)
        total = 0
        chunk = b"f" * 65536
        try:
            while True:
                total += os.write(w, chunk)
        except BlockingIOError:
            pass
        assert total >= free, f"pipe too small: {total} < {free}"
        got = b""
        while len(got) < free:
            piece = os.read(r, free - len(got))
            if not piece:
                break
            got += piece
        assert len(got) == free, f"pre-drain short: {len(got)} != {free}"
        return r, w, total

    def native_atom(self, free: int, n: int) -> tuple[int, int, bytes]:
        """One native write(2) of n bytes with `free` free; returns (ret, errno, new)."""
        r, w, total = self.fill_leave_free(free)
        try:
            try:
                ret = os.write(w, b"x" * n)
                err = 0
            except BlockingIOError as ex:
                ret = -1
                err = ex.errno if ex.errno is not None else host_errno.EAGAIN
        finally:
            try:
                os.close(w)
            except OSError:
                pass
        data = b""
        while True:
            piece = os.read(r, 65536)
            if not piece:
                break
            data += piece
        os.close(r)
        new = data[total - free :]
        assert data[: total - free] == b"f" * (total - free), "fill corrupted"
        return ret, err, new

    def java_atom(self, free: int, n: int) -> tuple[int, int, bytes]:
        """One DeviceAtom write of n bytes with `free` free; returns (ret, errno, new)."""
        r, w, total = self.fill_leave_free(free)
        try:
            proc = subprocess.Popen(
                [self.java, "-Xmx1g", "-cp", self.cp, "ghcjvm.rts.DeviceAtom", str(n)],
                stdin=subprocess.DEVNULL,
                stdout=w,
                stderr=subprocess.PIPE,
                env=self.runner.env(),
                close_fds=True,
            )
            try:
                _, errb = proc.communicate(timeout=60)
            except subprocess.TimeoutExpired:
                proc.kill()
                _, errb = proc.communicate()
                raise AssertionError(f"DeviceAtom timed out: free={free} n={n}")
            self.assertEqual(proc.returncode, 0, errb)
            report = errb.decode("ascii")
            ret = int(report.split("ret=")[1].split()[0])
            err = int(report.split("errno=")[1].split()[0])
        finally:
            try:
                os.close(w)
            except OSError:
                pass
        data = b""
        while True:
            piece = os.read(r, 65536)
            if not piece:
                break
            data += piece
        os.close(r)
        new = data[total - free :]
        self.assertEqual(data[: total - free], b"f" * (total - free), "fill corrupted")
        return ret, err, new

    def test_pipe_atomicity_matches(self) -> None:
        # DV5-1: POSIX pipe-write atomicity. A nonblocking pipe with room
        # < n <= PIPE_BUF answers -1/EAGAIN with nothing written (a single
        # write(2)); n > PIPE_BUF may land a prefix. The byte-wise tip
        # wrote a 100-byte prefix where C writes nothing; the worker owns
        # one FileChannel.write per call again. PIPE_BUF is host-valued.
        # DV6-6: Linux accounts pipe space in page slots: draining a
        # partial page frees no slot, so the old sub-page prefix wants
        # ((300, 200), (100, pipebuf + 100)) fail natively on Linux with
        # -1/EAGAIN (confirmed on Linux: pipebuf 4096, pagesz 4096). The
        # prefix cases therefore drain whole host pages, which frees
        # exactly that many bytes on both byte accounting (Darwin) and
        # page-slot accounting (Linux); the wants derive from the host
        # page size. The failure cases keep sub-page drains: on Linux no
        # slot frees (still full), on Darwin 100 bytes free, and both
        # answer -1/EAGAIN for n <= PIPE_BUF either way.
        pipebuf = self.pipe_buf()
        pagesz = os.sysconf("SC_PAGE_SIZE")
        cases = [
            # (free, n, want_ret, want_errno, want_new_len)
            (100, 200, -1, host_errno.EAGAIN, 0),
            (100, pipebuf, -1, host_errno.EAGAIN, 0),
            (2 * pagesz, pagesz, pagesz, 0, pagesz),
            (pagesz, pagesz + 100, pagesz, 0, pagesz),
        ]
        for free, n, want_ret, want_err, want_new in cases:
            with self.subTest(free=free, n=n, pipebuf=pipebuf):
                nret, nerr, nnew = self.native_atom(free, n)
                self.assertEqual((nret, nerr), (want_ret, want_err))
                self.assertEqual(nnew, b"x" * want_new)
                jret, jerr, jnew = self.java_atom(free, n)
                self.assertEqual((jret, jerr), (want_ret, want_err))
                self.assertEqual(jnew, b"x" * want_new)
                self.assertEqual((jret, jerr, jnew), (nret, nerr, nnew))

    def run_stdout_pty_hangup(self, argv: list[str], env) -> tuple[int, bytes]:
        """Stdout on a pty slave whose master is already closed.

        Returns (rc, stderr bytes). No controlling terminal is attached,
        so no SIGHUP is delivered; the first write fails with EIO on
        both runtimes. The probes report (ret, errno) on stderr, which
        is captured.
        """
        master, slave = pty.openpty()
        os.close(master)
        try:
            proc = subprocess.Popen(
                argv,
                stdin=subprocess.DEVNULL,
                stdout=slave,
                stderr=subprocess.PIPE,
                env=env,
                close_fds=True,
            )
            try:
                _, err = proc.communicate(timeout=60)
            except subprocess.TimeoutExpired:
                proc.kill()
                _, err = proc.communicate()
                raise AssertionError(f"timed out: {argv}")
            return proc.returncode, err
        finally:
            os.close(slave)

    def test_pty_hangup_errno_matches(self) -> None:
        # DVF-2: stdout on a pty slave whose master went away. Native
        # write(2) fails with EIO (5), never EPIPE: GHC reports the error
        # instead of exiting 0 silently, so Java must name 5 as well.
        for level in LEVELS:
            with self.subTest(level=level):
                native, java = self.broken_argv(level)
                env = self.runner.env()
                nrc, nerr = self.run_stdout_pty_hangup(native, env)
                jrc, jerr = self.run_stdout_pty_hangup(java, env)
                self.assertEqual((nrc, jrc), (0, 0))
                self.assertEqual(jerr, nerr)
                self.assertEqual(nerr, b"fd=1 ret=-1 errno=5\n")

    def test_epipe_stdout_top_handler_oracle(self) -> None:
        # Native-only oracle pin (no Java counterpart can run Haskell): a
        # 200 KiB stdout write into `head -c0` exits 0 with silent stderr.
        # This is the GHC rule the EPIPE mapping exists to serve: with
        # EBADF the same program would report and exit 1.
        head = shutil.which("head")
        assert head, "head missing from PATH"
        for level in LEVELS:
            with self.subTest(level=level):
                env = self.runner.env()
                writer = subprocess.Popen(
                    [str(self.progs[("ProbeEpipeExit", level)])],
                    stdout=subprocess.PIPE,
                    stderr=subprocess.PIPE,
                    env=env,
                    start_new_session=True,
                )
                reader = subprocess.Popen(
                    [head, "-c0"],
                    stdin=writer.stdout,
                    stdout=subprocess.DEVNULL,
                    stderr=subprocess.PIPE,
                    env=env,
                    start_new_session=True,
                )
                assert writer.stdout is not None
                writer.stdout.close()
                werr = writer.communicate(timeout=60)[1]
                rerr = reader.communicate(timeout=60)[1]
                self.assertEqual(writer.returncode, 0)
                self.assertEqual(werr, b"")
                self.assertEqual(reader.returncode, 0)
                self.assertEqual(rerr, b"")


    def test_lock_wait_interrupt_pty_stdin_readable(self) -> None:
        # DV3F3-1: the lock-wait reproducer with pty stdin. Same probe
        # as the DeviceCheck gated check (A fills the stdout pipe, B is
        # interrupted while BLOCKED on the channel monitor, the parent
        # drains after the "blocked" gate): fd 1 survives (B's and
        # main's bytes land) and the pty stdin stays readable (ready=1
        # with "hello" queued on the master). Java-only (no C
        # counterpart for a JVM monitor shape): one run, no levels.
        env = self.runner.env()
        rc, gate, out, rest = self.runner.run_gated_pty_stdin(
            [self.java, "-Xmx1g", "-cp", self.cp,
             "ghcjvm.rts.DeviceCheck", "probe", "write-lock-interrupt"],
            env=env,
        )
        self.assertEqual(rc, 0)
        self.assertEqual(gate, b"blocked\n")
        self.assertEqual(out, b"A" * 262144 + b"B\n" + b"M\n")
        self.assertEqual(
            rest,
            b"A=262144 B=2 eB=0 bstate=BLOCKED flag=1 main-w3=2 main-e=0 ready=1\n",
        )


class IsattyDifferential(DifferentialBase):
    def test_piped_fds_match(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                nrc, nout, nerr = self.runner.run(
                    [str(self.progs[("ProbeTty", level)])], stdin=subprocess.DEVNULL
                )
                jrc, jout, jerr = self.java_probe("isatty", stdin=subprocess.DEVNULL)
                self.assertEqual((nrc, jrc), (0, 0))
                self.assertEqual(jout, nout)
                self.assertEqual(nout, b"fd=99 ret=0 errno=9\nfd=0 ret=0 errno=25\nfd=1 ret=0 errno=25\nfd=2 ret=0 errno=25\n")
                self.assertEqual(nerr, b"")
                self.assertEqual(jerr, b"")

    def test_pty_fds_match(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                nrc, nout = self.runner.run_pty([str(self.progs[("ProbeTty", level)])])
                jrc, jout = self.runner.run_pty(
                    [self.java, "-Xmx1g", "-cp", self.cp, "ghcjvm.rts.DeviceCheck", "probe", "isatty"]
                )
                self.assertEqual((nrc, jrc), (0, 0))
                self.assertEqual(jout, nout)
                self.assertEqual(
                    nout, b"fd=99 ret=0 errno=9\nfd=0 ret=1 errno=9\nfd=1 ret=1 errno=9\nfd=2 ret=1 errno=9\n"
                )

    def test_pty_stderr_redirected_matches(self) -> None:
        # DV-1: pty stdin/stdout with 2>file. Native answers per fd (fd 2
        # is a regular file: 0); the seekability probe makes Java agree on
        # every cell, so the two outputs are byte-identical. The old
        # console-only code answered 1 for fd 2 here.
        for level in LEVELS:
            with self.subTest(level=level):
                with tempfile.TemporaryFile() as nerr, tempfile.TemporaryFile() as jerr:
                    nrc, nout = self.runner.run_pty_wiring(
                        [str(self.progs[("ProbeTty", level)])], "pty", "pty", nerr
                    )
                    jrc, jout = self.runner.run_pty_wiring(
                        [self.java, "-Xmx1g", "-cp", self.cp,
                         "ghcjvm.rts.DeviceCheck", "probe", "isatty"],
                        "pty", "pty", jerr,
                    )
                    nerr.seek(0)
                    jerr.seek(0)
                    self.assertEqual(nerr.read(), b"")
                    self.assertEqual(jerr.read(), b"")
                self.assertEqual((nrc, jrc), (0, 0))
                self.assertEqual(jout, nout)
                self.assertEqual(
                    nout, b"fd=99 ret=0 errno=9\nfd=0 ret=1 errno=9\nfd=1 ret=1 errno=9\nfd=2 ret=0 errno=25\n"
                )

    # The three-fd matrix: (stdin, stdout, stderr) wirings. On Linux
    # (/proc) every wiring is exact; on macOS the console heuristic is
    # exact only where no pty/pipe mix survives the seekability probe,
    # and the mixed wirings are TARGET-DEFINED (operator decision
    # 2026-09-29): both sides pinned, the divergence documented, not a
    # failure.
    MATRIX_WIRINGS = (
        ("pty", "pty", "pipe"),  # DVF-1: pty stdio, piped stderr
        ("pipe", "pty", "pty"),
        ("pty", "pipe", "pty"),
        ("pipe", "pipe", "pipe"),
        ("file", "pty", "pty"),
        ("pty", "file", "pipe"),  # report lands in the file
        ("null", "pty", "pipe"),
        ("pty", "pty", "file"),
    )

    # macOS-exact wirings: no pty/pipe mix on non-seekable fds.
    DARWIN_EXACT_WIRINGS = (
        ("pipe", "pipe", "pipe"),
        ("pty", "pty", "file"),  # console bit 1; fd 2 is a seekable file
    )

    # TARGET-DEFINED on macOS (operator decision 2026-09-29): mixed
    # terminal/pipe wirings where the process-wide console bit cannot be
    # right for every fd. The comment names the divergent cells.
    DARWIN_TD_WIRINGS = (
        ("pty", "pty", "pipe"),  # fd 2: Java 1 (console) vs native 0
        ("pipe", "pty", "pty"),  # fd 1,2: Java 0 (no console) vs native 1
        ("pty", "pipe", "pty"),  # fd 0,2: Java 0 (no console) vs native 1
        ("file", "pty", "pty"),  # fd 1,2: Java 0 (no console) vs native 1
        ("pty", "file", "pipe"),  # fd 0: Java 0 (no console) vs native 1
        ("null", "pty", "pipe"),  # fd 1: Java 0 (no console) vs native 1
    )

    # Pinned (native, java) reports for the macOS target-defined wirings.
    # fd 99 is 0/EBADF on both; errno chains through the probe order
    # (a 1 preserves, a 0 sets ENOTTY), so the pins encode the chaining.
    DARWIN_TD_REPORTS = {
        ("pty", "pty", "pipe"): (
            b"fd=99 ret=0 errno=9\nfd=0 ret=1 errno=9\nfd=1 ret=1 errno=9\nfd=2 ret=0 errno=25\n",
            b"fd=99 ret=0 errno=9\nfd=0 ret=1 errno=9\nfd=1 ret=1 errno=9\nfd=2 ret=1 errno=9\n",
        ),
        ("pipe", "pty", "pty"): (
            b"fd=99 ret=0 errno=9\nfd=0 ret=0 errno=25\nfd=1 ret=1 errno=25\nfd=2 ret=1 errno=25\n",
            b"fd=99 ret=0 errno=9\nfd=0 ret=0 errno=25\nfd=1 ret=0 errno=25\nfd=2 ret=0 errno=25\n",
        ),
        ("pty", "pipe", "pty"): (
            b"fd=99 ret=0 errno=9\nfd=0 ret=1 errno=9\nfd=1 ret=0 errno=25\nfd=2 ret=1 errno=25\n",
            b"fd=99 ret=0 errno=9\nfd=0 ret=0 errno=25\nfd=1 ret=0 errno=25\nfd=2 ret=0 errno=25\n",
        ),
        ("file", "pty", "pty"): (
            b"fd=99 ret=0 errno=9\nfd=0 ret=0 errno=25\nfd=1 ret=1 errno=25\nfd=2 ret=1 errno=25\n",
            b"fd=99 ret=0 errno=9\nfd=0 ret=0 errno=25\nfd=1 ret=0 errno=25\nfd=2 ret=0 errno=25\n",
        ),
        ("pty", "file", "pipe"): (
            b"fd=99 ret=0 errno=9\nfd=0 ret=1 errno=9\nfd=1 ret=0 errno=25\nfd=2 ret=0 errno=25\n",
            b"fd=99 ret=0 errno=9\nfd=0 ret=0 errno=25\nfd=1 ret=0 errno=25\nfd=2 ret=0 errno=25\n",
        ),
        ("null", "pty", "pipe"): (
            b"fd=99 ret=0 errno=9\nfd=0 ret=0 errno=25\nfd=1 ret=1 errno=25\nfd=2 ret=0 errno=25\n",
            b"fd=99 ret=0 errno=9\nfd=0 ret=0 errno=25\nfd=1 ret=0 errno=25\nfd=2 ret=0 errno=25\n",
        ),
    }

    # Native pins for the three mixed-wiring tests below, asserted on
    # BOTH branches so a native drift cannot move both sides together
    # (DV3F3-3). Darwin-measured (platform-specific: the C bytes were
    # never captured on Linux — Linux re-measure owed, see the fix4
    # evidence notes).
    NATIVE_PTY_STDOUT_REDIRECTED = (
        b"fd=99 ret=0 errno=9\nfd=0 ret=1 errno=9\n"
        b"fd=1 ret=0 errno=25\nfd=2 ret=1 errno=25\n"
    )
    NATIVE_PTY_STDIN_DEVNULL = (
        b"fd=99 ret=0 errno=9\nfd=0 ret=0 errno=25\n"
        b"fd=1 ret=1 errno=25\nfd=2 ret=1 errno=25\n"
    )
    NATIVE_MIXED_REDIRECTION = (
        b"fd=99 ret=0 errno=9\nfd=0 ret=1 errno=9\n"
        b"fd=1 ret=0 errno=25\nfd=2 ret=0 errno=25\n"
    )

    def test_isatty_three_fd_matrix_matches(self) -> None:
        # Exact cells: byte-identical native-vs-Java on both levels. On
        # Linux (/proc) the whole matrix is exact; on macOS only the
        # unmixed wirings. The partition pins guard the split itself.
        self.assertEqual(len(self.MATRIX_WIRINGS), 8)
        self.assertEqual(
            set(self.MATRIX_WIRINGS),
            set(self.DARWIN_EXACT_WIRINGS) | set(self.DARWIN_TD_WIRINGS),
        )
        self.assertEqual(
            set(self.DARWIN_EXACT_WIRINGS) & set(self.DARWIN_TD_WIRINGS), set()
        )
        wirings = self.MATRIX_WIRINGS if HAS_PROC_FD else self.DARWIN_EXACT_WIRINGS
        for level in LEVELS:
            for wiring in wirings:
                with self.subTest(level=level, wiring=wiring):
                    stdin, stdout, stderr = wiring
                    env = self.runner.env()
                    nrc, nrep, nerr, _ = self.runner.run_matrix(
                        [str(self.progs[("ProbeTty", level)])], stdin, stdout, stderr, env=env
                    )
                    jrc, jrep, jerr, _ = self.runner.run_matrix(
                        [self.java, "-Xmx1g", "-cp", self.cp,
                         "ghcjvm.rts.DeviceCheck", "probe", "isatty"],
                        stdin, stdout, stderr, env=env,
                    )
                    self.assertEqual((nrc, jrc), (0, 0))
                    self.assertEqual(jrep, nrep)
                    if nerr is not None:
                        self.assertEqual(jerr, nerr)

    def test_isatty_three_fd_matrix_target_defined(self) -> None:
        # TARGET-DEFINED on macOS (operator decision 2026-09-29): the
        # console bit cannot be right for every fd in these wirings, so
        # both sides are pinned and the divergence is documented, not a
        # failure. Empty on Linux (/proc is exact): the count pin
        # documents that per platform.
        td = () if HAS_PROC_FD else self.DARWIN_TD_WIRINGS
        self.assertEqual(len(td), 0 if HAS_PROC_FD else 6)
        for level in LEVELS:
            for wiring in td:
                with self.subTest(level=level, wiring=wiring):
                    stdin, stdout, stderr = wiring
                    env = self.runner.env()
                    nrc, nrep, nerr, _ = self.runner.run_matrix(
                        [str(self.progs[("ProbeTty", level)])], stdin, stdout, stderr, env=env
                    )
                    jrc, jrep, jerr, _ = self.runner.run_matrix(
                        [self.java, "-Xmx1g", "-cp", self.cp,
                         "ghcjvm.rts.DeviceCheck", "probe", "isatty"],
                        stdin, stdout, stderr, env=env,
                    )
                    self.assertEqual((nrc, jrc), (0, 0))
                    want_n, want_j = self.DARWIN_TD_REPORTS[wiring]
                    self.assertEqual(nrep, want_n)
                    self.assertEqual(jrep, want_j)
                    if nerr is not None:
                        self.assertEqual(jerr, nerr)
                    if wiring == ("pty", "pty", "pipe") and level == "-O1":
                        # The DVF-1 cell: the pipes stay empty on both sides.
                        self.assertEqual(nerr, b"")

    def test_pty_stdout_redirected_target_defined(self) -> None:
        # TARGET-DEFINED on macOS (operator decision 2026-09-29): pty
        # stdin/stderr, stdout to a file. The report goes to the file on
        # both sides and the pty stays silent. stdout is not a tty, so
        # there is no console and Java answers 0 for the pty fds where C
        # answers 1. Exact on Linux via /proc. Both sides pinned.
        env = self.runner.env()
        argv_native = [str(self.progs[("ProbeTty", "-O1")])]
        argv_java = [self.java, "-Xmx1g", "-cp", self.cp,
                    "ghcjvm.rts.DeviceCheck", "probe", "isatty"]
        nrc, nrep, _, npty = self.runner.run_matrix(argv_native, "pty", "file", "pty", env=env)
        jrc, jrep, _, jpty = self.runner.run_matrix(argv_java, "pty", "file", "pty", env=env)
        self.assertEqual((nrc, jrc), (0, 0))
        self.assertEqual(npty, b"")
        self.assertEqual(jpty, b"")
        if HAS_PROC_FD:
            self.assertEqual(nrep, self.NATIVE_PTY_STDOUT_REDIRECTED)
            self.assertEqual(jrep, nrep)
        else:
            self.assertEqual(nrep, self.NATIVE_PTY_STDOUT_REDIRECTED)
            self.assertEqual(
                jrep,
                b"fd=99 ret=0 errno=9\nfd=0 ret=0 errno=25\nfd=1 ret=0 errno=25\nfd=2 ret=0 errno=25\n",
            )

    def test_pty_stdin_devnull_target_defined(self) -> None:
        # TARGET-DEFINED on macOS (operator decision 2026-09-29): stdin
        # from /dev/null, stdout and stderr on a pty. The /dev/null cell
        # (fd 0) matches exactly via the seekability probe; stdin is not
        # a tty, so there is no console and Java answers 0 for the pty
        # fds where C answers 1. Exact on Linux via /proc. Both sides
        # pinned.
        env = self.runner.env()
        nrc, nrep, _, _ = self.runner.run_matrix(
            [str(self.progs[("ProbeTty", "-O1")])], "null", "pty", "pty", env=env
        )
        jrc, jrep, _, _ = self.runner.run_matrix(
            [self.java, "-Xmx1g", "-cp", self.cp,
             "ghcjvm.rts.DeviceCheck", "probe", "isatty"],
            "null", "pty", "pty", env=env,
        )
        self.assertEqual((nrc, jrc), (0, 0))
        if HAS_PROC_FD:
            self.assertEqual(nrep, self.NATIVE_PTY_STDIN_DEVNULL)
            self.assertEqual(jrep, nrep)
        else:
            self.assertEqual(nrep, self.NATIVE_PTY_STDIN_DEVNULL)
            self.assertEqual(
                jrep,
                b"fd=99 ret=0 errno=9\nfd=0 ret=0 errno=25\nfd=1 ret=0 errno=25\nfd=2 ret=0 errno=25\n",
            )

    def test_mixed_redirection_target_defined(self) -> None:
        # TARGET-DEFINED on macOS (operator decision 2026-09-29): stdin
        # on a pty, stdout and stderr on pipes. C answers per fd (fd 0
        # is a tty); stdout is redirected, so there is no console and
        # Java answers 0 for fd 0. Both pipes stay empty. Exact on Linux
        # via /proc. Both sides pinned.
        env = self.runner.env()
        nrc, nrep, nerr, _ = self.runner.run_matrix(
            [str(self.progs[("ProbeTty", "-O1")])], "pty", "pipe", "pipe", env=env
        )
        jrc, jrep, jerr, _ = self.runner.run_matrix(
            [self.java, "-Xmx1g", "-cp", self.cp,
             "ghcjvm.rts.DeviceCheck", "probe", "isatty"],
            "pty", "pipe", "pipe", env=env,
        )
        self.assertEqual((nrc, jrc), (0, 0))
        self.assertEqual(nerr, b"")
        self.assertEqual(jerr, b"")
        if HAS_PROC_FD:
            self.assertEqual(nrep, self.NATIVE_MIXED_REDIRECTION)
            self.assertEqual(jrep, nrep)
        else:
            self.assertEqual(nrep, self.NATIVE_MIXED_REDIRECTION)
            self.assertEqual(
                jrep,
                b"fd=99 ret=0 errno=9\nfd=0 ret=0 errno=25\nfd=1 ret=0 errno=25\nfd=2 ret=0 errno=25\n",
            )

    def test_stderr_closed_before_exec_target_defined(self) -> None:
        # TARGET-DEFINED (DV4-1): fd 2 closed before exec. The JVM
        # reuses the freed descriptor at startup (observed on the
        # pinned Temurin: lib/modules, a regular file), so the
        # seekability probe succeeds and isatty(2) answers 0 with
        # ENOTTY, where raw C answers 0 with EBADF. Both commands and
        # outputs are quoted in
        # oracle/0000/evidence/2026-09-29-device-v3-dv41/EVIDENCE.md
        # (C: fd=2 ret=0 errno=9; Java: fd=2 ret=0 errno=25; write(1)
        # with fd 1 closed matches at -1/EBADF on both sides). The
        # GHC oracle probe cannot show the C side of this shape: the
        # threaded RTS itself claims fd 2 at startup (same evidence
        # file) — so this pins the Java report only. fd 0/1 on the
        # pty prove the wiring is otherwise live.
        jrc, jout = self.runner.run_pty_stderr_closed(
            [self.java, "-Xmx1g", "-cp", self.cp,
             "ghcjvm.rts.DeviceCheck", "probe", "isatty"]
        )
        self.assertEqual(jrc, 0)
        self.assertEqual(
            jout,
            b"fd=99 ret=0 errno=9\nfd=0 ret=1 errno=9\nfd=1 ret=1 errno=9\nfd=2 ret=0 errno=25\n",
        )

class FdReadyDifferential(DifferentialBase):
    SHARED = ("read-fd0-poll", "write-fd1-poll", "write-fd2-poll", "read-fd0-wait100")

    def check_shared(self, nout: bytes, jout: bytes) -> None:
        nlines = {ln.split(" ")[0]: ln for ln in nout.decode().splitlines() if ln.split(" ")[0] in self.SHARED}
        jlines = {ln.split(" ")[0]: ln for ln in jout.decode().splitlines() if ln.split(" ")[0] in self.SHARED}
        # Full-line equality: tags, ret values AND errno values.
        self.assertEqual(set(nlines), set(self.SHARED))
        self.assertEqual(jlines, nlines)

    def test_empty_pipe_matches(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                with self.empty_pipe() as stdin:
                    nrc, nout, _ = self.runner.run([str(self.progs[("ProbePoll", level)])], stdin=stdin)
                with self.empty_pipe() as stdin:
                    jrc, jout, _ = self.java_probe("fdready", stdin=stdin)
                self.assertEqual((nrc, jrc), (0, 0))
                self.check_shared(nout, jout)
                self.assertIn(b"read-fd0-poll ret=0 errno=9", nout)

    def test_data_pipe_matches(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                native = subprocess.Popen(
                    [str(self.progs[("ProbePoll", level)])],
                    stdin=subprocess.PIPE,
                    stdout=subprocess.PIPE,
                    stderr=subprocess.PIPE,
                    env=self.runner.env(),
                    start_new_session=True,
                )
                nout, _ = native.communicate(input=b"hello\n", timeout=60)
                self.assertEqual(native.returncode, 0)
                java = subprocess.Popen(
                    [self.java, "-Xmx1g", "-cp", self.cp, "ghcjvm.rts.DeviceCheck", "probe", "fdready"],
                    stdin=subprocess.PIPE,
                    stdout=subprocess.PIPE,
                    stderr=subprocess.PIPE,
                    env=self.runner.env(),
                    start_new_session=True,
                )
                jout, _ = java.communicate(input=b"hello\n", timeout=60)
                self.assertEqual(java.returncode, 0)
                self.check_shared(nout, jout)
                self.assertIn(b"read-fd0-poll ret=1 errno=9", nout)

    def test_devnull_stdin_eof_boundary(self) -> None:
        # BOUNDARY (allowlist fdReady row): at end of input, available() is 0,
        # so Java read-poll answers 0 where poll(2) answers 1 (POLLIN at EOF).
        for level in LEVELS:
            with self.subTest(level=level):
                nrc, nout, _ = self.runner.run(
                    [str(self.progs[("ProbePoll", level)])], stdin=subprocess.DEVNULL
                )
                jrc, jout, _ = self.java_probe("fdready", stdin=subprocess.DEVNULL)
                self.assertEqual((nrc, jrc), (0, 0))
                self.assertIn(b"read-fd0-poll ret=1 errno=9", nout)
                self.assertIn(b"read-fd0-poll ret=0 errno=9", jout)
                self.assertIn(b"write-fd1-poll ret=1 errno=9", nout)
                self.assertIn(b"write-fd1-poll ret=1 errno=9", jout)

    def test_native_badfd_cells_documented(self) -> None:
        # Native poll(2) on a closed fd returns POLLNVAL, a positive count, so
        # C fdReady answers 1. Java refuses unknown fds instead (loud fault,
        # covered in-process by ghcjvm.rts.DeviceCheck); this pins the native
        # side of that deliberate non-mirror.
        nrc, nout, _ = self.runner.run(
            [str(self.progs[("ProbePoll", "-O1")])], stdin=subprocess.DEVNULL
        )
        self.assertEqual(nrc, 0)
        self.assertIn(b"badfd-read ret=1 errno=9", nout)
        self.assertIn(b"badfd-write ret=1 errno=9", nout)


class LocaleDifferential(DifferentialBase):
    def test_codeset_matches_across_locale_environments(self) -> None:
        # The allowlist row and the READY evidence claim 7 environments; pin
        # the count so a silent add/drop fails here.
        self.assertEqual(len(LOCALE_ENVS), 7)
        for level in LEVELS:
            for loc in LOCALE_ENVS:
                with self.subTest(level=level, loc=loc):
                    if loc is None:
                        env = self.runner.env(drop=("LC_ALL", "LC_CTYPE", "LANG"))
                    else:
                        env = self.runner.env(
                            extra={"LC_ALL": loc}, drop=("LC_CTYPE", "LANG")
                        )
                    nrc, nout, _ = self.runner.run([str(self.progs[("ProbeLocale", level)])], env=env)
                    jrc, jout, _ = self.java_probe("locale", env=env)
                    self.assertEqual((nrc, jrc), (0, 0))
                    self.assertEqual(jout, nout)
                    self.assertEqual(nout, b"codeset=UTF-8\n")


class BoundThreadsDifferential(DifferentialBase):
    def test_threaded_profile_matches(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                nrc, nout, _ = self.runner.run([str(self.progs[("ProbeThreads", level)])])
                jrc, jout, _ = self.java_probe("boundthreads")
                self.assertEqual((nrc, jrc), (0, 0))
                self.assertEqual(jout, nout)
                self.assertEqual(nout, b"boundThreads=True\n")


class ErrnoDifferential(DifferentialBase):
    def test_badfd_write_then_get_matches(self) -> None:
        # The errno read IS __hscore_get_errno on both sides (Haskell getErrno
        # calls it; Java DeviceErrno.get is the row). Bad-first order proves
        # success preserves the cell.
        for level in LEVELS:
            with self.subTest(level=level):
                _, nout, _ = self.runner.run(
                    [str(self.progs[("ProbeWrite", level)])], stdin=subprocess.DEVNULL
                )
                _, jout, _ = self.java_probe("write", stdin=subprocess.DEVNULL)
                ntriples = [ln.split(" ") for ln in nout.decode().splitlines() if ln.startswith("fd=")]
                jtriples = [ln.split(" ") for ln in jout.decode().splitlines() if ln.startswith("fd=")]
                self.assertEqual(jtriples, ntriples)
                by_fd = {t[0]: (t[1], t[2]) for t in ntriples}
                self.assertEqual(by_fd["fd=99"], ("ret=-1", "errno=9"))
                self.assertEqual(by_fd["fd=1"], ("ret=4", "errno=9"))
                self.assertEqual(by_fd["fd=2"], ("ret=4", "errno=9"))
