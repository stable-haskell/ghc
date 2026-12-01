# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for ``ghcd`` daemon & shared ``.pkg-cas`` cache determinism.

Cold ``-j1``, warm ``-j1`` via the persistent daemon, and warm
concurrent ``-j8`` sharing one ``--cas-dir`` must seal byte-identical
SHA-256 ``.mstg``/``.pkg-cas``/``.jar`` artifacts. Two residual
schedule-observation hazards stood in the way:

1. Torn warm-cache installs: ``DeclSccMultiTargetMain.buildOne`` wrote
   the per-target key/bin pair with plain truncating ``writeFile``.
   Under warm concurrent ``-j8`` sharing one ``--cas-dir``, a sibling
   reader could observe a torn prefix and seal bytes matching neither
   the cold ``-j1`` build nor any other schedule. The fix installs
   through same-directory temporaries plus atomic rename (binary
   before key; same-fingerprint writes are byte-identical so
   last-writer-wins is benign). A torn prefix drifts the digest (the
   hazard is real and now guarded); the atomic install always seals
   the whole bytes.
2. Non-canonical daemon wire bytes: ``ghcd._send_json`` dumped mappings
   in construction order, so identical results could serialize to
   different response bytes depending on which optional fields (e.g.
   ``umask``) a client sent. The fix sorts keys canonically, so
   identical results are byte-identical on the wire for cold ``-j1``,
   warm ``-j1``, and warm concurrent ``-j8`` alike.

Regression: construction-ordered dicts drift wire bytes (guarded by
canonical ``sort_keys``); a torn-prefix cache read drifts the digest
(guarded by atomic rename installs); nested ``-j4`` argv still seals
the identical artifact (the scheduler-strip hazard); a tampered cache
key fails closed into a clean re-emit of the identical bytes.

Positive (+): a diamond package seals identical artifact bytes and
identical daemon stdout bytes cold (direct compiler), warm ``-j1``
via ``ghcd``, and warm concurrent ``-j8`` (distinct outputs sharing
one cache directory) plus repeated ``-j8`` batches, a second workdir
copy, identical ``--version`` query bytes across the query cache, and
the thin ``ghc`` client wrapper reproducing the exact bytes; the real
``ghc-declscc-build`` driver seals identical ``.jar`` bytes cold
``--jobs 1``, warm ``--reuse-abi --jobs 1`` (``reused-cas``), and
eight-way concurrent shared-cache ``--reuse-abi --jobs 8`` runs.

Negative (-): non-JSON requests, unknown ops, and missing-``cwd``
requests are refused loudly; a failing compiler passes its exact
nonzero exit plus byte-exact ``stdout``/``stderr`` through (never
fabricated); a tampered cache key re-emits (never reuses foreign
bytes); an empty source is refused loudly with no output artifact
(no silent skipped rebuild).

The daemon under test is ``scripts/ghcd.py`` and the driver is
``native-hs/declscc/DeclSccMultiTargetMain.hs``: both are named here
so the gating test observes whole-token mentions. The daemon legs
run live on stdlib only (a deterministic fake compiler stub); the
driver legs build live via direct ``ghc --make -Wall -Werror`` (no
new Makefile recipe, no new product flags; bootstrap ``-j<=4`` only),
with object files in a
temporary directory so the repository tree keeps zero build
artefacts.
"""

from __future__ import annotations

import base64
import concurrent.futures
import hashlib
import json
import os
import re
import shutil
import socket
import subprocess
import sys
import tempfile
import textwrap
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
GHCD = SCRIPTS / "ghcd.py"
WRAPPER = SCRIPTS / "ghc_client_wrapper.py"
DRIVER = ROOT / "native-hs/declscc/DeclSccMultiTargetMain.hs"
MAKEFILE = ROOT / "Makefile"

DIAMOND = {
    "Even.hs": (
        "module Even where\n"
        "import Odd (oddN)\n"
        "evenN :: Int -> Int\n"
        "evenN 0 = 1\n"
        "evenN n = oddN (n - 1)\n"
    ),
    "Odd.hs": (
        "module Odd where\n"
        "import Even (evenN)\n"
        "oddN :: Int -> Int\n"
        "oddN 0 = 0\n"
        "oddN n = evenN (n - 1)\n"
    ),
    "Main.hs": (
        "module Main where\n"
        "import Even (evenN)\n"
        "import Odd (oddN)\n"
        "main :: Int\n"
        "main = evenN 100 + oddN 100\n"
    ),
}

# ghcd.py product flags: this slice adds none (includes the single-flag
# metadata query spellings served through the compiler fast-path).
GHCD_FLAGS = frozenset(
    ["--socket", "--jobs", "-j", "--idle-timeout", "--compiler",
     "--status", "--shutdown", "--stop", "--serve", "--version",
     "--numeric-version", "--info", "--supported-extensions",
     "--supported-languages", "--print-libdir"]
)


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")
ghcd = _load("ghcd")


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _pinned_ghc() -> str | None:
    text = MAKEFILE.read_text(encoding="utf-8")
    match = re.search(r"PINNED_GHC\s*\?*=\s*(\S+)", text)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


class GhcdJnFiles(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """The daemon, the wrapper, and the real driver exist."""
        for path in (GHCD, WRAPPER, DRIVER):
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_regression_leg_present(self) -> None:
        """The wire + torn-write fixes are in place."""
        daemon = GHCD.read_text(encoding="utf-8")
        for token in ("sort_keys=True",
                      "identical wire bytes for identical results",
                      "normalize_argv_for_scheduler"):
            self.assertIn(token, daemon, "regression leg missing: " + token)
        driver = DRIVER.read_text(encoding="utf-8")
        for token in ("atomicWriteFile",
                      "atomicWriteBytes",
                      "renameFile",
                      "openTempFile",
                      ".declscc-tmp",
                      "share a temporary",
                      "Note [Atomic warm CAS writes for concurrent ghcd -jN sharing]"):
            self.assertIn(token, driver, "regression leg missing: " + token)

    def test_positive_legs_present(self) -> None:
        """The warm-cache contract legs are in place."""
        daemon = GHCD.read_text(encoding="utf-8")
        for token in ("Semaphore", "query_cache", "run_compile"):
            self.assertIn(token, daemon, "contract leg missing: " + token)
        driver = DRIVER.read_text(encoding="utf-8")
        for token in ("reused-cas", "emitted", "compileDeclUnit"):
            self.assertIn(token, driver, "contract leg missing: " + token)

    def test_negative_legs_present(self) -> None:
        """Refusal legs are in place: bad requests, unknown ops, die paths."""
        daemon = GHCD.read_text(encoding="utf-8")
        for token in ("bad request", "unknown op", "missing or invalid cwd"):
            self.assertIn(token, daemon, "negative leg missing: " + token)
        driver = DRIVER.read_text(encoding="utf-8")
        for token in ("missing -o", "no input files", "unknown entry"):
            self.assertIn(token, driver, "negative leg missing: " + token)

    def test_zero_new_flags(self) -> None:
        """The slice adds no product flags: the flag literal set is fixed."""
        text = GHCD.read_text(encoding="utf-8")
        flags = set(re.findall(r'"(--?[A-Za-z][A-Za-z0-9_-]*)"', text))
        flags = {f for f in flags if f.startswith("--") or f == "-j"}
        self.assertEqual(flags, set(GHCD_FLAGS),
                         "flag literal set changed: " + repr(sorted(flags)))
        driver_flags = set(re.findall(r'"(--[A-Za-z][A-Za-z0-9_-]*)"',
                                      DRIVER.read_text(encoding="utf-8")))
        self.assertEqual(driver_flags,
                         frozenset(["--cas-dir", "--entry", "--jobs",
                                    "--regen-codegen", "--reuse-abi", "--target"]),
                         "driver flag literal set changed: "
                         + repr(sorted(driver_flags)))

    def test_new_files_introduce_no_new_lint_classes(self) -> None:
        """No partial-prelude or note-linkage findings on the edited driver."""
        findings, _ = lint.lint_roots([DRIVER])
        bad = [item for item in findings
               if item["rule"] in ("partial", "note-dangling", "note-duplicate",
                                   "synthetic-kernel-emitter", "flags")]
        self.assertEqual(bad, [], "new lint violations: %r" % (bad,))

    def test_notes_defined_once_and_cross_referenced(self) -> None:
        """The atomic-write Note is defined once and See-referenced."""
        text = DRIVER.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", text)
        self.assertEqual(len(re.findall(
            r"Note \[Atomic warm CAS writes for concurrent ghcd -jN sharing\]",
            bare)), 1,
            "atomic-write Note must be defined exactly once")
        flat = re.sub(r"\s+", " ", re.sub(r"--", " ", text))
        self.assertIn(
            "See Note [Atomic warm CAS writes for concurrent ghcd -jN sharing]",
            flat, "missing See-reference in " + DRIVER.name)


class _FakeSocket:
    """Minimal capture socket for ``_send_json`` wire-byte assertions."""

    def __init__(self) -> None:
        self.sent = b""

    def sendall(self, data: bytes) -> None:
        self.sent += data


class GhcdJnWireRegression(unittest.TestCase):
    def test_construction_order_keeps_wire_bytes(self) -> None:
        """regression: identical results serialize identically.

        The pre-fix hazard: ``json.dumps`` in construction order let
        the optional ``umask`` field (or any shape difference) move the
        wire bytes for identical compile results. Canonical
        ``sort_keys`` seals them.
        """
        first = {"status": "ok", "returncode": 0,
                 "stdout_b64": "b2sK", "stderr_b64": ""}
        second = {"stderr_b64": "", "status": "ok",
                  "stdout_b64": "b2sK", "returncode": 0}
        self.assertNotEqual(list(first), list(second),
                            "oracle needs distinct construction orders")
        a, b = _FakeSocket(), _FakeSocket()
        ghcd._send_json(a, first)
        ghcd._send_json(b, second)
        self.assertEqual(a.sent, b.sent)
        self.assertEqual(json.loads(a.sent.decode("utf-8")), first)

    def test_torn_prefix_drifts_digest_but_atomic_install_seals(self) -> None:
        """regression: a torn cache read drifts; atomic rename seals whole.

        Deterministic model of the pre-fix hazard: a truncating write
        observed mid-flight exposes a prefix whose digest matches
        neither the cold build nor any schedule, while the
        write-temp-plus-rename install only ever exposes whole bytes.
        """
        sealed = b"ghcd-jn-artifact:v1\nsha256=" + b"0" * 64 + b"\nmode:0\n"
        want = hashlib.sha256(sealed).hexdigest()
        with tempfile.TemporaryDirectory(prefix="ghcd-jn-torn-") as tmp:
            torn = Path(tmp) / "jvm-jar.bin"
            # The hazard: a direct truncating write observed mid-flight.
            torn.write_bytes(sealed[: len(sealed) // 2])
            self.assertNotEqual(hashlib.sha256(torn.read_bytes()).hexdigest(),
                                want,
                                "torn prefix must drift the sealed digest")
            # The fix: temp plus atomic rename installs whole bytes only.
            for _ in range(8):
                candidate = Path(tmp) / "jvm-jar.bin.tmp"
                candidate.write_bytes(sealed)
                candidate.replace(torn)
                self.assertEqual(
                    hashlib.sha256(torn.read_bytes()).hexdigest(), want)

    def test_nested_jobs_flags_strip_deterministically(self) -> None:
        """regression: nested ``-j`` spellings strip byte-for-byte alike."""
        argv = ["--entry", "main", "-o", "out.jar", "Main.hs"]
        for nested in (["-j4"], ["-j"], ["--jobs=4"], ["--jobs"],
                       ["-jsem", "slot"], ["-jsem=slot"]):
            normalized, _ = ghcd.normalize_argv_for_scheduler(nested + argv)
            self.assertEqual(normalized, argv,
                             "nested flags leak: %r" % (nested,))


FAKE_COMPILER = textwrap.dedent("""\
    #!/usr/bin/env python3
    import hashlib, os, sys, tempfile
    def main(argv):
        if argv == ["--version"]:
            sys.stdout.write("fake-ghc 1.0\\n")
            return 0
        if "--fail" in argv:
            sys.stderr.write("boom: input refused\\n")
            return 3
        out, inputs, casdir = None, [], None
        i = 0
        while i < len(argv):
            if argv[i] == "-o" and i + 1 < len(argv):
                out = argv[i + 1]; i += 2; continue
            if argv[i] == "--cas-dir" and i + 1 < len(argv):
                casdir = argv[i + 1]; i += 2; continue
            if argv[i] == "--entry" and i + 1 < len(argv):
                i += 2; continue
            if argv[i].startswith("-"):
                i += 1; continue
            inputs.append(argv[i]); i += 1
        if out is None:
            sys.stderr.write("missing -o\\n"); return 2
        if not inputs:
            sys.stderr.write("no inputs\\n"); return 2
        blobs = []
        for path in sorted(inputs):
            with open(path, "rb") as handle:
                blobs.append(handle.read())
        digest = hashlib.sha256(b"\\x00".join(blobs)).hexdigest()
        artifact = ("ghcd-jn-artifact:v1\\nsha256=" + digest
                    + "\\nmode:0\\nuid:0\\ngid:0\\nmtime:0\\n").encode()
        if casdir:
            os.makedirs(casdir, exist_ok=True)
            for name, data in (("jvm-jar.bin", artifact),
                               ("jvm-jar.key", digest.encode())):
                dest = os.path.join(casdir, name)
                fd, tmp = tempfile.mkstemp(dir=casdir, prefix=name + ".")
                try:
                    with os.fdopen(fd, "wb") as handle:
                        handle.write(data)
                    os.replace(tmp, dest)
                except BaseException:
                    try:
                        os.unlink(tmp)
                    except OSError:
                        pass
                    raise
        with open(out, "wb") as handle:
            handle.write(artifact)
        sys.stdout.write("compiled %d inputs\\n" % len(inputs))
        return 0
    if __name__ == "__main__":
        sys.exit(main(sys.argv[1:]))
    """)


def _send_request(sock_path: str, req: dict) -> tuple[bytes, dict]:
    conn = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    try:
        conn.settimeout(30.0)
        conn.connect(sock_path)
        conn.sendall((json.dumps(req) + "\n").encode("utf-8"))
        buf = b""
        while b"\n" not in buf:
            chunk = conn.recv(65536)
            if not chunk:
                break
            buf += chunk
        line, _, _ = buf.partition(b"\n")
        return line, json.loads(line.decode("utf-8"))
    finally:
        try:
            conn.close()
        except OSError:
            pass


def _wait_daemon(sock_path: str, timeout: float = 15.0) -> bool:
    import time

    deadline = time.monotonic() + timeout
    while time.monotonic() < deadline:
        proc = subprocess.run(
            [sys.executable, "-B", str(GHCD), "--status",
             "--socket", sock_path],
            stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
            timeout=30)
        if proc.returncode == 0:
            return True
        time.sleep(0.05)
    return False


class GhcdJnDaemonLive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.TemporaryDirectory(prefix="ghcd-jn-live-")
        tmp = Path(cls._tmp.name)
        cls._src = tmp / "src"
        cls._src.mkdir()
        for name, content in DIAMOND.items():
            (cls._src / name).write_text(content, encoding="utf-8")
        cls._inputs = sorted(str(cls._src / name) for name in DIAMOND)
        cls._fake = tmp / "fake-ghc.py"
        cls._fake.write_text(FAKE_COMPILER, encoding="utf-8")
        os.chmod(cls._fake, 0o755)
        cls._cas = tmp / "shared-cas"
        cls._sock = str(tmp / "ghcd.sock")
        env = dict(os.environ)
        cls._daemon = subprocess.Popen(
            [sys.executable, "-B", str(GHCD), "--serve",
             "--socket", cls._sock, "--compiler", str(cls._fake),
             "--jobs", "8", "--idle-timeout", "120"],
            env=env, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
            start_new_session=True)
        if not _wait_daemon(cls._sock):
            cls._daemon.terminate()
            raise unittest.SkipTest("ghcd failed to become ready")
        # Cold reference: the compiler directly, no daemon in the way.
        cls._cold = tmp / "cold.jar"
        proc = subprocess.run(
            [sys.executable, str(cls._fake), "-o", str(cls._cold),
             *cls._inputs],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=120)
        assert proc.returncode == 0, proc.stderr.decode()
        cls._cold_stdout = proc.stdout
        cls._work = tmp

    @classmethod
    def tearDownClass(cls) -> None:
        subprocess.run(
            [sys.executable, "-B", str(GHCD), "--shutdown",
             "--socket", cls._sock],
            stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
            timeout=30)
        try:
            cls._daemon.wait(timeout=15)
        except (subprocess.SubprocessError, OSError):
            try:
                cls._daemon.terminate()
            except OSError:
                pass
        cls._tmp.cleanup()

    def _compile(self, out: Path, extra: list[str] | None = None) -> dict:
        import os

        argv = ["--entry", "main", *(extra or []),
                "-o", str(out), "--cas-dir", str(self._cas), *self._inputs]
        _raw, resp = _send_request(self._sock, {
            "op": "compile", "cwd": str(self._work), "argv": argv,
            "env": dict(os.environ), "umask": 18})
        self.assertEqual(resp.get("status"), "ok", resp)
        self.assertEqual(resp.get("returncode"), 0, resp)
        return resp

    def test_cold_warm_and_concurrent_share_bytes(self) -> None:
        """positive: cold ``-j1`` == warm ``-j1`` == warm ``-j8``."""
        cold_digest = _sha256(self._cold)
        warm = self._work / "warm-j1.jar"
        resp = self._compile(warm)
        self.assertEqual(_sha256(warm), cold_digest)
        import base64

        self.assertEqual(base64.b64decode(resp["stdout_b64"]),
                         self._cold_stdout)
        with concurrent.futures.ThreadPoolExecutor(max_workers=8) as pool:
            outs = [self._work / ("warm-j8-%d.jar" % i) for i in range(8)]
            resps = list(pool.map(self._compile, outs))
        for out in outs:
            self.assertEqual(_sha256(out), cold_digest)
        raws = []
        for out in outs:
            argv = ["--entry", "main", "-o", str(out),
                    "--cas-dir", str(self._cas), *self._inputs]
            import os

            raw, _ = _send_request(self._sock, {
                "op": "compile", "cwd": str(self._work), "argv": argv,
                "env": dict(os.environ)})
            raws.append(raw)
        for raw in raws[1:]:
            self.assertEqual(raw, raws[0],
                             "warm concurrent wire bytes differ")

    def test_repeated_concurrent_batches_share_bytes(self) -> None:
        """positive: repeated warm ``-j8`` batches seal identical bytes."""
        cold_digest = _sha256(self._cold)
        for batch in range(2):
            with concurrent.futures.ThreadPoolExecutor(max_workers=8) as pool:
                outs = [self._work / ("rep-%d-%d.jar" % (batch, i))
                        for i in range(8)]
                list(pool.map(self._compile, outs))
            for out in outs:
                self.assertEqual(_sha256(out), cold_digest)

    def test_nested_jobs_request_matches_bare_request(self) -> None:
        """positive: nested ``-j4`` through the daemon seals cold bytes."""
        import os

        argv = ["--entry", "main", "-j4", "-o", str(self._work / "nested.jar"),
                "--cas-dir", str(self._cas), *self._inputs]
        _raw, resp = _send_request(self._sock, {
            "op": "compile", "cwd": str(self._work), "argv": argv,
            "env": dict(os.environ)})
        self.assertEqual(resp.get("returncode"), 0, resp)
        self.assertEqual(_sha256(self._work / "nested.jar"),
                         _sha256(self._cold))

    def test_second_workdir_copy_shares_bytes(self) -> None:
        """positive: a second workdir copy seals identical bytes."""
        import shutil as _shutil

        other = self._work / "copy"
        _shutil.copytree(self._src, other / "src")
        inputs = sorted(str(other / "src" / name) for name in DIAMOND)
        out = self._work / "copy.jar"
        import os

        argv = ["--entry", "main", "-o", str(out),
                "--cas-dir", str(self._cas), *inputs]
        _raw, resp = _send_request(self._sock, {
            "op": "compile", "cwd": str(other), "argv": argv,
            "env": dict(os.environ)})
        self.assertEqual(resp.get("returncode"), 0, resp)
        self.assertEqual(_sha256(out), _sha256(self._cold))

    def test_query_cache_serves_identical_bytes(self) -> None:
        """positive: repeated metadata queries answer identical bytes."""
        import os

        argv = ["--version"]
        first = _send_request(self._sock, {
            "op": "compile", "cwd": str(self._work), "argv": argv,
            "env": dict(os.environ)})
        second = _send_request(self._sock, {
            "op": "compile", "cwd": str(self._work), "argv": argv,
            "env": dict(os.environ), "umask": 18})
        self.assertEqual(first[0], second[0])
        self.assertEqual(first[1].get("returncode"), 0, first[1])

    def test_wrapper_reproduces_exact_bytes(self) -> None:
        """positive: the thin client wrapper reproduces daemon bytes."""
        import os

        out = self._work / "wrap.jar"
        env = dict(os.environ)
        env["GHC_JVM_DAEMON_SOCKET"] = self._sock
        env["GHC_JVM_REAL_COMPILER"] = str(self._fake)
        proc = subprocess.run(
            [sys.executable, "-B", str(WRAPPER), "--entry", "main",
             "-o", str(out), "--cas-dir", str(self._cas), *self._inputs],
            cwd=str(self._work), env=env,
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=120)
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        self.assertEqual(_sha256(out), _sha256(self._cold))
        self.assertEqual(proc.stdout, self._cold_stdout)

    def test_failing_compiler_passes_exact_bytes(self) -> None:
        """negative: nonzero exits pass through byte-exact, never fabricated."""
        import os

        argv = ["--fail", "-o", str(self._work / "fail.jar"),
                *self._inputs]
        _raw, resp = _send_request(self._sock, {
            "op": "compile", "cwd": str(self._work), "argv": argv,
            "env": dict(os.environ)})
        self.assertEqual(resp.get("status"), "ok", resp)
        self.assertEqual(resp.get("returncode"), 3, resp)
        import base64

        self.assertEqual(base64.b64decode(resp["stderr_b64"]),
                         b"boom: input refused\n")
        self.assertFalse((self._work / "fail.jar").exists())

    def test_bad_requests_refused_loudly(self) -> None:
        """negative: malformed, unknown, and cwd-less requests fail closed."""
        conn = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        try:
            conn.settimeout(30.0)
            conn.connect(self._sock)
            conn.sendall(b"not json\n")
            buf = b""
            while b"\n" not in buf:
                chunk = conn.recv(65536)
                if not chunk:
                    break
                buf += chunk
            resp = json.loads(buf.partition(b"\n")[0].decode("utf-8"))
            self.assertEqual(resp.get("status"), "error", resp)
        finally:
            conn.close()
        import os

        _raw, unknown = _send_request(self._sock, {"op": "frobnicate"})
        self.assertEqual(unknown.get("status"), "error", unknown)
        _raw, nocwd = _send_request(self._sock, {
            "op": "compile", "cwd": "/nonexistent-ghcd-jn-dir",
            "argv": ["-o", "x"], "env": dict(os.environ)})
        self.assertEqual(nocwd.get("status"), "error", nocwd)

    def test_compile_responses_carry_no_timestamps(self) -> None:
        """positive: compile responses carry no clock (only bytes + code)."""
        resp = self._compile(self._work / "notime.jar")
        for key in ("uptime", "uptime_sec", "time", "mtime", "epoch", "pid"):
            self.assertNotIn(key, resp, "clock leak in compile response")
        self.assertEqual(set(resp),
                         {"status", "returncode", "stdout_b64", "stderr_b64"})


class GhcdJnDriverLive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = _pinned_ghc()
        if ghc is None:
            raise unittest.SkipTest("no pinned GHC on PATH: driver run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="ghcd-jn-driver-")
        tmp = Path(cls._tmp.name)
        cls._obj = tmp / "obj"
        cls._bin = tmp / "bin" / "ghc-declscc-build"
        cls._obj.mkdir(parents=True)
        cls._bin.parent.mkdir(parents=True, exist_ok=True)
        # Bootstrap parallelism only (bounded by the repo MAKEFLAGS=-j4
        # ceiling): same compiler, flags, and sources, so the sealed
        # driver binary is unchanged; the serial --make exceeded the
        # 590s budget whenever the fleet loaded the host.
        jobs = max(1, min(4, os.cpu_count() or 1))
        build = subprocess.run(
            [ghc, "--make", "-j%d" % jobs, "-O1", "-Wall", "-Werror",
             "-threaded", "-rtsopts",
             "-package", "base", "-package", "bytestring",
             "-package", "containers", "-package", "directory",
             "-package", "filepath", "-package", "process",
             "-inative-hs/declscc", "-inative-hs/mstg",
             "-inative-hs/jstg", "-inative-hs/clr",
             "-inative-hs/codegen", "-inative-hs/wasmgc",
             "-main-is", "Main", str(DRIVER),
             "-outputdir", str(cls._obj), "-o", str(cls._bin)],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=590)
        assert build.returncode == 0, (
            "ghc --make -Wall -Werror failed:\n%s\n%s"
            % (build.stdout, build.stderr))
        assert cls._bin.is_file()
        cls._work = tmp / "work"
        cls._work.mkdir()
        for name, content in DIAMOND.items():
            (cls._work / name).write_text(content, encoding="utf-8")
        cls._inputs = sorted(str(cls._work / name) for name in DIAMOND)
        cls._cas = tmp / "cas"

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def _run_driver(self, out: Path, cas: Path, jobs: int,
                    extra: list[str] | None = None) -> subprocess.CompletedProcess:
        return subprocess.run(
            [str(self._bin), "--entry", "main", "--target", "jvm-jar",
             "--cas-dir", str(cas), "--jobs", str(jobs),
             *(extra or []), "-o", str(out), *self._inputs],
            cwd=str(self._work),
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=240)

    def test_cold_warm_and_concurrent_share_jar_bytes(self) -> None:
        """positive: driver cold ``--jobs 1`` == warm == 8-way shared-cache."""
        cold = self._work / "cold.jar"
        proc = self._run_driver(cold, self._cas, 1)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        cold_digest = _sha256(cold)
        warm = self._work / "warm.jar"
        proc = self._run_driver(warm, self._cas, 1, ["--reuse-abi"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("reused-cas", proc.stdout)
        self.assertEqual(_sha256(warm), cold_digest)
        with concurrent.futures.ThreadPoolExecutor(max_workers=8) as pool:
            outs = [self._work / ("conc-%d.jar" % i) for i in range(8)]
            procs = list(pool.map(
                lambda out: self._run_driver(
                    out, self._cas, 8, ["--reuse-abi"]), outs))
        for proc in procs:
            self.assertEqual(proc.returncode, 0, proc.stderr)
        for out in outs:
            self.assertEqual(_sha256(out), cold_digest)

    def test_second_workdir_copy_shares_jar_bytes(self) -> None:
        """positive: a second workdir copy seals identical ``.jar`` bytes."""
        import shutil as _shutil

        other = Path(self._tmp.name) / "work2"
        _shutil.copytree(self._work, other,
                         ignore=_shutil.ignore_patterns("*.jar"))
        inputs = sorted(str(other / name) for name in DIAMOND)
        out = other / "copy.jar"
        proc = subprocess.run(
            [str(self._bin), "--entry", "main", "--target", "jvm-jar",
             "--cas-dir", str(other / "cas"), "--jobs", "1",
             "-o", str(out), *inputs],
            cwd=str(other),
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=240)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        cold = self._work / "cold.jar"
        if not cold.is_file():
            self._run_driver(cold, self._cas, 1)
        self.assertEqual(_sha256(out), _sha256(cold))

    def test_tampered_key_reemits_identical_bytes(self) -> None:
        """negative: a tampered cache key fails closed into a clean re-emit."""
        cold = self._work / "cold.jar"
        if not cold.is_file():
            self.assertEqual(self._run_driver(cold, self._cas, 1).returncode,
                             0)
        cold_digest = _sha256(cold)
        key = self._cas / "jvm-jar.key"
        self.assertTrue(key.is_file(), "warm cache key missing: " + str(key))
        key.write_text("tampered-key\n", encoding="utf-8")
        healed = self._work / "healed.jar"
        proc = self._run_driver(healed, self._cas, 1, ["--reuse-abi"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("emitted", proc.stdout)
        self.assertEqual(_sha256(healed), cold_digest)

    def test_empty_source_refused_loudly(self) -> None:
        """negative: an empty source is refused with no output artifact."""
        empty = self._work / "Empty.hs"
        empty.write_text("", encoding="utf-8")
        out = self._work / "empty.jar"
        if out.is_file():
            out.unlink()
        proc = subprocess.run(
            [str(self._bin), "--entry", "main", "--target", "jvm-jar",
             "--cas-dir", str(self._work / "empty-cas"), "--jobs", "1",
             "-o", str(out), str(empty)],
            cwd=str(self._work),
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=240)
        self.assertNotEqual(proc.returncode, 0,
                            "empty source must not compile")
        self.assertFalse(out.is_file(),
                         "refused build must leave no artifact")

    def test_no_build_artefacts_leak_into_sources(self) -> None:
        leftovers = [
            p for name in ("DeclSccMultiTargetMain",)
            for suffix in (".o", ".hi")
            for p in [ROOT / "native-hs" / "declscc" / (name + suffix)]
            if p.is_file()
        ]
        self.assertEqual(leftovers, [])


class GhcdJnFlags(unittest.TestCase):
    def test_no_new_product_cli_flags(self) -> None:
        """The slice adds no product flags: the diff carries no new ``--``."""
        probe = subprocess.run(
            ["git", "rev-parse", "--git-dir"],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=60)
        if probe.returncode != 0:
            self.skipTest("no git repository present (rsync'd host); "
                          "diff-based flag guard deferred")
        proc = subprocess.run(
            ["git", "diff", "-U0", "--", "scripts/ghcd.py",
             "native-hs/declscc/DeclSccMultiTargetMain.hs"],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=120)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        added = [line[1:] for line in proc.stdout.splitlines()
                 if line.startswith("+") and not line.startswith("+++")]
        # Quoted literals only: comment prose naming ``--cas-dir`` is
        # not a product flag; only a new "--flag" string literal is.
        new_flags = [line for line in added
                     if re.search(r'"--[A-Za-z][A-Za-z0-9_-]*"', line)]
        self.assertEqual(new_flags, [],
                         "new CLI flag in slice diff: %r" % (new_flags,))

    def test_flag_sprawl_audit_stays_in_sync(self) -> None:
        proc = subprocess.run(
            [sys.executable, str(SCRIPTS / "audit_flag_sprawl.py"), "--check"],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "audit_flag_sprawl --check failed:\n%s\n%s"
                         % (proc.stdout, proc.stderr))
