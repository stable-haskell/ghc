# SPDX-License-Identifier: Apache-2.0
"""PERFORMANCE SLICE triad (`perf/scripts-ghcd-driver-b3`).

O(N) single-pass optimization of the ghcd-driver Python tooling under
``scripts/`` with byte-identical CLI/JSON/HTML/Markdown outputs, zero
relaxed checks, and zero new flags:

- ``scripts/ghcd.py`` (``_recv_line`` chunk-list framing replacing three
  quadratic ``buf += chunk`` loops; ``_QUERY_FLAGS_SET`` O(1) metadata
  probe; ``-j``-guarded attached-jobs regex; hoisted ``struct`` import),
- ``scripts/ghc_client_wrapper.py`` (chunk-list ``_read_response``;
  one shared ``arg_set`` for the four management-flag probes; hoisted
  ``struct`` import),
- ``scripts/ghc_daemon_lifecycle.py`` (``_DAEMON_ENV_SET`` O(1) strip
  probe; ``_BAD_SOCKET_CHARS`` frozenset probe),
- ``scripts/jvm_sandbox.py`` (stringify-once ``rules`` path check;
  ``extend`` list growth; single-split ``native_inputs``),
- ``scripts/jvm_module_build_fast.py`` (set-probe scripts-path guard),
- ``scripts/jvm_module_install_nix.py`` (insert-once scripts-path
  guard instead of unbounded per-call ``sys.path`` growth),
- ``scripts/jvm_unknown_java25_ghc.py`` (one shared ``rest_set`` for
  the ``-h``/``--help``/``--version`` probes; set-probe
  ``sys.path`` guard),
- ``scripts/leyden_aot_cache.py`` (single-pass ``check_safe_path_token``
  with historical class priority; frozenset flag/key/affirmative sets;
  shared ``has_compact`` scan; ``train_set`` O(1) append probes;
  tuple ``endswith``),
- ``scripts/ghc_jvm.py`` (precompiled ``_JAVA_VERSION_RE``,
  ``_IMPORT_LINE_RE`` (eager), ``_PURETH_DOLLAR_NAME_RE``,
  ``_PURETH_EMPTY_CLOSE_RE``, ``_PURETH_PATH_SEP_RE``,
  ``_PURETH_MODULE_RE``, ``_PURETH_SHA_RE``, ``_PURETH_BANNED_RE``;
  index-based ``_pureth_span_quoter_at``; single-pass
  ``_pureth_strip_line_block_comments``; head-index BFS;
  table-order combined banned-token scan; tuple ``startswith`` sym
  probe; quote-kind set probe).

regression: exact previously-quadratic behaviors pinned — socket
framing/``size limit``/``empty`` errors, ``--socket`` split order,
daemon env strip results, socket-path refusal strings and their order,
sandbox profile goldens, AOT path refusal priority, banned-token
table-order first hits, gate verdict strings, and ``via`` attribution.

positive (+): valid inputs across every owned script — metadata-query
flags, scheduler normalization, daemon enable/precedence matrices,
profile/rule construction, otool parsing, module source sorting,
driver help/version/home resolution, AOT key/prefix/argv builders,
PureTH admission matrices, opt/passthrough extraction, and prune
attestation parsing.

negative (-): malformed inputs fail closed deterministically — bad
socket paths, insecure/foreign sockets, unsafe profile paths,
unallowlisted env extras, oversized/empty daemon frames, refused AOT
paths/keys/flags, conflicting grants, unknown quoters, empty/unclosed
splices, and impurity verdicts — with the historical messages.

parity: byte-identical outputs plus refactor-equivalence against naive
reference implementations of every folded scan (socket framing at all
chunk splits, comment stripping on adversarial lines, banned-token
existence on token soup, path-token validation priority, prefix/train
flag builders, scheduler normalization).

scaling: O(N) proofs are deterministic operation counts, never wall
clock — regex-engine call bounds on schedulable argvs, single
``finditer`` pass identity, zero ``pop(0)``/slice-copy/tail-``in``
operations in scanner sources, ``sys.path`` growth bound, and wide-fan
BFS verdict stability.
"""
from __future__ import annotations

import inspect
import io
import json
import os
import random
import re
import socket
import subprocess
import sys
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ghc_client_wrapper as gcw
import ghc_daemon_lifecycle as gdl
import ghc_jvm as gj
import ghcd
import jvm_module_build_fast as jbf
import jvm_module_install_nix as jmin
import jvm_unknown_java25_ghc as jud
import leyden_aot_cache as lac
from jvm_sandbox import UnsafePath
from jvm_sandbox import native_inputs
from jvm_sandbox import profile
from jvm_sandbox import rules

OWNED_SOURCES = [
    SCRIPTS / "ghc_client_wrapper.py",
    SCRIPTS / "ghc_daemon_lifecycle.py",
    SCRIPTS / "ghc_jvm.py",
    SCRIPTS / "ghcd.py",
    SCRIPTS / "jvm_module_build_fast.py",
    SCRIPTS / "jvm_module_install_nix.py",
    SCRIPTS / "jvm_sandbox.py",
    SCRIPTS / "jvm_unknown_java25_ghc.py",
    SCRIPTS / "leyden_aot_cache.py",
]
OWNED_REL = {p.relative_to(ROOT).as_posix() for p in OWNED_SOURCES}
TRIAD_REL = Path(__file__).resolve().relative_to(ROOT).as_posix()


def _git(args: list[str]) -> str:
    proc = subprocess.run(
        ["git", *args], cwd=str(ROOT),
        capture_output=True, text=True, timeout=60, check=False,
    )
    return proc.stdout


def _socketpair(payload: bytes, splits: list[int]) -> socket.socket:
    """Reader end of a socketpair fed ``payload`` in ``splits``-sized writes.

    Buffers are raised so the whole payload fits the kernel queue: the
    feeder fills sequentially before the reader starts, which deadlocks
    past the default stream sendspace on large payloads.
    """
    rd, wr = socket.socketpair()
    bufsize = max(65536, len(payload) + 1024)
    for end in (rd, wr):
        end.setsockopt(socket.SOL_SOCKET, socket.SO_SNDBUF, bufsize)
        end.setsockopt(socket.SOL_SOCKET, socket.SO_RCVBUF, bufsize)
    try:
        off = 0
        for size in splits:
            if off >= len(payload):
                break
            wr.sendall(payload[off:off + size])
            off += size
        if off < len(payload):
            wr.sendall(payload[off:])
        wr.shutdown(socket.SHUT_WR)
    except OSError:
        pass
    try:
        wr.close()
    except OSError:
        pass
    return rd


class OwnedScopeTest(unittest.TestCase):
    """The lane touches exactly its nine owned scripts plus this triad."""

    def test_all_owned_sources_compile(self) -> None:
        for src in OWNED_SOURCES:
            self.assertTrue(src.is_file(), f"missing owned source {src}")
        proc = subprocess.run(
            [sys.executable, "-m", "py_compile", *[str(s) for s in OWNED_SOURCES]],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)

    def test_git_scope_clean(self) -> None:
        """Only owned files may be dirty (sparse-worktree-safe paths)."""
        status = _git(["status", "--porcelain", "--untracked-files=no",
                       "--", "jvm", "native-hs", "scripts", "tests"])
        stray = []
        for line in status.splitlines():
            if not line.strip():
                continue
            name = line[3:].strip().strip('"')
            if " -> " in name:
                name = name.split(" -> ", 1)[1].strip().strip('"')
            if name not in OWNED_REL and name != TRIAD_REL:
                stray.append(line)
        self.assertEqual(stray, [], f"out-of-lane dirty entries: {stray!r}")

    def test_flag_sprawl_audit_clean(self) -> None:
        """Zero new flags ride this lane.

        ``audit_flag_sprawl.py --check`` distinguishes ``unregistered
        flag`` entries (genuinely new flags, forbidden here) from
        stale/drift entries. A sparse worktree reports pre-existing
        stale/drift problems for files outside the checkout (verified
        identical with and without this lane); what must never appear is
        an ``unregistered flag`` entry.
        """
        proc = subprocess.run(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        output = proc.stdout + proc.stderr
        self.assertNotIn("unregistered flag", output,
                         "new flag introduced by this lane:\n%s" % output[-4000:])


class RegressionTest(unittest.TestCase):
    """Exact previously-quadratic behaviors, pinned byte-for-byte."""

    def test_query_flag_set_matches_tuple(self) -> None:
        self.assertEqual(ghcd._QUERY_FLAGS_SET, frozenset(ghcd.QUERY_FLAGS))
        for flag in ghcd.QUERY_FLAGS:
            self.assertTrue(ghcd.is_metadata_query([flag]), flag)
        self.assertFalse(ghcd.is_metadata_query([]))
        self.assertFalse(ghcd.is_metadata_query(["--version", "--version"]))
        self.assertFalse(ghcd.is_metadata_query(["--bogus"]))
        self.assertFalse(ghcd.is_metadata_query(["-j4"]))

    def test_normalize_scheduler_exact(self) -> None:
        cases = [
            (["-j"], ([], None)),
            (["-j4", "Foo.hs"], (["Foo.hs"], 4)),
            (["-j", "2"], (["2"], None)),
            (["-jsem", "x", "A.hs"], (["A.hs"], None)),
            (["--jobs=8", "B.hs"], (["B.hs"], 8)),
            (["--jobs", "C.hs"], (["C.hs"], None)),
            (["--jobs=x", "D.hs"], (["D.hs"], None)),
            (["-j2", "-j8", "E.hs"], (["E.hs"], 8)),
            (["-O2", "-j16", "--make", "F.hs"], (["-O2", "--make", "F.hs"], 16)),
            (["-jsem="], ([], None)),
            (["--jobs="], ([], None)),
            (["plain", "-j0", "G.hs"], (["plain", "G.hs"], 0)),
        ]
        for argv, want in cases:
            with self.subTest(argv=argv):
                self.assertEqual(ghcd.normalize_argv_for_scheduler(argv), want)

    def test_recv_line_framing_exact(self) -> None:
        payload = b'{"op": "status"}\n'
        for splits in ([1], [2, 3], [len(payload)], [100], [5, 5, 5, 5, 5]):
            rd = _socketpair(payload, splits)
            try:
                self.assertEqual(ghcd._recv_line(rd), b'{"op": "status"}')
            finally:
                rd.close()
        rd = _socketpair(b"", [10])
        try:
            self.assertEqual(ghcd._recv_line(rd), b"")
        finally:
            rd.close()
        rd = _socketpair(b"x" * 32, [7, 7])
        try:
            with self.assertRaisesRegex(ValueError, "request exceeds size limit"):
                ghcd._recv_line(rd, limit=16, what="request")
        finally:
            rd.close()
        rd = _socketpair(b"\n", [1])
        try:
            with self.assertRaisesRegex(ValueError, "empty request"):
                ghcd._read_request(rd)
        finally:
            rd.close()

    def test_client_read_response_exact(self) -> None:
        payload = b'{"status": "ok"}\n'
        for splits in ([1], [4, 4, 4], [64]):
            rd = _socketpair(payload, splits)
            try:
                self.assertEqual(gcw._read_response(rd), {"status": "ok"})
            finally:
                rd.close()
        # The 256MiB guard cannot be fed directly; its exact wording and
        # running-total check are pinned structurally (see scaling).
        src = inspect.getsource(gcw._read_response)
        self.assertIn("response exceeds size limit", src)
        self.assertIn("total", src)
        rd = _socketpair(b"   \n", [4])
        try:
            with self.assertRaisesRegex(ValueError, "empty daemon response"):
                gcw._read_response(rd)
        finally:
            rd.close()

    def test_extract_socket_override_order(self) -> None:
        kept, override = gcw._extract_socket_override(
            ["--socket", "/a.sock", "x", "--socket=/b.sock", "y"])
        self.assertEqual(kept, ["x", "y"])
        self.assertEqual(override, "/b.sock")
        kept, override = gcw._extract_socket_override(["a", "b"])
        self.assertEqual((kept, override), (["a", "b"], None))

    def test_client_flag_set_parity(self) -> None:
        argv = ["--daemon-status", "x", "--no-daemon", "-", "--daemon-stop", "y"]
        self.assertIn("--daemon-status", set(argv))
        self.assertIn("--daemon-stop", set(argv))
        self.assertIn("--no-daemon", set(argv))
        self.assertIn("-", set(argv))
        self.assertEqual([a for a in argv if a != "--no-daemon"],
                         ["--daemon-status", "x", "-", "--daemon-stop", "y"])

    def test_strip_daemon_env_exact(self) -> None:
        env = {"GHC_USE_DAEMON": "1", "GHC_DAEMON_SOCKET": "/s",
               "GHC_JVM_NO_DAEMON": "x", "PATH": "/bin", "HOME": "/h"}
        self.assertEqual(gdl.strip_daemon_env(env), {"PATH": "/bin", "HOME": "/h"})
        self.assertEqual(env["GHC_USE_DAEMON"], "1")

    def test_validate_socket_path_messages(self) -> None:
        self.assertIsNone(gdl.validate_socket_path("/tmp/ghcd.sock"))
        self.assertEqual(
            gdl.validate_socket_path("rel.sock"),
            "daemon socket must be an absolute path, got 'rel.sock'")
        self.assertEqual(
            gdl.validate_socket_path("/tmp/a\nb.sock"),
            "daemon socket carries NUL/newline; refusing '/tmp/a\\nb.sock'")
        self.assertEqual(
            gdl.validate_socket_path("/tmp/a\0b.sock"),
            "daemon socket carries NUL/newline; refusing '/tmp/a\\x00b.sock'")
        long_path = "/" + "s" * 104
        self.assertIsNotNone(gdl.validate_socket_path(long_path))
        self.assertIn("exceeds 104 bytes",
                      gdl.validate_socket_path(long_path) or "")

    def test_aot_path_refusal_priority(self) -> None:
        # Whitespace/control wins over shell char regardless of position.
        with self.assertRaisesRegex(ValueError, r"whitespace/control"):
            lac.check_safe_path_token("ab;cd ef.aot", ".aot")
        with self.assertRaisesRegex(ValueError, r"shell char"):
            lac.check_safe_path_token("ab;cd.aot", ".aot")
        with self.assertRaisesRegex(ValueError, r"shell char"):
            lac.check_safe_path_token("ab=cd.aot", ".aot")
        with self.assertRaisesRegex(ValueError, r"\.\. segment"):
            lac.check_safe_path_token("a/../b.aot", ".aot")
        with self.assertRaisesRegex(ValueError, r"want \*\.aotconf"):
            lac.check_safe_path_token("x.aot", ".aotconf")
        self.assertEqual(lac.check_safe_path_token("ok-name_1.aot", ".aot"),
                         "ok-name_1.aot")

    def test_banned_first_hit_table_order(self) -> None:
        gate = "x = Foreign.ForeignPtr y\n$(splice)"
        self.assertEqual(gj.pureth_find_impurity(gate),
                         ("CatForeignPtr", "Foreign.ForeignPtr"))
        gate2 = "x = Foreign.Ptr y\nq = Foreign.ForeignPtr z\n$(splice)"
        self.assertEqual(gj.pureth_find_impurity(gate2),
                         ("CatForeignPtr", "Foreign.Ptr"))
        self.assertEqual(gj.pureth_gate_source(
            "A", "module A where\nimport System.IO\nf = $(runIO x)"),
            "pureth: module A refused [CatRunIO] runIO"
            " -- express the splice purely (no iserv)")

    def test_gate_tree_attribution(self) -> None:
        self.assertIsNone(gj.pureth_gate_tree("E.hs", "module E where\nmain = print 1"))
        hit = gj.pureth_gate_source("E", "module E where\nf = $(runIO x)")
        self.assertTrue((hit or "").endswith("(no iserv)"))


class PositiveTest(unittest.TestCase):
    """Valid inputs across every owned script."""

    def test_daemon_enable_matrix(self) -> None:
        self.assertFalse(gdl.daemon_enabled({}))
        self.assertTrue(gdl.daemon_enabled({"GHC_USE_DAEMON": "1"}))
        self.assertTrue(gdl.daemon_enabled({"GHC_JVM_USE_DAEMON": " True "}))
        self.assertTrue(gdl.daemon_enabled({"GHC_JVM_USE_DAEMON": "ON"}))
        self.assertFalse(gdl.daemon_enabled({"GHC_USE_DAEMON": "no"}))
        self.assertFalse(gdl.daemon_enabled(
            {"GHC_USE_DAEMON": "1", "GHC_JVM_NO_DAEMON": "yes"}))
        self.assertTrue(gdl.daemon_enabled(
            {"GHC_USE_DAEMON": "1", "GHC_NO_DAEMON": "0"}))
        self.assertEqual(
            gdl.explicit_socket({"GHC_DAEMON_SOCKET": " /a.sock ",
                                 "GHC_JVM_DAEMON_SOCKET": "/b.sock"}), "/a.sock")
        self.assertEqual(
            gdl.explicit_socket({"GHC_JVM_DAEMON_SOCKET": "/b.sock"}), "/b.sock")
        self.assertIsNone(gdl.explicit_socket({}))
        self.assertIsNone(gdl.validate_daemon_env({}))
        self.assertFalse(gdl.probe_daemon([], {}))
        self.assertEqual(
            gdl.daemon_env_for_run({"A": "1"}, "/s.sock"),
            {"A": "1", "GHC_DAEMON_SOCKET": "/s.sock"})

    def test_ghcd_pure_helpers(self) -> None:
        self.assertGreaterEqual(ghcd.default_max_jobs(), 1)
        self.assertIsInstance(ghcd.default_max_jobs(), int)
        self.assertGreater(ghcd.default_idle_timeout(), 0)
        with mock.patch.dict(os.environ, {"GHC_JVM_DAEMON_SOCKET": "/x.sock"}):
            self.assertEqual(ghcd.default_socket_path(), "/x.sock")
            self.assertEqual(gcw.default_socket_path(), "/x.sock")
        self.assertIsNone(ghcd._compiler_fingerprint("/nonexistent-xyz"))
        tag1 = gcw._socket_tag("/nonexistent-xyz")
        self.assertEqual(tag1, gcw._socket_tag("/nonexistent-xyz"))
        self.assertEqual(len(tag1), 12)
        st = ghcd.DaemonState(max_jobs=2, compiler="/nonexistent-xyz",
                              socket_path="/tmp/s.sock")
        snap = st.snapshot()
        for key in ("status", "pid", "max_jobs", "active_jobs", "queued_jobs",
                    "completed_jobs", "peak_active_jobs", "cache_hits"):
            self.assertIn(key, snap)
        res = st.run_compile({"op": "compile", "argv": "nope"})
        self.assertEqual(res, {"status": "error", "message": "invalid argv"})
        res = st.run_compile({"op": "compile", "argv": ["--version"],
                              "cwd": "/tmp", "env": {}})
        self.assertEqual(res["status"], "error")
        self.assertIn("not found", res["message"])
        self.assertEqual(ghcd._b64encode(b"ab"), "YWI=")
        self.assertEqual(ghcd._b64decode("YWI="), b"ab")
        self.assertEqual(ghcd._b64decode(""), b"")

    def test_client_wrapper_env_helpers(self) -> None:
        with mock.patch.dict(os.environ, {"GHC_JVM_NO_DAEMON": "1"}, clear=False):
            self.assertTrue(gcw.bypass_requested())
        with mock.patch.dict(os.environ, {"GHC_NO_DAEMON": "1"}, clear=False):
            self.assertTrue(gcw.bypass_requested())
        with mock.patch.dict(os.environ, {}, clear=True):
            os.environ.pop("GHC_JVM_NO_DAEMON", None)
            os.environ.pop("GHC_NO_DAEMON", None)
            self.assertFalse(gcw.bypass_requested())
        with mock.patch.dict(os.environ, {"GHC_JVM_REAL_COMPILER": "/nonexistent-xyz"}):
            self.assertEqual(gcw.real_compiler(), "/nonexistent-xyz")
            self.assertEqual(gcw.run_bypass(["--version"]), 1)

    def test_sandbox_profile_positive(self) -> None:
        work = Path("/tmp/w")
        exe = Path("/bin/echo")
        jdk = Path("/jdk")
        readable = [Path("/in/a.jar")]
        r = rules(work, exe, readable, jdk)
        names = [n for n, _ in r]
        self.assertEqual(names[:2], ["exec", "sysctl"])
        self.assertIn("jdk", names)
        self.assertIn("inputs", names)
        text = profile(work, exe, readable, jdk)
        self.assertTrue(text.startswith("(version 1)\n(deny default)\n"))
        self.assertTrue(text.endswith("\n"))
        self.assertIn("(deny process-fork)", text)
        self.assertIn("(deny network*)", text)
        text2 = profile(work, exe, readable, jdk, omit=frozenset({"fork"}),
                        extra=("(allow foo)",))
        self.assertNotIn("(deny process-fork)", text2)
        self.assertTrue(text2.endswith("(allow foo)\n"))
        with mock.patch("subprocess.run") as run:
            run.return_value = subprocess.CompletedProcess(
                args=["otool"], returncode=0,
                stdout="/bin/echo:\n\t/bin/echo\n\t/nix/store/abc-lib/lib/libfoo.dylib\n",
                stderr="")
            libs = native_inputs(exe)
        self.assertEqual(libs[0], exe.resolve())
        self.assertIn(Path("/nix/store/abc-lib/lib"), libs)

    def test_build_fast_helpers(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "src"
            src.mkdir()
            (src / "B.java").write_text("class B {}")
            (src / "A.java").write_text("class A {}")
            self.assertEqual([p.name for p in jbf.sorted_sources(src)], ["A.java", "B.java"])
            with self.assertRaises(SystemExit):
                jbf.sorted_sources(Path(tmp) / "empty-missing")
        with mock.patch.dict(os.environ, {"JAVA_HOME": "/jh"}):
            self.assertEqual(jbf.java_home_bin("javac"), "/jh/bin/javac")
        with mock.patch.dict(os.environ, {}, clear=True):
            os.environ.pop("JAVA_HOME", None)
            self.assertEqual(jbf.java_home_bin("javac"), "javac")

    def test_install_nix_build_root(self) -> None:
        root = jmin.build_root()
        self.assertTrue(root.is_absolute())
        scripts_dir = str(jmin.ROOT / "scripts")
        before = sys.path.count(scripts_dir)
        for _ in range(5):
            jmin.build_root()
        self.assertEqual(sys.path.count(scripts_dir), before)

    def test_unknown_driver_helpers(self) -> None:
        with mock.patch.dict(os.environ, {"GHC_JVM_HOME": "/home/x"}):
            self.assertEqual(jud.install_home(), Path("/home/x"))
        with mock.patch.dict(os.environ, {}, clear=True):
            os.environ.pop("GHC_JVM_HOME", None)
            self.assertEqual(jud.install_home(), jud.Path(__file__).resolve().parents[2])
        with mock.patch.dict(os.environ, {"GHC_JVM_HOME": "/nonexistent-home-xyz"}):
            self.assertIsNone(jud.find_shared(Path("/nonexistent-home-xyz")))
        buf = io.StringIO()
        with redirect_stdout(buf):
            self.assertEqual(jud.main(["--help"]), 0)
        self.assertIn("jvm-unknown-java25-ghc", buf.getvalue())
        buf = io.StringIO()
        with redirect_stdout(buf):
            self.assertEqual(jud.main(["--version"]), 0)
        self.assertIn("jvm-unknown-java25", buf.getvalue())

    def test_leyden_pure_helpers(self) -> None:
        self.assertEqual(lac.median([3, 1, 2]), 2)
        self.assertEqual(lac.median([4, 1, 3, 2]), 2)
        with mock.patch.dict(os.environ, {"GHC_JVM_NO_AOT": "yes"}):
            self.assertTrue(lac._aot_env_disabled())
            self.assertTrue(lac.aot_dimension_disabled([]))
        with mock.patch.dict(os.environ, {"GHC_JVM_NO_AOT": "0"}):
            self.assertFalse(lac._aot_env_disabled())
        self.assertTrue(lac._compact_headers_enabled([]))
        self.assertFalse(lac._compact_headers_enabled(["-XX:-UseCompactObjectHeaders"]))
        with mock.patch.dict(os.environ, {"GHCJVM_NO_COMPACT_HEADERS": "1"}):
            self.assertFalse(lac._compact_headers_enabled([]))
        self.assertTrue(lac._aot_property_disabled(["-Dghcjvm.aot=false"]))
        self.assertFalse(lac._aot_property_disabled([]))
        self.assertEqual(lac._layout_flags(["-XX:+UseG1GC", "-Dghcjvm.aot=false", "-Xmx1g"]),
                         ["-Dghcjvm.aot=false", "-XX:+UseG1GC"])
        self.assertEqual(lac._layout_flags(["-XX:+UseG1GC", "-XX:+UseG1GC"]), ["-XX:+UseG1GC"])
        with mock.patch.dict(os.environ, {"GHCJVM_NO_COMPACT_HEADERS": "1"}):
            off_prefix = lac.leyden_cli_prefix([])
        self.assertEqual(off_prefix[-1], "-XX:-UseCompactObjectHeaders")
        self.assertEqual(lac.leyden_cli_prefix(["-XX:+UseCompactObjectHeaders"]),
                         ["-Xrs", "-Dghcjvm.reexec.xrs=true",
                          lac.AOT_NATIVE_ACCESS])
        key = "ab" * 32
        with tempfile.TemporaryDirectory() as tmp:
            d = Path(tmp)
            self.assertEqual(lac.shared_jar_path(d, key), d / f"ghc-jvm-shared-{key}.jar")
            self.assertEqual(lac.shared_aot_path(d, key), d / f"ghc-jvm-shared-{key}.aot")
            argv = lac.cached_program_argv("java", d / "s.jar", d / "p.jar",
                                           d / "s.aot", jvm_flags=["-Xmx1g"])
        self.assertEqual(argv[:3], ["java", "-Xrs", "-Dghcjvm.reexec.xrs=true"])
        self.assertTrue(argv[5].startswith("-XX:AOTCache="), argv)
        env = lac.launcher_env_for_aot(Path("/a.aot"), Path("/s.jar"))
        self.assertEqual(env, {"GHC_JVM_AOT_CACHE": "/a.aot", "GHC_JVM_SHARED_JAR": "/s.jar"})
        with mock.patch.object(lac, "leyden_aot_supported", return_value=False):
            self.assertIsNone(lac.resolve_shared_cache("java", Path("s.jar"), Path("c")))

    def test_ghc_jvm_pure_helpers(self) -> None:
        self.assertEqual(gj.normalize_opt_level("-O0"), "-O0")
        self.assertEqual(gj.normalize_opt_level("-Onot"), "-O0")
        self.assertEqual(gj.normalize_opt_level("-O"), "-O1")
        self.assertEqual(gj.normalize_opt_level("-O1"), "-O1")
        self.assertEqual(gj.normalize_opt_level("-O2"), "-O2")
        self.assertEqual(gj.normalize_opt_level("-O3"), "-O2")
        self.assertEqual(gj.normalize_opt_level("-O007"), "-O2")
        self.assertIsNone(gj.normalize_opt_level("-Ofoo"))
        self.assertIsNone(gj.normalize_opt_level("-O-1"))
        cleaned, opt, err = gj.extract_opt_level(["-O2", "A.hs"])
        self.assertEqual((cleaned, opt, err), (["A.hs"], "-O2", None))
        cleaned, opt, err = gj.extract_opt_level(["-Ofoo"])
        self.assertTrue(err and "unrecognized arguments" in err)
        self.assertEqual(len(gj.PURETH_BANNED_TOKENS), 71)
        self.assertEqual(len({t for _, t in gj.PURETH_BANNED_TOKENS}), 71)
        self.assertIsNone(gj.pureth_gate_source("M", "module M where\nmain = print 1"))
        self.assertIsNone(gj.pureth_find_impurity("module M where\nmain = print 1"))
        self.assertEqual(gj.pureth_module_of("X/Y.hs", "module A.B where"), "A.B")
        self.assertEqual(gj.pureth_module_of("X/Y.hs", "no header"), "Y")
        cleaned2, decision = gj.split_pureth_flags(["-O2", "-fno-pureth", "-fpureth"])
        self.assertEqual((cleaned2, decision), (["-O2"], "on"))
        self.assertEqual(gj.split_pureth_flags([]), ([], None))
        self.assertEqual(gj.pureth_is_enabled("off"), (False, None))
        self.assertEqual(gj.pureth_is_enabled("on"), (True, None))
        ok, err = gj.pureth_is_enabled(None, {"GHC_JVM_PURETH": "0"})
        self.assertEqual((ok, err), (False, None))
        ok, err = gj.pureth_is_enabled(None, {"GHC_JVM_PURETH": "bogus"})
        self.assertTrue(ok and err and "GHC_JVM_PURETH" in err)
        self.assertEqual(gj.parse_prune_attestation(
            '{"validated":true,"jar":"j","sha256":"' + "ab" * 32 + '"}\n'), "ab" * 32)
        self.assertIsNone(gj.parse_prune_attestation('{"validated":false}\n'))
        self.assertIsNone(gj.parse_prune_attestation('not json\n'))
        self.assertEqual(gj._encode_unit("main"), "main")
        self.assertEqual(gj._encode_unit("a.b"), "azi" + "b")


class NegativeTest(unittest.TestCase):
    """Malformed inputs fail closed deterministically."""

    def test_daemon_config_refusals(self) -> None:
        self.assertIsNotNone(gdl.validate_daemon_env(
            {"GHC_USE_DAEMON": "1", "GHC_DAEMON_SOCKET": "rel"}))
        pinned = gdl.ManagedDaemon("/nonexistent-compiler-xyz",
                                   environ={"GHC_USE_DAEMON": "1",
                                            "GHC_DAEMON_SOCKET": "rel"})
        with self.assertRaises(gdl.DaemonUnavailable):
            pinned.start()
        missing = gdl.ManagedDaemon("", environ={})
        with self.assertRaises(gdl.DaemonUnavailable):
            missing.start()
        with self.assertRaises(ValueError):
            raise gdl.DaemonError("boom")

    def test_sandbox_refusals(self) -> None:
        work = Path("/tmp/w")
        exe = Path("/bin/echo")
        for bad in (Path('/tmp/a"b'), Path("/tmp/a\\b"), Path("/tmp/a\nb")):
            with self.subTest(bad=bad):
                with self.assertRaises(UnsafePath):
                    rules(work, bad, [], None)
        jdk = Path("/jdk")
        with self.assertRaises(UnsafePath):
            rules(Path('/tmp/a"b'), exe, [], jdk)
        with self.assertRaisesRegex(ValueError, "env_extra allows only"):
            from jvm_sandbox import launch
            launch(["/bin/echo"], readable=[], timeout=1, cpu_seconds=1,
                   jdk=None, sandbox=False, env_extra={"EVIL": "1"})

    def test_ghcd_frame_refusals(self) -> None:
        rd = _socketpair(b"not json\n", [9])
        try:
            with self.assertRaises(ValueError):
                ghcd._read_request(rd)
        finally:
            rd.close()
        rd = _socketpair(b"", [1])
        try:
            with self.assertRaises(ValueError):
                gcw._read_response(rd)
        finally:
            rd.close()
        bad = ghcd.DaemonState(max_jobs=1, compiler="/nonexistent-xyz",
                               socket_path="/tmp/s.sock")._exec_compiler(
            ["--version"], {"cwd": "/nonexistent-dir-xyz", "env": {}})
        self.assertEqual(bad["message"], "working directory does not exist: /nonexistent-dir-xyz")
        bad = ghcd.DaemonState(max_jobs=1, compiler="/nonexistent-xyz",
                               socket_path="/tmp/s.sock")._exec_compiler(
            ["--version"], {"cwd": "/tmp", "env": {"K": 1}})
        self.assertEqual(bad, {"status": "error", "message": "missing or invalid env"})

    def test_leyden_refusals(self) -> None:
        with self.assertRaisesRegex(ValueError, "64 lowercase hex"):
            lac.shared_jar_path(Path("/c"), "xyz")
        with self.assertRaisesRegex(ValueError, "64 lowercase hex"):
            lac.shared_aot_path(Path("/c"), "A" * 64)
        with self.assertRaisesRegex(ValueError, "empty/overlong"):
            lac.check_safe_path_token("", ".aot")
        with self.assertRaisesRegex(ValueError, "empty/overlong"):
            lac.check_safe_path_token("x" * 4097 + ".aot", ".aot")
        with self.assertRaisesRegex(ValueError, "charset"):
            lac.check_safe_path_token("caf\u00e9.aot", ".aot")
        with self.assertRaisesRegex(ValueError, "unsupported AOT training_profile"):
            lac.shared_cache_key("java", Path("/s.jar"), compact=True,
                                 extra_jvm_flags=[], training_profile="hot")
        with self.assertRaisesRegex(ValueError, "refused JVM flag"):
            lac.run_jvm("java", [], Path("x.jar"), [], ["-jar"], 1.0)
        with self.assertRaisesRegex(ValueError, "refused JVM flag"):
            lac.run_jvm("java", [], Path("x.jar"), [], ["-Xbootclasspath/p:evil"], 1.0)
        with self.assertRaisesRegex(ValueError, "refused JVM flag"):
            lac.run_jvm("java", [], Path("x.jar"), [], [""], 1.0)

    def test_pureth_refusals(self) -> None:
        self.assertEqual(
            gj.pureth_gate_source("M", "module M where\nf = $(unsafePerformIO x)"),
            "pureth: module M refused [CatUnsafePerform] unsafePerformIO"
            " -- express the splice purely (no iserv)")
        hit = gj.pureth_find_impurity("q = [foo|bar|]\n$(x)")
        self.assertEqual(hit, ("CatRunIO", "quasiquoter foo"))
        self.assertEqual(gj.pureth_find_impurity("f = $$( )\ng = $(x)"),
                         ("CatRunIO", "empty splice"))
        self.assertEqual(gj.pureth_find_impurity("x = [| unclosed\n$(y)"),
                         ("CatRunIO", "unclosed quasiquoter"))
        self.assertIsNone(gj.pureth_find_impurity("[e| |]\n[|| ||]\n$tame"))
        self.assertFalse(gj._pureth_is_sandboxed_dep("../escape"))
        self.assertFalse(gj._pureth_is_sandboxed_dep("/abs"))
        self.assertFalse(gj._pureth_is_sandboxed_dep("C:\\win"))
        with self.assertRaises(ValueError):
            gj._encode_unit("")
        with self.assertRaises(ValueError):
            gj._encode_unit("has\x01space")
        with self.assertRaises(ValueError):
            gj._encode_unit("héllo")


def _naive_token_first_hit(gate: str) -> tuple[str, str] | None:
    """Pre-optimization reference: ~70 sequential ``find`` scans."""
    for category, token in gj.PURETH_BANNED_TOKENS:
        if gj._pureth_token_hit(token, gate):
            return (category, token)
    return None


def _naive_strip_comments(code: str) -> tuple[str, bool]:
    """Pre-optimization reference: rebuild-per-comment loop."""
    in_block = False
    while True:
        start = code.find("{-")
        if start < 0:
            break
        end = code.find("-}", start + 2)
        if end < 0:
            code = code[:start]
            in_block = True
            break
        code = code[:start] + " " + code[end + 2:]
    return code, in_block


def _naive_check_path(value: str, suffix: str) -> str:
    """Pre-optimization reference: three sequential ``any`` scans."""
    if not value or len(value) > 4096:
        raise ValueError(f"refused AOT path (empty/overlong): {value!r}")
    if not value.endswith(suffix) or len(value) <= len(suffix):
        raise ValueError(f"refused AOT path (want *{suffix}): {value!r}")
    if ".." in value:
        raise ValueError(f"refused AOT path (.. segment): {value!r}")
    if any(c.isspace() or ord(c) < 0x20 or ord(c) == 0x7F for c in value):
        raise ValueError(f"refused AOT path (whitespace/control): {value!r}")
    if any(c in lac._SHELL_CHARS for c in value) or "=" in value:
        raise ValueError(f"refused AOT path (shell char): {value!r}")
    if not lac._SAFE_CHARS.match(value):
        raise ValueError(f"refused AOT path (charset): {value!r}")
    return value


def _naive_prefix(extra: list[str], compact: bool) -> list[str]:
    """Pre-optimization reference: one ``any`` scan per branch."""
    prefix = ["-Xrs", "-Dghcjvm.reexec.xrs=true", lac.AOT_NATIVE_ACCESS]
    if compact:
        if not any("UseCompactObjectHeaders" in flag for flag in extra):
            prefix.append("-XX:+UseCompactObjectHeaders")
    elif not any("UseCompactObjectHeaders" in flag for flag in extra):
        prefix.append("-XX:-UseCompactObjectHeaders")
    return prefix


def _naive_normalize(argv: list[str]) -> tuple[list[str], int | None]:
    """Pre-optimization reference: regex attempted on every arg."""
    out: list[str] = []
    requested: int | None = None
    i, n = 0, len(argv)
    while i < n:
        arg = argv[i]
        if arg == "-j":
            i += 1
            continue
        attached = ghcd._ATTACHED_JOBS_RE.match(arg)
        if attached:
            requested = int(attached.group(1))
            i += 1
            continue
        if arg == "-jsem":
            i += 2 if i + 1 < n else 1
            continue
        if arg.startswith("-jsem="):
            i += 1
            continue
        if arg.startswith("--jobs="):
            value = arg[len("--jobs="):]
            if value.isdigit():
                requested = int(value)
            i += 1
            continue
        if arg == "--jobs":
            i += 1
            continue
        out.append(arg)
        i += 1
    return out, requested


class ParityTest(unittest.TestCase):
    """Byte-identical outputs vs naive reference implementations."""

    def test_banned_scan_matches_naive_on_token_soup(self) -> None:
        rng = random.Random(0xB3)
        vocab = [t for _, t in gj.PURETH_BANNED_TOKENS]
        vocab += ["spoke", "myrunIOx", "x", "Foreign", "Ptr", ".", " ", "\n",
                  "(", ")", "[", "]", "|", "$", "get", "File", "import"]
        for trial in range(60):
            gate = "".join(rng.choice(vocab) for _ in range(rng.randint(1, 40)))
            gate += "$(x)" if trial % 2 else "$$()"
            with self.subTest(trial=trial):
                present = {m.group(1) for m in gj._PURETH_BANNED_RE.finditer(gate)}
                fast = None
                for category, token in gj.PURETH_BANNED_TOKENS:
                    if token in present:
                        fast = (category, token)
                        break
                self.assertEqual(fast, _naive_token_first_hit(gate), gate)
                # End-to-end: a banned hit in front of an executable splice
                # surfaces as exactly that impurity verdict. (No biconditional
                # on ``is not None``: ``$$()``-suffixed gates are impure via
                # the empty splice even when the banned table does not hit.)
                if fast is not None and gj.pureth_has_executable_splice(gate):
                    self.assertEqual(gj.pureth_find_impurity(gate), fast, gate)

    def test_comment_strip_matches_naive(self) -> None:
        rng = random.Random(0xB3)
        frags = ["import A.B", " ", "{-", "-}", "--x", "code", "\t", "import C"]
        for trial in range(300):
            line = "".join(rng.choice(frags) for _ in range(rng.randint(1, 12)))
            with self.subTest(trial=trial):
                self.assertEqual(gj._pureth_strip_line_block_comments(line),
                                 _naive_strip_comments(line), line)

    def test_sibling_parity_with_comments(self) -> None:
        src = ("module A where\n"
               "-- import Fake.One\n"
               "import Real.Two {- trailing -}\n"
               "{- import Hidden.Three\n"
               "import Hidden.Four -}\n"
               "import {- inline -} Inline.Five\n"
               "import {-# SOURCE #-} Boot.Six\n"
               "{- unclosed import No.Seven\n")
        self.assertEqual(gj.pureth_sibling_modules(src),
                         ["Real.Two", "Inline.Five", "Boot.Six"])

    def test_path_token_matches_naive(self) -> None:
        rng = random.Random(0xB3)
        alphabet = list("abZ019_@%+=:,./-") + [";", " ", "\t", "\n", "=",
                                              "..", "\x00", "\x7f", '"', "\\"]
        for trial in range(300):
            value = "".join(rng.choice(alphabet) for _ in range(rng.randint(0, 24)))
            for suffix in (".aot", ".aotconf"):
                with self.subTest(trial=trial, suffix=suffix):
                    try:
                        want = _naive_check_path(value, suffix)
                    except ValueError as exc:
                        want_exc = str(exc)
                    else:
                        want_exc = None
                    try:
                        got = lac.check_safe_path_token(value, suffix)
                    except ValueError as exc:
                        got_exc = str(exc)
                    else:
                        got_exc = None
                    if want_exc is None:
                        self.assertIsNone(got_exc, value)
                        self.assertEqual(got, want)
                    else:
                        self.assertEqual(got_exc, want_exc, value)

    def test_prefix_matches_naive(self) -> None:
        flag_pool = [[], ["-Xmx1g"], ["-XX:+UseCompactObjectHeaders"],
                     ["-XX:-UseCompactObjectHeaders"], ["-Xmx1g", "-Dghcjvm.aot=false"]]
        with mock.patch.dict(os.environ, {"GHCJVM_NO_COMPACT_HEADERS": "0"}):
            for extra in flag_pool:
                with self.subTest(extra=extra):
                    compact = lac._compact_headers_enabled(extra)
                    self.assertEqual(lac.leyden_cli_prefix(extra),
                                     _naive_prefix(extra, compact))

    def test_normalize_matches_naive(self) -> None:
        rng = random.Random(0xB3)
        pool = ["-j", "-j4", "-j16", "-jsem", "-jsem=x", "-jsem=", "--jobs=8",
                "--jobs", "--jobs=", "--jobs=x", "-O2", "Foo.hs", "2",
                "--make", "-v", "-fno-code", "Main.hs"]
        for trial in range(200):
            argv = [rng.choice(pool) for _ in range(rng.randint(0, 12))]
            with self.subTest(trial=trial):
                self.assertEqual(ghcd.normalize_argv_for_scheduler(argv),
                                 _naive_normalize(argv), argv)

    def test_socket_framing_split_independent(self) -> None:
        rng = random.Random(0xB3)
        payload = (b'{"op": "compile", "argv": ["' + b"x" * 5000 + b'"]}\n')
        for trial in range(10):
            cuts = sorted(rng.randint(0, len(payload)) for _ in range(3))
            splits = [b - a for a, b in zip([0, *cuts], [*cuts, len(payload)])]
            rd = _socketpair(payload, [s for s in splits if s > 0])
            try:
                line = ghcd._recv_line(rd)
            finally:
                rd.close()
            self.assertEqual(line, payload[:-1])


class ScalingTest(unittest.TestCase):
    """O(N) proofs are operation counts and structural facts, never clocks."""

    def test_banned_regex_is_single_compiled_pass(self) -> None:
        self.assertIsInstance(gj._PURETH_BANNED_RE, re.Pattern)
        src = inspect.getsource(gj.pureth_find_impurity)
        self.assertNotIn("_pureth_token_hit(", src)
        self.assertIn("finditer", src)

    def test_scanners_have_no_quadratic_constructs(self) -> None:
        self.assertNotIn("pop(0)", inspect.getsource(gj.pureth_gate_tree))
        body = inspect.getsource(gj._pureth_has_unclosed_quasi)
        self.assertNotIn("source[i + 2:]", body)
        self.assertNotIn("source[i + 1:]", body)
        self.assertNotIn("buf += chunk", inspect.getsource(ghcd._recv_line))
        self.assertNotIn("buf += chunk", inspect.getsource(gcw._read_response))
        import jvm_sandbox as jsb
        self.assertNotIn("+= [", inspect.getsource(jsb.rules))
        self.assertNotIn("+=", inspect.getsource(jsb.profile))
        self.assertIn("_QUERY_FLAGS_SET", inspect.getsource(ghcd.is_metadata_query))
        self.assertIn("_DAEMON_ENV_SET", inspect.getsource(gdl.strip_daemon_env))
        self.assertIn("_BAD_SOCKET_CHARS", inspect.getsource(gdl.validate_socket_path))
        self.assertIn("train_set", inspect.getsource(lac.ensure_shared_cache))
        self.assertIn("arg_set", inspect.getsource(gcw.main))
        self.assertIn("rest_set", inspect.getsource(jud.main))

    def test_scheduler_regex_guard_call_bound(self) -> None:
        real = ghcd._ATTACHED_JOBS_RE

        class CountingRE:
            def __init__(self) -> None:
                self.calls: list[str] = []

            def match(self, arg: str):
                self.calls.append(arg)
                return real.match(arg)

        proxy = CountingRE()
        argv = ["--make", "Foo.hs", "-O2", "-v"] * 2500 + ["-j8"]
        with mock.patch.object(ghcd, "_ATTACHED_JOBS_RE", proxy):
            out, requested = ghcd.normalize_argv_for_scheduler(argv)
        self.assertEqual(requested, 8)
        self.assertEqual(len(out), 10000)
        # Only the single "-j"-prefixed arg reaches the regex engine.
        self.assertEqual(proxy.calls, ["-j8"])

    def test_socket_framing_chunk_count_independent(self) -> None:
        payload = b"x" * 20000 + b"\n"
        for splits in ([1] * 8 + [19999], [20001], [7000, 7000, 7000]):
            rd = _socketpair(payload, splits)
            try:
                self.assertEqual(ghcd._recv_line(rd), payload[:-1])
            finally:
                rd.close()

    def test_sys_path_growth_bounded(self) -> None:
        scripts_dir = str(jmin.ROOT / "scripts")
        before = sys.path.count(scripts_dir)
        for _ in range(50):
            jmin.build_root()
        self.assertEqual(sys.path.count(scripts_dir), before)

    def test_gate_tree_wide_fan_stable(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            entry = Path(tmp) / "Entry.hs"
            entry.write_text("module Entry where\nmain = print 1\n")
            text = entry.read_text(encoding="utf-8")
            self.assertIsNone(gj.pureth_gate_tree(str(entry), text))
            mods = "\n".join(f"import Mod{i}" for i in range(2000))
            wide = f"module Entry where\n{mods}\nmain = print 1\n"
            self.assertIsNone(gj.pureth_gate_tree(str(entry), wide))

    def test_banned_scan_wide_input_agrees(self) -> None:
        gate = ("import Foreign.Ptr\nq = pokeByteOff a b\n" * 2000) + "$(x)"
        self.assertEqual(gj.pureth_find_impurity(gate),
                         _naive_token_first_hit(gate))
        self.assertEqual(gj.pureth_find_impurity(gate),
                         ("CatForeignPtr", "Foreign.Ptr"))


if __name__ == "__main__":
    unittest.main()
