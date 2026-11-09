# SPDX-License-Identifier: Apache-2.0
"""Unified driver daemon mode: socket precedence, env precedence, flags.

Covers ``UNIFIED-DESIGN.md`` §4 ("The daemon is a driver mode") as
implemented in ``native-hs/classfile-writer/PureCompilerDaemon.hs``.

Two layers. Fast Python mirrors encode the exact §4 contract (positive,
negative, and boundary cases), and source assertions tie that contract to
the real implementation. ``TestRealHaskellDriver`` goes further: it
compiles a small test driver against the real
``PureCompilerDaemon.hs`` and ``ghcd_posix_ipc.c`` with the pinned GHC
and runs the compiled Haskell binary, so any semantic mutation of the
Haskell implementation (flag parsing, env precedence, socket resolution,
flag stripping, cold-start directory creation, lifecycle tags) fails
here instead of passing against a Python mirror.
"""
from __future__ import annotations

import contextlib
import glob
import json
import os
import re
import shutil
import stat
import subprocess
import sys
import tempfile
import time
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DAEMON_HS = ROOT / "native-hs" / "classfile-writer" / "PureCompilerDaemon.hs"
DAEMON_C = ROOT / "native-hs" / "classfile-writer" / "ghcd_posix_ipc.c"
CLASSFILE_WRITER_DIR = ROOT / "native-hs" / "classfile-writer"

sys.path.insert(0, str(ROOT / "scripts"))
from agent_env import sanitize_env  # noqa: E402

MAX_FRAME_PAYLOAD_BYTES = 256 * 1024 * 1024
TAG_COMPILE_REQ = 1
TAG_STATUS_REQ = 2
TAG_STOP_REQ = 3
VALID_REQUEST_TAGS = frozenset({TAG_COMPILE_REQ, TAG_STATUS_REQ, TAG_STOP_REQ})

MAX_TARGET_LEN = 24
MAX_COMPILER_ID_LEN = 16


# ---------------------------------------------------------------------------
# Python mirrors of the exact §4 contract (kept in sync with the .hs file;
# every mirror below has a companion TestDaemonSource* assertion, and
# TestRealHaskellDriver checks the mirrors against the compiled binary).
# ---------------------------------------------------------------------------

def default_daemon_socket_path(uid: int) -> str:
    """Legacy helper, kept for backward compatibility."""
    return f"/tmp/ghc-jvm-ghcd-{uid}/ghcd.sock"


def default_target_daemon_socket_path(target: str, compiler_id: str, uid: int) -> str:
    return f"/tmp/ghc-daemon-{uid}/{target}/{compiler_id}/ghcd.sock"


def _nonempty(value: str | None) -> str | None:
    if value is None:
        return None
    stripped = value.strip()
    return stripped if stripped else None


def _fnv1a64(data: bytes) -> int:
    h = 14695981039346656037
    for byte in data:
        h = ((h ^ byte) * 1099511628211) % (1 << 64)
    return h


def sanitize_socket_component(max_len: int, raw: str) -> str:
    """Mirror of ``sanitizeSocketComponent``: path-safe chars stay,
    everything else becomes ``_``, then truncate to ``max_len``; an
    empty or all-dots result becomes ``default`` so ``.``/``..`` can
    never traverse out of the daemon directory."""
    if max_len <= 0:
        return ""
    cleaned = "".join(
        c if (c.isascii() and (c.isalnum() or c in "-_.")) else "_"
        for c in raw
    )[:max_len]
    if not cleaned or all(c == "." for c in cleaned):
        return "default"
    return cleaned


def default_compiler_id_for_exe(exe_path: str) -> str:
    """Mirror of ``defaultCompilerIdForExe``: 12-char FNV-1a hash."""
    if not exe_path:
        return "default"
    try:
        raw = exe_path.encode("utf-8")
    except (UnicodeEncodeError, ValueError):
        return "default"
    if not raw:
        return "default"
    return format(_fnv1a64(raw) & 0xFFFFFFFFFFFF, "012x")


def resolve_daemon_socket_path(
    explicit: str | None, env: dict[str, str], uid: int, exe_path: str
) -> str:
    """Mirror of ``resolveDaemonSocketPath``: --socket, GHC_DAEMON_SOCKET,
    GHC_JVM_DAEMON_SOCKET, then the target-scoped default
    (``jvm-unknown-java25`` target, FNV-1a executable hash compiler id,
    both sanitized and bounded)."""
    if explicit is not None:
        return explicit
    override = _nonempty(env.get("GHC_DAEMON_SOCKET"))
    if override is not None:
        return override
    legacy = _nonempty(env.get("GHC_JVM_DAEMON_SOCKET"))
    if legacy is not None:
        return legacy
    raw_target = _nonempty(env.get("GHC_DAEMON_TARGET")) or ""
    raw_cid = _nonempty(env.get("GHC_DAEMON_COMPILER_ID")) or ""
    target = (
        "jvm-unknown-java25"
        if not raw_target
        else sanitize_socket_component(MAX_TARGET_LEN, raw_target)
    )
    cid = (
        default_compiler_id_for_exe(exe_path)
        if not raw_cid
        else sanitize_socket_component(MAX_COMPILER_ID_LEN, raw_cid)
    )
    return default_target_daemon_socket_path(target, cid, uid)


def _is_no_daemon(value: str | None) -> bool:
    return value is not None and bool(value.strip()) and value.strip() != "0"


def _is_use_daemon(value: str | None) -> bool:
    return (
        value is not None and value.strip().lower() in ("1", "true", "yes", "on")
    )


def should_use_daemon_by_env(
    explicit_mode: str | None, remaining_args: list[str], env: dict[str, str]
) -> bool:
    """Mirror of ``shouldUseDaemonByEnv``. ``explicit_mode`` is one of
    None, "client", "direct", "serve", "status", "stop"."""
    if explicit_mode is not None:
        return explicit_mode == "client"
    if "--help" in remaining_args or "--version" in remaining_args:
        return False
    disabled = _is_no_daemon(env.get("GHC_NO_DAEMON")) or _is_no_daemon(
        env.get("GHC_JVM_NO_DAEMON")
    )
    enabled = _is_use_daemon(env.get("GHC_USE_DAEMON")) or _is_use_daemon(
        env.get("GHC_JVM_USE_DAEMON")
    )
    return enabled and not disabled


_DAEMON_FLAGS_WITH_ARG = {"--socket", "--daemon-cores", "--idle-timeout-ms"}
_DAEMON_FLAGS_BARE = {
    "--daemon",
    "-daemon",
    "--no-daemon",
    "--daemon-serve",
    "--daemon-status",
    "--daemon-stop",
}


def strip_daemon_flags(argv: list[str]) -> list[str]:
    """Mirror of ``normalizeDaemonArgv``/``stripDaemonFlags`` for the
    daemon routing flags (parallelism flags excluded)."""
    out: list[str] = []
    i = 0
    while i < len(argv):
        arg = argv[i]
        if arg in _DAEMON_FLAGS_BARE:
            i += 1
            continue
        if arg in _DAEMON_FLAGS_WITH_ARG:
            i += 2  # drop flag and its value (or just the flag if dangling)
            continue
        if (
            arg.startswith("--socket=")
            or arg.startswith("--daemon-cores=")
            or arg.startswith("--idle-timeout-ms=")
        ):
            i += 1
            continue
        out.append(arg)
        i += 1
    return out


def classify_frame_header(length: int) -> str:
    """Mirror of the ``readFrame`` size gate: oversized frames refused."""
    if length > MAX_FRAME_PAYLOAD_BYTES:
        return "refused: frame exceeds maximum payload size"
    return "accepted"


def classify_request_tag(tag: int) -> str:
    """Mirror of ``handleClient`` dispatch: unknown tags refused cleanly."""
    if tag in VALID_REQUEST_TAGS:
        return "dispatched"
    return "refused: unknown request tag"


@contextlib.contextmanager
def _env(**overrides: str | None):
    """Temporarily set/unset os.environ entries (None unsets)."""
    sentinel = object()
    saved: dict[str, object | None] = {}
    for key, value in overrides.items():
        saved[key] = os.environ.get(key, sentinel)
        if value is None:
            os.environ.pop(key, None)
        else:
            os.environ[key] = value
    try:
        yield
    finally:
        for key, value in saved.items():
            if value is sentinel:
                os.environ.pop(key, None)
            else:
                os.environ[key] = value  # type: ignore[assignment]


class TestSocketPrecedence(unittest.TestCase):
    def test_explicit_socket_wins_over_both_env_vars(self) -> None:
        env = {
            "GHC_DAEMON_SOCKET": "/tmp/new.sock",
            "GHC_JVM_DAEMON_SOCKET": "/tmp/old.sock",
        }
        self.assertEqual(
            resolve_daemon_socket_path("/tmp/explicit.sock", env, 1000, "/bin/x"),
            "/tmp/explicit.sock",
        )

    def test_ghc_daemon_socket_wins_over_legacy_alias(self) -> None:
        env = {
            "GHC_DAEMON_SOCKET": "/tmp/new.sock",
            "GHC_JVM_DAEMON_SOCKET": "/tmp/old.sock",
        }
        self.assertEqual(
            resolve_daemon_socket_path(None, env, 1000, "/bin/x"), "/tmp/new.sock"
        )

    def test_legacy_alias_wins_over_default(self) -> None:
        env = {"GHC_JVM_DAEMON_SOCKET": "/tmp/old.sock"}
        self.assertEqual(
            resolve_daemon_socket_path(None, env, 1000, "/bin/x"), "/tmp/old.sock"
        )

    def test_empty_env_values_fall_through_to_default(self) -> None:
        env = {"GHC_DAEMON_SOCKET": "   ", "GHC_JVM_DAEMON_SOCKET": ""}
        self.assertEqual(
            resolve_daemon_socket_path(None, env, 1000, "/bin/driver"),
            default_target_daemon_socket_path(
                "jvm-unknown-java25",
                default_compiler_id_for_exe("/bin/driver"),
                1000,
            ),
        )

    def test_default_is_target_scoped_without_env(self) -> None:
        self.assertEqual(
            resolve_daemon_socket_path(None, {}, 1000, "/bin/driver"),
            "/tmp/ghc-daemon-1000/jvm-unknown-java25/"
            + default_compiler_id_for_exe("/bin/driver")
            + "/ghcd.sock",
        )

    def test_default_compiler_id_is_12_hex(self) -> None:
        cid = default_compiler_id_for_exe("/bin/driver")
        self.assertRegex(cid, r"^[0-9a-f]{12}$")
        self.assertEqual(default_compiler_id_for_exe(""), "default")

    def test_target_scoped_default_separates_targets(self) -> None:
        first = default_target_daemon_socket_path(
            "jvm-unknown-java25", "bindist-a", 1000
        )
        second = default_target_daemon_socket_path(
            "wasm32-wasi", "bindist-a", 1000
        )
        third = default_target_daemon_socket_path(
            "jvm-unknown-java25", "bindist-b", 1000
        )
        self.assertEqual(
            first, "/tmp/ghc-daemon-1000/jvm-unknown-java25/bindist-a/ghcd.sock"
        )
        self.assertNotEqual(first, second)
        self.assertNotEqual(first, third)
        self.assertNotEqual(second, third)

    def test_target_env_selects_scoped_default(self) -> None:
        env = {
            "GHC_DAEMON_TARGET": "jvm-unknown-java25",
            "GHC_DAEMON_COMPILER_ID": "bindist-a",
        }
        self.assertEqual(
            resolve_daemon_socket_path(None, env, 1000, "/bin/driver"),
            "/tmp/ghc-daemon-1000/jvm-unknown-java25/bindist-a/ghcd.sock",
        )

    def test_socket_env_still_wins_over_target_env(self) -> None:
        env = {
            "GHC_DAEMON_SOCKET": "/tmp/pinned.sock",
            "GHC_DAEMON_TARGET": "jvm-unknown-java25",
            "GHC_DAEMON_COMPILER_ID": "bindist-a",
        }
        self.assertEqual(
            resolve_daemon_socket_path(None, env, 1000, "/bin/driver"),
            "/tmp/pinned.sock",
        )

    def test_hostile_target_env_cannot_escape(self) -> None:
        env = {"GHC_DAEMON_TARGET": "../../etc/cron.d/x"}
        resolved = resolve_daemon_socket_path(None, env, 1000, "/bin/driver")
        component = resolved.split("/")[3]
        self.assertNotIn("/", component)
        self.assertNotEqual(component, "..")
        self.assertNotEqual(component, ".")
        self.assertLessEqual(len(component), MAX_TARGET_LEN)

    def test_overlong_components_are_bounded(self) -> None:
        env = {"GHC_DAEMON_TARGET": "t" * 100, "GHC_DAEMON_COMPILER_ID": "c" * 100}
        resolved = resolve_daemon_socket_path(None, env, 1000, "/bin/driver")
        parts = resolved.split("/")
        self.assertLessEqual(len(parts[3]), MAX_TARGET_LEN)
        self.assertLessEqual(len(parts[4]), MAX_COMPILER_ID_LEN)
        self.assertLessEqual(len(resolved + ".daemon.lock"), 96)

    def test_default_lock_path_fits_unix_sun_path(self) -> None:
        resolved = resolve_daemon_socket_path(None, {}, 4294967295, "/bin/driver")
        self.assertLessEqual(len(resolved), 104)
        self.assertLessEqual(len(resolved + ".daemon.lock"), 96)


class TestSanitizeMirror(unittest.TestCase):
    def test_safe_chars_preserved(self) -> None:
        self.assertEqual(
            sanitize_socket_component(24, "jvm-unknown-java25"), "jvm-unknown-java25"
        )
        self.assertEqual(sanitize_socket_component(16, "aB0-_.z"), "aB0-_.z")

    def test_slash_and_specials_become_underscore(self) -> None:
        self.assertEqual(sanitize_socket_component(24, "a/b"), "a_b")
        self.assertEqual(sanitize_socket_component(24, "a:b;c"), "a_b_c")
        self.assertEqual(sanitize_socket_component(24, "../.."), ".._..")

    def test_non_ascii_becomes_underscore(self) -> None:
        self.assertEqual(sanitize_socket_component(24, "é"), "_")

    def test_truncation(self) -> None:
        self.assertEqual(sanitize_socket_component(3, "abcdef"), "abc")
        self.assertEqual(len(sanitize_socket_component(24, "t" * 100)), 24)

    def test_empty_and_nonpositive(self) -> None:
        self.assertEqual(sanitize_socket_component(24, ""), "default")
        self.assertEqual(sanitize_socket_component(0, "abc"), "")

    def test_dot_components_become_default(self) -> None:
        for raw in (".", "..", "...", "...."):
            with self.subTest(raw=raw):
                self.assertEqual(sanitize_socket_component(24, raw), "default")
                self.assertEqual(sanitize_socket_component(16, raw), "default")
        # Non-dot content is preserved.
        self.assertEqual(sanitize_socket_component(24, ".._.."), ".._..")
        self.assertEqual(sanitize_socket_component(24, "a_b"), "a_b")


class TestEnvPrecedence(unittest.TestCase):
    def test_no_daemon_overrides_both_use_vars(self) -> None:
        for no_var in ("GHC_NO_DAEMON", "GHC_JVM_NO_DAEMON"):
            for use_var in ("GHC_USE_DAEMON", "GHC_JVM_USE_DAEMON"):
                with self.subTest(no=no_var, use=use_var):
                    self.assertFalse(
                        should_use_daemon_by_env(
                            None, ["Main.hs"], {no_var: "1", use_var: "1"}
                        )
                    )

    def test_empty_or_zero_no_daemon_does_not_disable(self) -> None:
        for value in ("", "   ", "0"):
            with self.subTest(value=repr(value)):
                self.assertTrue(
                    should_use_daemon_by_env(
                        None,
                        ["Main.hs"],
                        {"GHC_NO_DAEMON": value, "GHC_USE_DAEMON": "1"},
                    )
                )

    def test_either_use_var_opts_in(self) -> None:
        for use_var in ("GHC_USE_DAEMON", "GHC_JVM_USE_DAEMON"):
            with self.subTest(use=use_var):
                self.assertTrue(
                    should_use_daemon_by_env(None, ["Main.hs"], {use_var: "1"})
                )

    def test_use_var_spellings(self) -> None:
        for value in ("1", "true", "yes", "on", "TRUE", "Yes"):
            with self.subTest(value=value):
                self.assertTrue(
                    should_use_daemon_by_env(
                        None, ["Main.hs"], {"GHC_USE_DAEMON": value}
                    )
                )
        for value in ("2", "false", "no", "off", "maybe"):
            with self.subTest(value=value):
                self.assertFalse(
                    should_use_daemon_by_env(
                        None, ["Main.hs"], {"GHC_USE_DAEMON": value}
                    )
                )

    def test_no_use_var_stays_single_process(self) -> None:
        self.assertFalse(should_use_daemon_by_env(None, ["Main.hs"], {}))

    def test_explicit_daemon_overrides_no_daemon(self) -> None:
        self.assertTrue(
            should_use_daemon_by_env(
                "client", ["Main.hs"], {"GHC_NO_DAEMON": "1"}
            )
        )

    def test_explicit_no_daemon_overrides_use_daemon(self) -> None:
        self.assertFalse(
            should_use_daemon_by_env(
                "direct", ["Main.hs"], {"GHC_USE_DAEMON": "1"}
            )
        )

    def test_explicit_server_modes_do_not_select_client(self) -> None:
        for mode in ("serve", "status", "stop"):
            with self.subTest(mode=mode):
                self.assertFalse(
                    should_use_daemon_by_env(
                        mode, [], {"GHC_USE_DAEMON": "1"}
                    )
                )


class TestDaemonFlags(unittest.TestCase):
    def test_strip_daemon_routing_flags(self) -> None:
        argv = [
            "--daemon",
            "-daemon",
            "--no-daemon",
            "--daemon-serve",
            "--daemon-status",
            "--daemon-stop",
            "--socket",
            "/tmp/x.sock",
            "--socket=/tmp/y.sock",
            "--daemon-cores",
            "2",
            "--daemon-cores=4",
            "--idle-timeout-ms",
            "9",
            "--idle-timeout-ms=10",
            "-O1",
            "-o",
            "app.jar",
            "Main.hs",
        ]
        self.assertEqual(
            strip_daemon_flags(argv), ["-O1", "-o", "app.jar", "Main.hs"]
        )

    def test_dangling_socket_flag_is_dropped(self) -> None:
        self.assertEqual(strip_daemon_flags(["--socket"]), [])
        self.assertEqual(strip_daemon_flags(["Main.hs", "--socket"]), ["Main.hs"])

    def test_similar_prefixes_are_preserved(self) -> None:
        argv = ["--socketed", "-daemonize", "--daemon-cores-extra"]
        self.assertEqual(strip_daemon_flags(argv), argv)


class TestFrameSecurity(unittest.TestCase):
    def test_frame_at_limit_accepted(self) -> None:
        self.assertEqual(classify_frame_header(MAX_FRAME_PAYLOAD_BYTES), "accepted")

    def test_oversized_frame_refused(self) -> None:
        self.assertTrue(
            classify_frame_header(MAX_FRAME_PAYLOAD_BYTES + 1).startswith("refused")
        )

    def test_known_tags_dispatched(self) -> None:
        for tag in (1, 2, 3):
            self.assertEqual(classify_request_tag(tag), "dispatched")

    def test_invalid_tag_refused_cleanly(self) -> None:
        for tag in (0, 4, 100, 101, 255):
            with self.subTest(tag=tag):
                self.assertTrue(classify_request_tag(tag).startswith("refused"))


class TestDaemonSourceContract(unittest.TestCase):
    """Tie the §4 contract to ``PureCompilerDaemon.hs`` itself."""

    @classmethod
    def setUpClass(cls) -> None:
        if not DAEMON_HS.is_file():
            raise unittest.SkipTest(f"missing {DAEMON_HS}")
        cls.source = DAEMON_HS.read_text(encoding="utf-8")
        cls.c_source = (
            DAEMON_C.read_text(encoding="utf-8") if DAEMON_C.is_file() else ""
        )

    def test_socket_precedence_order_in_source(self) -> None:
        src = self.source
        resolve_at = src.index("resolveDaemonSocketPath :: Maybe FilePath")
        body = src[resolve_at : resolve_at + 2500]
        i_new = body.index('"GHC_DAEMON_SOCKET"')
        i_old = body.index('"GHC_JVM_DAEMON_SOCKET"')
        i_uid = body.index("c_ghcd_geteuid")
        # resolveDaemonSocketPath checks the new name before the alias,
        # and both before falling back to the uid default.
        self.assertLess(i_new, i_old)
        self.assertLess(i_old, i_uid)

    def test_socket_defaults_in_source(self) -> None:
        src = self.source
        self.assertIn("/tmp/ghc-jvm-ghcd-", src)
        self.assertIn("/tmp/ghc-daemon-", src)
        self.assertIn("defaultTargetDaemonSocketPath", src)
        self.assertIn("defaultDaemonSocketPath", src)
        self.assertIn('"GHC_DAEMON_TARGET"', src)
        self.assertIn('"GHC_DAEMON_COMPILER_ID"', src)
        self.assertIn("resolveDefaultCompilerId", src)
        self.assertIn("sanitizeSocketComponent", src)
        self.assertIn("defaultCompilerIdForExe", src)
        # The default is always the target-scoped path, hashed off the
        # executable: no legacy fallback in the resolver body.
        resolve_at = src.index("resolveDaemonSocketPath :: Maybe FilePath")
        body = src[resolve_at : resolve_at + 2500]
        self.assertRegex(body, r"defaultTargetDaemonSocketPath\s+t\s+c\s+uidInt")
        self.assertNotIn("defaultDaemonSocketPath", body)

    def test_socket_length_budget_in_source(self) -> None:
        src = self.source
        self.assertIn("maxDaemonTargetLen = 24", src)
        self.assertIn("maxDaemonCompilerIdLen = 16", src)

    def test_sanitize_dot_traversal_in_source(self) -> None:
        src = self.source
        # Dotted components collapse the hierarchy, so they map to default.
        self.assertIn('all (== \'.\') cleaned', src)
        self.assertIn('"default"', src)

    def test_server_flag_spellings_in_source(self) -> None:
        src = self.source
        # -daemon starts the server; --daemon stays the auto-spawning client.
        self.assertRegex(
            src, r'\(\"-daemon\" : rest\)[\s\S]*?ModeDaemonServe'
        )
        self.assertRegex(
            src, r'\(\"--daemon\" : rest\)[\s\S]*?ModeDaemonClient'
        )
        self.assertRegex(
            src, r'\(\"--daemon-serve\" : rest\)[\s\S]*?ModeDaemonServe'
        )

    def test_flag_stripping_in_source(self) -> None:
        src = self.source
        for flag in (
            '"--daemon"',
            '"-daemon"',
            '"--no-daemon"',
            '"--daemon-serve"',
            '"--daemon-status"',
            '"--daemon-stop"',
            '"--daemon-cores"',
            '"--socket"',
        ):
            with self.subTest(flag=flag):
                block = src[src.index("normalizeDaemonArgv ::") : src.index(
                    "stripDaemonFlags ::"
                )]
                self.assertIn(flag, block)
        self.assertIn("stripDaemonFlags = normalizeDaemonArgv", src)

    def test_env_precedence_in_source(self) -> None:
        src = self.source
        for var in (
            '"GHC_NO_DAEMON"',
            '"GHC_JVM_NO_DAEMON"',
            '"GHC_USE_DAEMON"',
            '"GHC_JVM_USE_DAEMON"',
        ):
            with self.subTest(var=var):
                self.assertIn(var, src[src.index("shouldUseDaemonByEnv") :])
        # Non-empty and != "0" disables; explicit mode wins outright.
        self.assertIn('t /= "0"', src)
        self.assertIn("dcExplicitMode cfg = return (dcMode cfg == ModeDaemonClient)", src)

    def test_frame_security_in_source(self) -> None:
        src = self.source
        self.assertIn("maxFramePayloadBytes = 256 * 1024 * 1024", src)
        self.assertIn("len > maxFramePayloadBytes", src)
        self.assertIn("daemon frame exceeds maximum payload size", src)
        # Unknown request tags fall through without a response or crash.
        self.assertIn("| otherwise -> return ()", src)
        for tag, value in (
            ("tagCompileReq", "1"),
            ("tagStatusReq", "2"),
            ("tagStopReq", "3"),
            ("tagCompileResp", "101"),
            ("tagStatusResp", "102"),
            ("tagStopResp", "103"),
        ):
            with self.subTest(tag=tag):
                self.assertIn(f"{tag} :: Word8", src)
                self.assertIn(f"{tag} = {value}", src)

    def test_secure_dir_creation_in_haskell_source(self) -> None:
        src = self.source
        self.assertIn('"ghcd_ensure_secure_dir"', src)
        self.assertIn("c_ghcd_ensure_secure_dir", src)
        self.assertIn("ensureSecureDir :: FilePath -> IO Bool", src)
        # Parents are ensured before the serve lock/bind and before the
        # client spawn lock.
        self.assertIn("ensureSecureDir (takeDirectory sockPath)", src)

    def test_nested_dir_creation_in_c_source(self) -> None:
        self.assertTrue(DAEMON_C.is_file(), f"missing {DAEMON_C}")
        src = self.c_source
        # Missing ancestors are created (not just the leaf), then verified.
        self.assertIn("mkdir(prefix, 0700)", src)
        self.assertIn("chmod(prefix, 0700)", src)
        # Private hierarchy is strict: lstat (no symlink following),
        # euid ownership, exactly 0700, refusing with EACCES; ancestors
        # above ghc-daemon-* only need stat()==0 && S_ISDIR.
        self.assertIn("lstat(prefix", src)
        self.assertIn("st.st_uid != geteuid()", src)
        self.assertIn("(st.st_mode & 0777) != 0700", src)
        self.assertIn("EACCES", src)
        self.assertIn("ghc-daemon-", src)
        self.assertIn("S_ISDIR", src)
        self.assertIn("ghcd_ensure_secure_dir", src)
        self.assertIn("snprintf", src)

    def test_new_helpers_exported(self) -> None:
        exports = self.source[
            self.source.index("module PureCompilerDaemon") : self.source.index(
                ") where"
            )
        ]
        for name in (
            "resolveDaemonSocketPath",
            "defaultDaemonSocketPath",
            "defaultTargetDaemonSocketPath",
            "defaultDaemonTarget",
            "defaultDaemonCompilerId",
            "defaultCompilerIdForExe",
            "sanitizeSocketComponent",
            "maxDaemonTargetLen",
            "maxDaemonCompilerIdLen",
            "ensureSecureDir",
            "stripDaemonFlags",
            "resolveSocketPath",
        ):
            with self.subTest(name=name):
                self.assertIn(name, exports)


# ---------------------------------------------------------------------------
# Real compiled-Haskell driver tests.
#
# A small Haskell test driver is compiled (in setUpClass) against the real
# ``native-hs/classfile-writer/PureCompilerDaemon.hs`` and
# ``native-hs/classfile-writer/ghcd_posix_ipc.c`` with the pinned GHC, then
# executed for every flag/env/socket combination below. Any semantic
# mutation of the Haskell implementation fails here.
# ---------------------------------------------------------------------------

DRIVER_HS = """-- SPDX-License-Identifier: Apache-2.0
-- Test driver for the unified-driver daemon tests: a thin dispatcher over
-- the real PureCompilerDaemon implementation with a stub job runner.
module Main (main) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import Data.List (intercalate)
import System.Environment (getArgs, getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)

import JarWriter (encodeUtf8)
import PureCompilerDaemon

die :: String -> IO a
die msg = do
  hPutStrLn stderr ("driver: " ++ msg)
  exitWith (ExitFailure 2)

printIndexed :: String -> [String] -> IO ()
printIndexed prefix vals =
  mapM_ (\\(i, v) -> putStrLn (prefix ++ "_" ++ show (i :: Int) ++ "=" ++ v))
    (zip [0 ..] vals)

doParse :: [String] -> IO ()
doParse args = case parseDaemonFlags args of
  Left err -> putStrLn ("error=" ++ err)
  Right cfg -> do
    putStrLn ("mode=" ++ show (dcMode cfg))
    putStrLn ("explicit=" ++ show (dcExplicitMode cfg))
    putStrLn ("socket=" ++ maybe "None" id (dcSocketPath cfg))
    putStrLn ("cores=" ++ maybe "None" show (dcCores cfg))
    putStrLn ("idle=" ++ maybe "None" show (dcIdleTimeoutMs cfg))
    putStrLn ("repo=" ++ maybe "None" id (dcRepoRoot cfg))
    putStrLn ("remaining_count=" ++ show (length (dcRemainingArgs cfg)))
    printIndexed "remaining" (dcRemainingArgs cfg)

doUseDaemon :: [String] -> IO ()
doUseDaemon args = case parseDaemonFlags args of
  Left err -> putStrLn ("error=" ++ err)
  Right cfg -> do
    use <- shouldUseDaemonByEnv cfg
    putStrLn ("daemon=" ++ show use)

doResolve :: [String] -> IO ()
doResolve rest = do
  explicit <- case rest of
    [] -> return Nothing
    ["--socket", p] -> return (Just p)
    _ -> die ("resolve-socket takes no args or --socket PATH, got: " ++ show rest)
  path <- resolveDaemonSocketPath explicit
  putStrLn ("socket=" ++ path)

doStrip :: [String] -> IO ()
doStrip args = do
  let stripped = stripDaemonFlags args
  putStrLn ("stripped_count=" ++ show (length stripped))
  printIndexed "stripped" stripped

locateStub :: Maybe FilePath -> IO (Either String FilePath)
locateStub mRoot = do
  envRoot <- lookupEnv "DRIVER_REPO_ROOT"
  return (Right (case mRoot of
    Just r -> r
    Nothing -> maybe "." id envRoot))

runnerStub :: CompilerJobRunner
runnerStub _ _ _ argv stdinBs =
  case encodeUtf8 ("ARGS:" ++ intercalate "\\n" argv ++ "\\nSTDIN:") of
    Right prefix -> return (0, prefix <> stdinBs <> BSC.pack "\\n", BS.empty, False)
    Left _ -> return (1, BS.empty, BSC.pack "driver: argv encoding refused\\n", False)

doServe :: [String] -> IO ()
doServe args = case parseDaemonFlags args of
  Left err -> die err
  Right cfg -> runDaemonServe locateStub runnerStub cfg

doClient :: [String] -> IO ()
doClient args = case parseDaemonFlags args of
  Left err -> die err
  Right cfg -> runDaemonClientCompile locateStub cfg

doStatus :: [String] -> IO ()
doStatus rest = do
  sock <- case rest of
    [] -> return Nothing
    ["--socket", p] -> return (Just p)
    _ -> die ("status takes no args or --socket PATH, got: " ++ show rest)
  runDaemonStatus DaemonConfig
    { dcMode = ModeDaemonStatus
    , dcExplicitMode = True
    , dcSocketPath = sock
    , dcCores = Nothing
    , dcIdleTimeoutMs = Nothing
    , dcRepoRoot = Nothing
    , dcRemainingArgs = []
    }

doStop :: [String] -> IO ()
doStop rest = do
  sock <- case rest of
    [] -> return Nothing
    ["--socket", p] -> return (Just p)
    _ -> die ("stop takes no args or --socket PATH, got: " ++ show rest)
  runDaemonStop DaemonConfig
    { dcMode = ModeDaemonStop
    , dcExplicitMode = True
    , dcSocketPath = sock
    , dcCores = Nothing
    , dcIdleTimeoutMs = Nothing
    , dcRepoRoot = Nothing
    , dcRemainingArgs = []
    }

doEnsureDir :: [String] -> IO ()
doEnsureDir [p] = do
  ok <- ensureSecureDir p
  putStrLn ("ok=" ++ show ok)
doEnsureDir _ = die "ensure-dir takes exactly one path"

main :: IO ()
main = do
  args <- getArgs
  case args of
    ("parse-mode" : rest) -> doParse rest
    ("use-daemon" : rest) -> doUseDaemon rest
    ("resolve-socket" : rest) -> doResolve rest
    ("target-path" : t : c : [u]) ->
      putStrLn ("socket=" ++ defaultTargetDaemonSocketPath t c (read u))
    ("legacy-path" : [u]) ->
      putStrLn ("socket=" ++ defaultDaemonSocketPath (read u))
    ("compiler-id" : [p]) -> putStrLn ("cid=" ++ defaultCompilerIdForExe p)
    ("exe-path" : []) -> do
      exe <- getExecutablePath
      putStrLn ("exe=" ++ exe)
    ("sanitize" : ms : [v]) ->
      putStrLn ("sanitized=" ++ sanitizeSocketComponent (read ms) v)
    ("strip" : rest) -> doStrip rest
    ("bounds" : []) -> do
      putStrLn ("target_max=" ++ show maxDaemonTargetLen)
      putStrLn ("cid_max=" ++ show maxDaemonCompilerIdLen)
    ("serve" : rest) -> doServe rest
    ("--daemon-serve" : rest) -> doServe ("--daemon-serve" : rest)
    ("client-compile" : rest) -> doClient rest
    ("status" : rest) -> doStatus rest
    ("stop" : rest) -> doStop rest
    ("ensure-dir" : rest) -> doEnsureDir rest
    _ -> die "unknown driver command"
"""

DAEMON_ENV_KEYS = (
    "GHC_DAEMON_SOCKET",
    "GHC_JVM_DAEMON_SOCKET",
    "GHC_DAEMON_TARGET",
    "GHC_DAEMON_COMPILER_ID",
    "GHC_NO_DAEMON",
    "GHC_JVM_NO_DAEMON",
    "GHC_USE_DAEMON",
    "GHC_JVM_USE_DAEMON",
)

INCLUDE_DIRS = (
    "native-hs/classfile-writer",
    "native-hs/plan-model",
    "native-hs/jstg-reader",
    "native-hs/jstg-ast",
    "native-hs/link-metadata",
    "native-hs/metadata-reachability",
)


def _kv(output: str) -> dict[str, str]:
    result: dict[str, str] = {}
    for line in output.splitlines():
        if "=" in line:
            key, _, value = line.partition("=")
            result[key.strip()] = value
    return result


def _indexed(kv: dict[str, str], prefix: str) -> list[str]:
    items: list[str] = []
    index = 0
    while f"{prefix}_{index}" in kv:
        items.append(kv[f"{prefix}_{index}"])
        index += 1
    return items


class TestRealHaskellDriver(unittest.TestCase):
    """Run the real compiled ``PureCompilerDaemon`` for every combination."""

    BUILD_TIMEOUT = 900
    RUN_TIMEOUT = 120

    @classmethod
    def setUpClass(cls) -> None:
        for path in (DAEMON_HS, DAEMON_C):
            if not path.is_file():
                raise unittest.SkipTest(f"missing {path}")
        cls.workdir = Path(tempfile.mkdtemp(prefix="ghcd-real-driver-"))
        cls.addClassCleanup(shutil.rmtree, str(cls.workdir), True)
        cls.env = sanitize_env()
        cls.ghc = cls._find_working_ghc()
        cls.driver = cls._build_driver()
        cls.repo = cls._build_repo_fixture()
        denv = dict(cls.env)
        for key in DAEMON_ENV_KEYS:
            denv.pop(key, None)
        denv["DRIVER_REPO_ROOT"] = str(cls.repo)
        cls.denv = denv
        cls.exe_path = cls._driver_value(["exe-path"])["exe"]
        cls.uid = os.geteuid()

    @classmethod
    def _find_working_ghc(cls) -> str:
        candidates: list[str] = []
        found = shutil.which("ghc")
        if found:
            candidates.append(found)
        for path in sorted(glob.glob("/nix/store/*-ghc-9.14*/bin/ghc")):
            if path not in candidates:
                candidates.append(path)
        if not candidates:
            raise unittest.SkipTest("no pinned GHC candidate on PATH or /nix/store")
        probe_src = cls.workdir / "Probe.hs"
        probe_src.write_text(
            "module Main where\n"
            'main :: IO ()\nmain = putStrLn "probe-ok"\n',
            encoding="utf-8",
        )
        errors: list[str] = []
        for index, ghc in enumerate(candidates):
            if not os.path.isfile(ghc) or not os.access(ghc, os.X_OK):
                errors.append(f"{ghc}: not executable")
                continue
            try:
                version = subprocess.run(
                    [ghc, "--numeric-version"],
                    env=cls.env,
                    stdout=subprocess.PIPE,
                    stderr=subprocess.PIPE,
                    timeout=60,
                )
            except (OSError, subprocess.SubprocessError) as exc:
                errors.append(f"{ghc}: {exc}")
                continue
            if version.returncode != 0:
                errors.append(f"{ghc}: --numeric-version rc={version.returncode}")
                continue
            out_bin = cls.workdir / f"probe-{index}"
            try:
                build = subprocess.run(
                    [ghc, "--make", "-O0", "-o", str(out_bin), str(probe_src)],
                    cwd=str(cls.workdir),
                    env=cls.env,
                    stdout=subprocess.PIPE,
                    stderr=subprocess.PIPE,
                    timeout=300,
                )
            except (OSError, subprocess.SubprocessError) as exc:
                errors.append(f"{ghc}: probe build error {exc}")
                continue
            if build.returncode != 0:
                errors.append(f"{ghc}: probe build rc={build.returncode}")
                continue
            try:
                run = subprocess.run(
                    [str(out_bin)],
                    env=cls.env,
                    stdout=subprocess.PIPE,
                    stderr=subprocess.PIPE,
                    timeout=60,
                )
            except (OSError, subprocess.SubprocessError) as exc:
                errors.append(f"{ghc}: probe run error {exc}")
                continue
            if run.returncode == 0 and run.stdout.strip() == b"probe-ok":
                return ghc
            errors.append(f"{ghc}: probe run rc={run.returncode}")
        raise unittest.SkipTest(f"no working GHC 9.14 compiler ({'; '.join(errors)})")

    @classmethod
    def _build_driver(cls) -> Path:
        src = cls.workdir / "DriverMain.hs"
        src.write_text(DRIVER_HS, encoding="utf-8")
        out_bin = cls.workdir / "ghcd-driver"
        objdir = cls.workdir / "obj"
        objdir.mkdir(parents=True, exist_ok=True)
        cmd = [
            cls.ghc,
            "--make",
            "-O0",
            "-threaded",
            "-hide-all-packages",
            "-package",
            "base",
            "-package",
            "bytestring",
            "-package",
            "containers",
            "-package",
            "directory",
            "-package",
            "filepath",
            "-package",
            "process",
            *(f"-i{ROOT / rel}" for rel in INCLUDE_DIRS),
            str(DAEMON_C),
            str(src),
            "-outputdir",
            str(objdir),
            "-o",
            str(out_bin),
        ]
        try:
            build = subprocess.run(
                cmd,
                cwd=str(ROOT),
                env=cls.env,
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                timeout=cls.BUILD_TIMEOUT,
            )
        except subprocess.TimeoutExpired as exc:
            raise AssertionError(f"driver build timed out: {exc}") from exc
        if build.returncode != 0:
            raise AssertionError(
                "driver build failed:\\n" + build.stderr.decode("utf-8", "replace")[-4000:]
            )
        if not out_bin.is_file():
            raise AssertionError("driver build produced no binary")
        return out_bin

    @classmethod
    def _build_repo_fixture(cls) -> Path:
        """Minimal repo layout satisfying ``preloadBootCache`` via ``runDaemonServe``."""
        repo = cls.workdir / "repo"
        link_payload = b"{}"
        boot_jar = repo / ".build" / "boot-archive" / "boot-archive.jar"
        stored_jar = repo / ".build" / "boot-archive" / "boot-links-stored.jar"
        bcprov_jar = repo / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
        for jar_path, entries in (
            (boot_jar, [("M/A.link.json", link_payload)]),
            (stored_jar, [("M/A.link.json", link_payload)]),
            (bcprov_jar, [("org/bouncycastle/X.class", b"fake-class-bytes")]),
        ):
            jar_path.parent.mkdir(parents=True, exist_ok=True)
            with zipfile.ZipFile(jar_path, "w", zipfile.ZIP_STORED) as handle:
                for name, payload in entries:
                    handle.writestr(name, payload)
        rts_dir = repo / ".build" / "jvm" / "rts"
        rts_dir.mkdir(parents=True, exist_ok=True)
        (rts_dir / "R.class").write_bytes(b"fake-rts-class")
        native_dir = repo / ".build" / "boot-archive" / "native"
        native_dir.mkdir(parents=True, exist_ok=True)
        (native_dir / "native.json").write_text("{}", encoding="utf-8")
        licenses_dir = repo / ".build" / "boot-archive" / "licenses"
        licenses_dir.mkdir(parents=True, exist_ok=True)
        (licenses_dir / "LICENSE.txt").write_text("test-fixture", encoding="utf-8")
        return repo

    @classmethod
    def _run_driver(
        cls,
        args: list[str],
        env: dict[str, str | None] | None = None,
        input: bytes | None = None,  # noqa: A002 - subprocess convention
        timeout: int | None = None,
    ) -> subprocess.CompletedProcess[str]:
        run_env = dict(cls.denv)
        if env:
            for key, value in env.items():
                if value is None:
                    run_env.pop(key, None)
                else:
                    run_env[key] = value
        return subprocess.run(
            [str(cls.driver), *args],
            env=run_env,
            input=input.decode("utf-8") if input is not None else None,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=timeout or cls.RUN_TIMEOUT,
        )

    @classmethod
    def _driver_value(cls, args: list[str], **env: str | None) -> dict[str, str]:
        proc = cls._run_driver(args, env=env or None)
        if proc.returncode != 0:
            raise AssertionError(
                f"driver {args} rc={proc.returncode}:\\n{proc.stderr[-2000:]}"
            )
        return _kv(proc.stdout)

    def _best_effort_stop(self, sock: str) -> None:
        try:
            self._run_driver(["stop", "--socket", sock], timeout=60)
        except (OSError, subprocess.SubprocessError):
            pass

    # -- flag parsing through the real implementation ----------------------

    def test_real_parse_mode_spellings(self) -> None:
        cases = [
            (["--daemon"], "ModeDaemonClient", True),
            (["-daemon"], "ModeDaemonServe", True),
            (["--no-daemon"], "ModeDirectCompile", True),
            (["--daemon-serve"], "ModeDaemonServe", True),
            (["--daemon-status"], "ModeDaemonStatus", True),
            (["--daemon-stop"], "ModeDaemonStop", True),
            ([], "ModeDirectCompile", False),
        ]
        for argv, mode, explicit in cases:
            with self.subTest(argv=argv):
                kv = self._driver_value(["parse-mode", *argv])
                self.assertNotIn("error", kv)
                self.assertEqual(kv["mode"], mode)
                self.assertEqual(kv["explicit"], str(explicit))

    def test_real_parse_socket_and_numbers(self) -> None:
        kv = self._driver_value(["parse-mode", "--socket", "/tmp/x.sock"])
        self.assertEqual(kv["socket"], "/tmp/x.sock")
        kv = self._driver_value(["parse-mode", "--socket=/tmp/y.sock"])
        self.assertEqual(kv["socket"], "/tmp/y.sock")
        kv = self._driver_value(["parse-mode"])
        self.assertEqual(kv["socket"], "None")
        kv = self._driver_value(["parse-mode", "--daemon-cores", "4"])
        self.assertEqual(kv["cores"], "4")
        kv = self._driver_value(["parse-mode", "--idle-timeout-ms", "100"])
        self.assertEqual(kv["idle"], "100")
        for argv in (
            ["--socket"],
            ["--daemon-cores", "0"],
            ["--daemon-cores"],
            ["--idle-timeout-ms", "-5"],
            ["--repo-root"],
            ["-jsem"],
        ):
            with self.subTest(argv=argv):
                kv = self._driver_value(["parse-mode", *argv])
                self.assertIn("error", kv)

    def test_real_parse_remaining_args(self) -> None:
        kv = self._driver_value(
            ["parse-mode", "--daemon", "-j4", "-O1", "Main.hs", "--jobs=2"]
        )
        self.assertEqual(kv["mode"], "ModeDaemonClient")
        self.assertEqual(_indexed(kv, "remaining"), ["-O1", "Main.hs"])

    # -- env precedence through the real implementation ---------------------

    def test_real_use_daemon_matrix(self) -> None:
        cases: list[tuple[list[str], dict[str, str], bool]] = [
            ([], {}, False),
            ([], {"GHC_USE_DAEMON": "1"}, True),
            ([], {"GHC_JVM_USE_DAEMON": "1"}, True),
            ([], {"GHC_USE_DAEMON": "1", "GHC_NO_DAEMON": "1"}, False),
            ([], {"GHC_JVM_USE_DAEMON": "1", "GHC_JVM_NO_DAEMON": "yes"}, False),
            ([], {"GHC_NO_DAEMON": "0", "GHC_USE_DAEMON": "1"}, True),
            ([], {"GHC_NO_DAEMON": "", "GHC_USE_DAEMON": "1"}, True),
            ([], {"GHC_USE_DAEMON": "0"}, False),
            (["--daemon"], {"GHC_NO_DAEMON": "1"}, True),
            (["--no-daemon"], {"GHC_USE_DAEMON": "1"}, False),
            (["-daemon"], {"GHC_USE_DAEMON": "1"}, False),
            (["--daemon-serve"], {"GHC_USE_DAEMON": "1"}, False),
            (["--daemon-status"], {"GHC_USE_DAEMON": "1"}, False),
            (["--daemon-stop"], {"GHC_USE_DAEMON": "1"}, False),
            (["--help"], {"GHC_USE_DAEMON": "1"}, False),
            (["--version"], {"GHC_JVM_USE_DAEMON": "1"}, False),
        ]
        for argv, env, expected in cases:
            with self.subTest(argv=argv, env=env):
                kv = self._driver_value(["use-daemon", *argv], **env)
                self.assertNotIn("error", kv)
                self.assertEqual(kv["daemon"], str(expected))

    def test_real_use_daemon_spellings(self) -> None:
        for value in ("1", "true", "yes", "on", "TRUE", "Yes"):
            with self.subTest(value=value):
                kv = self._driver_value(["use-daemon"], GHC_USE_DAEMON=value)
                self.assertEqual(kv["daemon"], "True")

    # -- socket resolution through the real implementation ------------------

    def test_real_resolve_precedence(self) -> None:
        uid = self.uid
        default = self._driver_value(["resolve-socket"])["socket"]
        self.assertTrue(
            default.startswith(f"/tmp/ghc-daemon-{uid}/jvm-unknown-java25/"),
            default,
        )
        # --socket beats every environment variable.
        kv = self._driver_value(
            ["resolve-socket", "--socket", "/tmp/explicit.sock"],
            GHC_DAEMON_SOCKET="/tmp/new.sock",
            GHC_JVM_DAEMON_SOCKET="/tmp/old.sock",
        )
        self.assertEqual(kv["socket"], "/tmp/explicit.sock")
        # GHC_DAEMON_SOCKET beats the legacy alias.
        kv = self._driver_value(
            ["resolve-socket"],
            GHC_DAEMON_SOCKET="/tmp/new.sock",
            GHC_JVM_DAEMON_SOCKET="/tmp/old.sock",
        )
        self.assertEqual(kv["socket"], "/tmp/new.sock")
        # The legacy alias beats the default.
        kv = self._driver_value(
            ["resolve-socket"], GHC_JVM_DAEMON_SOCKET="/tmp/old.sock"
        )
        self.assertEqual(kv["socket"], "/tmp/old.sock")
        # Blank values fall through to the default.
        kv = self._driver_value(
            ["resolve-socket"], GHC_DAEMON_SOCKET="   ", GHC_JVM_DAEMON_SOCKET=""
        )
        self.assertEqual(kv["socket"], default)
        # Target/compiler-id env selects the scoped default.
        kv = self._driver_value(
            ["resolve-socket"],
            GHC_DAEMON_TARGET="jvm-unknown-java25",
            GHC_DAEMON_COMPILER_ID="bindist-a",
        )
        self.assertEqual(
            kv["socket"],
            f"/tmp/ghc-daemon-{uid}/jvm-unknown-java25/bindist-a/ghcd.sock",
        )

    def test_real_resolve_default_matches_mirror(self) -> None:
        uid = self.uid
        resolved = self._driver_value(["resolve-socket"])["socket"]
        expected = resolve_daemon_socket_path(None, {}, uid, self.exe_path)
        self.assertEqual(resolved, expected)
        component = resolved.split("/")[4]
        self.assertRegex(component, r"^[0-9a-f]{12}$")

    def test_real_resolve_matrix_matches_mirror(self) -> None:
        combos: list[tuple[list[str], dict[str, str]]] = [
            ([], {}),
            ([], {"GHC_DAEMON_SOCKET": "/tmp/a.sock"}),
            ([], {"GHC_JVM_DAEMON_SOCKET": "/tmp/b.sock"}),
            ([], {"GHC_DAEMON_SOCKET": "  ", "GHC_JVM_DAEMON_SOCKET": ""}),
            (["--socket", "/tmp/c.sock"], {"GHC_DAEMON_SOCKET": "/tmp/a.sock"}),
            ([], {"GHC_DAEMON_TARGET": "wasm32-wasi"}),
            ([], {"GHC_DAEMON_COMPILER_ID": "custom-99"}),
            (
                [],
                {
                    "GHC_DAEMON_TARGET": "jvm-unknown-java25",
                    "GHC_DAEMON_COMPILER_ID": "bindist-a",
                },
            ),
            ([], {"GHC_DAEMON_TARGET": "a/b/../c"}),
            ([], {"GHC_DAEMON_TARGET": "t" * 100}),
            ([], {"GHC_DAEMON_COMPILER_ID": "c" * 100}),
            ([], {"GHC_DAEMON_SOCKET": "/tmp/a.sock", "GHC_DAEMON_TARGET": "x"}),
        ]
        for argv, env in combos:
            with self.subTest(argv=argv, env=env):
                kv = self._driver_value(["resolve-socket", *argv], **env)
                expected = resolve_daemon_socket_path(
                    argv[1] if argv else None, env, self.uid, self.exe_path
                )
                self.assertEqual(kv["socket"], expected)

    def test_real_resolve_default_lock_fits(self) -> None:
        resolved = self._driver_value(["resolve-socket"])["socket"]
        self.assertLessEqual(len(resolved), 104)
        self.assertLessEqual(len(resolved + ".daemon.lock"), 96)

    def test_real_resolve_hostile_and_long(self) -> None:
        kv = self._driver_value(["resolve-socket"], GHC_DAEMON_TARGET="../../e")
        component = kv["socket"].split("/")[3]
        self.assertNotIn("/", component)
        self.assertLessEqual(len(component), MAX_TARGET_LEN)
        kv = self._driver_value(
            ["resolve-socket"],
            GHC_DAEMON_TARGET="t" * 100,
            GHC_DAEMON_COMPILER_ID="c" * 100,
        )
        parts = kv["socket"].split("/")
        self.assertLessEqual(len(parts[3]), MAX_TARGET_LEN)
        self.assertLessEqual(len(parts[4]), MAX_COMPILER_ID_LEN)
        self.assertLessEqual(len(kv["socket"] + ".daemon.lock"), 96)

    # -- pure helpers through the real implementation ------------------------

    def test_real_sanitize_matches_mirror(self) -> None:
        vectors = [
            "jvm-unknown-java25",
            "aB0-_.z",
            "a/b",
            "a:b;c",
            "../..",
            "é",
            "",
            "t" * 100,
            "with space",
        ]
        for max_len in (24, 16, 3, 0):
            for raw in vectors:
                with self.subTest(max_len=max_len, raw=raw):
                    kv = self._driver_value(["sanitize", str(max_len), raw])
                    self.assertEqual(
                        kv["sanitized"],
                        sanitize_socket_component(max_len, raw),
                    )

    def test_real_compiler_id_matches_mirror(self) -> None:
        for exe in ("", "/fixed/exe/path", "/bin/driver", self.exe_path):
            with self.subTest(exe=exe):
                kv = self._driver_value(["compiler-id", exe])
                self.assertEqual(kv["cid"], default_compiler_id_for_exe(exe))

    def test_real_bounds(self) -> None:
        kv = self._driver_value(["bounds"])
        self.assertEqual(kv["target_max"], "24")
        self.assertEqual(kv["cid_max"], "16")

    def test_real_strip_matches_mirror(self) -> None:
        vectors = [
            ["--daemon", "-daemon", "--no-daemon", "--daemon-status", "Main.hs"],
            ["--socket", "/tmp/x.sock", "--socket=/tmp/y.sock", "a.hs"],
            ["--socket"],
            ["Main.hs", "--socket"],
            ["--socketed", "-daemonize", "--daemon-cores-extra"],
            ["--daemon-cores", "2", "--daemon-cores=4", "--idle-timeout-ms", "5",
             "--idle-timeout-ms=6", "-O1"],
            [],
        ]
        for argv in vectors:
            with self.subTest(argv=argv):
                kv = self._driver_value(["strip", *argv])
                self.assertEqual(_indexed(kv, "stripped"), strip_daemon_flags(argv))

    def test_real_target_and_legacy_helpers(self) -> None:
        kv = self._driver_value(["target-path", "wasm32-wasi", "c1", "1000"])
        self.assertEqual(kv["socket"], "/tmp/ghc-daemon-1000/wasm32-wasi/c1/ghcd.sock")
        kv = self._driver_value(["legacy-path", "1000"])
        self.assertEqual(kv["socket"], "/tmp/ghc-jvm-ghcd-1000/ghcd.sock")

    # -- cold-start lifecycle through the real implementation ----------------

    def test_cold_start_default_path_lifecycle(self) -> None:
        """Auto-spawn on the real default path with no ancestor dirs.

        Exercises nested ``0700`` directory creation, ``0600`` socket
        creation, status (tag 102), compile (tag 101), and stop (tag 103).

        Uses a test-unique ``GHC_DAEMON_COMPILER_ID`` so only the scoped
        ``.../jvm-unknown-java25/<unique-cid>`` directory is ever removed;
        the shared ``/tmp/ghc-daemon-<uid>/jvm-unknown-java25`` parent
        belonging to other processes on this host is never deleted.
        """
        uid = self.uid
        unique_cid = f"test-cid-{os.getpid()}"
        expected_cid = sanitize_socket_component(MAX_COMPILER_ID_LEN, unique_cid)
        env_cid = {"GHC_DAEMON_COMPILER_ID": unique_cid}
        sock = self._driver_value(["resolve-socket"], **env_cid)["socket"]
        self.assertEqual(
            sock,
            f"/tmp/ghc-daemon-{uid}/jvm-unknown-java25/{expected_cid}/ghcd.sock",
            sock,
        )
        self.assertLessEqual(len(sock + ".daemon.lock"), 96)
        scoped_dir = os.path.dirname(sock)
        target_dir = os.path.dirname(scoped_dir)
        # Only the test-scoped leaf may be removed; never the shared parent.
        self.assertTrue(
            scoped_dir.startswith(f"/tmp/ghc-daemon-{uid}/jvm-unknown-java25/"),
            scoped_dir,
        )
        shutil.rmtree(scoped_dir, ignore_errors=True)
        self.assertFalse(os.path.exists(scoped_dir))
        self.addCleanup(shutil.rmtree, scoped_dir, True)
        self.addCleanup(self._best_effort_stop, sock)

        marker = "COLD-START-MARKER-1"
        proc = self._run_driver(
            ["client-compile", "--daemon", "-j4", marker],
            env=env_cid,
            timeout=180,
        )
        self.assertEqual(proc.returncode, 0, msg=proc.stderr[-2000:])
        # The server normalized away the routing/par flags before the runner.
        self.assertIn(marker, proc.stdout)
        self.assertNotIn("-j4", proc.stdout)
        self.assertNotIn("--daemon", proc.stdout)

        for path in (
            f"/tmp/ghc-daemon-{uid}",
            target_dir,
            os.path.dirname(sock),
        ):
            mode = stat.S_IMODE(os.stat(path).st_mode)
            self.assertEqual(mode, 0o700, msg=path)
            self.assertEqual(os.stat(path).st_uid, uid, msg=path)
        self.assertEqual(stat.S_IMODE(os.stat(sock).st_mode), 0o600)
        self.assertEqual(os.stat(sock).st_uid, uid)
        self.assertTrue(os.path.exists(sock + ".daemon.lock"))
        self.assertTrue(os.path.exists(sock + ".spawn.lock"))

        status = self._run_driver(["status", "--socket", sock], timeout=60)
        self.assertEqual(status.returncode, 0, msg=status.stderr[-2000:])
        payload = json.loads(status.stdout)
        self.assertEqual(payload.get("status"), "ok")
        self.assertIsInstance(payload.get("pid"), int)

        # A warm second compile reuses the server, and stdin ("-") flows.
        # Both reuse the same unique compiler-id so they hit the same daemon.
        proc2 = self._run_driver(
            ["client-compile", "MARKER-2"], env=env_cid, timeout=120
        )
        self.assertEqual(proc2.returncode, 0, msg=proc2.stderr[-2000:])
        self.assertIn("MARKER-2", proc2.stdout)
        proc3 = self._run_driver(
            ["client-compile", "-"],
            env=env_cid,
            input=b"STDIN-PAYLOAD",
            timeout=120,
        )
        self.assertEqual(proc3.returncode, 0, msg=proc3.stderr[-2000:])
        self.assertIn("STDIN-PAYLOAD", proc3.stdout)

        stop = self._run_driver(["stop", "--socket", sock], timeout=120)
        self.assertEqual(stop.returncode, 0, msg=stop.stderr[-2000:])
        deadline = time.monotonic() + 30
        while os.path.exists(sock) and time.monotonic() < deadline:
            time.sleep(0.05)
        self.assertFalse(os.path.exists(sock))

    def test_real_dot_components_sanitized_to_default(self) -> None:
        """Traversal components ``..``/``.`` collapse to ``default``."""
        uid = self.uid
        kv = self._driver_value(
            ["resolve-socket"],
            GHC_DAEMON_TARGET="..",
            GHC_DAEMON_COMPILER_ID=".",
        )
        self.assertEqual(
            kv["socket"], f"/tmp/ghc-daemon-{uid}/default/default/ghcd.sock"
        )
        for max_len, raw in ((24, ".."), (16, "."), (24, "..."), (16, "....")):
            with self.subTest(max_len=max_len, raw=raw):
                kv = self._driver_value(["sanitize", str(max_len), raw])
                self.assertEqual(kv["sanitized"], "default")
                self.assertEqual(
                    kv["sanitized"], sanitize_socket_component(max_len, raw)
                )
        # The resolved path never escapes the daemon base.
        resolved = self._driver_value(
            ["resolve-socket"],
            GHC_DAEMON_TARGET="..",
            GHC_DAEMON_COMPILER_ID=".",
        )["socket"]
        self.assertTrue(resolved.startswith(f"/tmp/ghc-daemon-{uid}/"))
        self.assertNotIn("/../", resolved)
        self.assertLessEqual(len(resolved + ".daemon.lock"), 96)

    def test_real_insecure_parent_and_symlink_refused(self) -> None:
        """Insecure (0755) or symlinked parents are refused via the real C path."""
        uid = self.uid
        # Custom socket parent with insecure permissions is refused.
        insecure_dir = self.workdir / f"insecure-0755-{os.getpid()}"
        insecure_dir.mkdir(parents=True, exist_ok=True)
        os.chmod(insecure_dir, 0o755)
        self.addCleanup(shutil.rmtree, str(insecure_dir), True)
        kv = self._driver_value(["ensure-dir", str(insecure_dir)])
        self.assertEqual(kv["ok"], "False")

        # Symlinked parent is refused (lstat reports S_ISLNK, not S_ISDIR).
        real_dir = self.workdir / f"real-{os.getpid()}"
        real_dir.mkdir(parents=True, exist_ok=True)
        os.chmod(real_dir, 0o700)
        link_dir = self.workdir / f"link-{os.getpid()}"
        if link_dir.exists() or os.path.islink(link_dir):
            if os.path.islink(link_dir):
                os.unlink(link_dir)
            else:
                shutil.rmtree(str(link_dir), ignore_errors=True)
        os.symlink(str(real_dir), str(link_dir))
        self.addCleanup(os.unlink, str(link_dir))
        self.addCleanup(shutil.rmtree, str(real_dir), True)
        kv = self._driver_value(["ensure-dir", str(link_dir)])
        self.assertEqual(kv["ok"], "False")

        # A fresh secure directory is accepted and created 0700.
        secure_root = self.workdir / f"secure-{os.getpid()}"
        secure_dir = secure_root / "aaa" / "bbb"
        self.addCleanup(shutil.rmtree, str(secure_root), True)
        kv = self._driver_value(["ensure-dir", str(secure_dir)])
        self.assertEqual(kv["ok"], "True")
        self.assertEqual(stat.S_IMODE(os.stat(str(secure_dir)).st_mode), 0o700)

        # /tmp/ghc-daemon-<uid>/<target> with insecure permissions is refused.
        unique_target = sanitize_socket_component(
            MAX_TARGET_LEN, f"test-target-{os.getpid()}"
        )
        target_path = f"/tmp/ghc-daemon-{uid}/{unique_target}"
        os.makedirs(target_path, mode=0o700, exist_ok=True)
        os.chmod(target_path, 0o755)
        try:
            kv = self._driver_value(["ensure-dir", target_path])
            self.assertEqual(kv["ok"], "False")
            leaf = os.path.join(target_path, "probe-cid")
            kv = self._driver_value(["ensure-dir", leaf])
            self.assertEqual(kv["ok"], "False")
        finally:
            os.chmod(target_path, 0o700)
            shutil.rmtree(target_path, ignore_errors=True)

    def test_nested_explicit_socket_lifecycle(self) -> None:
        """Serve/status/compile/stop on a fresh nested directory tree."""
        uid = self.uid
        sock = str(self.workdir / "cold" / "aaa" / "bbb" / "ghcd.sock")
        self.assertFalse(os.path.exists(str(self.workdir / "cold")))
        log_path = self.workdir / "serve.log"
        log_handle = open(log_path, "wb")  # noqa: PTH123 - intentional test log
        self.addCleanup(log_handle.close)
        serve = subprocess.Popen(
            [
                str(self.driver),
                "serve",
                "--socket",
                sock,
                "--repo-root",
                str(self.repo),
                "--idle-timeout-ms",
                "20000",
            ],
            env=dict(self.denv),
            stdout=log_handle,
            stderr=subprocess.STDOUT,
            start_new_session=True,
        )

        def _cleanup() -> None:
            self._best_effort_stop(sock)
            if serve.poll() is None:
                try:
                    serve.wait(timeout=30)
                except subprocess.TimeoutExpired:
                    serve.terminate()
                    try:
                        serve.wait(timeout=10)
                    except subprocess.TimeoutExpired:
                        serve.kill()
                        serve.wait(timeout=10)
            shutil.rmtree(str(self.workdir / "cold"), ignore_errors=True)

        self.addCleanup(_cleanup)
        ready = False
        deadline = time.monotonic() + 90
        last_err = ""
        while time.monotonic() < deadline:
            if serve.poll() is not None:
                last_err = log_path.read_bytes().decode("utf-8", "replace")[-2000:]
                break
            probe = self._run_driver(["status", "--socket", sock], timeout=30)
            if probe.returncode == 0:
                ready = True
                break
            time.sleep(0.2)
        self.assertTrue(ready, msg=f"serve never became ready: {last_err}")
        for path in (
            str(self.workdir / "cold"),
            str(self.workdir / "cold" / "aaa"),
            str(self.workdir / "cold" / "aaa" / "bbb"),
        ):
            self.assertEqual(stat.S_IMODE(os.stat(path).st_mode), 0o700, msg=path)
        self.assertEqual(stat.S_IMODE(os.stat(sock).st_mode), 0o600)
        self.assertEqual(os.stat(sock).st_uid, uid)

        marker = "NESTED-MARKER-1"
        proc = self._run_driver(
            ["client-compile", "--socket", sock, marker], timeout=120
        )
        self.assertEqual(proc.returncode, 0, msg=proc.stderr[-2000:])
        self.assertIn(marker, proc.stdout)

        stop = self._run_driver(["stop", "--socket", sock], timeout=120)
        self.assertEqual(stop.returncode, 0, msg=stop.stderr[-2000:])
        try:
            serve.wait(timeout=60)
        except subprocess.TimeoutExpired:
            self.fail("serve did not exit after stop")
        self.assertFalse(os.path.exists(sock))


if __name__ == "__main__":
    unittest.main()
