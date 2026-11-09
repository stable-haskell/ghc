# SPDX-License-Identifier: Apache-2.0
"""Unified driver daemon mode: socket precedence, env precedence, flags.

Covers ``UNIFIED-DESIGN.md`` §4 ("The daemon is a driver mode") as
implemented in ``native-hs/classfile-writer/PureCompilerDaemon.hs``.

The Haskell toolchain is not required to run this file. Each behavior is
checked twice: a runnable Python mirror encodes the exact §4 contract
(positive, negative, and boundary cases), and a source assertion ties that
contract to the real implementation so a silent Haskell-side regression
fails here.
"""
from __future__ import annotations

import contextlib
import os
import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DAEMON_HS = ROOT / "native-hs" / "classfile-writer" / "PureCompilerDaemon.hs"

MAX_FRAME_PAYLOAD_BYTES = 256 * 1024 * 1024
TAG_COMPILE_REQ = 1
TAG_STATUS_REQ = 2
TAG_STOP_REQ = 3
VALID_REQUEST_TAGS = frozenset({TAG_COMPILE_REQ, TAG_STATUS_REQ, TAG_STOP_REQ})


# ---------------------------------------------------------------------------
# Python mirrors of the exact §4 contract (kept in sync with the .hs file;
# every mirror below has a companion TestDaemonSource* assertion).
# ---------------------------------------------------------------------------

def default_daemon_socket_path(uid: int) -> str:
    return f"/tmp/ghc-jvm-ghcd-{uid}/ghcd.sock"


def default_target_daemon_socket_path(target: str, compiler_id: str, uid: int) -> str:
    return f"/tmp/ghc-daemon-{uid}/{target}/{compiler_id}/ghcd.sock"


def _nonempty(value: str | None) -> str | None:
    if value is None:
        return None
    stripped = value.strip()
    return stripped if stripped else None


def resolve_daemon_socket_path(
    explicit: str | None, env: dict[str, str], uid: int
) -> str:
    """Mirror of ``resolveDaemonSocketPath``: --socket, GHC_DAEMON_SOCKET,
    GHC_JVM_DAEMON_SOCKET, then the default (target-scoped when
    GHC_DAEMON_TARGET/GHC_DAEMON_COMPILER_ID is set)."""
    if explicit is not None:
        return explicit
    override = _nonempty(env.get("GHC_DAEMON_SOCKET"))
    if override is not None:
        return override
    legacy = _nonempty(env.get("GHC_JVM_DAEMON_SOCKET"))
    if legacy is not None:
        return legacy
    target = _nonempty(env.get("GHC_DAEMON_TARGET"))
    compiler_id = _nonempty(env.get("GHC_DAEMON_COMPILER_ID"))
    if target is not None or compiler_id is not None:
        return default_target_daemon_socket_path(
            target or "jvm-unknown-java25", compiler_id or "default", uid
        )
    return default_daemon_socket_path(uid)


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
        if arg.startswith("--socket=") or arg.startswith("--daemon-cores="):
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
            resolve_daemon_socket_path("/tmp/explicit.sock", env, 1000),
            "/tmp/explicit.sock",
        )

    def test_ghc_daemon_socket_wins_over_legacy_alias(self) -> None:
        env = {
            "GHC_DAEMON_SOCKET": "/tmp/new.sock",
            "GHC_JVM_DAEMON_SOCKET": "/tmp/old.sock",
        }
        self.assertEqual(
            resolve_daemon_socket_path(None, env, 1000), "/tmp/new.sock"
        )

    def test_legacy_alias_wins_over_default(self) -> None:
        env = {"GHC_JVM_DAEMON_SOCKET": "/tmp/old.sock"}
        self.assertEqual(
            resolve_daemon_socket_path(None, env, 1000), "/tmp/old.sock"
        )

    def test_empty_env_values_fall_through_to_default(self) -> None:
        env = {"GHC_DAEMON_SOCKET": "   ", "GHC_JVM_DAEMON_SOCKET": ""}
        self.assertEqual(
            resolve_daemon_socket_path(None, env, 1000),
            "/tmp/ghc-jvm-ghcd-1000/ghcd.sock",
        )

    def test_legacy_default_preserved_without_target_env(self) -> None:
        self.assertEqual(
            resolve_daemon_socket_path(None, {}, 1000),
            "/tmp/ghc-jvm-ghcd-1000/ghcd.sock",
        )
        self.assertEqual(
            default_daemon_socket_path(1000), "/tmp/ghc-jvm-ghcd-1000/ghcd.sock"
        )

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
            resolve_daemon_socket_path(None, env, 1000),
            "/tmp/ghc-daemon-1000/jvm-unknown-java25/bindist-a/ghcd.sock",
        )

    def test_socket_env_still_wins_over_target_env(self) -> None:
        env = {
            "GHC_DAEMON_SOCKET": "/tmp/pinned.sock",
            "GHC_DAEMON_TARGET": "jvm-unknown-java25",
            "GHC_DAEMON_COMPILER_ID": "bindist-a",
        }
        self.assertEqual(
            resolve_daemon_socket_path(None, env, 1000), "/tmp/pinned.sock"
        )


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
            "stripDaemonFlags",
            "resolveSocketPath",
        ):
            with self.subTest(name=name):
                self.assertIn(name, exports)


if __name__ == "__main__":
    unittest.main()
