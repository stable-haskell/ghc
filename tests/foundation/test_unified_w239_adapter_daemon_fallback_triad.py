#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w239 adapter daemon-fallback stderr silence.

Pinned against ``dac28315aa630cf89a46034008876d041f1cba20`` (never
``HEAD``): at that rev ``maybe_route_via_daemon`` unconditionally wrote
``ghc-testsuite compiler adapter: resident daemon unreachable; falling
back to the cold compile\\n`` to ``sys.stderr`` on every unreachable
daemon. Upstream ``runtests.py`` captures the adapter's stderr directly
as the GHC compilation stderr and compares it byte-for-byte against
``.stderr`` golden files, so every unreachable-daemon compile failed
stderr comparison -- hundreds of ``simplCore/should_compile`` and
``should_fail`` failures on the live pixel runs (``pixel-graal-normal``
on ``d4`` = ``job-1670``, ``pixel-temurin-opt`` on ``d5`` = ``job-1669``
with ``GHC_JVM_USE_GHCD=1`` ``GHC_JVM_USE_DAEMON=1``).

Triad map (INV-QUAL-007):

* regression: unreachable daemon env (pixel ``GHC_JVM_USE_GHCD`` opt-in
  plus dead pinned socket) routed through
  ``scripts/ghc_testsuite_compiler_adapter.py`` leaves the invoked
  compiler's stderr with ZERO ``resident daemon unreachable`` bytes
  while still stripping every daemon key for a deterministic cold
  compile (fails against ``dac28315`` which polluted stderr);
* positive (``+``): a healthy daemon routes the env through unchanged
  and silent; the unreachable fallback stays silent and stripped; the
  ``GHC_TESTSUITE_ADAPTER_DIAG_LOG`` opt-in records the fallback
  off-stream; the ``GHC_TESTSUITE_ADAPTER_VERBOSE`` opt-in re-enables
  the stderr line for interactive debugging; all paths honor
  upstream-style empty-stderr ``should_compile`` checks;
* negative (``-``): a misconfigured socket (relative / overlong pin)
  still raises ``AdapterError`` fail-closed; a real misconfiguration
  (``main([])`` with no target query) still exits nonzero with a
  diagnostic on stderr; a genuinely failing compile still forwards its
  real diagnostics and preserves the nonzero exit code.

No upstream ``.T``/golden/normalizer is touched (INV-TEST-001..003):
only the fixed adapter chrome moves off the compiler stderr stream,
and every genuine diagnostic byte still passes through intact.

Stdlib only, no toolchain: the daemon probe seam is exercised with
tiny stub executables; the adapter seam is exercised in-process.
"""
from __future__ import annotations

import importlib.util
import inspect
import io
import subprocess
import sys
import tempfile
import unittest
from contextlib import redirect_stderr
from pathlib import Path

#: The rev this triad pins: the regression fails against it (the
#: unconditional stderr write) and passes with the fix. Never HEAD:
#: HEAD moves, the pin must not.
PIN_REV = "dac28315aa630cf89a46034008876d041f1cba20"

POLLUTION = "resident daemon unreachable"

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


adapter = _load("ghc_testsuite_compiler_adapter")
# Pre-load so the adapter's ``import ghc_daemon_lifecycle`` resolves
# in-process (same seam the w190 triad uses).
lifecycle = _load("ghc_daemon_lifecycle")

_STUB_SHEBANG = "#!%s\n" % sys.executable

#: Probe stub: answers ``--daemon-status`` with 0 (healthy daemon).
LIVE_STUB = _STUB_SHEBANG + """\
import sys
if "--daemon-status" in sys.argv[1:]:
    sys.exit(0)
sys.exit(1)
"""

#: Probe stub: ``--daemon-status`` always fails (unreachable daemon).
DEAD_STUB = _STUB_SHEBANG + "import sys\nsys.exit(1)\n"

#: Fake cold compiler: clean compile, empty stderr, exit 0 (upstream
#: ``should_compile`` shape).
OK_COMPILER = _STUB_SHEBANG + "import sys\nsys.exit(0)\n"

#: Fake failing compile: genuine diagnostics on stderr, exit 1.
FAIL_COMPILER = _STUB_SHEBANG + """\
import sys
sys.stderr.write("Dummy.hs:1:1: error: variable not in scope: foo\\n")
sys.exit(1)
"""


def _write_exe(path: Path, text: str) -> str:
    path.write_text(text, encoding="utf-8")
    path.chmod(0o755)
    return str(path)


def _installed_target(compiler: Path, root: Path) -> object:
    return adapter.InstalledTarget(
        compiler=compiler, prefix=root, java_home=root, ghc_version="9.14",
        compiler_sha256="0" * 64, index_sha256="0" * 64,
        java_version="25.0.1")


class _ErrBytes:
    """Minimal sys.stderr double exposing a binary ``buffer``.

    :func:`run_compiler_and_forward` writes bytes to
    ``sys.stderr.buffer``; :func:`contextlib.redirect_stderr` with a
    text stream cannot capture that, so this shim stands in and keeps
    the captured bytes.
    """

    def __init__(self) -> None:
        self.buffer = io.BytesIO()

    def write(self, _text: str) -> int:
        return 0

    def flush(self) -> None:
        pass


def _unreachable_clean(tmpd: str, extra: dict | None = None) -> dict:
    """Pixel-style env with an unreachable (dead) pinned socket."""
    clean = {"PATH": "/bin:/usr/bin",
             "GHC_JVM_USE_GHCD": "1",
             "GHC_JVM_USE_DAEMON": "1",
             "GHC_DAEMON_SOCKET": str(Path(tmpd) / "dead.sock"),
             # Pixel-flow socket key carried alongside the real pin;
             # the adapter passes it through untouched.
             "GHC_JVM_GHCD_SOCK": str(Path(tmpd) / "dead.sock"),
             "KEEP": "yes"}
    if extra:
        clean.update(extra)
    return clean


class RegressionTest(unittest.TestCase):
    """Failing-first reproducers: each failed before the w239 fix."""

    def test_regression_source_has_no_unconditional_fallback_stderr_write(self):
        # The dac28315 seam wrote the fallback line to sys.stderr
        # unconditionally inside maybe_route_via_daemon. The fixed seam
        # must not touch sys.stderr there at all: diagnostics ride the
        # opt-in helper only.
        self.assertEqual(
            PIN_REV, "dac28315aa630cf89a46034008876d041f1cba20")
        body = inspect.getsource(adapter.maybe_route_via_daemon)
        self.assertNotIn("sys.stderr", body)

    def test_regression_unreachable_daemon_leaves_compiler_stderr_clean(self):
        # Live-pixel shape (job-1669/job-1670): GHCD opt-in plus a dead
        # pinned socket over a dummy compile. The routed env must be a
        # stripped cold copy, and ZERO pollution bytes may reach the
        # invoked compiler's stderr (upstream compares it byte-for-byte
        # against .stderr goldens). Fails against dac28315, which wrote
        # the 'resident daemon unreachable' line here.
        with tempfile.TemporaryDirectory() as tmpd:
            target = _installed_target(Path("/bin/stub"), Path(tmpd))
            probe = _write_exe(Path(tmpd) / "dead-probe", DEAD_STUB)
            clean = _unreachable_clean(tmpd)
            before = dict(clean)
            with redirect_stderr(io.StringIO()) as err:
                routed = adapter.maybe_route_via_daemon(
                    clean, [probe], target)
            self.assertEqual(err.getvalue(), "")
            self.assertNotIn(POLLUTION, err.getvalue())
            self.assertNotIn("GHC_JVM_USE_GHCD", routed)
            self.assertNotIn("GHC_JVM_USE_DAEMON", routed)
            self.assertNotIn("GHC_DAEMON_SOCKET", routed)
            self.assertEqual(routed["KEEP"], "yes")
            # The input env is never mutated by the fallback.
            self.assertEqual(clean, before)
            # End to end: the stripped cold env drives a clean dummy
            # compile whose stderr stays byte-empty (the upstream
            # should_compile shape).
            cc = _write_exe(Path(tmpd) / "ok-cc", OK_COMPILER)
            shim = _ErrBytes()
            old_err = sys.stderr
            sys.stderr = shim  # type: ignore[assignment]
            try:
                rc = adapter.run_compiler_and_forward([cc], routed)
            finally:
                sys.stderr = old_err
            self.assertEqual(rc, 0)
            self.assertEqual(shim.buffer.getvalue(), b"")


class PositiveTest(unittest.TestCase):
    """Valid general and boundary inputs behave cleanly."""

    def test_positive_healthy_daemon_routes_unchanged_and_silent(self):
        with tempfile.TemporaryDirectory() as tmpd:
            target = _installed_target(Path("/bin/stub"), Path(tmpd))
            probe = _write_exe(Path(tmpd) / "live-probe", LIVE_STUB)
            clean = _unreachable_clean(tmpd)
            with redirect_stderr(io.StringIO()) as err:
                routed = adapter.maybe_route_via_daemon(
                    clean, [probe], target)
            self.assertIs(routed, clean)
            self.assertEqual(err.getvalue(), "")

    def test_positive_unreachable_fallback_silent_and_stripped(self):
        with tempfile.TemporaryDirectory() as tmpd:
            target = _installed_target(Path("/bin/stub"), Path(tmpd))
            probe = _write_exe(Path(tmpd) / "dead-probe", DEAD_STUB)
            clean = _unreachable_clean(tmpd)
            with redirect_stderr(io.StringIO()) as err:
                routed = adapter.maybe_route_via_daemon(
                    dict(clean), [probe], target)
            self.assertEqual(err.getvalue(), "")
            self.assertNotIn("GHC_JVM_USE_GHCD", routed)
            self.assertNotIn("GHC_JVM_USE_DAEMON", routed)
            self.assertNotIn("GHC_DAEMON_SOCKET", routed)
            # Unknown pixel keys still pass through untouched.
            self.assertIn("GHC_JVM_GHCD_SOCK", routed)

    def test_positive_diag_log_opt_in_records_fallback_off_stream(self):
        with tempfile.TemporaryDirectory() as tmpd:
            target = _installed_target(Path("/bin/stub"), Path(tmpd))
            probe = _write_exe(Path(tmpd) / "dead-probe", DEAD_STUB)
            log = str(Path(tmpd) / "adapter-diag.log")
            clean = _unreachable_clean(
                tmpd, {"GHC_TESTSUITE_ADAPTER_DIAG_LOG": log})
            with redirect_stderr(io.StringIO()) as err:
                routed = adapter.maybe_route_via_daemon(
                    dict(clean), [probe], target)
            self.assertEqual(err.getvalue(), "")
            self.assertNotIn("GHC_JVM_USE_GHCD", routed)
            body = Path(log).read_text(encoding="utf-8")
            self.assertIn(POLLUTION, body)
            self.assertIn("falling back to the cold compile", body)

    def test_positive_verbose_opt_in_reenables_stderr_line(self):
        with tempfile.TemporaryDirectory() as tmpd:
            target = _installed_target(Path("/bin/stub"), Path(tmpd))
            probe = _write_exe(Path(tmpd) / "dead-probe", DEAD_STUB)
            clean = _unreachable_clean(
                tmpd, {"GHC_TESTSUITE_ADAPTER_VERBOSE": "1"})
            with redirect_stderr(io.StringIO()) as err:
                routed = adapter.maybe_route_via_daemon(
                    dict(clean), [probe], target)
            self.assertIn(POLLUTION, err.getvalue())
            # Verbose only re-enables the diagnostic: the compile still
            # falls back cold and stripped.
            self.assertNotIn("GHC_JVM_USE_GHCD", routed)
            self.assertNotIn("GHC_DAEMON_SOCKET", routed)

    def test_positive_bad_diag_log_path_never_fails_compile(self):
        # Best-effort logging: an unwritable diag path must not fail or
        # pollute the compile.
        with tempfile.TemporaryDirectory() as tmpd:
            target = _installed_target(Path("/bin/stub"), Path(tmpd))
            probe = _write_exe(Path(tmpd) / "dead-probe", DEAD_STUB)
            clean = _unreachable_clean(
                tmpd, {"GHC_TESTSUITE_ADAPTER_DIAG_LOG":
                       str(Path(tmpd) / "no-such-dir" / "x.log")})
            with redirect_stderr(io.StringIO()) as err:
                routed = adapter.maybe_route_via_daemon(
                    dict(clean), [probe], target)
            self.assertEqual(err.getvalue(), "")
            self.assertNotIn("GHC_JVM_USE_GHCD", routed)


class NegativeTest(unittest.TestCase):
    """Misconfiguration and real failures still fail closed and loud."""

    def test_negative_misconfigured_socket_fails_closed(self):
        target = _installed_target(Path("/bin/stub"), Path("/tmp"))
        with self.assertRaises(adapter.AdapterError) as ctx:
            adapter.maybe_route_via_daemon(
                {"GHC_JVM_USE_GHCD": "1",
                 "GHC_DAEMON_SOCKET": "relative.sock"},
                ["/nonexistent-probe"], target)
        self.assertIn("misconfigured", str(ctx.exception))
        long_sock = "/tmp/" + "s" * 200
        self.assertGreater(len(long_sock.encode("utf-8")), 104)
        with self.assertRaises(adapter.AdapterError) as ctx:
            adapter.maybe_route_via_daemon(
                {"GHC_JVM_USE_GHCD": "1", "GHC_DAEMON_SOCKET": long_sock},
                ["/nonexistent-probe"], target)
        self.assertIn("misconfigured", str(ctx.exception))

    def test_negative_real_adapter_failure_still_loud_nonzero(self):
        # Genuine adapter failures keep their stderr diagnostic and
        # nonzero exit: only the non-fatal fallback went quiet.
        with redirect_stderr(io.StringIO()) as err:
            rc = adapter.main([])
        self.assertEqual(rc, 2)
        self.assertIn("ghc-testsuite compiler adapter: ", err.getvalue())

    def test_negative_failing_compile_forwards_diagnostics_and_exit(self):
        # A genuinely failing compile still surfaces its real stderr
        # bytes and preserves the nonzero exit code end to end.
        with tempfile.TemporaryDirectory() as tmpd:
            cc = _write_exe(Path(tmpd) / "fail-cc", FAIL_COMPILER)
            shim = _ErrBytes()
            old_err = sys.stderr
            sys.stderr = shim  # type: ignore[assignment]
            try:
                rc = adapter.run_compiler_and_forward(
                    [cc], {"PATH": "/bin:/usr/bin"})
            finally:
                sys.stderr = old_err
        self.assertEqual(rc, 1)
        self.assertIn(b"variable not in scope: foo",
                      shim.buffer.getvalue())


if __name__ == "__main__":
    unittest.main()
