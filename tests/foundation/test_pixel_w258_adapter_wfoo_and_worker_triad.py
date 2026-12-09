#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression test triad: w258 adapter blockers.

Remaining high-value ``AdapterError`` / ``ResidentSourceWorker``
startup blockers seen across the job-1692/1693/1694 residue: three
real adapter bugs are fixed here without weakening fail-closed
refusals for truly unsupported semantics (Backpack, Cmm, bogus
``-W`` probes, native codegen selectors).

* Renaming primes (``-package=containers (Data.Map as Prelude)``
  corner): a Haskell ``modid`` admits ``'`` and so do the sibling
  ``-unit`` / ``-main-is`` lanes, but the package-renaming module
  grammar (``_PACKAGE_MOD``) omitted primes -- ``containers
  (Data.Map' as Prelude)`` refused while the pinned frontend would
  validate it loudly. The grammar now admits primes on both sides of
  ``as``; every previously refused shape (lowercase components,
  ``As``, tab separation, unbalanced parens, trailing words,
  unpinned units) refuses byte-identical.
* Worker compile-env propagation: the single-request
  ``ResidentSourceWorker`` pool spawned with ambient env only, so a
  compile whose cold path stages ``GHC_JVM_STAGED_PACKAGES`` (or
  binds ``GHC_JVM_HOME`` / ``JAVA_HOME`` via ``clean``) compiled
  inside the worker under missing or stale bindings. The pool now
  spawns with exactly this compile's bindings merged onto the
  process env (see ``_WORKER_SPAWN_ENV_KEYS``).
* Worker transport resilience: a raw ``OSError`` / ``ValueError``
  from the pool machinery outside the pool's own ``WarmWorkerError``
  wrapper (e.g. a ``readline`` on a dead pipe) escaped the quiet
  cold fallback and surfaced as an exit-2 adapter refusal, failing
  the test on transport. Those now fall back cold quietly with the
  same off-stream diag discipline; invalid explicit configuration
  (non-jar route, bad classpath, bad heap) still refuses fail-closed.

Inspected and deliberately unchanged (pinned by the regression
legs): unknown ``-W`` probes (``-Wfoo`` and friends, tested by
``T*`` / ``should_fail`` rows), ``-Werror=`` / ``-Wwarn=`` /
``-Wno-error=`` unpinned payloads, ``-fasm`` / ``-fllvm`` /
``-fvia-c`` native codegen selectors, ``--backpack`` /
``-unit-id`` / ``-instantiated-with``, Cmm and C-companion inputs,
``-M`` / ``-outputdir`` / ``-odir`` -- all keep the exact exit-2
``AdapterError`` refusal (never a GHC banner, never forwarded).

Triad map (INV-QUAL-007):

* regression: the pre-w258 adapter (loaded from the pre-change
  commit) refuses prime aliases, drops the compile env on the worker
  spawn, and lets raw transport errors escape, while every preserved
  refusal (bogus ``-W``, native codegen, Backpack, Cmm, unpinned
  packages) is byte-identical old-vs-new;
* positive (``+``): the task headline
  ``-package=containers (Data.Map as Prelude)`` and every live
  upstream renaming shape ride in space and ``=`` spellings and
  stage to the bare unit; prime aliases ride; a healthy worker
  serves with this compile's bindings visible in its spawn env;
* negative (``-``): bogus ``-W`` / payload shapes, native codegen
  selectors, Backpack / Cmm / C-companion / dependency / output-dir
  lanes, malformed prime-adjacent renamings, and worker
  misconfiguration all fail closed with the exact ``unsupported``
  refusal -- never a banner, never silent staging.

Stdlib only, no toolchain: the adapter module is exercised
in-process with synthetic argv; the worker JVM is a stub speaking
the same JSONL protocol.
"""

from __future__ import annotations

import importlib.util as _ilu
import io
import json
import os
import stat
import subprocess
import sys
import tempfile
import unittest
from contextlib import redirect_stderr
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ghc_testsuite_compiler_adapter as adapter

#: The pre-w258 commit: the adapter below it refuses prime aliases,
#: spawns the worker without the compile env, and lets raw transport
#: errors escape (failing-first proof loads it by content).
_PRE_W258_COMMIT = "d9a65336e3da943cbf1919dd331c1a9704935369"


def _adapter_at(commit: str):
    src = subprocess.run(
        ["git", "show", "%s:scripts/ghc_testsuite_compiler_adapter.py" % commit],
        capture_output=True, check=True,
        cwd=str(REPO)).stdout.decode("utf-8")
    name = "w258_pre_adapter"
    spec = _ilu.spec_from_loader(name, loader=None)
    mod = _ilu.module_from_spec(spec)
    sys.modules[name] = mod
    mod.__dict__["__file__"] = "scripts/ghc_testsuite_compiler_adapter.py"
    exec(compile(src, "scripts/ghc_testsuite_compiler_adapter.py", "exec"),
         mod.__dict__)
    return mod


import testsuite_warm_worker as warm  # noqa: E402  (scripts/ on sys.path above)

_STUB_SHEBANG = "#!%s\n" % sys.executable

#: Fake JDK ``java`` speaking the worker JSONL protocol. Behavior is
#: driven by ``W258_MODE``: ``serve`` answers ping/compile cleanly;
#: ``dead`` exits at once (spawn-ping failure). Every spawn appends
#: one JSON line to ``W258_ENV_LOG`` recording its argv and the
#: compile-binding env it actually spawned with.
STUB_JAVA = _STUB_SHEBANG + """\
import json, os, sys
def main():
    log = os.environ.get("W258_ENV_LOG", "")
    if log:
        with open(log, "a", encoding="utf-8") as fh:
            fh.write(json.dumps({
                "argv": sys.argv[1:],
                "GHC_JVM_HOME": os.environ.get("GHC_JVM_HOME"),
                "JAVA_HOME": os.environ.get("JAVA_HOME"),
                "GHC_JVM_STAGED_PACKAGES": os.environ.get(
                    "GHC_JVM_STAGED_PACKAGES"),
            }) + "\\n")
    mode = os.environ.get("W258_MODE", "serve")
    if mode == "dead":
        return 1
    for line in sys.stdin:
        if not line.strip():
            continue
        try:
            req = json.loads(line)
        except Exception:
            sys.stdout.write("this is not json\\n")
            sys.stdout.flush()
            continue
        if isinstance(req, dict) and req.get("op") == "ping":
            sys.stdout.write(json.dumps({"ok": True}) + "\\n")
            sys.stdout.flush()
            continue
        rid = req.get("id") if isinstance(req, dict) else None
        sys.stdout.write(json.dumps(
            {"id": rid, "rc": 0, "stdout": "WORKER-OK\\n",
             "stderr": ""}) + "\\n")
        sys.stdout.flush()
    return 0
if __name__ == "__main__":
    raise SystemExit(main())
"""


def _write_exe(path: Path, text: str) -> str:
    path.write_text(text, encoding="utf-8")
    path.chmod(path.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    return str(path)


def _fake_jdk(root: Path) -> Path:
    java_home = root / "jdk"
    bindir = java_home / "bin"
    bindir.mkdir(parents=True, exist_ok=True)
    _write_exe(bindir / "java", STUB_JAVA)
    return java_home


def _installed_target(prefix: Path, java_home: Path):
    return adapter.InstalledTarget(
        compiler=prefix / "bin" / "hc", prefix=prefix,
        java_home=java_home, ghc_version="9.14",
        compiler_sha256="0" * 64, index_sha256="0" * 64,
        java_version="25.0.0")


def _old_installed_target(old, prefix: Path, java_home: Path):
    # The pre-fix module binds its own InstalledTarget class, so the
    # old route needs an old-module instance for its isinstance gate.
    return old.InstalledTarget(
        compiler=prefix / "bin" / "hc", prefix=prefix,
        java_home=java_home, ghc_version="9.14",
        compiler_sha256="0" * 64, index_sha256="0" * 64,
        java_version="25.0.0")


def _native_target():
    return adapter.NativeTarget(
        compiler=Path("/bin/stub"), prefix=Path("/tmp"),
        ghc_version="9.14", compiler_sha256="0" * 64,
        harness_variant="ghc-ng-ncg", backend="ncg",
        platform="aarch64-darwin", os_name="darwin", arch="aarch64",
        wordsize="64", libdir="/nonexistent-libdir")


def _worker_clean(tmpd: str, extra=None) -> dict:
    cp = str(Path(tmpd) / "cp" / "worker.jar")
    Path(cp).parent.mkdir(parents=True, exist_ok=True)
    Path(cp).write_bytes(b"stub-classpath-entry")
    clean = {"PATH": "/bin:/usr/bin",
             "GHC_JVM_RESIDENT_WORKER": "1",
             "GHC_JVM_WORKER_CLASSPATH": cp,
             "KEEP": "yes"}
    if extra:
        clean.update(extra)
    return clean


class _ScopedEnv:
    """Temporarily set os.environ entries; restore on exit."""

    def __init__(self, set_vars: dict, clear_vars=()) -> None:
        self._set = dict(set_vars)
        self._clear = tuple(clear_vars)
        self._saved: dict = {}

    def __enter__(self):
        for key in list(self._set) + list(self._clear):
            if key in os.environ:
                self._saved[key] = os.environ[key]
        for key in self._clear:
            os.environ.pop(key, None)
        os.environ.update(self._set)
        return self

    def __exit__(self, *exc) -> None:
        for key in list(self._set) + list(self._clear):
            os.environ.pop(key, None)
        os.environ.update(self._saved)


class W258RegressionTest(unittest.TestCase):
    """Failing-first reproducers plus byte-identical refusal preservation."""

    def test_regression_prime_alias_refused_before_fix(self):
        try:
            old = _adapter_at(_PRE_W258_COMMIT)
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        for value in ("containers (Data.Map' as Prelude)",
                      "ghc (M' as N')",
                      "ghc (M as N')"):
            with self.subTest(value=value):
                argv = ["-c", "M.hs", "-package", value]
                with self.assertRaisesRegex(old.AdapterError, "unsupported"):
                    old.compile_arguments(list(argv))
                # ... and it rides after the fix, order and default kept.
                self.assertEqual(
                    adapter.compile_arguments(list(argv)),
                    ["-O0", "-c", "M.hs", "-package", value])
                argv_eq = ["-c", "M.hs", "-package=%s" % value]
                with self.assertRaisesRegex(old.AdapterError, "unsupported"):
                    old.compile_arguments(list(argv_eq))
                self.assertEqual(
                    adapter.compile_arguments(list(argv_eq)),
                    ["-O0", "-c", "M.hs", "-package=%s" % value])

    def test_regression_worker_drops_compile_env_before_fix(self):
        try:
            old = _adapter_at(_PRE_W258_COMMIT)
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        with tempfile.TemporaryDirectory() as tmpd:
            java_home = _fake_jdk(Path(tmpd))
            prefix = Path(tmpd) / "prefix"
            (prefix / "bin").mkdir(parents=True)
            target = _installed_target(prefix, java_home)
            staged = "containers:stm"
            clean = _worker_clean(
                tmpd, {"GHC_JVM_HOME": str(prefix),
                       "JAVA_HOME": str(java_home),
                       "GHC_JVM_STAGED_PACKAGES": staged})
            new_log = str(Path(tmpd) / "new-env.log")
            old_log = str(Path(tmpd) / "old-env.log")
            with _ScopedEnv(
                    {"W258_MODE": "serve", "W254_MODE": "serve"},
                    clear_vars=("GHC_JVM_STAGED_PACKAGES", "GHC_JVM_HOME")):
                os.environ["W258_ENV_LOG"] = new_log
                try:
                    routed = adapter.maybe_run_via_resident_worker(
                        ["--make", "Foo.hs"], dict(clean), target)
                finally:
                    os.environ.pop("W258_ENV_LOG", None)
                self.assertIsNotNone(routed)
                os.environ["W258_ENV_LOG"] = old_log
                try:
                    with redirect_stderr(io.StringIO()):
                        old_routed = old.maybe_run_via_resident_worker(
                            ["--make", "Foo.hs"], dict(clean),
                            _old_installed_target(old, prefix, java_home))
                finally:
                    os.environ.pop("W258_ENV_LOG", None)
                self.assertIsNotNone(old_routed)
            new_seen = json.loads(
                Path(new_log).read_text(encoding="utf-8").strip())
            old_seen = json.loads(
                Path(old_log).read_text(encoding="utf-8").strip())
            # The fixed spawn carries this compile's bindings ...
            self.assertEqual(new_seen["GHC_JVM_STAGED_PACKAGES"], staged)
            self.assertEqual(new_seen["GHC_JVM_HOME"], str(prefix))
            # ... while the pre-fix spawn compiled under ambient env.
            self.assertIsNone(old_seen["GHC_JVM_STAGED_PACKAGES"])

    def test_regression_raw_transport_error_escapes_before_fix(self):
        try:
            old = _adapter_at(_PRE_W258_COMMIT)
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        with tempfile.TemporaryDirectory() as tmpd:
            java_home = _fake_jdk(Path(tmpd))
            target = _installed_target(Path(tmpd), java_home)
            clean = _worker_clean(tmpd)
            for fail_at in ("compile", "construct"):
                with self.subTest(fail_at=fail_at):
                    if fail_at == "compile":
                        original = warm.WarmCompilerPool.compile

                        def boom(self, argv, cwd, timeout_ms=60000):
                            raise OSError("dead pipe")
                        warm.WarmCompilerPool.compile = boom
                        restore = lambda: setattr(  # noqa: E731
                            warm.WarmCompilerPool, "compile", original)
                    else:
                        original = warm.WarmCompilerPool

                        def boom(*args, **kwargs):
                            raise OSError("spawn transport failed")
                        warm.WarmCompilerPool = boom
                        restore = lambda: setattr(  # noqa: E731
                            warm, "WarmCompilerPool", original)
                    try:
                        with redirect_stderr(io.StringIO()):
                            with self.assertRaises(OSError):
                                old.maybe_run_via_resident_worker(
                                    ["--make", "Foo.hs"], dict(clean),
                                    _old_installed_target(
                                        old, Path(tmpd), java_home))
                        log = str(Path(tmpd) / ("diag-%s.log" % fail_at))
                        fixed_clean = _worker_clean(
                            tmpd, {"GHC_TESTSUITE_ADAPTER_DIAG_LOG": log})
                        # ... while the fix falls back cold quietly.
                        with redirect_stderr(io.StringIO()) as err:
                            routed = adapter.maybe_run_via_resident_worker(
                                ["--make", "Foo.hs"], fixed_clean, target)
                        self.assertIsNone(routed)
                        self.assertEqual(err.getvalue(), "")
                        self.assertIn("falling back to the cold compile",
                                      Path(log).read_text(encoding="utf-8"))
                    finally:
                        restore()

    def test_regression_preserved_refusals_byte_identical(self):
        # Truly unsupported semantics keep refusing exactly as before:
        # bogus -W probes, unpinned payloads, native codegen selectors,
        # Backpack, Cmm/C companions, unpinned packages, dependency and
        # output-dir lanes. The fix changes none of these messages.
        try:
            old = _adapter_at(_PRE_W258_COMMIT)
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        cases = [
            ["-c", "M.hs", "-Wfoo"],
            ["-c", "M.hs", "-Wbar"],
            ["-c", "M.hs", "-Wfoobar"],
            ["-c", "M.hs", "-Werror=x-dangerous"],
            ["-c", "M.hs", "-Werror=extra"],
            ["-c", "M.hs", "-Wwarn=x-mostly-harmless"],
            ["-c", "M.hs", "-Wno-error=x-harmless"],
            ["-c", "M.hs", "-fasm"],
            ["-c", "M.hs", "-fllvm"],
            ["-c", "M.hs", "-fvia-c"],
            ["-c", "M.hs", "--backpack"],
            ["-c", "M.hs", "-unit-id", "u"],
            ["-c", "M.hs", "-package", "base"],
            ["-c", "M.hs", "-package", "foo"],
            ["-c", "M.hs", "-package", "containers-0.8"],
            ["-c", "M.hs", "-M"],
            ["-c", "M.hs", "-outputdir", "out"],
            ["--make", "-o", "prog", "Boot.cmm"],
            ["--make", "-o", "prog", "Helper.c"],
        ]
        for argv in cases:
            with self.subTest(argv=argv):
                with self.assertRaises(old.AdapterError) as old_ctx:
                    old.compile_arguments(list(argv))
                with self.assertRaises(adapter.AdapterError) as new_ctx:
                    adapter.compile_arguments(list(argv))
                self.assertEqual(str(new_ctx.exception),
                                 str(old_ctx.exception))


class W258PositiveTest(unittest.TestCase):
    """Valid general and boundary inputs ride cleanly."""

    def test_positive_headline_package_renaming_rides_and_stages(self):
        # The task headline: -package=containers (Data.Map as Prelude)
        # rides as one shell word and stages to its bare unit.
        argv = ["--make", "-o", "A", "A.hs",
                "-package=containers (Data.Map as Prelude)"]
        self.assertEqual(
            adapter.compile_arguments(list(argv)),
            ["-O0", "-o", "A", "A.hs",
             "-package=containers (Data.Map as Prelude)"])
        self.assertEqual(
            adapter._staged_package_units(
                adapter.compile_arguments(list(argv))),
            ["containers"])
        staged = adapter.pkg_compat.stage_package_env(["containers"], {})
        self.assertEqual(
            staged[adapter.pkg_compat.STAGED_PACKAGES_ENV], "containers")

    def test_positive_live_corpus_renaming_shapes_ride(self):
        # Every renaming shape in the pinned upstream corpus
        # (testsuite/tests/package/all.T, ghci/scripts/all.T).
        shapes = [
            ["-package", "containers (Data.Map as Map, Data.Set)"],
            ["-package", "ghc (GHC.Hs.Type as GHC.Hs.MyTypes, GHC.Hs.Utils)"],
            ["-package", "ghc (GHC.Types.Unique.FM as Prelude)"],
            ["-package",
             "containers (Data.Map as M, Data.Set as M)"],  # package09e
            ["-package", "containers (Data.Map as Prelude)"],
            ["-package", "containers with (Data.Map as Prelude)"],
            ["-package=containers (Data.Map as Map, Data.Set)"],
        ]
        for shape in shapes:
            with self.subTest(shape=shape):
                argv = ["--make", "-o", "A", "A.hs"] + shape
                self.assertEqual(adapter.compile_arguments(list(argv)),
                                 ["-O0"] + argv[1:])

    def test_positive_prime_aliases_ride_all_spellings(self):
        for value in ("containers (Data.Map' as Prelude)",
                      "ghc (M' as N')",
                      "ghc (M as N')",
                      "text (Data.Text' as T, Data.Text as T2)"):
            with self.subTest(value=value):
                argv = ["--make", "-o", "A", "A.hs", "-package", value]
                self.assertEqual(adapter.compile_arguments(list(argv)),
                                 ["-O0", "-o", "A", "A.hs",
                                  "-package", value])
                self.assertEqual(
                    adapter._staged_package_units(
                        adapter.compile_arguments(list(argv))),
                    [value.split(" ", 1)[0]])
        multi = ["-c", "M.hs", "-package", "ghc (M' as N')",
                 "-package=containers (Data.Map' as Prelude)"]
        self.assertEqual(adapter.compile_arguments(list(multi)),
                         ["-O0"] + multi)
        self.assertEqual(
            sorted(adapter._staged_package_units(
                adapter.compile_arguments(list(multi)))),
            ["containers", "ghc"])

    def test_positive_worker_serves_with_compile_bindings(self):
        with tempfile.TemporaryDirectory() as tmpd:
            java_home = _fake_jdk(Path(tmpd))
            prefix = Path(tmpd) / "prefix"
            (prefix / "bin").mkdir(parents=True)
            target = _installed_target(prefix, java_home)
            staged = "containers"
            clean = _worker_clean(
                tmpd, {"GHC_JVM_HOME": str(prefix),
                       "JAVA_HOME": str(java_home),
                       "GHC_JVM_STAGED_PACKAGES": staged})
            log = str(Path(tmpd) / "env.log")
            with _ScopedEnv(
                    {"W258_MODE": "serve", "W258_ENV_LOG": log},
                    clear_vars=("GHC_JVM_STAGED_PACKAGES",)):
                routed = adapter.maybe_run_via_resident_worker(
                    ["--make", "Foo.hs"], dict(clean), target)
            self.assertIsNotNone(routed)
            assert routed is not None
            self.assertEqual(routed, (0, "WORKER-OK\n", ""))
            seen = json.loads(Path(log).read_text(
                encoding="utf-8").strip())
            self.assertEqual(seen["GHC_JVM_STAGED_PACKAGES"], staged)
            self.assertEqual(seen["GHC_JVM_HOME"], str(prefix))
            self.assertEqual(seen["argv"][0], "-Xmx4g")
            self.assertEqual(seen["argv"][-1],
                             adapter.RESIDENT_WORKER_MAIN)

    def test_positive_disabled_route_never_spawns(self):
        target = _installed_target(Path("/tmp"), Path("/nonexistent-jdk"))
        with redirect_stderr(io.StringIO()) as err:
            routed = adapter.maybe_run_via_resident_worker(
                ["--make", "Foo.hs"], {"PATH": "/bin"}, target)
        self.assertIsNone(routed)
        self.assertEqual(err.getvalue(), "")


class W258NegativeTest(unittest.TestCase):
    """Out-of-contract shapes fail closed with exit 2, never a banner."""

    def _refuses_adapter_error(self, argv):
        with self.assertRaises(adapter.AdapterError) as ctx:
            adapter.compile_arguments(list(argv))
        self.assertNotIsInstance(ctx.exception, adapter.GhcCliError)
        code, text = adapter.render_cli_error(ctx.exception)
        self.assertEqual(code, 2)
        self.assertTrue(text.startswith(
            "ghc-testsuite compiler adapter: "))
        return str(ctx.exception)

    def test_negative_bogus_w_probes_refuse(self):
        for argv in (["-c", "M.hs", "-Wfoo"],
                     ["-c", "M.hs", "-Wbar"],
                     ["-c", "M.hs", "-Wfoobar"],
                     ["-c", "M.hs", "-Werror=x-dangerous"],
                     ["-c", "M.hs", "-Werror=extra"],
                     ["-c", "M.hs", "-Wwarn=x-mostly-harmless"],
                     ["-c", "M.hs", "-Wwarn=extended-warnings"],
                     ["-c", "M.hs", "-Wno-error=x-harmless"],
                     ["-c", "M.hs", "-Wno-error=bogus-name"],
                     ["-c", "M.hs", "-Werror="],
                     ["-c", "M.hs", "-Werror=compat "]):
            with self.subTest(argv=argv):
                message = self._refuses_adapter_error(list(argv))
                self.assertIn("unsupported", message)

    def test_negative_native_codegen_selectors_refuse(self):
        # No native codegen lane on this JVM target: forwarding would
        # silently run a different pipeline than the row asks for.
        for flag in ("-fasm", "-fllvm", "-fvia-c", "-fvia-C",
                     "-fPIC", "-fpic"):
            with self.subTest(flag=flag):
                message = self._refuses_adapter_error(
                    ["-c", "M.hs", flag])
                self.assertIn("unsupported", message)

    def test_negative_backpack_cmm_and_c_lanes_refuse(self):
        for argv in (["-c", "M.hs", "--backpack"],
                     ["-c", "M.hs", "-unit-id", "u"],
                     ["-c", "M.hs", "-unit-id=u"],
                     ["-c", "M.hs", "-instantiated-with", "u"],
                     ["-c", "M.hs", "-instantiated-with=u"],
                     ["--make", "-o", "prog", "Boot.cmm"],
                     ["--make", "-o", "prog", "Helper.c"],
                     ["-c", "M.hs", "-M"],
                     ["-c", "M.hs", "-outputdir", "out"],
                     ["-c", "M.hs", "-odir", "out"],
                     ["-c", "M.hs", "-hidir", "out"]):
            with self.subTest(argv=argv):
                message = self._refuses_adapter_error(list(argv))
                self.assertIn("unsupported", message)

    def test_negative_malformed_prime_renaming_refuses(self):
        for value in ("ghc (M' as)",
                      "ghc (M' as N",
                      "ghc (m' as N)",
                      "ghc (M' As N)",
                      "ghc (A'\tas B)",
                      "ghc (M' as N) trailing",
                      "ghc\n(M' as N)",
                      "foo (A' as B)",
                      "base (A' as B)",
                      "ghc with",
                      "ghc (A',)"):
            with self.subTest(value=value):
                message = self._refuses_adapter_error(
                    ["-c", "M.hs", "-package", value])
                self.assertIn("unsupported", message)
                self.assertFalse(
                    adapter._is_riding_package_value(value))

    def test_negative_worker_misconfig_refuses(self):
        with tempfile.TemporaryDirectory() as tmpd:
            java_home = _fake_jdk(Path(tmpd))
            target = _installed_target(Path(tmpd), java_home)
            with self.assertRaises(adapter.AdapterError):
                adapter.resident_worker_heap(
                    {"GHC_JVM_RUNNER_HEAP": "-Xmx"})
            with self.assertRaises(adapter.AdapterError):
                adapter.resident_worker_argv(
                    {"GHC_JVM_RESIDENT_WORKER": "1",
                     "GHC_JVM_WORKER_CLASSPATH": str(
                         Path(tmpd) / "missing.jar")},
                    target)
            with redirect_stderr(io.StringIO()):
                with self.assertRaises(adapter.AdapterError):
                    adapter.maybe_run_via_resident_worker(
                        ["--make", "Foo.hs"],
                        {"GHC_JVM_RESIDENT_WORKER": "1",
                         "GHC_JVM_WORKER_CLASSPATH": "/x.jar"},
                        _native_target())


if __name__ == "__main__":
    unittest.main()
