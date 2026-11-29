# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad: ``-pgmL`` unlit companion.

Defect: native-GHC nofib compiles of literate benchmarks
(``imaginary/digits-of-e1``, ``imaginary/digits-of-e2`` -- ``Main.lhs``)
fail under the pinned ``--ghc
ghc-jvm-native-oracle-9.14/bin/ghc`` oracle with::

    could not execute: .../ghc-jvm-native-oracle-9.14/bin/unlit

Root cause (same class as ``run_upstream_runtests`` ``339946b25``):
pinned GHC 9.14 reads ``("unlit command", "$topdir/../bin/unlit")``
from its installed ``settings`` file and execs exactly that path for
the literate phase -- no env override, no ``PATH`` fallback. The
oracle bindist ships only ``ghc`` in ``bin/`` (no ``unlit``), so every
``.lhs`` compile dies even though a same-toolchain companion ``unlit``
sits in the oracle's own ``e4-host-ghc/bin/`` (and a companion Nix GHC
``unlit`` may sit on ``PATH``). Pinned GHC 9.14 honors ``-pgmL`` as
the per-invocation literate pre-processor override (``Session.hs``
``pgmL`` -> ``toolSettings_pgm_L``, ``SysTools/Tasks.runUnlit`` execs
``pgm_L``), so ``scripts/run_nofib.py`` now resolves the companion
(via ``run_upstream_runtests.resolve_tool(..., "unlit")``, sibling /
oracle-host / stage2 / ``PATH``) and injects ``-pgmL<unlit>`` into the
native compile argv whenever a staged source is ``.lhs``. No
companion: fail open loudly (one ``stderr`` warning per compiler
path), the compile still runs and fails loudly -- never skipped,
never normalized away.

Regression legs: an oracle-shaped fake tree (``bin/`` ships only
``ghc``) resolves the host companion and yields the attached flag;
``compile_native`` carries it in argv for a ``Main.lhs`` plan; live, a
real ``.lhs`` probe compiled by the real unlit-less oracle fails with
the exact ``unlit`` error bare and succeeds via ``compile_native``,
and the real ``imaginary/digits-of-e1`` corpus benchmark compiles when
a nofib tree is present.

Positive (``+``) legs: a present baked ``unlit`` stays quiet, pure
``.hs`` plans never gain a flag, a ``PATH``-only companion (the Nix
GHC channel) closes the gap, the sibling wins over ``PATH``, and the
wiring is pinned in source.

Negative (``-``) legs: no companion anywhere fails open with a loud
``stderr`` warning naming the baked path (the compile still runs and
reports ``compile-failed``, never ``missing-prerequisite``); a
whitespace-carrying companion path is refused loudly (no splittable
flag is ever emitted); and the fix names no benchmark (zero
benchmark-name special-casing per INV-QUAL-006).
"""

import importlib.util
import io
import os
import shutil
import stat
import subprocess
import sys
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
RUN_NOFIB = SCRIPTS / "run_nofib.py"

#: Canonical pinned oracle (single source: ``scripts/compiler_variants.py``
#: / ``Makefile`` ``PINNED_GHC``). The live legs use it when present and
#: skip honestly when it is absent.
PINNED_ORACLE = Path(
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi"
    "-ghc-jvm-native-oracle-9.14/bin/ghc"
)


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    # Register before exec: ``run_nofib`` declares ``@dataclass``
    # fields whose annotations resolve against the owning module, so
    # an unregistered spec load fails on interpreters that look the
    # module up in ``sys.modules`` during class creation.
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


nofib = _load("run_nofib")

#: Minimal bird-track literate probe: same shape class as
#: ``imaginary/digits-of-e1`` ``Main.lhs`` (``>``-prefixed code, plain
#: body text that only ``unlit`` strips).
LHS_PROBE = """\
This is a literate Haskell probe.

> module Main where
>
> main :: IO ()
> main = putStrLn "unlit-ok"

Trailing body text.
"""


def _exe(path: Path) -> Path:
    path.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
    path.chmod(path.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    return path


def _mk_oracle_tree(root: Path, *, with_host_unlit=True):
    """Fake relocatable oracle: ``bin/`` ships only ``ghc``.

    Same-toolchain ``unlit`` lives in ``e4-host-ghc/bin/`` (never
    beside ``ghc``), mirroring the real pinned oracle; ``libdir`` is
    oracle-shaped so ``../bin/unlit`` is missing (the settings-baked
    gap). Returns ``(hc, libdir, companion_or_"")``.
    """
    obin = root / "oracle" / "bin"
    obin.mkdir(parents=True)
    _exe(obin / "ghc")
    hostbin = root / "oracle" / "e4-host-ghc" / "bin"
    hostbin.mkdir(parents=True)
    companion = ""
    if with_host_unlit:
        _exe(hostbin / "unlit")
        companion = str(hostbin / "unlit")
    libdir = root / "oracle" / "lib"
    libdir.mkdir(parents=True)
    return str(obin / "ghc"), str(libdir), companion


def _clear_caches():
    nofib._LIBDIR_CACHE.clear()
    nofib._WARNED_UNLIT_GAP.clear()


def _lhs_plan(base: Path, name="Main.lhs"):
    base.mkdir(parents=True, exist_ok=True)
    main = base / name
    main.write_text(LHS_PROBE, encoding="utf-8")
    return {
        "main": main,
        "roots": [base],
        "hs_files": [main],
        "c_files": [],
    }


def _hs_plan(base: Path, name="Main.hs"):
    base.mkdir(parents=True, exist_ok=True)
    main = base / name
    main.write_text('module Main where\nmain = putStrLn "hs-ok"\n',
                    encoding="utf-8")
    return {
        "main": main,
        "roots": [base],
        "hs_files": [main],
        "c_files": [],
    }


def _tool_env(path_value):
    """Test-controlled tool env: deterministic ``PATH``, no isolation."""
    return {"PATH": path_value, "JVM_GHC_ISOLATED_TOOLS": ""}


class NofibUnlitRegressionTest(unittest.TestCase):
    """Regression: the oracle-shaped ``.lhs`` gap now closes via ``-pgmL``."""

    def setUp(self):
        _clear_caches()

    def tearDown(self):
        _clear_caches()

    def test_gap_with_host_companion_yields_attached_flag(self):
        # The exact failing-first layout: ``bin/`` ships only ``ghc``
        # (baked ``../bin/unlit`` missing) while the oracle host bindir
        # carries the same-toolchain companion.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc, libdir, companion = _mk_oracle_tree(root)
            with mock.patch.dict(os.environ, _tool_env(""), clear=False):
                resolved = nofib.resolve_unlit_companion(hc)
                self.assertEqual(resolved, companion)
                self.assertEqual(
                    nofib.unlit_pgm_flag_for_ghc(hc, libdir=libdir),
                    "-pgmL" + companion,
                )

    def test_compile_native_lhs_argv_carries_pgml(self):
        # ``compile_native`` (the ``build_command("native-ghc", ...)``
        # path) carries the override for a ``Main.lhs`` plan and still
        # reports the driver's verdict.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc, libdir, companion = _mk_oracle_tree(root)
            plan = _lhs_plan(root / "stage")
            seen = {}

            def _fake_run_tracked(argv, *, cwd, env, timeout):
                seen["argv"] = list(argv)
                (plan["main"].parent / "program_native").touch()
                return subprocess.CompletedProcess(argv, 0, b"", b"")

            with mock.patch.dict(os.environ, _tool_env(""), clear=False):
                with mock.patch.object(nofib, "native_libdir",
                                        return_value=libdir):
                    with mock.patch.object(nofib, "run_tracked",
                                            side_effect=_fake_run_tracked):
                        buf = io.StringIO()
                        with redirect_stdout(buf):
                            result = nofib.compile_native(
                                hc, plan, [], [],
                                plan["main"].parent / "program_native",
                                plan["main"].parent / "obj", 300.0)
            self.assertEqual(result["status"], "ok")
            self.assertIn("-pgmL" + companion, seen["argv"])
            self.assertIn("-main-is", seen["argv"])
            self.assertIn("closing settings-baked unlit gap",
                          buf.getvalue())

    def test_live_oracle_lhs_gap_and_closure(self):
        # Live failing-first shape on the real pinned oracle: a real
        # ``.lhs`` probe fails bare with the exact ``unlit`` error and
        # compiles cleanly through ``compile_native`` (real
        # ``-pgmL`` + real ``e4-host-ghc`` companion).
        if not (PINNED_ORACLE.is_file()
                and os.access(str(PINNED_ORACLE), os.X_OK)):
            self.skipTest(f"pinned oracle absent: {PINNED_ORACLE}")
        ghc = str(PINNED_ORACLE)
        libdir = nofib.native_libdir(ghc)
        baked = nofib._nofib_settings_unlit_path(libdir)
        if not baked or nofib._nofib_executable(baked):
            self.skipTest(f"no unlit gap for {ghc} (baked {baked!r} present)")
        companion = nofib.resolve_unlit_companion(ghc)
        if not companion:
            self.skipTest(f"no unlit companion resolves for {ghc}")
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            plan = _lhs_plan(base)
            out_bin = base / "program_native"
            bare = subprocess.run(
                [ghc, "-O1", str(plan["main"]), "-o", str(base / "bare")],
                cwd=str(base), capture_output=True, text=True,
                timeout=300, check=False)
            self.assertNotEqual(
                bare.returncode, 0,
                "oracle compiled .lhs bare: the unlit gap is gone?!")
            self.assertIn("unlit", (bare.stderr or "").lower())
            result = nofib.compile_native(
                ghc, plan, [], [], out_bin, base / "obj", 300.0)
            self.assertEqual(result["status"], "ok", result)
            self.assertTrue(out_bin.is_file())
            probe = subprocess.run(
                [str(out_bin)], capture_output=True, text=True,
                timeout=120, check=False)
            self.assertEqual(probe.returncode, 0)
            self.assertIn("unlit-ok", probe.stdout or "")

    def test_live_digits_of_e1_with_oracle(self):
        # Live corpus leg: the real ``imaginary/digits-of-e1``
        # ``Main.lhs`` compiles under the pinned oracle via the
        # injected ``-pgmL`` companion. Skips honestly when no nofib
        # tree ships the benchmark (data absent is not a green).
        if not (PINNED_ORACLE.is_file()
                and os.access(str(PINNED_ORACLE), os.X_OK)):
            self.skipTest(f"pinned oracle absent: {PINNED_ORACLE}")
        try:
            root = nofib.discover_nofib_root()
        except FileNotFoundError as exc:
            self.skipTest(f"no nofib tree: {exc}")
        src = root / "imaginary" / "digits-of-e1"
        main_src = src / "Main.lhs"
        if not main_src.is_file():
            self.skipTest(f"no digits-of-e1 Main.lhs under {src}")
        ghc = str(PINNED_ORACLE)
        if not nofib.unlit_pgm_flag_for_ghc(ghc):
            self.skipTest(f"no unlit gap/flag for {ghc}")
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp) / "digits-of-e1"
            shutil.copytree(src, base)
            main = base / "Main.lhs"
            plan = {
                "main": main,
                "roots": [base],
                "hs_files": sorted(base.glob("*.hs"))
                + sorted(base.glob("*.lhs")),
                "c_files": sorted(base.glob("*.c")),
            }
            out_bin = base / "program_native"
            result = nofib.compile_native(
                ghc, plan, [], [], out_bin, base / "obj", 600.0)
            self.assertEqual(result["status"], "ok", result)
            self.assertTrue(out_bin.is_file())


class NofibUnlitPositiveTest(unittest.TestCase):
    """Positive (``+``): valid boundary behavior keeps working."""

    def setUp(self):
        _clear_caches()

    def tearDown(self):
        _clear_caches()

    def test_baked_unlit_present_stays_quiet(self):
        # No gap: a compiler shipping its own ``../bin/unlit`` needs
        # no override and warns about nothing.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            bindir = root / "oracle" / "bin"
            bindir.mkdir(parents=True)
            _exe(bindir / "ghc")
            _exe(bindir / "unlit")
            libdir = root / "oracle" / "lib"
            libdir.mkdir(parents=True)
            err = io.StringIO()
            with redirect_stderr(err):
                self.assertEqual(
                    nofib.native_unlit_flags(
                        str(bindir / "ghc"),
                        _lhs_plan(root / "stage")),
                    [])
            self.assertEqual(err.getvalue(), "")

    def test_hs_plan_never_gains_flag(self):
        # Pure ``.hs`` benchmarks never gain a flag, even with a gap
        # and a companion both present.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc, libdir, _companion = _mk_oracle_tree(root)
            with mock.patch.dict(os.environ, _tool_env(""), clear=False):
                with mock.patch.object(nofib, "native_libdir",
                                        return_value=libdir):
                    err = io.StringIO()
                    with redirect_stderr(err):
                        self.assertEqual(
                            nofib.native_unlit_flags(
                                hc, _hs_plan(root / "stage")), [])
            self.assertEqual(err.getvalue(), "")

    def test_path_companion_closes_gap(self):
        # The companion-Nix-``ghc`` channel: no sibling, no host
        # bindir, but an ``unlit`` on ``PATH`` closes the gap.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc, libdir, _none = _mk_oracle_tree(root,
                                                with_host_unlit=False)
            compat = root / "compat-bin"
            compat.mkdir()
            _exe(compat / "unlit")
            with mock.patch.dict(os.environ,
                                  _tool_env(str(compat)), clear=False):
                self.assertEqual(nofib.resolve_unlit_companion(hc),
                                 str(compat / "unlit"))
                self.assertEqual(
                    nofib.unlit_pgm_flag_for_ghc(hc, libdir=libdir),
                    "-pgmL" + str(compat / "unlit"))

    def test_sibling_wins_over_path(self):
        # A sibling ``unlit`` beside ``ghc`` beats a divergent
        # ``PATH`` one (same stale-env misrouting class as
        # ``$GHC_PKG`` in ``run_upstream_runtests``).
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            bindir = root / "oracle" / "bin"
            bindir.mkdir(parents=True)
            _exe(bindir / "ghc")
            _exe(bindir / "unlit")
            (root / "oracle" / "lib").mkdir(parents=True)
            compat = root / "compat-bin"
            compat.mkdir()
            _exe(compat / "unlit")
            with mock.patch.dict(os.environ,
                                  _tool_env(str(compat)), clear=False):
                self.assertEqual(nofib.resolve_unlit_companion(
                    str(bindir / "ghc")), str(bindir / "unlit"))

    def test_source_wiring_pinned(self):
        # The native compile path carries the override: ``-pgmL`` is
        # built by the companion helpers and appended in
        # ``compile_native`` (the ``build_command("native-ghc", ...)``
        # path), for ``.lhs`` sources only.
        text = RUN_NOFIB.read_text(encoding="utf-8")
        self.assertIn("argv += native_unlit_flags(ghc, plan)", text)
        self.assertIn('return "-pgmL" + resolved_unlit', text)
        self.assertIn('suffix == ".lhs"', text)


class NofibUnlitNegativeTest(unittest.TestCase):
    """Negative (``-``): corrupt/absent inputs fail closed, loudly."""

    def setUp(self):
        _clear_caches()

    def tearDown(self):
        _clear_caches()

    def test_no_companion_fails_open_loudly(self):
        # Gap with no companion anywhere: no flag, one loud
        # ``stderr`` warning naming the baked path -- and the compile
        # still runs (``compile-failed``, never
        # ``missing-prerequisite`` or a skip).
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc, libdir, _none = _mk_oracle_tree(root,
                                                with_host_unlit=False)
            plan = _lhs_plan(root / "stage")
            with mock.patch.dict(os.environ, _tool_env(""), clear=False):
                with mock.patch.object(nofib, "native_libdir",
                                        return_value=libdir):
                    self.assertEqual(
                        nofib.unlit_pgm_flag_for_ghc(hc, libdir=libdir),
                        "")
                    err = io.StringIO()
                    with redirect_stderr(err):
                        self.assertEqual(
                            nofib.native_unlit_flags(hc, plan), [])
                    warning = err.getvalue()
            self.assertIn("ghc-jvm-native-oracle-9.14/bin/unlit"
                          if "ghc-jvm-native-oracle" in hc
                          else "bin/unlit", warning)
            self.assertIn("will fail", warning)

            def _fail_run_tracked(argv, *, cwd, env, timeout):
                self.assertNotIn("-pgmL", " ".join(argv))
                return subprocess.CompletedProcess(
                    argv, 1, b"",
                    b"could not execute: /fake/bin/unlit")

            with mock.patch.dict(os.environ, _tool_env(""), clear=False):
                with mock.patch.object(nofib, "native_libdir",
                                        return_value=libdir):
                    with mock.patch.object(nofib, "run_tracked",
                                            side_effect=_fail_run_tracked):
                        result = nofib.compile_native(
                            hc, plan, [], [],
                            plan["main"].parent / "program_native",
                            plan["main"].parent / "obj", 300.0)
            self.assertEqual(result["status"], "compile-failed")
            self.assertIn("unlit", result["note"])

    def test_whitespace_companion_refused(self):
        # A whitespace-carrying companion path never becomes a flag
        # (it would split mid-path downstream): ``""`` plus a loud
        # warning instead.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc, libdir, _none = _mk_oracle_tree(root,
                                                with_host_unlit=False)
            compat = root / "my tools"
            compat.mkdir()
            _exe(compat / "unlit")
            spaced = str(compat / "unlit")
            self.assertTrue(any(ch.isspace() for ch in spaced))
            with mock.patch.dict(os.environ,
                                  _tool_env(str(compat)), clear=False):
                self.assertEqual(nofib.resolve_unlit_companion(hc),
                                 spaced)
                err = io.StringIO()
                with redirect_stderr(err):
                    self.assertEqual(
                        nofib.unlit_pgm_flag_for_ghc(
                            hc, libdir=libdir,
                            resolved_unlit=spaced), "")
                self.assertIn("whitespace", err.getvalue())

    def test_no_benchmark_name_special_casing(self):
        # The fix is general literate-Haskell handling, not a
        # benchmark allowlist: no benchmark name may appear in the new
        # helpers (INV-QUAL-006: zero benchmark overfitting).
        text = RUN_NOFIB.read_text(encoding="utf-8")
        start = text.index("def native_libdir")
        end = text.index("def compile_native")
        helpers = text[start:end]
        # Benchmark names only: the module's own ``run_nofib:`` log
        # prefix trivially contains the substring ``nofib`` and is
        # not a benchmark reference.
        for name in ("digits-of-e1", "digits-of-e2", "imaginary"):
            self.assertNotIn(name, helpers)


if __name__ == "__main__":
    unittest.main()
