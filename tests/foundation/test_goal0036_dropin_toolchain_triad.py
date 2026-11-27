#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Lane 21: zero-Python drop-in ``ghc`` / ``ghc-pkg`` / ``cabal`` shims.

Builds a hermetic ``$PREFIX`` layout in a temp dir from
``native-hs/ghcd/bin/{ghc,ghc-pkg,cabal,haskell-language-server-wrapper}``
(plus the ``haskell-language-server`` / ``hls`` symlinks), a stub
``ghcd``, a stub ``jvm-unknown-java25-ghc-java`` compilation backend, a
stub system ``cabal``, and a fixture ``package.conf.d``, then pins the
Goal 0036 lane-21 extension: stock ``ghc`` / ``ghc-pkg`` / ``cabal``
surfaces work out-of-the-box with zero Python at runtime
(``INV-COMP-006``).

Live LSP roundtrips against the real ``ghcd`` stay owned by
``test_hls_dropin_wrapper_triad.py`` (lane 19); the HLS legs here cover
probe parity, ``--test`` against the stub ``ghcd``, no-Python operation,
and symlink regression.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: ``haskell-language-server`` / ``hls`` symlink names answer
  probes byte-identically to ``haskell-language-server-wrapper``;
  ``ghc`` probes are byte-stable across CWDs and via ``PATH`` lookup;
  ``ghc-pkg list`` is deterministic; repeated ``cabal build`` forwards
  byte-identical argv to system cabal.
* positive (+): ``ghc`` probes (``--numeric-version`` strict
  ``^\\d+\\.\\d+\\.\\d+\\.\\d+$``, ``--version`` banner, ``--info``,
  ``--print-libdir``, ``--print-global-package-db``), compile-flag
  forwarding to the sibling Java backend, ``ghc-pkg`` ``list`` /
  ``field`` / ``describe`` / ``dump`` over the fixture DB,
  ``cabal --version`` / ``--numeric-version`` plus
  ``--with-compiler`` / ``--with-hc-pkg`` injection for build-like
  commands (verbatim forwarding otherwise, caller flags respected),
  HLS probe parity, and every probe plus ``ghc-pkg list`` /
  ``cabal build`` working with ``python`` / ``python3`` shadowed by
  failing shims on ``PATH``.
* negative (-): lonely-prefix compilation (no Java backend), unknown
  ``ghc-pkg`` commands, queries matching no unit, a missing explicit
  ``--package-db``, a missing system ``cabal``, forwarded
  ``--bogus-*`` flags, and (HLS) unknown flags, a missing ``--cwd``
  directory, and a missing ``ghcd`` binary all fail closed with a
  nonzero exit and a clean diagnostic on stderr (zero stdout bytes).
"""

from __future__ import annotations

import os
import re
import shutil
import stat
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BINDIR_SRC = ROOT / "native-hs" / "ghcd" / "bin"
WRAPPERS = ("ghc", "ghc-pkg", "cabal", "haskell-language-server-wrapper")

PROJECT_GHC_VERSION = "9.14.1"
CABAL_VERSION = "3.12.1.0"

STUB_GHCD = """#!/bin/sh
# Lane-21 test stub only (never installed): answers ghcd probes.
set -eu
case "${1-}" in
  --version) printf 'ghcd 0.1.0.0 (GHC 9.14, JSTG 3.0, RTS 1.0, JVM 25)\\n'; exit 0 ;;
  --health) printf 'ghcd health: ok (lsp dap mcp)\\n'; exit 0 ;;
  *) printf 'stub ghcd: refusing %s\\n' "${1-}" >&2; exit 2 ;;
esac
"""

STUB_JAVA_BACKEND = """#!/bin/sh
# Lane-21 test stub only (never installed): records compile argv, refuses bogus flags.
set -eu
for a in "$@"; do
  case "$a" in
    --bogus*) printf 'stub-java-backend: refusing unknown flag %s\\n' "$a" >&2; exit 2 ;;
  esac
done
if [ "${LANE21_JAVA_LOG-}" != "" ]; then
  printf '%s\\n' "$*" >>"$LANE21_JAVA_LOG"
fi
printf 'stub-java-backend: ok\\n'
exit 0
"""

STUB_SYSTEM_CABAL = """#!/bin/sh
# Lane-21 test stub only (never installed): records forwarded argv, refuses bogus flags.
set -eu
for a in "$@"; do
  case "$a" in
    --bogus*) printf 'stub-cabal: unrecognized option `%s'\\''\\n' "$a" >&2; exit 2 ;;
  esac
done
if [ "${LANE21_CABAL_LOG-}" != "" ]; then
  printf '%s\\n' "$*" >>"$LANE21_CABAL_LOG"
fi
exit 0
"""

CONF_TEMPLATE = """name: {name}
version: {version}
id: {pkgid}
key: {pkgid}
license: BSD-3-Clause
maintainer: core-libraries-committee@haskell.org
exposed: True
exposed-modules: {modules}
import-dirs: /pkgroot/{name}
library-dirs: /pkgroot/{name}
hs-libraries: HS{name}
depends: {depends}
"""

FIXTURE_UNITS = [
    ("rts", "1.0.2", "", ""),
    ("ghc-prim", "0.12.0", "GHC.Prim", "rts-1.0.2"),
    ("base", "4.20.2.0", "Prelude Data.List Data.Maybe", "ghc-prim-0.12.0 rts-1.0.2"),
]


def _write_exe(path: Path, text: str) -> None:
    path.write_text(text, encoding="utf-8")
    path.chmod(path.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)


class Goal0036DropinToolchainTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="lane21-dropin-"))
        cls.prefix = cls.tmp / "prefix"
        cls.bindir = cls.prefix / "bin"
        cls.bindir.mkdir(parents=True)
        for name in WRAPPERS:
            shutil.copy2(str(BINDIR_SRC / name), str(cls.bindir / name))
        for name in ("haskell-language-server", "hls"):
            link = cls.bindir / name
            if link.is_symlink() or link.exists():
                link.unlink()
            link.symlink_to("haskell-language-server-wrapper")
        _write_exe(cls.bindir / "ghcd", STUB_GHCD)
        _write_exe(cls.bindir / "jvm-unknown-java25-ghc-java", STUB_JAVA_BACKEND)
        # Stub system cabal lives outside the prefix so the wrapper's
        # self-skip (never exec $SELF_DIR/cabal) is exercised.
        cls.sysbindir = cls.tmp / "sysbin"
        cls.sysbindir.mkdir(parents=True)
        _write_exe(cls.sysbindir / "cabal", STUB_SYSTEM_CABAL)
        # Fixture package database.
        cls.dbdir = cls.prefix / "lib" / "package.conf.d"
        cls.dbdir.mkdir(parents=True)
        for name, version, modules, depends in FIXTURE_UNITS:
            pkgid = "%s-%s" % (name, version)
            (cls.dbdir / ("%s.conf" % pkgid)).write_text(
                CONF_TEMPLATE.format(
                    name=name, version=version, pkgid=pkgid,
                    modules=modules, depends=depends,
                ),
                encoding="utf-8",
            )
        # Failing python/python3 shims for the INV-COMP-006 legs.
        cls.shimdir = cls.tmp / "nopython"
        cls.shimdir.mkdir(parents=True)
        for name in ("python", "python3"):
            _write_exe(
                cls.shimdir / name,
                "#!/bin/sh\necho '%s is unavailable (INV-COMP-006 probe)' >&2\nexit 1\n" % name,
            )
        cls.java_log = cls.tmp / "java-argv.log"
        cls.cabal_log = cls.tmp / "cabal-argv.log"

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(str(cls.tmp), ignore_errors=True)

    # -- helpers --------------------------------------------------------

    @classmethod
    def ghc(cls) -> str:
        return str(cls.bindir / "ghc")

    @classmethod
    def ghc_pkg(cls) -> str:
        return str(cls.bindir / "ghc-pkg")

    @classmethod
    def cabal(cls) -> str:
        return str(cls.bindir / "cabal")

    @classmethod
    def hls(cls) -> str:
        return str(cls.bindir / "haskell-language-server-wrapper")

    @classmethod
    def run_wrap(cls, argv, env=None, cwd=None, timeout: int = 120):
        return subprocess.run(
            argv,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            timeout=timeout,
            env=env,
            cwd=cwd,
        )

    @classmethod
    def base_env(cls) -> dict:
        env = dict(os.environ)
        env["PATH"] = str(cls.bindir) + os.pathsep + str(cls.sysbindir) \
            + os.pathsep + "/usr/bin" + os.pathsep + "/bin"
        env["LANE21_JAVA_LOG"] = str(cls.java_log)
        env["LANE21_CABAL_LOG"] = str(cls.cabal_log)
        return env

    @classmethod
    def nopython_env(cls) -> dict:
        env = cls.base_env()
        env["PATH"] = str(cls.shimdir) + os.pathsep + env["PATH"]
        return env

    def reset_logs(self) -> None:
        for log in (self.java_log, self.cabal_log):
            if log.exists():
                log.unlink()

    # -- positive (+) : ghc ---------------------------------------------

    def test_plus_ghc_numeric_version_strict(self) -> None:
        # Stock ghc --numeric-version prints the (three-component) GHC
        # version; the four-component shape belongs to HLS --numeric-version.
        proc = self.run_wrap([self.ghc(), "--numeric-version"], env=self.base_env())
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        self.assertEqual(proc.stdout.decode("utf-8").strip(), PROJECT_GHC_VERSION)
        self.assertRegex(
            proc.stdout.decode("utf-8").strip(), r"^\d+\.\d+\.\d+$")
        self.assertEqual(proc.stderr, b"")

    def test_plus_ghc_version_banner(self) -> None:
        proc = self.run_wrap([self.ghc(), "--version"], env=self.base_env())
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        out = proc.stdout.decode("utf-8")
        self.assertIn("The Glorious Glasgow Haskell Compilation System", out)
        self.assertIn(PROJECT_GHC_VERSION, out)

    def test_plus_ghc_info_libdir(self) -> None:
        proc = self.run_wrap([self.ghc(), "--info"], env=self.base_env())
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        out = proc.stdout.decode("utf-8")
        self.assertIn("Project version", out)
        self.assertIn(PROJECT_GHC_VERSION, out)
        self.assertIn(str(self.prefix / "lib"), out)
        libdir = self.run_wrap([self.ghc(), "--print-libdir"], env=self.base_env())
        self.assertEqual(libdir.returncode, 0)
        self.assertEqual(libdir.stdout.decode("utf-8").strip(), str(self.prefix / "lib"))
        globaldb = self.run_wrap(
            [self.ghc(), "--print-global-package-db"], env=self.base_env())
        self.assertEqual(globaldb.returncode, 0)
        self.assertEqual(
            globaldb.stdout.decode("utf-8").strip(), str(self.dbdir))

    def test_plus_ghc_compile_forwarded_to_java_backend(self) -> None:
        self.reset_logs()
        proc = self.run_wrap(
            [self.ghc(), "-c", "Foo.hs", "-o", "Foo.o", "-O2"],
            env=self.base_env(),
        )
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        logged = self.java_log.read_text(encoding="utf-8")
        self.assertIn("-c Foo.hs -o Foo.o -O2", logged)
        self.reset_logs()
        proc = self.run_wrap(
            [self.ghc(), "--make", "Main.hs", "-package-db", str(self.dbdir)],
            env=self.base_env(),
        )
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        logged = self.java_log.read_text(encoding="utf-8")
        self.assertIn("--make Main.hs", logged)
        self.assertIn("-package-db %s" % self.dbdir, logged)

    # -- positive (+) : ghc-pkg -----------------------------------------

    def test_plus_ghc_pkg_version(self) -> None:
        proc = self.run_wrap([self.ghc_pkg(), "--version"], env=self.base_env())
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        self.assertIn("GHC package manager version", proc.stdout.decode("utf-8"))
        self.assertIn(PROJECT_GHC_VERSION, proc.stdout.decode("utf-8"))
        proc = self.run_wrap([self.ghc_pkg(), "--numeric-version"], env=self.base_env())
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        self.assertRegex(proc.stdout.decode("utf-8").strip(), r"^\d+\.\d+\.\d+$")

    def test_plus_ghc_pkg_list(self) -> None:
        proc = self.run_wrap([self.ghc_pkg(), "list"], env=self.base_env())
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        out = proc.stdout.decode("utf-8")
        self.assertIn(str(self.dbdir), out)
        for pkgid in ("rts-1.0.2", "ghc-prim-0.12.0", "base-4.20.2.0"):
            self.assertIn(pkgid, out)
        simple = self.run_wrap(
            [self.ghc_pkg(), "list", "--simple-output"], env=self.base_env())
        self.assertEqual(simple.returncode, 0, simple.stderr.decode())
        lines = simple.stdout.decode("utf-8").split()
        for pkgid in ("rts-1.0.2", "ghc-prim-0.12.0", "base-4.20.2.0"):
            self.assertIn(pkgid, lines)
        filtered = self.run_wrap(
            [self.ghc_pkg(), "list", "ghc-prim"], env=self.base_env())
        self.assertEqual(filtered.returncode, 0, filtered.stderr.decode())
        self.assertIn("ghc-prim-0.12.0", filtered.stdout.decode("utf-8"))
        self.assertNotIn("base-4.20.2.0", filtered.stdout.decode("utf-8"))
        names = self.run_wrap(
            [self.ghc_pkg(), "list", "--names-only"], env=self.base_env())
        self.assertEqual(names.returncode, 0, names.stderr.decode())
        self.assertIn("base", names.stdout.decode("utf-8").split())

    def test_plus_ghc_pkg_field_describe_dump(self) -> None:
        proc = self.run_wrap(
            [self.ghc_pkg(), "field", "base", "version"], env=self.base_env())
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        self.assertIn("version: 4.20.2.0", proc.stdout.decode("utf-8"))
        proc = self.run_wrap(
            [self.ghc_pkg(), "field", "base", "depends", "--simple-output"],
            env=self.base_env(),
        )
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        self.assertEqual(
            proc.stdout.decode("utf-8").strip(), "ghc-prim-0.12.0 rts-1.0.2")
        proc = self.run_wrap(
            [self.ghc_pkg(), "describe", "base"], env=self.base_env())
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        out = proc.stdout.decode("utf-8")
        self.assertIn("name: base", out)
        self.assertIn("exposed-modules: Prelude", out)
        proc = self.run_wrap([self.ghc_pkg(), "dump"], env=self.base_env())
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        out = proc.stdout.decode("utf-8")
        for name in ("name: rts", "name: ghc-prim", "name: base"):
            self.assertIn(name, out)

    # -- positive (+) : cabal -------------------------------------------

    def test_plus_cabal_version(self) -> None:
        proc = self.run_wrap([self.cabal(), "--version"], env=self.base_env())
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        out = proc.stdout.decode("utf-8")
        self.assertIn("cabal-install version %s" % CABAL_VERSION, out)
        self.assertIn("Cabal library", out)
        proc = self.run_wrap([self.cabal(), "--numeric-version"], env=self.base_env())
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        self.assertEqual(proc.stdout.decode("utf-8").strip(), CABAL_VERSION)

    def test_plus_cabal_build_injects_toolchain(self) -> None:
        self.reset_logs()
        proc = self.run_wrap(
            [self.cabal(), "build", "lib:demo"], env=self.base_env())
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        logged = self.cabal_log.read_text(encoding="utf-8")
        self.assertIn("build lib:demo", logged)
        self.assertIn("--with-compiler=%s" % self.ghc(), logged)
        self.assertIn("--with-hc-pkg=%s" % self.ghc_pkg(), logged)

    def test_plus_cabal_respects_caller_toolchain(self) -> None:
        self.reset_logs()
        proc = self.run_wrap(
            [self.cabal(), "build", "--with-compiler=/custom/ghc", "lib:demo"],
            env=self.base_env(),
        )
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        logged = self.cabal_log.read_text(encoding="utf-8")
        self.assertIn("--with-compiler=/custom/ghc", logged)
        self.assertNotIn("--with-compiler=%s" % self.ghc(), logged)

    def test_plus_cabal_nonbuild_forwards_verbatim(self) -> None:
        self.reset_logs()
        proc = self.run_wrap([self.cabal(), "update"], env=self.base_env())
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        logged = self.cabal_log.read_text(encoding="utf-8").strip()
        self.assertEqual(logged, "update")

    # -- positive (+) : hls + no-python ---------------------------------

    def test_plus_hls_probes(self) -> None:
        proc = self.run_wrap([self.hls(), "--numeric-version"], env=self.base_env())
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        self.assertRegex(proc.stdout.decode("utf-8").strip(), r"^\d+\.\d+\.\d+\.\d+$")
        proc = self.run_wrap([self.hls(), "--project-ghc-version"], env=self.base_env())
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        self.assertRegex(proc.stdout.decode("utf-8").strip(), r"^9\.14\.\d+$")
        proc = self.run_wrap([self.hls(), "--version"], env=self.base_env())
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        self.assertIn("haskell-language-server version:", proc.stdout.decode("utf-8"))
        proc = self.run_wrap([self.hls(), "--probe-tools"], env=self.base_env())
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        out = proc.stdout.decode("utf-8").lower()
        for tool in ("ghc", "cabal", "ghcd"):
            self.assertIn(tool, out)
        proc = self.run_wrap([self.hls(), "--test"], env=self.base_env())
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        self.assertIn("ok", proc.stdout.decode("utf-8").lower())

    def test_plus_no_python_on_path(self) -> None:
        env = self.nopython_env()
        for argv in (
            [self.ghc(), "--numeric-version"],
            [self.ghc_pkg(), "list"],
            [self.cabal(), "--version"],
            [self.hls(), "--numeric-version"],
            [self.hls(), "--test"],
        ):
            proc = self.run_wrap(argv, env=env)
            self.assertEqual(
                proc.returncode, 0,
                "%r: %s" % (argv, proc.stderr.decode()),
            )
        self.reset_logs()
        proc = self.run_wrap(
            [self.cabal(), "build", "lib:demo"], env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        self.assertIn("--with-compiler=", self.cabal_log.read_text(encoding="utf-8"))

    def test_plus_wrappers_are_python_free(self) -> None:
        # INV-COMP-006 guards executable references: comment lines naming
        # the requirement are fine, code lines invoking python are not.
        for name in ("ghc", "ghc-pkg", "cabal"):
            lines = (BINDIR_SRC / name).read_text(encoding="utf-8").splitlines()
            code = "\n".join(
                line for line in lines if not line.lstrip().startswith("#"))
            self.assertNotRegex(
                code, r"(?i)python",
                "%s invokes python (INV-COMP-006)" % name,
            )

    # -- negative (-) ---------------------------------------------------

    def test_minus_ghc_lonely_compile_fails_closed(self) -> None:
        lonely = self.tmp / "noljava" / "bin"
        lonely.mkdir(parents=True, exist_ok=True)
        shutil.copy2(str(BINDIR_SRC / "ghc"), str(lonely / "ghc"))
        proc = self.run_wrap([str(lonely / "ghc"), "-c", "Foo.hs"])
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn("backend", proc.stderr.decode("utf-8").lower())

    def test_minus_ghc_unknown_flag_fails_closed(self) -> None:
        proc = self.run_wrap(
            [self.ghc(), "--bogus-ghc-flag"], env=self.base_env())
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertTrue(proc.stderr.strip(), "expected a diagnostic on stderr")

    def test_minus_ghc_pkg_unknown_command(self) -> None:
        proc = self.run_wrap(
            [self.ghc_pkg(), "frobnicate"], env=self.base_env())
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertTrue(proc.stderr.strip(), "expected a diagnostic on stderr")

    def test_minus_ghc_pkg_no_match(self) -> None:
        for argv in (
            [self.ghc_pkg(), "field", "nosuchpkg-9.9.9", "version"],
            [self.ghc_pkg(), "describe", "nosuchpkg-9.9.9"],
        ):
            proc = self.run_wrap(argv, env=self.base_env())
            self.assertNotEqual(proc.returncode, 0, argv)
            self.assertEqual(proc.stdout, b"", argv)
            self.assertTrue(proc.stderr.strip(), argv)

    def test_minus_ghc_pkg_missing_db(self) -> None:
        missing = self.tmp / "does-not-exist-db"
        proc = self.run_wrap(
            [self.ghc_pkg(), "--package-db", str(missing), "list"],
            env=self.base_env(),
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn("package db", proc.stderr.decode("utf-8").lower())

    def test_minus_cabal_no_system_cabal(self) -> None:
        # A PATH with no system cabal anywhere: the wrapper must fail
        # closed instead of exec-looping into itself.
        lonely = self.tmp / "lonelycabal" / "bin"
        lonely.mkdir(parents=True, exist_ok=True)
        shutil.copy2(str(BINDIR_SRC / "cabal"), str(lonely / "cabal"))
        for directory in ("/usr/bin", "/bin"):
            candidate = Path(directory) / "cabal"
            if candidate.exists():
                self.skipTest("system cabal present at %s" % candidate)
        env = dict(os.environ)
        env["PATH"] = str(self.shimdir) + os.pathsep + str(lonely) \
            + os.pathsep + "/usr/bin" + os.pathsep + "/bin"
        proc = self.run_wrap([str(lonely / "cabal"), "build", "lib:demo"], env=env)
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        err = proc.stderr.decode("utf-8").lower()
        self.assertIn("no system cabal", err)

    def test_minus_cabal_unknown_flag_fails_closed(self) -> None:
        proc = self.run_wrap(
            [self.cabal(), "--bogus-cabal-flag"], env=self.base_env())
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertTrue(proc.stderr.strip(), "expected a diagnostic on stderr")

    def test_minus_hls_unknown_flag(self) -> None:
        proc = self.run_wrap(
            [self.hls(), "--bogus-hls-flag"], env=self.base_env())
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertTrue(proc.stderr.strip(), "expected a diagnostic on stderr")

    def test_minus_hls_missing_cwd(self) -> None:
        missing = self.tmp / "does-not-exist-xyz"
        proc = self.run_wrap(
            [self.hls(), "--cwd", str(missing), "--lsp"], env=self.base_env())
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn("cwd", proc.stderr.decode("utf-8").lower())

    def test_minus_hls_missing_ghcd(self) -> None:
        lonely = self.tmp / "noprefix" / "bin"
        lonely.mkdir(parents=True, exist_ok=True)
        shutil.copy2(
            str(BINDIR_SRC / "haskell-language-server-wrapper"),
            str(lonely / "haskell-language-server-wrapper"),
        )
        proc = self.run_wrap(
            [str(lonely / "haskell-language-server-wrapper"), "--lsp"],
            env=self.base_env(),
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn("ghcd", proc.stderr.decode("utf-8").lower())

    # -- regression -----------------------------------------------------

    def test_regression_hls_symlink_names_identical(self) -> None:
        names = [self.hls(),
                 str(self.bindir / "haskell-language-server"),
                 str(self.bindir / "hls")]
        for flag in ("--numeric-version", "--version", "--test"):
            procs = [self.run_wrap([n, flag], env=self.base_env()) for n in names]
            for proc, name in zip(procs, names):
                self.assertEqual(
                    proc.returncode, 0,
                    "%s %s: %s" % (name, flag, proc.stderr.decode()),
                )
            self.assertEqual(procs[1].stdout, procs[0].stdout, flag)
            self.assertEqual(procs[2].stdout, procs[0].stdout, flag)

    def test_regression_ghc_probes_stable(self) -> None:
        env = self.base_env()
        first = [self.run_wrap([self.ghc(), f], env=env) for f in
                 ("--numeric-version", "--version", "--info", "--print-libdir")]
        other_cwd = self.tmp / "other-cwd"
        other_cwd.mkdir(exist_ok=True)
        second = [self.run_wrap([self.ghc(), f], env=env, cwd=str(other_cwd)) for f in
                  ("--numeric-version", "--version", "--info", "--print-libdir")]
        for a, b, flag in zip(first, second,
                              ("--numeric-version", "--version", "--info",
                               "--print-libdir")):
            self.assertEqual(a.returncode, 0, flag)
            self.assertEqual(b.stdout, a.stdout, flag)
        path_env = dict(env)
        path_env["PATH"] = str(self.bindir) + os.pathsep + path_env["PATH"]
        via_path = self.run_wrap(["ghc", "--numeric-version"], env=path_env)
        self.assertEqual(via_path.returncode, 0, via_path.stderr.decode())
        self.assertEqual(via_path.stdout, first[0].stdout)

    def test_regression_ghc_pkg_list_deterministic(self) -> None:
        env = self.base_env()
        first = self.run_wrap([self.ghc_pkg(), "list"], env=env)
        second = self.run_wrap([self.ghc_pkg(), "list"], env=env)
        self.assertEqual(first.returncode, 0, first.stderr.decode())
        self.assertEqual(second.stdout, first.stdout)

    def test_regression_cabal_forwarding_deterministic(self) -> None:
        self.reset_logs()
        env = self.base_env()
        first = self.run_wrap([self.cabal(), "build", "lib:demo"], env=env)
        self.assertEqual(first.returncode, 0, first.stderr.decode())
        logged_first = self.cabal_log.read_text(encoding="utf-8")
        self.cabal_log.unlink()
        second = self.run_wrap([self.cabal(), "build", "lib:demo"], env=env)
        self.assertEqual(second.returncode, 0, second.stderr.decode())
        self.assertEqual(
            self.cabal_log.read_text(encoding="utf-8"), logged_first)


if __name__ == "__main__":
    unittest.main()
