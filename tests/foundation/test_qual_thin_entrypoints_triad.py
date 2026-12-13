#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-008 thin-entrypoint triad (lane ``wt-qual-thin-entrypoints``).

Owned scope: ``scripts/_entrypoint_common.sh``, ``scripts/pixel.sh``,
``scripts/nofib.sh``, ``scripts/perf-wave.sh`` (this test file only).

* regression: the four scripts exist with the required shape
  (``#!/usr/bin/env bash`` + ``set -euo pipefail``, executable wrappers),
  ``shellcheck`` reports 0 warnings/errors, and the pre-change repo
  lacked the three wrappers (skipped when ``.git`` is absent).
* positive (+): ``--dry-run`` invocations across variants
  (``stock@HEAD normal``, ``stock-stable-ghc@HEAD optasm``,
  ``temurin-jar@HEAD normal``, ``nofib.sh temurin@HEAD fast``,
  ``nofib.sh llvm-pb@HEAD fast``, ``perf-wave.sh temurin@HEAD all``,
  ``perf-wave.sh llvm@HEAD warm``) resolve cleanly against stub
  toolchains with zero flag omissions and a valid ``@HEAD`` check.
* negative (-): wrong ``@<gitrev>``, unknown variant/way/speed/mode,
  insufficient mocked disk space, wrong-version ``--ghc-src``,
  wrong ``ghc-pkg``, missing Seatbelt profile/JDK, and stale
  ``.build`` markers all fail closed in preflight (exit != 0, clear
  stderr diagnostic, ZERO compiler/runner execution).
"""

from __future__ import annotations

import glob
import os
import shutil
import stat
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
WRAPPERS = ["pixel.sh", "nofib.sh", "perf-wave.sh"]
COMMON = "_entrypoint_common.sh"
PINNED_SHELLCHECK = (
    "/nix/store/5lr3z3mqgj186p8drycnnkxh7zs13kf0-shellcheck-0.11.0-bin"
    "/bin/shellcheck"
)


def resolve_shellcheck() -> str | None:
    """Nix-pinned shellcheck when present, else PATH, else any store copy."""
    if os.access(PINNED_SHELLCHECK, os.X_OK):
        return PINNED_SHELLCHECK
    found = shutil.which("shellcheck")
    if found:
        return found
    for cand in sorted(glob.glob("/nix/store/*shellcheck*-bin/bin/shellcheck")):
        if os.access(cand, os.X_OK):
            return cand
    return None


def run(cmd, cwd, env, timeout=180):
    """Run a command, capturing stdout/stderr separately."""
    return subprocess.run(
        cmd, cwd=str(cwd), env=env, capture_output=True, text=True,
        timeout=timeout, check=False)


INFO_BODY = """\
 ("Target platform","aarch64-apple-darwin")
 ("target os string","darwin")
 ("target arch string","aarch64")
 ("target word size in bits","64")
 ("RTS ways","thr")
 ("Have native code generator","YES")
 ("Have interpreter","YES")
 ("Unregisterised","NO")
 ("target has RTS linker","YES")
 ("GHC Dynamic","YES")
 ("GHC Profiled","NO")
 ("Debug on","NO")
 ("Support SMP","YES")
 ("Tables next to code","NO")
 ("Leading underscore","YES")
 ("LibDir","__LIBDIR__")
 ("Stage","2")
 ("Project version","9.14.1")
 ("Project Git commit id","")
"""

STUB_GHC = """#!/bin/sh
case "$1" in
  --info) printf '%s\\n' '__INFO__' ;;
  --numeric-version) echo "9.14.1" ;;
  --print-libdir) echo "__LIBDIR__" ;;
  *) echo "stub-ghc: unexpected $*" >&2; exit 1 ;;
esac
"""

STUB_GHC_PKG = """#!/bin/sh
if [ "$1" = "--version" ]; then
  echo "GHC package manager version __VERSION__"
  exit 0
fi
exit 0
"""


class Harness:
    """Hermetic stub toolchain + throwaway git repo for wrapper runs."""

    def __init__(self):
        self.tmp = Path(tempfile.mkdtemp(prefix="qual-entrypoints-"))
        self.bin = self.tmp / "bin"
        self.bin.mkdir()
        self.repo = self.tmp / "repo"
        self.repo.mkdir()
        (self.repo / "scripts").symlink_to(SCRIPTS, target_is_directory=True)
        self.build = self.tmp / "build"
        (self.build / "boot-archive").mkdir(parents=True)
        (self.build / "native-cli" / "bin").mkdir(parents=True)
        self._git_init()
        self.ghc_src = self.tmp / "ghc-src"
        self.make_ghc_src("9.14.1")
        self.libdir = self.tmp / "ghc-lib"
        self.libdir.mkdir()
        self.stub_ghc = self._write("ghc-9.14", STUB_GHC.replace(
            "__INFO__", INFO_BODY.replace("__LIBDIR__", str(self.libdir))
        ).replace("__LIBDIR__", str(self.libdir)))
        self.stub_ghc_pkg = self._write(
            "ghc-pkg", STUB_GHC_PKG.replace("__VERSION__", "9.14.1"))
        self.stub_make = self._write("make", "#!/bin/sh\nexit 0\n")
        self.stub_timeout = self._write("timeout-prog", "#!/bin/sh\nexit 0\n")
        for tool in ("opt", "llc", "clang", "wasmtime", "dotnet"):
            self._write(tool, "#!/bin/sh\nexit 0\n")
        self.jdk_temurin = self._make_jdk("jdk-temurin-25", "Temurin")
        self.jdk_graal = self._make_jdk("jdk-graalvm-25", "GraalVM")
        self.compiler_sb = self._make_profile("compiler.sb")
        self.runtime_sb = self._make_profile("runtime.sb")
        self._write_build_markers()
        self.head = self.git("rev-parse", "HEAD")

    def _write(self, name, body):
        path = self.bin / name
        path.write_text(body, encoding="utf-8")
        path.chmod(0o755)
        return path

    def _make_jdk(self, name, banner):
        jdk = self.tmp / name
        (jdk / "bin").mkdir(parents=True)
        java = jdk / "bin" / "java"
        java.write_text(
            "#!/bin/sh\n"
            f'if [ "$1" = "-version" ]; then echo "{banner} 25" >&2; exit 0; fi\n'
            "exit 0\n", encoding="utf-8")
        java.chmod(0o755)
        return jdk

    def _make_profile(self, name):
        path = self.tmp / name
        path.write_text("(version 1)\n(deny default)\n", encoding="utf-8")
        path.chmod(0o600)
        return path

    def _write_build_markers(self):
        (self.build / "boot-archive" / "validation-receipt.json").write_text(
            '{"commit": "pending"}\n', encoding="utf-8")
        compiler = self.build / "native-cli" / "bin" / \
            "canonical-multibackend-compile"
        compiler.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
        compiler.chmod(0o755)

    def make_ghc_src(self, version, where=None):
        """(Re)create a stub GHC source tree reporting `version`."""
        src = Path(where) if where else self.ghc_src
        if src.exists():
            shutil.rmtree(src)
        driver = src / "testsuite" / "driver"
        driver.mkdir(parents=True)
        (driver / "runtests.py").write_text("# stub driver\n",
                                            encoding="utf-8")
        (src / "testsuite" / "config").mkdir(parents=True)
        (src / "testsuite" / "config" / "ghc").write_text(
            "# stub config\n", encoding="utf-8")
        (src / "configure.ac").write_text(
            "AC_INIT([The Glorious Haskell Compilation System], "
            f"[{version}], [ghc-devs@haskell.org])\n", encoding="utf-8")
        (src / "VERSION").write_text(version + "\n", encoding="utf-8")
        return src

    def git(self, *args):
        env = dict(os.environ,
                   GIT_CONFIG_NOSYSTEM="1",
                   GIT_AUTHOR_NAME="t", GIT_AUTHOR_EMAIL="t@t",
                   GIT_COMMITTER_NAME="t", GIT_COMMITTER_EMAIL="t@t")
        proc = subprocess.run(
            ["git", "-c", "init.defaultBranch=main",
             "-c", "user.name=t", "-c", "user.email=t@t",
             *args], cwd=str(self.repo), env=env,
            capture_output=True, text=True, timeout=120, check=False)
        if proc.returncode != 0:
            raise AssertionError(f"git {' '.join(args)} failed: {proc.stderr}")
        return proc.stdout.strip()

    def _git_init(self):
        env = dict(os.environ,
                   GIT_CONFIG_NOSYSTEM="1",
                   GIT_AUTHOR_NAME="t", GIT_AUTHOR_EMAIL="t@t",
                   GIT_COMMITTER_NAME="t", GIT_COMMITTER_EMAIL="t@t")
        subprocess.run(["git", "init", "-q"], cwd=str(self.repo), env=env,
                       check=True, timeout=120)
        (self.repo / "README").write_text("harness\n", encoding="utf-8")
        subprocess.run(["git", "add", "-A"], cwd=str(self.repo), env=env,
                       check=True, timeout=120)
        subprocess.run(["git", "-c", "user.name=t", "-c", "user.email=t@t",
                        "commit", "-qm", "init"], cwd=str(self.repo), env=env,
                       check=True, timeout=120)

    def base_env(self):
        """Environment with the stub toolchain first on PATH."""
        env = dict(os.environ)
        env["PATH"] = str(self.bin) + os.pathsep + env.get("PATH", "")
        env["GHC_SRC"] = str(self.ghc_src)
        env["TEST_HC"] = str(self.stub_ghc)
        env["GHC_PKG"] = str(self.stub_ghc_pkg)
        env["TIMEOUT_PROG"] = str(self.stub_timeout)
        env["MAKE"] = str(self.stub_make)
        env["GHC_JVM_TEST_COMPILER_PROFILE"] = str(self.compiler_sb)
        env["GHC_JVM_TEST_RUNTIME_PROFILE"] = str(self.runtime_sb)
        env["JAVA_HOME"] = str(self.jdk_temurin)
        env["ENTRYPOINT_BUILD_ROOT"] = str(self.build)
        # This fixture supplies the old Java compiler and boot receipt.
        # Exercise that explicit route, including receipt tampering, after
        # Pixel and NoFib switched their default to the unified compiler.
        env["GHC_JVM_BACKEND_DRIVER"] = "java-compiler"
        env.pop("GHC_JVM_DEMO_CMD", None)
        return env

    def wrapper(self, name):
        return str(self.repo / "scripts" / name)

    def cleanup(self):
        shutil.rmtree(self.tmp, ignore_errors=True)


class RegressionTest(unittest.TestCase):
    """The four scripts exist, are shaped correctly, and are new."""

    def test_scripts_exist_and_executable(self):
        self.assertTrue((SCRIPTS / COMMON).is_file(), COMMON)
        for name in WRAPPERS:
            path = SCRIPTS / name
            self.assertTrue(path.is_file(), name)
            mode = os.stat(path).st_mode
            self.assertTrue(mode & stat.S_IXUSR, f"{name} missing owner exec bit")

    def test_shebang_and_strict_mode(self):
        for name in WRAPPERS + [COMMON]:
            lines = (SCRIPTS / name).read_text(
                encoding="utf-8").splitlines()
            self.assertGreater(len(lines), 2, name)
            self.assertEqual(lines[0], "#!/usr/bin/env bash", name)
        for name in WRAPPERS:
            lines = (SCRIPTS / name).read_text(
                encoding="utf-8").splitlines()
            self.assertIn("set -euo pipefail", lines, name)
        common_lines = (SCRIPTS / COMMON).read_text(
            encoding="utf-8").splitlines()
        self.assertIn(
            'if [[ "${BASH_SOURCE[0]}" == "${0}" ]]; then', common_lines,
            f"{COMMON} must refuse direct execution (sourced only)")

    def test_shellcheck_clean(self):
        shellcheck = resolve_shellcheck()
        self.assertIsNotNone(shellcheck, "no shellcheck available")
        assert shellcheck is not None
        proc = run([shellcheck, "-S", "warning",
                    str(SCRIPTS / COMMON),
                    *(str(SCRIPTS / name) for name in WRAPPERS)],
                   cwd=ROOT, env=dict(os.environ))
        self.assertEqual(proc.returncode, 0,
                         f"shellcheck failed:\n{proc.stdout}\n{proc.stderr}")
        self.assertEqual(proc.stdout.strip(), "",
                         f"shellcheck warnings:\n{proc.stdout}")

    def test_wrappers_are_new_files(self):
        if not (ROOT / ".git").exists():
            self.skipTest(".git absent: cannot compare pre-change tree")
        added = run(["git", "log", "--diff-filter=A", "--format=%P",
                     "-n", "1", "--", "scripts/pixel.sh"],
                    cwd=ROOT, env=dict(os.environ))
        base = (added.stdout.strip().split()[0]
                if added.returncode == 0 and added.stdout.strip()
                else "HEAD")
        for name in WRAPPERS:
            log = run(["git", "log", "--oneline", base, "--",
                       f"scripts/{name}"],
                      cwd=ROOT, env=dict(os.environ))
            self.assertEqual(log.stdout.strip(), "",
                             f"scripts/{name} predates this lane")
            show = run(["git", "show", f"{base}:scripts/{name}"],
                       cwd=ROOT, env=dict(os.environ))
            self.assertNotEqual(show.returncode, 0,
                                f"scripts/{name} exists at {base}")


class PositiveTest(unittest.TestCase):
    """--dry-run legs resolve cleanly with zero flag omissions."""

    def setUp(self):
        self.harness = Harness()

    def tearDown(self):
        self.harness.cleanup()

    def dry_run(self, script, args, env=None):
        h = self.harness
        proc = run([h.wrapper(script), *args, "--dry-run"],
                   cwd=h.repo, env=env or h.base_env())
        self.assertEqual(
            proc.returncode, 0,
            f"{script} {' '.join(args)} failed:\nSTDOUT:\n{proc.stdout}\n"
            f"STDERR:\n{proc.stderr}")
        return proc

    def test_pixel_stock_normal(self):
        h = self.harness
        proc = self.dry_run("pixel.sh", [f"stock@{h.head}", "normal"])
        self.assertIn("--target stock", proc.stdout)
        self.assertIn("--way normal", proc.stdout)
        self.assertIn("--only arith001", proc.stdout)
        self.assertIn("--ghc-src", proc.stdout)
        self.assertIn("--ghc-pkg", proc.stdout)
        self.assertIn("rev-ok:", proc.stderr)

    def test_pixel_stock_stable_ghc_optasm(self):
        h = self.harness
        proc = self.dry_run(
            "pixel.sh", [f"stock-stable-ghc@{h.head}", "optasm"])
        self.assertIn("--target stock-stable-ghc", proc.stdout)
        self.assertIn("--way optasm", proc.stdout)
        self.assertIn("--ghc-src", proc.stdout)

    def test_pixel_temurin_jar_normal(self):
        h = self.harness
        proc = self.dry_run(
            "pixel.sh", [f"temurin-jar@{h.head}", "normal"])
        self.assertIn("--target temurin-jar", proc.stdout)
        self.assertIn("--way normal", proc.stdout)
        self.assertIn("JAVA_HOME=", proc.stdout)
        self.assertIn("GHC_JVM_TEST_COMPILER_PROFILE=", proc.stdout)
        self.assertIn("GHC_JVM_TEST_RUNTIME_PROFILE=", proc.stdout)
        self.assertIn("GHC_JVM_NATIVE_PLAN_LEASED=1", proc.stdout)

    def test_nofib_temurin_fast(self):
        h = self.harness
        proc = self.dry_run("nofib.sh", [f"temurin@{h.head}", "fast"])
        self.assertIn("--jvm temurin", proc.stdout)
        self.assertIn("--speed fast", proc.stdout)

    def test_nofib_llvm_pb_fast(self):
        h = self.harness
        proc = self.dry_run("nofib.sh", [f"llvm-pb@{h.head}", "fast"])
        self.assertIn("--backend llvm-pb", proc.stdout)
        self.assertIn("--speed fast", proc.stdout)
        self.assertIn("--compiler", proc.stdout)
        self.assertIn("canonical-multibackend-compile", proc.stdout)

    def test_perf_wave_temurin_all(self):
        h = self.harness
        proc = self.dry_run("perf-wave.sh", [f"temurin@{h.head}", "all"])
        self.assertIn("--tier all", proc.stdout)
        self.assertIn("--mode cold", proc.stdout)
        self.assertIn("--mode warm", proc.stdout)
        self.assertIn("--jvm temurin", proc.stdout)
        self.assertIn("--budget-seconds", proc.stdout)

    def test_perf_wave_llvm_warm(self):
        h = self.harness
        proc = self.dry_run("perf-wave.sh", [f"llvm@{h.head}", "warm"])
        self.assertIn("--targets llvm-pb", proc.stdout)
        self.assertIn("--compiler", proc.stdout)

    def test_allow_no_git_outside_checkout(self):
        h = self.harness
        plain = h.tmp / "plain"
        plain.mkdir()
        proc = run([h.wrapper("pixel.sh"), f"stock@{h.head}", "normal",
                    "--dry-run", "--allow-no-git"],
                   cwd=plain, env=h.base_env())
        self.assertEqual(
            proc.returncode, 0,
            f"allow-no-git failed:\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}")
        self.assertIn("--target stock", proc.stdout)


class NegativeTest(unittest.TestCase):
    """Preflight failures close before any compiler/runner execution."""

    def setUp(self):
        self.harness = Harness()

    def tearDown(self):
        self.harness.cleanup()

    def assert_fail_closed(self, script, args, env, *needles):
        h = self.harness
        proc = run([h.wrapper(script), *args],
                   cwd=h.repo, env=env or h.base_env())
        self.assertNotEqual(
            proc.returncode, 0,
            f"{script} {' '.join(args)} unexpectedly passed:\n{proc.stdout}")
        combined = proc.stdout + proc.stderr
        self.assertNotIn("TEST_HC=", proc.stdout,
                         "runner executed despite preflight failure")
        self.assertNotIn("CMD: python3", proc.stdout,
                         "final command printed despite preflight failure")
        for needle in needles:
            self.assertIn(needle, combined,
                          f"missing diagnostic {needle!r}:\n{combined}")
        return proc

    def test_wrong_gitrev_refused(self):
        h = self.harness
        (h.repo / "second.txt").write_text("second\n", encoding="utf-8")
        h.git("add", "-A")
        h.git("commit", "-qm", "second")
        stale = h.head
        self.assert_fail_closed(
            "pixel.sh", [f"stock@{stale}", "normal"], None,
            "mismatch", "refusing BEFORE")
        self.assert_fail_closed(
            "pixel.sh", [f"stock@{'0' * 40}", "normal"], None,
            "unknown @<gitrev>", "HEAD")

    def test_unknown_variant_refused(self):
        h = self.harness
        self.assert_fail_closed(
            "pixel.sh", [f"nope-os@{h.head}", "normal"], None,
            "unknown variant")

    def test_clr_has_no_pixel_seam(self):
        h = self.harness
        self.assert_fail_closed(
            "pixel.sh", [f"clr@{h.head}", "normal"], None,
            "nofib.sh")

    def test_unknown_way_refused(self):
        h = self.harness
        self.assert_fail_closed(
            "pixel.sh", [f"stock@{h.head}", "turbo"], None,
            "unknown way")

    def test_unknown_speed_refused(self):
        h = self.harness
        self.assert_fail_closed(
            "nofib.sh", [f"temurin@{h.head}", "ludicrous"], None,
            "unknown speed")

    def test_unknown_mode_refused(self):
        h = self.harness
        self.assert_fail_closed(
            "perf-wave.sh", [f"temurin@{h.head}", "lukewarm"], None,
            "unknown mode")

    def test_low_disk_refused(self):
        h = self.harness
        df = h.bin / "df"
        df.write_text("#!/bin/sh\n"
                      "echo 'Filesystem 1024-blocks Used Available Capacity Mounted on'\n"
                      "echo '/dev/disk1 100 99990 10 99% /'\n",
                      encoding="utf-8")
        df.chmod(0o755)
        self.assert_fail_closed(
            "pixel.sh", [f"stock@{h.head}", "normal", "--dry-run"], None,
            "disk preflight")

    def test_wrong_ghc_src_version_refused(self):
        h = self.harness
        bad = h.make_ghc_src("9.9.1", where=h.tmp / "ghc-src-bad")
        env = h.base_env()
        env["GHC_SRC"] = str(bad)
        self.assert_fail_closed(
            "pixel.sh", [f"stock@{h.head}", "normal", "--dry-run"], env,
            "9.9.1", "9.14")

    def test_missing_ghc_src_driver_refused(self):
        h = self.harness
        bare = h.tmp / "ghc-src-bare"
        shutil.rmtree(bare, ignore_errors=True)
        (bare / "testsuite").mkdir(parents=True)
        (bare / "configure.ac").write_text(
            "AC_INIT([The Glorious Haskell Compilation System], "
            "[9.14.1], [ghc-devs@haskell.org])\n", encoding="utf-8")
        env = h.base_env()
        env["GHC_SRC"] = str(bare)
        self.assert_fail_closed(
            "pixel.sh", [f"stock@{h.head}", "normal", "--dry-run"], env,
            "runtests.py")

    def test_wrong_ghc_pkg_refused(self):
        h = self.harness
        bad_pkg = h.bin / "ghc-pkg-bad"
        bad_pkg.write_text(
            STUB_GHC_PKG.replace("__VERSION__", "9.8.4"), encoding="utf-8")
        bad_pkg.chmod(0o755)
        self.assert_fail_closed(
            "pixel.sh", [f"stock@{h.head}", "normal", "--dry-run",
                         "--ghc-pkg", str(bad_pkg)], None,
            "9.8.4", "9.14")

    def test_missing_profile_refused(self):
        h = self.harness
        env = h.base_env()
        del env["GHC_JVM_TEST_COMPILER_PROFILE"]
        self.assert_fail_closed(
            "pixel.sh", [f"temurin-jar@{h.head}", "normal", "--dry-run"],
            env, "GHC_JVM_TEST_COMPILER_PROFILE")

    def test_missing_jdk_refused(self):
        h = self.harness
        env = h.base_env()
        env["JAVA_HOME"] = "/nonexistent-jdk-25"
        env["PATH"] = str(h.bin) + os.pathsep + "/usr/bin:/bin"
        self.assert_fail_closed(
            "pixel.sh", [f"temurin-jar@{h.head}", "normal", "--dry-run"],
            env, "JAVA_HOME", "no bin/java", "temurin 25 JDK")

    def test_stale_build_refused(self):
        h = self.harness
        receipt = (h.build / "boot-archive" / "validation-receipt.json")
        jvm_dir = h.repo / "jvm"
        jvm_dir.mkdir()
        newer = jvm_dir / "new-source.txt"
        newer.write_text("changed\n", encoding="utf-8")
        old = 1000000000
        os.utime(receipt, (old, old))
        self.assert_fail_closed(
            "pixel.sh", [f"temurin-jar@{h.head}", "normal", "--dry-run"],
            None, "stale build")

    def test_ghc_builder_wrong_project_version_refused(self):
        h = self.harness
        bad = h.tmp / "ghc-builder-bad"
        (bad / "testsuite" / "driver").mkdir(parents=True)
        (bad / "testsuite" / "driver" / "runtests.py").write_text(
            "# stub\n", encoding="utf-8")
        (bad / "configure.ac").write_text(
            "AC_INIT([ghc-builder], [0.1.0], [t@t])\n",
            encoding="utf-8")
        (bad / "VERSION").write_text("9.8.4\n", encoding="utf-8")
        env = h.base_env()
        env["GHC_SRC"] = str(bad)
        self.assert_fail_closed(
            "pixel.sh", [f"stock-stable-ghc@{h.head}", "normal", "--dry-run"],
            env, "9.8.4", "9.14")

    def test_ghc_builder_without_version_refused(self):
        h = self.harness
        stub = h.tmp / "ghc-builder-no-version"
        (stub / "testsuite" / "driver").mkdir(parents=True)
        (stub / "testsuite" / "driver" / "runtests.py").write_text(
            "# stub\n", encoding="utf-8")
        (stub / "configure.ac").write_text(
            "AC_INIT([ghc-builder], [0.1.0], [t@t])\n",
            encoding="utf-8")
        env = h.base_env()
        env["GHC_SRC"] = str(stub)
        self.assert_fail_closed(
            "pixel.sh", [f"stock-stable-ghc@{h.head}", "normal", "--dry-run"],
            env, "ghc-builder", "VERSION")

    def test_stock_stable_ghc_builder_914_src_accepted(self):
        h = self.harness
        src914 = h.tmp / "ghc-builder-914"
        (src914 / "testsuite" / "driver").mkdir(parents=True)
        (src914 / "testsuite" / "driver" / "runtests.py").write_text(
            "# stub\n", encoding="utf-8")
        (src914 / "testsuite" / "config").mkdir(parents=True)
        (src914 / "testsuite" / "config" / "ghc").write_text(
            "# stub config\n", encoding="utf-8")
        (src914 / "configure.ac").write_text(
            "AC_INIT([ghc-builder], [0.1.0], [t@t])\n"
            'AC_ARG_WITH([project-version], [], [], [ProjectVersion="9.14"])\n',
            encoding="utf-8")
        (src914 / "VERSION").write_text("9.14\n", encoding="utf-8")
        env = h.base_env()
        env["GHC_SRC"] = str(src914)
        proc = subprocess.run(
            [h.wrapper("pixel.sh"), f"stock-stable-ghc@{h.head}", "normal",
             "--dry-run", "--", "--allow-foreign-testsuite"],
            cwd=str(h.repo), env=env, capture_output=True, text=True, timeout=30)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("--allow-foreign-testsuite", proc.stderr)
        self.assertIn(f"GHC_SRC={src914}", proc.stdout)

    def test_pixel_passes_commit_and_skip_perf_by_default(self):
        h = self.harness
        proc = subprocess.run(
            [h.wrapper("pixel.sh"), f"stock@{h.head}", "normal", "--dry-run"],
            cwd=str(h.repo), env=h.base_env(), capture_output=True, text=True, timeout=30)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn(f"--commit {h.head[:9]}", proc.stdout)
        self.assertIn("--skip-perf-tests", proc.stdout)

    def test_pixel_metrics_file_suppresses_skip_perf_tests(self):
        h = self.harness
        proc = subprocess.run(
            [h.wrapper("pixel.sh"), f"stock@{h.head}", "normal", "--dry-run",
             "--", "--metrics-file", str(h.tmp / "metrics.csv")],
            cwd=str(h.repo), env=h.base_env(), capture_output=True, text=True, timeout=30)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertNotIn("--skip-perf-tests", proc.stdout)
        self.assertIn("--metrics-file", proc.stdout)

    def test_producer_receipt_sha256_accepted_and_stale_refused(self):
        h = self.harness
        val_receipt = h.build / "boot-archive" / "validation-receipt.json"
        val_receipt.unlink()
        prod_receipt = (
            h.build / "boot-archive" / "boot-archive-producer-receipt.sha256")
        prod_receipt.write_text("0" * 64 + "\n", encoding="utf-8")
        proc = subprocess.run(
            [h.wrapper("pixel.sh"), f"temurin-jar@{h.head}", "normal", "--dry-run"],
            cwd=str(h.repo), env=h.base_env(), capture_output=True, text=True, timeout=30)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("boot-archive-producer-receipt.sha256", proc.stderr)
        jvm_dir = h.repo / "jvm"
        jvm_dir.mkdir(exist_ok=True)
        (jvm_dir / "newer.java").write_text("// newer\n", encoding="utf-8")
        os.utime(prod_receipt, (1000000000, 1000000000))
        proc2 = subprocess.run(
            [h.wrapper("pixel.sh"), f"temurin-jar@{h.head}", "normal", "--dry-run"],
            cwd=str(h.repo), env=h.base_env(), capture_output=True, text=True, timeout=30)
        self.assertNotEqual(proc2.returncode, 0)
        self.assertIn("stale build", proc2.stderr)


if __name__ == "__main__":
    unittest.main()
