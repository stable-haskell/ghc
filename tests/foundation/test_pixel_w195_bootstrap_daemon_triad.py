#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""w195-01 triad: pixel bootstrap wires BOTH daemon opt-in env keys.

Owned scope: ``scripts/pixel_remote_bootstrap.sh``,
``tests/foundation/test_pixel_w195_bootstrap_daemon_triad.py``.

Root cause (job-1610/job-1611): ``pixel_remote_bootstrap.sh`` exported
only ``GHC_JVM_USE_GHCD=1`` when ``DAEMON_MODE == "on"``, but
``scripts/run_upstream_runtests.py`` gates its per-run ``ManagedDaemon``
on ``ghc_daemon_lifecycle.daemon_enabled(env)``, which only honors
``GHC_USE_DAEMON``/``GHC_JVM_USE_DAEMON``. No managed daemon ever
started, while ``ghc_testsuite_compiler_adapter._ghcd_client_requested``
saw the pixel opt-in, probed a dead socket, and printed
``resident daemon unreachable; falling back to the cold compile`` to
stderr on every test (spurious stderr diffs + slow cold compiles).

* regression: the real bootstrap handoff (stub ``make``/``nix``/
  ``pixel.sh``) exports BOTH ``GHC_JVM_USE_DAEMON`` and
  ``GHC_JVM_USE_GHCD`` when ``DAEMON_MODE == "on"`` (failed pre-fix:
  only ``GHC_JVM_USE_GHCD`` was exported), and the exact pre-fix env
  shape is pinned as the daemon/client predicate mismatch.
* positive (+): daemon-on defaults to ``1``/``1``, explicit operator
  values pass through untouched, and the captured handoff env passes
  the real lifecycle smoke (``daemon_enabled`` true, socket validation
  clean) in agreement with the real adapter predicate.
* negative (-): ``--no-daemon`` exports neither key (both predicates
  false), and an explicit ``GHC_JVM_USE_DAEMON=0`` opt-out is honored.

w195-02 triad: ``graal-jar`` JAVA_HOME selection (job-1620 RCA).

Root cause (job-1620): ``pixel.sh`` resolves its JDK via
``entry_resolve_jdk graal``, which fails closed with
``is not a GraalVM JDK (need *graalvm*25*)`` when ``$JAVA_HOME`` points
at a non-Graal JDK. The default devShell exports a Temurin JAVA_HOME,
and ``remote_queue.py`` enters that shell before the bootstrap runs
(``nix develop --offline . -c bash -lc``, so ``$IN_NIX_SHELL`` is set);
bare-SSH mode re-enters the same Temurin shell via plain
``nix develop --offline --command``. Both paths handed a Temurin
JAVA_HOME to a graal-jar pixel run.

* regression: the exact job-1620 shapes (Temurin ``JAVA_HOME`` with
  ``IN_NIX_SHELL`` set, and Temurin ``JAVA_HOME`` in bare-SSH mode)
  hand a ``*graalvm*25*`` JDK with ``bin/java`` to ``pixel.sh``
  (pre-fix the Temurin path leaked through and ``pixel.sh`` refused
  it).
* positive (+): an explicit Graal ``JAVA_HOME`` is preserved even with
  an empty store glob, the ``temurin-jar`` lane passes its Temurin
  ``JAVA_HOME`` through untouched, and the Graal ``bin`` leads
  ``PATH`` in both modes.
* negative (-): a missing/broken GraalVM 25 JDK fails closed
  deterministically in both modes, while ``--dry-run`` stays hermetic
  (exit 0, no ``pixel.sh`` exec, no fail-closed).

w195-03 triad: ``PYTHON`` resolution under macOS ``path_helper``
reordering (job-1631 RCA).

Root cause (job-1631): ``remote_queue.py`` enters
``nix develop --offline . -c bash -lc``; macOS ``/etc/profile``
(``path_helper``) puts ``/usr/bin`` ahead of Nix store bins on
``PATH`` while ``PYTHONPATH`` points at ``/nix/store/*-python3.12-*/``
site-packages (Python 3.12 binary C-extensions like ``rpds.rpds``).
``pixel_remote_bootstrap.sh`` resolved ``PYTHON`` via a bare
``command -v python3``, picked Apple ``/usr/bin/python3`` (3.9), and
never passed ``PYTHON=`` to ``make prepare-demo-stage``
(``Makefile`` ``PYTHON ?= python3``), crashing with
``ModuleNotFoundError: No module named 'rpds.rpds'`` ->
``prepare-demo: validator python cannot import jsonschema``.

* regression: with a ``/usr/bin``-shaped ``python3`` preceding the Nix
  ``python3-3.12`` bin on ``PATH`` (the exact job-1631 order), the
  pre-fix lookup (``command -v python3``) selects ``/usr/bin`` while
  the fixed script selects the Nix ``python3``, prepends its ``bin/``
  to ``PATH``, exports ``PYTHON``, and passes ``PYTHON=<nix>`` to
  every stage ``make``.
* positive (+): an explicit ``PIXEL_PYTHON`` override wins over the
  Nix candidate, ``--dry-run`` reports the pinned ``PYTHON``, and
  with no Nix candidate the default is retained yet still pinned and
  passed to every stage ``make``.
* negative (-): a missing/non-executable ``PIXEL_PYTHON`` and a
  ``PATH`` with no ``python3`` at all fail closed deterministically.

Zero live SSH, zero live daemon, zero live JDK: the bootstrap script
runs for real against stub ``ghc-pkg``/``make``/``nix``/``timeout``
shims on ``PATH`` plus a stub ``pixel.sh`` that reports the env it was
exec'd with; ``PIXEL_GRAAL_JDK_STORE_GLOB`` points at fake
``*graalvm*25*``/``*temurin*`` store trees under ``tempfile``, and
``PIXEL_PYTHON_STORE_GLOB`` points at fake
``*python3-3.12*/bin/python3`` trees. The
lifecycle/adapter predicates are pure stdlib calls. Portable macOS +
Linux (tempfile repos, ``os.devnull`` git config, no platform
branches).

Goal 0037 cutover: jar lanes stage via production ``prepare-boot-archive-data``
then ``install-demo`` against a fresh stage1 ``exe:ghc`` + matched libdir
(never the retired Java compiler). The shared fixture
(``pixel_bootstrap_fixture.stage_env``/``make_stub``) supplies that matched
stub toolchain and the production make behaviour; each hard run uses an
independent fresh install prefix because an absolute explicit prior
non-empty install prefix now refuses. Native (non-jar) lanes are untouched.
"""

from __future__ import annotations

import os
import shutil
import stat
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
sys.path.insert(0, str(SCRIPTS))
sys.path.insert(0, str(Path(__file__).resolve().parent))

import ghc_daemon_lifecycle as lifecycle
import ghc_testsuite_compiler_adapter as adapter

try:
    from pixel_bootstrap_fixture import make_stub, stage_env
except ImportError:  # package-style run (tests.foundation.test_...)
    from tests.foundation.pixel_bootstrap_fixture import (
        make_stub, stage_env)

BOOTSTRAP_SH = SCRIPTS / "pixel_remote_bootstrap.sh"


def write_exe(path: Path, body: str) -> None:
    if path.name in ("make", "gmake"):
        body = make_stub(body)
    path.write_text(body, encoding="utf-8")
    path.chmod(path.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP)


def make_git_repo(root: Path) -> str:
    env = dict(os.environ, GIT_CONFIG_GLOBAL=os.devnull,
               GIT_CONFIG_SYSTEM=os.devnull)
    subprocess.run(["git", "init", "-q", "-b", "master", str(root)],
                   check=True, capture_output=True, env=env, timeout=60)
    # The bundle reset runs git clean. A real source checkout tracks
    # the files used for the compiler freshness check.
    stage_env(root.parent, root, {})
    subprocess.run(["git", "-C", str(root), "add", "native-hs", "frontend"],
                   check=True, capture_output=True, env=env, timeout=60)
    subprocess.run(["git", "-C", str(root), "-c", "user.name=t",
                    "-c", "user.email=t@t", "commit", "-q", "--allow-empty",
                    "-m", "init"], check=True, capture_output=True,
                   env=env, timeout=60)
    proc = subprocess.run(["git", "-C", str(root), "rev-parse", "HEAD"],
                          check=True, capture_output=True, text=True,
                          env=env, timeout=60)
    return proc.stdout.strip()


class DaemonWiringBase(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="w195-daemon-"))
        self.addCleanup(lambda: self._rmtree(self.tmp))
        self.repo = self.tmp / "checkout"
        self.repo.mkdir()
        make_git_repo(self.repo)
        self.src = self.tmp / "ghc-src"
        self.src.mkdir()
        (self.src / "VERSION").write_text("9.14.1\n", encoding="utf-8")
        self.bindir = self.tmp / "fakebin"
        self.bindir.mkdir()
        write_exe(self.bindir / "ghc-pkg",
                  "#!/bin/sh\necho 'Glorious Glasgow Haskell Compilation "
                  "System, version 9.14.1'\n")
        self.prefix = self.tmp / "prefix"
        self.install_prefix = self.tmp / "install-prefix"
        self._run_seq = 0

    @staticmethod
    def _rmtree(path: Path) -> None:
        for child in sorted(path.rglob("*"), reverse=True):
            try:
                if child.is_symlink():
                    child.unlink()
                elif child.is_file():
                    child.chmod(0o644)
                    child.unlink()
                elif child.is_dir():
                    child.rmdir()
            except OSError:
                pass
        try:
            path.rmdir()
        except OSError:
            pass

    def base_env(self) -> dict:
        env = dict(os.environ)
        env["PATH"] = str(self.bindir) + os.pathsep + env.get("PATH", "")
        env["GHC_SRC"] = str(self.src)
        env.pop("GHC_PKG", None)
        env["GIT_CONFIG_GLOBAL"] = os.devnull
        env["GIT_CONFIG_SYSTEM"] = os.devnull
        stage_env(self.tmp, self.repo, env)
        return env

    def _stub_handoff(self) -> dict:
        """Stub make/nix/timeout/pixel.sh; report the exec'd env."""
        stubbin = self.tmp / "stubbin"
        stubbin.mkdir(exist_ok=True)
        write_exe(stubbin / "make",
                  "#!/bin/sh\nexit 0\n")
        write_exe(stubbin / "nix",
                  "#!/bin/sh\n"
                  "while [ \"$1\" != \"--command\" ]; do shift; done\n"
                  "shift\nexec \"$@\"\n")
        # Portable `timeout` shim (macOS ships none): drop the seconds,
        # exec the remaining argv exactly like `timeout SECS cmd ...`.
        write_exe(stubbin / "timeout",
                  "#!/bin/sh\nshift\nexec \"$@\"\n")
        write_exe(self.tmp / "stub-pixel.sh",
                  "#!/bin/sh\n"
                  "echo \"SEEN_USE_DAEMON=${GHC_JVM_USE_DAEMON-unset}\"\n"
                  "echo \"SEEN_USE_GHCD=${GHC_JVM_USE_GHCD-unset}\"\n"
                  "echo \"SEEN_JAVA_HOME=${JAVA_HOME-unset}\"\n"
                  "echo \"SEEN_PATH=${PATH}\"\n"
                  "echo \"SEEN_PYTHON=${PYTHON-unset}\"\n"
                  "exit 0\n")
        env = self.base_env()
        env["PATH"] = str(stubbin) + os.pathsep + env["PATH"]
        env["PIXEL_SH"] = str(self.tmp / "stub-pixel.sh")
        env["MAKE_BIN"] = str(stubbin / "make")
        return env

    def run_handoff_raw(self, *argv: str, env: dict | None = None,
                        variant: str = "temurin-jar",
                        ) -> "subprocess.CompletedProcess[str]":
        if env is None:
            env = self._stub_handoff()
        self._run_seq += 1
        prefix = self.tmp / ("prefix-%d" % self._run_seq)
        install_prefix = self.tmp / ("install-prefix-%d" % self._run_seq)
        return subprocess.run(
            ["bash", str(BOOTSTRAP_SH),
             "--variant", variant, "--way", "normal",
             "--prefix", str(prefix),
             "--install-prefix", str(install_prefix),
             "--out-dir", "pixel-out/t", *argv],
            cwd=str(self.repo), env=env,
            capture_output=True, text=True, timeout=180)

    def run_handoff(self, *argv: str, env: dict | None = None,
                    variant: str = "temurin-jar") -> str:
        proc = self.run_handoff_raw(*argv, env=env, variant=variant)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        return proc.stdout

    @staticmethod
    def seen_env(stdout: str) -> dict:
        seen: dict = {}
        for line in stdout.splitlines():
            if line.startswith("SEEN_USE_DAEMON="):
                seen["GHC_JVM_USE_DAEMON"] = line.split("=", 1)[1]
            elif line.startswith("SEEN_USE_GHCD="):
                seen["GHC_JVM_USE_GHCD"] = line.split("=", 1)[1]
            elif line.startswith("SEEN_JAVA_HOME="):
                seen["JAVA_HOME"] = line.split("=", 1)[1]
            elif line.startswith("SEEN_PATH="):
                seen["PATH"] = line.split("=", 1)[1]
            elif line.startswith("SEEN_PYTHON="):
                seen["PYTHON"] = line.split("=", 1)[1]
        return seen


class DaemonWiringRegressionTest(DaemonWiringBase):
    """regression: job-1610/job-1611 daemon/client env mismatch."""

    def test_daemon_on_handoff_exports_both_keys(self) -> None:
        """Pre-fix this exported only GHC_JVM_USE_GHCD (ManagedDaemon
        never started); post-fix both keys travel to pixel.sh."""
        seen = self.seen_env(self.run_handoff())
        self.assertEqual(seen.get("GHC_JVM_USE_DAEMON"), "1")
        self.assertEqual(seen.get("GHC_JVM_USE_GHCD"), "1")

    def test_prefix_shape_is_the_1610_mismatch(self) -> None:
        """Pin the root cause shape: GHCD-only enables the adapter's
        embedded-client probe while the lifecycle gate stays cold, so
        every test paid the unreachable-daemon stderr + cold compile."""
        prefix_env = {"GHC_JVM_USE_GHCD": "1"}
        self.assertFalse(lifecycle.daemon_enabled(prefix_env),
                         "lifecycle gate must stay cold on the pre-fix shape")
        self.assertTrue(adapter._ghcd_client_requested(prefix_env),
                        "adapter probe must fire on the pre-fix shape")


class DaemonWiringPositiveTest(DaemonWiringBase):
    """+ daemon-on handoff agrees with the lifecycle + adapter contract."""

    def test_handoff_env_passes_lifecycle_smoke(self) -> None:
        """The exact predicates `run_upstream_runtests.py` uses agree:
        `daemon_enabled` (ManagedDaemon gate) and the adapter's
        `_ghcd_client_requested` are both true, and no pinned socket
        trips fail-closed validation."""
        seen = self.seen_env(self.run_handoff())
        env = {"GHC_JVM_USE_DAEMON": seen["GHC_JVM_USE_DAEMON"],
               "GHC_JVM_USE_GHCD": seen["GHC_JVM_USE_GHCD"]}
        self.assertTrue(lifecycle.daemon_enabled(env),
                        "ManagedDaemon gate must open on the fixed handoff")
        self.assertTrue(adapter._ghcd_client_requested(env))
        self.assertIsNone(lifecycle.validate_daemon_env(env))

    def test_explicit_operator_values_pass_through(self) -> None:
        env = self._stub_handoff()
        env["GHC_JVM_USE_DAEMON"] = "yes"
        env["GHC_JVM_USE_GHCD"] = "on"
        seen = self.seen_env(self.run_handoff(env=env))
        self.assertEqual(seen.get("GHC_JVM_USE_DAEMON"), "yes")
        self.assertEqual(seen.get("GHC_JVM_USE_GHCD"), "on")
        self.assertTrue(lifecycle.daemon_enabled(
            {"GHC_JVM_USE_DAEMON": "yes"}))


class DaemonWiringNegativeTest(DaemonWiringBase):
    """- daemon-off and explicit opt-outs stay cold deterministically."""

    def test_no_daemon_exports_neither_key(self) -> None:
        seen = self.seen_env(self.run_handoff("--no-daemon"))
        self.assertEqual(seen.get("GHC_JVM_USE_DAEMON"), "unset")
        self.assertEqual(seen.get("GHC_JVM_USE_GHCD"), "unset")
        cold = {"GHC_JVM_USE_DAEMON": "", "GHC_JVM_USE_GHCD": ""}
        self.assertFalse(lifecycle.daemon_enabled(cold))
        self.assertFalse(adapter._ghcd_client_requested(cold))

    def test_explicit_zero_opt_out_is_honored(self) -> None:
        env = self._stub_handoff()
        env["GHC_JVM_USE_DAEMON"] = "0"
        seen = self.seen_env(self.run_handoff(env=env))
        self.assertEqual(seen.get("GHC_JVM_USE_DAEMON"), "0")
        self.assertFalse(lifecycle.daemon_enabled(
            {"GHC_JVM_USE_DAEMON": "0", "GHC_JVM_USE_GHCD": "1"}))

    def test_reused_nonempty_install_prefix_refuses(self) -> None:
        """Goal 0037: a prior non-empty absolute install prefix must
        refuse (repeated positives use independent fresh prefixes);
        the first installed ``bin/ghc`` is left untouched."""
        self.run_handoff()
        prior = self.tmp / "install-prefix-1"
        installed = prior / "bin" / "ghc"
        self.assertTrue(installed.is_file())
        proc = subprocess.run(
            ["bash", str(BOOTSTRAP_SH),
             "--variant", "temurin-jar", "--way", "normal",
             "--prefix", str(self.tmp / "prefix-reuse"),
             "--install-prefix", str(prior),
             "--out-dir", "pixel-out/t"],
            cwd=str(self.repo), env=self._stub_handoff(),
            capture_output=True, text=True, timeout=180)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("fresh --install-prefix", proc.stderr)
        self.assertTrue(installed.is_file())


class GraalJarBase(DaemonWiringBase):
    """Shared fake-JDK scaffolding for the job-1620 graal-jar triad."""

    def make_jdk(self, name: str, with_java: bool = True) -> Path:
        """Create a fake ``<name>/bin/java`` store JDK (or a broken dir
        without ``bin/java`` when ``with_java`` is false)."""
        jdk = self.tmp / name
        (jdk / "bin").mkdir(parents=True, exist_ok=True)
        if with_java:
            write_exe(jdk / "bin" / "java",
                      "#!/bin/sh\necho 'openjdk version \"25\"'\n")
        return jdk

    def graal_env(self, *, in_nix_shell: bool,
                  java_home: Path | None,
                  graal_store: Path | None,
                  broken_java: bool = False) -> dict:
        """Deterministic job-1620-shaped env: explicit ``IN_NIX_SHELL``
        presence, explicit ``JAVA_HOME``, and a store dir holding (or
        missing) the fake GraalVM 25 JDK."""
        if graal_store is not None:
            graal_store.mkdir(parents=True, exist_ok=True)
            self.make_jdk(str(graal_store / "fake-graalvm-25"),
                          with_java=not broken_java)
            glob = str(graal_store / "*graalvm*25*")
        else:
            empty = self.tmp / "empty-store"
            empty.mkdir(parents=True, exist_ok=True)
            glob = str(empty / "*graalvm*25*")
        env = self._stub_handoff()
        if in_nix_shell:
            env["IN_NIX_SHELL"] = "impure"
        else:
            env.pop("IN_NIX_SHELL", None)
        if java_home is None:
            env.pop("JAVA_HOME", None)
        else:
            env["JAVA_HOME"] = str(java_home)
        env["PIXEL_GRAAL_JDK_STORE_GLOB"] = glob
        return env

    def run_graal_raw(self, env: dict,
                      *argv: str) -> "subprocess.CompletedProcess[str]":
        return self.run_handoff_raw(*argv, env=env, variant="graal-jar")

    def assert_graal_selected(self, stdout: str, graal_jdk: Path) -> dict:
        """The handoff ``pixel.sh`` sees must be the pinned GraalVM 25
        JDK: path matches ``*graalvm*25*`` (the ``entry_resolve_jdk``
        gate), carries ``bin/java``, and its ``bin`` leads ``PATH``."""
        seen = self.seen_env(stdout)
        self.assertEqual(seen.get("JAVA_HOME"), str(graal_jdk))
        self.assertIn("graalvm", seen.get("JAVA_HOME", "").lower())
        self.assertTrue(os.access(
            Path(seen["JAVA_HOME"]) / "bin" / "java", os.X_OK))
        first = seen.get("PATH", "").split(os.pathsep)[0]
        self.assertEqual(first, str(graal_jdk / "bin"))
        return seen


class GraalJarRegressionTest(GraalJarBase):
    """regression: the exact job-1620 Temurin-contamination shapes."""

    def test_contaminated_nix_shell_resolves_graal(self) -> None:
        """Pre-fix this leaked the outer Temurin ``JAVA_HOME``
        straight into the direct handoff, and ``pixel.sh`` refused it
        with ``is not a GraalVM JDK``; post-fix the pinned store JDK
        wins."""
        temurin = self.make_jdk("fake-temurin-bin-25.0.3")
        store = self.tmp / "graal-store-shell"
        env = self.graal_env(in_nix_shell=True, java_home=temurin,
                             graal_store=store)
        proc = self.run_graal_raw(env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assert_graal_selected(
            proc.stdout, store / "fake-graalvm-25")

    def test_bare_ssh_mode_resolves_graal_inside_shell(self) -> None:
        """Bare mode re-enters the default (Temurin) devShell via
        ``nix develop --offline --command``; the Graal JDK must be
        re-exported *inside* that shell, not just in the outer env."""
        temurin = self.make_jdk("fake-temurin-bin-25.0.3")
        store = self.tmp / "graal-store-bare"
        env = self.graal_env(in_nix_shell=False, java_home=temurin,
                             graal_store=store)
        proc = self.run_graal_raw(env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assert_graal_selected(
            proc.stdout, store / "fake-graalvm-25")


class GraalJarPositiveTest(GraalJarBase):
    """+ valid graal-jar inputs select GraalVM 25; neighbors untouched."""

    def test_explicit_graal_java_home_preserved_with_empty_store(self) -> None:
        """A deliberate Graal ``JAVA_HOME`` wins even when the store
        glob matches nothing (boundary: operator override, no store)."""
        graal = self.make_jdk("operator-graalvm-25")
        env = self.graal_env(in_nix_shell=True, java_home=graal,
                             graal_store=None)
        proc = self.run_graal_raw(env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assert_graal_selected(proc.stdout, graal)

    def test_temurin_variant_passthrough_unchanged(self) -> None:
        """The ``temurin-jar`` lane keeps its Temurin ``JAVA_HOME``
        byte-for-byte under the same contamination (no Graal logic may
        touch non-Graal variants)."""
        temurin = self.make_jdk("fake-temurin-bin-25.0.3")
        env = self._stub_handoff()
        env["IN_NIX_SHELL"] = "impure"
        env["JAVA_HOME"] = str(temurin)
        proc = self.run_handoff_raw(env=env, variant="temurin-jar")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        seen = self.seen_env(proc.stdout)
        self.assertEqual(seen.get("JAVA_HOME"), str(temurin))

    def test_graal_bin_leads_path_in_both_modes(self) -> None:
        """``PATH`` carries the selected Graal ``bin`` first whether
        the handoff is direct (nested shell) or re-entered (bare SSH)."""
        temurin = self.make_jdk("fake-temurin-bin-25.0.3")
        for in_nix_shell in (True, False):
            with self.subTest(in_nix_shell=in_nix_shell):
                store = self.tmp / ("graal-store-path-%s" % in_nix_shell)
                env = self.graal_env(in_nix_shell=in_nix_shell,
                                     java_home=temurin,
                                     graal_store=store)
                proc = self.run_graal_raw(env)
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assert_graal_selected(
                    proc.stdout, store / "fake-graalvm-25")


class GraalJarNegativeTest(GraalJarBase):
    """- missing/broken GraalVM 25 fails closed; dry-run stays hermetic."""

    def test_missing_graal_fails_closed_under_contamination(self) -> None:
        """No store JDK + Temurin ``JAVA_HOME`` + nested shell must
        refuse deterministically, never hand Temurin to ``pixel.sh``."""
        temurin = self.make_jdk("fake-temurin-bin-25.0.3")
        env = self.graal_env(in_nix_shell=True, java_home=temurin,
                             graal_store=None)
        proc = self.run_graal_raw(env)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("no GraalVM 25 JDK", proc.stderr)

    def test_broken_graal_fails_closed_bare(self) -> None:
        """Adversarial: a store dir matching ``*graalvm*25*`` *without*
        ``bin/java`` is skipped, and bare mode still fails closed."""
        temurin = self.make_jdk("fake-temurin-bin-25.0.3")
        store = self.tmp / "graal-store-broken"
        env = self.graal_env(in_nix_shell=False, java_home=temurin,
                             graal_store=store, broken_java=True)
        proc = self.run_graal_raw(env)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("no GraalVM 25 JDK", proc.stderr)

    def test_missing_graal_dry_run_stays_hermetic(self) -> None:
        """``--dry-run`` never fails closed and never execs
        ``pixel.sh``/``nix``: exit 0 with the graal handoff line in
        both modes."""
        temurin = self.make_jdk("fake-temurin-bin-25.0.3")
        for in_nix_shell in (True, False):
            with self.subTest(in_nix_shell=in_nix_shell):
                env = self.graal_env(in_nix_shell=in_nix_shell,
                                     java_home=temurin,
                                     graal_store=None)
                proc = self.run_graal_raw(env, "--dry-run")
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn("graal-jar@", proc.stdout)


class PythonResolutionBase(DaemonWiringBase):
    """Shared fake-Apple/fake-Nix python scaffolding (job-1631)."""

    def make_pythons(self) -> tuple:
        """Create a ``/usr/bin``-shaped python3 and a Nix python3.12.

        The Apple-shaped dir is deliberately named without ``python3``
        (``fake-usrbin``) so the fixed PATH scan skips it exactly as it
        skips the real ``/usr/bin``; the Nix dir carries a
        ``*python3-3.12*/bin`` shape. Both are ``exit 0`` shims: the
        bootstrap only probes ``-x`` and ``-c`` (tolerated via
        ``|| true``) before the stubbed handoff.
        """
        usrbin = self.tmp / "fake-usrbin"
        usrbin.mkdir(parents=True, exist_ok=True)
        write_exe(usrbin / "python3", "#!/bin/sh\nexit 0\n")
        nixbindir = (self.tmp / "fake-nix-store"
                     / "abc-python3-3.12" / "bin")
        nixbindir.mkdir(parents=True, exist_ok=True)
        write_exe(nixbindir / "python3", "#!/bin/sh\nexit 0\n")
        return usrbin, nixbindir

    def python_env(self, *, in_nix_shell: bool = True,
                   include_nix: bool = True,
                   store_glob: str | None = "default",
                   pixel_python: str | None = None,
                   scrub_real_pythons: bool = True) -> tuple:
        """Hermetic job-1631 env: ``usrbin`` precedes Nix on ``PATH``.

        Returns ``(env, usr_py, nix_py, capture)`` where ``capture``
        records every stub-``make`` argv line. Real ``*python3*``
        ``PATH`` entries are scrubbed so the fake Nix candidate (or
        its absence) decides deterministically under any outer env.
        """
        usrbin, nixbindir = self.make_pythons()
        usr_py = usrbin / "python3"
        nix_py = nixbindir / "python3"
        capture = self.tmp / "make-capture.txt"
        capture.write_text("", encoding="utf-8")
        env = self._stub_handoff()
        stubbin = self.tmp / "stubbin"
        write_exe(stubbin / "make",
                  "#!/bin/sh\n"
                  "echo \"$@\" >> \"${MAKE_CAPTURE}\"\n"
                  "exit 0\n")
        env["MAKE_CAPTURE"] = str(capture)
        rest = [p for p in env["PATH"].split(os.pathsep)
                if p != str(stubbin)]
        if scrub_real_pythons:
            rest = [p for p in rest if "python3" not in p]
        path = [str(stubbin), str(usrbin)]
        if include_nix:
            path.append(str(nixbindir))
        env["PATH"] = os.pathsep.join(path + rest)
        if in_nix_shell:
            env["IN_NIX_SHELL"] = "impure"
        else:
            env.pop("IN_NIX_SHELL", None)
        if store_glob == "default":
            env["PIXEL_PYTHON_STORE_GLOB"] = str(nix_py)
        elif store_glob is not None:
            env["PIXEL_PYTHON_STORE_GLOB"] = store_glob
        else:
            env.pop("PIXEL_PYTHON_STORE_GLOB", None)
        if pixel_python is not None:
            env["PIXEL_PYTHON"] = pixel_python
        else:
            env.pop("PIXEL_PYTHON", None)
        return env, usr_py, nix_py, capture

    def captured_make_lines(self, capture) -> list:
        return [ln for ln in capture.read_text(encoding="utf-8")
                .splitlines() if ln.strip()]

    def assert_all_makes_pinned(self, capture, python: str) -> list:
        """Every production stage ``make`` must carry the explicit
        ``PYTHON=`` pin, in order: ``prepare-boot-archive-data``
        then ``install-demo`` (Goal 0037; no legacy stage targets)."""
        lines = self.captured_make_lines(capture)
        self.assertGreaterEqual(
            len(lines), 2,
            "expected both production stage makes "
            "(prepare-boot-archive-data, install-demo) to run; got %r"
            % (lines,))
        for line in lines:
            self.assertIn("PYTHON=%s" % python, line,
                          "stage make lost the PYTHON pin: %r" % (line,))
        tokens = {t.split("=", 1)[0] for line in lines
                  for t in line.split()}
        legacy = {"prepare-demo-stage", "prepare-boot-archive",
                  "rts-build-fast", "validator-build-fast",
                  "compiler-build-fast", "install-native-envelope",
                  "install-native-cli", "native-jar-build",
                  "supervisor-build",
                  "install-native-command-mint-receipt"}
        self.assertFalse(tokens & legacy,
                         "legacy stage targets ran: %r" % (tokens & legacy,))
        boot = next(i for i, ln in enumerate(lines)
                    if "prepare-boot-archive-data" in ln.split())
        install = next(i for i, ln in enumerate(lines)
                       if "install-demo" in ln.split())
        self.assertLess(boot, install,
                        "install-demo must follow prepare-boot-archive-data")
        return lines


class PythonResolutionRegressionTest(PythonResolutionBase):
    """regression: the exact job-1631 ``/usr/bin``-before-nix order."""

    def test_usrbin_before_nix_selects_nix_python(self) -> None:
        """Pre-fix ``command -v python3`` picks the Apple-shaped shim;
        post-fix the script selects Nix, prepends its ``bin/`` to
        ``PATH``, exports ``PYTHON``, and pins every stage ``make``."""
        env, usr_py, nix_py, capture = self.python_env()
        probe = subprocess.run(
            ["bash", "-c", "command -v python3"],
            env=env, capture_output=True, text=True, timeout=60)
        self.assertEqual(probe.stdout.strip(), str(usr_py),
                         "test setup must reproduce the job-1631 order: "
                         "plain lookup hits /usr/bin first")
        proc = self.run_handoff_raw(env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("selected Nix PYTHON=", proc.stderr)
        seen = self.seen_env(proc.stdout)
        self.assertEqual(seen.get("PYTHON"), str(nix_py))
        first = seen.get("PATH", "").split(os.pathsep)[0]
        self.assertEqual(first, str(nix_py.parent),
                         "Nix python bin/ must lead PATH for validator "
                         "subprocesses")
        self.assert_all_makes_pinned(capture, str(nix_py))


class PythonResolutionPositiveTest(PythonResolutionBase):
    """+ explicit override, dry-run report, and no-candidate fallback."""

    def test_pixel_python_override_wins_over_nix(self) -> None:
        """A deliberate ``PIXEL_PYTHON`` wins even when the Nix
        candidate exists (boundary: operator override, store present),
        and its ``bin/`` leads ``PATH``."""
        override_bindir = self.tmp / "operator-python" / "bin"
        override_bindir.mkdir(parents=True, exist_ok=True)
        write_exe(override_bindir / "python3", "#!/bin/sh\nexit 0\n")
        env, _, _, capture = self.python_env(
            pixel_python=str(override_bindir / "python3"))
        proc = self.run_handoff_raw(env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        seen = self.seen_env(proc.stdout)
        self.assertEqual(seen.get("PYTHON"),
                         str(override_bindir / "python3"))
        first = seen.get("PATH", "").split(os.pathsep)[0]
        self.assertEqual(first, str(override_bindir))
        self.assert_all_makes_pinned(
            capture, str(override_bindir / "python3"))

    def test_dry_run_reports_pinned_python(self) -> None:
        """``--dry-run`` stays hermetic (exit 0, no ``pixel.sh`` exec)
        and reports the pinned Nix ``PYTHON=`` line."""
        env, _, nix_py, _ = self.python_env()
        proc = self.run_handoff_raw("--dry-run", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("PYTHON=%s" % nix_py, proc.stdout)

    def test_no_nix_candidate_retains_default_pinned(self) -> None:
        """With no Nix candidate anywhere (empty store glob), the
        ``/usr/bin``-shaped default is retained yet still exported and
        passed to every stage ``make`` (no silent unpinned call)."""
        empty = self.tmp / "empty-store"
        empty.mkdir(parents=True, exist_ok=True)
        env, usr_py, _, capture = self.python_env(
            include_nix=False,
            store_glob=str(empty / "*python3-3.12*"))
        proc = self.run_handoff_raw(env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        seen = self.seen_env(proc.stdout)
        self.assertEqual(seen.get("PYTHON"), str(usr_py))
        self.assert_all_makes_pinned(capture, str(usr_py))


class PythonResolutionNegativeTest(PythonResolutionBase):
    """- corrupt/missing interpreter inputs fail closed, never silently."""

    def test_missing_pixel_python_fails_closed(self) -> None:
        """``PIXEL_PYTHON`` at a missing path refuses deterministically
        instead of running stages under the wrong interpreter."""
        env, _, _, _ = self.python_env(
            pixel_python=str(self.tmp / "no-such-python3"))
        proc = self.run_handoff_raw(env=env)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("PIXEL_PYTHON", proc.stderr)

    def test_non_executable_pixel_python_fails_closed(self) -> None:
        """Adversarial: a non-executable ``PIXEL_PYTHON`` file (or a
        directory, which ``-x`` alone would accept) is refused."""
        plain = self.tmp / "not-executable-python3"
        plain.write_text("not an interpreter\n", encoding="utf-8")
        for bad in (str(plain), str(self.tmp)):
            with self.subTest(bad=bad):
                env, _, _, _ = self.python_env(pixel_python=bad)
                proc = self.run_handoff_raw(env=env)
                self.assertNotEqual(proc.returncode, 0)
                self.assertIn("PIXEL_PYTHON", proc.stderr)

    def test_no_python3_anywhere_fails_closed(self) -> None:
        """With no ``python3`` on ``PATH`` and an empty store glob, the
        script fails ``no python3 on PATH`` instead of staging."""
        env, _, _, _ = self.python_env(include_nix=False,
                                       store_glob=None)
        tools = self.tmp / "tools"
        tools.mkdir(parents=True, exist_ok=True)
        for name in ("git", "bash", "mkdir", "chmod", "ln", "dirname",
                     "cat", "rm", "sh"):
            target = shutil.which(name)
            if target and target != str(tools / name):
                try:
                    os.symlink(target, tools / name)
                except FileExistsError:
                    pass
        stubbin = self.tmp / "stubbin"
        bindir = self.tmp / "fakebin"
        sep = os.pathsep
        env["PATH"] = sep.join([str(stubbin), str(tools), str(bindir)])
        empty = self.tmp / "empty-store-no-py"
        empty.mkdir(parents=True, exist_ok=True)
        env["PIXEL_PYTHON_STORE_GLOB"] = (
            str(empty / "*python3-3.12*"))
        env.pop("PIXEL_PYTHON", None)
        bash_bin = shutil.which("bash") or "bash"
        proc = subprocess.run(
            [bash_bin, str(BOOTSTRAP_SH),
             "--variant", "temurin-jar", "--way", "normal",
             "--prefix", str(self.prefix),
             "--install-prefix", str(self.install_prefix),
             "--out-dir", "pixel-out/t"],
            cwd=str(self.repo), env=env,
            capture_output=True, text=True, timeout=180)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("no python3 on PATH", proc.stderr)


if __name__ == "__main__":
    unittest.main()
