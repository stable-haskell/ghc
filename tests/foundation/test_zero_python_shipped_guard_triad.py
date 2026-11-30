# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: zero-Python shipped toolchain guard (INV-COMP-006).

Scope is the *shipped* surface only: POSIX client wrappers
(``native-hs/ghcd/bin/*``), the drop-in installer
(``scripts/install_dropin_toolchain.sh``), the Java toolchain launcher
template (``scripts/jvm_java_toolchain.sh``), and the staged payload
templates in ``scripts/build_relocatable_archive.py`` (``SH_WRAPPER``,
``PKG_TOOL_WRAPPER``, ``BAT_WRAPPER``, ``RUNTIME_CONF``,
``SETTINGS_TEXT``). Build-time Python tooling (``scripts/*.py`` drivers,
``Makefile`` ``PYTHON`` recipes, CI/test-harness scripts such as
``run_nofib.py``) is explicitly allowed by INV-COMP-006 and is out of
scope here.

Regression: no shipped wrapper/installer/launcher template names a
Python interpreter in executable code, and no hardcoded
``/usr/bin/python*`` / ``/nix/store/*python*`` string appears anywhere
in the shipped payloads (comments included). Bare ``python`` is an
offender only in live code lines, mirroring the builder audit (policy
comments may name the rule).

Positive (+): the shipped ``ghc`` shim answers its local version probe,
and a staged ``SH_WRAPPER`` launcher resolves ``GHC_JVM_HOME`` and
forwards flags to launch-time ``java``, each in a single direct exec
while failing ``python``/``python3``/``python3.9`` interceptors sit
first on ``PATH`` with zero hits (sibling shims share the same
structure and are covered by the static scan).

Negative (-): a synthetic ``#!/usr/bin/env python3`` launcher, a bare
``exec python3`` wrapper line, and absolute ``/usr/bin/python3`` /
``/nix/store/*python*`` config entries are each refused deterministically
by the guard predicates (the same rules ``audit_tree`` enforces).
"""

from __future__ import annotations

import importlib.util
import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

# No bytecode writes: keeps the timed path to pure test work.
sys.dont_write_bytecode = True

ROOT = Path(__file__).resolve().parents[2]
BUILDER_SCRIPT = ROOT / "scripts" / "build_relocatable_archive.py"

SHIPPED_CODE_FILES = (
    ROOT / "native-hs" / "ghcd" / "bin" / "ghc",
    ROOT / "native-hs" / "ghcd" / "bin" / "ghc-pkg",
    ROOT / "native-hs" / "ghcd" / "bin" / "cabal",
    ROOT / "native-hs" / "ghcd" / "bin" / "haskell-language-server-wrapper",
    ROOT / "scripts" / "install_dropin_toolchain.sh",
    ROOT / "scripts" / "jvm_java_toolchain.sh",
)

# Absolute interpreter markers that must never appear anywhere in shipped
# payloads (comments included). Mirrors the builder denylist; the
# regression test asserts the two stay in sync.
ABSOLUTE_PYTHON_MARKERS = (
    "/usr/bin/python",
    "/usr/local/bin/python",
    "/opt/python",
    "/opt/homebrew",
    "/library/frameworks/python",
    "/library/python",
)

NIX_PYTHON_MARKER = "/nix/store"
SHIM_NAMES = ("python", "python3", "python3.9")


_BUILDER = None


def _load_builder():
    """Import the packager audit module once per process (timed path)."""
    global _BUILDER
    if _BUILDER is None:
        spec = importlib.util.spec_from_file_location(
            "build_relocatable_archive_shipped_guard", BUILDER_SCRIPT
        )
        assert spec is not None and spec.loader is not None
        mod = importlib.util.module_from_spec(spec)
        sys.modules["build_relocatable_archive_shipped_guard"] = mod
        spec.loader.exec_module(mod)
        _BUILDER = mod
    return _BUILDER


def _code_lines(text: str) -> str:
    """Live code lines: non-empty, comment lines stripped (sh + bat)."""
    kept = []
    for line in text.splitlines():
        stripped = line.strip()
        if not stripped:
            continue
        lowered = stripped.lower()
        if lowered.startswith("#") or lowered.startswith("rem "):
            continue
        kept.append(line)
    return "\n".join(kept)


def _code_has_python(text: str) -> bool:
    return "python" in _code_lines(text).lower()


def _absolute_markers(text: str) -> list[str]:
    lowered = text.lower()
    hits = [m for m in ABSOLUTE_PYTHON_MARKERS if m in lowered]
    for line in lowered.splitlines():
        stripped = line.strip()
        if stripped.startswith(("#", "rem ")):
            continue
        if NIX_PYTHON_MARKER in stripped and "python" in stripped:
            hits.append("/nix/store/*python*")
            break
    return hits


def launcher_errors(text: str, rel: str) -> list[str]:
    """Mirror of the ``audit_tree`` launcher check (same file, same rules).

    ``audit_tree`` refuses the launcher when ``python`` appears in any
    live code line or in the shebang line; this helper applies exactly
    that predicate so synthetic tamper cases are judged by the shipped
    rule without staging a full multi-second archive tree.
    """
    errors: list[str] = []
    code = _code_lines(text).lower()
    first = text.splitlines()[0] if text.splitlines() else ""
    if "python" in code or "python" in first:
        errors.append(
            "launcher depends on Python: %s (INV-COMP-006)" % rel
        )
    errors.extend(
        "absolute Python interpreter path %r in %s (INV-COMP-006)" % (m, rel)
        for m in _absolute_markers(text)
    )
    return errors


def _write_poisoned_shims(shimdir: Path, hits: Path) -> None:
    shimdir.mkdir(parents=True, exist_ok=True)
    for name in SHIM_NAMES:
        shim = shimdir / name
        shim.write_text(
            "#!/bin/sh\n"
            'echo "$0 $@" >> "%s"\n'
            'echo "poisoned python interceptor: $0" >&2\n'
            "exit 1\n" % hits,
            encoding="utf-8",
        )
        shim.chmod(0o755)
    hits.write_text("", encoding="utf-8")


def _write_fake_java(bindir: Path) -> None:
    bindir.mkdir(parents=True, exist_ok=True)
    probe = bindir / "java"
    probe.write_text(
        "#!/bin/sh\n"
        'echo "GHC_JVM_HOME=$GHC_JVM_HOME"\n'
        'for arg in "$@"; do echo "ARG:$arg"; done\n'
        "exit 0\n",
        encoding="utf-8",
    )
    probe.chmod(0o755)


def _poisoned_env(work: Path) -> tuple[dict, Path]:
    shimdir = work / "poison-shims"
    bindir = work / "fakebin"
    hits = work / "python-hits.log"
    _write_poisoned_shims(shimdir, hits)
    _write_fake_java(bindir)
    env = dict(os.environ)
    env["PATH"] = (
        str(shimdir) + os.pathsep + str(bindir)
        + os.pathsep + "/usr/bin" + os.pathsep + "/bin"
    )
    env.pop("JAVA_HOME", None)
    return env, hits


def _hit_count(hits: Path) -> int:
    if not hits.is_file():
        return 0
    return len(
        [line for line in hits.read_text(encoding="utf-8").splitlines()
         if line.strip()]
    )


class ShippedGuardRegression(unittest.TestCase):
    def test_shipped_wrappers_have_no_python_in_code(self) -> None:
        """Regression: shipped sh wrappers/installers name no interpreter."""
        builder = _load_builder()
        self.assertEqual(
            tuple(builder.FORBIDDEN_PYTHON_PATHS),
            ABSOLUTE_PYTHON_MARKERS,
            "guard denylist drifted from the builder audit",
        )
        offenders = []
        for path in SHIPPED_CODE_FILES:
            self.assertTrue(path.is_file(), "shipped file missing: %s" % path)
            text = path.read_text(encoding="utf-8")
            if _code_has_python(text):
                offenders.append(path.name)
            for marker in _absolute_markers(text):
                offenders.append("%s: %s" % (path.name, marker))
        self.assertEqual(offenders, [],
                         "python references in shipped code: %r" % offenders)

    def test_staged_payload_templates_have_no_python(self) -> None:
        """Regression: staged sh/bat/conf templates carry no interpreter."""
        builder = _load_builder()
        templates = {
            "SH_WRAPPER": builder.SH_WRAPPER,
            "PKG_TOOL_WRAPPER": builder.PKG_TOOL_WRAPPER,
            "BAT_WRAPPER": builder.BAT_WRAPPER,
            "RUNTIME_CONF": builder.RUNTIME_CONF.format(
                target="linux-x86_64", version="0.1.0"),
            "SETTINGS_TEXT": builder.SETTINGS_TEXT.format(
                target="linux-x86_64", version="0.1.0"),
        }
        offenders = []
        for name, text in templates.items():
            if _code_has_python(text):
                offenders.append(name)
            for marker in _absolute_markers(text):
                offenders.append("%s: %s" % (name, marker))
        self.assertEqual(offenders, [],
                         "python references in staged templates: %r"
                         % offenders)


class ShippedGuardPositive(unittest.TestCase):
    def test_shipped_shim_answers_under_failing_python_path(self) -> None:
        """Positive (+): the shipped ghc shim runs with zero shim hits."""
        # One direct exec (no parent shell): ghc-pkg/cabal/HLS share the
        # same shim structure and are covered by the static scan above.
        with tempfile.TemporaryDirectory(prefix="shipped-guard-pos-") as tmp:
            work = Path(tmp)
            env, hits = _poisoned_env(work)
            proc = subprocess.run(
                [str(SHIPPED_CODE_FILES[0]), "--numeric-version"],
                capture_output=True, text=True, timeout=30,
                env=env, cwd=str(work),
            )
            self.assertEqual(proc.returncode, 0,
                             "shim probe failed under poisoned PATH: "
                             + proc.stderr[-1000:])
            self.assertIn("9.14.1", proc.stdout,
                          "unexpected probe output: %r" % proc.stdout)
            self.assertEqual(_hit_count(hits), 0,
                             "poisoned python shims were invoked")

    def test_staged_launcher_resolves_prefix_without_python(self) -> None:
        """Positive (+): staged launcher finds prefix, forwards to java."""
        # One direct exec: the --version forward proves prefix resolution
        # (via the exported GHC_JVM_HOME) and flag forwarding; the local
        # --print-libdir branch shares the same prefix computation and is
        # covered by the static scan above.
        builder = _load_builder()
        with tempfile.TemporaryDirectory(prefix="shipped-guard-fwd-") as tmp:
            work = Path(tmp)
            prefix = work / "reloc prefix"
            bindir = prefix / "bin"
            bindir.mkdir(parents=True)
            launcher = bindir / "jvm-unknown-java25-ghc"
            launcher.write_text(builder.SH_WRAPPER, encoding="utf-8")
            launcher.chmod(0o755)
            env, hits = _poisoned_env(work)
            proc = subprocess.run(
                [str(launcher), "--version"],
                capture_output=True, text=True, timeout=30,
                env=env, cwd=str(work),
            )
            self.assertEqual(proc.returncode, 0,
                             "launcher forward failed: " + proc.stderr[-1000:])
            self.assertIn("GHC_JVM_HOME=%s" % prefix, proc.stdout,
                          "launcher did not export relocated prefix")
            self.assertIn("ARG:--version", proc.stdout,
                          "launcher did not forward flags to java")
            self.assertEqual(_hit_count(hits), 0,
                             "poisoned shims hit during launcher run")


class ShippedGuardNegative(unittest.TestCase):
    def test_python_shebang_launcher_refused(self) -> None:
        """Negative (-): a python-shebang launcher fails the guard."""
        leaked = "#!/usr/bin/env python3\nimport sys\nprint('fake')\n"
        errors = launcher_errors(leaked, "bin/jvm-unknown-java25-ghc")
        self.assertTrue(errors, "guard accepted a Python shebang launcher")
        self.assertTrue(any("python" in e.lower() for e in errors),
                        "refusal is not loud: %r" % errors)

    def test_bare_python3_exec_in_wrapper_refused(self) -> None:
        """Negative (-): a bare ``exec python3`` wrapper line is refused."""
        builder = _load_builder()
        leaked = builder.SH_WRAPPER.replace(
            'exec "$_java" \\', 'exec python3 "$_java" \\')
        self.assertIn("python3", leaked)
        errors = launcher_errors(leaked, "bin/jvm-unknown-java25-ghc")
        self.assertTrue(errors, "guard accepted exec python3 in a wrapper")
        self.assertTrue(any("python" in e.lower() for e in errors),
                        "refusal is not loud: %r" % errors)

    def test_absolute_python_paths_in_config_refused(self) -> None:
        """Negative (-): hardcoded interpreter paths fail the real audit."""
        builder = _load_builder()
        build_root = str(builder.ROOT)
        cases = (
            ("interpreter=/usr/bin/python3\n", "INV-COMP-006"),
            ("helper=/nix/store/abc123-python3-3.9/bin/python3\n",
             "non-relocatable absolute path"),
        )
        for snippet, must_mention in cases:
            with self.subTest(snippet=snippet.strip()):
                errors = builder._audit_text_leaks(
                    "runtime=relocatable\n" + snippet,
                    "libexec/ghc-jvm/runtime.conf", build_root)
                self.assertTrue(errors,
                                "audit accepted %r" % snippet.strip())
                self.assertTrue(
                    any(must_mention in e for e in errors),
                    "refusal misses %r: %r" % (must_mention, errors))


if __name__ == "__main__":
    unittest.main()
