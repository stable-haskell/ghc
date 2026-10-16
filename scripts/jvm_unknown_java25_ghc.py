#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""jvm-unknown-java25-ghc: source-to-executable-JAR demo driver (Goal 0028 demo).

Target UX::

    $ jvm-unknown-java25-ghc Main.hs
    Compiling Main.hs
    Linking Main.jar
    $ java -jar Main.jar
    Hello JVM!

This is a thin installed wrapper: it validates the documented usage
subset, locates the install tree, refuses non-25 JDKs, and delegates
the pipeline -- pinned GHC frontend (``ghc-jvm-frontend --jstg-out``)
-> JSTG v2 validator (``jstg2``, unskippable) -> compiler
(``ghcjvm.compiler.Main --require-entry``) -> executable assembly --
to the shared driver. It contains no second pipeline orchestration:
no frontend/validator/compiler/assembly steps, no build_env/step
duplicates, no boot-library handling.

Assumed shared seam (integrator-owned ``scripts/ghc_jvm.py``)::

    def executable_command(rest: list[str]) -> int: ...

``rest`` is this driver's full argument list, prog name excluded
(e.g. ``["Main.hs", "-o", "Main.jar"]``). The operation discovers its
tools lazily from ``GHC_JVM_HOME``-or-prefix, enforces the same
documented subset, runs the full pipeline, and returns the exit status
below. The wrapper's own checks are fail-closed usage gates; the
shared operation is authoritative.

Resource discovery: ``GHC_JVM_HOME`` when set, else the install prefix
above this script (``<prefix>/bin`` -> ``<prefix>``). The shared
driver loads from ``<home>/libexec/ghc-jvm/ghc_jvm.py``. When
``GHC_JVM_HOME`` is unset and the install-layout file is absent, the
checkout sibling ``scripts/ghc_jvm.py`` is also accepted (dev
convenience only; a set ``GHC_JVM_HOME`` never falls back).

``--help`` and ``--version`` use only the standard library and work
with no git checkout, no install tree, and no JDK. Every other import
is lazy.

Documented subset (v1): exactly one existing ``.hs`` file. Module and
entry shape are decided by the pinned frontend and the recorded entry,
never by header sniffing here; anything else fails closed with exit 2.

Exit status: 0 success; 1 frontend failed; 2 usage/unsupported option/
missing resource; 3 validator refused; 4 compiler failed; 5 assembly
failed; 6 a step timed out. The wrapper itself returns only 0 or 2;
1/3/4/5/6 come from the shared operation.
"""
from __future__ import annotations

import argparse
import os
import subprocess
import sys
from pathlib import Path

# No sibling imports here: --help/--version must work with no git/checkout.

PROG = "jvm-unknown-java25-ghc"
TARGET = "jvm-unknown-java25"
DRIVER_VERSION = "jvm-unknown-java25-ghc 0.1 (target jvm-unknown-java25, profile: pinned GHC 9.14 + Temurin 25)"
TIMEOUT = 1800

REQUIRED_JAVA_MAJOR = "25"


def install_home() -> Path:
    """Install prefix: GHC_JVM_HOME wins, else <prefix>/bin/<cmd>."""
    env = os.environ.get("GHC_JVM_HOME")
    if env:
        return Path(env)
    return Path(__file__).resolve().parents[1]


def find_shared(home: Path) -> Path | None:
    """Locate the shared driver without importing anything.

    ``GHC_JVM_HOME`` selects its tree strictly; the checkout sibling is
    only a fallback when ``GHC_JVM_HOME`` is unset.
    """
    candidates = [home / "libexec" / "ghc-jvm" / "ghc_jvm.py"]
    if not os.environ.get("GHC_JVM_HOME"):
        candidates.append(Path(__file__).resolve().parent / "ghc_jvm.py")
    for candidate in candidates:
        if candidate.is_file():
            return candidate
    return None


def load_shared(path: Path):
    """Import the integrator-owned shared driver from the install tree.

    Its directory goes on ``sys.path`` first so its own sibling imports
    (procgroup, agent_env, ...) resolve inside the install tree.
    """
    import importlib.util

    parent = str(path.parent)
    if parent not in sys.path:
        sys.path.insert(0, parent)
    previous = sys.modules.get("ghc_jvm")
    try:
        spec = importlib.util.spec_from_file_location("ghc_jvm", path)
        if spec is None or spec.loader is None:
            raise ImportError(f"cannot load module spec from {path}")
        module = importlib.util.module_from_spec(spec)
        sys.modules["ghc_jvm"] = module
        spec.loader.exec_module(module)
    except BaseException:
        if previous is None:
            sys.modules.pop("ghc_jvm", None)
        else:
            sys.modules["ghc_jvm"] = previous
        raise
    return module


def java_exe() -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / "java") if home else "java"


def check_java25() -> tuple[str, str | None]:
    """Return (java, error). The pinned profile is Java 25; refuse others.

    Standard library only: this runs before any shared import so the
    refusal never depends on the toolchain.
    """
    exe = java_exe()
    try:
        r = subprocess.run([exe, "-version"], capture_output=True,
                           text=True, timeout=60)
    except (OSError, subprocess.TimeoutExpired):
        return exe, f"{exe} is not runnable; set JAVA_HOME to pinned Temurin 25"
    out = (r.stderr or "") + (r.stdout or "")
    if f'"{REQUIRED_JAVA_MAJOR}' not in out and f" {REQUIRED_JAVA_MAJOR}." not in out \
            and f" {REQUIRED_JAVA_MAJOR}\n" not in out and "25." not in out:
        first = next((ln for ln in out.splitlines() if ln.strip()), "no version output")
        return exe, f"requires Java 25 (got: {first.strip()}); refusing other JDKs"
    return exe, None


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(prog=PROG,
                                     description="Compile Haskell source to an "
                                     f"executable JAR (target {TARGET}).")
    parser.add_argument("source", nargs="?", help="one Haskell source file "
                        "(module Main, main :: IO ())")
    parser.add_argument("-o", "--output", default=None,
                        help="output jar (default: Main.jar beside cwd)")
    level = parser.add_mutually_exclusive_group()
    level.add_argument("-O0", dest="opt", action="store_const", const="-O0")
    level.add_argument("-O1", dest="opt", action="store_const", const="-O1")
    parser.add_argument("--timeout", type=float, default=TIMEOUT,
                        help="wall-clock seconds per pipeline step")
    parser.add_argument("--version", action="store_true",
                        help="print the driver version and target")
    return parser


def main(argv: list[str] | None = None) -> int:
    parser = build_parser()
    a = parser.parse_args(argv)
    if a.version:
        print(f"{DRIVER_VERSION}; {java_exe()}")
        return 0
    if not a.source:
        parser.print_usage(sys.stderr)
        return 2
    src = Path(a.source)
    if src.suffix != ".hs" or not src.is_file():
        print(f"{PROG}: need one existing .hs file, got: {a.source}",
              file=sys.stderr)
        return 2
    # No module-header sniffing: the pinned frontend compiles what it is
    # given and the shared operation's --require-entry records (or refuses)
    # the entry with real diagnostics.
    home = install_home()
    shared = find_shared(home)
    if shared is None:
        print(f"{PROG}: install tree {home} is missing: ghc_jvm pipeline "
              f"(libexec/ghc-jvm/ghc_jvm.py)", file=sys.stderr)
        return 2
    _, err = check_java25()
    if err:
        print(f"{PROG}: {err}", file=sys.stderr)
        return 2
    try:
        mod = load_shared(shared)
    except SystemExit as e:
        print(f"{PROG}: shared pipeline {shared} refused to load: {e}",
              file=sys.stderr)
        return 2
    except Exception as e:
        print(f"{PROG}: shared pipeline {shared} failed to load: {e}",
              file=sys.stderr)
        return 2
    fn = getattr(mod, "executable_command", None)
    if not callable(fn):
        print(f"{PROG}: shared pipeline {shared} provides no "
              f"executable_command(rest) operation", file=sys.stderr)
        return 2
    rest = list(sys.argv[1:] if argv is None else argv)
    return fn(rest)


if __name__ == "__main__":
    sys.exit(main())
