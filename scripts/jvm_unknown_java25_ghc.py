#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""jvm-unknown-java25-ghc: source-to-executable-JAR demo driver (Goal 0028 demo).

Target UX (quiet by default like ``ghc``; ``-v`` shows GHC's own
progress)::

    $ jvm-unknown-java25-ghc Main.hs
    $ java -jar Main.jar
    Hello JVM!

This is a thin installed wrapper: it handles ``--help``/``--version``
locally, locates the install tree, and delegates everything else --
the pinned GHC frontend (``ghc-jvm-frontend --jstg-out``) -> JSTG v2
validator (``jstg2``, unskippable) -> compiler
(``ghcjvm.compiler.Main --require-entry``) -> executable assembly --
to the shared driver in one call. It contains no second pipeline
orchestration: no frontend/validator/compiler/assembly steps, no
build_env/step duplicates, no boot-library handling -- and no
wrapper-side usage gates either. The shared operation is the sole
authority for the documented subset, the Java 25 refusal, and
``--home``; this wrapper deliberately performs no divergent checks of
its own.

Assumed shared seam (integrator-owned ``scripts/ghc_jvm.py``)::

    def executable_command(rest: list[str]) -> int: ...

``rest`` is this driver's full argument list, prog name excluded
(e.g. ``["Main.hs", "-o", "Main.jar"]``). The operation discovers its
tools lazily from ``GHC_JVM_HOME``-or-prefix, enforces the documented
subset, runs the full pipeline, and returns the exit status below.

Resource discovery: ``GHC_JVM_HOME`` when set, else the install prefix
above this script (``<prefix>/bin`` -> ``<prefix>``). The shared
driver loads from ``<home>/libexec/ghc-jvm/ghc_jvm.py``. When
``GHC_JVM_HOME`` is unset and the install-layout file is absent, the
checkout sibling ``scripts/ghc_jvm.py`` is also accepted (dev
convenience only; a set ``GHC_JVM_HOME`` never falls back).

``--help`` and ``--version`` use only the standard library and work
with no git checkout, no install tree, and no JDK. Every other import
is lazy.

PureTH splicing is on by default: marker-free modules compile
exactly as before, pure ``$(...)`` / ``$$(...)`` / ``[| |]`` /
blessed-quasiquote sources flow to real frontend expansion, and
impure splices (``runIO``, ``unsafePerformIO``, unknown quoters,
...) fail closed with exit 3 and no artifact. ``-fno-pureth`` (or
``GHC_JVM_PURETH=0``) restores the pre-cutover straight-to-frontend
behavior; ``-fpureth`` re-enables it explicitly.

Documented subset (v1): exactly one existing ``.hs`` file (or its bare
module top, the ``ghc --make`` shape whose objects take the file stem),
plus ``-c`` / ``-fno-link`` (compile only: no ``:Main.main`` entry, no
Main-pruning, no fat-JAR packaging) and ``-v`` / ``--verbose``
(progress chatter; single-module builds stay silent like ``ghc -c``,
multi-module builds print GHC's own ``[i of n] Compiling`` lines like
``ghc --make``). GHC-namespaced
single-token flags (``-d`` / ``-f`` / ``-W`` / ``-X``, e.g. the
upstream ``TEST_HC_OPTS`` diagnostic/lint baseline) pass through
verbatim to the pinned frontend, which validates them loudly, as do
the extended GHC shapes: boolean ``-w``/``-cpp``/``-haddock``/
``-no-hs-main``/``-static``/``-hide-all-packages``/``-prof``/``-px``/
``-threaded`` (SMP is inherent to the JVM scheduler; the CCS hook
ignores it while GHC validates it), joined
and lone ``-D``/``-U``/``-I``/``-i`` (plus lone ``-RTS``),
``-v<n>``, value-taking ``-package``/``-main-is``/``-outputdir``/
``-odir``/``-hidir``/``-stubdir``/``-dumpdir``/``-fplugin``/
``-dinline-check``/``-optc``/... pairs (and their ``=``-joined
spellings; a trailing one rides lone for GHC's own missing-argument
error), ``+RTS ... -RTS`` brackets, ``-rtsopts``/``-rtsopts=``,
``-j``/``-j<n>`` (normalized to ``-j1`` for deterministic
single-job runs, except invalid ``-j0`` which rides for GHC's own
error), ``-m`` machine flags, and ``-g``/``-g<n>``. The frontend --
the pinned GHC itself -- renders command-line errors exactly like
``ghc`` (``ghc: unrecognised flag`` with suggestions, flag
warnings, ``ghc: on the commandline`` errors), so testsuite
``.stderr`` goldens compare byte-identically after normalization.
Module and entry shape are decided by the pinned frontend and the
recorded entry, never by header sniffing; anything else fails
closed with exit 2.

Exit status: 0 success; 1 frontend failed; 2 usage/unsupported option/
missing resource; 3 validator refused; 4 compiler failed; 5 assembly
failed; 6 a step timed out. The wrapper itself returns only 0 or 2;
1/3/4/5/6 come from the shared operation.
"""
from __future__ import annotations

import argparse
import os
import sys
from pathlib import Path

# The installed tree is fingerprinted before/after every acceptance run:
# this process (and every local import it performs) must never write
# __pycache__ anywhere. Set before any local import happens.
sys.dont_write_bytecode = True

# No sibling imports here: --help/--version must work with no git/checkout.

PROG = "jvm-unknown-java25-ghc"
TARGET = "jvm-unknown-java25"
DRIVER_VERSION = "jvm-unknown-java25-ghc 0.1 (target jvm-unknown-java25, profile: pinned GHC 9.14 + Temurin 25)"
TIMEOUT = 1800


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
    # Note [B3 driver path probe]: membership probes a set copy of
    # ``sys.path`` so the check is O(1) instead of an O(len(sys.path))
    # list scan on every driver load; the inserted entry is unchanged.
    if parent not in set(sys.path):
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


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(prog=PROG,
                                     description="Compile Haskell source to an "
                                     f"executable JAR (target {TARGET}).")
    parser.add_argument("source", nargs="?", help="one Haskell source file "
                        "(module Main, main :: IO ())")
    parser.add_argument("-o", "--output", default=None,
                        help="output jar (default: Main.jar beside cwd; "
                        "<Stem>.jar beside cwd with -c)")
    parser.add_argument("-c", dest="compile_only", action="store_true",
                        help="compile only, like ghc -c (no :Main.main "
                        "entry, no Main-pruning, no fat-JAR packaging)")
    parser.add_argument("-fno-link", dest="no_link", action="store_true",
                        help="same as -c")
    parser.add_argument("-v", "--verbose", dest="verbose",
                        action="store_true",
                        help="print progress chatter (default: quiet "
                        "like ghc)")
    level = parser.add_mutually_exclusive_group()
    level.add_argument("-O0", dest="opt", action="store_const", const="-O0")
    level.add_argument("-O1", dest="opt", action="store_const", const="-O1")
    # Display-only (--help accuracy): real parsing lives in the shared
    # ghc_jvm.executable_command, which normalizes -O/-Onot/-O2/-O3+.
    level.add_argument("-O2", dest="opt", action="store_const", const="-O2",
                       help="like GHC: no level above -O2 exists, so -O3+ clamps here")
    level.add_argument("-O", dest="opt", action="store_const", const="-O1",
                       help="bare -O means -O1, like GHC")
    level.add_argument("-Onot", dest="opt", action="store_const", const="-O0",
                       help="-Onot means -O0, like GHC")
    parser.add_argument("--timeout", type=float, default=TIMEOUT,
                        help="wall-clock seconds per pipeline step")
    parser.add_argument("--timings", action="store_true",
                        help="print per-phase wall times to stderr "
                        "(default off; instrumentation only)")
    parser.add_argument("--version", action="store_true",
                        help="print the driver version and target")
    return parser


def main(argv: list[str] | None = None) -> int:
    rest = list(sys.argv[1:] if argv is None else argv)
    # Note [B3 driver flag set]: the ``-h``/``--help``/``--version``
    # probes share one O(N) set build so each probe is O(1) instead of
    # a repeated O(N) list scan; ``rest`` keeps its order downstream.
    rest_set = set(rest)
    if "-h" in rest_set or "--help" in rest_set:
        build_parser().print_help()
        return 0
    if "--version" in rest_set:
        print(f"{DRIVER_VERSION}; {java_exe()}")
        return 0
    home = install_home()
    shared = find_shared(home)
    if shared is None:
        print(f"{PROG}: install tree {home} is missing: ghc_jvm pipeline "
              f"(libexec/ghc-jvm/ghc_jvm.py)", file=sys.stderr)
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
    return fn(rest)


if __name__ == "__main__":
    sys.exit(main())
