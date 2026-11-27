#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Standalone upstream ``testsuite/driver/runtests.py`` runner (zero Hadrian).

Invokes the UNMODIFIED upstream GHC testsuite driver completely independently
of Hadrian/Cabal: the compiler under test comes from ``TEST_HC`` (``--hc``),
its package tool from ``GHC_PKG`` (``--ghc-pkg``), the testsuite tree from
``TOP``/``--top``, and results land in ``--junit`` XML plus a
``--summary-file`` summary.  Typical use::

    TEST_HC=$HC GHC_PKG=$PKG TOP=$GHC_SRC/testsuite \\
      python3 scripts/run_upstream_runtests.py --ghc-src $GHC_SRC \\
        --only T10582 --dry-run

``--dry-run`` prints the exact driver argv without executing anything.
``--ingest-into <runs.json>`` converts the produced JUnit XML (+ summary)
into a pixel-matrix run store via
``testsuite_pixel_matrix.py ingest --from-runtests``.  Standard library only.

Note [Zero-Hadrian plumbing]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Hadrian (``hadrian/src/Settings/Builders/RunTest.hs``) and the classic
``testsuite/mk/test.mk`` pass the driver a long tail of ``-e``/``--config``
settings (``--config-file testsuite/config/ghc``, platform facts, tool
paths, ``config.in_tree_compiler=False``, ``config.timeout_prog``, ...).
This runner reproduces that tail by probing the compiler under test
(``<hc> --info``) instead of a build system, so ``runtests.py`` runs
cleanly out-of-the-box with no Hadrian/Cabal/make involvement:

* paths (compiler, ghc-pkg, haddock, hp2ps, hpc, timeout) travel via
  ``--config`` (plain ``setattr``), never ``-e``: ``-e`` is ``exec``'d
  Python, so a bare ``config.compiler=/nix/store/...`` is a SyntaxError;
* platform facts (``config.platform/os/arch/wordsize``, ``windows``,
  ``darwin``, ``config.libdir``/``stage``/...) come from ``--info``;
* ``timeout`` resolves to upstream's own wrapper (built inplace binary
  or a stable cached ``timeout.py`` shim): the driver ``exec``s
  ``config.timeout_prog`` with ``(secs, shell_command)`` for EVERY test,
  so GNU ``timeout`` (no ``sh -c``) or an empty value would break the
  whole run instead of degrading gracefully.
"""

from __future__ import annotations

import argparse
import hashlib
import os
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
REPO = HERE.parent
DEFAULT_CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"

# Profiling ways (CCS Slice 7+1): accepted by ``--way`` and passed
# straight through to the upstream driver, which owns their
# ``-prof``/``-fprof-auto`` compile flags and ``+RTS -p`` run lane.
# Mirrored by ``PROF_WAYS`` in ``run_ccs_prof_ways_probe.py``.
PROF_WAYS = frozenset({"prof", "profasm", "profthreaded"})

# Ways the standalone runner forwards, the pixel matrix ingests, and the
# viewer labels (see ``way_display_label``/``GHCI_WAYS`` in
# ``testsuite_pixel_matrix.py``): the batch ways ``normal``/``optasm``/``O2``,
# the profiling ways, the threaded lanes, and the ghci lanes.  ``O2`` (and
# its ``O1``/``opt`` spellings) are repo-level optimized ways forwarded
# verbatim; the rest mirror upstream ``config/ghc`` ``way_flags`` keys.
# Anything else fails closed here: the upstream driver only prints
# ``WARNING: Unknown WAY ...`` and runs nothing, which would ingest as an
# all-``NOT_RUN`` row and silently poison the pixel matrix.
KNOWN_WAYS = frozenset({
    "normal", "optasm", "O1", "opt", "O2",
    "prof", "profasm", "profthreaded",
    "threaded1", "threaded2", "threaded2_O2",
    "ghci", "ghci-opt",
})


def validate_way(way):
    """Fail closed on unknown ``--way`` tokens (no warn-and-run-nothing).

    Raises ``SystemExit`` with the offending token and the accepted
    vocabulary; returns the way unchanged when known.
    """
    if way not in KNOWN_WAYS:
        raise SystemExit(
            "unknown --way %r: expected one of %s"
            % (way, ", ".join(sorted(KNOWN_WAYS))))
    return way

# ``TEST_HC_OPTS`` from upstream ``testsuite/mk/test.mk`` (minus
# ``$(EXTRA_HC_OPTS)``): lint everything, keep output byte-stable and
# caret/link-free.  ``$EXTRA_HC_OPTS`` content is appended when set.
DEFAULT_COMPILER_ALWAYS_FLAGS = (
    "-dcore-lint -dstg-lint -dcmm-lint -fno-dump-with-ways "
    "-no-user-package-db -rtsopts "
    "-fno-warn-missed-specialisations -fshow-warning-groups "
    "-fdiagnostics-color=never -fno-diagnostics-show-caret "
    "-fprint-error-index-links=never -Werror=compat -dno-debug-output"
)


def _parse_info(text):
    """Parse ``ghc --info`` ``(key, value)`` pairs into a dict."""
    return dict(re.findall(r'\(\"([^\"]+)\"\s*,\s*\"([^\"]*)\"\)', text))


def probe_compiler(hc):
    """Derive driver platform facts from ``<hc> --info``.

    Returns the ``-e``/``--config`` tail values; raises ``SystemExit``
    with a actionable message when the compiler cannot be probed.
    """
    try:
        proc = subprocess.run([hc, "--info"], capture_output=True, text=True,
                              timeout=120, check=False)
    except (OSError, subprocess.SubprocessError) as exc:
        raise SystemExit("cannot probe compiler %s: %s" % (hc, exc))
    if proc.returncode != 0:
        raise SystemExit("cannot probe compiler %s: %s%s"
                         % (hc, proc.stdout, proc.stderr))
    info = _parse_info(proc.stdout)
    if "Target platform" not in info:
        raise SystemExit("cannot parse `ghc --info` output of %s" % hc)

    def yes(key):
        return info.get(key, "NO").strip().upper() == "YES"

    rts_ways = info.get("RTS ways", "").split()
    os_name = info.get("target os string", "")
    # Note [Wordsize is in bits]
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~
    # The driver consumes ``config.wordsize`` in bits: ``testlib.wordsize``
    # compares against ``32``/``64`` (see ``wordsize(64)`` guards in
    # ``all.T`` files) and ``find_expected_file`` builds ``-ws-<wordsize>``
    # suffixes (``*.stdout-ws-64``).  Upstream ``testsuite/mk/test.mk``
    # passes ``config.wordsize="$(WORDSIZE)"`` with the same bits
    # convention, so probe ``target word size in bits`` and only fall back
    # to bytes (``target word size``) scaled by 8.  Passing bytes (``8``)
    # silently disables every ``-ws-64`` expectation and ``wordsize(64)``
    # guard (e.g. ``tcrun002`` fails on 64-bit with its 32-bit default).
    wordsize = info.get("target word size in bits", "").strip()
    if not wordsize.isdigit():
        wordsize = ""
    if not wordsize:
        try:
            wordsize = str(int(info.get("target word size", "").strip()) * 8)
        except ValueError:
            wordsize = ""
    if not wordsize:
        raise SystemExit("cannot determine word size from `ghc --info` "
                         "output of %s" % hc)
    facts = {
        "platform": info.get("Target platform", ""),
        "os": os_name,
        "arch": info.get("target arch string", ""),
        "wordsize": wordsize,
        "windows": os_name in ("mingw32", "cygwin32"),
        "darwin": os_name == "darwin",
        "have_ncg": yes("Have native code generator"),
        "have_interp": yes("Have interpreter"),
        "unregisterised": yes("Unregisterised"),
        "have_rts_linker": yes("target has RTS linker"),
        "ghc_dynamic": yes("GHC Dynamic"),
        "compiler_profiled": yes("GHC Profiled"),
        "compiler_debugged": yes("Debug on"),
        "debug_rts": "debug" in rts_ways,
        "threaded_rts": "thr" in rts_ways,
        "dynamic_rts": "dyn" in rts_ways,
        "target_has_smp": yes("Support SMP"),
        "tables_next_to_code": yes("Tables next to code"),
        "leading_underscore": yes("Leading underscore"),
        "libdir": info.get("LibDir", ""),
        "stage": info.get("Stage", "2") or "2",
    }
    if not facts["libdir"]:
        try:
            lib = subprocess.run(
                [hc, "--print-libdir"], capture_output=True, text=True,
                timeout=60, check=False)
            if lib.returncode == 0 and lib.stdout.strip():
                facts["libdir"] = lib.stdout.strip()
        except (OSError, subprocess.SubprocessError):
            pass
    if not facts["libdir"]:
        raise SystemExit("compiler %s reports no LibDir" % hc)
    return facts


def _sibling(hc, name):
    cand = Path(hc).parent / name
    if cand.is_file() and os.access(cand, os.X_OK):
        return str(cand)
    return ""


def _oracle_host_bindir(hc):
    """Bindir of the oracle's host toolchain (``e4-host-ghc/bin``).

    The relocatable oracle splits the test compiler (``<root>/bin/ghc``)
    from its package tool (``<root>/e4-host-ghc/bin/ghc-pkg``);
    ``""`` for standard layouts where the tool sits beside the compiler.
    """
    root = Path(hc).parent
    if root.name == "bin":
        root = root.parent
    bindir = root / "e4-host-ghc" / "bin"
    if bindir.is_dir():
        return str(bindir)
    return ""


def _executable(path):
    return bool(path) and Path(path).is_file() and os.access(path, os.X_OK)


def resolve_ghc_pkg(hc, explicit):
    """Resolve ghc-pkg for the compiler under test (fail closed)."""
    for cand in (explicit, os.environ.get("GHC_PKG"), _sibling(hc, "ghc-pkg")):
        if cand:
            return cand
    host = _oracle_host_bindir(hc)
    if host and _executable(str(Path(host) / "ghc-pkg")):
        return str(Path(host) / "ghc-pkg")
    raise SystemExit("no ghc-pkg: pass --ghc-pkg or set $GHC_PKG")


def ghc_pkg_wrapper(ghc_pkg, libdir):
    """Stable cached ``sh`` shim pinning the global package db.

    Upstream's inplace ``ghc-pkg`` answers bare ``field`` queries from the
    build tree db: ``testsuite/mk/test.mk`` shells out to
    ``"$(GHC_PKG)" field ghc-bignum ...`` at parse time (its stderr is
    compared against makefile-test expectations) and ``testlib`` issues
    bare ``field`` calls for stats/``.so`` paths.  The relocatable
    oracle's ``e4-host-ghc`` package tool instead defaults to a db
    without the test compiler's packages, so bare ``field`` spews
    ``cannot find package ...`` to stderr.  The shim pins
    ``--global-package-db <libdir>/package.conf.d`` (probed from the
    compiler under test) and passes everything else through, restoring
    the upstream-effective default db for both the driver
    (``--config ghc_pkg=``) and make recipes (``$GHC_PKG``).  Explicit
    ``--ghc-pkg``/``$GHC_PKG`` selections are trusted as-is and never
    wrapped; duplicate ``--global-package-db`` flags from callers that
    already pass one explicitly are tolerated by ``ghc-pkg``.
    """
    db = Path(libdir) / "package.conf.d"
    body = "#!/bin/sh\nexec %s --global-package-db %s \"$@\"\n" % (ghc_pkg, db)
    digest = hashlib.sha256(body.encode("utf-8")).hexdigest()[:16]
    cached = Path(tempfile.gettempdir()) / ("jvm-ghc-runtests-ghc-pkg-"
                                            + digest)
    if not cached.is_file() or cached.read_text() != body:
        cached.write_text(body)
        try:
            cached.chmod(0o755)
        except OSError as exc:
            raise SystemExit("cannot make ghc-pkg shim executable: %s" % exc)
    return str(cached)


def _timeout_shim(python, timeout_py):
    """Stable cached ``sh`` shim exec'ing upstream ``timeout.py``.

    The driver ``exec``s ``config.timeout_prog`` directly with
    ``(secs, shell_command)`` args and no shell of its own, so only
    upstream's wrapper understands the protocol: GNU ``timeout`` (which
    execs argv without ``sh -c``) breaks EVERY test opaquely and is
    therefore never auto-selected.  ``timeout.py`` itself is neither
    executable nor on a ``python`` shebang everywhere, so a two-line
    ``sh`` shim bridges it.  The shim lives under the temp dir keyed by
    the hash of ``(python, timeout.py bytes)`` so re-runs and
    ``--dry-run`` output stay stable without mutating the GHC tree.
    """
    digest = hashlib.sha256()
    digest.update(python.encode("utf-8"))
    digest.update(b"\0")
    digest.update(timeout_py.read_bytes())
    cached = (Path(tempfile.gettempdir())
              / ("jvm-ghc-runtests-timeout-" + digest.hexdigest()[:16]))
    shim = cached / "timeout"
    body = "#!/bin/sh\nexec %s %s \"$@\"\n" % (python, timeout_py)
    if not shim.is_file() or shim.read_text() != body:
        cached.mkdir(parents=True, exist_ok=True)
        shim.write_text(body)
        try:
            shim.chmod(0o755)
        except OSError as exc:
            raise SystemExit("cannot make timeout shim executable: %s" % exc)
    return str(shim)


def resolve_timeout_prog(explicit, ghc_src, top, python):
    """Resolve the timeout wrapper (fail closed: the driver needs it).

    Explicit ``--timeout-prog``/``$TIMEOUT_PROG`` wins (trusted as-is);
    otherwise prefer the built inplace binary
    (``<top>/timeout/install-inplace/bin/timeout``), else generate the
    stable ``timeout.py`` shim.  ``PATH`` is deliberately NOT consulted:
    a GNU ``timeout`` there would exec the driver's shell strings
    without ``sh -c`` and fail every test.
    """
    cand = explicit or os.environ.get("TIMEOUT_PROG") or ""
    if cand:
        return cand
    inplace = (Path(top) / "timeout" / "install-inplace" / "bin" / "timeout")
    if inplace.is_file() and os.access(inplace, os.X_OK):
        return str(inplace)
    timeout_py = ghc_src / "testsuite" / "timeout" / "timeout.py"
    if timeout_py.is_file():
        return _timeout_shim(python, timeout_py)
    raise SystemExit("no timeout program: pass --timeout-prog, set "
                     "$TIMEOUT_PROG, or build it via `make -C %s/timeout "
                     "all` (the driver execs config.timeout_prog for "
                     "every test)" % top)


def _oracle_stage2_tool(hc, name):
    """Same-version tool from the oracle's own stage2 build outputs.

    The relocatable oracle keeps compiler-adjacent ``bin/`` minimal (just
    ``ghc``); same-version ``hp2ps``/``hpc``/``haddock`` live under
    ``<root>/stage2/build/host/*/<pkg>-*/build/``.  Prefer those over an
    unrelated ``PATH`` binary (a bootstrap-major-version ``hp2ps`` would
    skew 9.14 artifacts); ``""`` when the tree carries no such tool.
    """
    root = Path(hc).parent
    if root.name == "bin":
        root = root.parent
    stage2 = root / "stage2" / "build" / "host"
    if not stage2.is_dir():
        return ""
    for cand in sorted(
            stage2.glob("*/%s-*/build/%s/%s" % (name, name, name))):
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    return ""


def resolve_tool(name, hc, ghc_pkg, explicit):
    """Resolve an optional driver tool; ``""`` when honestly absent."""
    if explicit is not None:
        return explicit
    for cand in (_sibling(hc, name), _sibling(ghc_pkg, name),
                 _oracle_stage2_tool(hc, name),
                 shutil.which(name) or ""):
        if cand:
            return cand
    return ""


def resolve_make():
    """Resolve ``make`` for the driver's makefile/run_command tests.

    Upstream ``testsuite/mk/test.mk`` runs the driver with ``export MAKE``
    (``# export the value of $MAKE for invocation in tests/driver/``);
    without ``$MAKE`` in the child environment every ``$MAKE -s ...``
    recipe fails with exit code 127.  ``$MAKE`` wins, else the first
    ``make``/``gmake`` on ``PATH``; ``""`` when none exists (makefile
    tests then fail exactly as before — loudly, never silently).
    """
    env_make = os.environ.get("MAKE", "")
    if env_make:
        return env_make
    return shutil.which("make") or shutil.which("gmake") or ""


def resolve_hsc2hs(hc, ghc_pkg, explicit):
    """Best-effort hsc2hs for PATH (``""`` when absent; GHC may use its own)."""
    if explicit:
        return explicit
    env = os.environ.get("HSC2HS", "")
    if env:
        return env
    host = _oracle_host_bindir(hc)
    host_hsc2hs = str(Path(host) / "hsc2hs") if host else ""
    if not _executable(host_hsc2hs):
        host_hsc2hs = ""
    for cand in (_sibling(hc, "hsc2hs"), _sibling(ghc_pkg, "hsc2hs"),
                 host_hsc2hs, shutil.which("hsc2hs") or ""):
        if cand:
            return cand
    return ""


def have_gdb_readelf():
    """Probe gdb/readelf presence (mirrors test.mk HAVE_GDB/HAVE_READELF)."""
    return bool(shutil.which("gdb")), bool(shutil.which("readelf"))


def have_fast_bignum(ghc_pkg, libdir):
    """Mirror test.mk BIGNUM_GMP: True iff ghc-bignum exposes GMP modules."""
    try:
        proc = subprocess.run(
            [ghc_pkg, "--global-package-db",
             str(Path(libdir) / "package.conf.d"),
             "field", "ghc-bignum", "exposed-modules"],
            capture_output=True, text=True, timeout=120, check=False)
    except (OSError, subprocess.SubprocessError):
        return False
    out = proc.stdout if proc.returncode == 0 else ""
    if "GMP" not in out:
        # Fall back to the default package db (relocatable installs).
        try:
            proc = subprocess.run(
                [ghc_pkg, "field", "ghc-bignum", "exposed-modules"],
                capture_output=True, text=True, timeout=120, check=False)
        except (OSError, subprocess.SubprocessError):
            return False
        out = proc.stdout if proc.returncode == 0 else ""
    return "GMP" in out


def build_argv(args, facts, tools):
    """Assemble the exact upstream driver argv; never touches Hadrian/Cabal."""
    ghc_src = Path(args.ghc_src)
    driver = ghc_src / "testsuite" / "driver" / "runtests.py"
    top = Path(args.top) if args.top else ghc_src / "testsuite"
    rootdirs = list(args.rootdir or []) or [str(ghc_src / "testsuite"
                                              / "tests")]
    python = args.python or os.environ.get("PYTHON") or sys.executable
    argv = [python, "-B", "-u", str(driver),
            "--config-file", args.config_file,
            "--top", str(top)]
    for rootdir in rootdirs:
        argv += ["--rootdir", rootdir]
    argv += ["--way", args.way,
             "--threads", str(args.threads),
             "--junit", args.junit,
             "--summary-file", args.summary_file]
    for name in args.only or []:
        argv += ["--only", name]
    # Paths travel via --config (setattr); -e is exec'd Python where a
    # bare path is a SyntaxError (see module Note).
    argv += ["--config", "compiler=%s" % args.hc,
             "--config", "ghc_pkg=%s" % tools["ghc_pkg"],
             "--config", "haddock=%s" % tools["haddock"],
             "--config", "hp2ps=%s" % tools["hp2ps"],
             "--config", "hpc=%s" % tools["hpc"],
             "--config", "gs=%s" % tools["gs"],
             "--config", "timeout_prog=%s" % tools["timeout_prog"],
             "--config",
             "stats_files_dir=%s" % (Path(args.top or ghc_src / "testsuite")
                                     / "tests" / "perf" / "haddock")]
    argv += ["-e", "windows=%s" % facts["windows"],
             "-e", "darwin=%s" % facts["darwin"],
             "-e", "config.local=%s" % bool(args.local),
             "-e", "config.cleanup=True",
             "-e", "config.accept=False",
             "-e", "config.exeext=''",

             "-e", "config.compiler_debugged=%s"
             % facts["compiler_debugged"],
             "-e", "config.debug_rts=%s" % facts["debug_rts"],
             "-e", "ghc_with_native_codegen=%s" % facts["have_ncg"],
             "-e", "config.have_ncg=%s" % facts["have_ncg"],
             "-e", "config.have_llvm=False",
             "-e", "config.compiler_profiled=%s"
             % facts["compiler_profiled"],
             "-e", "config.have_RTS_linker=%s" % facts["have_rts_linker"],
             "-e", "config.have_interp=%s"
             % (facts["have_interp"] and facts["stage"] != "1"),
             "-e", "config.cross=False",
             "-e", "config.interp_force_dyn=False",
             "-e", "config.unregisterised=%s" % facts["unregisterised"],
             "-e", "config.tables_next_to_code=%s"
             % facts["tables_next_to_code"],
             "-e", "ghc_compiler_always_flags=%s" % repr(args.always_flags),
             "-e", "ghc_with_dynamic_rts=%s" % facts["dynamic_rts"],
             "-e", "config.ghc_with_threaded_rts=%s" % facts["threaded_rts"],
             "-e", "config.have_fast_bignum=%s" % tools["have_fast_bignum"],
             "-e", "config.target_has_smp=%s" % facts["target_has_smp"],
             "-e", "config.ghc_dynamic=%s" % facts["ghc_dynamic"],
             "-e", "config.leading_underscore=%s"
             % facts["leading_underscore"],
             "-e", "config.wordsize=%s" % repr(str(facts["wordsize"])),
             "-e", "config.os=%s" % repr(facts["os"]),
             "-e", "config.arch=%s" % repr(facts["arch"]),
             "-e", "config.platform=%s" % repr(facts["platform"]),
             "-e", "config.stage=%s" % facts["stage"],
             "-e", "config.in_tree_compiler=False",
             "-e", "config.libdir=r%s" % repr(facts["libdir"]),
             "-e", "config.have_gdb=%s" % tools["have_gdb"],
             "-e", "config.have_readelf=%s" % tools["have_readelf"]]
    if args.timeout is not None:
        argv += ["-e", "config.timeout=%d" % args.timeout]
    if args.speed is not None:
        argv += ["-e", "config.speed=%d" % args.speed]
    joined = " ".join(argv).lower()
    if "hadrian" in joined or "cabal" in joined:
        raise ValueError("driver argv must stay zero-Hadrian/Cabal-free")
    return argv


def parse_args(argv=None):
    parser = argparse.ArgumentParser(
        description="Run upstream testsuite/driver/runtests.py "
                    "with TEST_HC/GHC_PKG and no Hadrian.")
    parser.add_argument("--ghc-src", required=True,
                        help="GHC source tree (owns testsuite/driver/)")
    parser.add_argument("--hc", default=os.environ.get("TEST_HC"),
                        help="compiler under test (default: $TEST_HC)")
    parser.add_argument("--ghc-pkg", default=os.environ.get("GHC_PKG"),
                        help="ghc-pkg for the compiler (default: $GHC_PKG)")
    parser.add_argument("--hsc2hs", default=None,
                        help="hsc2hs for PATH (default: $HSC2HS or beside "
                             "--hc/--ghc-pkg)")
    parser.add_argument("--timeout-prog", default=None,
                        help="timeout wrapper (default: $TIMEOUT_PROG, the "
                             "inplace-built binary, or a cached "
                             "timeout.py shim)")
    parser.add_argument("--python", default=None,
                        help="python running the driver (default: $PYTHON or "
                             "this interpreter)")
    for tool in ("haddock", "hp2ps", "hpc", "gs"):
        parser.add_argument("--" + tool, default=None,
                            help="%s path (default: beside --hc/--ghc-pkg; "
                                 "empty when absent)" % tool)
    parser.add_argument("--config-file", default=os.environ.get("CONFIG"),
                        help="driver config file (default: $CONFIG or "
                             "<ghc-src>/testsuite/config/ghc)")
    parser.add_argument("--top", default=os.environ.get("TOP"),
                        help="top of testsuite/ tree (default: $TOP or "
                             "<ghc-src>/testsuite)")
    # Profiling ways (CCS Slice 7+1): passed straight through to the
    # upstream driver, which owns their -prof/-fprof-auto compile flags
    # and +RTS -p run lane. Mirrored in run_ccs_prof_ways_probe.py.
    parser.add_argument("--way", default="normal",
                        help="upstream way to run (default: normal; "
                             "profiling ways prof/profasm/profthreaded "
                             "pass through to the upstream driver)")
    parser.add_argument("--only-way", default=None,
                        help="deprecated alias for --way")
    parser.add_argument("--threads", type=int,
                        default=int(os.environ.get("THREADS", "8")),
                        help="driver threads (default: $THREADS or 8)")
    parser.add_argument("--timeout", type=int, default=None,
                        help="per-test timeout seconds (-e config.timeout=)")
    parser.add_argument("--speed", type=int, default=None,
                        help="testsuite speed 0..2 (-e config.speed=)")
    parser.add_argument("--always-flags", default=None,
                        help="ghc_compiler_always_flags (default: test.mk "
                             "TEST_HC_OPTS + $EXTRA_HC_OPTS)")
    parser.add_argument("--local", action="store_true",
                        help="run tests in-tree (-e config.local=True); "
                             "default runs each test in /tmp")
    parser.add_argument("--rootdir", action="append", default=None,
                        help="root of tree containing tests "
                             "(repeatable; default: <ghc-src>/testsuite/tests)")
    parser.add_argument("--junit", default="junit.xml",
                        help="JUnit XML output (default: junit.xml)")
    parser.add_argument("--summary-file", default="summary.txt",
                        help="human-readable summary output "
                             "(default: summary.txt)")
    parser.add_argument("--only", action="append", default=[],
                        help="just this test (repeatable)")
    parser.add_argument("--dry-run", action="store_true",
                        help="print the driver argv without executing it")
    parser.add_argument("--ingest-into", default=None, metavar="RUNS_JSON",
                        help="pixel-matrix run store to write after the run")
    parser.add_argument("--catalog", default=str(DEFAULT_CATALOG),
                        help="testsuite catalog for --ingest-into")
    parser.add_argument("--target", default="stock-ghc-oracle",
                        help="matrix target label for --ingest-into "
                             "(default: stock-ghc-oracle)")
    parser.add_argument("--commit", default="UNKNOWN",
                        help="implementation commit for --ingest-into")
    return parser.parse_args(argv)


def main(argv=None) -> int:
    args = parse_args(argv)
    if args.only_way is not None:
        if args.way != "normal":
            raise SystemExit("--way and --only-way conflict; use one")
        args.way = args.only_way
    validate_way(args.way)
    if not args.hc:
        raise SystemExit("no compiler: pass --hc or set $TEST_HC")
    driver = Path(args.ghc_src) / "testsuite" / "driver" / "runtests.py"
    if not driver.is_file():
        raise SystemExit("no upstream driver at %s" % driver)
    if args.config_file is None:
        args.config_file = str(Path(args.ghc_src) / "testsuite" / "config"
                               / "ghc")
    if not Path(args.config_file).is_file():
        raise SystemExit("no driver config file at %s (pass --config-file "
                         "or set $CONFIG)" % args.config_file)
    if args.threads is not None and args.threads < 1:
        raise SystemExit("--threads must be >= 1")
    if args.always_flags is None:
        extra = os.environ.get("EXTRA_HC_OPTS", "")
        args.always_flags = (DEFAULT_COMPILER_ALWAYS_FLAGS
                             + (" " + extra if extra else ""))
    facts = probe_compiler(args.hc)
    ghc_pkg = resolve_ghc_pkg(args.hc, args.ghc_pkg)
    if (args.ghc_pkg is None and not os.environ.get("GHC_PKG")
            and ghc_pkg != _sibling(args.hc, "ghc-pkg")
            and (Path(facts["libdir"]) / "package.conf.d").is_dir()):
        # Auto-resolved oracle-split layout (see ghc_pkg_wrapper): pin
        # the default db.  Explicit selections and standard layouts keep
        # the tool untouched.
        ghc_pkg = ghc_pkg_wrapper(ghc_pkg, facts["libdir"])
    ghc_src = Path(args.ghc_src)
    top = Path(args.top) if args.top else ghc_src / "testsuite"
    python = args.python or os.environ.get("PYTHON") or sys.executable
    timeout_prog = resolve_timeout_prog(args.timeout_prog, ghc_src, top,
                                        python)
    have_gdb, have_readelf = have_gdb_readelf()
    tools = {
        "ghc_pkg": ghc_pkg,
        "timeout_prog": timeout_prog,
        "haddock": resolve_tool("haddock", args.hc, ghc_pkg, args.haddock),
        "hp2ps": resolve_tool("hp2ps", args.hc, ghc_pkg, args.hp2ps),
        "hpc": resolve_tool("hpc", args.hc, ghc_pkg, args.hpc),
        "gs": resolve_tool("gs", args.hc, ghc_pkg, args.gs),
        "have_gdb": have_gdb,
        "have_readelf": have_readelf,
        "have_fast_bignum": have_fast_bignum(ghc_pkg, facts["libdir"]),
    }
    argv = build_argv(args, facts, tools)
    if args.dry_run:
        print(" ".join(argv))
        return 0
    env = dict(os.environ)
    env["TEST_HC"] = args.hc
    env["GHC_PKG"] = ghc_pkg
    if args.timeout_prog or os.environ.get("TIMEOUT_PROG"):
        env["TIMEOUT_PROG"] = timeout_prog
    hsc2hs = resolve_hsc2hs(args.hc, ghc_pkg, args.hsc2hs)
    if hsc2hs:
        env["HSC2HS"] = hsc2hs
    # Makefile-test plumbing: upstream boilerplate.mk hard-requires
    # GHC_PKG/HSC2HS/HP2PS_ABS/HPC to exist (only HADDOCK is optional)
    # and test.mk runs the driver with ``export MAKE`` for the same
    # recipes.  Export exactly what resolved honestly; when hp2ps/hpc
    # are honestly absent the recipes fail closed at the boilerplate
    # existence check instead of running under a version-skewed tool.
    make_prog = resolve_make()
    if make_prog:
        env["MAKE"] = make_prog
    if tools["hp2ps"]:
        env["HP2PS_ABS"] = tools["hp2ps"]
    if tools["hpc"]:
        env["HPC"] = tools["hpc"]
    if tools["haddock"]:
        env["HADDOCK"] = tools["haddock"]
    path_dirs = [str(Path(p).parent) for p in
                 (args.hc, ghc_pkg, timeout_prog, hsc2hs) if p]
    seen, prepend = set(), []
    for d in path_dirs + env.get("PATH", "").split(os.pathsep):
        if d and d not in seen:
            seen.add(d)
            prepend.append(d)
    env["PATH"] = os.pathsep.join(prepend)
    proc = subprocess.run(argv, env=env, check=False)
    if args.ingest_into:
        ingest = [sys.executable, str(HERE / "testsuite_pixel_matrix.py"),
                  "ingest", "--catalog", args.catalog,
                  "--from-runtests", args.junit,
                  "--target", args.target, "--way", args.way,
                  "--commit", args.commit, "--out", args.ingest_into]
        if Path(args.summary_file).is_file():
            ingest[7:7] = ["--runtests-summary", args.summary_file]
        res = subprocess.run(ingest, check=False)
        if res.returncode != 0:
            return res.returncode
    return proc.returncode


if __name__ == "__main__":
    sys.exit(main())
