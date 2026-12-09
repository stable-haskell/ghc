#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Goal 0037 Phase D1 (w257-08): wire
``GHC.Driver.UnifiedFlags`` and ``GHC.Driver.UnifiedPkgDb`` into the
``unified-ghc`` driver CLI and package resolution.

``native-hs/unified-ghc`` compiles both sibling libraries straight into
the executable (Hadrian-free ``hs-source-dirs`` inclusion, the same
pattern as the frozen ``../ghcd`` tree, zero Python in the built
binary) and serves two new in-process surfaces from ``app/Main.hs``
via ``GHC.Driver.UnifiedCli``:

* ``--show-flags [FLAG]...`` expands ``@response-files`` and renders
  the stable Phase-C2 ``key=value`` summary (``serveShowFlags``);
* ``--resolve-pkgs PRESENTER [--db DIR]... [-- PKGFLAG]...`` resolves
  ``-package`` / ``-package-id`` / ``-hide-all-packages`` visibility
  over ``.conf`` units under the ``UNIFIED_GHC_PKG_EPOCH``
  (``compiler:rts:schema``) expected-epoch binding
  (``serveResolvePkgs``), printing one unit id per line.

INV-QUAL-007 ``+`` / ``-`` / regression triad mapping (all legs live
in this module):

* regression: before D1 the two tokens fell through to the underlying
  driver (unknown flags refused there); now the ``.cabal`` file links
  both modules, ``Main.hs`` dispatches both shapes, ``UnifiedCli.hs``
  exports both serving functions with a resolved ``Note [D1 ...]``
  cross-reference, the built binary serves ``--show-flags --make``
  in-process, and ``--self-check`` is green including the new D1 legs.
* positive (+): the full Phase-C2 surface summary renders
  byte-identically through ``--show-flags``, basic and nested
  ``@file`` splicing works, ``--resolve-pkgs`` resolves default,
  hide-all-plus-package, and package-id visibility deterministically,
  repeated probes are byte-stable, ``--self-check`` passes, and
  ``cabal build --offline`` stays green.
* negative (-): unknown/missing/malformed flags, missing response
  files, include cycles, and over-deep nesting fail closed through
  ``--show-flags``; missing presenters, missing/malformed epoch
  bindings, malformed/stale presenters, unknown packages/ids, bad
  flags, stray operands, missing/unreadable db dirs, and malformed,
  dangling, cyclic, or duplicate ``.conf`` units fail closed through
  ``--resolve-pkgs`` -- every refusal exits nonzero with zero stdout
  bytes and a stderr diagnostic.

Lane rules honoured here: ``javac`` is resolved from ``PATH``
(``shutil.which``) so no nested Nix evaluation is ever spawned from
inside this test, and the one heavy ``cabal build`` runs under the
shared ``/tmp/jvm-ghc-local-build.lock`` flock.
"""

from __future__ import annotations

import fcntl
import hashlib
import os
import re
import shutil
import stat
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
UNIFIED_DIR = ROOT / "native-hs" / "unified-ghc"
CABAL_FILE = UNIFIED_DIR / "unified-ghc.cabal"
CLI_SRC = UNIFIED_DIR / "src" / "GHC" / "Driver" / "UnifiedCli.hs"
MAIN_SRC = UNIFIED_DIR / "app" / "Main.hs"
THIS_TEST = Path(__file__).resolve()

BUILD_ROOT = ROOT / ".build" / "w257-wire-flags-pkgdb"
BUILD_DIR = BUILD_ROOT / "dist"
STAGE_PROJECT = ROOT / "cabal.project.stage1"

STRICT_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

EPOCH_COMPILER = "w257-wire-compiler"
EPOCH_RTS = "w257-wire-rts"
EPOCH_SCHEMA = "pkg-cas/1"
COMPILER_FP = hashlib.sha256(EPOCH_COMPILER.encode()).hexdigest()
RTS_FP = hashlib.sha256(EPOCH_RTS.encode()).hexdigest()
EPOCH_MATERIAL = (
    f"compiler={COMPILER_FP}\nrts={RTS_FP}\ncas-schema={EPOCH_SCHEMA}\n"
)
EPOCH_FP = hashlib.sha256(EPOCH_MATERIAL.encode()).hexdigest()
EPOCH_ENV = f"{COMPILER_FP}:{RTS_FP}:{EPOCH_SCHEMA}"

UID_GHC_PRIM = "ghc-prim-0.12.0.0-aaaa"
UID_INTEGER_GMP = "integer-gmp-1.1-bbbb"
UID_BASE = "base-4.20.0.0-cccc"
UID_CONTAINERS = "containers-0.7-dddd"

CONF_GHC_PRIM = (
    "name: ghc-prim\n"
    "version: 0.12.0.0\n"
    f"id: {UID_GHC_PRIM}\n"
    "depends:\n"
    "exposed: True\n"
    "exposed-modules: GHC.Prim\n"
)
CONF_INTEGER_GMP = (
    "name: integer-gmp\n"
    "version: 1.1\n"
    f"id: {UID_INTEGER_GMP}\n"
    f"depends: {UID_GHC_PRIM}\n"
    "exposed: True\n"
    "exposed-modules: GHC.Integer\n"
)
CONF_BASE = (
    "name: base\n"
    "version: 4.20.0.0\n"
    f"id: {UID_BASE}\n"
    f"depends: {UID_GHC_PRIM} {UID_INTEGER_GMP}\n"
    "exposed: True\n"
    "exposed-modules: Data.List Data.Maybe\n"
)
CONF_CONTAINERS = (
    "name: containers\n"
    "version: 0.7\n"
    f"id: {UID_CONTAINERS}\n"
    f"depends: {UID_BASE} {UID_GHC_PRIM}\n"
    "exposed: False\n"
    "exposed-modules: Data.Map\n"
)

SAMPLE_DB = {
    "a-base.conf": CONF_BASE,
    "b-prim.conf": CONF_GHC_PRIM,
    "c-containers.conf": CONF_CONTAINERS,
    "d-integer.conf": CONF_INTEGER_GMP,
}

EXPECTED_DEFAULT = (
    f"{UID_BASE}\n{UID_GHC_PRIM}\n{UID_INTEGER_GMP}\n"
).encode("utf-8")

FULL_SUMMARY = """\
make=yes
show-iface=A.hi
info=yes
print-libdir=yes
supported-extensions=yes
numeric-version=yes
basedir=/libdir
output=out2
outputdir=od
odir=obj2
hidir=hi2
opt=O2
source=Main.hs
source=Aux.hs
"""

FULL_ARGV = [
    "--make",
    "--show-iface", "A.hi",
    "--info",
    "--print-libdir",
    "--supported-extensions",
    "--numeric-version",
    "-B", "/libdir",
    "-oout1", "-o", "out2",
    "-outputdir", "od",
    "-odirobj", "-odir", "obj2",
    "-hidirhi", "-hidir", "hi2",
    "-O0", "-O2",
    "--", "Main.hs", "Aux.hs",
]

GOLDEN_UNRECOGNISED = (
    "unified-ghc: unrecognised flag: --nonexistent-flag-xyz\n"
    "\n"
    "Usage: For basic information, try the `--help' option."
)
GOLDEN_MISSING = (
    "unified-ghc: on the commandline: missing argument for flag: -odir\n"
    "Usage: For basic information, try the `--help' option."
)
GOLDEN_MALFORMED = (
    "unified-ghc: on the commandline: malformed integer argument in -On\n"
    "Usage: For basic information, try the `--help' option."
)

BUILD_TIMEOUT = 900
PROBE_TIMEOUT = 60

_BINARY: Path | None = None
_BUILD_DONE = False


def tool_binary(names: list[str], envs: list[str], store_pat: str, marker: str) -> str | None:
    """Resolve a helper binary without ever invoking Nix.

    Order: explicit environment override, ``PATH``, then every
    ``/nix/store`` match (bounded single-directory glob, offline, no
    evaluation). Every candidate passes a ``--version`` probe and the
    newest passing version wins. A nested Nix shell is never spawned
    from here: ``javac`` resolves from ``PATH`` (checked below), so
    per the lane rules a nested Nix evaluation must not be started
    from inside this test.
    """
    if shutil.which("javac") is None and not os.environ.get("JAVA_HOME"):
        raise unittest.SkipTest("no JDK on PATH and JAVA_HOME unset")
    candidates: list[str] = []
    for env in envs:
        override = os.environ.get(env, "").strip()
        if override and Path(override).is_file():
            candidates.append(override)
    for name in names:
        found = shutil.which(name)
        if found is not None:
            candidates.append(found)
    import glob as _glob

    candidates.extend(sorted(_glob.glob(store_pat)))
    best: str | None = None
    best_version: tuple[int, ...] = ()
    best_seen = False
    for candidate in candidates:
        if "dummy" in candidate or "shell-for-packages" in candidate:
            continue
        if not (os.path.isfile(candidate) and os.access(candidate, os.X_OK)):
            continue
        try:
            proc = subprocess.run(
                [candidate, "--version"], capture_output=True,
                text=True, timeout=60,
            )
        except (OSError, subprocess.SubprocessError):
            continue
        if proc.returncode != 0 or marker not in (proc.stdout + proc.stderr):
            continue
        match = re.search(r"version (\d+(?:\.\d+)+)", proc.stdout + proc.stderr)
        version: tuple[int, ...] = ()
        if match is not None:
            try:
                version = tuple(int(part) for part in match.group(1).split("."))
            except ValueError:
                version = ()
        if not best_seen or version > best_version:
            best = candidate
            best_version = version
            best_seen = True
    return best


def ghc_binary() -> str:
    found = tool_binary(
        ["ghc"], ["PINNED_GHC"], "/nix/store/*ghc-9*/bin/ghc",
        "Glorious Glasgow Haskell",
    )
    if found is None:
        raise unittest.SkipTest("no GHC available (PATH/PINNED_GHC//nix/store)")
    return found


def cabal_binary() -> str:
    found = tool_binary(
        ["cabal"], ["CABAL"], "/nix/store/*cabal-install*/bin/cabal",
        "cabal-install version",
    )
    if found is None:
        raise unittest.SkipTest("no cabal available (PATH/CABAL//nix/store)")
    return found


def built_binary() -> Path:
    """Build ``exe:unified-ghc`` once via Cabal (stage-1 project) and cache it."""
    global _BINARY, _BUILD_DONE
    if _BINARY is not None and _BINARY.is_file():
        return _BINARY
    if _BUILD_DONE:
        raise AssertionError("cabal build failed earlier and produced no binary")
    ghc = ghc_binary()
    cabal = cabal_binary()
    env = dict(os.environ)
    env["PATH"] = "%s%s%s" % (str(Path(ghc).parent), os.pathsep, env.get("PATH", ""))
    BUILD_DIR.mkdir(parents=True, exist_ok=True)
    lock_path = Path("/tmp/jvm-ghc-local-build.lock")
    lock_handle = lock_path.open("w")
    try:
        fcntl.flock(lock_handle, fcntl.LOCK_EX)
        try:
            proc = subprocess.run(
                [cabal, "build", "--project-file=%s" % STAGE_PROJECT,
                 "--builddir=%s" % BUILD_DIR, "--with-compiler=%s" % ghc,
                 "--offline", "exe:unified-ghc"],
                capture_output=True, text=True, timeout=BUILD_TIMEOUT,
                env=env, cwd=str(ROOT),
            )
        finally:
            fcntl.flock(lock_handle, fcntl.LOCK_UN)
    finally:
        lock_handle.close()
    _BUILD_DONE = True
    if proc.returncode != 0:
        raise AssertionError(
            "cabal build --offline exe:unified-ghc failed:\n%s\n%s"
            % (proc.stdout[-4000:], proc.stderr[-4000:])
        )
    finder = subprocess.run(
        [cabal, "list-bin", "--project-file=%s" % STAGE_PROJECT,
         "--builddir=%s" % BUILD_DIR, "--with-compiler=%s" % ghc,
         "exe:unified-ghc"],
        capture_output=True, text=True, timeout=120, env=env, cwd=str(ROOT),
    )
    if finder.returncode != 0:
        raise AssertionError("cabal list-bin failed:\n%s" % finder.stderr[-2000:])
    binary = Path(finder.stdout.strip().splitlines()[-1])
    if not binary.is_file():
        raise AssertionError("built binary missing: %s" % binary)
    _BINARY = binary
    return binary


def run_probe(args: list[str], env: dict[str, str] | None = None,
              cwd: Path | None = None) -> subprocess.CompletedProcess:
    run_env = dict(os.environ)
    run_env.pop("UNIFIED_GHC_PKG_EPOCH", None)
    run_env.pop("UNIFIED_GHC_REAL_GHC", None)
    if env is not None:
        run_env.update(env)
    return subprocess.run(
        [str(built_binary()), *args], capture_output=True,
        timeout=PROBE_TIMEOUT, env=run_env,
        cwd=str(cwd) if cwd is not None else str(ROOT),
    )


def epoch_env(extra: dict[str, str] | None = None) -> dict[str, str]:
    env = {"UNIFIED_GHC_PKG_EPOCH": EPOCH_ENV}
    if extra is not None:
        env.update(extra)
    return env


def write_db(confs: dict[str, str]) -> tempfile.TemporaryDirectory:
    tmp = tempfile.TemporaryDirectory(prefix="w257-wire-pkgdb-")
    for name, text in confs.items():
        (Path(tmp.name) / name).write_text(text, encoding="utf-8")
    return tmp


class StaticSurfaceTest(unittest.TestCase):
    """Static legs: the wiring exists and stays Hadrian/Python-free."""

    def test_owned_files_exist(self) -> None:
        for path in (CABAL_FILE, CLI_SRC, MAIN_SRC, THIS_TEST):
            self.assertTrue(path.is_file(), "missing owned file: %s" % path)

    def test_cabal_links_flags_and_pkgdb(self) -> None:
        text = CABAL_FILE.read_text(encoding="utf-8")
        for token in ("../unified-ghc-flags/src", "../unified-ghc-pkgdb/src",
                      "GHC.Driver.UnifiedFlags", "GHC.Driver.UnifiedPkgDb"):
            self.assertIn(token, text, "cabal missing %s" % token)

    def test_cabal_carries_all_strict_flags(self) -> None:
        text = CABAL_FILE.read_text(encoding="utf-8")
        for flag in STRICT_FLAGS:
            self.assertIn(flag, text, "strict flag missing: %s" % flag)

    def test_main_dispatches_d1_surfaces(self) -> None:
        text = MAIN_SRC.read_text(encoding="utf-8")
        for token in ('"--show-flags"', '"--resolve-pkgs"',
                      "serveShowFlags", "serveResolvePkgs"):
            self.assertIn(token, text, "Main.hs missing %s" % token)

    def test_cli_exports_d1_surfaces(self) -> None:
        text = CLI_SRC.read_text(encoding="utf-8")
        for token in ("serveShowFlags", "serveResolvePkgs",
                      "parseResolveArgs", "splitEpochTriple",
                      "PkgResolveRequest", "GHC.Driver.UnifiedFlags",
                      "GHC.Driver.UnifiedPkgDb"):
            self.assertIn(token, text, "UnifiedCli.hs missing %s" % token)

    def test_note_cross_references_resolve(self) -> None:
        for path, note in ((CLI_SRC, "D1 flags and package-db wiring"),
                           (MAIN_SRC, "D1 flags and package-db surfaces")):
            text = path.read_text(encoding="utf-8")
            self.assertIn("Note [%s]" % note, text)
            self.assertIn("See Note [%s]" % note, text)

    def test_no_hadrian_residue(self) -> None:
        for path in (CABAL_FILE, CLI_SRC, MAIN_SRC):
            text = path.read_text(encoding="utf-8")
            for match in re.finditer(r"hadrian", text, re.IGNORECASE):
                context = text[max(0, match.start() - 8):match.end() + 8]
                self.assertIn(
                    "hadrian-free", context.lower(),
                    "%s: non-Hadrian-free hadrian reference: %s"
                    % (path.name, context),
                )

    def test_no_python_reference(self) -> None:
        token = re.compile(r"[A-Za-z0-9_']*python3?[A-Za-z0-9_']*", re.IGNORECASE)
        prose = re.compile(r"(no|zero|without)\s+$", re.IGNORECASE)
        for path in (CABAL_FILE, CLI_SRC, MAIN_SRC):
            text = path.read_text(encoding="utf-8")
            for match in token.finditer(text):
                prefix = text[max(0, match.start() - 16):match.start()]
                self.assertIsNotNone(
                    prose.search(prefix),
                    "%s: python reference outside negative prose: %s"
                    % (path.name, match.group(0)),
                )

    def test_test_spawns_no_nested_nix(self) -> None:
        text = THIS_TEST.read_text(encoding="utf-8")
        self.assertNotIn("nix " + "develop", text)
        self.assertIn('shutil.which("javac")', text)


class RegressionTest(unittest.TestCase):
    """Regression: the pre-D1 fall-through is repaired in-process."""

    def test_regression_show_flags_served_in_process(self) -> None:
        proc = run_probe(["--show-flags", "--make"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn(b"make=yes", proc.stdout.splitlines())
        self.assertEqual(proc.stderr, b"")

    def test_regression_resolve_pkgs_served_in_process(self) -> None:
        with write_db(SAMPLE_DB) as tmp:
            proc = run_probe(
                ["--resolve-pkgs", EPOCH_FP, "--db", tmp],
                env=epoch_env(),
            )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, EXPECTED_DEFAULT)

    def test_regression_self_check_green(self) -> None:
        proc = run_probe(["--self-check"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        match = re.search(r"self-check: ok \((\d+) checks\)", proc.stdout.decode("utf-8"))
        self.assertIsNotNone(match, proc.stdout)
        assert match is not None
        self.assertGreaterEqual(int(match.group(1)), 33)


class PositiveTest(unittest.TestCase):
    """Positive (+): valid CLI and package-db queries resolve."""

    def test_positive_full_surface_summary_byte_identical(self) -> None:
        proc = run_probe(["--show-flags", *FULL_ARGV])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.decode("utf-8"), FULL_SUMMARY)

    def test_positive_empty_show_flags(self) -> None:
        proc = run_probe(["--show-flags"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("make=no", proc.stdout.decode("utf-8").splitlines())

    def test_positive_response_file_roundtrip(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            inner = Path(tmp) / "inner.rsp"
            outer = Path(tmp) / "outer.rsp"
            inner.write_text('-odir "my obj"\n', encoding="utf-8")
            outer.write_text("@%s\n--info 'My Main.hs'\n" % inner, encoding="utf-8")
            proc = run_probe(["--show-flags", "@%s" % outer, "--make"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("odir=my obj", proc.stdout.decode("utf-8").splitlines())
        self.assertIn("info=yes", proc.stdout.decode("utf-8").splitlines())
        self.assertIn("source=My Main.hs", proc.stdout.decode("utf-8").splitlines())
        self.assertIn("make=yes", proc.stdout.decode("utf-8").splitlines())

    def test_positive_resolve_is_byte_stable(self) -> None:
        with write_db(SAMPLE_DB) as tmp:
            args = ["--resolve-pkgs", EPOCH_FP, "--db", tmp]
            first = run_probe(args, env=epoch_env())
            second = run_probe(args, env=epoch_env(), cwd=UNIFIED_DIR)
        self.assertEqual(first.returncode, 0, first.stderr)
        self.assertEqual(second.stdout, first.stdout)
        self.assertEqual(first.stdout, EXPECTED_DEFAULT)

    def test_positive_resolve_hide_all_plus_package(self) -> None:
        with write_db(SAMPLE_DB) as tmp:
            proc = run_probe(
                ["--resolve-pkgs", EPOCH_FP, "--db", tmp,
                 "--", "-hide-all-packages", "-package", "base"],
                env=epoch_env(),
            )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.decode("utf-8").splitlines(), [UID_BASE])

    def test_positive_resolve_package_id_exposes_hidden(self) -> None:
        with write_db(SAMPLE_DB) as tmp:
            proc = run_probe(
                ["--resolve-pkgs", EPOCH_FP, "--db", tmp,
                 "--", "-hide-all-packages", "-package-id", UID_CONTAINERS],
                env=epoch_env(),
            )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.decode("utf-8").splitlines(), [UID_CONTAINERS])

    def test_positive_non_conf_files_ignored(self) -> None:
        extra = dict(SAMPLE_DB)
        extra["notes.txt"] = "name: fake\nversion: 0\nid: fake-0\n"
        with write_db(extra) as tmp:
            proc = run_probe(
                ["--resolve-pkgs", EPOCH_FP, "--db", tmp],
                env=epoch_env(),
            )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, EXPECTED_DEFAULT)

    def test_positive_surfaces_ignore_failing_python_shims(self) -> None:
        with tempfile.TemporaryDirectory() as shims:
            for name in ("python", "python3"):
                shim = Path(shims) / name
                shim.write_text(
                    "#!/bin/sh\necho 'shadowed python invoked' >&2\nexit 3\n",
                    encoding="utf-8",
                )
                shim.chmod(shim.stat().st_mode | stat.S_IEXEC | stat.S_IXGRP | stat.S_IXOTH)
            env = {"PATH": shims}
            with write_db(SAMPLE_DB) as tmp:
                cases = [
                    (["--show-flags", "--make"], None),
                    (["--resolve-pkgs", EPOCH_FP, "--db", tmp],
                     {"UNIFIED_GHC_PKG_EPOCH": EPOCH_ENV}),
                    (["--self-check"], None),
                ]
                for args, extra in cases:
                    probe_env = dict(env)
                    if extra is not None:
                        probe_env.update(extra)
                    proc = run_probe(args, env=probe_env)
                    self.assertEqual(proc.returncode, 0, "%s: %s" % (args, proc.stderr))
                    self.assertNotEqual(proc.stdout, b"", str(args))
                    self.assertNotIn(b"shadowed python invoked", proc.stderr)

    def test_positive_cabal_build_offline(self) -> None:
        built_binary()


class NegativeTest(unittest.TestCase):
    """Negative (-): every refusal fails closed with zero stdout."""

    def check_refused(self, args: list[str], needle: str,
                      env: dict[str, str] | None = None) -> None:
        proc = run_probe(args, env=env)
        self.assertEqual(proc.returncode, 1, "accepted: %r" % (args,))
        self.assertEqual(proc.stdout, b"", "leaked stdout for %r" % (args,))
        self.assertIn(needle.encode("utf-8"), proc.stderr, str(args))

    def test_negative_show_flags_exact_goldens(self) -> None:
        for args, golden in (
            (["--show-flags", "--nonexistent-flag-xyz"], GOLDEN_UNRECOGNISED),
            (["--show-flags", "--show-iface"], GOLDEN_MISSING.replace("-odir", "--show-iface")),
            (["--show-flags", "-On"], GOLDEN_MALFORMED),
        ):
            proc = run_probe(args)
            self.assertEqual(proc.returncode, 1, str(args))
            self.assertEqual(proc.stdout, b"", str(args))
            self.assertEqual(proc.stderr.decode("utf-8").strip(), golden, str(args))

    def test_negative_show_flags_missing_response_file(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            missing = str(Path(tmp) / "absent.rsp")
            self.check_refused(
                ["--show-flags", "@%s" % missing],
                "response file not found: %s" % missing,
            )

    def test_negative_show_flags_cycle(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            cyc = Path(tmp) / "cyc.rsp"
            cyc.write_text("@%s\n" % cyc, encoding="utf-8")
            self.check_refused(
                ["--show-flags", "@%s" % cyc],
                "response file cycle detected: ",
            )

    def test_negative_show_flags_over_depth(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            count = 20
            paths = [Path(tmp) / ("deep%d.rsp" % i) for i in range(count)]
            for i, path in enumerate(paths):
                if i + 1 < count:
                    path.write_text("@%s\n" % paths[i + 1], encoding="utf-8")
                else:
                    path.write_text("--make\n", encoding="utf-8")
            self.check_refused(
                ["--show-flags", "@%s" % paths[0]],
                "response file nesting too deep",
            )

    def test_negative_resolve_missing_presenter(self) -> None:
        self.check_refused(
            ["--resolve-pkgs"], "--resolve-pkgs wants a presenting epoch fingerprint",
            env=epoch_env(),
        )

    def test_negative_resolve_missing_epoch_env(self) -> None:
        with write_db(SAMPLE_DB) as tmp:
            self.check_refused(
                ["--resolve-pkgs", EPOCH_FP, "--db", tmp],
                "UNIFIED_GHC_PKG_EPOCH is not set",
            )

    def test_negative_resolve_malformed_epoch_env(self) -> None:
        with write_db(SAMPLE_DB) as tmp:
            self.check_refused(
                ["--resolve-pkgs", EPOCH_FP, "--db", tmp],
                "bad expected epoch triple",
                env={"UNIFIED_GHC_PKG_EPOCH": "nope"},
            )

    def test_negative_resolve_malformed_presenter(self) -> None:
        with write_db(SAMPLE_DB) as tmp:
            self.check_refused(
                ["--resolve-pkgs", "zz", "--db", tmp],
                "malformed presenting fingerprint",
                env=epoch_env(),
            )

    def test_negative_resolve_stale_presenter(self) -> None:
        with write_db(SAMPLE_DB) as tmp:
            self.check_refused(
                ["--resolve-pkgs", "0" * 64, "--db", tmp],
                "stale package-db epoch",
                env=epoch_env(),
            )

    def test_negative_resolve_unknown_package(self) -> None:
        with write_db(SAMPLE_DB) as tmp:
            self.check_refused(
                ["--resolve-pkgs", EPOCH_FP, "--db", tmp,
                 "--", "-hide-all-packages", "-package", "nope"],
                "unknown package: nope",
                env=epoch_env(),
            )

    def test_negative_resolve_unknown_unit_id(self) -> None:
        with write_db(SAMPLE_DB) as tmp:
            self.check_refused(
                ["--resolve-pkgs", EPOCH_FP, "--db", tmp,
                 "--", "-package-id", "missing-0"],
                "unknown unit id: missing-0",
                env=epoch_env(),
            )

    def test_negative_resolve_bad_flag(self) -> None:
        with write_db(SAMPLE_DB) as tmp:
            self.check_refused(
                ["--resolve-pkgs", EPOCH_FP, "--db", tmp, "--", "-frobnicate"],
                "bad package flag: -frobnicate",
                env=epoch_env(),
            )

    def test_negative_resolve_stray_flag_before_separator(self) -> None:
        with write_db(SAMPLE_DB) as tmp:
            self.check_refused(
                ["--resolve-pkgs", EPOCH_FP, "--db", tmp, "-package"],
                "unexpected flag",
                env=epoch_env(),
            )

    def test_negative_resolve_stray_argument(self) -> None:
        with write_db(SAMPLE_DB) as tmp:
            self.check_refused(
                ["--resolve-pkgs", EPOCH_FP, "blah"],
                "unexpected argument",
                env=epoch_env(),
            )

    def test_negative_resolve_double_separator(self) -> None:
        with write_db(SAMPLE_DB) as tmp:
            self.check_refused(
                ["--resolve-pkgs", EPOCH_FP, "--db", tmp, "--", "--"],
                "at most one -- separator",
                env=epoch_env(),
            )

    def test_negative_resolve_db_without_directory(self) -> None:
        self.check_refused(
            ["--resolve-pkgs", EPOCH_FP, "--db"],
            "--db wants a directory",
            env=epoch_env(),
        )

    def test_negative_resolve_missing_db_directory(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            self.check_refused(
                ["--resolve-pkgs", EPOCH_FP, "--db", str(Path(tmp) / "absent")],
                "cannot read package-db directory",
                env=epoch_env(),
            )

    def test_negative_resolve_malformed_conf(self) -> None:
        with write_db({"broken.conf": "name: base\n"}) as tmp:
            self.check_refused(
                ["--resolve-pkgs", EPOCH_FP, "--db", tmp],
                "malformed package-db entry",
                env=epoch_env(),
            )

    def test_negative_resolve_dangling_dep(self) -> None:
        conf = (
            "name: base\nversion: 4.20.0.0\nid: base-4.20.0.0-cccc\n"
            "depends: ghost-0\n"
        )
        with write_db({"base.conf": conf}) as tmp:
            self.check_refused(
                ["--resolve-pkgs", EPOCH_FP, "--db", tmp],
                "dangling unit dependency",
                env=epoch_env(),
            )

    def test_negative_resolve_cycle(self) -> None:
        first = "name: a\nversion: 1\nid: a-1\ndepends: b-1\n"
        second = "name: b\nversion: 1\nid: b-1\ndepends: a-1\n"
        with write_db({"a.conf": first, "b.conf": second}) as tmp:
            self.check_refused(
                ["--resolve-pkgs", EPOCH_FP, "--db", tmp],
                "cyclic unit dependencies",
                env=epoch_env(),
            )

    def test_negative_resolve_duplicate_unit_id(self) -> None:
        with write_db({"x.conf": CONF_BASE, "y.conf": CONF_BASE}) as tmp:
            self.check_refused(
                ["--resolve-pkgs", EPOCH_FP, "--db", tmp],
                "duplicate unit id",
                env=epoch_env(),
            )


if __name__ == "__main__":
    unittest.main()

