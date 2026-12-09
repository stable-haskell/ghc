#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Goal 0037 Phase E1 (w258-10): wire
``GHC.Driver.InProcFrontend`` and ``GHC.Driver.UnifiedCasLinker`` into
``unified-ghc``.

``native-hs/unified-ghc`` links both libraries as Cabal dependencies
(Hadrian-free, zero Python in the built binary) and serves two new
in-process shapes dispatched from ``GHC.Driver.UnifiedCli``:

* ``--compile-inproc [--target TARGET] FILE`` reads one Haskell module
  source file and runs the full Phase-D2 pipeline
  (``runInProcFrontend`` over ``defaultFrontendConfig`` retargeted at
  ``TARGET``), rendering canonical MSTG 3.0 (``renderMstgModule``) on
  stdout;
* ``--link-cas PRESENTER [--put UID=CONTENT]... [--unit ID[:DEP1,DEP2]]...``
  inserts ``--put`` objects into an atomic in-process CAS, derives each
  unit key (``deriveCasKey``), and verifies closed-world link order
  (``linkAndVerify``) under the ``UNIFIED_GHC_CAS_EPOCH``
  (``compiler:rts:codegen:schema``) expected-epoch binding, printing
  one linked unit id per line.

Both ``cabal.project.stage1`` / ``cabal.project.stage2`` name the full
nine-package closure and ``mk/goal0037-stage12.mk`` builds both new
libraries explicitly, so the bootstrap fold covers them.

INV-QUAL-007 ``+`` / ``-`` / regression triad mapping (all legs live in
this module):

* regression: before E1 both tokens fell through to the underlying
  driver (unknown flags refused there); now the ``.cabal`` file links
  both libraries, ``UnifiedCli.hs`` classifies both shapes before the
  Phase-A fallback, the built binary serves ``--compile-inproc`` and
  ``--link-cas`` in-process, the new code is ``-Wall -Werror`` clean
  under both GHC 9.14 and GHC 9.8.4 (strict ``List.foldl'``), and
  ``--self-check`` is green with the grown corpus.
* positive (+): every supported target profile renders byte-exact
  MSTG, repeated probes are byte-stable, valid closed worlds link in
  deterministic dependency order (including the empty plan), a
  ``make -n`` dry run names every stage target, and ``cabal build
  --offline`` stays green.
* negative (-): missing/surplus operands, missing files, unknown
  targets, and every pipeline refusal fail closed through
  ``--compile-inproc``; missing/malformed epoch bindings, malformed or
  stale presenters, malformed/duplicate puts, malformed units, units
  without put content, and missing/unknown/cyclic dependencies fail
  closed through ``--link-cas`` -- every refusal exits nonzero with
  zero stdout bytes and a stderr diagnostic.

Lane rules honoured here: ``javac`` is resolved from ``PATH``
(``shutil.which``) so no nested Nix evaluation is ever spawned from
inside this test, and the one heavy ``cabal build`` runs under the
shared ``/tmp/jvm-ghc-local-build.lock`` flock.
"""

from __future__ import annotations

import fcntl
import glob as _glob
import hashlib
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
UNIFIED_DIR = ROOT / "native-hs" / "unified-ghc"
CABAL_FILE = UNIFIED_DIR / "unified-ghc.cabal"
CLI_SRC = UNIFIED_DIR / "src" / "GHC" / "Driver" / "UnifiedCli.hs"
STAGE1 = ROOT / "cabal.project.stage1"
STAGE2 = ROOT / "cabal.project.stage2"
STAGE_MK = ROOT / "mk" / "goal0037-stage12.mk"
THIS_TEST = Path(__file__).resolve()

BUILD_ROOT = ROOT / ".build" / "w258-e1-wire"
BUILD_DIR = BUILD_ROOT / "dist"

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

NINE_PACKAGES = (
    "native-hs/unified-ghc",
    "native-hs/unified-ghc-backend",
    "native-hs/unified-ghc-targets",
    "native-hs/unified-ghc-services",
    "native-hs/unified-ghc-mcp",
    "native-hs/unified-ghc-flags",
    "native-hs/unified-ghc-pkgdb",
    "native-hs/unified-ghc-frontend",
    "native-hs/unified-ghc-cas",
)

SAMPLE_MOD = "module Main where\nmain = 42\n"
EXPECTED_MSTG_DEFAULT = (
    "mstg-version: 3.0\n"
    "mstg-target: jvm25\n"
    "mstg-module: Main\n"
    "mstg-binds: 1\n"
    "bind main/0 = Lit(42)\n"
)
SUPPORTED_TARGETS = ("jvm25", "clr10", "llvm-phase-b", "wasmgc")

CAS_COMPILER = hashlib.sha256(b"w258-e1-compiler").hexdigest()
CAS_RTS = hashlib.sha256(b"w258-e1-rts").hexdigest()
CAS_CODEGEN = hashlib.sha256(b"w258-e1-codegen").hexdigest()
CAS_SCHEMA = "cas-schema/1"
CAS_MATERIAL = (
    f"compiler={CAS_COMPILER}\n"
    f"rts={CAS_RTS}\n"
    f"codegen={CAS_CODEGEN}\n"
    f"cas-schema={CAS_SCHEMA}\n"
)
CAS_FP = hashlib.sha256(CAS_MATERIAL.encode("utf-8")).hexdigest()
CAS_ENV = f"{CAS_COMPILER}:{CAS_RTS}:{CAS_CODEGEN}:{CAS_SCHEMA}"
STALE_FP = "0" * 64

EXPECTED_LINK_ORDER = b"B\nA\n"

BUILD_TIMEOUT = 900
PROBE_TIMEOUT = 60

_BINARY: Path | None = None
_BUILD_DONE = False


def tool_binary(names: list[str], envs: list[str], store_pat: str, marker: str) -> str | None:
    """Resolve a helper binary without ever invoking Nix.

    Order: explicit environment override, ``PATH``, ``~/.ghcup/bin``,
    then every ``/nix/store`` match (bounded single-directory glob,
    offline, no evaluation). Every candidate passes a ``--version``
    probe and the newest passing version wins. A nested Nix shell is
    never spawned from here: ``javac`` resolves from ``PATH``
    (checked below), so per the lane rules a nested Nix evaluation
    must not be started from inside this test.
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
        ghcup_hit = Path.home() / ".ghcup" / "bin" / name
        if ghcup_hit.is_file():
            candidates.append(str(ghcup_hit))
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
                [cabal, "build", "--project-file=%s" % STAGE1,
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
        [cabal, "list-bin", "--project-file=%s" % STAGE1,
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
    run_env.pop("UNIFIED_GHC_CAS_EPOCH", None)
    run_env.pop("UNIFIED_GHC_REAL_GHC", None)
    if env is not None:
        run_env.update(env)
    return subprocess.run(
        [str(built_binary()), *args], capture_output=True,
        timeout=PROBE_TIMEOUT, env=run_env,
        cwd=str(cwd) if cwd is not None else str(ROOT),
    )


def cas_env(extra: dict[str, str] | None = None) -> dict[str, str]:
    env = {"UNIFIED_GHC_CAS_EPOCH": CAS_ENV}
    if extra is not None:
        env.update(extra)
    return env


def write_module(text: str = SAMPLE_MOD) -> tempfile.TemporaryDirectory:
    tmp = tempfile.TemporaryDirectory(prefix="w258-e1-compile-")
    (Path(tmp.name) / "Main.hs").write_text(text, encoding="utf-8")
    return tmp


class StaticSurfaceTest(unittest.TestCase):
    """Static legs: the wiring exists and stays Hadrian/Python-free."""

    def test_owned_files_exist(self) -> None:
        for path in (CABAL_FILE, CLI_SRC, STAGE1, STAGE2, STAGE_MK, THIS_TEST):
            self.assertTrue(path.is_file(), "missing owned file: %s" % path)

    def test_cabal_links_frontend_and_cas(self) -> None:
        text = CABAL_FILE.read_text(encoding="utf-8")
        for token in ("unified-ghc-frontend", "unified-ghc-cas"):
            self.assertIn(token, text, "cabal missing %s" % token)

    def test_cabal_carries_all_strict_flags(self) -> None:
        text = CABAL_FILE.read_text(encoding="utf-8")
        for flag in STRICT_FLAGS:
            self.assertIn(flag, text, "strict flag missing: %s" % flag)

    def test_stage_projects_name_nine_package_closure(self) -> None:
        for project in (STAGE1, STAGE2):
            text = project.read_text(encoding="utf-8")
            for package in NINE_PACKAGES:
                self.assertIn(package, text, "%s misses %s" % (project.name, package))
            self.assertIn("nine-package closure", text)

    def test_makefile_builds_new_libs_explicitly(self) -> None:
        text = STAGE_MK.read_text(encoding="utf-8")
        for target in ("exe:unified-ghc",
                       "lib:unified-ghc-flags", "lib:unified-ghc-pkgdb",
                       "lib:unified-ghc-frontend", "lib:unified-ghc-cas"):
            self.assertIn(target, text, "makefile missing %s" % target)
        self.assertIn("nine-package closure", text)

    def test_cli_exports_e1_surfaces(self) -> None:
        text = CLI_SRC.read_text(encoding="utf-8")
        for token in ("serveCompileInproc", "serveLinkCas",
                      "parseCompileArgs", "parseLinkArgs",
                      "splitCasEpochQuad", "LinkRequest",
                      "UnifiedCompileInproc", "UnifiedLinkCas",
                      "GHC.Driver.InProcFrontend",
                      "GHC.Driver.UnifiedCasLinker",
                      "UNIFIED_GHC_CAS_EPOCH", "List.foldl'"):
            self.assertIn(token, text, "UnifiedCli.hs missing %s" % token)

    def test_note_cross_references_resolve(self) -> None:
        text = CLI_SRC.read_text(encoding="utf-8")
        note = "E1 in-process compile and CAS link wiring"
        self.assertIn("Note [%s]" % note, text)
        self.assertGreaterEqual(text.count("See Note [%s]" % note), 2)

    def test_no_hadrian_residue(self) -> None:
        for path in (CABAL_FILE, CLI_SRC, STAGE1, STAGE2, STAGE_MK):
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
        for path in (CABAL_FILE, CLI_SRC, STAGE1, STAGE2, STAGE_MK):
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


class CrossGhcStrictTest(unittest.TestCase):
    """The new dispatch code is ``-Wall -Werror`` clean on both GHCs."""

    INCLUDES = ("-isrc", "-i../ghcd", "-i../unified-ghc-flags/src",
                "-i../unified-ghc-pkgdb/src",
                "-i../unified-ghc-frontend/src",
                "-i../unified-ghc-cas/src")

    def probe_strict(self, version: str) -> None:
        names = ["ghc-%s" % version]
        candidates: list[str] = []
        for name in names:
            found = shutil.which(name)
            if found is not None:
                candidates.append(found)
            ghcup_hit = Path.home() / ".ghcup" / "bin" / name
            if ghcup_hit.is_file():
                candidates.append(str(ghcup_hit))
        candidates.extend(sorted(_glob.glob("/nix/store/*ghc-%s*/bin/ghc-%s" % (version, version))))
        ghc: str | None = None
        for candidate in candidates:
            if os.path.isfile(candidate) and os.access(candidate, os.X_OK):
                ghc = candidate
                break
        if ghc is None:
            raise unittest.SkipTest("no GHC %s available" % version)
        if shutil.which("javac") is None and not os.environ.get("JAVA_HOME"):
            raise unittest.SkipTest("no JDK on PATH and JAVA_HOME unset")
        with tempfile.TemporaryDirectory(prefix="w258-e1-strict-") as tmp:
            proc = subprocess.run(
                [ghc, "-Wall", "-Werror", "-fno-code", *self.INCLUDES,
                 "src/GHC/Driver/UnifiedCli.hs", "-outputdir", tmp],
                capture_output=True, text=True, timeout=300,
                cwd=str(UNIFIED_DIR),
            )
        self.assertEqual(
            proc.returncode, 0,
            "GHC %s -Wall -Werror -fno-code failed:\n%s" % (version, proc.stderr[-3000:]),
        )

    def test_strict_ghc_914(self) -> None:
        self.probe_strict("9.14")

    def test_strict_ghc_984(self) -> None:
        self.probe_strict("9.8.4")


class RegressionTest(unittest.TestCase):
    """Regression: the pre-E1 fall-through is repaired in-process."""

    def test_regression_compile_inproc_served_in_process(self) -> None:
        with write_module() as tmp:
            proc = run_probe(
                ["--compile-inproc", str(Path(tmp) / "Main.hs")],
            )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.decode("utf-8"), EXPECTED_MSTG_DEFAULT)
        self.assertEqual(proc.stderr, b"")

    def test_regression_link_cas_served_in_process(self) -> None:
        proc = run_probe(
            ["--link-cas", CAS_FP,
             "--put", "A=a-bytes", "--put", "B=b-bytes",
             "--unit", "A:B", "--unit", "B"],
            env=cas_env(),
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, EXPECTED_LINK_ORDER)
        self.assertEqual(proc.stderr, b"")

    def test_regression_self_check_green(self) -> None:
        proc = run_probe(["--self-check"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        match = re.search(r"self-check: ok \((\d+) checks\)", proc.stdout.decode("utf-8"))
        self.assertIsNotNone(match, proc.stdout)
        assert match is not None
        self.assertGreaterEqual(int(match.group(1)), 48)


class PositiveTest(unittest.TestCase):
    """Positive (+): valid in-process compiles and links resolve."""

    def test_positive_target_profile_renders(self) -> None:
        with write_module() as tmp:
            proc = run_probe(
                ["--compile-inproc", "--target", "clr10",
                 str(Path(tmp) / "Main.hs")],
            )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(
            proc.stdout.decode("utf-8"),
            EXPECTED_MSTG_DEFAULT.replace("mstg-target: jvm25", "mstg-target: clr10"),
        )

    def test_positive_all_supported_targets_serve(self) -> None:
        for target in SUPPORTED_TARGETS:
            with write_module() as tmp:
                proc = run_probe(
                    ["--compile-inproc", "--target", target,
                     str(Path(tmp) / "Main.hs")],
                )
            self.assertEqual(proc.returncode, 0, "%s: %s" % (target, proc.stderr))
            self.assertIn(
                "mstg-target: %s\n" % target,
                proc.stdout.decode("utf-8").splitlines(keepends=True),
            )

    def test_positive_compile_is_byte_stable(self) -> None:
        with write_module() as tmp:
            path = str(Path(tmp) / "Main.hs")
            first = run_probe(["--compile-inproc", path])
            second = run_probe(["--compile-inproc", path], cwd=UNIFIED_DIR)
        self.assertEqual(first.returncode, 0, first.stderr)
        self.assertEqual(second.stdout, first.stdout)
        self.assertEqual(first.stdout.decode("utf-8"), EXPECTED_MSTG_DEFAULT)

    def test_positive_link_order_deterministic(self) -> None:
        args = ["--link-cas", CAS_FP,
                "--put", "A=a-bytes", "--put", "B=b-bytes",
                "--unit", "A:B", "--unit", "B"]
        first = run_probe(args, env=cas_env())
        second = run_probe(args, env=cas_env(), cwd=UNIFIED_DIR)
        self.assertEqual(first.returncode, 0, first.stderr)
        self.assertEqual(second.stdout, first.stdout)
        self.assertEqual(first.stdout, EXPECTED_LINK_ORDER)

    def test_positive_link_single_unit(self) -> None:
        proc = run_probe(
            ["--link-cas", CAS_FP, "--put", "Solo=solo-bytes", "--unit", "Solo"],
            env=cas_env(),
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, b"Solo\n")

    def test_positive_link_empty_plan(self) -> None:
        proc = run_probe(["--link-cas", CAS_FP], env=cas_env())
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, b"")
        self.assertEqual(proc.stderr, b"")

    def test_positive_make_dry_run_names_new_libs(self) -> None:
        proc = subprocess.run(
            ["make", "-n", "-f", str(STAGE_MK), "stage1", "stage2"],
            capture_output=True, text=True, timeout=120, cwd=str(ROOT),
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for target in ("lib:unified-ghc-frontend", "lib:unified-ghc-cas"):
            self.assertIn(target, proc.stdout)


class NegativeTest(unittest.TestCase):
    """Negative (-): malformed compiles and links fail closed."""

    def test_negative_compile_needs_file(self) -> None:
        proc = run_probe(["--compile-inproc"])
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"wants a source file", proc.stderr)

    def test_negative_compile_target_needs_profile(self) -> None:
        proc = run_probe(["--compile-inproc", "--target"])
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"wants a target profile", proc.stderr)

    def test_negative_compile_target_needs_file(self) -> None:
        proc = run_probe(["--compile-inproc", "--target", "jvm25"])
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"wants a source file", proc.stderr)

    def test_negative_compile_rejects_extra_file(self) -> None:
        with write_module() as tmp:
            path = str(Path(tmp) / "Main.hs")
            proc = run_probe(["--compile-inproc", path, path])
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"at most one source file", proc.stderr)

    def test_negative_compile_rejects_missing_file(self) -> None:
        proc = run_probe(["--compile-inproc", "/nonexistent/Main.hs"])
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"cannot read source file", proc.stderr)

    def test_negative_compile_rejects_unknown_target(self) -> None:
        with write_module() as tmp:
            proc = run_probe(
                ["--compile-inproc", "--target", "bogus9",
                 str(Path(tmp) / "Main.hs")],
            )
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"inproc-frontend [mstg]", proc.stderr)

    def test_negative_compile_rejects_bad_module(self) -> None:
        with write_module("hello world\n") as tmp:
            proc = run_probe(["--compile-inproc", str(Path(tmp) / "Main.hs")])
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"inproc-frontend [parse]", proc.stderr)

    def test_negative_compile_rejects_unbound_variable(self) -> None:
        with write_module("module Main where\nmain = oops\n") as tmp:
            proc = run_probe(["--compile-inproc", str(Path(tmp) / "Main.hs")])
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"inproc-frontend [desugar]", proc.stderr)

    def test_negative_compile_rejects_non_atomic_argument(self) -> None:
        with write_module("module Main where\nmain f g x = f (g x)\n") as tmp:
            proc = run_probe(["--compile-inproc", str(Path(tmp) / "Main.hs")])
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"inproc-frontend [stg]", proc.stderr)

    def test_negative_link_needs_presenter(self) -> None:
        proc = run_probe(["--link-cas"], env=cas_env())
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"wants a presenting epoch fingerprint", proc.stderr)

    def test_negative_link_rejects_unknown_flag(self) -> None:
        proc = run_probe(["--link-cas", CAS_FP, "--bogus"], env=cas_env())
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"unexpected argument", proc.stderr)

    def test_negative_link_rejects_dangling_put(self) -> None:
        proc = run_probe(["--link-cas", CAS_FP, "--put"], env=cas_env())
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"--put wants UID=CONTENT", proc.stderr)

    def test_negative_link_rejects_dangling_unit(self) -> None:
        proc = run_probe(["--link-cas", CAS_FP, "--unit"], env=cas_env())
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"--unit wants ID", proc.stderr)

    def test_negative_link_rejects_malformed_put(self) -> None:
        proc = run_probe(
            ["--link-cas", CAS_FP, "--put", "no-equals-here"],
            env=cas_env(),
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"malformed --put", proc.stderr)

    def test_negative_link_rejects_duplicate_put(self) -> None:
        proc = run_probe(
            ["--link-cas", CAS_FP,
             "--put", "A=x", "--put", "A=y", "--unit", "A"],
            env=cas_env(),
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"duplicate --put", proc.stderr)

    def test_negative_link_rejects_malformed_unit(self) -> None:
        for spec in (":B", "A:", "A:B,,C"):
            proc = run_probe(
                ["--link-cas", CAS_FP,
                 "--put", "A=a-bytes", "--put", "B=b-bytes",
                 "--unit", spec],
                env=cas_env(),
            )
            self.assertNotEqual(proc.returncode, 0, spec)
            self.assertEqual(proc.stdout, b"", spec)
            self.assertIn(b"malformed --unit", proc.stderr, spec)

    def test_negative_link_rejects_unit_without_put(self) -> None:
        proc = run_probe(
            ["--link-cas", CAS_FP, "--put", "A=a-bytes", "--unit", "Ghost"],
            env=cas_env(),
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"missing cas object", proc.stderr)

    def test_negative_link_rejects_missing_epoch_env(self) -> None:
        proc = run_probe(["--link-cas", CAS_FP, "--unit", "A"])
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"UNIFIED_GHC_CAS_EPOCH is not set", proc.stderr)

    def test_negative_link_rejects_malformed_epoch_env(self) -> None:
        proc = run_probe(
            ["--link-cas", CAS_FP, "--unit", "A"],
            env={"UNIFIED_GHC_CAS_EPOCH": "a:b:c"},
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"bad expected epoch", proc.stderr)

    def test_negative_link_rejects_non_hex_epoch_fingerprint(self) -> None:
        bad = "%s:%s:%s:%s" % ("z" * 64, CAS_RTS, CAS_CODEGEN, CAS_SCHEMA)
        proc = run_probe(
            ["--link-cas", CAS_FP, "--unit", "A"],
            env={"UNIFIED_GHC_CAS_EPOCH": bad},
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"bad expected epoch", proc.stderr)

    def test_negative_link_rejects_malformed_presenter(self) -> None:
        proc = run_probe(
            ["--link-cas", "not-hex",
             "--put", "A=a-bytes", "--unit", "A"],
            env=cas_env(),
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"malformed presenting fingerprint", proc.stderr)

    def test_negative_link_rejects_stale_presenter(self) -> None:
        proc = run_probe(
            ["--link-cas", STALE_FP,
             "--put", "A=a-bytes", "--unit", "A"],
            env=cas_env(),
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"stale cas epoch", proc.stderr)

    def test_negative_link_rejects_unknown_dependency(self) -> None:
        proc = run_probe(
            ["--link-cas", CAS_FP,
             "--put", "A=a-bytes", "--unit", "A:Z"],
            env=cas_env(),
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"missing home unit", proc.stderr)

    def test_negative_link_rejects_cycle(self) -> None:
        proc = run_probe(
            ["--link-cas", CAS_FP,
             "--put", "A=a-bytes", "--put", "B=b-bytes",
             "--unit", "A:B", "--unit", "B:A"],
            env=cas_env(),
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"cyclic", proc.stderr)


if __name__ == "__main__":
    unittest.main()
