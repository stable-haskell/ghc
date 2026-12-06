# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B4++ (unified:w165-native-cli-opts).

Phase B4+ left ``native-hs/native-cli/JarMain.hs`` with three gaps:
GHC probe spellings (``--numeric-version``,
``--supported-extensions``, ``--supported-languages``,
``--print-libdir``) died in the compiler parser as unknown flags, and
daemon-shaped argv (``--daemon``/``--lsp``/``--dap``/``--mcp``/...)
likewise died at parse time -- the ``PlanServeDaemon`` branch past the
shared fold was unreachable dead code, so no argv ever exercised the
``planUnifiedDriver`` daemon classification in this CLI.

Phase B4++ closes both without touching ``native-hs/driver/``
(``w164-slot-04``), ``native-hs/ghcd/`` (``w164-slot-07``),
``native-hs/codegen/`` (``w163-slot-02``), or ``Makefile``:

* probe precedence (exact-token wins, in order): ``--help``, then
  ``--version``, then ``--numeric-version`` (bare ``0.1.0``), then
  ``--info``, then ``--supported-extensions`` (the shared curated
  ``knownExtensionNames`` table, one per line), then
  ``--supported-languages`` (the four pinned editions), then
  ``--print-libdir`` (shared discovery, ``<home>/libexec/ghc-jvm``;
  undiscoverable installs refuse exit 2 like compilation). Every pure
  probe exits 0 on stdout with empty stderr and no install discovery
  (``--print-libdir`` discovery IS the probe), no compilation, and no
  process delegation. ``--FLAG=`` shapes are not probes and refuse at
  parse time with exit 2.
* daemon gate: argv carrying any ``hasDaemonToken`` member plans the
  RAW argv through ``planUnifiedDriver`` -- daemon shapes answer the
  capability refusal (no serve lane linked here), mixed shapes answer
  the shared daemon usage; both exit 2 with the CLI usage beside
  them. Documented by the new ``Note [Unified native-CLI opts]`` (see
  ``See Note [Unified native-CLI opts]`` in ``JarMain.hs``).

Regression: the exact B4/B4+ contracts keep holding. ``--help``,
``--version``, and ``--info`` keep their bytes and exit 0 (and win
over the new probes and daemon tokens); backend conflicts,
``-fno-code``-with-explicit-leg violations, unknown flags, missing
sources, and a lone ``-fno-code`` behave byte-identically (lone
``-fno-code`` still reaches install discovery); the strict warning
family stays clean.

Positive (+): the new surfaces behave deterministically end to end
through the built binary. Probes print their pinned bytes, win over
conflicts/capability violations/missing sources/daemon tokens, and
stay byte-identical across repeats; daemon singles answer the exact
capability diagnostic naming the rendered mode (including
``--mcp --seed`` pairs); ``--print-libdir`` without an install
refuses ``install undiscoverable`` with exit 2 and no usage text.

Negative (-): malformed shapes refuse fail-closed and
deterministically. Every ``--FLAG=`` probe spelling refuses as an
unknown flag; bare ``--daemon``/``--seed`` and mixed
daemon+compiler shapes refuse with the shared daemon usage; every
refusal exits exactly 2; probes emit no usage text and (except
``--print-libdir``) never touch install discovery. The entry adds
no process delegation and no Python interpreter dependency.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
NATIVE_CLI = ROOT / "native-hs" / "native-cli"
JAR_MAIN = NATIVE_CLI / "JarMain.hs"
DRIVER = ROOT / "native-hs" / "driver"
UNIFIED_BACKEND = DRIVER / "UnifiedBackend.hs"
UNIFIED_CLI = DRIVER / "UnifiedCli.hs"
CLICOMPLETIONS = DRIVER / "CliHelpAndCompletions.hs"

PINNED_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

BINARY_REL = Path(".build") / "native-cli" / "bin" / "jvm-unknown-java25-ghc-native"

# The exact warning family the slice must compile clean under.
STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]

LEG_FLAGS = ["-fjvm", "-fllvm", "-fasm", "-fclr", "-fwasmgc"]

DAEMON_USAGE_FIRST = (
    "usage: ghcd (--lsp | --dap | --mcp [--seed FILE]... "
    "| --version | --health | --self-check)"
)

LANGUAGES = ["Haskell98", "Haskell2010", "GHC2021", "GHC2024"]

EXT_ANCHORS = {"TemplateHaskell", "OverloadedStrings", "GADTs", "DataKinds"}


def _find_ghc() -> str:
    for cand in (os.environ.get("PINNED_GHC"), PINNED_DEFAULT, "ghc"):
        if cand and shutil.which(cand):
            return cand
    raise unittest.SkipTest("pinned GHC 9.14 not found")


def _cli_binary() -> Path:
    override = os.environ.get("NATIVE_JAR_BIN")
    if override:
        candidate = Path(override)
        if candidate.is_file() and os.access(candidate, os.X_OK):
            return candidate
        raise AssertionError(
            f"NATIVE_JAR_BIN={override!r} is not an executable file; "
            "run `make native-jar-build` first"
        )
    candidate = ROOT / BINARY_REL
    if candidate.is_file() and os.access(candidate, os.X_OK):
        return candidate
    raise AssertionError(
        f"built native CLI missing at {candidate}; "
        "run `make native-jar-build` first"
    )


def _child_env(extra: dict[str, str] | None = None) -> dict[str, str]:
    """Hermetic child env: drop any ambient install override so the
    undiscoverable lanes deterministically stop at install discovery."""
    env = dict(os.environ)
    env.pop("GHC_JVM_HOME", None)
    if extra:
        env.update(extra)
    return env


def _run_cli(binary: Path, args: list[str], cwd: Path,
             env: dict[str, str] | None = None) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [str(binary), *args],
        capture_output=True, text=True, timeout=120,
        cwd=str(cwd), env=env if env is not None else _child_env(),
    )


def _code_lines(path: Path) -> list[str]:
    """Lines that are not full-line ``--`` comments (doc prose may name
    the consumed APIs without depending on them ad hoc)."""
    out = []
    for line in path.read_text(encoding="utf-8").splitlines():
        if line.lstrip().startswith("--"):
            continue
        out.append(line)
    return out


def _capability_first(mode: str) -> str:
    return (f"source-to-jar refuses daemon mode {mode} "
            "(no serve lane in this CLI)")


class UnifiedW165NativeCliOptsTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.binary = _cli_binary()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w165-native-cli-"))
        cls.env = _child_env()

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    # -- regression leg -------------------------------------------------
    def test_regression_help_bytes(self) -> None:
        """``--help`` keeps its bytes and exit 0, including the shared
        backend spellings segment, the ``--info`` synopsis, and the new
        probe synopsis."""
        proc = _run_cli(self.binary, ["--help"], self.tmp, self.env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("usage:", proc.stdout)
        self.assertIn("Backend selection (unified single binary):", proc.stdout)
        for flag in LEG_FLAGS:
            self.assertIn(flag, proc.stdout)
        self.assertIn("[--info]", proc.stdout)
        self.assertIn("--info prints target", proc.stdout)
        for token in ("[--numeric-version]", "--supported-extensions",
                      "--supported-languages", "--print-libdir"):
            self.assertIn(token, proc.stdout)

    def test_regression_old_probes_win_over_new(self) -> None:
        """``--help``/``--version``/``--info`` keep their precedence
        over the new probes and daemon tokens."""
        for probe in (["--numeric-version", "--help"],
                      ["--supported-extensions", "--help"],
                      ["--help", "--supported-languages"],
                      ["--print-libdir", "--help"],
                      ["--version", "--numeric-version"],
                      ["--numeric-version", "--version"],
                      ["--info", "--daemon"],
                      ["--version", "--lsp"]):
            with self.subTest(probe=probe):
                proc = _run_cli(self.binary, probe, self.tmp, self.env)
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertEqual(proc.stderr, "")

    def test_regression_version_bytes(self) -> None:
        proc = _run_cli(self.binary, ["--version"], self.tmp, self.env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("0.1.0-prototype", proc.stdout)
        self.assertIn("target jvm-unknown-java25", proc.stdout)

    def test_regression_info_bytes(self) -> None:
        """``--info`` keeps its B4+ bytes: version line first, default
        plan line, backends line, packages line."""
        proc = _run_cli(self.binary, ["--info"], self.tmp, self.env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("0.1.0-prototype", proc.stdout)
        self.assertIn("default plan: compile -fjvm (", proc.stdout)
        self.assertIn("backends: -fasm -fclr -fjvm -fllvm -fwasmgc",
                      proc.stdout)
        self.assertIn("packages: -package template-haskell", proc.stdout)

    def test_regression_conflict_bytes_preserved(self) -> None:
        proc = _run_cli(self.binary, ["-fjvm", "-fllvm", "T1.hs"],
                        self.tmp, self.env)
        self.assertEqual(proc.returncode, 2, proc.stderr)
        first = proc.stderr.splitlines()[0]
        self.assertEqual(first, "conflicting backends: -fjvm and -fllvm")
        self.assertIn("usage:", proc.stderr)

    def test_regression_unknown_flag_still_parse_time(self) -> None:
        proc = _run_cli(self.binary, ["-O3", "T1.hs"], self.tmp, self.env)
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertIn("unknown or incomplete flag: -O3", proc.stderr)

    def test_regression_missing_source(self) -> None:
        proc = _run_cli(self.binary, [], self.tmp, self.env)
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertIn("missing source file", proc.stderr)

    def test_regression_fno_code_alone_stays_ordinary(self) -> None:
        proc = _run_cli(self.binary, ["-c", "-fno-code", "T1.hs"],
                        self.tmp, self.env)
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertIn("install undiscoverable", proc.stderr)
        self.assertNotIn("conflicting", proc.stderr)

    def test_regression_notes_defined_once(self) -> None:
        """The plan, info, and opts Notes are each defined once
        (``JarMain.hs``) and every reference resolves; driver-owned
        files define none of them."""
        jar_src = JAR_MAIN.read_text(encoding="utf-8")
        for title in ("Unified native-CLI plan", "Unified native-CLI info",
                      "Unified native-CLI opts"):
            with self.subTest(title=title):
                self.assertEqual(
                    len(re.findall(rf"^-- Note \[{re.escape(title)}\]",
                                   jar_src, re.M)), 1)
                self.assertGreaterEqual(
                    len(re.findall(rf"See Note \[{re.escape(title)}\]",
                                   jar_src)), 1)
        self.assertIn("See Note [Unified driver end-to-end]", jar_src)
        self.assertIn("See Note [Unified backend handoff]", jar_src)
        self.assertNotRegex(
            jar_src, r"^-- Note \[Unified driver end-to-end\]",
            "JarMain.hs must not redefine the driver-owned Note")
        self.assertNotRegex(
            jar_src, r"^-- Note \[Unified backend handoff\]",
            "JarMain.hs must not redefine the driver-owned Note")
        for path in (UNIFIED_BACKEND, UNIFIED_CLI, CLICOMPLETIONS):
            src = path.read_text(encoding="utf-8")
            for title in ("Unified native-CLI plan", "Unified native-CLI info",
                          "Unified native-CLI opts"):
                self.assertNotRegex(
                    src, rf"^-- Note \[{re.escape(title)}\]",
                    f"{path.name} must not define this slice's Note")

    def test_regression_no_adhoc_backend_parsing_or_spawn(self) -> None:
        """The entry consumes the shared fold and the shared extension
        table instead of re-matching spellings: ``planUnifiedDriver``,
        ``hasDaemonToken``, and ``knownExtensionNames`` are imported
        and applied in code, the old ``selectBackend`` call site is
        gone, no ``--backend`` literal is matched, and the dispatch
        path contains no process delegation or Python interpreter
        dependency (comments excluded)."""
        code = "\n".join(_code_lines(JAR_MAIN))
        for token in ("planUnifiedDriver", "renderDriverPlan",
                      "renderServeMode", "hasDaemonToken",
                      "knownExtensionNames", "explicitHomeOf",
                      "printLibdirOf", "nativeNumericVersion",
                      "supportedLanguages", "runPrintLibdir",
                      "nativeInfo", "import UnifiedCli",
                      "import CliHelpAndCompletions", "cjArgv"):
            self.assertIn(token, code)
        self.assertNotIn("selectBackend", code)
        self.assertNotIn('"--backend', code)
        self.assertNotRegex(code, r"(?m)^import System\.Process")
        for token in ("createProcess", "readProcess", "callProcess",
                      "spawnProcess", "readCreateProcess", "callCommand",
                      "spawnCommand", "subprocess", "System.Process"):
            self.assertNotIn(token.lower(), code.lower(),
                             f"JarMain.hs references {token}")
        self.assertNotIn("python", code.lower(),
                         "JarMain.hs references a Python interpreter")

    def test_regression_strict_lane_gate_compiles(self) -> None:
        """The touched entry typechecks under the mandated strict
        warning family (``-fno-code``: no code emitted)."""
        ghc = self.ghc
        with tempfile.TemporaryDirectory() as tmp:
            objdir = Path(tmp) / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            probe = subprocess.run(
                [ghc, "--make", "-fno-code", *STRICT_FLAGS,
                 "-hide-all-packages",
                 "-package", "base", "-package", "containers",
                 "-package", "directory", "-package", "filepath",
                 "-package", "unix", "-package", "bytestring",
                 "-package", "text",
                 "-inative-hs/native-cli", "-inative-hs/driver",
                 "-inative-hs/frontend-tools", "-inative-hs/jstg",
                 "-inative-hs/plan", "-inative-hs/ghcd",
                 "-outputdir", str(objdir),
                 str(JAR_MAIN)],
                capture_output=True, text=True, timeout=590,
                cwd=str(ROOT),
            )
            self.assertEqual(probe.returncode, 0,
                             "strict lane gate failed:\n"
                             + probe.stderr[-4000:])

    # -- positive (+) leg ------------------------------------------------
    def test_positive_numeric_version(self) -> None:
        """``--numeric-version`` prints the bare number on stdout,
        exits 0 with empty stderr, and wins over conflicts,
        capability violations, missing sources, and daemon tokens."""
        proc = _run_cli(self.binary, ["--numeric-version"],
                        self.tmp, self.env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, "0.1.0\n")
        self.assertEqual(proc.stderr, "")
        for args in (["--numeric-version", "-fjvm", "-fllvm", "T1.hs"],
                     ["--numeric-version", "-fno-code", "-fwasmgc", "T1.hs"],
                     ["-fjvm", "--numeric-version", "T1.hs"],
                     ["--numeric-version", "--lsp", "T1.hs"],
                     ["--numeric-version"]):
            with self.subTest(args=args):
                probe = _run_cli(self.binary, args, self.tmp, self.env)
                self.assertEqual(probe.returncode, 0, probe.stderr)
                self.assertEqual(probe.stdout, "0.1.0\n")
                self.assertNotIn("install undiscoverable", probe.stderr)

    def test_positive_supported_languages(self) -> None:
        """``--supported-languages`` prints the four pinned editions,
        one per line, exits 0, and wins over refusals."""
        proc = _run_cli(self.binary, ["--supported-languages"],
                        self.tmp, self.env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.splitlines(), LANGUAGES)
        self.assertEqual(proc.stderr, "")
        for args in (["--supported-languages", "-fjvm", "-fllvm", "T1.hs"],
                     ["--supported-languages", "--daemon"]):
            with self.subTest(args=args):
                probe = _run_cli(self.binary, args, self.tmp, self.env)
                self.assertEqual(probe.returncode, 0, probe.stderr)
                self.assertEqual(probe.stdout.splitlines(), LANGUAGES)

    def test_positive_supported_extensions(self) -> None:
        """``--supported-extensions`` prints the shared curated table:
        nonempty identifier-shaped unique lines carrying the anchor
        extensions, exits 0, and wins over refusals."""
        proc = _run_cli(self.binary, ["--supported-extensions"],
                        self.tmp, self.env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stderr, "")
        lines = proc.stdout.splitlines()
        self.assertGreaterEqual(len(lines), 70, proc.stdout[:500])
        self.assertEqual(len(set(lines)), len(lines),
                         "extension lines must be unique")
        for line in lines:
            self.assertRegex(line, r"^[A-Z][A-Za-z0-9_']+$",
                             f"extension line is not a bare name: {line!r}")
        for anchor in EXT_ANCHORS:
            self.assertIn(anchor, lines)
        for args in (["--supported-extensions", "-fjvm", "-fllvm", "T1.hs"],
                     ["--supported-extensions", "--dap"]):
            with self.subTest(args=args):
                probe = _run_cli(self.binary, args, self.tmp, self.env)
                self.assertEqual(probe.returncode, 0, probe.stderr)
                self.assertEqual(probe.stdout, proc.stdout)

    def test_positive_print_libdir_refuses_without_install(self) -> None:
        """``--print-libdir`` without an install refuses exactly like
        the compile path's discovery failure: exit 2, the
        ``install undiscoverable`` diagnostic, and no usage text."""
        for args in (["--print-libdir"],
                     ["--print-libdir", "T1.hs"],
                     ["--print-libdir", "--home", "/nonexistent-w165"]):
            with self.subTest(args=args):
                proc = _run_cli(self.binary, args, self.tmp, self.env)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertIn("install undiscoverable", proc.stderr)
                self.assertNotIn("usage:", proc.stderr)
                self.assertNotIn("usage:", proc.stdout)
                self.assertEqual(proc.stdout, "")
        bogus = _child_env({"GHC_JVM_HOME": "/nonexistent-w165"})
        proc = _run_cli(self.binary, ["--print-libdir"], self.tmp, bogus)
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertIn("install undiscoverable", proc.stderr)

    def test_positive_daemon_singles_refuse_capability(self) -> None:
        """Daemon shapes plan through the shared fold and refuse with
        the capability diagnostic naming the rendered mode, plus the
        CLI usage, exit 2 -- the previously dead ``PlanServeDaemon``
        branch is now live."""
        cases = [
            (["--lsp"], "lsp"),
            (["--dap"], "dap"),
            (["--mcp"], "mcp"),
            (["--health"], "health"),
            (["--self-check"], "self-check"),
            (["--mcp", "--seed", "s1"], "mcp --seed s1"),
        ]
        for args, mode in cases:
            with self.subTest(args=args):
                proc = _run_cli(self.binary, args, self.tmp, self.env)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertEqual(proc.stderr.splitlines()[0],
                                 _capability_first(mode))
                self.assertIn("usage:", proc.stderr)

    def test_positive_daemon_bare_tokens_refuse_shared_usage(self) -> None:
        """Bare ``--daemon``/``--seed`` shapes are mixed modes: the
        fold answers the shared daemon usage first, then the CLI
        usage, exit 2."""
        for args in (["--daemon"], ["--seed", "x"],
                     ["--daemon", "T1.hs"], ["--lsp", "T1.hs"],
                     ["--mcp", "--seed", "s", "T1.hs"]):
            with self.subTest(args=args):
                proc = _run_cli(self.binary, args, self.tmp, self.env)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertEqual(proc.stderr.splitlines()[0],
                                 DAEMON_USAGE_FIRST)
                self.assertIn("usage:", proc.stderr)

    def test_positive_probes_deterministic(self) -> None:
        """Repeated and reordered probe invocations print
        byte-identical bytes."""
        for probe in (["--numeric-version"], ["--supported-languages"],
                      ["--supported-extensions"], ["--info"]):
            with self.subTest(probe=probe):
                first = _run_cli(self.binary, probe, self.tmp, self.env)
                second = _run_cli(self.binary, ["-fjvm", *probe],
                                  self.tmp, self.env)
                self.assertEqual(first.returncode, 0, first.stderr)
                self.assertEqual(first.stdout, second.stdout)

    # -- negative (-) leg -------------------------------------------------
    def test_negative_probe_equals_shapes_refused(self) -> None:
        """No ``--FLAG=`` spelling is a probe: single and mixed shapes
        refuse at parse time with exit 2 and the unknown-flag
        diagnostic."""
        cases = [
            (["--numeric-version=x"],
             "unknown or incomplete flag: --numeric-version=x"),
            (["--supported-extensions=jvm", "T1.hs"],
             "unknown or incomplete flag: --supported-extensions=jvm"),
            (["--supported-languages=jvm", "T1.hs"],
             "unknown or incomplete flag: --supported-languages=jvm"),
            (["--print-libdir=x", "T1.hs"],
             "unknown or incomplete flag: --print-libdir=x"),
        ]
        for args, hint in cases:
            with self.subTest(args=args):
                proc = _run_cli(self.binary, args, self.tmp, self.env)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertIn(hint, proc.stderr)
                self.assertIn("usage:", proc.stderr)

    def test_negative_probes_side_effect_free(self) -> None:
        """Pure probes emit no usage text and never touch install
        discovery (``--print-libdir`` discovery IS the probe, so it
        is excluded here)."""
        for args in (["--numeric-version"], ["--supported-extensions"],
                     ["--supported-languages"], ["--info"]):
            with self.subTest(args=args):
                proc = _run_cli(self.binary, args, self.tmp, self.env)
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertNotIn("usage:", proc.stdout)
                self.assertNotIn("usage:", proc.stderr)
                self.assertNotIn("install undiscoverable", proc.stderr)
                self.assertNotIn("install undiscoverable", proc.stdout)
                self.assertEqual(proc.stderr, "")

    def test_negative_every_refusal_exits_two(self) -> None:
        """Every refusal exits exactly 2 (never 0, 1, or a crash):
        capability, mixed-daemon, conflict, unknown-flag,
        ``--FLAG=``, missing-source, and libdir-without-install."""
        for args in (["--lsp"],
                     ["--dap"],
                     ["--mcp", "--seed", "s1"],
                     ["--daemon"],
                     ["--seed", "x"],
                     ["--lsp", "T1.hs"],
                     ["-fno-code", "-fwasmgc", "T1.hs"],
                     ["-fasm", "-fclr", "T1.hs"],
                     ["--backend=clr", "T1.hs"],
                     ["--numeric-version=x", "T1.hs"],
                     ["--supported-extensions=x", "T1.hs"],
                     ["--supported-languages=x", "T1.hs"],
                     ["--print-libdir=x", "T1.hs"],
                     ["--print-libdir"],
                     ["-O3", "T1.hs"],
                     []):
            with self.subTest(args=args):
                proc = _run_cli(self.binary, args, self.tmp, self.env)
                self.assertEqual(proc.returncode, 2,
                                 f"{args}: stdout={proc.stdout!r} "
                                 f"stderr={proc.stderr[-500:]!r}")


if __name__ == "__main__":
    unittest.main()
