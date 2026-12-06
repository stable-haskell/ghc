# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B4+ (unified:w164-native-cli-info).

Phase B4 wired ``native-hs/native-cli/JarMain.hs`` to the shared
``UnifiedCli.planUnifiedDriver`` fold, but the entrypoint exposed no
introspection surface: the only way to observe the shared fold was to
attempt a compilation and read a refusal past install discovery.
Phase B4+ adds ``--info`` -- target/backend/package facts plus the
default unified-driver plan line rendered in-process through the same
fold (``renderDriverPlan`` over ``planUnifiedDriver []``) -- without
touching ``native-hs/driver/`` (``w162-slot-01``),
``native-hs/codegen/`` (``w163-slot-02``), or ``Makefile``.

``--info`` wins wherever it appears (after ``--help``/``--version``),
exits 0 on stdout, and performs no install discovery or compilation;
``--info=`` shapes are not info requests and refuse at parse time
with exit 2 like any unknown flag. Every line is derived from the
shared registry or the shared fold (``nativeVersion``,
``renderDriverPlan``, ``allBackends`` via ``describeBackendTarget`` /
``btFlag``, ``blessedPackage``), so ``--info``, ``--help``, and the
compile path cannot disagree about legs, defaults, or package policy.
Documented by the new ``Note [Unified native-CLI info]`` (see
``See Note [Unified native-CLI info]`` in ``JarMain.hs``).

Regression: the exact B4 contracts keep holding. ``--help`` and
``--version`` keep their bytes and exit 0 (and win over ``--info``
and backend flags); unknown flags, missing sources, backend
conflicts, and ``-fno-code``-with-explicit-leg violations refuse
with the byte-identical B4 diagnostics and exit 2; a lone
``-fno-code`` still clears validation and reaches install discovery;
the strict warning family stays clean.

Positive (+): the new surface behaves deterministically end to end
through the built binary. ``--info`` exits 0 with the version line,
the ``default plan: compile -fjvm (...)`` line, the five-spelling
``backends:`` line, and the blessed ``packages:`` line; it wins over
conflicts, capability violations, and missing sources without any
install discovery; repeated and reordered invocations print
byte-identical bytes.

Negative (-): malformed shapes refuse fail-closed and
deterministically. ``--info=`` spellings refuse as unknown flags
with exit 2; every refusal still exits exactly 2; ``--info`` never
emits usage text and never touches install discovery. The entry adds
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

# The registry order pinned by the w157 --help acceptance
# ("-fasm -fclr -fjvm -fllvm -fwasmgc" names the five legs).
BACKENDS_LINE = "backends: -fasm -fclr -fjvm -fllvm -fwasmgc"
PACKAGES_LINE = "packages: -package template-haskell"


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


def _child_env() -> dict[str, str]:
    """Hermetic child env: drop any ambient install override so the
    positive lanes deterministically stop at install discovery."""
    env = dict(os.environ)
    env.pop("GHC_JVM_HOME", None)
    return env


def _run_cli(binary: Path, args: list[str], cwd: Path) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [str(binary), *args],
        capture_output=True, text=True, timeout=120,
        cwd=str(cwd), env=_child_env(),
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


class UnifiedW164NativeCliTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.binary = _cli_binary()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w164-native-cli-"))

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    # -- regression leg -------------------------------------------------
    def test_regression_help_bytes(self) -> None:
        """``--help`` keeps its bytes and exit 0, including the shared
        backend spellings segment and the ``--info`` synopsis."""
        proc = _run_cli(self.binary, ["--help"], self.tmp)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("usage:", proc.stdout)
        self.assertIn("Backend selection (unified single binary):", proc.stdout)
        for flag in LEG_FLAGS:
            self.assertIn(flag, proc.stdout)

    def test_regression_help_documents_info(self) -> None:
        """``--help`` names the new introspection surface."""
        proc = _run_cli(self.binary, ["--help"], self.tmp)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("[--info]", proc.stdout)
        self.assertIn("--info prints target", proc.stdout)

    def test_regression_help_version_win_over_info(self) -> None:
        """``--help``/``--version`` win wherever they appear, including
        over ``--info`` and backend flags."""
        for probe in (["--info", "--help"], ["--help", "--info"],
                      ["--info", "--version"], ["--version", "--info"],
                      ["-fjvm", "--help"], ["--version", "-fllvm"]):
            with self.subTest(probe=probe):
                proc = _run_cli(self.binary, probe, self.tmp)
                self.assertEqual(proc.returncode, 0, proc.stderr)

    def test_regression_version_bytes(self) -> None:
        proc = _run_cli(self.binary, ["--version"], self.tmp)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("0.1.0-prototype", proc.stdout)
        self.assertIn("target jvm-unknown-java25", proc.stdout)

    def test_regression_conflict_bytes_preserved(self) -> None:
        """The B2 conflict refusal keeps its exact bytes through the
        plan fold: diagnostic first, then usage, exit 2."""
        proc = _run_cli(self.binary, ["-fjvm", "-fllvm", "T1.hs"], self.tmp)
        self.assertEqual(proc.returncode, 2, proc.stderr)
        first = proc.stderr.splitlines()[0]
        self.assertEqual(first, "conflicting backends: -fjvm and -fllvm")
        self.assertIn("usage:", proc.stderr)

    def test_regression_unknown_flag_still_parse_time(self) -> None:
        proc = _run_cli(self.binary, ["-O3", "T1.hs"], self.tmp)
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertIn("unknown or incomplete flag: -O3", proc.stderr)

    def test_regression_missing_source(self) -> None:
        proc = _run_cli(self.binary, [], self.tmp)
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertIn("missing source file", proc.stderr)

    def test_regression_fno_code_alone_stays_ordinary(self) -> None:
        """A lone ``-fno-code`` (default leg) is ordinary no-code
        compilation: it clears validation and reaches install
        discovery, never a ``conflicting`` refusal."""
        proc = _run_cli(self.binary, ["-c", "-fno-code", "T1.hs"], self.tmp)
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertIn("install undiscoverable", proc.stderr)
        self.assertNotIn("conflicting", proc.stderr)

    def test_regression_notes_defined_once(self) -> None:
        """The native-CLI plan and info Notes are each defined once
        (``JarMain.hs``) and every native-cli reference resolves -- no
        dangling ``See Note`` and no same-file duplicate. The B2/B3
        handoff and end-to-end Notes keep their single driver
        definitions, which this slice references but never redefines
        (other slots own those files)."""
        jar_src = JAR_MAIN.read_text(encoding="utf-8")
        self.assertEqual(
            len(re.findall(r"^-- Note \[Unified native-CLI plan\]",
                           jar_src, re.M)), 1)
        self.assertGreaterEqual(
            len(re.findall(r"See Note \[Unified native-CLI plan\]",
                           jar_src)), 1)
        self.assertEqual(
            len(re.findall(r"^-- Note \[Unified native-CLI info\]",
                           jar_src, re.M)), 1)
        self.assertGreaterEqual(
            len(re.findall(r"See Note \[Unified native-CLI info\]",
                           jar_src)), 1)
        self.assertIn("See Note [Unified driver end-to-end]", jar_src)
        self.assertIn("See Note [Unified backend handoff]", jar_src)
        self.assertNotRegex(
            jar_src, r"^-- Note \[Unified driver end-to-end\]",
            "JarMain.hs must not redefine the driver-owned Note")
        self.assertNotRegex(
            jar_src, r"^-- Note \[Unified backend handoff\]",
            "JarMain.hs must not redefine the driver-owned Note")
        for path in (UNIFIED_BACKEND, UNIFIED_CLI):
            src = path.read_text(encoding="utf-8")
            self.assertNotRegex(
                src, r"^-- Note \[Unified native-CLI plan\]",
                f"{path.name} must not define this slice's Note")
            self.assertNotRegex(
                src, r"^-- Note \[Unified native-CLI info\]",
                f"{path.name} must not define this slice's Note")

    def test_regression_no_adhoc_backend_parsing_or_spawn(self) -> None:
        """The entry consumes the shared fold instead of re-matching
        backend spellings: ``planUnifiedDriver`` and
        ``renderDriverPlan`` are imported and applied in code, the old
        ``selectBackend`` call site is gone, no ``--backend`` literal
        is matched, and the dispatch path contains no process
        delegation or Python interpreter dependency
        (comments excluded)."""
        code = "\n".join(_code_lines(JAR_MAIN))
        self.assertIn("planUnifiedDriver", code)
        self.assertIn("renderDriverPlan", code)
        self.assertIn("nativeInfo", code)
        self.assertIn("import UnifiedCli", code)
        self.assertIn("renderServeMode", code)
        self.assertIn("cjArgv", code)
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
    def test_positive_info_reports_version_line(self) -> None:
        """``--info`` carries the exact ``--version`` line first."""
        versioned = _run_cli(self.binary, ["--version"], self.tmp)
        informed = _run_cli(self.binary, ["--info"], self.tmp)
        self.assertEqual(informed.returncode, 0, informed.stderr)
        self.assertIn("0.1.0-prototype", informed.stdout)
        self.assertIn("target jvm-unknown-java25", informed.stdout)
        self.assertEqual(informed.stdout.splitlines()[0],
                         versioned.stdout.splitlines()[0])

    def test_positive_info_default_plan_line(self) -> None:
        """``--info`` renders the default unified-driver plan line
        live through the shared fold: ``compile -fjvm (...)``."""
        proc = _run_cli(self.binary, ["--info"], self.tmp)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        plan_lines = [line for line in proc.stdout.splitlines()
                      if line.startswith("default plan: ")]
        self.assertEqual(len(plan_lines), 1, proc.stdout)
        plan = plan_lines[0][len("default plan: "):]
        self.assertTrue(plan.startswith("compile -fjvm ("),
                        f"default plan line drifted: {plan!r}")
        self.assertTrue(plan.endswith(")"), f"default plan line drifted: {plan!r}")

    def test_positive_info_backends_packages_lines(self) -> None:
        """``--info`` names the five registry legs and the blessed
        package -- the same sources ``--help`` and the parser use."""
        proc = _run_cli(self.binary, ["--info"], self.tmp)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn(BACKENDS_LINE, proc.stdout)
        self.assertIn(PACKAGES_LINE, proc.stdout)

    def test_positive_info_wins_over_refusals(self) -> None:
        """``--info`` wins wherever it appears: conflicts, capability
        violations, and missing sources become a clean exit 0 with no
        refusal text and no install discovery."""
        for args in (["--info"],
                     ["--info", "-fjvm", "-fllvm", "T1.hs"],
                     ["--info", "-fno-code", "-fwasmgc", "T1.hs"],
                     ["-fjvm", "--info", "T1.hs"],
                     ["--info", "--daemon"]):
            with self.subTest(args=args):
                proc = _run_cli(self.binary, args, self.tmp)
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertNotIn("usage:", proc.stderr)
                self.assertNotIn("conflicting", proc.stderr)
                self.assertNotIn("install undiscoverable", proc.stderr)
                self.assertIn("default plan:", proc.stdout)

    def test_positive_info_bytes_deterministic(self) -> None:
        """Repeated and reordered ``--info`` invocations print
        byte-identical bytes."""
        first = _run_cli(self.binary, ["--info"], self.tmp)
        second = _run_cli(self.binary, ["--info", "-fjvm"], self.tmp)
        third = _run_cli(self.binary, ["-fllvm", "--info"], self.tmp)
        self.assertEqual(first.returncode, 0, first.stderr)
        self.assertEqual(first.stdout, second.stdout)
        self.assertEqual(first.stdout, third.stdout)

    # -- negative (-) leg -------------------------------------------------
    def test_negative_info_equals_shapes_refused(self) -> None:
        """No ``--info=`` spelling is an info request: single and
        mixed shapes refuse at parse time with exit 2."""
        cases = [
            (["--info=x"], "unknown or incomplete flag: --info=x"),
            (["--info=jvm", "T1.hs"], "unknown or incomplete flag: --info=jvm"),
            (["-fjvm", "--info=llvm", "T1.hs"],
             "unknown or incomplete flag: --info=llvm"),
        ]
        for args, hint in cases:
            with self.subTest(args=args):
                proc = _run_cli(self.binary, args, self.tmp)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertIn(hint, proc.stderr)
                self.assertIn("usage:", proc.stderr)

    def test_negative_info_side_effect_free(self) -> None:
        """``--info`` emits no usage text and never touches install
        discovery: introspection is observable-effect free."""
        proc = _run_cli(self.binary, ["--info"], self.tmp)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertNotIn("usage:", proc.stdout)
        self.assertNotIn("usage:", proc.stderr)
        self.assertNotIn("install undiscoverable", proc.stderr)
        self.assertNotIn("install undiscoverable", proc.stdout)
        self.assertEqual(proc.stderr, "")

    def test_negative_every_refusal_exits_two(self) -> None:
        """Every refusal still exits exactly 2 (never 0, 1, or a
        crash): capability, conflict, unknown-flag, ``--backend=``,
        ``--info=``, and missing-source shapes."""
        for args in (["-fno-code", "-fwasmgc", "T1.hs"],
                     ["-fasm", "-fclr", "T1.hs"],
                     ["--backend=clr", "T1.hs"],
                     ["--info=x", "T1.hs"],
                     ["-O3", "T1.hs"],
                     []):
            with self.subTest(args=args):
                proc = _run_cli(self.binary, args, self.tmp)
                self.assertEqual(proc.returncode, 2,
                                 f"{args}: stdout={proc.stdout!r} "
                                 f"stderr={proc.stderr[-500:]!r}")


if __name__ == "__main__":
    unittest.main()
