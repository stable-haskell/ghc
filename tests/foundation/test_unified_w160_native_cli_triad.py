# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B4 (unified:native-cli-plan).

Phase B2 wired ``native-hs/native-cli/JarMain.hs`` to the shared
``UnifiedBackend.selectBackend`` registry, but the wiring stopped at
selection: ``-fno-code`` beside an explicitly selected emission leg
silently kept the leg (the Phase-B3 capability violation
``UnifiedBackend.validateBackendSelection`` refuses), and the entry
re-matched backend spellings through its own ``selectBackend`` call
site instead of consuming the unified fold. Phase B3 connected
``routeUnifiedDriver`` end to end for ``native-hs/driver/Main.hs``
(``UnifiedDriverPlan`` / ``planUnifiedDriver`` /
``validateBackendSelection`` / ``renderDriverPlan`` /
``renderServeMode`` plus ``Note [Unified driver end-to-end]``) while
leaving ``native-cli`` on the selection-only wiring.

The fix lands the Phase-B4 native-CLI plan wiring without touching
``native-hs/driver/`` (``w160-slot-03``) or ``native-hs/codegen/``
(``w155-slot-01``): after ``parseArgs`` accepts argv, ``main`` plans
the forwarded compiler words through
``UnifiedCli.planUnifiedDriver`` -- the same fold the unified ``ghc``
entrypoints serve -- and forwards the validated ``CompilerJob``
(``cjArgv`` feeds the real frontend, byte-identical to the parsed
words by the plan agreement) without re-matching flag spellings.
Backend conflicts, ``-fno-code``-with-explicit-leg violations, and
mixed daemon/compiler shapes refuse with the canonical diagnostics
and deterministic exit 2 before any install discovery; a daemon plan
is unreachable through this CLI's parser (every daemon-only token
refuses as an unknown flag first) and fails closed with the rendered
mode and usage; no ``--backend=`` spelling is matched anywhere, so
such flags refuse at parse time exactly like any unknown flag. The
wiring adds one search dir (``-inative-hs/ghcd``) to the shared
``NATIVE_SEAM_INCLUDES`` closure so the ``UnifiedCli`` import (pure
classifier only) resolves; selection, validation, and rendering stay
pure and total in the shared modules (INV-COMP-006), documented by
the new ``Note [Unified native-CLI plan]`` (see ``See Note [Unified
native-CLI plan]`` in ``JarMain.hs``).

Regression: the exact pre-fix contracts keep holding. ``--help``
and ``--version`` keep their bytes and exit 0 (and win over backend
flags); unknown flags, missing sources, and backend conflicts refuse
with the byte-identical B2 diagnostics and exit 2; a lone
``-fno-code`` (default leg, ordinary no-code compilation) and every
clean single-leg lane still clear validation and reach install
discovery (``install undiscoverable`` without an install, never a
``conflicting`` refusal); the strict warning family stays clean.

Positive (+): valid boundary shapes clear the shared fold end to
end through the built binary. Every single leg (all five
spellings), the default leg, a repeated identical leg, and a lone
``-fno-code`` reach install discovery with exit 2 and no conflict
text; the refusal text for a ``-fno-code``-with-leg shape is
byte-identical to the ``validateBackendSelection`` diagnostic owned
by the shared registry (proving the capability check -- not an
ad-hoc string -- fires in this CLI's path).

Negative (-): malformed shapes refuse fail-closed and
deterministically. ``-fno-code`` beside any explicitly selected
emission leg (all five legs) refuses with the canonical capability
diagnostic naming the leg; conflicting backend pairs (including a
triple, first pair wins) refuse naming both spellings;
``-fno-code`` beside a conflict reports the conflict oracle first;
every ``--backend=`` shape (single, doubled, or mixed with ``-f``)
refuses as an unknown flag with exit 2; every refusal carries the
usage line and exits exactly 2. The entry adds no process
delegation and no Python interpreter dependency.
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
LEG_NAMES = {"-fjvm": "jvm", "-fllvm": "llvm", "-fasm": "asm",
             "-fclr": "clr", "-fwasmgc": "wasmgc"}


def _capability_diagnostic(flag: str) -> str:
    name = LEG_NAMES[flag]
    return (
        "conflicting options: -fno-code requests no code generation, "
        f"but {flag} selects the {name} emission leg; drop either flag"
    )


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


class UnifiedW160NativeCliTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.binary = _cli_binary()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w160-native-cli-"))

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    # -- regression leg -------------------------------------------------
    def test_regression_help_bytes(self) -> None:
        """``--help`` keeps its bytes and exit 0, including the shared
        backend spellings segment."""
        proc = _run_cli(self.binary, ["--help"], self.tmp)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("usage:", proc.stdout)
        self.assertIn("Backend selection (unified single binary):", proc.stdout)
        for flag in LEG_FLAGS:
            self.assertIn(flag, proc.stdout)

    def test_regression_help_wins_over_backend_flags(self) -> None:
        """``--help``/``--version`` win wherever they appear, before
        any planning."""
        for probe in (["-fjvm", "--help"], ["--version", "-fllvm"]):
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

    def test_regression_conflict_order_deterministic(self) -> None:
        """First-seen spelling wins the diagnostic, deterministically."""
        proc = _run_cli(self.binary, ["-fllvm", "-fjvm", "T1.hs"], self.tmp)
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertEqual(proc.stderr.splitlines()[0],
                         "conflicting backends: -fllvm and -fjvm")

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

    def test_regression_note_defined_once(self) -> None:
        """The native-CLI plan Note is defined once (``JarMain.hs``)
        and every native-cli reference resolves -- no dangling
        ``See Note`` and no same-file duplicate. The B2/B3 handoff and
        end-to-end Notes keep their single driver definitions, which
        this slice references but never redefines (other slots own
        those files)."""
        jar_src = JAR_MAIN.read_text(encoding="utf-8")
        self.assertEqual(
            len(re.findall(r"^-- Note \[Unified native-CLI plan\]",
                           jar_src, re.M)), 1)
        self.assertGreaterEqual(
            len(re.findall(r"See Note \[Unified native-CLI plan\]",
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

    def test_regression_no_adhoc_backend_parsing_or_spawn(self) -> None:
        """The entry consumes the shared fold instead of re-matching
        backend spellings: ``planUnifiedDriver`` is imported and
        applied in code, the old ``selectBackend`` call site is gone,
        no ``--backend`` literal is matched, and the dispatch path
        contains no process delegation or Python interpreter
        dependency (comments excluded)."""
        code = "\n".join(_code_lines(JAR_MAIN))
        self.assertIn("planUnifiedDriver", code)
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

    def test_regression_capability_text_owned_by_registry(self) -> None:
        """The capability refusal template lives in the shared
        registry (``UnifiedBackend.hs``), not in this CLI: the binary
        must render the registry's exact diagnostic."""
        registry = UNIFIED_BACKEND.read_text(encoding="utf-8")
        for fragment in ("conflicting options: -fno-code requests no code "
                         "generation, but ",
                         "selects the ",
                         "emission leg; drop either flag"):
            self.assertIn(fragment, registry)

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
    def test_positive_single_legs_clear_validation(self) -> None:
        """Every single backend spelling clears the fold and reaches
        install discovery (exit 2, no conflict text)."""
        for flag in LEG_FLAGS:
            with self.subTest(flag=flag):
                proc = _run_cli(self.binary, [flag, "T1.hs"], self.tmp)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertIn("install undiscoverable", proc.stderr)
                self.assertNotIn("conflicting", proc.stderr)

    def test_positive_default_and_idempotent_legs(self) -> None:
        """The default leg (no spelling) and a repeated identical
        spelling stay ordinary compilations past validation."""
        for args in (["T1.hs"], ["-c", "T1.hs"],
                     ["-fjvm", "-fjvm", "T1.hs"],
                     ["-O2", "-fllvm", "T1.hs"]):
            with self.subTest(args=args):
                proc = _run_cli(self.binary, args, self.tmp)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertIn("install undiscoverable", proc.stderr)
                self.assertNotIn("conflicting", proc.stderr)

    def test_positive_capability_text_matches_registry(self) -> None:
        """One ``-fno-code``-with-leg refusal carries the exact
        registry diagnostic through this CLI (the capability check --
        not an ad-hoc string -- fires in the entry's path)."""
        proc = _run_cli(self.binary, ["-fno-code", "-fjvm", "T1.hs"],
                        self.tmp)
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertEqual(proc.stderr.splitlines()[0],
                         _capability_diagnostic("-fjvm"))

    # -- negative (-) leg -------------------------------------------------
    def test_negative_nocode_with_explicit_leg_refused(self) -> None:
        """``-fno-code`` beside any explicitly selected emission leg
        (all five) refuses with the canonical capability diagnostic
        naming the leg, plus usage, exit exactly 2."""
        for flag in LEG_FLAGS:
            with self.subTest(flag=flag):
                proc = _run_cli(self.binary, ["-fno-code", flag, "T1.hs"],
                                self.tmp)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertEqual(proc.stderr.splitlines()[0],
                                 _capability_diagnostic(flag))
                self.assertIn("usage:", proc.stderr)

    def test_negative_conflicting_legs_refused(self) -> None:
        """Conflicting backend pairs refuse naming both spellings
        (first-seen order); a triple reports its first pair."""
        cases = [
            (["-fjvm", "-fllvm", "T1.hs"],
             "conflicting backends: -fjvm and -fllvm"),
            (["-fasm", "-fclr", "T1.hs"],
             "conflicting backends: -fasm and -fclr"),
            (["-fllvm", "-fwasmgc", "T1.hs"],
             "conflicting backends: -fllvm and -fwasmgc"),
            (["-fjvm", "-fllvm", "-fclr", "T1.hs"],
             "conflicting backends: -fjvm and -fllvm"),
        ]
        for args, diagnostic in cases:
            with self.subTest(args=args):
                proc = _run_cli(self.binary, args, self.tmp)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertEqual(proc.stderr.splitlines()[0], diagnostic)
                self.assertIn("usage:", proc.stderr)

    def test_negative_nocode_conflict_reports_conflict_first(self) -> None:
        """``-fno-code`` beside a backend conflict reports the
        conflict oracle first (selection precedes capability
        validation), deterministically."""
        proc = _run_cli(self.binary,
                        ["-fno-code", "-fjvm", "-fllvm", "T1.hs"], self.tmp)
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertEqual(proc.stderr.splitlines()[0],
                         "conflicting backends: -fjvm and -fllvm")

    def test_negative_backend_equals_shapes_refused(self) -> None:
        """No ``--backend=`` spelling is matched anywhere: single,
        doubled, and ``-f``-mixed shapes all refuse at parse time
        with exit 2 and the unknown-flag diagnostic."""
        cases = [
            (["--backend=jvm", "T1.hs"],
             "unknown or incomplete flag: --backend=jvm"),
            (["--backend=jvm", "--backend=llvm", "T1.hs"],
             "unknown or incomplete flag: --backend=jvm"),
            (["-fjvm", "--backend=llvm", "T1.hs"],
             "unknown or incomplete flag: --backend=llvm"),
        ]
        for args, hint in cases:
            with self.subTest(args=args):
                proc = _run_cli(self.binary, args, self.tmp)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertIn(hint, proc.stderr)
                self.assertIn("usage:", proc.stderr)

    def test_negative_every_refusal_exits_two(self) -> None:
        """Every refusal above exits exactly 2 (never 0, 1, or a
        crash): capability, conflict, unknown-flag, and
        missing-source shapes."""
        for args in (["-fno-code", "-fwasmgc", "T1.hs"],
                     ["-fasm", "-fclr", "T1.hs"],
                     ["--backend=clr", "T1.hs"],
                     ["-O3", "T1.hs"],
                     []):
            with self.subTest(args=args):
                proc = _run_cli(self.binary, args, self.tmp)
                self.assertEqual(proc.returncode, 2,
                                 f"{args}: stdout={proc.stdout!r} "
                                 f"stderr={proc.stderr[-500:]!r}")


if __name__ == "__main__":
    unittest.main()
