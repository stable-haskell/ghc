# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: Wave-1 cluster [63] ``simplCore/should_compile`` (P0).

Failing-first shape: the ``temurin-jar``/``graal-jar`` pixel runs pin
``("simplCore", "compile", "PASS->FAIL", 63)`` with oracle-compared
simplifier dumps diverging from (or vanishing against) the goldens.
One general, owned defect explains the pragma-leveled slice of that
cluster: the driver's default-on frontend co-tuning appends explicit
``-f`` optimizer flags (``-fdicts-strict``, ``-fspec-constr``,
``-flate-dmd-anal``, ``-funbox-small-strict-fields``, plus the
``-O2`` unfolding pair) that the oracle run never passes. GHC gives
explicit ``-f`` flags precedence independent of the ``-O`` level, so
they stay in force even when a module downgrades (or upgrades) via
its own ``{-# OPTIONS_GHC -O<n> #-}`` pragma: the simplifier runs a
hybrid configuration the oracle never uses. Demonstrated against
genuine GHC 9.14: a pragma-``-O0`` module compiled plain matches its
dump golden byte-for-byte, while the same module with the four
additive flags emits extra strictness signatures for the same
effective level.

Fix (general, zero per-test branching, no new CLI flags): when any
request source carries an explicit ``-O`` level pragma, the driver
withholds the additive tuning flags for the whole request (see Note
[Pragma-leveled modules opt out of additive frontend tuning] in
``jvm/compiler/src/ghcjvm/compiler/SourceDriver.java``). Explicit
operator intent (``--frontend-cotune`` / ``--no-frontend-cotune`` /
``GHC_JVM_FRONTEND_COTUNE``) still wins; the pragma only settles the
default. Unpragmaed modules keep today's default untouched.

* regression: the defect premise on genuine GHC, the driver withhold
  contract on the real ``SourceDriver`` code, and the absence of
  per-test carving;
* positive (``+``): the resolver matrix across opt levels, pragma
  spellings, and operator overrides, plus oracle acceptance of the
  pragma shapes;
* negative (``-``): commented-out / block-commented / multi-line /
  malformed pragmas, missing files, and degenerate spellings never
  withhold tuning and never throw; no new CLI surface.

Java legs compile the committed
``jvm/compiler/test/ghcjvm/compiler/PragmaLevelCotuneCheck.java``
against the ``compiler-build-fast`` classes with the pinned Temurin
JDK and run it in three ambient modes (override unset, ``=1``,
``=0``). Genuine-GHC and installed-frontend legs skip when their
binaries are absent.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SOURCE_DRIVER = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "SourceDriver.java"
CHECK_SRC = ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler" / "PragmaLevelCotuneCheck.java"
BUILD_ROOT = ROOT / ".build"

JAVA_HOME = Path(os.environ.get(
    "JAVA_HOME",
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3"))
JAVAC = JAVA_HOME / "bin" / "javac"
JAVA = JAVA_HOME / "bin" / "java"

NOTE_TITLE = "Pragma-leveled modules opt out of additive frontend tuning"

# Sampled Wave-1 [63] row identities: none of them may appear in the
# fix (INV-QUAL-006: grammar and levels, never per-test carving).
CLUSTER_ROW_IDS = (
    "OpaqueNoCastWW", "T13157", "T15205", "T13873", "T18649",
    "T21948", "T21960", "T17930", "T20895", "T16373",
)

# The additive flags the driver must withhold for pragma-leveled modules.
ADDITIVE_FLAGS = (
    "-fdicts-strict", "-fspec-constr", "-flate-dmd-anal",
    "-funbox-small-strict-fields",
)


def _genuine_ghc() -> Path | None:
    """A genuine GHC 9.14 frontend binary, else None (leg skips)."""
    candidates: list[str] = []
    pinned = os.environ.get("PINNED_GHC", "")
    if pinned:
        candidates.append(pinned)
    candidates.append(
        "/nix/store/0rrzas9hvjkyh0qm7aqimc4ks6sxk03x-"
        "ghc-jvm-native-oracle-9.14/bin/ghc")
    for name in ("ghc-9.14.1", "ghc-9.14", "ghc"):
        found = shutil.which(name)
        if found:
            candidates.append(found)
    for candidate in candidates:
        try:
            proc = subprocess.run(
                [candidate, "--numeric-version"],
                capture_output=True, text=True, timeout=60,
                env={"PATH": "/usr/bin:/bin"}, check=False)
        except (OSError, subprocess.SubprocessError):
            continue
        if proc.returncode == 0 and proc.stdout.strip().startswith("9.14"):
            return Path(candidate)
    return None


def _installed_frontend() -> Path | None:
    """An installed ghc-jvm-frontend binary, else None (leg skips)."""
    override = os.environ.get("GHC_JVM_FRONTEND_BIN", "")
    if override and Path(override).is_file():
        return Path(override)
    matches = sorted(Path("/nix/store").glob("*-ghc-jvm-frontend-0.1/bin/ghc-jvm-frontend"))
    for match in matches:
        if os.access(match, os.X_OK):
            return match
    return None


PRAGMA_O0_MODULE = """{-# OPTIONS_GHC -O0 #-}
module PragmaO0 where

f :: Int -> Int -> Bool
f x y = x + y > 0
"""

PLAIN_MODULE = """module PlainMod where

f :: Int -> Int -> Bool
f x y = x + y > 0
"""


def _compile_probe(ghc: Path, work: Path, name: str, *flags: str) -> subprocess.CompletedProcess:
    return subprocess.run(
        [str(ghc), "-c", f"{name}.hs", *flags, "-outputdir", "out", "-i", "."],
        cwd=work, capture_output=True, text=True, timeout=180,
        env={"PATH": "/usr/bin:/bin"}, check=False)


class PragmaCotuneRegressionTest(unittest.TestCase):
    """Regression: the failing-first shapes behind the withhold."""

    def test_defect_premise_flags_persist_under_pragma(self) -> None:
        # Pre-fix behavior, on genuine GHC 9.14: the four additive
        # flags remain in force under a module-level -O0 pragma and
        # perturb the simplifier dump, so appending them unconditionally
        # cannot preserve oracle parity.
        ghc = _genuine_ghc()
        if ghc is None:
            self.skipTest("no genuine GHC 9.14 frontend available")
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            (work / "PragmaO0.hs").write_text(PRAGMA_O0_MODULE, encoding="utf-8")
            plain = _compile_probe(ghc, work, "PragmaO0", "-O",
                                   "-ddump-simpl", "-dsuppress-uniques")
            tuned = _compile_probe(ghc, work, "PragmaO0", "-O", *ADDITIVE_FLAGS,
                                   "-ddump-simpl", "-dsuppress-uniques")
            self.assertEqual(plain.returncode, 0, plain.stderr)
            self.assertEqual(tuned.returncode, 0, tuned.stderr)
            self.assertNotEqual(
                tuned.stdout, plain.stdout,
                "premise changed: additive flags no longer perturb pragma-O0 dumps")

    def test_fix_withholds_tuning_for_pragma_modules(self) -> None:
        # The driver contract on the real SourceDriver code: a pragma
        # level settles the default to off. Without the fix this leg
        # cannot even compile (the pragma-aware overload does not
        # exist); with it, the committed Java check is green.
        code, out = _run_java_check({})
        self.assertEqual(code, 0, f"regression: PragmaLevelCotuneCheck failed:\n{out}")
        self.assertIn("PragmaLevelCotuneCheck: all checks passed", out)

    def test_fix_restores_plain_parity_for_pragma_O0(self) -> None:
        # Withholding is sufficient: the installed frontend given
        # exactly the oracle flags reproduces stock output
        # byte-for-byte on a pragma-O0 module.
        ghc = _genuine_ghc()
        frontend = _installed_frontend()
        if ghc is None or frontend is None:
            self.skipTest("genuine GHC or installed frontend unavailable")
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            (work / "PragmaO0.hs").write_text(PRAGMA_O0_MODULE, encoding="utf-8")
            stock = _compile_probe(ghc, work, "PragmaO0", "-O1",
                                   "-ddump-simpl", "-dsuppress-uniques")
            self.assertEqual(stock.returncode, 0, stock.stderr)
            (work / "jstg").mkdir()
            ours = subprocess.run(
                [str(frontend), "--jstg-out", "jstg", "-O1",
                 "-ddump-simpl", "-dsuppress-uniques",
                 "-no-link", "-outputdir", "fout", "-i.", "PragmaO0.hs"],
                cwd=work, capture_output=True, text=True, timeout=180,
                env={"PATH": "/usr/bin:/bin"}, check=False)
            self.assertEqual(ours.returncode, 0, ours.stderr)
            self.assertEqual(ours.stdout, stock.stdout,
                             "withheld flags must reproduce stock dumps exactly")

    def test_no_per_test_special_casing(self) -> None:
        # INV-QUAL-006: the fix is a pragma grammar, never a row list.
        text = SOURCE_DRIVER.read_text(encoding="utf-8")
        for token in CLUSTER_ROW_IDS:
            with self.subTest(token=token):
                self.assertNotIn(token, text,
                                 f"per-test special-casing: {token!r}")


class PragmaCotunePositiveTest(unittest.TestCase):
    """Positive (+): the repaired lane in general shapes."""

    def test_java_check_green_in_all_operator_modes(self) -> None:
        for env in ({}, {"GHC_JVM_FRONTEND_COTUNE": "1"},
                    {"GHC_JVM_FRONTEND_COTUNE": "0"}):
            with self.subTest(env=env or "unset"):
                code, out = _run_java_check(env)
                self.assertEqual(code, 0, f"mode {env}: check failed:\n{out}")
                self.assertIn("PragmaLevelCotuneCheck: all checks passed", out)
                self.assertNotIn("FAIL pragma-cotune", out)

    def test_java_check_covers_contract_legs(self) -> None:
        _, out = _run_java_check({})
        for leg in (
            "ok pragma-cotune: explicit-true-wins",
            "ok pragma-cotune: explicit-false-wins",
            "ok pragma-cotune: pragma-withholds-at-O1",
            "ok pragma-cotune: pragma-withholds-at-O2",
            "ok pragma-cotune: default-on-at-O1-without-pragma",
            "ok pragma-cotune: default-on-at-O2-without-pragma",
            "ok pragma-cotune: default-off-at-O0-without-pragma",
            "ok pragma-cotune: level-O0",
            "ok pragma-cotune: level-O2",
            "ok pragma-cotune: multi-file-hit",
            "ok pragma-cotune: no-pragma",
            "ok pragma-cotune: unterminated-block-keeps-default",
        ):
            with self.subTest(leg=leg):
                self.assertIn(leg, out, f"contract leg missing: {leg}")

    def test_genuine_ghc_accepts_pragma_level_shapes(self) -> None:
        ghc = _genuine_ghc()
        if ghc is None:
            self.skipTest("no genuine GHC 9.14 frontend available")
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            for name, body in (("PragmaO0", PRAGMA_O0_MODULE),
                               ("PlainMod", PLAIN_MODULE),
                               ("PragmaO2", PRAGMA_O0_MODULE.replace("-O0", "-O2"))):
                with self.subTest(module=name):
                    (work / f"{name}.hs").write_text(
                        body.replace("PragmaO0", name).replace("PlainMod", name),
                        encoding="utf-8")
                    proc = _compile_probe(ghc, work, name, "-O",
                                          "-ddump-simpl", "-dsuppress-uniques")
                    self.assertEqual(proc.returncode, 0, proc.stderr)

    def test_unpragmaed_modules_keep_tuning_default(self) -> None:
        # The withhold is scoped: modules without a level pragma keep
        # today's default (on at -O1/-O2, off at -O0).
        _, out = _run_java_check({})
        self.assertIn("ok pragma-cotune: default-on-at-O1-without-pragma", out)
        self.assertIn("ok pragma-cotune: default-on-at-O2-without-pragma", out)
        self.assertIn("ok pragma-cotune: default-off-at-O0-without-pragma", out)


class PragmaCotuneNegativeTest(unittest.TestCase):
    """Negative (-): commented/malformed inputs fail open, never throw."""

    def test_negative_shapes_never_withhold(self) -> None:
        _, out = _run_java_check({})
        for leg in (
            "ok pragma-cotune: line-commented",
            "ok pragma-cotune: line-commented-trailing",
            "ok pragma-cotune: block-commented-single",
            "ok pragma-cotune: block-hidden-multiline",
            "ok pragma-cotune: nested-blocks-hide",
            "ok pragma-cotune: multiline-pragma-ignored",
            "ok pragma-cotune: unterminated",
            "ok pragma-cotune: Ofoo",
            "ok pragma-cotune: Optics",
            "ok pragma-cotune: lowercase-keyword",
            "ok pragma-cotune: empty-file",
            "ok pragma-cotune: missing-file",
            "ok pragma-cotune: null-list",
            "ok pragma-cotune: dump-only",
            "ok pragma-cotune: f-only",
        ):
            with self.subTest(leg=leg):
                self.assertIn(leg, out, f"refusal leg missing: {leg}")

    def test_no_new_cli_surface(self) -> None:
        text = SOURCE_DRIVER.read_text(encoding="utf-8")
        for flag in ("--pragma", "--no-pragma", "--opt-pragma",
                     "--pragma-level", "--withhold-cotune"):
            with self.subTest(flag=flag):
                self.assertNotIn(flag, text,
                                 f"flag sprawl: the fix must add no CLI flag {flag}")

    def test_no_unhandled_throw_shapes(self) -> None:
        # The scan legs above run missing/empty/null inputs through the
        # real code and stay green, so no shape throws.
        code, out = _run_java_check({})
        self.assertEqual(code, 0, out)
        self.assertIn("ok pragma-cotune: missing-file", out)
        self.assertIn("ok pragma-cotune: null-entry", out)


class PragmaCotuneSourceContractTest(unittest.TestCase):
    """Source contract: anchored Note, disjoint ownership, no carving."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.source = SOURCE_DRIVER.read_text(encoding="utf-8")
        cls.check_src = CHECK_SRC.read_text(encoding="utf-8")

    def test_note_anchor_present_and_referenced(self) -> None:
        self.assertIn(f"Note [{NOTE_TITLE}]", self.source,
                      "regression: the discovery Note is missing")
        self.assertGreaterEqual(
            self.source.count(f"See Note [{NOTE_TITLE}]"), 2,
            "regression: call sites lost their See Note cross-references")

    def test_withhold_wiring_present(self) -> None:
        for name in ("hasExplicitOptLevelPragma", "OPT_PRAGMA_SCAN_LIMIT",
                     "resolveFrontendCotune", "FRONTEND_COTUNE_FLAGS"):
            self.assertIn(name, self.source,
                          f"regression: {name} left the driver")
        self.assertIn("hasExplicitOptLevelPragma(resolvedSources)", self.source,
                      "regression: run() stopped scanning the request roots")

    def test_no_per_test_special_casing(self) -> None:
        for probe in ("t13157", "opaq", "castww", "dspec"):
            for path, text in ((SOURCE_DRIVER, self.source),
                               (CHECK_SRC, self.check_src)):
                self.assertNotIn(probe, text.lower(),
                                 f"special-casing: {probe} in {path.name}")

    def test_check_stays_in_owned_test_tree(self) -> None:
        self.assertTrue(str(CHECK_SRC).startswith(str(ROOT / "jvm" / "compiler" / "test")),
                        "the Java check must live in the owned test tree")
        self.assertIn("package ghcjvm.compiler;", self.check_src)


_CHECK_CLASSES: Path | None = None


def _run_java_check(env: dict[str, str]) -> tuple[int, str]:
    """Compile (once) and run PragmaLevelCotuneCheck; return (rc, output)."""
    global _CHECK_CLASSES
    if not JAVAC.is_file() or not JAVA.is_file():
        raise unittest.SkipTest(f"pinned Temurin JDK absent: {JAVA_HOME}")
    compiler_classes = BUILD_ROOT / "jvm" / "compiler"
    rts_classes = BUILD_ROOT / "jvm" / "rts"
    if not compiler_classes.is_dir():
        raise unittest.SkipTest("compiler classes not built: run compiler-build-fast")
    if _CHECK_CLASSES is None:
        work = Path(tempfile.mkdtemp(prefix="pragma-cotune-check"))
        _CHECK_CLASSES = work / "classes"
        _CHECK_CLASSES.mkdir()
        compile_proc = subprocess.run(
            [str(JAVAC), "-nowarn",
             "-cp", f"{compiler_classes}{os.pathsep}{rts_classes}",
             "-d", str(_CHECK_CLASSES), str(CHECK_SRC)],
            capture_output=True, text=True, timeout=300,
            env={"PATH": "/usr/bin:/bin"}, check=False)
        if compile_proc.returncode != 0:
            raise AssertionError(
                "PragmaLevelCotuneCheck does not compile:\n"
                + compile_proc.stdout + compile_proc.stderr)
    full_env = {"PATH": "/usr/bin:/bin", **env}
    proc = subprocess.run(
        [str(JAVA), "-cp",
         f"{_CHECK_CLASSES}{os.pathsep}{compiler_classes}{os.pathsep}{rts_classes}",
         "ghcjvm.compiler.PragmaLevelCotuneCheck"],
        capture_output=True, text=True, timeout=300,
        env=full_env, check=False)
    return proc.returncode, proc.stdout + proc.stderr


if __name__ == "__main__":
    unittest.main()
