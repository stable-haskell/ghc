#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the pixel JSTG validation/Composer hot-path pass.

Scope (``testsuite-pixel`` lane): the eight owned ``native-hs/jstg``
validation modules plus ``Composer`` -- ``BinderValidate``,
``CanonicalValidate``, ``CaseValidate``, ``ExprValidate``,
``FreeValidate``, ``FullValidation``, ``ScopeValidate``,
``Validate`` -- with zero contract drift: the accept/refuse
decisions, the depth bound (2048), the fuel cap (65536) and the width
bound (32768 since the w156 canonical-width fix) are byte-identical
to the pre-pass tree.

Repair (general hot-path hygiene, no benchmark special-casing):

* ``CanonicalValidate.validateCanonicalDoc`` admits the raw text once
  and returns the parsed tree, so ``FullValidation`` parses each
  document once instead of once for the canonical gate and again for
  the stages (the dropped second-parse branch was unreachable: the
  fused gate returns ``Right`` exactly when the legacy gate passed,
  and ``parseJson`` is pure).
* ``Composer`` consumes each verdict segment once in order with
  ``checkEach``/``thenCombine`` instead of building and
  concatenating intermediate ``map`` verdict lists; ``combine`` runs
  strict left-to-right with the same first-``Fail``-else-first-
  ``Uncovered`` priority.
* Closed-object key probes (``closedKeys``/``keys``) compute the key
  names once per object instead of once per required key plus once
  for the unexpected-key filter; duplicate-object-key probes run one
  strict pass (``hasDupKeys``) instead of allocating a ``nub`` copy;
  numeric folds use the strict ``foldl'`` accumulator; the ordinal
  counter is forced before the recursive call.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the fused shapes (``validateCanonicalDoc`` export and
  its two pipeline call sites, ``checkEach``/``thenCombine``,
  ``hasDupKeys``, ``requireName``, strict ``foldl'`` folds) are
  absent pre-pass, so these source legs fail on the pre-pass tree
  and pass after; the ``PixelJstgValidatePerfCheck`` fused-agrees
  legs prove the single-parse gate decides every vector exactly like
  the legacy gate; the preserved bound/needle pins prove no contract
  widened.
* positive (``+``): valid documents still pass every slice and the
  2048 depth / 32768 width boundaries still admit (the check
  binary's valid-min, valid-app-rec, valid-string, depth-2048 and
  width-32768 legs exit 0).
* negative (``-``): malformed, over-bound, duplicate, unbound,
  miscaptured and out-of-contract inputs still refuse with the
  exact historical needles (depth-2049, width-32769, text-cap,
  truncated, trailing-space, unsorted-keys, dup-keys, dup-top,
  unbound-use, top-free, dup-free-nested, bad-ord, con-unbound,
  unknown-kind, empty-binds). JSON has no reference cycles; the
  cyclic-input clause is covered by the out-of-scope capture legs
  (a ``free`` entry naming an identity that is not in scope at the
  closure definition site refuses ``V4.2``).

No new flags, no ``benchmarks/suite`` changes, no oracle edits.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
JSTG = ROOT / "native-hs" / "jstg"
PERF_CHECK = JSTG / "PixelJstgValidatePerfCheck.hs"
CANONICAL = JSTG / "CanonicalValidate.hs"

OWNED = (
    "BinderValidate.hs",
    "CanonicalValidate.hs",
    "CaseValidate.hs",
    "ExprValidate.hs",
    "FreeValidate.hs",
    "FullValidation.hs",
    "ScopeValidate.hs",
    "Validate.hs",
    "Composer.hs",
)

# Preserved contract pins (CRITICAL lane constraint: these exact
# bounds, caps and needles must not move -- except WIDTH, which the
# w156 canonical-width fix moves 2048 -> 32768; see
# tests/foundation/test_pixel_w156_canon_width_triad.py and
# Note [Canonical validation bounds] in CanonicalValidate.hs).
DEPTH = 2048
FUEL = 65536
WIDTH = 32768
TEXT_CAP = 1048576
DEPTH_NEEDLE = "canonical container depth/token bound exceeded"
WIDTH_NEEDLE = "canonical container width/token bound exceeded"
TEXT_NEEDLE = "canonical text length bound exceeded"

# The committed check binary must report this many passing legs with
# zero mismatches (13 canonical gate legs x2 for fused-agrees plus
# 13 slice vectors x5 legs each).
EXPECTED_PASS_LINES = 13 * 2 + 13 * 5


def ghc_binary() -> str | None:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    return shutil.which("ghc")


def macos_sdkroot() -> str | None:
    try:
        proc = subprocess.run(
            ["xcrun", "--show-sdk-path"],
            capture_output=True, text=True, timeout=30,
        )
    except OSError:
        return None
    if proc.returncode == 0 and proc.stdout.strip():
        return proc.stdout.strip()
    for candidate in (
        "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk",
        "/Applications/Xcode.app/Contents/Developer/Platforms/"
        "MacOSX.platform/Developer/SDKs/MacOSX.sdk",
    ):
        if Path(candidate).is_dir():
            return candidate
    return None


def build_check(ghc: str, target: Path, outdir: Path, bindir: Path) -> Path:
    env = dict(os.environ)
    sdk = macos_sdkroot()
    if sdk is not None:
        env["SDKROOT"] = sdk
    binary = bindir / target.stem
    cmd = [
        ghc, "--make",
        "-Wall", "-Werror", "-Wcompat",
        "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
        "-Widentities", "-Wredundant-constraints",
        "-hide-all-packages", "-package", "base",
        "-inative-hs/jstg",
        str(target), "-outputdir", str(outdir), "-o", str(binary),
    ]
    proc = subprocess.run(
        cmd, capture_output=True, text=True, timeout=280,
        cwd=str(ROOT), env=env,
    )
    assert proc.returncode == 0, (
        "%s fails the lane gate:\n%s" % (target.name, proc.stderr[-3000:]))
    return binary


class RegressionFusedShapes(unittest.TestCase):
    """Regression: fused shapes present, contracts byte-stable."""

    def test_canonical_doc_export_present(self) -> None:
        source = CANONICAL.read_text(encoding="utf-8")
        self.assertIn("validateCanonicalDoc", source)
        self.assertIn("module CanonicalValidate (validateCanonical, validateCanonicalDoc)",
                      source)

    def test_pipeline_parses_once(self) -> None:
        """FullValidation consumes the fused tree (no second parse)."""
        source = (JSTG / "FullValidation.hs").read_text(encoding="utf-8")
        self.assertIn("validateCanonicalDoc", source)
        # Comment prose names the dropped second parse; only code may not
        # re-parse. Every FullValidation.hs string literal is `--`-free,
        # so cutting `--` comments isolates code exactly.
        code = "\n".join(
            line.split("--", 1)[0] for line in source.splitlines()
        )
        self.assertNotIn("parseJson", code,
                         "pipeline must not re-parse: the fused gate owns the tree")
        self.assertEqual(code.count("validateCanonicalDoc"), 2,
                         "both admission entry points use the fused gate")

    def test_composer_fused_conjunction_present(self) -> None:
        source = (JSTG / "Composer.hs").read_text(encoding="utf-8")
        for marker in ("checkEach", "thenCombine"):
            self.assertIn(marker, source)

    def test_strict_folds_present(self) -> None:
        """Every owned numeric fold uses the strict accumulator."""
        for name in ("BinderValidate.hs", "ScopeValidate.hs",
                     "FreeValidate.hs", "CaseValidate.hs",
                     "ExprValidate.hs", "Validate.hs"):
            source = (JSTG / name).read_text(encoding="utf-8")
            self.assertIn("foldl'", source, "strict fold missing: " + name)
            self.assertNotIn("= foldl (", source,
                             "lazy fold remains: " + name)

    def test_no_per_step_map_rebuilds(self) -> None:
        """No Set/Map structures are allocated per binder/scope step."""
        for name in OWNED:
            source = (JSTG / name).read_text(encoding="utf-8")
            for token in ("Data.Set", "Data.Map", "Set.empty",
                          "Map.empty", "fromList"):
                self.assertNotIn(token, source,
                                 "per-step structure in " + name + ": " + token)

    def test_fused_key_helpers_present(self) -> None:
        for name in ("BinderValidate.hs", "ScopeValidate.hs",
                     "FreeValidate.hs"):
            self.assertIn("hasDupKeys",
                          (JSTG / name).read_text(encoding="utf-8"))
        for name in ("CaseValidate.hs", "ExprValidate.hs",
                     "Validate.hs", "Composer.hs"):
            self.assertIn("requireName",
                          (JSTG / name).read_text(encoding="utf-8"))

    def test_bounds_byte_stable(self) -> None:
        source = CANONICAL.read_text(encoding="utf-8")
        self.assertIn("length frames >= %d" % DEPTH, source)
        self.assertIn("count >= %d" % WIDTH, source)
        self.assertIn("scan %d" % FUEL, source)
        self.assertIn("take %d" % (TEXT_CAP + 1), source)
        self.assertIn("Uncovered \"%s\"" % DEPTH_NEEDLE, source)
        self.assertIn("Uncovered \"%s\"" % WIDTH_NEEDLE, source)
        self.assertIn("Uncovered \"%s\"" % TEXT_NEEDLE, source)

    def test_lint_totals_unchanged(self) -> None:
        """The repo quality linter sees zero new partial/catchall sites."""
        import importlib.util
        path = ROOT / "scripts" / "lint_ghc_quality.py"
        spec = importlib.util.spec_from_file_location("lint_ghc_quality", path)
        assert spec is not None and spec.loader is not None
        mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(mod)
        partials = catchalls = 0
        for hs in sorted(JSTG.rglob("*.hs")):
            rel = str(hs.relative_to(ROOT))
            partials += len(mod.scan_haskell_partials(hs, rel))
            catchalls += len(mod.scan_haskell_catchalls(hs, rel))
        self.assertEqual(partials, 39, "partial total drifted: %d" % partials)
        self.assertEqual(catchalls, 440, "catchall total drifted: %d" % catchalls)

    def test_no_new_flags(self) -> None:
        proc = subprocess.run(
            ["python3", str(ROOT / "scripts" / "audit_flag_sprawl.py"), "--check"],
            capture_output=True, text=True, timeout=180, cwd=str(ROOT),
        )
        self.assertEqual(proc.returncode, 0,
                         "flag-sprawl audit failed:\n" + proc.stdout[-2000:]
                         + proc.stderr[-2000:])


class PositiveStillAdmits(unittest.TestCase):
    """Positive (+) legs: valid inputs still pass every slice."""

    @classmethod
    def setUpClass(cls) -> None:
        ghc = ghc_binary()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/ghc)")
        cls._tmp = tempfile.TemporaryDirectory(prefix="pixel-jstg-perf-")
        tmp = Path(cls._tmp.name)
        outdir = tmp / "obj"
        bindir = tmp / "bin"
        outdir.mkdir()
        bindir.mkdir()
        cls.binary = build_check(ghc, PERF_CHECK, outdir, bindir)
        proc = subprocess.run(
            [str(cls.binary)], capture_output=True, text=True,
            timeout=280, cwd=str(ROOT),
        )
        cls.proc = proc

    @classmethod
    def tearDownClass(cls) -> None:
        if hasattr(cls, "_tmp"):
            cls._tmp.cleanup()

    def test_perf_check_exits_zero(self) -> None:
        self.assertEqual(self.proc.returncode, 0,
                         "perf check failed:\n" + self.proc.stdout[-3000:]
                         + self.proc.stderr[-3000:])

    def test_expected_pass_volume(self) -> None:
        lines = self.proc.stdout.splitlines()
        passing = [ln for ln in lines if ln.startswith("PASS ")]
        self.assertEqual(len(passing), EXPECTED_PASS_LINES,
                         "pass volume moved: %d (want %d)\n%s"
                         % (len(passing), EXPECTED_PASS_LINES,
                            "\n".join(lines[-10:])))
        self.assertFalse(any("MISMATCH" in ln for ln in lines),
                         "mismatches present")

    def test_valid_vectors_pass_every_slice(self) -> None:
        for name in ("slice-valid-min", "slice-valid-app-rec",
                     "slice-valid-string"):
            for leg in ("doc", "composed", "binders", "scope", "free"):
                self.assertIn("PASS %s/%s" % (name, leg), self.proc.stdout)

    def test_boundary_admits(self) -> None:
        self.assertIn("PASS canon-depth-2048/gate", self.proc.stdout)
        self.assertIn("PASS canon-width-32768/gate", self.proc.stdout)

    def test_fused_gate_agrees_everywhere(self) -> None:
        # Leg lines carry a ": want .. got .." verdict suffix, so match
        # the leg marker rather than the line end.
        fused = [ln for ln in self.proc.stdout.splitlines()
                 if ln.startswith("PASS ") and "/fused-agrees:" in ln]
        self.assertEqual(len(fused), 13, "fused-agrees legs missing: %d" % len(fused))

    def test_existing_validate_check_still_green(self) -> None:
        ghc = ghc_binary()
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="pixel-jstg-validate-") as tmp:
            tmp_path = Path(tmp)
            outdir = tmp_path / "obj"
            bindir = tmp_path / "bin"
            outdir.mkdir()
            bindir.mkdir()
            binary = build_check(ghc, JSTG / "ValidateCheck.hs", outdir, bindir)
            proc = subprocess.run(
                [str(binary)], capture_output=True, text=True,
                timeout=280, cwd=str(ROOT),
            )
        self.assertEqual(proc.returncode, 0,
                         "ValidateCheck regressed:\n" + proc.stderr[-2000:])


class FailClosedRefusals(unittest.TestCase):
    """Negative (-) legs: malformed/over-bound/unbound inputs refuse."""

    @classmethod
    def setUpClass(cls) -> None:
        ghc = ghc_binary()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/ghc)")
        with tempfile.TemporaryDirectory(prefix="pixel-jstg-neg-") as tmp:
            tmp_path = Path(tmp)
            outdir = tmp_path / "obj"
            bindir = tmp_path / "bin"
            outdir.mkdir()
            bindir.mkdir()
            binary = build_check(ghc, PERF_CHECK, outdir, bindir)
            proc = subprocess.run(
                [str(binary)], capture_output=True, text=True,
                timeout=280, cwd=str(ROOT),
            )
        cls.output = proc.stdout + proc.stderr
        cls.returncode = proc.returncode

    def test_refusals_exit_zero_with_full_volume(self) -> None:
        self.assertEqual(self.returncode, 0)
        passing = [ln for ln in self.output.splitlines() if ln.startswith("PASS ")]
        self.assertEqual(len(passing), EXPECTED_PASS_LINES)

    def test_boundary_refusals_keep_needles(self) -> None:
        for name in ("canon-depth-2049/gate", "canon-width-32769/gate",
                     "canon-text-cap/gate"):
            self.assertIn("PASS " + name, self.output, "missing: " + name)

    def test_malformed_refusals(self) -> None:
        for name in ("canon-truncated/gate", "canon-trailing-space/gate",
                     "canon-unsorted-keys/gate", "canon-dup-keys/gate"):
            self.assertIn("PASS " + name, self.output, "missing: " + name)

    def test_slice_refusals_by_rule(self) -> None:
        legs = (
            "slice-dup-top/binders",
            "slice-unbound-use/scope",
            "slice-top-free/free",
            "slice-dup-free-nested/free",
            "slice-bad-ord/binders",
            "slice-con-unbound/scope",
            "slice-unknown-kind/doc",
            "slice-empty-binds/doc",
            "slice-dup-keys/doc",
        )
        for leg in legs:
            self.assertIn("PASS " + leg, self.output, "missing: " + leg)


if __name__ == "__main__":
    unittest.main()
