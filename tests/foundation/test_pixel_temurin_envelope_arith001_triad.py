# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the temurin-jar
``arith001`` envelope slice (``Main.r42#0`` floated-thunk routing).

Defect: compiling upstream GHC testsuite ``arith001`` (``import
Data.Ratio`` with ``where``-bound ``Rational``/``Integer`` thunks)
through ``jvm-unknown-java25-ghc`` (``module-envelope``) refused
cleanly with ``envelope pair bridge needs exactly one entry plus one
resume block: Main.r42#0``. ``Main.r42#0`` is a nullary updatable CAF
(``r42 = toRational d42``) floated to a top-level JSTG binding carrying
the GHC unique as its identity ordinal. The REF tail lane is the
documented general home for exactly this class (nullary updatable
closures never bridge the pair path with a single block), but its
top-binder and ownership gates demanded ordinal absence while
admission, skeleton placement and every downstream comparison already
keyed such binders by full identity -- so the thunk fell into the pair
bridge and refused its single-block placement there.

Fix (general, zero per-test special-casing): Note [Floated top-level
binders carry ordinals] -- the REF probe and helper gates admit
range-checked ordinals (absent, or the non-negative unique the reader
bounds; nested parents stay excluded) and preserve them in every
mapped identity, so floated direct-application thunks route to their
existing general lowering instead of the pair bridge. Ord-less
behavior is bit-identical (same patterns, guard true); genuine
out-of-scope shapes (nested cases, let bodies, oversaturated spines)
refuse exactly as before.

Scope (``INV-TEST-001..004``): this triad pins the routing fix --
source-contract pins plus the real frontend/envelope binaries on
small self-generated programs. Full upstream ``arith001``
end-to-end additionally needs the nested-``let`` follow-up slice
(``main_sat`` suspends over lone-``DEFAULT`` and multi-field
unpacks the lexical emitter does not lower yet); the regression leg
below asserts the ``r42``-class refusal is gone and any remaining
decline sits past the floated thunks, never reverts to the pair
bridge. Tier-5 end-to-end acceptance stays with the tier5 triads.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

JOIN = ROOT / "native-hs" / "plan" / "ModuleRefTailJoin.hs"
LOWER = ROOT / "native-hs" / "plan" / "ModuleRefTailLower.hs"
ENVELOPE = ROOT / "native-hs" / "plan" / "ModuleEnvelope.hs"
JOIN_CHECK = ROOT / "native-hs" / "plan" / "ModuleRefTailJoinCheck.hs"
LOWER_CHECK = ROOT / "native-hs" / "plan" / "ModuleRefTailLowerCheck.hs"

BIN = ROOT / ".build" / "native-cli" / "bin"
ENVELOPE_BIN = BIN / "ghc-jvm-module-envelope"
FRONTEND_BIN = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
SHA256SUM = shutil.which("sha256sum") or "/etc/profiles/per-user/angerman/bin/sha256sum"

NOTE_TITLE = "Floated top-level binders carry ordinals"
PAIR_BRIDGE_REFUSAL = "envelope pair bridge needs exactly one entry plus one resume block"
LET_REFUSAL = "let is outside the producer scope"

# A self-contained twice-used-thunk program: every Rational/Integer
# thunk is used twice so GHC keeps it as a top-level binding (with a
# floated ordinal), and ``main`` stays a direct tail call. The
# ``print``/``>>`` spine floats into one ``main_sat`` nest, which is
# the known follow-up slice -- the point here is that ``r42``,
# ``nu42`` and ``de42`` route past the pair bridge first.
TWICE_USED_SOURCE = """\
import Data.Ratio

r42 :: Rational
r42 = toRational 42

nu42 :: Integer
nu42 = numerator r42

de42 :: Integer
de42 = denominator r42

main :: IO ()
main = print nu42 >> print de42 >> print nu42 >> print de42
"""

# A single-use chain: GHC inlines the thunks into one nested-let
# ``main_sat`` whose body no lane carries. This is the genuine
# out-of-scope shape the fix must not silently widen.
MINI_LET_SOURCE = """\
import Data.Ratio

main :: IO ()
main = print (numerator (toRational (42 :: Double)))
"""

FRONTEND_TIMEOUT_S = 240
ENVELOPE_TIMEOUT_S = 180


def run_child(argv: list[str], timeout_s: int, cwd: Path | None = None):
    """Run a child process, capturing combined text output."""
    proc = subprocess.run(
        [str(a) for a in argv],
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout_s,
        cwd=str(cwd) if cwd is not None else None,
        stdin=subprocess.DEVNULL,
        text=True,
    )
    return proc.returncode, proc.stdout


def have_toolchain() -> str | None:
    """None when the frontend/envelope binaries can run, else a skip reason."""
    if not FRONTEND_BIN.is_file():
        return "ghc-jvm-frontend not built here"
    if not ENVELOPE_BIN.is_file():
        return "ghc-jvm-module-envelope not built here"
    if not Path(SHA256SUM).is_file() and shutil.which("sha256sum") is None:
        return "sha256sum not available here"
    return None


def export_jstg(source: str, workdir: Path) -> tuple[Path, Path]:
    """Export ``Main.hs`` through the real pinned frontend."""
    srcdir = workdir / "src"
    jstgdir = workdir / "jstg"
    outdir = workdir / "ghc-out"
    srcdir.mkdir(parents=True, exist_ok=True)
    jstgdir.mkdir(parents=True, exist_ok=True)
    outdir.mkdir(parents=True, exist_ok=True)
    main_hs = srcdir / "Main.hs"
    main_hs.write_text(source, encoding="utf-8")
    code, out = run_child(
        [str(FRONTEND_BIN), "--jstg-out", str(jstgdir),
         "-O0", "-no-link", "-no-user-package-db", "-package-env", "-",
         "-outputdir", str(outdir), f"-i{srcdir}", str(main_hs)],
        FRONTEND_TIMEOUT_S,
        cwd=ROOT,
    )
    doc = jstgdir / "Main.jstg.json"
    if code != 0 or not doc.is_file():
        raise unittest.SkipTest(f"frontend export unavailable here:\n{out}")
    return doc, main_hs


def run_envelope(doc: Path, source: Path, workdir: Path) -> tuple[bool, str]:
    """Run the real module-envelope binary; return (admitted, output)."""
    out = workdir / "envelope.json"
    code, text = run_child(
        [str(ENVELOPE_BIN), "--doc", str(doc), "--source", str(source),
         "--out", str(out), "--sha256sum", str(SHA256SUM)],
        ENVELOPE_TIMEOUT_S,
        cwd=ROOT,
    )
    admitted = out.is_file() and out.stat().st_size > 0
    return admitted, text


def refusal_binding(output: str) -> str | None:
    """The ``Main.<name>#<ord>`` identity a decline diagnostic names."""
    match = re.search(r"Main\.([A-Za-z_][A-Za-z0-9_']*)#(\d+)", output)
    return match.group(0) if match else None


class FloatedThunkRegressionTests(unittest.TestCase):
    """Regression leg: the exact quoted defect is gone."""

    def test_note_definition_and_cross_references(self) -> None:
        join = JOIN.read_text(encoding="utf-8")
        lower = LOWER.read_text(encoding="utf-8")
        self.assertIn(f"Note [{NOTE_TITLE}]", join,
                      "regression: the lane Note is missing")
        self.assertIn(f"See Note [{NOTE_TITLE}]", join,
                      "regression: the probe gates lost their Note reference")
        self.assertIn(f"See Note [{NOTE_TITLE}] in ModuleRefTailJoin", lower,
                      "regression: the helper gates lost their Note reference")
        mentions = lower.count(f"Note [{NOTE_TITLE}]")
        see_refs = lower.count(f"See Note [{NOTE_TITLE}]")
        self.assertEqual(mentions, see_refs,
                         "regression: the helper must reference, never redefine, the Note")

    def test_gates_use_range_checked_ordinals(self) -> None:
        for path in (JOIN, LOWER):
            text = path.read_text(encoding="utf-8")
            self.assertIn("validTopOrdinal", text,
                          f"regression: {path.name} lost the ordinal gate")
            self.assertIn("Nothing ordinal", text,
                          f"regression: {path.name} lost the floated-ordinal pattern")
            self.assertIn("2147483647", text,
                          f"regression: {path.name} lost the reader-range bound")
        lower = LOWER.read_text(encoding="utf-8")
        self.assertIn("fmap fromInteger ordinal", lower,
                      "regression: the helper must preserve ordinals, not drop them")

    def test_pair_bridge_guard_intact(self) -> None:
        text = ENVELOPE.read_text(encoding="utf-8")
        self.assertIn(PAIR_BRIDGE_REFUSAL, text,
                      "regression: the pair-bridge shape guard was weakened")
        self.assertIn("envelope pair bridge needs single-block siblings", text,
                      "regression: the block-plan shape guard was weakened")

    def test_floated_thunks_route_past_pair_bridge(self) -> None:
        reason = have_toolchain()
        if reason is not None:
            self.skipTest(reason)
        with tempfile.TemporaryDirectory(prefix="arith001-regression-") as tmp:
            workdir = Path(tmp)
            doc, main_hs = export_jstg(TWICE_USED_SOURCE, workdir)
            admitted, output = run_envelope(doc, main_hs, workdir)
            self.assertNotIn(
                PAIR_BRIDGE_REFUSAL, output,
                f"regression: the Main.r42#0 pair-bridge refusal is back:\n{output}",
            )
            if not admitted:
                binding = refusal_binding(output)
                self.assertIsNotNone(
                    binding,
                    f"regression: decline names no binding:\n{output}",
                )
                assert binding is not None
                for thunk in ("Main.r42#", "Main.nu42#", "Main.de42#"):
                    self.assertFalse(
                        binding.startswith(thunk),
                        f"regression: floated thunk {binding} still refused:\n{output}",
                    )


class FloatedThunkPositiveTests(unittest.TestCase):
    """Positive (+) leg: valid floated shapes lower through the REF lane."""

    def test_lower_and_join_checks_cover_floated_shape(self) -> None:
        lower_check = LOWER_CHECK.read_text(encoding="utf-8")
        join_check = JOIN_CHECK.read_text(encoding="utf-8")
        self.assertIn("ordFloatedThunkLowers", lower_check,
                      "positive: the helper has no floated-thunk lowering pin")
        self.assertIn("ordTopEngages", join_check,
                      "positive: the probe has no floated-thunk routing pin")

    def test_twice_used_thunks_lower(self) -> None:
        reason = have_toolchain()
        if reason is not None:
            self.skipTest(reason)
        with tempfile.TemporaryDirectory(prefix="arith001-positive-") as tmp:
            workdir = Path(tmp)
            doc, main_hs = export_jstg(TWICE_USED_SOURCE, workdir)
            admitted, output = run_envelope(doc, main_hs, workdir)
            if admitted:
                return
            # The known follow-up slice: the spine floats into one
            # nested-let ``main_sat`` past the floated thunks.
            self.assertIn(
                "main_sat", output,
                f"positive: decline sits before the floated thunks lowered:\n{output}",
            )

    def test_bytearray_baseline_still_admits(self) -> None:
        reason = have_toolchain()
        if reason is not None:
            self.skipTest(reason)
        fixture = ROOT / "tests" / "e2e" / "fixtures" / "bytearray-main-bridge"
        if not (fixture / "Main.jstg.json").is_file():
            self.skipTest("bytearray fixture not checked out here")
        with tempfile.TemporaryDirectory(prefix="arith001-baseline-") as tmp:
            admitted, output = run_envelope(
                fixture / "Main.jstg.json", fixture / "Main.hs", Path(tmp))
            self.assertTrue(
                admitted,
                f"positive: ord-less baseline no longer admits:\n{output}",
            )


class FloatedThunkNegativeTests(unittest.TestCase):
    """Negative (-) leg: genuine out-of-scope shapes still refuse."""

    def test_nested_let_body_still_refuses(self) -> None:
        reason = have_toolchain()
        if reason is not None:
            self.skipTest(reason)
        with tempfile.TemporaryDirectory(prefix="arith001-negative-") as tmp:
            workdir = Path(tmp)
            doc, main_hs = export_jstg(MINI_LET_SOURCE, workdir)
            admitted, output = run_envelope(doc, main_hs, workdir)
            self.assertFalse(admitted, "negative: nested-let body admitted")
            self.assertIn(
                LET_REFUSAL, output,
                f"negative: let-body refusal changed shape:\n{output}",
            )

    def test_out_of_range_identities_keep_scalar_path(self) -> None:
        join_check = JOIN_CHECK.read_text(encoding="utf-8")
        lower_check = LOWER_CHECK.read_text(encoding="utf-8")
        for needle in ("out-of-range ordinal keeps the scalar path",
                       "negative ordinal keeps the scalar path",
                       "nested parent keeps the scalar path"):
            self.assertIn(needle, join_check,
                          f"negative: probe refusal pin missing ({needle})")
        self.assertIn("huge ordinal names the binder gate", lower_check,
                      "negative: helper refusal pin missing")

    def test_no_name_based_special_casing(self) -> None:
        for path in (JOIN, LOWER):
            for lineno, line in enumerate(
                    path.read_text(encoding="utf-8").splitlines(), start=1):
                stripped = line.strip()
                if stripped.startswith("--"):
                    continue
                for token in ("r42", "arith001", "nu42", "de42"):
                    self.assertNotIn(
                        token, line,
                        f"negative: {path.name}:{lineno} special-cases a test name",
                    )


if __name__ == "__main__":
    unittest.main()
