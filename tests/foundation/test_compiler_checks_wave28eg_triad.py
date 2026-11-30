# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Wave28E/28G repairs.

Census (``job-0031`` on ``darwin-5``) isolated the two remaining
non-environmental Wave28 failures after the Wave repair slice (``ffea5be5b``)
turned the other nine checks green:

* ``Wave28ECharBuilderSinkCheck`` (``33/36``): ``w28e.main-zero-structural-plus-in-renderer``
  (stale pin), ``w28e.json-roundtrip`` (``V6.2: arg_reps must be empty``),
  ``w28e.aug-post-roundtrip`` (``ident is null``).
* ``Wave28GByteStringBuilderCheck``: ``OutOfMemoryError`` at ``-Xmx1g``
  (heap exhaustion in manifest ingest) with a stale cross-jar resolution
  refusal variant (``no exported binding``) when the same module names are
  re-linked from successive jars without registry resets.

Root causes, each fixed at its root without weakening any semantic or
performance assertion:

* V6.2: ``GrinPointsToEvalDevirtPass.materialize`` (default-on since the
  Round-2 promotion) filled ``ConE.arg_reps`` from constructor descriptors.
  The sole default-pipeline introducer of non-empty ``arg_reps`` (every
  sibling pass files empty; ``ConstructorSpecializePass`` deliberately
  clears), it broke the documented ``JstgOpt`` promise that ``Writer``
  round-trips optimized documents. Fixed in the pass (files empty; nothing
  reads ``ConE.argReps`` for decisions), not by carving the roundtrip.
* ident-null: ``DemandThunkElisionPass`` strict-call-arg emitted
  ``AltType("alg", 0, null, null)``, which is wire-unrepresentable
  (``Reader`` refuses tycon-less ``alg``; ``Writer`` throws). Fixed in the
  pass (emits ``poly``, the kind for an unknown-typed scrutinee with only
  a default arm; Codegen evaluates single-default ``poly``/``alg``
  identically).
* Stale plus pin: ``prefix-replace-lift`` (Wave 34P, landed after the pin)
  fires once on the real workload, and one ``cbs_sink`` worker base arm
  (``pushTail`` bare-var case) is irreducible payload. The bound moves
  ``<= 1`` to ``<= 2`` with a per-site payload-shape audit, plus firing
  pins for both rules, so a missed sink still fails.
* Wave28G heap/stale-link: the driver held all variant images at once and
  never reset the RTS static registries between links (unlike Wave28E's
  ``prepareBench``). Fixed with sequential
  compile/link/measure/release phases through ``linkFresh`` (all four
  resets before every ``new Linker``). The residual footprint is the
  deliberate ``DocMemo`` resident-document cache (~161MB of JSON intake),
  so the check is pinned at ``-Xmx2g`` via ``make compiler-wave28eg-check``
  (S0 precedent), not by weakening the differential.

Scope: static pins over the repaired check sources, the two pass fixes,
and the Makefile target, in the style of the other foundation triads.
Runtime proof is the checks themselves (``make compiler-wave28eg-check``)
plus the affected-surface regression checks.
"""

from __future__ import annotations

import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CHECKS = ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"
OPT_SRC = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "opt"


def read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def check_src(name: str) -> str:
    return read(CHECKS / name)


def opt_src(name: str) -> str:
    return read(OPT_SRC / name)


class Wave28EGRegressionTests(unittest.TestCase):
    """Regression leg: the exact failing-first shapes are gone."""

    def test_grin_materialize_files_empty_arg_reps(self) -> None:
        text = opt_src("GrinPointsToEvalDevirtPass.java")
        self.assertIn("return new ConE(kc.con(), kc.args(), List.of());", text)
        self.assertIn("Note [Materialized constructors carry empty arg_reps]", text)
        self.assertNotIn("List.copyOf(reps)", text,
                         "regression: grin still files descriptor reps on the wire")

    def test_strict_call_arg_emits_poly_not_null_alg(self) -> None:
        text = opt_src("DemandThunkElisionPass.java")
        self.assertIn('new AltType("poly", 0, null, null)', text)
        self.assertIn("Note [Strict-call cases are poly, not alg]", text)
        self.assertNotIn('new AltType("alg", 0, null, null)', text,
                         "regression: strict-call-arg still emits wire-unrepresentable alg")

    def test_plus_pin_reconciled_with_payload_audit(self) -> None:
        text = check_src("Wave28ECharBuilderSinkCheck.java")
        self.assertIn("plusSites.size() <= 2", text)
        self.assertNotIn("countRenderPlusCalls(outMain) <= 1", text,
                         "regression: stale pre-prefix-replace bound still pinned")
        self.assertIn("w28e.main-plus-residuals-are-payload", text)
        self.assertIn("w28e.main-builder-sink-fires", text)
        self.assertIn("w28e.main-prefix-replace-lift-fires", text)

    def test_wave28g_links_only_through_link_fresh(self) -> None:
        text = check_src("Wave28GByteStringBuilderCheck.java")
        self.assertIn("private static Linker linkFresh", text)
        for reset in ("ImportBootstrap.resetForTests()",
                      "CafRegistry.resetForTests()",
                      "PapSpecializer.resetForTests()",
                      "CombinatorSpecializer.resetForTests()"):
            self.assertIn(reset, text, f"regression: {reset} missing from linkFresh")
        # The single remaining `new Linker(` is linkFresh's own construction.
        self.assertEqual(text.count("new Linker("), 1,
                         "regression: a gate links without registry resets")
        self.assertIn("at most one\n    // program image plus the shared boot cache is live", text)

    def test_wave28e_prefers_cwd_boot_archive(self) -> None:
        text = check_src("Wave28ECharBuilderSinkCheck.java")
        # Regression: preferring ../../.build first mislinks in a worktree,
        # where it resolves to a different checkout's (possibly
        # older-generation) archive whose worker numbering need not match
        # this compiler's manifests (NoSuchMethodError on b<N>$sdirect).
        # CWD-relative .build must come first, Wave28G convention.
        for name in ("BOOT_DOCS", "CLOSURE_DOCS", "BOOT_ARCHIVE"):
            decl = text[text.index(name + " = firstExisting("):]
            block = decl[:decl.index(");")]
            self.assertLess(block.index('".build/'),
                            block.index('"../../.build/'),
                            f"regression: {name} prefers the parent workspace archive")

    def test_wave28eg_makefile_target_pins_2g(self) -> None:
        text = read(ROOT / "Makefile")
        self.assertIn("compiler-wave28eg-check", text)
        target = text[text.index("compiler-wave28eg-check"):]
        self.assertIn("-Xmx2g", target[:1600])
        self.assertIn("Wave28ECharBuilderSinkCheck", target[:1600])
        self.assertIn("Wave28GByteStringBuilderCheck", target[:1600])


class Wave28EGPositiveTests(unittest.TestCase):
    """Positive leg: optimization value and gate coverage are intact."""

    def test_grin_devirt_optimization_intact(self) -> None:
        text = opt_src("GrinPointsToEvalDevirtPass.java")
        for pin in ("CASE_KNOWN_CON", "recordRewrite(NAME, CASE_KNOWN_CON)",
                    "return new ConE(kc.con(), kc.args(), List.of());",
                    "resolveVar", "repairCapture"):
            self.assertIn(pin, text, f"positive: grin devirt value lost: {pin}")

    def test_strict_call_arg_optimization_intact(self) -> None:
        text = opt_src("DemandThunkElisionPass.java")
        for pin in ('STRICT_CALL_ARG', "recordRewrite(NAME, STRICT_CALL_ARG)",
                    "replaceNode", "dropBind"):
            self.assertIn(pin, text, f"positive: strict-call-arg value lost: {pin}")

    def test_wave28e_parity_and_alloc_gates_intact(self) -> None:
        text = check_src("Wave28ECharBuilderSinkCheck.java")
        for pin in ("w28e.exec-", "w28e.alloc-reduced-", "w28e.alloc-no-regress-",
                    "w28e.alloc-total-reduced", "w28e.strict-parity",
                    "w28e.charlit-pure-ge1", "w28e.json-charlit-jvmDirect-ge4",
                    'tag + "-byte-idempotent"', 'tag + "-roundtrip"',
                    'tag + "-module-stable"',
                    '"w28e.aug-post"', '"w28e.multipfx-both-sites-rewritten"'):
            self.assertIn(pin, text, f"positive: Wave28E gate lost: {pin}")

    def test_wave28g_parity_oracle_and_alloc_gates_intact(self) -> None:
        text = check_src("Wave28GByteStringBuilderCheck.java")
        for pin in ("javaPackManyOracle", "w28g.pack-alloc-cut-ge70",
                    "w28g.addr-direct-vs-eager",
                    "w28g.addr-overflowError-deopt-parity",
                    "w28g.real-writer-roundtrip",
                    "w28g.real-both-pack-loops-jvmDirect"):
            self.assertIn(pin, text, f"positive: Wave28G gate lost: {pin}")

    def test_roundtrips_still_cover_default_pipeline_output(self) -> None:
        text = check_src("Wave28ECharBuilderSinkCheck.java")
        # No carve-out: both real docs still round-trip the full default output.
        self.assertIn('"w28e." + tag + "-roundtrip"', text)
        self.assertIn("Writer.write(back).equals(w1)", text)


class Wave28EGNegativeTests(unittest.TestCase):
    """Negative leg: wire contracts and refusal gates still fail closed."""

    def test_v62_arg_reps_refusal_not_weakened(self) -> None:
        reader = read(ROOT / "jvm" / "compiler" / "src"
                      / "ghcjvm" / "compiler" / "Reader.java")
        self.assertIn("V6.2: arg_reps must be empty in codegen-input STG", reader)

    def test_writer_ident_guard_not_weakened(self) -> None:
        writer = read(ROOT / "jvm" / "compiler" / "src"
                      / "ghcjvm" / "compiler" / "Writer.java")
        self.assertIn('throw new IllegalArgumentException("ident is null")', writer)

    def test_wave28g_pack_refusals_intact(self) -> None:
        text = check_src("Wave28GByteStringBuilderCheck.java")
        for pin in ("w28g.refuse-escaping-ws", "w28g.refuse-reversed-bounds",
                    "w28g.refuse-nonconstant-quotInt"):
            self.assertIn(pin, text, f"negative: Wave28G refusal lost: {pin}")

    def test_wave28e_sink_refusals_intact(self) -> None:
        text = check_src("Wave28ECharBuilderSinkCheck.java")
        for pin in ("w28e.caf-no-sink", "w28e.caf-no-rewrite", "w28e.caf-no-dup",
                    "w28e.inter-mismatch-refused",
                    "w28e.shadowed-nil-not-dropped",
                    "w28e.top-tail-both-sites-sunk"):
            self.assertIn(pin, text, f"negative: Wave28E refusal lost: {pin}")

    def test_lint_still_guards_default_pipeline(self) -> None:
        for name in ("Wave28ECharBuilderSinkCheck.java",
                     "Wave28GByteStringBuilderCheck.java"):
            text = check_src(name)
            self.assertIn("new OptCtx(true, 4)", text,
                           f"negative: lint disabled in {name}")


if __name__ == "__main__":
    unittest.main()
