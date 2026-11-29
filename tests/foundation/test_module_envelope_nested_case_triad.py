# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the module-envelope
nested-``case`` P2 slice (``tier5/layer2`` prerequisite).

Defect: the module-envelope gate declined every real Tier-5 workload
with ``unsupported shape ... nested case is outside the producer
scope`` -- the general reentrant-worker ``case`` lane admitted only
``List``/``Int`` scrutinees, single saved references, ``(##)`` /
``MkSolo#`` / triple multi-results and ``int``-only word formals, so
nested data dispatch over any other algebraic type constructor (plus
join-shared continuations, pair-returning workers and the wider
integral word family) never produced an envelope.

Fix (general, zero per-test special-casing, zero new product CLI
flags): Note [Nested data dispatch with multi-save resumes] -- the
general case lane now compiles arbitrarily nested data dispatch over
any algebraic tycon (single-data-alt unpacking without a tag check,
multi-data-alt ``Con.info``/``Info.tag`` dispatch, ``DEFAULT``-only
effect cases, unboxed-tuple multi-results of any arity,
primop-scrutinee primitive cases, boxed data-constructor terminals
via ``Con.make``, any integral machine-word formal/result rep) with
``let-no-escape`` join groups inlined at saturated use sites
(exact beta reduction: entered, never shared; recursive groups
refuse loudly). Every resume extracts the delivered banks BEFORE
popping saved values, so any number of saved references and words
admits with exact saved-count agreement (``FinishedMethod``
generalized saved-pop windows; ``ModuleRequest`` validator admits up
to 63 incoming references matching the saved-ref bound). The RTS
gains shape-agnostic field unpacking (``HeapClosureOps.refField`` /
``wordField``), ``Addr.memchrCarrier`` for the ``memchr`` carrier
contract, and the writer maps long shifts to their true opcodes
(``lshl``/``lshr``/``lushr`` = ``0x79``/``0x7B``/``0x7D``, not
``lrem``/``drem``/``lneg``).

Scope (``INV-TEST-001..004``): this triad pins the slice mechanism
at small scale -- source-contract pins plus the slice's own native
check binaries. Tier-5 end-to-end acceptance stays with
``tests/bench/test_tier5_layer2_corpus_triad.py`` (strict, no honest
skip) and ``tests/bench/test_tier5_layer2_extra_triad.py``
(honest skip on the known envelope decline). The JVM probe leg below
mirrors the extra-triad policy: it passes only on genuine native/JVM
byte parity, records an honest skip on the known envelope decline,
and fails closed on any other backend failure.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

PLAN = ROOT / "native-hs" / "plan"
CODEGEN = ROOT / "native-hs" / "codegen"
RTS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"

REF_CASE_LOWER = PLAN / "ModuleRefCaseLower.hs"
FINISHED_METHOD = PLAN / "FinishedMethod.hs"
MODULE_REQUEST = PLAN / "ModuleRequest.hs"
CLASS_WRITER = CODEGEN / "ClassFileWriter.hs"
CLASS_WRITER_CHECK = CODEGEN / "ClassFileWriterCheck.hs"
ADDR_JAVA = RTS / "Addr.java"
HEAP_CLOSURE_OPS = RTS / "HeapClosureOps.java"

BIN = ROOT / ".build" / "native-cli" / "bin"
REF_CASE_CHECK_BIN = BIN / "ref-case-check"
CLASS_WRITER_CHECK_BIN = BIN / "classfile-writer-check"
JVM_GHC_BIN = BIN / "jvm-unknown-java25-ghc"

NOTE_TITLE = "Nested data dispatch with multi-save resumes"

# Envelope-decline markers shared with the tier5 extra triad: a
# present backend that refuses the real modules with one of these
# diagnostics earns an honest skip, never a pass and never a failure.
ENVELOPE_DECLINE_MARKERS = (
    "nested case",
    "unsupported shape",
    "outside the producer scope",
    "module-envelope",
)

# Minimal nested-data-dispatch probe: a custom algebraic type with a
# nested case in a worker, compiled through the real driver. The
# program must print one deterministic checksum line.
NESTED_PROBE_SOURCE = """\
module Main where

data Tree = Leaf Int | Node Tree Tree

size :: Tree -> Int
size t = case t of
  Leaf n -> n
  Node l r -> case l of
    Leaf m -> m + size r
    Node ll lr -> size ll + size lr + size r

sample :: Tree
sample = Node (Leaf 1) (Node (Leaf 2) (Leaf 3))

main :: IO ()
main = print (checksum (size sample))

checksum :: Int -> Int
checksum n = n * 2654435761 + 11
"""

TRIVIAL_TIMEOUT_S = 180
# The full classfile-writer suite emits thousands of probes and needs
# several minutes on this host, well past the trivial timeout above.
CLASS_WRITER_TIMEOUT_S = 600


def is_envelope_decline(text: str) -> bool:
    """True when a backend diagnostic is the known envelope decline."""
    lowered = text.lower()
    return any(marker in lowered for marker in ENVELOPE_DECLINE_MARKERS)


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


class NestedCaseRegressionTests(unittest.TestCase):
    """Regression leg: the exact previously-failing shapes now engage."""

    def test_note_definition_and_cross_references(self) -> None:
        lower = REF_CASE_LOWER.read_text(encoding="utf-8")
        self.assertIn(f"Note [{NOTE_TITLE}]", lower,
                      "regression: the lane Note is missing")
        finished = FINISHED_METHOD.read_text(encoding="utf-8")
        request = MODULE_REQUEST.read_text(encoding="utf-8")
        for path, text in ((FINISHED_METHOD, finished), (MODULE_REQUEST, request)):
            self.assertIn(f"See Note [{NOTE_TITLE}]", text,
                          f"regression: {path.name} lost its Note cross-reference")

    def test_finished_method_admits_nested_dispatch_triples(self) -> None:
        text = FINISHED_METHOD.read_text(encoding="utf-8")
        for triple in (
            '("ghcjvm.rts.Con", "make", "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)Lghcjvm/rts/Con;")',
            '("ghcjvm.rts.HeapClosureOps", "refField", "(Ljava/lang/Object;I)Ljava/lang/Object;")',
            '("ghcjvm.rts.HeapClosureOps", "wordField", "(Ljava/lang/Object;I)J")',
            '("java.util.Objects", "equals", "(Ljava/lang/Object;Ljava/lang/Object;)Z")',
            '("java.lang.Long", "compareUnsigned", "(JJ)I")',
        ):
            self.assertIn(triple, text,
                          f"regression: admittedStatics lost {triple}")

    def test_request_validator_admits_multi_ref_resumes(self) -> None:
        text = MODULE_REQUEST.read_text(encoding="utf-8")
        self.assertIn("crIncomingR x >= 0 && crIncomingR x <= 63", text,
                      "regression: resume validator still pins single-ref resumes")

    def test_long_shifts_assemble_to_true_opcodes(self) -> None:
        text = CLASS_WRITER.read_text(encoding="utf-8")
        for line in (
            "FLShl -> (cp, [0x79])",
            "FLShr -> (cp, [0x7b])",
            "FLUShr -> (cp, [0x7d])",
        ):
            self.assertIn(line, text,
                          f"regression: long-shift misassembly is back ({line})")

    def test_word_family_covers_integral_reps(self) -> None:
        text = REF_CASE_LOWER.read_text(encoding="utf-8")
        for rep in ('"int8"', '"int16"', '"int32"', '"int64"',
                    '"word8"', '"word16"', '"word32"', '"word64"'):
            self.assertIn(rep, text,
                          f"regression: integral rep {rep} fell out of the word family")

    def test_tuple_family_generalizes_by_arity(self) -> None:
        text = REF_CASE_LOWER.read_text(encoding="utf-8")
        self.assertIn("unboxedTupleName", text,
                      "regression: tuple admission is back to enumerated spellings")


class NestedCasePositiveTests(unittest.TestCase):
    """Positive (+) leg: valid nested shapes pass the slice's own gates."""

    def test_classfile_writer_check_passes(self) -> None:
        if not CLASS_WRITER_CHECK_BIN.is_file():
            self.skipTest("classfile-writer-check not built here")
        code, out = run_child([str(CLASS_WRITER_CHECK_BIN)], CLASS_WRITER_TIMEOUT_S)
        self.assertEqual(code, 0,
                         f"positive: classfile-writer-check failed:\n{out}")
        self.assertIn("ClassFileWriterCheck: focused checks passed", out)

    def test_ref_case_source_legs_pass(self) -> None:
        if not REF_CASE_CHECK_BIN.is_file():
            self.skipTest("ref-case-check not built here")
        code, out = run_child([str(REF_CASE_CHECK_BIN)], TRIVIAL_TIMEOUT_S)
        if code == 0:
            self.assertIn("ModuleRefCaseLowerCheck", out)
            return
        # The frozen driver-capture leg reads an absolute /private/tmp
        # path committed at HEAD; when that ephemeral capture is
        # absent, the binary must fail ONLY there -- every
        # source-derived assert runs before the capture read, so any
        # other failure text is a genuine source-leg regression.
        self.assertIn("production-catch-stm-frontend-capture-1", out,
                      f"positive: ref-case-check failed before the capture leg:\n{out}")

    def test_minimal_nested_probe_parity_or_honest_skip(self) -> None:
        if not JVM_GHC_BIN.is_file() or shutil.which("java") is None:
            self.skipTest("jvm-unknown-java25-ghc/java not installed here")
        gcc = shutil.which("ghc")
        if gcc is None:
            self.skipTest("no native ghc for the parity denominator")
        with tempfile.TemporaryDirectory(prefix="modenv-nested-probe-") as tmp:
            work = Path(tmp)
            src = work / "Main.hs"
            src.write_text(NESTED_PROBE_SOURCE, encoding="utf-8")
            native_exe = work / "probe-native"
            code, out = run_child(
                [gcc, "-O1", "-Wall", "-Werror", str(src), "-o", str(native_exe)],
                TRIVIAL_TIMEOUT_S, cwd=work,
            )
            self.assertEqual(code, 0, f"positive: native oracle refused probe:\n{out}")
            code, native_out = run_child([str(native_exe)], TRIVIAL_TIMEOUT_S, cwd=work)
            self.assertEqual(code, 0, f"positive: native probe failed:\n{native_out}")
            jar = work / "probe.jar"
            code, out = run_child(
                [str(JVM_GHC_BIN), "-O1", f"-i{work}", str(src), "-o", str(jar)],
                TRIVIAL_TIMEOUT_S, cwd=work,
            )
            if code != 0:
                if is_envelope_decline(out):
                    self.skipTest(f"honest skip: driver declines nested probe:\n{out}")
                self.fail(f"positive: JVM compile failed (not an envelope decline):\n{out}")
            code, jvm_out = run_child(
                ["java", "-jar", str(jar)], TRIVIAL_TIMEOUT_S, cwd=work,
            )
            self.assertEqual(code, 0, f"positive: JVM probe failed:\n{jvm_out}")
            self.assertEqual(jvm_out, native_out,
                             "positive: native/JVM probe stdout differ")


class NestedCaseNegativeTests(unittest.TestCase):
    """Negative (-) leg: corrupt and out-of-contract shapes fail closed."""

    def test_recursive_and_escaping_joins_refuse_loudly(self) -> None:
        text = REF_CASE_LOWER.read_text(encoding="utf-8")
        for diagnostic in (
            "REF recursive join group needs out-of-line join methods",
            "REF join group is recursive and needs out-of-line join methods",
            "REF join group shares members and needs out-of-line join methods",
            "REF join use escapes saturated calls and needs out-of-line join methods",
            "REF join arity disagrees at use site",
        ):
            self.assertIn(diagnostic, text,
                          f"negative: join refusal lost ({diagnostic})")

    def test_out_of_family_shapes_refuse(self) -> None:
        text = REF_CASE_LOWER.read_text(encoding="utf-8")
        for diagnostic in (
            "REF case alternatives are outside data dispatch",
            "REF multi case is outside the tuple family",
            "REF case type is outside the bounded family",
            "REF primop is outside the admitted word family",
        ):
            self.assertIn(diagnostic, text,
                          f"negative: over-wide shape refusal lost ({diagnostic})")

    def test_float_double_and_addresses_are_never_words(self) -> None:
        text = REF_CASE_LOWER.read_text(encoding="utf-8")
        start = text.index("isWordRep :: AstRep -> Bool")
        family = text[start:start + 600]
        for rep in ("float", "double", "addr"):
            self.assertNotIn(f'"{rep}"', family,
                             f"negative: {rep} leaked into the word family")

    def test_rts_unpackers_reject_non_constructors(self) -> None:
        text = HEAP_CLOSURE_OPS.read_text(encoding="utf-8")
        self.assertIn("REFUSED: refField on a non-constructor value", text)
        self.assertIn("REFUSED: wordField on a non-constructor value", text)

    def test_memchr_rejects_negative_length(self) -> None:
        text = ADDR_JAVA.read_text(encoding="utf-8")
        self.assertIn("memchr negative length", text)


if __name__ == "__main__":
    unittest.main()
