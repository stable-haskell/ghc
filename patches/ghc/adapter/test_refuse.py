#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Drive shipped refuse.classify_module / classify_text / classify_all."""
from __future__ import annotations

import re
import sys
import tempfile
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import bundle  # noqa: E402
import refuse  # noqa: E402

ROOT = HERE.parents[2]
DUMPS = ROOT / "patches/ghc/corpus/observed"
CORPUS = ROOT / "oracle/0002/corpus"


class RefuseTests(unittest.TestCase):
    def test_c7_refused_with_location_and_form(self) -> None:
        if not (DUMPS / "C7Reject-stg.txt").is_file():
            self.fail("C7Reject dump missing")
        status, msg = refuse.classify_module(CORPUS, DUMPS, "C7Reject")
        self.assertEqual(status, "REFUSE")
        self.assertIn("form=unpackClosure#", msg)
        self.assertIn("C7Reject.hs:15", msg)
        self.assertIn("info-table-pointer-and-raw-closure-payload", msg)
        self.assertNotEqual(msg.strip().lower(), "unsupported")

    def test_six_accepted(self) -> None:
        if not (DUMPS / "C1Prim-stg.txt").is_file():
            self.fail("dumps missing")
        for mod in refuse.ACCEPT_MODULES:
            status, msg = refuse.classify_module(CORPUS, DUMPS, mod)
            self.assertEqual(status, "ACCEPT", msg)
            self.assertEqual(msg, f"ACCEPT module={mod}")

    def test_unknown_form_refused(self) -> None:
        text = (
            "==================== Initial STG: ====================\n"
            "X.f = \\r [x] mysteryPrim# [x];\n"
        )
        hs = Path("fixture/unknown-stg.txt")
        status, msg = refuse.classify_text("UnknownForm", text, hs)
        self.assertEqual(status, "REFUSE")
        self.assertIn("form=mysteryPrim#", msg)
        self.assertIn("unclassified-stg-form", msg)
        self.assertNotIn("unpackClosure", msg)

    def test_empty_dumps_fail_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            with self.assertRaises(ValueError) as ctx:
                refuse.classify_all(Path(tmp), Path(tmp) / "nope")
            self.assertIn("EMPTY_INPUT", str(ctx.exception))

    def test_corpus_split(self) -> None:
        if not (DUMPS / "C7Reject-stg.txt").is_file():
            self.fail("dumps missing")
        results = refuse.classify_all(CORPUS, DUMPS)
        by = {m: s for m, s, _ in results}
        for mod in refuse.ACCEPT_MODULES:
            self.assertEqual(by[mod], "ACCEPT")
        self.assertEqual(by["C7Reject"], "REFUSE")


class RefusalEvasionTests(unittest.TestCase):
    """2026-09-06 AC10 review, F1. RED until the predicate stops being a
    same-line alphanumeric regex.

    Each case is a form that reaches raw closure or info-table payload and is
    currently ACCEPTED. The wrapped case needs no adversarial input at all:
    GHC's pretty-printer breaks wide lines by itself.
    """

    HS = Path("oracle/0002/corpus/C1Prim.hs")
    HEAD = "==================== Initial STG: ====================\n"

    def _classify(self, body: str):
        return refuse.classify_text("C1Prim", self.HEAD + body, self.HS)

    def test_real_post_unarise_c5unar_is_accepted(self) -> None:
        """The phase mismatch, pinned against real post-unarise output.

        C5Unar's ACTUAL exported STG previously REFUSED on word2Int#, a form
        unarise introduces and the pre-unarise corpus never contains. The
        fixture is genuine -ddump-adapter-stg output from the built overlay
        compiler, so this asserts against what the seam really carries rather
        than against the phase the adapter happened to be reading.
        """
        text = (HERE / "fixtures/C5Unar-post-unarise-real.txt").read_text()
        self.assertIn("word2Int#", refuse.forms_in_dump(text))
        status, msg = refuse.classify_text(
            "C5Unar", text, ROOT / "oracle/0002/corpus/C5Unar.hs")
        self.assertEqual(status, "ACCEPT", msg)

    def test_ubx_apply_adapter_sees_tuple_constructors(self) -> None:
        """Real overlay -ddump-adapter-stg: DataCon applications, not types.

        GHC prints `(#,#) [us us]`, `(#,,#) [us us us]`, `(##) []` for
        applications. The same dump's signatures use `(# Int#, Int# #)`
        and `(# #)`, which must not appear as forms.
        """
        text = (HERE / "fixtures/ubx-apply-adapter-real.txt").read_text()
        forms = refuse.forms_in_dump(text)
        self.assertIn("(#,#)", forms)
        self.assertIn("(#,,#)", forms)
        self.assertIn("(##)", forms)
        self.assertNotIn("(# GHC.Internal.Prim.Int#, GHC.Internal.Prim.Int# #)", forms)

    def test_c7_return_type_tuple_is_not_an_application(self) -> None:
        """C7Reject's `(# Addr#, ByteArray#, Array# b #)` is a TYPE."""
        text = (HERE / "fixtures/c7reject-adapter-real.txt").read_text()
        forms = refuse.forms_in_dump(text)
        self.assertEqual(forms, ["unpackClosure#"], forms)
        self.assertNotIn("(#,#)", forms)
        self.assertNotIn("(##)", forms)

    def test_ubx_typeonly_adapter_has_no_tuple_constructor_form(self) -> None:
        """Type-only module: inspect's return type and fstU's arg type."""
        text = (HERE / "fixtures/ubx-typeonly-adapter-real.txt").read_text()
        forms = refuse.forms_in_dump(text)
        self.assertEqual(forms, ["unpackClosure#"], forms)

    def test_ubx_apply_initial_sees_sum_constructors(self) -> None:
        """Real -ddump-stg-from-core: `(# _| #) [i]` and `(# |_ #) [c]`."""
        text = (HERE / "fixtures/ubx-apply-initial-real.txt").read_text()
        forms = refuse.forms_in_dump(text)
        self.assertIn("(# _| #)", forms)
        self.assertIn("(# |_ #)", forms)

    def test_c5unar_post_unarise_sees_tuple_application(self) -> None:
        text = (HERE / "fixtures/C5Unar-post-unarise-real.txt").read_text()
        forms = refuse.forms_in_dump(text)
        self.assertIn("(#,#)", forms)
        self.assertIn("word2Int#", forms)

    def test_deny_form_still_refused_in_post_unarise_output(self) -> None:
        """Allowing word2Int# must not soften the deny path on real output."""
        text = (HERE / "fixtures/C5Unar-post-unarise-real.txt").read_text()
        spiked = text + "C5Unar.leak = \\r [x] unpackClosure# [x];\n"
        status, _ = refuse.classify_text(
            "C5Unar", spiked, ROOT / "oracle/0002/corpus/C5Unar.hs")
        self.assertEqual(status, "REFUSE")

    def test_constrained_signature_is_not_an_application(self) -> None:
        """Fifth AC10 review, finding 1. A `=>` must not end the signature region.

        `_in_type_position` ended the region at the first `=` after the `::`.
        A class or equality context prints `=>`, whose `=` ended it early, so
        the type mention after it was scanned as an application. Measured on
        real output: a module whose constructors carry
        `Show a => ... Array# [Int]` REFUSED with form=Array#, though Array#
        is never applied there. `=>` is ordinary Haskell.

        This is the false-refuse class R3 closed, reopened by the review-4
        repair -- the fifth consecutive defect inside the previous fix. The
        fixture is real -ddump-adapter-stg output.
        """
        text = (HERE / "fixtures/constrained-sig-real.txt").read_text()
        forms = refuse.forms_in_dump(text)
        self.assertNotIn("Array#", forms, f"type mention scanned as call: {forms}")
        status, msg = refuse.classify_text(
            "B2", text, HERE / "fixtures/B2.hs")
        self.assertEqual(status, "ACCEPT", msg)

    def test_type_operator_containing_eq_is_not_a_signature_end(self) -> None:
        """Sixth AC10 review, finding 1. `<=` contains an `=`.

        SIG_END was `=(?!>)`, which exempted `=>` and nothing else. The `=` of
        GHC.TypeLits' `<=` is followed by a space, so the region still ended
        early and every `#`-type after it was scanned as an application.
        Measured: `f :: (n <= 10) => Proxy n -> Array# [Int] -> Int` REFUSED
        with form=Array#, though Array# is never applied.

        Sixth consecutive defect in this predicate, each inside the previous
        fix. The fixture is real -ddump-adapter-stg output.
        """
        text = (HERE / "fixtures/typelits-le-real.txt").read_text()
        forms = refuse.forms_in_dump(text)
        self.assertNotIn("Array#", forms, f"type mention scanned as call: {forms}")
        status, msg = refuse.classify_text("T3", text, HERE / "fixtures/T3.hs")
        self.assertEqual(status, "ACCEPT", msg)

    def test_inferred_kind_binder_is_not_an_application(self) -> None:
        """Seventh AC10 review, finding 1. `rfind("::")` picked the WRONG `::`.

        With a kind signature the last `::` in the segment is the KIND's, so
        NOT_SIGNATURE then inspected the type itself -- which legitimately
        contains `{`, `}` and `->`. GHC prints `forall {k}` for every inferred
        kind variable, so this hit ordinary Proxy/PolyKinds code:
        `f :: Proxy a -> Array# [Int] -> Int` REFUSED with form=Array#.
        """
        text = (HERE / "fixtures/polykinds-real.txt").read_text()
        self.assertNotIn("Array#", refuse.forms_in_dump(text))
        self.assertEqual(
            refuse.classify_text("T4", text, HERE / "fixtures/T4.hs")[0], "ACCEPT")

    def test_symbol_literal_with_eq_is_not_a_signature_end(self) -> None:
        """Seventh AC10 review, finding 2. ` = ` inside a type-level string.

        SIG_END's structural claim was "an RHS `=` is whitespace-delimited,
        other `=`s are not". A Symbol literal `"a = b"` satisfies the same
        shape, so the region ended inside the type. Review 6 named this case
        and then shipped a rule it defeats.
        """
        text = (HERE / "fixtures/symbol-eq-real.txt").read_text()
        self.assertNotIn("Array#", refuse.forms_in_dump(text))
        self.assertEqual(
            refuse.classify_text("B2", text, HERE / "fixtures/B2sym.hs")[0], "ACCEPT")

    def test_operator_binder_name_is_not_expression_syntax(self) -> None:
        """Eighth AC10 review, finding 2. The binder NAME contained `->`.

        NOT_SIGNATURE was a denylist over the text before the `::`. GHC prints
        an operator binder as `(C1Arrow.-->)`, so the name itself matched, the
        region was rejected, and the type was scanned as an expression:
        `(-->) :: Array# [Int] -> Int -> Int` REFUSED with form=Array#.

        Eighth consecutive defect in this predicate, and the third time a
        DENYLIST here has failed. The rule is now an allowlist of the shape a
        binder prefix actually has.
        """
        text = (HERE / "fixtures/operator-binder-real.txt").read_text()
        self.assertNotIn("Array#", refuse.forms_in_dump(text))
        self.assertEqual(
            refuse.classify_text("C1Arrow", text,
                                 HERE / "fixtures/C1Arrow.hs")[0], "ACCEPT")

    def test_local_binder_signature_is_protected(self) -> None:
        """Ninth AC10 review, finding 1. Nested signatures were unprotected.

        `seg.find("::")` takes the FIRST `::` in the segment, which for a
        let-bound local is the ENCLOSING top-level binder's -- whose region
        already ended at its `] =`. Every local binder signature was therefore
        scanned as an expression. Measured on a NOINLINE local carrying an
        explicit `Array# [Int]` type: forms=['I#','Array#'], REFUSE, though
        the module applies no primop and `Array#` is not even in the source
        (`source=...:0`).

        Ninth consecutive defect in this predicate.
        """
        text = (HERE / "fixtures/local-binder-sig-real.txt").read_text()
        self.assertNotIn("Array#", refuse.forms_in_dump(text))
        self.assertEqual(
            refuse.classify_text("A4", text, HERE / "fixtures/A4.hs")[0], "ACCEPT")

    def test_real_compiler_primcall_is_refused(self) -> None:
        """R1 done properly: against REAL compiler output, not an invented string.

        2026-09-06 fourth AC10 review, finding 1. The R1 repair matched
        `ccall`/`prim` preceded by start, whitespace or `(`. GHC 9.14 actually
        prints `__primcall main stg_unpackClosurezh [x]` and
        `__ffi_static_ccall_unsafe main:strlen :: [...]`, where the keyword is
        preceded by `_`. The repair therefore matched NOTHING real, and a
        module using `foreign import prim "stg_unpackClosurezh"` classified
        ACCEPT with foreign_heads=[].

        The third review's example was invented and never measured, and I
        verified the fix against that invention rather than against a compiler.
        This fixture is the actual -ddump-adapter-stg output of the built
        overlay compiler, so the test cannot drift from reality again.
        """
        text = (HERE / "fixtures/foreign-prim-real.txt").read_text()
        heads = refuse.foreign_heads(text)
        self.assertIn("stg_unpackClosurezh", heads, f"heads={heads}")
        status, msg = refuse.classify_text(
            "FPrim", text, HERE / "fixtures/FPrim.hs")
        self.assertEqual(status, "REFUSE", msg)
        self.assertIn("stg_unpackClosurezh", msg)

    def test_real_compiler_ffi_label_is_seen(self) -> None:
        text = (HERE / "fixtures/foreign-prim-real.txt").read_text()
        self.assertIn("strlen", refuse.foreign_heads(text))

    def test_ccall_case_scrutinee_does_not_hide_a_deny_form(self) -> None:
        """Finding 2: GHC prints `::` INSIDE an expression.

        The signature-region exemption then ran from that `::` and swallowed
        the case body, so a deny form in it was invisible.
        """
        status, msg = self._classify(
            "C1Prim.f = \\r [p] case __ffi_static_ccall_unsafe main:strlen "
            ":: [p] of {\n  __DEFAULT -> unpackClosure# [p]; };\n")
        self.assertEqual(status, "REFUSE", f"ccall case hid it: {msg}")

    def test_ccall_rts_closure_entry_is_refused(self) -> None:
        """R1. `ccall`/`prim` heads carry no '#', so PRIMOP_TOKEN saw nothing.

        Review 1 named `ccall stg_unpackClosurezh` under F1 as "also
        invisible". F1 was recorded CLOSED without covering it. Reachable from
        ordinary Haskell by `foreign import prim`.
        """
        for head in ("ccall", "prim"):
            status, msg = self._classify(
                f"C1Prim.f = \\r [x] {head} stg_unpackClosurezh [x];\n")
            self.assertEqual(status, "REFUSE", f"{head} head accepted: {msg}")
            # AC10 round 7, M1. Only the STATUS was asserted, so emptying
            # DENY_FOREIGN survived: the module was still refused, but by the
            # empty-ALLOW_FOREIGN catch-all with reason
            # unclassified-foreign-call instead of R5.1's normative reason.
            # The primop sibling DENY_FORMS IS reason-asserted -- the class
            # repaired at one instance.
            # AC10 round 8, M2. This read
            # `assertIn(refuse.DENY_FOREIGN["stg_unpackClosurezh"], msg)` --
            # the code's own constant against the code's own output, so
            # changing the reason to "wrong-reason-not-in-R5.1" survived all
            # 250 tests. The empty-DENY_FOREIGN mutation it was written for was
            # killed only by a KeyError raised inside the assertion itself, not
            # by observing a wrong reason. The primop sibling pins the LITERAL;
            # this now does the same, sixteenth recurrence of one class.
            self.assertIn("info-table-pointer-and-raw-closure-payload", msg,
                          f"{head}: refused, but not for R5.1's reason: {msg}")

    def test_R4_4_a_join_binder_is_admitted_not_treated_as_unknown(self) -> None:
        """AC10 round 7, M3. R4.4 says a reader MUST NOT treat `\\j` as an
        unknown binding, and grep for `\\j`, JoinId or let-no-escape across all
        sources returned only the spec-text assertion itself -- the rule had NO
        enforcing code and no fixture naming it. It was 'enforced by absence',
        which is indistinguishable from unenforced.

        Both directions, so absence cannot masquerade as enforcement: a join
        binder is ACCEPTED, and the same body with an unadmitted form in its
        place is REFUSED. If `\\j` ever started being refused, the first
        assertion fails; if the classifier stopped refusing anything, the
        second does.
        """
        join = ("C1Prim.h = \\r [x] let-no-escape {\n"
                "  C1Prim.k [Occ=LoopBreaker] :: Int# -> Int#\n"
                "  [LclId[JoinId(1)(Nothing)]] = {} \\j [k] +# [k k];\n"
                "} in C1Prim.k [x];\n")
        # AC10 round 8, L3. The body below must actually CARRY the construct
        # the rule is about: replacing let-no-escape/JoinId/\j with
        # plain/LclId/\r left this test green, so its ACCEPT half was
        # insensitive to its own subject.
        for marker in ("let-no-escape", "JoinId", "\\j "):
            self.assertIn(marker, join,
                          f"the R4.4 fixture body no longer contains {marker!r}")
        status, msg = self._classify(join)
        self.assertEqual(status, "ACCEPT",
                         f"a join binder was refused; R4.4 admits it: {msg}")
        # control: the same shape carrying a form v1 does not admit
        status2, msg2 = self._classify(join.replace("+# [k k]", "quux# [k k]"))
        self.assertEqual(status2, "REFUSE",
                         f"classifier accepted an unadmitted form: {msg2}")

    def test_a_foreign_refusal_is_OUTSIDE_v1_not_a_v1_refusal_record(self) -> None:
        """AC10 round 7, M2 -- a seam, resolved by ADR 0009 rather than by a
        spec change.

        The adapter emits `form=foreign:stg_unpackClosurezh`, and the v1 reader
        REFUSES that record, because R5.1 names `unpackClosure#` as its one
        denied form. The reviewer read that as the two halves disagreeing about
        R5.1's vocabulary. Measured, they do not: the pinned corpus contains NO
        foreign heads in either phase, and section 6 reserves `ffi` for exactly
        `__primcall`/`__ffi_*` foreign calls. A module reaching a closure
        through a foreign call is therefore OUTSIDE v1, and a producer emitting
        one must declare `requires=ffi`, which a v1 reader refuses under R2.6.

        So the reader rejecting the record is correct, and the disagreement is
        ADR 0009 working. This pins it both ways so neither half can drift into
        silently accepting a construct v1 does not define.
        """
        import sys as _sys
        _sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "jstg"))
        import canonical as _c
        import validate as _v
        status, msg = self._classify(
            "C1Prim.f = \\r [x] ccall stg_unpackClosurezh [x];\n")
        self.assertEqual(status, "REFUSE", msg)
        self.assertIn("form=foreign:stg_unpackClosurezh", msg)
        # and that form is NOT a well-formed v1 R5.1 refusal
        doc = _c.Bundle(
            "GHC-JVM-ADAPTER-BUNDLE-v0",
            (("kind", "probe"), ("scheme", "module.occ"), ("unit", "main"),
             ("modules", "C1Prim")),
            (("stg", ("C1Prim", "a" * 64)),
             ("status", ("C1Prim", "REFUSE",
                         "form=foreign:stg_unpackClosurezh",
                         "reason=" + _v.REFUSAL_REASON,
                         "source=C1Prim.hs:1"))))
        rules = {e.rule for e in _v.validate(doc).errors}
        self.assertIn(
            "R5.1", rules,
            "the v1 reader now ACCEPTS a foreign form; section 6 reserves it "
            "under `ffi`, so v1 must not define it")

    def test_unknown_foreign_call_is_refused(self) -> None:
        status, msg = self._classify(
            "C1Prim.g = \\r [x] ccall mysteryEntry [x];\n")
        self.assertEqual(status, "REFUSE", msg)
        self.assertIn("foreign", msg)

    def test_inlprag_binder_info_is_not_an_application(self) -> None:
        """R3. InlPrag= is a real key, present in this repo's own dumps."""
        forms = refuse.forms_in_dump("Foo# [InlPrag=CONLIKE] :: T\n[GblId] =\n")
        self.assertEqual(forms, [], f"binder info read as application: {forms}")

    def test_type_application_is_not_an_application(self) -> None:
        """R3. A type argument list is not a call."""
        forms = refuse.forms_in_dump(
            "x :: GHC.Internal.Prim.Array# [GHC.Internal.Types.Int]\n[GblId] =\n")
        self.assertEqual(forms, [], f"type position read as application: {forms}")

    def test_bang_marked_deny_form_is_refused(self) -> None:
        """GHC marks saturated constructor/primop applications with `!`.

        2026-09-06 second AC10 review, H1. APPLY_AFTER anchored the bracket
        immediately after the token, so `I#! [1#]` did not match. On the pinned
        corpus C3Clos, C5Unar and C6Xmod classified NOTHING and were ACCEPTed
        on an empty observation -- the F1 defect class, reintroduced by the F1
        repair.
        """
        status, msg = self._classify("C1Prim.f = \\r [x] unpackClosure#! [x];\n")
        self.assertEqual(status, "REFUSE", f"bang-marked deny form accepted: {msg}")

    def test_bang_marked_application_is_observed(self) -> None:
        forms = refuse.forms_in_dump("f = GHC.Internal.Types.I#! [1#];\n")
        self.assertIn("I#", forms)

    def test_bang_modules_are_no_longer_classified_on_nothing(self) -> None:
        """The concrete H1 regression, pinned to the modules it hit.

        Before the `!?` fix these three observed ZERO forms and were ACCEPTed
        on an empty observation. A predicate-scoped version of this test would
        be tautological: "does an application exist to find" is exactly what
        forms_in_dump answers, and the loose approximations of it match the
        type-signature/binder-metadata pairs BINDER_META rightly rejects.

        C5Unar is included: `(#,#) [us us]` is now a visible application.
        """
        import observe as _obs
        for mod in ("C3Clos", "C6Xmod", "C2Data", "C4Rec", "C5Unar"):
            text = _obs.load_text(refuse.dump_path(DUMPS, mod))
            self.assertTrue(
                refuse.forms_in_dump(text),
                f"{mod} is ACCEPTed having observed nothing")

    def test_one_line_signature_does_not_hide_a_deny_form(self) -> None:
        """H3: a `::` on the line must not exempt the whole line."""
        status, msg = self._classify(
            "C1Prim.f :: Int = \\r [x] unpackClosure# [x];\n")
        self.assertEqual(status, "REFUSE", f"one-line signature hid it: {msg}")

    def test_line_wrapped_unpackclosure_is_refused(self) -> None:
        status, msg = self._classify("C1Prim.f = \\r [x] unpackClosure#\n    [x];\n")
        self.assertEqual(status, "REFUSE", f"wrapped unpackClosure# accepted: {msg}")

    def test_underscore_primop_is_seen(self) -> None:
        status, msg = self._classify("C1Prim.g = \\r [x] atomicModifyMutVar_# [x];\n")
        self.assertEqual(status, "REFUSE", f"underscore primop invisible: {msg}")

    def test_double_hash_primop_is_seen(self) -> None:
        status, msg = self._classify(
            "C1Prim.h = \\r [x y] reallyUnsafePtrEquality## [x y];\n")
        self.assertEqual(status, "REFUSE", f"double-hash primop invisible: {msg}")


class RefusalPropagationTests(unittest.TestCase):
    """2026-09-06 AC10 review, F3. RED until refusal follows references.

    Modules are classified in isolation. A module that CALLS a refused
    module shows an ordinary application -- `C7Reject.inspect [x]`, no `#` --
    so nothing in the per-module scan can see it, and it is ACCEPTED. The
    refused capability is then reachable from an accepted module, which is
    the thing the refusal exists to prevent.
    """

    def _dumps_with_xmod_calling_reject(self, dest: Path) -> None:
        for src in DUMPS.glob("*-stg.txt"):
            text = src.read_text()
            if src.name == "C6Xmod-stg.txt":
                text += "C6Xmod.viaReject = \\r [x] C7Reject.inspect [x];\n"
            (dest / src.name).write_text(text)

    def _dumps_with_c3_calling_reject(self, dest: Path) -> None:
        """The caller is C3Clos, NOT C6Xmod.

        identity.extract derives refs from C6Xmod's dump ALONE, so a fix that
        consumes only those refs is blind to every other module. The first
        version of this test mutated C6Xmod and passed for that reason.
        """
        for src in DUMPS.glob("*-stg.txt"):
            text = src.read_text()
            if src.name == "C3Clos-stg.txt":
                text += "C3Clos.viaReject = \\r [x] C7Reject.inspect [x];\n"
            (dest / src.name).write_text(text)

    def test_non_c6_module_calling_a_refused_module_is_refused(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            d = Path(td)
            self._dumps_with_c3_calling_reject(d)
            by = {m: (st, msg) for m, st, msg in refuse.classify_all(CORPUS, d)}
        self.assertEqual(
            by["C3Clos"][0], "REFUSE",
            f"C3Clos reaches refused C7Reject yet: {by['C3Clos'][1]}")

    def test_module_calling_a_refused_module_is_refused(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            d = Path(td)
            self._dumps_with_xmod_calling_reject(d)
            by = {m: (st, msg) for m, st, msg in refuse.classify_all(CORPUS, d)}
        self.assertEqual(by["C7Reject"][0], "REFUSE")
        self.assertEqual(
            by["C6Xmod"][0], "REFUSE",
            f"C6Xmod reaches refused C7Reject yet: {by['C6Xmod'][1]}")
        self.assertIn("C7Reject", by["C6Xmod"][1])


class CorpusModOutsideC17Tests(unittest.TestCase):
    """Review 3 R8: CORPUS_MOD hardcoded C[1-7]; C8 refs were a silent no-op.

    Drive shipped module_edges / propagate_refusal (they call
    identity.CORPUS_MOD.findall). A caller of a refused module named
    C8Widths -- outside C[1-7] -- must become REFUSE. Today findall
    yields no pair, so there is no edge and propagation does nothing.
    """

    OUTSIDE = "C8Widths"

    def _dumps_c1_calling_outside(self, dest: Path) -> None:
        for src in DUMPS.glob("*-stg.txt"):
            text = src.read_text()
            if src.name == "C1Prim-stg.txt":
                text += (
                    f"C1Prim.viaWidth = {{}} \\r [x] {self.OUTSIDE}.wordPair [x];\n"
                )
            (dest / src.name).write_text(text)
        # MODULES will include C8Widths; give load_text a file so it does
        # not print FAIL-CLOSED for a missing dump. Empty is enough: this
        # module is the REFUSE node, not a caller.
        (dest / f"{self.OUTSIDE}-stg.txt").write_text(
            "==================== GHC-JVM-ADAPTER-STG: ====================\n"
        )

    def test_findall_on_c1_dump_sees_outside_module(self) -> None:
        dump = f"C1Prim.viaWidth = {{}} \\r [x] {self.OUTSIDE}.wordPair [x];\n"
        hits = refuse.identity.CORPUS_MOD.findall(dump)
        self.assertIn(
            (self.OUTSIDE, "wordPair"),
            hits,
            f"shipped CORPUS_MOD.findall missed {self.OUTSIDE}: {hits!r}",
        )

    def test_module_edges_and_refusal_propagate_outside_c1_to_c7(self) -> None:
        orig = refuse.identity.MODULES
        with tempfile.TemporaryDirectory() as td:
            d = Path(td)
            self._dumps_c1_calling_outside(d)
            refuse.identity.MODULES = orig + (self.OUTSIDE,)
            try:
                edges = refuse.module_edges(d)
                self.assertIn(
                    self.OUTSIDE,
                    edges.get("C1Prim", set()),
                    f"no edge C1Prim -> {self.OUTSIDE}: {edges!r}",
                )
                results = [
                    (m, "ACCEPT", f"ACCEPT module={m}") for m in orig
                ]
                results.append(
                    (
                        self.OUTSIDE,
                        "REFUSE",
                        f"REFUSE module={self.OUTSIDE} reason=unclassified-stg-form",
                    )
                )
                out = refuse.propagate_refusal(results, CORPUS, d)
            finally:
                refuse.identity.MODULES = orig
        by = {m: (st, msg) for m, st, msg in out}
        self.assertEqual(
            by["C1Prim"][0],
            "REFUSE",
            f"C1Prim reaches refused {self.OUTSIDE} yet: {by['C1Prim'][1]}",
        )
        self.assertIn("reaches-refused-module", by["C1Prim"][1])
        self.assertIn(self.OUTSIDE, by["C1Prim"][1])

    def test_a_NON_CORPUS_call_reaches_the_assertion_at_all(self) -> None:
        """Review 983, validator finding 6 — the sibling below is vacuous.

        It appends `GHC.Internal.unpack` to C1Prim's dump and then asserts over
        `edges.items()`. Measured: C1Prim is not a KEY of that mapping, with or
        without the poison, so the assertion only ever inspects C6Xmod's
        destinations and never touches the line the test exists for.

            with the poison line   {'C6Xmod': {'C1Prim', 'C2Data'}}
            without it             {'C6Xmod': {'C1Prim', 'C2Data'}}   identical

        It passes identically if the poison is deleted, or if `module_edges`
        stopped reading C1Prim's dump entirely.

        This asserts over the UNION of every destination, so a stray edge from
        any source is seen, and pairs it with a positive control proving the
        mechanism is live — without that control, a union over an empty mapping
        would also pass.
        """
        poison = "C1Prim.viaLib = {} \\r [x] GHC.Internal.unpack [x];\n"
        live = "C1Prim.viaLib = {} \\r [x] C2Data.size [x];\n"

        def _edges(extra: str):
            with tempfile.TemporaryDirectory() as td:
                d = Path(td)
                for src in DUMPS.glob("*-stg.txt"):
                    text = src.read_text()
                    if src.name == "C1Prim-stg.txt":
                        text += extra
                    (d / src.name).write_text(text)
                return refuse.module_edges(d)

        # positive control: an appended CORPUS-qualified call must create the
        # edge, or this fixture shape cannot demonstrate anything.
        control = _edges(live)
        self.assertIn(
            "C1Prim", control,
            "an appended corpus-qualified call did not create a C1Prim edge; "
            "the fixture cannot exercise module_edges at all, so the negative "
            "below would pass vacuously")
        self.assertIn("C2Data", control["C1Prim"])

        edges = _edges(poison)
        self.assertTrue(edges, "module_edges returned nothing")
        all_dests = set().union(*edges.values())
        self.assertNotIn(
            "GHC", all_dests,
            f"a non-corpus qualified name became an edge destination: {edges}")

    def test_non_corpus_qualified_name_is_not_an_edge(self) -> None:
        """GHC.Internal… must not become a corpus edge (MODULES is authority)."""
        with tempfile.TemporaryDirectory() as td:
            d = Path(td)
            for src in DUMPS.glob("*-stg.txt"):
                text = src.read_text()
                if src.name == "C1Prim-stg.txt":
                    text += (
                        "C1Prim.viaLib = {} \\r [x] GHC.Internal.unpack [x];\n"
                    )
                (d / src.name).write_text(text)
            edges = refuse.module_edges(d)
        for src, dests in edges.items():
            self.assertNotIn("GHC", dests, f"{src} -> {dests}")
            self.assertNotIn("Internal", dests, f"{src} -> {dests}")


class R43IntroducedFormLineTests(unittest.TestCase):
    """R4.3: a form unarise introduces has no source line.

    AC10 round 4 MEDIUM 2. Changing `else 0` to `else 1` in
    refuse.source_location — fabricating a source line — survived every
    test. word2Int# is absent from C5Unar.hs; the diagnostic must report
    line 0. A form that IS in the source must still get a real line, so a
    constant-zero implementation cannot hide here.
    """

    def test_R4_3_introduced_form_reports_line_zero(self) -> None:
        hs = CORPUS / "C5Unar.hs"
        src = hs.read_text(encoding="utf-8")
        self.assertNotIn("word2Int#", src)
        loc = refuse.source_location(hs, "word2Int#")
        self.assertEqual(loc, "C5Unar.hs:0")
        loc_real = refuse.source_location(hs, "pickSum")
        self.assertNotEqual(loc_real, "C5Unar.hs:0")
        line = int(loc_real.rsplit(":", 1)[1])
        self.assertGreater(line, 0)

    def test_a_missing_source_file_is_not_reported_as_line_zero(self) -> None:
        """AC10 round 5, L6. A missing .hs returned `:0`, the SAME string R4.3
        reserves for "this form has no source line because unarise introduced
        it". An honest unknown and a broken corpus were indistinguishable in
        the diagnostic. `:missing` is not <file>:<line>, so a refusal citing it
        is refused by R5.1 rather than passing as line zero."""
        import tempfile
        with tempfile.TemporaryDirectory() as td:
            gone = Path(td) / "NoSuchModule.hs"
            self.assertFalse(gone.is_file())
            loc = refuse.source_location(gone, "anything#")
            self.assertTrue(loc.endswith(":missing"), loc)
            self.assertNotEqual(loc, "NoSuchModule.hs:0")
        # and the two states stay distinguishable from R4.3's honest zero
        self.assertEqual(
            refuse.source_location(CORPUS / "C5Unar.hs", "word2Int#"),
            "C5Unar.hs:0")

    def test_R4_3_control_holds_across_files_not_just_within_one(self) -> None:
        """A second control, in a DIFFERENT source file.

        The control above uses `pickSum` in C5Unar.hs, which pins the
        constant-zero hypothesis tightly within one file. This one shows the
        real-line path works on another file entirely, so a per-file accident
        cannot satisfy both.
        """
        loc = refuse.source_location(CORPUS / "C7Reject.hs", "unpackClosure#")
        self.assertTrue(loc.startswith("C7Reject.hs:"), loc)
        self.assertGreater(int(loc.rsplit(":", 1)[1]), 0, loc)


class ForeignAllowlistIsPinnedTests(unittest.TestCase):
    """A class sweep found this: a live check whose constant no test pins.

    `ALLOW_FOREIGN` is EMPTY, and empty is the policy -- an unclassified
    foreign call is refused. Measured: adding `"strlen"`, a label the suite
    actually observes in a real dump, SURVIVED all four suites.
    `test_real_compiler_ffi_label_is_seen` checks only that `foreign_heads`
    SEES `strlen`, never that `classify_text` refuses it, so the allowlist can
    grow without a test dying.

    Same shape as `STATUS_ARITY["REFUSE"]`: a real check, a real constant, and
    no fixture over the arm that matters.
    """

    def test_the_foreign_allowlist_is_empty_and_stays_empty(self) -> None:
        self.assertEqual(
            set(refuse.ALLOW_FOREIGN), set(),
            "ALLOW_FOREIGN gained an entry. v1 classifies no foreign call as "
            "admissible; a label added here is refused nowhere else.")

    def test_an_allowlisted_foreign_label_would_be_ADMITTED(self) -> None:
        """The consequence, so the pin above is not merely a value check."""
        text = (HERE / "fixtures/foreign-prim-real.txt").read_text()
        # The real fixture carries stg_unpackClosurezh as well, and DENY_FOREIGN
        # is checked first, so it refuses for that label and says nothing about
        # strlen. Strip it, so what remains isolates the arm under test --
        # otherwise this passes for the wrong reason.
        isolated = "\n".join(l for l in text.splitlines()
                             if "unpackClosure" not in l)
        self.assertIn("strlen", refuse.foreign_heads(isolated),
                      "premise: the stripped fixture must still carry strlen")
        self.assertEqual(
            [h for h in refuse.foreign_heads(isolated) if h in refuse.DENY_FORMS],
            [], "premise: no denied form remains, or the refusal below is "
                "about the wrong label")

        verdict, msg = refuse.classify_text(
            "C5Unar", isolated, ROOT / "oracle/0002/corpus/C5Unar.hs")
        self.assertEqual(verdict, "REFUSE", msg)
        self.assertIn("strlen", msg)
        self.assertIn("unclassified-foreign-call", msg)


class AbsolutePathDetectorTests(unittest.TestCase):
    """`bundle.ABSPATH` is a live leak detector its own tests never exercise.

    Widening `{2,}` to `{99,}` -- so a path needs ninety-nine segments before
    it counts -- SURVIVED the whole gate. The emitter's absolute-path arm could
    be disabled by a one-character edit.
    """

    def test_a_two_segment_absolute_path_is_detected(self) -> None:
        self.assertTrue(bundle.ABSPATH.search("/Users/someone"),
                        "ABSPATH no longer matches a two-segment absolute path")

    def test_the_quantifier_still_admits_short_paths(self) -> None:
        """The mutation that survived: requiring more segments than exist."""
        for path in ("/a/b", "/nix/store", "/Users/angerman/Projects"):
            with self.subTest(path=path):
                self.assertTrue(
                    bundle.ABSPATH.search(path),
                    f"{path!r} is an absolute path and must be detected")


class AllowlistIsPinnedFromItsOwnSuiteTests(unittest.TestCase):
    """Periodic review 871, L8.

    `ALLOW_FORMS` is this module's own constant, and until now nothing in this
    module's own suite pinned it. Adding `"(##)"` back to it SURVIVED the whole
    adapter suite -- 63 tests, all green -- and was caught only by
    `test_allowlist_matches_R4_1_in_both_directions`, which lives in
    `patches/ghc/jstg/test_spec_coverage.py`.

    `make adapter-tests` runs all four suites, so the GATE holds and this was
    filed LOW. The hazard is local: anyone running this suite alone while
    editing this file gets a green board about the classifier's own allowlist.
    A constant should be guarded from where it is defined, not only from
    another package that happens to be in the same gate.

    This duplicates a check rather than moving it. That is deliberate: the jstg
    test pins the spec-to-classifier agreement as a SPEC concern, and this pins
    it as a CLASSIFIER concern. Deleting either would leave a real gap.
    """

    def _r4_1_table(self) -> set[str]:
        text = (ROOT / "docs/spec/JSTG-V1.md").read_text(encoding="utf-8")
        span = text[text.index("**R4.1**"):text.index("**R4.2**")]
        return set(re.findall(r"^\| `([^`]+)` \|", span, re.M))

    def test_allow_forms_carries_nothing_R4_1_does_not_list(self) -> None:
        listed = self._r4_1_table()
        # Control: a regex matching nothing would make the difference empty and
        # this test green having compared against an empty table.
        self.assertGreaterEqual(len(listed), 8, listed)
        self.assertTrue(refuse.ALLOW_FORMS, "ALLOW_FORMS is empty")
        self.assertEqual(
            sorted(set(refuse.ALLOW_FORMS) - listed), [],
            "the classifier ADMITS a form R4.1 does not list; R4.1 says a "
            "document applying any other form MUST be refused")

    def test_every_form_R4_1_lists_is_allowed_or_denied(self) -> None:
        listed = self._r4_1_table()
        self.assertGreaterEqual(len(listed), 8, listed)
        unhandled = sorted(listed - set(refuse.ALLOW_FORMS) - set(refuse.DENY_FORMS))
        self.assertEqual(unhandled, [],
                         "R4.1 lists forms the classifier neither allows nor denies")


class R42ExclusionIsObserved(unittest.TestCase):
    """R4.2's EXCLUSION half, observed instead of inferred.

    AC10 round 17 graded R4.2 "PARTLY". The inclusion half is pinned over real
    observations. The exclusion half -- "the unboxed sum and the unboxed
    2-tuple are the ONLY unboxed shapes v1 defines", so a 3-tuple must be
    refused -- had no test that CLASSIFIED a document applying `(#,,#)` or
    `(##)` and observed REFUSE.

    What existed was `test_ubx_apply_adapter_sees_tuple_constructors`, which
    asserts those forms come out of `forms_in_dump` -- the EXTRACTOR. That
    they are then refused was set arithmetic: they are absent from
    `ALLOW_FORMS`, and R4.1's unclassified arm refuses what is not allowed.
    True, and never watched happening. This project's own standard calls that
    a claim over zero observations.

    Measured, and each shape is isolated so that neither hides behind the
    other -- a single REFUSE naming `(#,,#)` would say nothing about `(##)`.
    """

    FIXTURE = HERE / "fixtures/ubx-apply-adapter-real.txt"
    SOURCE = ROOT / "oracle/0002/corpus/C5Unar.hs"

    def _classify(self, text: str):
        return refuse.classify_text("UbxApply", text, self.SOURCE)

    def _without(self, text: str, *tokens: str) -> str:
        out = "\n".join(
            l for l in text.split("\n") if not any(t in l for t in tokens))
        for t in tokens:
            self.assertNotIn(t, out, f"{t} survived removal; the mutation is inert")
        return out

    def test_a_wider_tuple_is_refused_and_names_itself(self) -> None:
        text = self.FIXTURE.read_text()
        self.assertIn("(#,,#)", text, "fixture no longer applies a 3-tuple")
        status, msg = self._classify(text)
        self.assertEqual(status, "REFUSE", msg)
        self.assertIn("form=(#,,#)", msg, msg)

    def test_the_nullary_tuple_is_refused_ON_ITS_OWN(self) -> None:
        """`(##)` independently, not masked by the 3-tuple refusing first."""
        text = self._without(self.FIXTURE.read_text(), "(#,,#)")
        self.assertIn("(##)", text, "nothing left to observe")
        status, msg = self._classify(text)
        self.assertEqual(status, "REFUSE", msg)
        self.assertIn("form=(##)", msg, msg)

    def test_the_ADMITTED_2_tuple_is_accepted_while_present(self) -> None:
        """The control, and the half that makes the two above mean something.

        Without this, every assertion here is satisfied by a classifier that
        refuses everything. `(#,#)` remains in the text and the verdict is
        ACCEPT, so the refusals above are about the SHAPE and not about the
        document containing an unboxed tuple at all.
        """
        text = self._without(
            self.FIXTURE.read_text(), "(#,,#)", "(##)", "int2Word#")
        self.assertIn("(#,#)", text, "the admitted 2-tuple was removed too")
        status, msg = self._classify(text)
        self.assertEqual(status, "ACCEPT", msg)

    def test_the_two_wider_shapes_are_absent_from_the_allowlist(self) -> None:
        """Why they refuse -- pinned, so a later widening trips here first."""
        self.assertIn("(#,#)", refuse.ALLOW_FORMS)
        self.assertNotIn("(#,,#)", refuse.ALLOW_FORMS)
        self.assertNotIn("(##)", refuse.ALLOW_FORMS)



class ModuleEdgesAreNotEmptyTests(unittest.TestCase):
    """Operator decision §3, closed by ADDITION rather than by amendment.

    `test_non_corpus_qualified_name_is_not_an_edge` puts BOTH of its
    assertions inside `for src, dests in edges.items()`. If `module_edges`
    ever returned `{}` the loop body would never run and the test would pass
    having observed nothing. Adding a floor to it means amending an existing
    test; this asserts the floor beside it instead.

    Measured rather than assumed: the walk currently yields **1 source module
    with 2 destinations**, so it makes two assertions today. "Cannot fail" was
    too strong -- "unguarded, and resting on one module" is the accurate claim,
    and one module away from vacuous is close enough to be worth pinning.
    """

    def test_module_edges_yields_something_to_assert_over(self) -> None:
        import tempfile
        with tempfile.TemporaryDirectory() as td:
            d = Path(td)
            for src in DUMPS.glob("*-stg.txt"):
                (d / src.name).write_text(src.read_text())
            edges = refuse.module_edges(d)

        self.assertTrue(
            edges,
            "module_edges returned nothing, so every assertion in "
            "test_non_corpus_qualified_name_is_not_an_edge is now a claim "
            "over zero observations -- it will pass while checking nothing")
        total = sum(len(v) for v in edges.values())
        self.assertGreater(
            total, 0,
            f"module_edges returned {len(edges)} source(s) but no "
            "destinations, so the inner assertions still never run")


if __name__ == "__main__":
    unittest.main()
