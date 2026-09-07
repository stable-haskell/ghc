#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0003 AC3/AC4/AC5: semantic validation, one negative fixture per rule.

Frozen interpretation (docs/testing/GOAL-0003-FREEZE.md):

    each fixture is OBSERVED FAILING for its own rule and for that rule alone,
    with the diagnostic naming the rule. An exit code is not evidence.

So every negative case below asserts the rule ID in the diagnostic, and a
separate test asserts that each fixture trips exactly one rule.
"""
from __future__ import annotations

import sys
import unittest
from pathlib import Path


def setUpModule() -> None:
    """Make patches/ghc/adapter importable when this module runs ALONE.

    Two tests added in review 983 import `refuse` to read R4.1's admitted
    table. They passed under `make adapter-tests`, which runs the suites in one
    process so another module had already put that directory on sys.path -- and
    errored on a standalone `python3 -m unittest test_validate`. A test that
    only works when something else ran first is a test with a hidden
    prerequisite.
    """
    adapter = Path(__file__).resolve().parents[1] / "adapter"
    if str(adapter) not in sys.path:
        sys.path.insert(0, str(adapter))

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
ROOT = HERE.parents[2]
BUNDLE = ROOT / "patches/ghc/corpus/observed/bundle.txt"

import canonical  # noqa: E402
import validate  # noqa: E402


def _drop(model, kind, pred):
    return canonical.Bundle(
        magic=model.magic, headers=model.headers,
        records=tuple(r for r in model.records
                      if not (r[0] == kind and pred(r[1]))))


def _add(model, kind, fields):
    return canonical.Bundle(
        magic=model.magic, headers=model.headers,
        records=model.records + ((kind, fields),))


class ValidateTests(unittest.TestCase):
    def setUp(self) -> None:
        self.model = canonical.parse(BUNDLE.read_text(encoding="utf-8"))

    # ---- AC3: the golden bundle validates, with no GHC-identity special case
    def test_golden_bundle_validates(self) -> None:
        r = validate.validate(self.model)
        self.assertEqual(r.errors, [], r.errors)

    def test_no_rule_mentions_a_ghc_object_identity(self) -> None:
        """AC3 forbids special cases tied to GHC object identities."""
        # IDENTIFIERS, via AST -- not text. Two earlier versions failed on
        # the module docstring's own sentence saying the code does NOT read a
        # Unique: first a whole-file grep, then a line filter that missed
        # docstring continuation lines. A check that cannot tell a claim from
        # the thing claimed is not a check.
        import ast
        tree = ast.parse(Path(validate.__file__).read_text(encoding="utf-8"))
        names = set()
        for node in ast.walk(tree):
            if isinstance(node, ast.Name):
                names.add(node.id)
            elif isinstance(node, ast.Attribute):
                names.add(node.attr)
        for banned in ("Unique", "getKey", "nameUnique", "getUnique"):
            self.assertNotIn(banned, names,
                             f"{banned} is a GHC object identity")

    # ---- AC4/AC5: one minimal negative per rule, each naming its rule
    def test_R2_2_module_not_declared(self) -> None:
        bad = _add(self.model, "export", ("ZZZGhost.f",))
        self._assert_only(bad, "R2.2")

    def test_R2_3_identity_not_module_dot_occ(self) -> None:
        bad = _add(self.model, "export", ("no-dot-here",))
        self._assert_only(bad, "R2.3")

    def test_R3_1_stg_digest_missing_for_a_module(self) -> None:
        bad = _drop(self.model, "stg", lambda f: f[0] == "C4Rec")
        self._assert_only(bad, "R3.1")

    def test_R3_3_ref_target_module_undeclared(self) -> None:
        bad = _add(self.model, "ref", ("C6Xmod", "ZZZGhost.x"))
        self._assert_only(bad, "R3.3")

    def test_R3_4_status_missing_for_a_module(self) -> None:
        bad = _drop(self.model, "status", lambda f: f[0] == "C3Clos")
        self._assert_only(bad, "R3.4")

    def test_R3_5_path_in_a_record(self) -> None:
        # A path in an x- record: minimal. The first attempt used a REFUSE
        # status carrying a path, which ALSO made C1Prim refused and tripped
        # R5.2 through C6Xmod's ref -- caught by _assert_only, which is what
        # the freeze's "fails for its own rule ALONE" is for.
        bad = _add(self.model, "x-note", ("see oracle/0002/corpus/X.hs",))
        self._assert_only(bad, "R3.5")

    def test_R5_1_refusal_without_form_reason_source(self) -> None:
        """The spec's ONE error condition, previously unenforced.

        Flipping C7Reject to ACCEPT, or stripping its REFUSE fields, both
        validated clean before this check existed.
        """
        recs = tuple((k, ("C7Reject", "REFUSE") if (k == "status" and f and
                                                    f[0] == "C7Reject") else f)
                     for k, f in self.model.records)
        bad = canonical.Bundle(self.model.magic, self.model.headers, recs)
        self._assert_only(bad, "R5.1")

    def test_R3_1_digest_is_not_hex(self) -> None:
        recs = tuple((k, (f[0], "not-a-digest") if (k == "stg" and f and
                                                    f[0] == "C1Prim") else f)
                     for k, f in self.model.records)
        self._assert_only(
            canonical.Bundle(self.model.magic, self.model.headers, recs),
            "R3.1")

    def test_R3_1_duplicate_stg_record(self) -> None:
        """Found by mutation: disabling the duplicate check produced ZERO
        failures, so the branch existed with nothing exercising it."""
        dup = [f for k, f in self.model.records if k == "stg"][0]
        recs = list(self.model.records)
        idx = max(i for i, (k, _) in enumerate(recs) if k == "stg")
        recs.insert(idx + 1, ("stg", dup))
        self._assert_only(
            canonical.Bundle(self.model.magic, self.model.headers,
                             tuple(recs)), "R3.1")

    def test_R3_1_stg_records_out_of_modules_order(self) -> None:
        """Also found by mutation: with the duplicate and order checks
        sharing a comparison, disabling the order half produced ZERO
        failures. They are independent now, and each has a fixture."""
        recs = list(self.model.records)
        idx = [i for i, (k, _) in enumerate(recs) if k == "stg"]
        recs[idx[0]], recs[idx[1]] = recs[idx[1]], recs[idx[0]]
        self._assert_only(
            canonical.Bundle(self.model.magic, self.model.headers,
                             tuple(recs)), "R3.1")

    def test_R3_3_refs_out_of_sorted_order(self) -> None:
        """MEDIUM 1 of AC10 round 2. My commit message for f274f497 said
        "shuffled exports and refs ... Each is checked now, with a fixture".
        The exports fixture landed; this one never did, and mutation showed
        the ref-sortedness branch had nothing asserting on it."""
        recs = list(self.model.records)
        idx = [i for i, (k, _) in enumerate(recs) if k == "ref"]
        recs[idx[0]], recs[idx[-1]] = recs[idx[-1]], recs[idx[0]]
        self._assert_only(
            canonical.Bundle(self.model.magic, self.model.headers,
                             tuple(recs)), "R3.3")

    def test_R5_1_refusal_with_wrong_reason(self) -> None:
        """MEDIUM 2: presence was checked, contents were not."""
        recs = tuple((k, (f[0], "REFUSE", "form=unpackClosure#",
                          "reason=because", "source=C7Reject.hs:15")
                      if (k == "status" and f and f[0] == "C7Reject") else f)
                     for k, f in self.model.records)
        self._assert_only(
            canonical.Bundle(self.model.magic, self.model.headers, recs),
            "R5.1")

    def test_R5_1_refusal_with_pathlike_source(self) -> None:
        recs = tuple((k, (f[0], "REFUSE", "form=unpackClosure#",
                          "reason=info-table-pointer-and-raw-closure-payload",
                          "source=nope")
                      if (k == "status" and f and f[0] == "C7Reject") else f)
                     for k, f in self.model.records)
        self._assert_only(
            canonical.Bundle(self.model.magic, self.model.headers, recs),
            "R5.1")

    def test_R3_4_accept_carrying_the_refusal_fields(self) -> None:
        """AC10 confirmation round, the HIGH.

        R3.4 gives two productions and the code checked only the verdict
        TOKEN, so flipping C7Reject to ACCEPT while KEEPING form/reason/source
        validated clean. R5.1a was cited to excuse it, on the premise that the
        document carries a digest and not the forms -- but `form=` is right
        there in the record, so the premise was false for this document.
        """
        recs = tuple((k, (f[0], "ACCEPT", "form=unpackClosure#",
                          "reason=info-table-pointer-and-raw-closure-payload",
                          "source=C7Reject.hs:15")
                      if (k == "status" and f and f[0] == "C7Reject") else f)
                     for k, f in self.model.records)
        self._assert_only(
            canonical.Bundle(self.model.magic, self.model.headers, recs),
            "R3.4")

    def test_R3_4_accept_carrying_arbitrary_junk(self) -> None:
        """`status C1Prim ACCEPT junk=whatever` matched neither production."""
        recs = tuple((k, ("C1Prim", "ACCEPT", "junk=whatever")
                      if (k == "status" and f and f[0] == "C1Prim") else f)
                     for k, f in self.model.records)
        self._assert_only(
            canonical.Bundle(self.model.magic, self.model.headers, recs),
            "R3.4")

    def test_R3_4_REFUSE_carrying_a_field_the_production_does_not_give(self) -> None:
        """AC10 round 13, MEDIUM 2 -- the REFUSE arm had a live check, no test.

        `STATUS_ARITY = {"ACCEPT": 2, "REFUSE": 5}` bounds R3.4's two
        productions, and the check is real: a REFUSE record with a sixth field
        is refused. But widening `"REFUSE": 5` to 99 SURVIVED the whole gate,
        while the identical widening of `"ACCEPT"` was killed by two fixtures.
        The ACCEPT arm carried negative cases and the REFUSE arm carried none
        -- class repaired at one instance, at fixture level, and the first
        fail-open survivor recorded against this validator.

        Kept disjoint from R5.1's fixtures on purpose: those REMOVE a required
        field and must trip R5.1, this one ADDS a field the production does
        not give and must trip R3.4. `_assert_only` enforces the distinction,
        so a fixture drifting into the neighbouring rule fails rather than
        passing for the wrong reason.
        """
        recs = tuple(
            (k, f + ("junk=whatever",)
             if (k == "status" and f and f[0] == "C7Reject") else f)
            for k, f in self.model.records)
        self._assert_only(
            canonical.Bundle(self.model.magic, self.model.headers, recs),
            "R3.4")

    def test_R3_4_status_with_no_verdict_at_all(self) -> None:
        """The old guard was `if len(f) > 1 and ...`, so a status record
        carrying only a module name skipped every check silently. A guard
        that makes a malformed record INVISIBLE is worse than one that
        misjudges it."""
        recs = tuple((k, ("C3Clos",) if (k == "status" and f and
                                         f[0] == "C3Clos") else f)
                     for k, f in self.model.records)
        self._assert_only(
            canonical.Bundle(self.model.magic, self.model.headers, recs),
            "R3.4")

    def test_R3_4_two_statuses_for_one_module(self) -> None:
        """R3.4 says one status per module; only existence was checked, so a
        document could carry a contradictory pair and validate."""
        self._assert_only(
            _add(self.model, "status", ("C3Clos", "REFUSE",
                                        "form=unpackClosure#",
                                        "reason=" + validate.REFUSAL_REASON,
                                        "source=C3Clos.hs:9")),
            "R3.4")

    def test_R5_1_refusal_with_an_empty_field(self) -> None:
        """Mutation survivor from the confirmation round: validate.py's
        empty-field arm executed but nothing asserted on it. Same shape as
        round 2's MEDIUM 1 -- correct code, missing fixture."""
        recs = tuple((k, (f[0], "REFUSE", "form=",
                          "reason=" + validate.REFUSAL_REASON,
                          "source=C7Reject.hs:15")
                      if (k == "status" and f and f[0] == "C7Reject") else f)
                     for k, f in self.model.records)
        model = canonical.Bundle(self.model.magic, self.model.headers, recs)
        self._assert_only(model, "R5.1")
        # AC10 round 5, L2: every empty field is ALSO caught by the value
        # checks that follow ("" != DENIED_FORM), so disabling this arm broke
        # no test -- _assert_only compares rule ids and cannot tell which arm
        # fired. Assert the arm's own message, or the subsumption that
        # validate.py warns about elsewhere is reintroduced here.
        self.assertIn("empty field", validate.validate(model).errors[0].message)

    # ---- AC10 round 4: two CRITICAL and three HIGH, each reproduced at rc=0
    def test_R3_5_path_in_a_record_KIND(self) -> None:
        """CRITICAL. R1.3 makes the kind a field, and canonical.parse turns a
        bare line into a record whose kind IS that line. Appending an absolute
        path to the golden bundle validated CLEAN -- the leak R3.5 exists to
        stop, in the shape of Goal 0002's F8."""
        self._assert_only(
            _add(self.model, "/private/tmp/build/main", ()), "R3.5")

    def test_R3_5_path_in_a_header_KEY(self) -> None:
        """The key was never scanned while every value was."""
        hs = self.model.headers + (("x-where/private/tmp", "1"),)
        self._assert_only(
            canonical.Bundle(self.model.magic, hs, self.model.records), "R3.5")

    def test_R3_1_stg_record_with_no_digest(self) -> None:
        """HIGH, and it DEFEATED a live check: `digested` had already counted
        the module, so R3.1's presence check passed while the digest loop
        skipped the short record."""
        recs = tuple((k, (f[0],) if (k == "stg" and f and f[0] == "C4Rec")
                      else f) for k, f in self.model.records)
        self._assert_only(
            canonical.Bundle(self.model.magic, self.model.headers, recs),
            "R3.1")

    def test_R3_1_stg_record_with_trailing_junk(self) -> None:
        recs = tuple((k, (f + ("junk=whatever",)) if k == "stg" else f)
                     for k, f in self.model.records)
        self._assert_only(
            canonical.Bundle(self.model.magic, self.model.headers, recs),
            "R3.1")

    def test_R3_2_export_record_with_trailing_junk(self) -> None:
        recs = tuple((k, (f + ("junk=whatever",))
                      if (k == "export" and f and f[0].startswith("C1Prim"))
                      else f) for k, f in self.model.records)
        self._assert_only(
            canonical.Bundle(self.model.magic, self.model.headers, recs),
            "R3.2")

    def test_R3_2_export_record_with_zero_fields(self) -> None:
        recs = tuple((k, ()) if (k == "export" and f
                                 and f[0].startswith("C1Prim")) else (k, f)
                     for k, f in self.model.records)
        self._assert_only(
            canonical.Bundle(self.model.magic, self.model.headers, recs),
            "R3.2")

    def test_R3_3_ref_target_is_a_bare_module_not_an_identity(self) -> None:
        """R2.3's grammar was applied to exports ALONE, so a ref could point
        at a module rather than an identity."""
        recs = tuple((k, (f[0], "C1Prim") if k == "ref" else f)
                     for k, f in self.model.records)
        self._assert_only(
            canonical.Bundle(self.model.magic, self.model.headers, recs),
            "R3.3")

    def test_R3_3_ref_target_occurrence_is_not_well_formed(self) -> None:
        recs = tuple((k, (f[0], "C2Data.9-not-an-occ!") if k == "ref" else f)
                     for k, f in self.model.records)
        self._assert_only(
            canonical.Bundle(self.model.magic, self.model.headers, recs),
            "R3.3")

    def test_R3_3_ref_record_with_one_endpoint(self) -> None:
        """AC10 round 5 HIGH 6. Round 4 added the arity check for THREE kinds
        and fixtures for two: dropping `"ref": 2` from RECORD_ARITY survived.
        Round 4's own closing matrix claimed every row was killed by its own
        fixture; this row had none."""
        recs = tuple((k, (f[0],) if k == "ref" else f)
                     for k, f in self.model.records)
        self._assert_only(
            canonical.Bundle(self.model.magic, self.model.headers, recs),
            "R3.3")

    def test_R3_3_ref_record_with_a_trailing_field(self) -> None:
        recs = tuple((k, (f + ("junk=whatever",)) if k == "ref" else f)
                     for k, f in self.model.records)
        self._assert_only(
            canonical.Bundle(self.model.magic, self.model.headers, recs),
            "R3.3")

    def test_R3_4_status_record_with_zero_fields(self) -> None:
        """HIGH 3, the live fail-open: a bare `status` line validated CLEAN
        while bare stg/export/ref were all refused. RECORD_ARITY cannot hold
        status, whose two productions differ in length, so it kept a
        `continue` -- and skipping a malformed record is how it becomes
        invisible."""
        self._assert_only(_add(self.model, "status", ()), "R3.4")

    def test_R2_3_a_dotted_module_name_is_refused(self) -> None:
        """§6 reserves `hierarchical-modules`; validate.py:IDENTITY is the only
        thing refusing them, and widening it to allow dots survived every test
        in two independent harnesses. This is that missing fixture."""
        recs = tuple((k, ("Aa.Bb.cc",)
                      if (k == "export" and f and f[0].startswith("C1Prim"))
                      else f) for k, f in self.model.records)
        self._assert_only(
            canonical.Bundle(self.model.magic, self.model.headers, recs),
            "R2.3")

    def test_R5_1_refusal_cites_an_ADMITTED_form(self) -> None:
        """AC10 round 4 M1. Presence and reason were checked, the form VALUE
        was not, so a REFUSE citing `form=+#` -- a form R4.1 ADMITS -- with
        R5.1's reason attached validated clean."""
        recs = tuple((k, (f[0], "REFUSE", "form=+#",
                          "reason=" + validate.REFUSAL_REASON,
                          "source=C7Reject.hs:15")
                      if (k == "status" and f and f[0] == "C7Reject") else f)
                     for k, f in self.model.records)
        self._assert_only(
            canonical.Bundle(self.model.magic, self.model.headers, recs),
            "R5.1")

    def test_R3_1_digest_is_the_wrong_LENGTH(self) -> None:
        """M4: widening DIGEST to ^[0-9a-fA-F]+$ survived, so neither the
        64-character half nor the lowercase half had anything asserting on
        it. This is the length half."""
        recs = tuple((k, (f[0], "a" * 63) if k == "stg" else f)
                     for k, f in self.model.records)
        self._assert_only(
            canonical.Bundle(self.model.magic, self.model.headers, recs),
            "R3.1")

    def test_R3_1_digest_is_UPPERCASE_hex(self) -> None:
        """M4, the case half. Canonical form is byte-stable, so a digest that
        differs only in case is a different document that must not validate."""
        recs = tuple((k, (f[0], "A" * 64) if k == "stg" else f)
                     for k, f in self.model.records)
        self._assert_only(
            canonical.Bundle(self.model.magic, self.model.headers, recs),
            "R3.1")

    def test_R2_3_scheme_value_is_checked_not_just_present(self) -> None:
        """M5: `scheme=NOT-module.occ` validated while identities were still
        read AS module.occ."""
        hs = tuple((k, "NOT-module.occ" if k == "scheme" else v)
                   for k, v in self.model.headers)
        self._assert_only(
            canonical.Bundle(self.model.magic, hs, self.model.records),
            "R2.3")

    def test_R3_5_drive_less_windows_path_is_a_leak(self) -> None:
        """AC10 round 5, M4. LEAKY's Windows arm was `\\\\` -- TWO escaped
        backslashes -- so it required a DOUBLED separator and
        `build\\artifacts\\main` validated clean while bundle.py printed
        "NO_LEAK: no path/time/pid/hostname in bundle" over it. The comment
        beside the pattern named a Windows path as the defect it repaired.
        """
        hs = self.model.headers + (("x-outdir", "build\\artifacts\\main"),)
        self._assert_only(
            canonical.Bundle(self.model.magic, hs, self.model.records),
            "R3.5")

    def test_R3_5_relative_windows_path_in_a_record_field(self) -> None:
        """The same pattern in a record rather than a header: the class.

        Carried on an unrecognised kind, which R1.5 says a reader preserves,
        so R3.5 is the only rule that can fire. Putting it in a `ref` target
        also trips R3.3 (not module.occ), and a fixture that trips two rules
        cannot show which check caught it.
        """
        self._assert_only(
            _add(self.model, "x-note", ("..\\..\\etc",)), "R3.5")

    def test_R2_1_an_empty_ELEMENT_in_the_modules_list_is_refused(self) -> None:
        """AC10 round 9, M3. Round 8's M1 filtered empty elements inside
        _declared_modules, so `modules=,,,` was refused while
        `modules=C1Prim,,C2Data` was silently normalised -- the malformed
        element invisible. The repair covered the all-empty instance and not
        the partial one."""
        hs = tuple((k, "C1Prim,,C2Data,C3Clos,C4Rec,C5Unar,C6Xmod,C7Reject"
                    if k == "modules" else v)
                   for k, v in self.model.headers)
        self._assert_only(
            canonical.Bundle(self.model.magic, hs, self.model.records), "R2.1")

    def test_R3_3_a_self_referential_ref_is_refused(self) -> None:
        """AC10 round 9, M4. R3.3 reads "a cross-module reference" and no code
        checked it: a ref whose source and target module are the same
        validated clean."""
        recs = tuple((k, ("C1Prim", "C1Prim.addPrim")) if k == "ref" else (k, f)
                     for k, f in self.model.records)
        self._assert_only(
            canonical.Bundle(self.model.magic, self.model.headers, recs),
            "R3.3")

    def test_R2_1_an_EMPTY_modules_list_is_refused(self) -> None:
        """AC10 round 8, M1. `modules=` and `modules=,,,` both validated at
        rc 0. The presence check covered the missing-header instance and not
        the empty-value sibling, while every rule quantified over the declared
        modules stayed vacuously satisfied -- the failure the check's own
        comment names."""
        for value in ("", ",,,"):
            with self.subTest(modules=value):
                hs = tuple((k, value if k == "modules" else v)
                           for k, v in self.model.headers)
                self._assert_only(
                    canonical.Bundle(self.model.magic, hs, ()), "R2.1")

    def test_R2_1_a_document_with_no_modules_header_is_refused(self) -> None:
        """AC10 round 5, L4. A magic-only document reported `valid; 0 records,
        0 headers` rc=0. R2.2/R3.1-R3.4/R5.2 all quantify over the declared
        modules, so with no `modules` header every one of them is vacuously
        satisfied and the reader announces "valid" having checked nothing --
        this project's signature failure, at document scope."""
        # Records removed too: with no `modules`, every export/stg/status also
        # trips R2.2, and a fixture that fires four rules cannot show which
        # check caught the one it is named for.
        hs = tuple((k, v) for k, v in self.model.headers if k != "modules")
        self._assert_only(
            canonical.Bundle(self.model.magic, hs, ()), "R2.1")

    def test_R2_5_an_optional_header_VALUE_is_never_interpreted(self) -> None:
        """AC10 round 11, LOW 2 -- the unswept sibling of round 9's M2.

        R2.5 says a reader MUST accept an `x-` key, MUST NOT interpret it, and
        MUST name it in its verdict. Acceptance and naming both have tests.
        "MUST NOT interpret" was enforced by ABSENCE, which is
        indistinguishable from unenforced: inserting a rule into
        `validate.validate` that refuses when an `x-` value equals "REFUSE"
        survived the entire gate.

        Round 9 found and fixed exactly this shape for the `not` header, with
        a both-directions test and a live control. The identical reasoning was
        never carried across to R2.5's own clause, so it is carried now, in
        the same shape.

        The values below are chosen to be things a reader might be tempted to
        act on -- a verdict word, a module name, a feature request, a rule id
        -- because an interpretation bug would most plausibly key on one of
        those rather than on an arbitrary string.
        """
        tempting = ("REFUSE", "ACCEPT", "C1Prim", "requires=ffi",
                    "unpackClosure#", "modules=Z", "R3.5", "")
        for value in tempting:
            with self.subTest(x_value=value):
                hs = self.model.headers + (("x-probe", value),)
                r = validate.validate(
                    canonical.Bundle(self.model.magic, hs, self.model.records))
                self.assertEqual(
                    r.errors, [],
                    f"a v1 reader acted on x-probe={value!r}; R2.5 says an "
                    "optional header MUST NOT be interpreted")

        # Control: the same document carrying the same optional header, but
        # with a real defect, IS rejected -- so the loop above is not passing
        # because validation went inert once an x- header appeared.
        broken = tuple((k, ("C1Prim",) if (k == "stg" and f and
                                           f[0] == "C1Prim") else f)
                       for k, f in self.model.records)
        self.assertTrue(
            validate.validate(
                canonical.Bundle(self.model.magic,
                                 self.model.headers + (("x-probe", "REFUSE"),),
                                 broken)).errors,
            "control failed: a defective document with an x- header was "
            "accepted, so the acceptance above proves nothing")

    def test_a_GHC_named_module_gets_no_special_treatment(self) -> None:
        """AC1-AC9 adversarial review, AC3 -- enforced by a four-name denylist.

        AC3 requires the golden bundles to validate "without special cases tied
        to GHC object identities". That was enforced by
        `test_no_rule_mentions_a_ghc_object_identity`, an AST scan for four
        literal names: Unique, getKey, nameUnique, getUnique. Measured: a
        hardcoded `if mod == "GHC": continue` inserted before R2.2's membership
        check SURVIVED all 54 tests in this file, and a document exporting
        `GHC.Int` then produced ZERO errors. `getOccName = None` survived too.

        A denylist of four identifiers is not "no special cases"; it is "not
        those four". So this asks the question behaviourally instead: a module
        whose name looks like GHC's must be validated exactly like any other.
        A syntactic scan can be walked around by choosing a fifth name; a
        behavioural assertion cannot, because the special case has to CHANGE
        THE ANSWER to be worth adding.
        """
        # An export naming an undeclared module is an R2.2 violation. The
        # module happens to be called GHC, which must not matter.
        recs = self.model.records + (("export", ("GHC.Int",)),)
        r = validate.validate(
            canonical.Bundle(self.model.magic, self.model.headers, recs))
        self.assertTrue(
            r.errors,
            "an export naming an undeclared module GHC was accepted; a "
            "GHC-named module is being special-cased somewhere")
        self.assertTrue(
            any(e.rule == "R2.2" for e in r.errors),
            f"expected R2.2 for an undeclared module, got "
            f"{[e.rule for e in r.errors]}")

        # Control: the identical shape with an ordinary name must fail the
        # same way, so the assertion above is about membership and not about
        # anything peculiar to the string "GHC".
        recs2 = self.model.records + (("export", ("Zzz.Int",)),)
        r2 = validate.validate(
            canonical.Bundle(self.model.magic, self.model.headers, recs2))
        self.assertEqual(
            sorted({e.rule for e in r.errors}),
            sorted({e.rule for e in r2.errors}),
            "a GHC-named module produced a different verdict from an "
            "ordinary one; that difference IS the special case AC3 forbids")

    def test_R2_1_the_not_header_value_is_never_grounds_for_refusal(self) -> None:
        """AC10 round 9, M2. R2.1 says a v1 reader MUST NOT reject a document
        on `not`'s value -- it is provenance, not semantics -- and that was
        "enforced by absence", which is indistinguishable from unenforced:
        inserting a rule that refuses on the value survived all 257 tests.
        Only `not=jstg-v1` was incidentally covered, by the golden bundle.

        Both directions, so absence cannot masquerade as enforcement: several
        values are accepted, and the control shows the document is otherwise
        being validated rather than waved through.
        """
        for value in ("jstg-v1", "something-else-entirely", "", "v2"):
            with self.subTest(not_value=value):
                hs = tuple((k, value if k == "not" else v)
                           for k, v in self.model.headers)
                r = validate.validate(
                    canonical.Bundle(self.model.magic, hs, self.model.records))
                self.assertEqual(
                    r.errors, [],
                    f"a v1 reader rejected a document over not={value!r}, "
                    "which R2.1 forbids")
        # control: the same document with a real defect IS rejected, so the
        # loop above is not passing because validation is inert.
        broken = tuple((k, ("C1Prim",) if (k == "stg" and f and
                                           f[0] == "C1Prim") else f)
                       for k, f in self.model.records)
        self.assertTrue(
            validate.validate(
                canonical.Bundle(self.model.magic, self.model.headers,
                                 broken)).errors)

    def test_R2_1_a_header_key_appears_at_most_once(self) -> None:
        """L1: two `scheme=` lines with conflicting values both validated and
        dict() silently kept the first, so the contradiction was invisible."""
        hs = self.model.headers + (("scheme", "module.occ"),)
        self._assert_only(
            canonical.Bundle(self.model.magic, hs, self.model.records),
            "R2.1")

    def test_R3_4_verdict_is_not_accept_or_refuse(self) -> None:
        recs = tuple((k, ("C1Prim", "MAYBE") if (k == "status" and f and
                                                 f[0] == "C1Prim") else f)
                     for k, f in self.model.records)
        self._assert_only(
            canonical.Bundle(self.model.magic, self.model.headers, recs),
            "R3.4")

    def test_R3_2_exports_out_of_sorted_order(self) -> None:
        recs = list(self.model.records)
        idx = [i for i, (k, _) in enumerate(recs) if k == "export"]
        recs[idx[0]], recs[idx[-1]] = recs[idx[-1]], recs[idx[0]]
        self._assert_only(
            canonical.Bundle(self.model.magic, self.model.headers,
                             tuple(recs)), "R3.2")

    def test_R5_1a_flipping_a_refusal_to_accept_is_NOT_detected(self) -> None:
        """The documented limit, asserted so it cannot regress silently.

        This test passes BECAUSE the validator does not catch it. That is
        R5.1a: the document carries a digest, not the forms, so a v1 reader
        has no information from which to re-derive the verdict. If this ever
        starts failing, the encoding gained the forms and R5.1a is stale.
        """
        recs = tuple((k, ("C7Reject", "ACCEPT") if (k == "status" and f and
                                                    f[0] == "C7Reject") else f)
                     for k, f in self.model.records)
        flipped = canonical.Bundle(self.model.magic, self.model.headers, recs)
        self.assertEqual(
            validate.validate(flipped).errors, [],
            "the validator now detects a flipped verdict — R5.1a in "
            "docs/spec/JSTG-V1.md is stale and must be revised")

    def test_R2_2_stg_record_names_undeclared_module(self) -> None:
        """R2.2 was enforced for exports only; stg and status were exempt."""
        bad = _add(self.model, "stg", ("ZZZGhost", "a" * 64))
        self._assert_only(bad, "R2.2")

    def test_R3_3_ref_source_module_undeclared(self) -> None:
        """The arm with no test: `if 0:` on it produced ZERO failures."""
        bad = _add(self.model, "ref", ("ZZZGhost", "C1Prim.addPrim"))
        self._assert_only(bad, "R3.3")

    def test_R3_5_windows_path_and_timestamp(self) -> None:
        """R3.5 checked only '/', narrower than the rule Goal 0002 widened."""
        for probe in ("C:\\Users\\bob\\out.txt", "built=2026-09-06T11:22:33"):
            bad = _add(self.model, "x-note", (probe,))
            self._assert_only(bad, "R3.5")

    def test_R3_5_header_value_is_scanned(self) -> None:
        """Headers were not scanned at all."""
        hdrs = self.model.headers + (("x-where", "/private/tmp/build/main"),)
        bad = canonical.Bundle(self.model.magic, hdrs, self.model.records)
        self._assert_only(bad, "R3.5")

    def test_R5_2_accepted_module_reaches_a_refused_one(self) -> None:
        # Inserted in SORTED position, not appended: appending also broke
        # R3.3's ordering rule once that check existed, and the alone-guard
        # correctly refused a fixture that perturbed two rules.
        new = ("ref", ("C1Prim", "C7Reject.inspect"))
        recs = list(self.model.records)
        refs = [i for i, (k, _) in enumerate(recs) if k == "ref"]
        recs.insert(refs[0], new)
        bad = canonical.Bundle(self.model.magic, self.model.headers,
                               tuple(recs))
        self._assert_only(bad, "R5.2")

    # ---- the guard the freeze demands
    def _assert_only(self, model, rule: str) -> None:
        r = validate.validate(model)
        self.assertTrue(r.errors, f"{rule}: fixture did not fail at all")
        rules = {e.rule for e in r.errors}
        self.assertEqual(
            rules, {rule},
            f"fixture for {rule} tripped {sorted(rules)} — a fixture must "
            f"fail for its own rule ALONE")
        self.assertIn(rule, r.errors[0].message)

    # test_every_negative_fixture_is_minimal USED to live here. Its body was
    # a loop that did nothing followed by assertTrue(True): a test that could
    # not fail, inflating the count while asserting nothing. The property it
    # named -- one fixture, one rule -- is genuinely carried by _assert_only,
    # which every negative case above goes through. Deleted rather than
    # rewritten, because the real check already exists.



class R41RefusalIsAcceptedTests(unittest.TestCase):
    """Periodic review 928, H5 -- the reader refused what the spec mandates.

    R4.1: "a document applying any other MUST be refused as
    `unclassified-stg-form`". R3.4's production is
    `REFUSE form=<f> reason=<r> source=<file>:<line>` for ANY f and r, so
    that record is expressible. `validate.py` rejected it anyway, because it
    applied R5.1's CONTENT checks to every REFUSE record -- and R5.1's text is
    scoped to "a module APPLYING IT", `unpackClosure#`.

    The diagnostic asserted a false premise on the way out: "a refusal citing
    an ADMITTED form is incoherent", of `quotRemWord2#`, which is not
    admitted. Being unadmitted is exactly why R4.1 requires the refusal.

    The check is now the PAIR, and these fixtures pin both directions so the
    repair cannot drift back into either over- or under-enforcement.
    """

    def _bundle_with(self, status_line: str) -> str:
        text = BUNDLE.read_text(encoding="utf-8")
        orig = [l for l in text.split("\n") if l.startswith("status\tC7Reject\t")]
        self.assertEqual(len(orig), 1, "fixture no longer has one C7Reject status")
        out = text.replace(orig[0], status_line)
        self.assertNotEqual(out, text, "the fixture edit was inert")
        return out

    def _errors(self, text: str):
        return validate.validate(canonical.parse(text)).errors

    def test_an_R4_1_unclassified_refusal_is_ACCEPTED(self) -> None:
        errs = self._errors(self._bundle_with(
            "status\tC7Reject\tREFUSE\tform=quotRemWord2#\t"
            "reason=unclassified-stg-form\tsource=C7Reject.hs:12"))
        self.assertEqual(
            [e.rule for e in errs], [],
            "the reader refuses the refusal R4.1 MANDATES: "
            + "; ".join(e.message for e in errs))

    def test_R5_1s_reason_still_requires_R5_1s_form(self) -> None:
        errs = self._errors(self._bundle_with(
            "status\tC7Reject\tREFUSE\tform=quotRemWord2#\t"
            "reason=info-table-pointer-and-raw-closure-payload\t"
            "source=C7Reject.hs:1"))
        self.assertIn("R5.1", [e.rule for e in errs], "the pair is not enforced")

    def test_R5_1s_form_still_requires_R5_1s_reason(self) -> None:
        errs = self._errors(self._bundle_with(
            "status\tC7Reject\tREFUSE\tform=unpackClosure#\t"
            "reason=unclassified-stg-form\tsource=C7Reject.hs:1"))
        self.assertIn("R5.1", [e.rule for e in errs], "the pair is not enforced")

    def test_an_ADMITTED_form_cannot_be_refused_as_UNCLASSIFIED(self) -> None:
        """Periodic review 983, H1 -- the half the reason-widening dropped.

        Accepting UNCLASSIFIED_REASON was right for an UNADMITTED form; R4.1
        MANDATES that refusal. It was applied to every form, so a record
        asserting R4.1's table does not classify a form that table ADMITS
        validated clean. All seven, because the defect was in the arm and not
        in any one spelling -- a single fixture here would be the enumerated
        set that keeps failing in this tree.
        """
        import refuse  # noqa: F401  (path fixed in setUpModule)
        self.assertTrue(refuse.ALLOW_FORMS, "no admitted forms to test")
        for form in sorted(refuse.ALLOW_FORMS):
            with self.subTest(form=form):
                errs = self._errors(self._bundle_with(
                    f"status\tC7Reject\tREFUSE\tform={form}\t"
                    f"reason=unclassified-stg-form\tsource=C7Reject.hs:15"))
                self.assertIn(
                    "R5.1", [e.rule for e in errs],
                    f"refusing ADMITTED form {form!r} as unclassified "
                    "validates clean")

    def test_the_R4_1_MANDATED_refusal_is_still_accepted(self) -> None:
        """The control for the test above.

        Without it, the fix could have been a re-narrowing that reinstated the
        over-enforcement the widening existed to remove.
        """
        import refuse  # noqa: F401  (path fixed in setUpModule)
        unadmitted = "quotRemWord2#"
        self.assertNotIn(unadmitted, refuse.ALLOW_FORMS,
                         "control form is admitted; it no longer controls")
        errs = self._errors(self._bundle_with(
            f"status\tC7Reject\tREFUSE\tform={unadmitted}\t"
            "reason=unclassified-stg-form\tsource=C7Reject.hs:12"))
        self.assertEqual([e.rule for e in errs], [],
                         "the reader refuses the refusal R4.1 MANDATES")

    def test_the_reason_check_is_EXACT_not_a_prefix(self) -> None:
        """Review 983, validator finding 7 — the control cannot see a widening.

        `test_an_UNNAMED_reason_is_still_refused` calls itself "The control"
        and uses `reason=because`, which shares no prefix with either named
        reason. Measured: widening arm 3 from exact membership to
        `startswith(("info-table", "unclassified"))` SURVIVES the whole adapter
        suite, and these four invented reasons then validate clean.

        R5.1 and R4.1 each name ONE reason. A reason that merely begins like
        one of them is not one of them.
        """
        for reason in ("unclassified-foreign-call", "unclassified-anything",
                       "unclassified-", "info-table-nonsense",
                       "info-table-pointer-and-raw-closure-payload-x"):
            with self.subTest(reason=reason):
                errs = self._errors(self._bundle_with(
                    f"status\tC7Reject\tREFUSE\tform=quotRemWord2#\t"
                    f"reason={reason}\tsource=C7Reject.hs:1"))
                self.assertIn(
                    "R5.1", [e.rule for e in errs],
                    f"reason={reason!r} validates clean; the reason check is "
                    "matching a prefix where the spec names an exact string")

    def test_an_UNNAMED_reason_is_still_refused(self) -> None:
        """The control. Without it, scoping the check could have been a hole."""
        errs = self._errors(self._bundle_with(
            "status\tC7Reject\tREFUSE\tform=banana\treason=because\t"
            "source=C7Reject.hs:1"))
        self.assertIn(
            "R5.1", [e.rule for e in errs],
            "an arbitrary reason validates; scoping R5.1's content checks "
            "opened a hole instead of closing an over-enforcement")



class WholeDocumentAndHeaderDefectsTests(unittest.TestCase):
    """Periodic review 928, L3 and M7 -- two surfaces the reader mis-handled."""

    def test_R3_5s_magic_scan_exercises_EVERY_leak_arm(self) -> None:
        """Review 983, validator finding 3 — one arm's fixture for six arms.

        The sibling test below uses a slash path, one of `LEAKY`'s six
        alternation arms. Measured: narrowing the magic scan to
        `if "/" in b.magic` reinstates AC10 round 5's M4 defect on the newest
        surface and SURVIVES the entire adapter suite, while six magic values
        the full pattern catches leak through unreported.

        `test_bundle.test_leak_detects_every_arm_it_claims_to` exists for the
        adapter-side surface for exactly this reason. The fifth surface arrived
        with one arm and no arm-count guard.
        """
        import features
        M = features.MAGIC
        arms = {
            "posix path":   "/private/tmp/build/" + M,
            "windows path": "C:\\build\\" + M,
            "pid=":         M + " pid=4321",
            "pid N":        M + " worker pid 4321",
            "hostname=":    M + " hostname=buildbox",
            "timestamp":    M + " 2026-09-06T10:22:",
        }
        self.assertGreaterEqual(
            validate.LEAKY.pattern.count("|") + 1, len(arms),
            "LEAKY has fewer arms than this test enumerates; the table is "
            "stale and would silently stop covering the pattern")
        for name, magic in arms.items():
            with self.subTest(arm=name):
                self.assertTrue(
                    validate.LEAKY.search(magic),
                    f"the fixture for arm {name!r} does not match LEAKY at "
                    "all, so it cannot be exercising that arm")
                b = canonical.Bundle(
                    magic=magic,
                    headers=(("kind", "x"),),
                    records=(("stg", ("M", "a" * 64)),))
                rules = [e.rule for e in validate.validate(b).errors]
                self.assertIn(
                    "R3.5", rules,
                    f"a magic line leaking via the {name!r} arm validates "
                    "clean; the magic scan covers fewer arms than LEAKY has")

    def test_R3_5_scans_the_MAGIC_line_too(self) -> None:
        """L3. R3.5 says "the whole document, not records alone".

        Four of five surfaces were scanned: record kind, record field, header
        key, header value. The magic -- the document's first line -- was not,
        so a bundle whose magic carried an absolute path produced ZERO R3.5
        errors. Unreachable through the CLI, since `features.check` rejects an
        inexact magic first; `validate.validate` is a library entry point, and
        a surface nothing scans is how Goal 0002's F8 happened.
        """
        b = canonical.Bundle(
            magic="/private/tmp/build/GHC-JVM-ADAPTER-BUNDLE-v0",
            headers=(("kind", "x"),),
            records=(("stg", ("M", "a" * 64)),))
        rules = [e.rule for e in validate.validate(b).errors]
        self.assertIn(
            "R3.5", rules,
            "a path in the magic line is not reported; R3.5 covers the whole "
            f"document, and the reader saw {rules}")

    def test_a_clean_magic_does_NOT_trip_R3_5(self) -> None:
        """The control: without it the arm above could fire on everything."""
        b = canonical.Bundle(
            magic="GHC-JVM-ADAPTER-BUNDLE-v0",
            headers=(("kind", "x"),),
            records=(("stg", ("M", "a" * 64)),))
        self.assertNotIn(
            "R3.5", [e.rule for e in validate.validate(b).errors],
            "R3.5 fires on a magic carrying no path at all")

    def test_a_duplicated_module_is_reported_as_a_HEADER_defect(self) -> None:
        """M7. It was reported as "stg records are not in modules order".

        The stg records were in perfect order; the defect was in the header.
        R2.1 had a duplicate-KEY check and an empty-element check and no
        duplicate-ELEMENT check, so a repeated module name fell through to the
        order comparison and misnamed itself -- pointing at the wrong records
        and the wrong rule, in a goal whose AC6 requires diagnostics to carry
        context.
        """
        text = BUNDLE.read_text(encoding="utf-8")
        dup = text.replace("modules=C1Prim,C2Data",
                           "modules=C1Prim,C1Prim,C2Data", 1)
        self.assertNotEqual(dup, text, "the fixture edit was inert")
        errs = validate.validate(canonical.parse(dup)).errors
        rules = [e.rule for e in errs]
        self.assertIn("R2.1", rules, f"the duplicate is not reported: {rules}")
        self.assertNotIn(
            "R3.1", rules,
            "the stg records are in modules order, but the duplicate still "
            "trips the ORDER check and blames the records for a header defect")
        self.assertTrue(
            any("more than once" in e.message for e in errs),
            "the diagnostic does not say what is actually wrong")



class R52PropagationIsLatentTests(unittest.TestCase):
    """R5.2's propagated refusal has no v1 encoding. Guard the latency.

    Periodic review 928's H5, second half, recorded as operator decision §10.
    `refuse.propagate_refusal` emits

        REFUSE module=<m> reason=reaches-refused-module via=<v>

    with no form and no source -- correctly, since a module refused by
    PROPAGATION applies no form and has no source line to cite. R3.4 gives
    only two productions and its REFUSE production requires all three fields,
    so that record cannot be written into a conforming v1 document. No code
    change fixes it: closing it means a third production, which
    JSTG-VERSION-POLICY.md classifies as a new version.

    **It is latent, not live.** Measured on the pinned corpus: one module is
    REFUSE and zero refs point into it, so propagation never fires and no such
    record has ever needed writing.

    That is a property of THIS corpus, not of v1, and nothing was watching it.
    The day a corpus adds a `ref` into a refused module, the adapter emits a
    record no reader can accept -- silently, at the seam between two
    components that each behave correctly. This test makes that day loud
    instead: it fails, and its message says the encoding decision has come due.

    Landed without waiting on §10 because it ADDS a guard rather than changing
    a rule or a test; the decision it guards remains the operator's.
    """

    def test_no_ref_points_into_a_refused_module(self) -> None:
        b = canonical.parse(BUNDLE.read_text(encoding="utf-8"))
        refused = {f[0] for k, f in b.records
                   if k == "status" and len(f) > 1 and f[1] == "REFUSE"}
        refs = [(f[0], f[1]) for k, f in b.records
                if k == "ref" and len(f) >= 2]

        self.assertTrue(
            refused,
            "the corpus has no refused module at all, so this guard is "
            "watching nothing; if that is intended, retire it")
        self.assertTrue(
            refs, "the corpus has no ref edges, so this guard cannot fire")

        into = sorted({(s, t) for s, t in refs if t.split(".")[0] in refused})
        self.assertEqual(
            into, [],
            "a ref now points into a refused module, so R5.2 propagation "
            "fires and `refuse.propagate_refusal` will emit\n"
            "    REFUSE module=<m> reason=reaches-refused-module via=<v>\n"
            "which R3.4 has no production for -- no form, no source. The v1 "
            "encoding question recorded as operator decision §10 has come "
            "due; it is no longer latent:\n  "
            + "\n  ".join(f"{s} -> {t}" for s, t in into))


if __name__ == "__main__":
    unittest.main()
