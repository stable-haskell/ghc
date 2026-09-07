#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0003 AC3/AC5: semantic validation of a JSTG v1 document.

Every check names the rule it enforces from `docs/spec/JSTG-V1.md`. A rule
with no check here, or a check with no rule there, is a defect: the spec's
coverage test holds the other direction --
`test_spec_coverage.test_every_rule_still_states_what_the_code_does`, which
pins each rule's load-bearing phrase to its own span.

AC10 round 11 measured that this sentence was FALSE for sixteen of the
twenty-four rules: only a handful of constants were pinned, so the normative
text could be inverted -- R2.4's "MUST be refused" to "MUST be accepted",
R5.2's "propagates" to "is local" -- with the whole gate green. The claim now
names the test that makes it true, so it can be checked rather than believed.

AC3 forbids "special cases tied to GHC object identities" — nothing here reads
a Unique, a key, or an address. Validation is over the document's own text.
"""
from __future__ import annotations

import re
from dataclasses import dataclass, field

import canonical

#: Nondeterministic tokens forbidden in any field, per R3.5.
#: 2026-09-06 AC10 round 5, M4. The Windows arm was `\\\\` -- TWO escaped
#: backslashes, so it required a DOUBLED separator and `build\\out\\main`
#: and `..\\..\\etc` validated clean, while the comment claimed a Windows
#: path was the defect it repaired. Any single backslash is now a leak;
#: the pinned corpus contains none, measured. Widened to match
#: bundle.py's LEAK after the AC10 review found this reader checked only "/",
#: so a Windows path, a pid or a timestamp validated clean -- narrower than the
#: rule Goal 0002 had already paid to widen (its finding M5).
LEAKY = re.compile(r"/|\\|\bpid[=:]|\bpid\s+\d|\bhostname=|"
                   r"\d{4}-\d{2}-\d{2}T\d{2}:")

#: R2.3 names one identity scheme for v1. The VALUE was never checked, so
#: `scheme=NOT-module.occ` validated while identities were still read as
#: module.occ -- the document said one thing and the reader did another.
SCHEME = "module.occ"

#: The single form R5.1 denies. A REFUSE citing an ADMITTED form (`form=+#`)
#: with R5.1's reason attached validated clean: presence and reason were
#: checked, the form value was not.
DENIED_FORM = "unpackClosure#"

#: The reason R5.1 names normatively. A refusal citing anything else is not
#: the refusal the spec defines.
REFUSAL_REASON = "info-table-pointer-and-raw-closure-payload"
#: R4.1: "a document applying any other MUST be refused as
#: `unclassified-stg-form`". A refusal citing it names a form that is NOT
#: admitted, which is the opposite of R5.1's case and equally valid.
UNCLASSIFIED_REASON = "unclassified-stg-form"

#: R4.1's admitted table. Periodic review 983, H1: widening the accepted
#: reasons to include UNCLASSIFIED_REASON was right for an UNADMITTED form
#: (`quotRemWord2#`, which R4.1 mandates be refused exactly so) but it was
#: applied to every form. `form=+# reason=unclassified-stg-form` then validated
#: clean -- a refusal asserting that R4.1's own table does not classify a form
#: that table admits. The constant above already said this ("names a form that
#: is NOT admitted"); nothing checked it.
#:
#: Cross-pinned to the spec table and to `refuse.ALLOW_FORMS` in BOTH
#: directions by `test_spec_coverage.test_validate_ADMITTED_FORMS_matches_R4_1`,
#: so this second copy cannot drift from the first.
ADMITTED_FORMS = frozenset({
    "+#", "+##", "D#", "I#", "(#,#)", "int2Double#", "word2Int#",
})

#: `<file>:<line>` per R3.4, with no path separator (R3.5).
SOURCE_LOC = re.compile(r"^[A-Za-z0-9_.-]+:\d+$")

#: A canonical digest: 64 lowercase hex, per R3.1.
DIGEST = re.compile(r"^[0-9a-f]{64}$")

#: The only two verdicts R3.4 defines.
VERDICTS = ("ACCEPT", "REFUSE")

#: R3.1-R3.3 productions as field counts EXCLUDING the kind:
#: `stg <module> <sha256>`, `export <identity>`, `ref <from> <to-identity>`.
#: Round 3 gave R3.4 an arity check and left its three siblings bare -- the
#: class repaired at one instance. `stg C4Rec` with no digest then passed
#: R3.1's PRESENCE check, because the module was already counted while the
#: digest loop skipped the short record: fail-open, and it defeated a live
#: check rather than merely missing one.
RECORD_ARITY = {"stg": 2, "export": 1, "ref": 2}

#: Which rule owns each production, so a diagnostic names the right one.
RECORD_RULE = {"stg": "R3.1", "export": "R3.2", "ref": "R3.3"}

#: R3.4's two productions as field counts, module and verdict included:
#: `status <m> ACCEPT` and `status <m> REFUSE form= reason= source=`.
STATUS_ARITY = {"ACCEPT": 2, "REFUSE": 5}

#: `module.occ` per spec R2.3.
IDENTITY = re.compile(r"^[A-Za-z][A-Za-z0-9]*\.[A-Za-z$][A-Za-z0-9_'$]*$")


@dataclass(frozen=True)
class Error:
    rule: str
    message: str


@dataclass
class Result:
    errors: list[Error] = field(default_factory=list)

    def fail(self, rule: str, detail: str) -> None:
        self.errors.append(Error(rule, f"{rule}: {detail}"))


def _declared_modules(b: canonical.Bundle) -> list[str]:
    for k, v in b.headers:
        if k == "modules":
            return [m for m in v.split(",") if m]
    return []


def _records(b: canonical.Bundle, kind: str):
    return [f for k, f in b.records if k == kind]


def validate(b: canonical.Bundle) -> Result:
    r = Result()
    declared = _declared_modules(b)
    known = set(declared)

    # Periodic review 928, L3. R3.5 says the prohibition covers "a record's
    # KIND and every field, and a header's KEY and value -- THE WHOLE
    # DOCUMENT, not records alone." Four of the document's five surfaces were
    # scanned. The magic line -- the first line, and part of the document --
    # was not, so a bundle whose magic read
    # `/private/tmp/build/GHC-JVM-ADAPTER-BUNDLE-v0` produced ZERO R3.5
    # errors. Unreachable through the CLI, because features.check rejects any
    # inexact magic first and every command admits before interpreting; but
    # `validate.validate` is a library entry point, the rule says the whole
    # document, and a surface nothing scans is how F8 happened.
    if LEAKY.search(b.magic):
        r.fail("R3.5", f"magic {b.magic!r} carries a path or a "
                       "nondeterministic token")

    # R3.5 — no field of any record may contain '/'. Checked first and over
    # every record, because Goal 0002's F8 showed a path reaching an artifact
    # while a NO_LEAK line printed above it.
    for kind, fields in b.records:
        # R1.3 makes the KIND a record's first field, so R3.5 covers it, and
        # canonical.parse turns any bare line into a record whose kind IS that
        # whole line. So appending an absolute path to a bundle validated
        # CLEAN -- precisely the leak R3.5 exists to stop, and precisely Goal
        # 0002's F8 shape where NO_LEAK printed above a live path.
        if LEAKY.search(kind):
            r.fail("R3.5", f"record kind {kind!r} carries a path or a "
                           "nondeterministic token")
        for f in fields:
            if LEAKY.search(f):
                r.fail("R3.5", f"record {kind!r} field {f!r} carries a path or "
                               "a nondeterministic token")
    # Headers were not scanned at all: `unit=/private/tmp/build/main` was
    # accepted. R3.5 is about the document, not only its records.
    for k, val in b.headers:
        # The KEY as well as the value: `x-where/private/tmp=1` leaked a path
        # through a key while every value scanned clean.
        if LEAKY.search(k):
            r.fail("R3.5", f"header key {k!r} carries a path or a "
                           "nondeterministic token")
        if LEAKY.search(val):
            r.fail("R3.5", f"header {k!r} value {val!r} carries a path or "
                           "a nondeterministic token")

    # R3.1/R3.2/R3.3 arity. Each names an exact production and none checked
    # it, so trailing junk, a missing digest, a zero-field export and a
    # one-endpoint ref all validated clean.
    for kind, fields in b.records:
        want = RECORD_ARITY.get(kind)
        if want is not None and len(fields) != want:
            r.fail(RECORD_RULE[kind],
                   f"{kind} record {list(fields)!r} carries {len(fields)} "
                   f"field(s); its production gives exactly {want}")

    # R2.1 — `modules` is required. AC10 round 5, L4: a magic-only document,
    # and one with `modules` removed, both reported `valid; 0 records, 0
    # headers` at rc=0. R2.2 defines `modules` as naming every module the
    # document describes, and R2.2/R3.1-R3.4/R5.2 all quantify over it, so
    # without it every one of those rules is vacuously satisfied and the
    # reader reports "valid" having checked nothing. That is this project's
    # signature failure at document scope.
    # AC10 round 8, M1. This checked the key's PRESENCE, not that it names
    # anything, so `modules=` and `modules=,,,` both validated at rc 0 with
    # "0 records, 1 headers" -- every rule quantified over the declared modules
    # vacuously satisfied, which is the exact failure the comment below names.
    # The repair covered the reported instance and not its sibling. Measured:
    # tightening this ALSO survived all 250 tests, so nothing constrained the
    # boundary in either direction.
    # AC10 round 9, M3 -- the un-swept sibling of round 8's M1. That repair
    # filtered empty elements INSIDE _declared_modules, so `modules=,,,` is
    # refused while `modules=C1Prim,,C2Data` is silently normalised and the
    # malformed element becomes invisible. R2.2 says modules names every module
    # the document describes; an empty element names nothing.
    for k, val in b.headers:
        if k == "modules" and val and any(
                part.strip() == "" for part in val.split(",")):
            r.fail("R2.1", f"modules list {val!r} contains an empty element, "
                           "which names no module")

    if not _declared_modules(b):
        r.fail("R2.1", "document declares no modules, so every rule "
                       "quantified over the declared modules is vacuous")

    # R2.1 — a header key may appear once. Two `scheme=` lines with different
    # values both validated and dict() silently kept the first, so the
    # document carried a contradiction the reader could not see.
    seen_keys: list[str] = []
    for k, _v in b.headers:
        if k in seen_keys:
            r.fail("R2.1", f"header key {k!r} appears more than once")
        seen_keys.append(k)

    # R2.3 — the scheme VALUE, not merely its presence.
    for k, val in b.headers:
        if k == "scheme" and val != SCHEME:
            r.fail("R2.3", f"scheme {val!r} is not {SCHEME!r}; v1 defines "
                           "exactly one identity scheme")

    # R3.1 — one stg digest per declared module, in modules order.
    digested = [f[0] for f in _records(b, "stg") if f]
    for m in declared:
        if m not in digested:
            r.fail("R3.1", f"module {m!r} is declared but has no stg digest")

    # R3.4 — one status per declared module.
    stated = [f[0] for f in _records(b, "status") if f]
    for m in declared:
        if m not in stated:
            r.fail("R3.4", f"module {m!r} is declared but has no status")

    # R2.3 then R2.2 for exports: shape before membership, so a malformed
    # identity is reported as malformed rather than as an unknown module.
    for f in _records(b, "export"):
        if not f:
            continue
        ident = f[0]
        if not IDENTITY.match(ident):
            r.fail("R2.3", f"export {ident!r} is not module.occ")
            continue
        mod = ident.split(".", 1)[0]
        if mod not in known:
            r.fail("R2.2", f"export {ident!r} names module {mod!r}, "
                           "which is not in the modules header")

    # R3.3 — a ref must join declared modules.
    for f in _records(b, "ref"):
        if len(f) < 2:
            continue
        src, target = f[0], f[1]
        # Shape before membership, as for exports. Only the module PART was
        # ever inspected, so `ref C6Xmod C1Prim` (a bare module) and
        # `ref C6Xmod C2Data.9-not-an-occ!` both validated: R2.3's identity
        # grammar was applied to exports alone.
        if not IDENTITY.match(target):
            r.fail("R3.3", f"ref target {target!r} is not module.occ")
            continue
        # AC10 round 9, M4. R3.3 reads "a cross-module reference" and nothing
        # checked it: `ref C1Prim C1Prim.addPrim` validated. A normative word
        # with no check, which is the direction this module's header claims is
        # held.
        if src == target.split(".", 1)[0]:
            r.fail("R3.3", f"ref from {src!r} to {target!r} is not "
                           "cross-module; R3.3 defines a cross-module edge")
            continue
        if src not in known:
            r.fail("R3.3", f"ref from {src!r}, which is not declared")
        tmod = target.split(".", 1)[0]
        if tmod not in known:
            r.fail("R3.3", f"ref to {target!r}, whose module {tmod!r} "
                           "is not declared")

    # R3.1/R3.4 shape, and R3.2/R3.3 order. Each of these is a MUST in the
    # spec that had no code: the AC10 review accepted a non-hex digest, a
    # MAYBE verdict, shuffled exports and refs, stg records out of modules
    # order, and a duplicated stg record.
    seen_stg: list[str] = []
    for f in _records(b, "stg"):
        if len(f) < 2:
            continue
        if not DIGEST.match(f[1]):
            r.fail("R3.1", f"module {f[0]!r} digest {f[1]!r} is not "
                           "64 lowercase hex")
        if f[0] in seen_stg:
            r.fail("R3.1", f"module {f[0]!r} has more than one stg digest")
        seen_stg.append(f[0])
    # Deduped before comparing, so ORDER and DUPLICATION are independent
    # checks. Comparing the raw list made any duplicate also break the order
    # comparison by length, so the order check subsumed the duplicate check
    # and disabling the latter produced zero failures -- found by mutation.
    # Periodic review 928, M7. A module named twice in `modules=` was
    # reported as "stg records are not in modules order" -- the only error,
    # while the stg records were in perfect order and the defect was in the
    # header. R2.1 has a duplicate-KEY check and an empty-element check and no
    # duplicate-ELEMENT check, so a repeated module name fell through to the
    # order comparison and misnamed itself. The comment three lines above
    # warns about exactly this shape one level in: "the order check subsumed
    # the duplicate check".
    #
    # Attribution stated rather than assumed: the spec does not name duplicate
    # module NAMES. R2.1 governs the headers and requires `modules` to name at
    # least one module, and R2.2/R3.1-R3.4/R5.2 all quantify over the declared
    # modules -- which a repeat makes ambiguous. So it is reported under R2.1,
    # where the defect physically is, and the order comparison below now runs
    # against the de-duplicated list so it cannot fire falsely.
    if len(declared) != len(set(declared)):
        dupes = sorted({m for m in declared if declared.count(m) > 1})
        r.fail("R2.1", f"modules names {', '.join(repr(d) for d in dupes)} "
                       "more than once; R2.2, R3.1-R3.4 and R5.2 all quantify "
                       "over the declared modules, so a repeat makes every "
                       "one of them ambiguous")
    declared_once = list(dict.fromkeys(declared))
    ordered = list(dict.fromkeys(m for m in seen_stg if m in known))
    if ordered and ordered != [m for m in declared_once if m in set(ordered)]:
        r.fail("R3.1", "stg records are not in modules order")

    # R3.4 gives exactly TWO productions, but only the verdict TOKEN was
    # checked, so `status C1Prim ACCEPT junk=whatever` matched neither and
    # validated -- a normative production with no code. The same hole let
    # C7Reject's REFUSE be flipped to ACCEPT with form/reason/source
    # RETAINED, which is why R5.1a's bound is narrowed to the field-stripped
    # case it can honestly claim.
    #
    # EXTRA fields are R3.4's; MISSING ones stay R5.1's. Kept disjoint so no
    # fixture trips both -- the subsumption that once hid R3.1's duplicate
    # check behind its order check.
    seen_status: list[str] = []
    for f in _records(b, "status"):
        if not f:
            # AC10 round 5, HIGH 3 -- the un-swept sibling of round 4's arity
            # fix. RECORD_ARITY covers stg/export/ref but cannot cover status,
            # whose two productions have different lengths, so status kept its
            # `continue` and a bare `status` line validated CLEAN while all
            # three siblings were refused. Skipping a malformed record is how
            # it becomes invisible.
            r.fail("R3.4", "status record carries no fields; R3.4 gives two "
                           "productions and an empty record matches neither")
            continue
        if f[0] in seen_status:
            r.fail("R3.4", f"module {f[0]!r} has more than one status")
        seen_status.append(f[0])
        if len(f) < 2:
            r.fail("R3.4", f"status record for {f[0]!r} carries no verdict")
            continue
        if f[1] not in VERDICTS:
            r.fail("R3.4", f"module {f[0]!r} verdict {f[1]!r} is not "
                           f"one of {VERDICTS}")
            continue
        allowed = STATUS_ARITY[f[1]]
        if len(f) > allowed:
            r.fail("R3.4", f"module {f[0]!r} has a {f[1]} status carrying "
                           f"{len(f) - allowed} field(s) R3.4 does not give "
                           f"that production")

    exports = [f[0] for f in _records(b, "export") if f]
    if exports != sorted(exports):
        r.fail("R3.2", "export records are not sorted")
    refs = [tuple(f[:2]) for f in _records(b, "ref") if len(f) >= 2]
    if refs != sorted(refs):
        r.fail("R3.3", "ref records are not sorted")

    # R5.1 — a REFUSE status MUST carry form, reason and source. Previously
    # unenforced: flipping C7Reject to ACCEPT, or stripping the fields from
    # its REFUSE, both validated clean. The spec's ONE error condition had no
    # check and no fixture.
    for f in _records(b, "status"):
        if len(f) > 1 and f[1] == "REFUSE":
            kv = dict(p.split("=", 1) for p in f[2:] if "=" in p)
            missing = sorted({"form", "reason", "source"} - set(kv))
            if missing:
                r.fail("R5.1", f"module {f[0]!r} is REFUSE but its record "
                               f"lacks {missing}; a refusal must name the "
                               "form, the reason and a source location")
                continue
            # Presence was all that was checked, so `form=banana
            # reason=because source=nope` validated. The CONTENTS are
            # information the document already carries, unlike the verdict
            # itself (R5.1a), so they are checked.
            if not all(kv[k] for k in ("form", "reason", "source")):
                r.fail("R5.1", f"module {f[0]!r} has an empty field in its "
                               "REFUSE record")
            # Periodic review 928, H5. These two arms applied R5.1's CONTENT
            # to EVERY REFUSE record, and R5.1's text is scoped: "unpackClosure#
            # reaches an info-table pointer ... A module APPLYING IT must carry
            # status REFUSE naming the form, the reason ... and a source
            # location." Its last sentence -- "a REFUSE record missing any of
            # the three is invalid" -- is about PRESENCE, which R3.4 already
            # requires, not about which form a refusal may name.
            #
            # R4.1 REQUIRES a document applying an unadmitted form to be
            # refused as `unclassified-stg-form`, and R3.4's production takes
            # any form= and any reason=. So the reader was refusing a document
            # the spec mandates, and saying, of a form that is not admitted,
            # that it is:
            #
            #   "refuses form 'quotRemWord2#', but R5.1 denies
            #    'unpackClosure#'; a refusal citing an ADMITTED form is
            #    incoherent"
            #
            # The check is the PAIR, and it stays fail-closed: an unknown
            # reason is still invalid, so `form=banana reason=because` is
            # refused exactly as before.
            elif kv["reason"] == REFUSAL_REASON and kv["form"] != DENIED_FORM:
                r.fail("R5.1", f"module {f[0]!r} cites R5.1's reason "
                               f"{REFUSAL_REASON!r} but refuses form "
                               f"{kv['form']!r}; that reason names "
                               f"{DENIED_FORM!r}")
            elif kv["form"] == DENIED_FORM and kv["reason"] != REFUSAL_REASON:
                r.fail("R5.1", f"module {f[0]!r} refuses {DENIED_FORM!r} but "
                               f"cites reason {kv['reason']!r}; R5.1 names "
                               f"{REFUSAL_REASON!r}")
            elif (kv["reason"] == UNCLASSIFIED_REASON
                  and kv["form"] in ADMITTED_FORMS):
                r.fail("R5.1", f"module {f[0]!r} refuses {kv['form']!r} as "
                               f"{UNCLASSIFIED_REASON!r}, but R4.1 admits that "
                               "form; a refusal citing an ADMITTED form is "
                               "incoherent")
            elif kv["reason"] not in (REFUSAL_REASON, UNCLASSIFIED_REASON):
                r.fail("R5.1", f"module {f[0]!r} cites reason "
                               f"{kv['reason']!r}; the spec names "
                               f"{REFUSAL_REASON!r} (R5.1) and "
                               f"{UNCLASSIFIED_REASON!r} (R4.1)")
            elif not SOURCE_LOC.match(kv["source"]):
                r.fail("R5.1", f"module {f[0]!r} source {kv['source']!r} is "
                               "not <file>:<line>")

    # R2.2 — membership applies to stg and status too, not exports alone.
    for kind in ("stg", "status"):
        for f in _records(b, kind):
            if f and f[0] not in known:
                r.fail("R2.2", f"{kind} record names module {f[0]!r}, "
                               "which is not in the modules header")

    # R5.2 — refusal propagates across refs.
    refused = {f[0] for f in _records(b, "status")
               if len(f) > 1 and f[1] == "REFUSE"}
    accepted = {f[0] for f in _records(b, "status")
                if len(f) > 1 and f[1] == "ACCEPT"}
    for f in _records(b, "ref"):
        if len(f) < 2:
            continue
        src, tmod = f[0], f[1].split(".", 1)[0]
        if src in accepted and tmod in refused:
            r.fail("R5.2", f"module {src!r} is ACCEPT but reaches refused "
                           f"{tmod!r}; refusal must propagate")
    return r
