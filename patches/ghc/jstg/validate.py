#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0003 AC3/AC5: semantic validation of a JSTG v1 document.

Every check names the rule it enforces from `docs/spec/JSTG-V1.md`. A rule
with no check here, or a check with no rule there, is a defect: the spec's
coverage test holds the other direction.

AC3 forbids "special cases tied to GHC object identities" — nothing here reads
a Unique, a key, or an address. Validation is over the document's own text.
"""
from __future__ import annotations

import re
from dataclasses import dataclass, field

import canonical

#: Nondeterministic tokens forbidden in any field, per R3.5. Widened to match
#: bundle.py's LEAK after the AC10 review found this reader checked only "/",
#: so a Windows path, a pid or a timestamp validated clean -- narrower than the
#: rule Goal 0002 had already paid to widen (its finding M5).
LEAKY = re.compile(r"/|\\\\|[A-Za-z]:\\|\bpid[=:]|\bhostname=|"
                   r"\d{4}-\d{2}-\d{2}T\d{2}:")

#: The reason R5.1 names normatively. A refusal citing anything else is not
#: the refusal the spec defines.
REFUSAL_REASON = "info-table-pointer-and-raw-closure-payload"

#: `<file>:<line>` per R3.4, with no path separator (R3.5).
SOURCE_LOC = re.compile(r"^[A-Za-z0-9_.-]+:\d+$")

#: A canonical digest: 64 lowercase hex, per R3.1.
DIGEST = re.compile(r"^[0-9a-f]{64}$")

#: The only two verdicts R3.4 defines.
VERDICTS = ("ACCEPT", "REFUSE")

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

    # R3.5 — no field of any record may contain '/'. Checked first and over
    # every record, because Goal 0002's F8 showed a path reaching an artifact
    # while a NO_LEAK line printed above it.
    for kind, fields in b.records:
        for f in fields:
            if LEAKY.search(f):
                r.fail("R3.5", f"record {kind!r} field {f!r} carries a path or "
                               "a nondeterministic token")
    # Headers were not scanned at all: `unit=/private/tmp/build/main` was
    # accepted. R3.5 is about the document, not only its records.
    for k, val in b.headers:
        if LEAKY.search(val):
            r.fail("R3.5", f"header {k!r} value {val!r} carries a path or "
                           "a nondeterministic token")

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
    ordered = list(dict.fromkeys(m for m in seen_stg if m in known))
    if ordered and ordered != [m for m in declared if m in set(ordered)]:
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
            elif kv["reason"] != REFUSAL_REASON:
                r.fail("R5.1", f"module {f[0]!r} cites reason "
                               f"{kv['reason']!r}; R5.1 names "
                               f"{REFUSAL_REASON!r}")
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
