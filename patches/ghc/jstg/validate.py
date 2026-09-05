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
            if "/" in f:
                r.fail("R3.5", f"record {kind!r} field {f!r} contains a path; "
                               "absolute or relative, a path is a leak")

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
