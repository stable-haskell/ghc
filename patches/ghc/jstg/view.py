#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Pretty and semantic-diff views over canonical.Bundle.

These are VIEWS. They read a Bundle and return a string. They do not parse,
do not define a document dataclass, and do not interpret GHC objects.
Spec R1.6 / AC9: one model, one parse.
"""
from __future__ import annotations

from collections import Counter

import canonical

DIGEST_PREFIX = 12


def _header(b: canonical.Bundle, key: str) -> str:
    for k, v in b.headers:
        if k == key:
            return v
    return ""


def _declared_modules(b: canonical.Bundle) -> tuple[str, ...]:
    raw = _header(b, "modules")
    return tuple(m for m in raw.split(",") if m)


def _records(b: canonical.Bundle, kind: str) -> tuple[tuple[str, ...], ...]:
    return tuple(f for k, f in b.records if k == kind)


def _digests(b: canonical.Bundle) -> dict[str, str]:
    out: dict[str, str] = {}
    for f in _records(b, "stg"):
        if f:
            out[f[0]] = f[1] if len(f) > 1 else ""
    return out


def _exports(b: canonical.Bundle) -> tuple[str, ...]:
    return tuple(f[0] for f in _records(b, "export") if f)


def _refs(b: canonical.Bundle) -> tuple[tuple[str, str], ...]:
    return tuple((f[0], f[1]) for f in _records(b, "ref") if len(f) >= 2)


def _statuses(b: canonical.Bundle) -> dict[str, tuple[str, ...]]:
    out: dict[str, tuple[str, ...]] = {}
    for f in _records(b, "status"):
        if f:
            out[f[0]] = tuple(f[1:])
    return out


def _abbrev(digest: str) -> str:
    if len(digest) <= DIGEST_PREFIX:
        return digest
    return digest[:DIGEST_PREFIX]


def _export_module(ident: str) -> str:
    return ident.split(".", 1)[0] if "." in ident else ident


def pretty(b: canonical.Bundle, name: str = "") -> str:
    """Human-readable view of a Bundle. `name` is a basename, never a path."""
    declared = _declared_modules(b)
    digests = _digests(b)
    exports = _exports(b)
    refs = _refs(b)
    statuses = _statuses(b)
    seen = list(declared)
    for m in sorted({*digests, *statuses}):
        if m not in seen:
            seen.append(m)

    lines: list[str] = []
    if name:
        lines.append(f"bundle {name}")
    lines.append(f"modules {len(seen)}")
    for m in seen:
        st = statuses.get(m, ())
        verdict = st[0] if st else "?"
        extra = " ".join(st[1:]) if len(st) > 1 else ""
        dgst = _abbrev(digests.get(m, ""))
        bits = [m, verdict]
        if extra:
            bits.append(extra)
        if dgst:
            bits.append(f"stg={dgst}")
        lines.append(" ".join(bits))

    lines.append("exports")
    grouped: dict[str, list[str]] = {}
    for ident in exports:
        grouped.setdefault(_export_module(ident), []).append(ident)
    for m in seen:
        if m not in grouped:
            continue
        lines.append(f"  {m}")
        for ident in grouped[m]:
            lines.append(f"    {ident}")
    for m in sorted(grouped):
        if m in seen:
            continue
        lines.append(f"  {m}")
        for ident in grouped[m]:
            lines.append(f"    {ident}")

    lines.append("refs")
    if not refs:
        lines.append("  (none)")
    else:
        for src, dest in refs:
            lines.append(f"  {src} -> {dest}")
    return "\n".join(lines) + "\n"


def _show(rec: tuple) -> str:
    """A record as one readable line: kind then fields."""
    kind, fields = rec
    return " ".join((kind,) + tuple(fields)) if fields else kind


def _semantic(b: canonical.Bundle) -> tuple:
    """Order-insensitive projection of the fields diff reports.

    Headers are IN the projection. They were left out, so two documents
    differing only in `scheme` -- the identity encoding itself -- or in `unit`
    or a `requires` feature compared semantically equal, and diff answered
    "order-only; not different": a positive claim, and false. Sorted, so a
    header REORDER stays order-only while a value change does not.
    """
    # The MAGIC and the records themselves, not projections of them. The
    # earlier tuple omitted the magic entirely and pushed records through
    # frozenset/dict, so a changed magic, a duplicated record, and an added
    # unrecognised line all compared EQUAL and diff answered "order-only; not
    # different" -- a positive claim, and false. Sorting keeps a pure
    # reordering order-only while multiplicity and unknown kinds now count,
    # which is also what R1.5 requires of a reader that preserves them.
    return (
        b.magic,
        tuple(sorted(b.headers)),
        tuple(sorted(b.records)),
    )


def diff(
    a: canonical.Bundle,
    b: canonical.Bundle,
    name_a: str = "",
    name_b: str = "",
) -> str:
    """Semantic diff of two Bundles. Names are basenames."""
    if a == b:
        return "no change\n"
    if _semantic(a) == _semantic(b):
        return "order-only; not different\n"

    lines: list[str] = []
    if name_a or name_b:
        left = name_a or "-"
        right = name_b or "-"
        lines.append(f"diff {left} {right}")

    if a.magic != b.magic:
        lines.append(f"changed magic {a.magic} -> {b.magic}")

    ha, hb = dict(a.headers), dict(b.headers)
    for k in sorted(set(ha) | set(hb)):
        va, vb = ha.get(k), hb.get(k)
        if va == vb:
            continue
        if va is None:
            lines.append(f"added header {k}={vb}")
        elif vb is None:
            lines.append(f"removed header {k}={va}")
        else:
            lines.append(f"changed header {k} {va} -> {vb}")

    ma, mb = set(_declared_modules(a)), set(_declared_modules(b))
    for m in sorted(mb - ma):
        lines.append(f"added module {m}")
    for m in sorted(ma - mb):
        lines.append(f"removed module {m}")

    ea, eb = set(_exports(a)), set(_exports(b))
    for ident in sorted(eb - ea):
        lines.append(f"added export {ident}")
    for ident in sorted(ea - eb):
        lines.append(f"removed export {ident}")

    ra, rb = set(_refs(a)), set(_refs(b))
    for src, dest in sorted(rb - ra):
        lines.append(f"added ref {src} -> {dest}")
    for src, dest in sorted(ra - rb):
        lines.append(f"removed ref {src} -> {dest}")

    sa, sb = _statuses(a), _statuses(b)
    for m in sorted(set(sa) | set(sb)):
        if m in sa and m in sb and sa[m] != sb[m]:
            lines.append(
                f"changed status {m} {' '.join(sa[m])} -> {' '.join(sb[m])}"
            )
        elif m in sb and m not in sa:
            lines.append(f"added status {m} {' '.join(sb[m])}")
        elif m in sa and m not in sb:
            lines.append(f"removed status {m} {' '.join(sa[m])}")

    da, db = _digests(a), _digests(b)
    for m in sorted(set(da) | set(db)):
        if m in da and m in db and da[m] != db[m]:
            lines.append(
                f"changed digest {m} {_abbrev(da[m])} -> {_abbrev(db[m])}"
            )
        elif m in db and m not in da:
            lines.append(f"added digest {m} {_abbrev(db[m])}")
        elif m in da and m not in db:
            lines.append(f"removed digest {m} {_abbrev(da[m])}")

    # Every projection above goes through set() or dict(), so multiplicity,
    # unrecognised kinds, bare lines and fields past the projected ones are
    # invisible to the REPORT even though _semantic sees them. Round 5 found
    # diff announcing a DIFFERENCE with an entirely empty body in 9 of 12
    # classes -- a duplicated record, an added unknown kind, a trailing field.
    # An operator reading that concludes the documents match. They do not.
    # Round 4 repaired the oracle and left the report; this is that sweep.
    # ALWAYS, not only when the body is otherwise empty. AC10 round 7, H3:
    # round 5 fixed the empty-body case and left the non-empty one, so a
    # document differing in BOTH a header value and a duplicated record
    # reported only the header -- an operator reads that list as complete.
    # The multiset sweep is the only thing that sees multiplicity, unknown
    # kinds and bare lines, so it must run whenever anything differs. Some
    # differences are therefore named twice; a diff that repeats itself is
    # strictly better than one that omits.
    # Periodic review 871, L1. This block stood under a literal
    # `if True:` -- scaffolding left from the round-5 version that ran
    # the sweep only for an empty body. It always ran, so removing the
    # condition changes nothing, but an unfalsifiable literal sitting in
    # a file this project mutation-tests is the very shape the reviews
    # hunt for, and it should not be the reader's job to prove that a
    # guard in the guard-checking code was only ever decoration.
    # HEADERS too, not only records. Round 5 swept the record projections
    # and left this sibling: the report does `dict(a.headers)`, which
    # collapses a duplicate, while _semantic compares sorted headers and
    # calls it a difference. So duplicating any header produced a
    # difference with an EMPTY body -- and with no names, literally "\n".
    # features.check ADMITS a duplicate header, so the command runs.
    ha_c, hb_c = Counter(a.headers), Counter(b.headers)
    for h, n in sorted((hb_c - ha_c).items()):
        lines.append(f"added header x{n} {h[0]}={h[1]}")
    for h, n in sorted((ha_c - hb_c).items()):
        lines.append(f"removed header x{n} {h[0]}={h[1]}")
    ca, cb = Counter(a.records), Counter(b.records)
    for rec, n in sorted((cb - ca).items()):
        lines.append(f"added record x{n} {_show(rec)}")
    for rec, n in sorted((ca - cb).items()):
        lines.append(f"removed record x{n} {_show(rec)}")

    return "\n".join(lines) + "\n"
