#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0003: canonical parse/write for the adapter bundle.

AC2 requires canonical parse->write to be byte-stable and idempotent. The
frozen interpretation is `write(parse(x)) == x` for EVERY committed artifact,
with idempotence at N>=2 rounds.

The bundle is a line-oriented text format. Its grammar, read off the frozen
artifact rather than invented:

    <magic>                                 first line, no separator
    key=value                               header fields, in emission order
    stg    <module> <sha256>                per module, in MODULES order
    export <identity>                       sorted
    ref    <from> <to>                      sorted
    status <module> <ACCEPT|REFUSE> [tab-separated fields...]

This module is DELIBERATELY not a schema validator. AC9 forbids "a hidden
secondary semantic model", so the parse here preserves what the bundle says
and adds no interpretation of its own. Validation layers are separate.

Losslessness matters more than convenience: `parse` keeps unknown header keys
and unknown record kinds verbatim, in order, so a round-trip cannot silently
drop a line it did not recognise. A parser that discards what it does not
understand cannot be byte-stable, and would fail AC2 the moment the adapter
emits something new.
"""
from __future__ import annotations

from dataclasses import dataclass, field, replace


@dataclass(frozen=True)
class Bundle:
    """A parsed bundle. Field order preserves emission order."""

    magic: str
    #: (key, value) in file order. A list, not a dict: order is canonical and
    #: a dict would also silently merge a duplicated key.
    headers: tuple[tuple[str, str], ...] = ()
    #: (kind, fields) for every tab-separated record, in file order. Unknown
    #: kinds are preserved rather than dropped.
    records: tuple[tuple[str, tuple[str, ...]], ...] = ()


class Refusal(ValueError):
    """A document this reader declines. NOT a crash.

    The fuzzer treated ValueError, KeyError and IndexError alike as
    "a refusal is the correct outcome". Only this parser raises a refusal, and
    KeyError/IndexError are exactly what an index- and dict-driven validator
    raises when it has a bug -- so the instrument was blind to the two classes
    most likely to occur, and reported 0 crashes while a planted IndexError
    fired 7 times in 400 cases. Subclasses ValueError so existing handlers
    keep working.
    """


def parse(text: str) -> Bundle:
    """Parse a bundle. Every non-blank line is accounted for."""
    lines = [ln for ln in text.split("\n") if ln != ""]
    if not lines:
        raise Refusal("FAIL-CLOSED: empty bundle")
    magic, rest = lines[0], lines[1:]
    headers: list[tuple[str, str]] = []
    records: list[tuple[str, tuple[str, ...]]] = []
    for ln in rest:
        if "\t" in ln:
            kind, *fields = ln.split("\t")
            records.append((kind, tuple(fields)))
        elif "=" in ln:
            k, v = ln.split("=", 1)
            headers.append((k, v))
        else:
            # Neither a header nor a record. Preserved as a record with no
            # fields so the round trip stays lossless; refusing here would
            # make the parser stricter than the writer, and AC2 is about
            # byte-stability, not about policing the adapter's output.
            records.append((ln, ()))
    return Bundle(magic=magic, headers=tuple(headers), records=tuple(records))


def write(b: Bundle) -> str:
    """Serialise. Inverse of `parse` for any bundle `parse` produced."""
    out = [b.magic]
    out.extend(f"{k}={v}" for k, v in b.headers)
    for kind, fields in b.records:
        out.append("\t".join((kind, *fields)) if fields else kind)
    return "\n".join(out) + "\n"


def line_count(b: Bundle) -> int:
    """Non-blank lines the model accounts for. Used to prove losslessness."""
    return 1 + len(b.headers) + len(b.records)


def with_extra_export(b: Bundle, identity: str) -> Bundle:
    """Add one export. Exists for the round-trip CONTROL: a writer that
    ignored content would pass byte-stability while encoding nothing."""
    return replace(b, records=b.records + (("export", (identity,)),))
