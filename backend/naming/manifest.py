#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""The link manifest: identity, generated name, shard, profile.

Authority for Goal 0004 AC5. Built from a sequence of JSTG identities and
a frozen profile; presentation order is sorted out, never read.

Three checks, each both directions (GOAL-0004-NAMING-AND-LINK-MANIFEST.md
§3), each with a control observed failing before it is trusted:

* missing  — every bundle identity appears exactly once, and every
  manifest identity appears in the bundle (bundle ⊆ manifest AND
  manifest ⊆ bundle). A one-way subset is how Goal 0003 lost nine
  findings of this shape.
* duplicate — every generated name appears exactly once, and the
  recorded name is the mapping of the recorded identity (name →
  identity and identity → name). Class names that differ only by
  case are a duplicate in the filesystem namespace (APFS/NTFS):
  ``Xml.render`` and ``XML.render`` mint distinct JVM names that
  share one inode.
* profile — every entry's digest equals the frozen profile, AND the
  recorded name is the name minted under that frozen profile. Forging
  the field while keeping a name from another profile is the other
  direction.

Uncovered (GOAL-0004-FREEZE.md §2):

* Multi-shard emission: this step records shard 0 for each identity.
  Several shards of one identity would fail "exactly once" until a
  later revision names the (identity, shard) pair as the key.
* Byte-identity of classfiles (AC2's N-from-clean). This instrument
  names; it does not emit.
"""
from __future__ import annotations

from collections import Counter
from dataclasses import dataclass, field

from .names import (
    DIGEST,
    LEAKY,
    Refusal,
    name_entity,
    parse_qualified,
    split_identity,
)

MAGIC = "GHC-JVM-LINK-MANIFEST-v0"


@dataclass(frozen=True)
class LinkEntry:
    identity: str
    name: str
    shard: int
    profile: str


@dataclass(frozen=True)
class Manifest:
    profile: str
    entries: tuple[LinkEntry, ...]


@dataclass(frozen=True)
class Error:
    rule: str
    message: str


@dataclass
class Result:
    errors: list[Error] = field(default_factory=list)

    def fail(self, rule: str, detail: str) -> None:
        self.errors.append(Error(rule, f"{rule}: {detail}"))


def _sorted_entries(entries: tuple[LinkEntry, ...]) -> tuple[LinkEntry, ...]:
    return tuple(sorted(entries, key=lambda e: (e.identity, e.shard, e.name)))


def build_manifest(
    identities: tuple[str, ...],
    profile: str,
    shard: int = 0,
) -> Manifest:
    """Pure. Output order is identity order, not input order."""
    if not DIGEST.match(profile):
        raise Refusal(f"profile digest is not 64 lowercase hex: {profile!r}")
    seen: list[str] = []
    entries: list[LinkEntry] = []
    for ident in identities:
        split_identity(ident)
        if ident in seen:
            raise Refusal(
                f"bundle identity {ident} appears more than once; "
                "the mapping is one name per identity"
            )
        seen.append(ident)
        named = name_entity(ident, profile, shard)
        entries.append(LinkEntry(
            identity=ident,
            name=named.qualified,
            shard=named.shard,
            profile=profile,
        ))
    _raise_casefold_class_collision(tuple(entries))
    return Manifest(profile=profile, entries=_sorted_entries(tuple(entries)))


def _class_name(entry: LinkEntry) -> str:
    return parse_qualified(entry.name).class_name


def _casefold_class_groups(
    entries: tuple[LinkEntry, ...],
) -> tuple[tuple[LinkEntry, ...], ...]:
    """Groups of entries whose class names collide under str.casefold."""
    buckets: dict[str, list[LinkEntry]] = {}
    for e in entries:
        try:
            cls = _class_name(e)
        except Refusal:
            continue
        buckets.setdefault(cls.casefold(), []).append(e)
    out: list[tuple[LinkEntry, ...]] = []
    for folded in sorted(buckets):
        group = buckets[folded]
        distinct: list[LinkEntry] = []
        seen: set[str] = set()
        for e in sorted(group, key=lambda x: (x.identity, x.name)):
            cls = _class_name(e)
            if cls not in seen:
                seen.add(cls)
                distinct.append(e)
        if len(distinct) > 1:
            out.append(tuple(distinct))
    return tuple(out)


def _casefold_message(group: tuple[LinkEntry, ...]) -> str:
    idents = ", ".join(e.identity for e in group)
    classes = ", ".join(_class_name(e) for e in group)
    return (
        f"class names for identities {idents} differ only by case "
        f"({classes}); they share one filesystem inode"
    )


def _raise_casefold_class_collision(entries: tuple[LinkEntry, ...]) -> None:
    groups = _casefold_class_groups(entries)
    if groups:
        raise Refusal(_casefold_message(groups[0]))


def write_manifest(manifest: Manifest) -> str:
    """Canonical text. LF, no trailing spaces, entries sorted."""
    rows = [
        MAGIC,
        f"profile={manifest.profile}",
    ]
    for e in _sorted_entries(manifest.entries):
        rows.append(f"{e.identity}\t{e.name}\t{e.shard}\t{e.profile}")
    return "\n".join(rows) + "\n"


def parse_manifest(text: str) -> Manifest:
    lines = [ln for ln in text.split("\n") if ln != ""]
    if not lines or lines[0] != MAGIC:
        raise Refusal("FAIL-CLOSED: missing GHC-JVM-LINK-MANIFEST-v0 magic")
    if len(lines) < 2 or not lines[1].startswith("profile="):
        raise Refusal("FAIL-CLOSED: manifest has no profile header")
    profile = lines[1].split("=", 1)[1]
    if not DIGEST.match(profile):
        raise Refusal(f"profile digest is not 64 lowercase hex: {profile!r}")
    entries: list[LinkEntry] = []
    for ln in lines[2:]:
        if LEAKY.search(ln):
            raise Refusal(f"manifest line carries a leaky token: {ln!r}")
        parts = ln.split("\t")
        if len(parts) != 4:
            raise Refusal(f"manifest record is not identity/name/shard/profile: {ln!r}")
        ident, name, shard_text, entry_profile = parts
        if not shard_text.isdigit() or (shard_text.startswith("0") and shard_text != "0"):
            raise Refusal(f"manifest shard is not canonical: {ln!r}")
        entries.append(LinkEntry(
            identity=ident,
            name=name,
            shard=int(shard_text),
            profile=entry_profile,
        ))
    return Manifest(profile=profile, entries=tuple(entries))


def check(
    bundle_identities: tuple[str, ...],
    manifest: Manifest,
    frozen_profile: str,
) -> Result:
    """The three AC5 assertions, each both ways. Never a subset check."""
    r = Result()
    if not DIGEST.match(frozen_profile):
        r.fail("profile", f"frozen profile is not 64 lowercase hex: {frozen_profile!r}")
        return r

    if manifest.profile != frozen_profile:
        r.fail(
            "profile",
            f"manifest header profile {manifest.profile} is not the "
            f"frozen profile {frozen_profile}",
        )

    bundle_counts = Counter(bundle_identities)
    ident_counts = Counter(e.identity for e in manifest.entries)
    name_counts = Counter(e.name for e in manifest.entries)

    universe = tuple(sorted(set(bundle_counts) | set(ident_counts)))
    for ident in universe:
        b = bundle_counts[ident]
        m = ident_counts[ident]
        if b == 0 and m != 0:
            r.fail(
                "missing",
                f"identity {ident} is in the manifest and not in the bundle",
            )
        elif m == 0 and b != 0:
            r.fail(
                "missing",
                f"identity {ident} is in the bundle and not in the manifest",
            )
        elif m != 1:
            r.fail(
                "missing",
                f"identity {ident} appears {m} times in the manifest; "
                "exactly once is required",
            )
        elif b != 1:
            r.fail(
                "missing",
                f"identity {ident} appears {b} times in the bundle; "
                "exactly once is required",
            )

    for name in sorted(name_counts):
        n = name_counts[name]
        if n != 1:
            owners = tuple(e.identity for e in manifest.entries if e.name == name)
            r.fail(
                "duplicate",
                f"generated name {name} appears {n} times "
                f"(identities {', '.join(owners)})",
            )

    for group in _casefold_class_groups(tuple(manifest.entries)):
        r.fail("duplicate", _casefold_message(group))

    for e in manifest.entries:
        if e.profile != frozen_profile:
            r.fail(
                "profile",
                f"identity {e.identity} carries profile {e.profile}, "
                f"not the frozen profile {frozen_profile}",
            )
            continue
        try:
            expected = name_entity(e.identity, frozen_profile, e.shard)
        except Refusal as exc:
            r.fail("missing", f"identity {e.identity} cannot be named: {exc}")
            continue
        if e.name != expected.qualified:
            r.fail(
                "profile",
                f"identity {e.identity} was named {e.name}; under the "
                f"frozen profile the name is {expected.qualified}",
            )
            continue
        try:
            recovered = parse_qualified(e.name)
        except Refusal as exc:
            r.fail("missing", f"generated name {e.name} is not reversible: {exc}")
            continue
        if recovered.identity != e.identity:
            r.fail(
                "duplicate",
                f"generated name {e.name} recovers as {recovered.identity}, "
                f"not {e.identity}",
            )
    return r
