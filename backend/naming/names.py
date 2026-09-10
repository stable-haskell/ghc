#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Deterministic JVM names from a JSTG identity plus a frozen profile.

Goal 0004 step 2 / AC2 / AC5. The mapping is a pure function of
``scheme=module.occ`` (R2.3) and a 64-hex profile digest. Nothing else
is an input: not dict/set order, not filesystem order, not a path,
hostname, pid, user, or timestamp.

Total, injective, reversible. A collision is a bug in this encoding, not
a runtime condition: there is no hash-on-collision fallback.

The concrete encoding is an implementation choice the freeze left open,
then pinned by the link manifest. It is:

    class  = ghcjvm.p{profile}.{module}
    member = {escape(occ)}$s{shard}
    name   = class.member

``$`` in an occurrence becomes ``$d`` and ``'`` becomes ``$p``, in that
order, so the encoding is injective on the R2.3 alphabet. ``$s`` is
reserved as the shard delimiter and is never produced by escape.

Uncovered (GOAL-0004-FREEZE.md §2), stated when the instrument lands:

* JVM / classfile *length* limits on names; this mapping does not
  truncate, because truncation would break injectivity.
* Occurrences outside R2.3's alphabet; those are not admitted identities.
* Emission order *within* a class (AC2 constrains outcome, not order).
* How the profile digest is constructed (Goal 0000's pin surface).
* Classfile bytes; this module names entities, it does not emit them.
"""
from __future__ import annotations

import re
from dataclasses import dataclass

#: R2.3 / validate.IDENTITY. Copied, not imported: this kernel must not
#: grow a second path into the JSTG reader, and the grammar is one line.
IDENTITY = re.compile(r"^[A-Za-z][A-Za-z0-9]*\.[A-Za-z$][A-Za-z0-9_'$]*$")

#: Same shape as R3.1's digest and Goal 0000's pin surface. Construction
#: of the digest is out of scope; we only demand this form.
DIGEST = re.compile(r"^[0-9a-f]{64}$")

#: Shard index as written by name_entity. Unicode Nd digits are not canonical.
_ASCII_SHARD = re.compile(r"^(0|[1-9][0-9]*)$")

PACKAGE = "ghcjvm"

#: R3.5 / LEAKY's six arms. A generated name is the same surface one
#: layer down from a bundle field. Checked so a future encoding change
#: cannot reintroduce a path, a pid, a hostname, or a timestamp.
LEAKY = re.compile(
    r"/|\\|\bpid[=:]|\bpid\s+\d|\bhostname=|"
    r"\d{4}-\d{2}-\d{2}T\d{2}:"
)


class Refusal(ValueError):
    """An identity or digest this mapper declines. Not a crash."""


@dataclass(frozen=True)
class EntityName:
    """One emitted JVM class+member, recoverable to its JSTG identity."""

    identity: str
    profile: str
    shard: int
    class_name: str
    member_name: str

    @property
    def qualified(self) -> str:
        return f"{self.class_name}.{self.member_name}"


def split_identity(identity: str) -> tuple[str, str]:
    """Module and occ. Refuses anything R2.3 does not admit."""
    if not IDENTITY.match(identity):
        raise Refusal(
            f"not an admitted JSTG identity (scheme=module.occ): {identity!r}"
        )
    module, occ = identity.split(".", 1)
    return module, occ


def _require_profile(profile: str) -> str:
    if not DIGEST.match(profile):
        raise Refusal(
            f"profile digest is not 64 lowercase hex: {profile!r}"
        )
    return profile


def _require_shard(shard: int) -> int:
    if type(shard) is not int or shard < 0:
        raise Refusal(f"shard index is not a non-negative int: {shard!r}")
    return shard


def escape_occ(occ: str) -> str:
    """Injective over the R2.3 occurrence alphabet. ``$`` first."""
    return occ.replace("$", "$d").replace("'", "$p")


def unescape_occ(encoded: str) -> str:
    """Inverse of ``escape_occ``. Unknown ``$`` escapes refuse."""
    out: list[str] = []
    i = 0
    n = len(encoded)
    while i < n:
        ch = encoded[i]
        if ch != "$":
            out.append(ch)
            i += 1
            continue
        if i + 1 >= n:
            raise Refusal(f"truncated escape in {encoded!r}")
        code = encoded[i + 1]
        if code == "d":
            out.append("$")
        elif code == "p":
            out.append("'")
        else:
            raise Refusal(f"unknown escape ${code} in {encoded!r}")
        i += 2
    return "".join(out)


def name_entity(identity: str, profile: str, shard: int = 0) -> EntityName:
    """The mapping. Total on admitted identities; no collision fallback."""
    module, occ = split_identity(identity)
    profile = _require_profile(profile)
    shard = _require_shard(shard)
    class_name = f"{PACKAGE}.p{profile}.{module}"
    member_name = f"{escape_occ(occ)}$s{shard}"
    named = EntityName(
        identity=identity,
        profile=profile,
        shard=shard,
        class_name=class_name,
        member_name=member_name,
    )
    if LEAKY.search(named.qualified):
        raise Refusal(
            f"generated name carries a leaky token: {named.qualified!r}"
        )
    return named


def parse_qualified(name: str) -> EntityName:
    """Recover identity, profile and shard from a generated name."""
    if LEAKY.search(name):
        raise Refusal(f"generated name carries a leaky token: {name!r}")
    parts = name.split(".")
    if len(parts) != 4 or parts[0] != PACKAGE:
        raise Refusal(f"not a ghcjvm generated name: {name!r}")
    pkg, module, member = parts[1], parts[2], parts[3]
    if not pkg.startswith("p") or not DIGEST.match(pkg[1:]):
        raise Refusal(f"name does not carry a profile digest: {name!r}")
    profile = pkg[1:]
    marker = "$s"
    at = member.rfind(marker)
    if at < 0:
        raise Refusal(f"name does not carry a shard index: {name!r}")
    encoded_occ, shard_text = member[:at], member[at + len(marker):]
    # "0" is allowed; leading zeros ("00", "01") are not, so the shard
    # encoding is unique and reversible. ASCII digits only: str.isdigit()
    # accepts Arabic-Indic / fullwidth zeros as shard 0 (R17).
    if not _ASCII_SHARD.fullmatch(shard_text):
        raise Refusal(f"name carries a non-canonical shard: {name!r}")
    shard = int(shard_text)
    occ = unescape_occ(encoded_occ)
    identity = f"{module}.{occ}"
    # Re-admit through the same gate the encoder uses, so a name that
    # decoded to a non-identity cannot be reversed silently.
    split_identity(identity)
    return EntityName(
        identity=identity,
        profile=profile,
        shard=shard,
        class_name=f"{PACKAGE}.p{profile}.{module}",
        member_name=member,
    )
