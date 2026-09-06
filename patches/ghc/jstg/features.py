#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0003 AC8: version and feature admission policy.

Unknown OPTIONAL fields are carried and named. Unknown REQUIRED features are
REJECTED. The default for anything unrecognised is rejection, because the
alternative — assuming an unknown header is harmless — is exactly how an
unsupported form gets accepted, which Goal 0002 paid for repeatedly.

The policy is a RULE, not a denylist of names. A denylist failed three times
in Goal 0002's classifier (`FORBIDDEN` prefixes, `BINDER_META` keys,
`NOT_SIGNATURE`) and was replaced by an allowlist each time. So: a header is
admitted if it is a KNOWN key, or is explicitly marked optional by the
`x-` prefix. Everything else is refused and named.
"""
from __future__ import annotations

from dataclasses import dataclass, replace

import canonical

#: The magic this policy admits. A bundle that does not start with it is not
#: this format and is not guessed at.
MAGIC = "GHC-JVM-ADAPTER-BUNDLE-v0"

#: Header keys with defined meaning. Everything not here and not `x-`
#: prefixed is refused: see the module docstring on denylists.
KNOWN_HEADERS = frozenset({"kind", "not", "scheme", "unit", "modules"})

#: Keys whose VALUE names features the reader must understand. An
#: unrecognised entry here is a hard refusal, per AC8.
REQUIRE_KEYS = frozenset({"requires"})

#: Features this reader implements. Empty: v1 defines none yet, and an empty
#: set makes every `requires` value a refusal — the fail-closed default,
#: rather than a permissive one that would need tightening later.
SUPPORTED_FEATURES: frozenset[str] = frozenset()

#: Prefix marking a field as optional-and-ignorable by policy.
OPTIONAL_PREFIX = "x-"


@dataclass(frozen=True)
class Verdict:
    status: str                      # ACCEPT | REJECT
    reason: str
    unknown_optional: tuple[str, ...] = ()


def check(b: canonical.Bundle) -> Verdict:
    """Admit or refuse a bundle on version and feature grounds alone.

    This is not a semantic validator; it decides only whether the reader is
    entitled to interpret the bundle at all.
    """
    if b.magic != MAGIC:
        return Verdict("REJECT",
                       f"R1.2: magic is {b.magic!r}, expected {MAGIC!r}; "
                       "this is not a bundle this reader understands")

    unknown_optional: list[str] = []
    for key, value in b.headers:
        if key in REQUIRE_KEYS:
            named = [f.strip() for f in value.split(",") if f.strip()]
            # AC10 round 10, M1. An empty generator here made `requires=`,
            # `requires=,,,` and `requires= ` ACCEPT at rc 0: the loop body
            # never ran and the `continue` below then skipped the
            # KNOWN_HEADERS and `x-` checks that would have refused the key.
            # R2.6 refuses ANY requires value, and a value naming no feature
            # is still a value.
            if not named:
                return Verdict(
                    "REJECT",
                    f"R2.6: header {key!r} names no feature; a {key!r} header that "
                    "declares nothing is refused rather than ignored, because "
                    "v1 implements no feature and cannot honour a declaration "
                    "it cannot read")
            for feat in named:
                if feat not in SUPPORTED_FEATURES:
                    return Verdict(
                        "REJECT",
                        f"R2.6: header {key!r} names required feature {feat!r}, "
                        "which this reader does not implement; an unknown "
                        "required feature is refused rather than ignored")
            continue
        if key in KNOWN_HEADERS:
            continue
        if key.startswith(OPTIONAL_PREFIX):
            unknown_optional.append(key)
            continue
        return Verdict(
            "REJECT",
            f"R2.4: header {key!r} is not a known key and is not marked optional "
            f"with the {OPTIONAL_PREFIX!r} prefix; an unrecognised header is "
            "refused rather than assumed harmless")

    return Verdict("ACCEPT",
                   f"magic and {len(b.headers)} headers admitted; "
                   f"{len(unknown_optional)} unknown optional field(s) carried",
                   tuple(unknown_optional))


def with_header(b: canonical.Bundle, key: str, value: str) -> canonical.Bundle:
    """Add a header. For tests; the policy itself never mutates a bundle."""
    return replace(b, headers=b.headers + ((key, value),))
