#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""AC1: the kernel consumes only validated JSTG.

``lowering.lower`` takes a Binding and trusts the docstring that it is
already admitted. That is not a check. This module is the check: a
bundle is parsed, ``features.check`` admits the magic and the feature
set, ``validate.validate`` admits the semantics, and only then may
lowering run.

The kernel entry is ``lower_bundle``. It calls ``lower`` only after
``admit`` has returned. An unadmitted bundle cannot reach lowering
through this path.

Authorities (read, not copied): ``patches/ghc/jstg/features.py``
(R1.2, R2.6, R2.4) and ``validate.py`` (every other rule). Feature
mismatch is fail-closed because ``SUPPORTED_FEATURES`` is empty.

Uncovered (GOAL-0004-FREEZE.md §2):

* A hand-built ``Binding`` passed straight to ``lowering.lower``.
  That object is not a bundle; AC1 is about bundles. Closing that
  bypass needs a change in ``backend/lowering/``, which this slice
  may not edit.
* Parsing STG dumps. A v1 document carries digests, not forms.
* Reimplementing admission or validation — we call the authorities.
* Emission, loading, verification of classfiles.
* A hand-built Binding whose identity *is* an export, but whose body
  is not the bundle's STG — AC1 checks identity membership, not body
  equality.
"""
from __future__ import annotations

import sys
from dataclasses import dataclass, field
from pathlib import Path

from lowering.ir import Binding, Block
from lowering.lower import lower

_JSTG = Path(__file__).resolve().parents[2] / "patches" / "ghc" / "jstg"
if str(_JSTG) not in sys.path:
    sys.path.insert(0, str(_JSTG))

import canonical  # noqa: E402
import features  # noqa: E402
import validate  # noqa: E402


class Refusal(ValueError):
    """A bundle this kernel declines. Not a crash, not a skip."""

    def __init__(self, reason: str, rule: str = "") -> None:
        super().__init__(reason)
        self.reason = reason
        self.rule = rule


# Identity token minted only by admit(). lower_admitted checks `is`.
_SEAL = object()


@dataclass(frozen=True)
class Admitted:
    """A bundle that passed features.check and validate.validate.

    Constructed only by ``admit``. ``lower_admitted`` refuses a token
    whose seal was not minted there — a public dataclass is not a check.
    """

    bundle: canonical.Bundle
    _seal: object = field(default=None, repr=False, compare=False)


def _rule_from_features(reason: str) -> str:
    for tag in ("R1.2", "R2.6", "R2.4"):
        if reason.startswith(tag) or f"{tag}:" in reason:
            return tag
    return ""


def admit(text: str) -> Admitted:
    """Refuse an unvalidated or feature-mismatched bundle. Typed."""
    try:
        bundle = canonical.parse(text)
    except canonical.Refusal as exc:
        raise Refusal(str(exc), rule="R1.2") from exc
    verdict = features.check(bundle)
    if verdict.status != "ACCEPT":
        raise Refusal(verdict.reason, rule=_rule_from_features(verdict.reason))
    result = validate.validate(bundle)
    if result.errors:
        err = result.errors[0]
        raise Refusal(err.message, rule=err.rule)
    return Admitted(bundle=bundle, _seal=(_SEAL, id(bundle)))


def _export_identities(admitted: Admitted) -> frozenset[str]:
    return frozenset(
        fields[0]
        for kind, fields in admitted.bundle.records
        if kind == "export" and fields
    )


def _refuse_status(admitted: Admitted, identity: str) -> str | None:
    """Status record for this identity's module, or None if ACCEPT/absent."""
    module = identity.split(".", 1)[0]
    for kind, fields in admitted.bundle.records:
        if kind != "status" or len(fields) < 2:
            continue
        if fields[0] == module and fields[1] == "REFUSE":
            extra = " ".join(fields[2:])
            return (
                f"identity {identity} is not admitted for lowering; "
                f"status {module} REFUSE" + (f" {extra}" if extra else "")
            )
    return None


def lower_admitted(
    admitted: Admitted,
    binding: Binding,
    profile: str,
    shard: int = 0,
) -> Block:
    """Lower only after admission. A non-Admitted token is refused."""
    if type(admitted) is not Admitted:
        raise Refusal(
            "lowering requires an admitted bundle; a docstring is not a check",
            rule="AC1",
        )
    if admitted._seal != (_SEAL, id(admitted.bundle)):
        raise Refusal(
            "forged Admitted token; only admit() may construct one",
            rule="AC1",
        )
    refused = _refuse_status(admitted, binding.identity)
    if refused is not None:
        raise Refusal(refused, rule="AC1")
    exports = _export_identities(admitted)
    if binding.identity not in exports:
        raise Refusal(
            f"identity {binding.identity} is not an export of the admitted bundle",
            rule="AC1",
        )
    return lower(binding, profile, shard)


def lower_bundle(
    text: str,
    binding: Binding,
    profile: str,
    shard: int = 0,
) -> Block:
    """Kernel entry: admit, then lower. Unadmitted text never reaches lower()."""
    return lower_admitted(admit(text), binding, profile, shard)
