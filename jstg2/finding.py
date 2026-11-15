# SPDX-License-Identifier: Apache-2.0
"""A validator finding: the rule broken, where, and why."""

from dataclasses import dataclass


@dataclass(frozen=True)
class Finding:
    rule: str  # "V3.4"
    path: str  # JSON pointer as a URI fragment: "#", "#/bindings/3/binds/0"
    message: str

    def __str__(self):
        return f"{self.rule}: {self.path}: {self.message}"


def rule_key(rule):
    """Order rules by section, then number: V2.5 before V10.1.

    Revision 4 (W22A): the V-opt rule (2.3-draft optimization facts,
    mirroring Reader.java) is not section-numbered; it sorts after the
    numbered V1-V9 sections."""
    section, dot, number = rule[1:].partition(".")
    if dot and section.isdigit() and number.isdigit():
        return int(section), int(number)
    return 10, 0
