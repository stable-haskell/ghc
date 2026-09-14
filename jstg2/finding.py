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
    """Order rules by section, then number: V2.5 before V10.1."""
    section, number = rule[1:].split(".")
    return int(section), int(number)
