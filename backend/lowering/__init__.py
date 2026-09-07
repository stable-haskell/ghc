# SPDX-License-Identifier: Apache-2.0
"""Goal 0004 step 3: strict primitive/local/control lowering to JVM IR."""
from __future__ import annotations

from lowering.ir import (
    ADMITTED_FORMS,
    ALLOW_FOREIGN,
    DENIED_FORMS,
    App,
    Binding,
    Block,
    Case,
    Join,
    JoinBinder,
    Jump,
    Lit,
    OpApply,
    OpCase,
    OpJump,
    OpLit,
    OpReturn,
    OpUnbox,
    Refusal,
    Ret,
    SlotRef,
    Unbox,
)
from lowering.lower import check_slots_not_arity, lower

__all__ = (
    "ADMITTED_FORMS",
    "ALLOW_FOREIGN",
    "DENIED_FORMS",
    "App",
    "Binding",
    "Block",
    "Case",
    "Join",
    "JoinBinder",
    "Jump",
    "Lit",
    "OpApply",
    "OpCase",
    "OpJump",
    "OpLit",
    "OpReturn",
    "OpUnbox",
    "Refusal",
    "Ret",
    "SlotRef",
    "Unbox",
    "check_slots_not_arity",
    "lower",
)
