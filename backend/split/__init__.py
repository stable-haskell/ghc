# SPDX-License-Identifier: Apache-2.0
"""Deterministic split/shard planning over JVM IR. No bytecode library."""
from .plan import (  # noqa: F401
    METHOD_CODE_MAX,
    POOL_MAX,
    SPLIT_BLOCK_MAX,
    Plan,
    Refusal,
    Shard,
    check_plan,
    estimate_block,
    plan_block,
    plan_text,
)
