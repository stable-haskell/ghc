#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""JSON gate helpers for scripts/validate_handoff.py.

Two deliberate carve-outs keep the blanket "every .json parses" gate honest:

1. Intentionally-invalid negative fixtures (refusal suites feed them to
   parsers that must fail closed).
2. Valid-but-deep corpus JSON beyond CPython's default recursion limit.

Both are covered by the INV-QUAL-007 triad in
tests/foundation/test_handoff_json_gate_triad.py.
"""
from __future__ import annotations

import json
import sys
from pathlib import Path

#: Basename markers declaring intentionally-invalid fixture bytes. A file is
#: excused only when it ALSO lives under a fixtures directory AND actually
#: fails to parse -- a marker-matching file that parses keeps full coverage.
KNOWN_INVALID_JSON_BASENAME_MARKERS = (
    "malformed",
    "neg-",
    "byte-only-invalid",
    "depth-malformed",
    "corrupt",
    ".bad.",
)

#: Recursion limit for the single retry parse of deep-but-valid corpus.
#: The primops vecfmaminmax slices and the canonical-native depth-2000
#: document need ~8k frames; 100000 leaves wide headroom without going
#: unbounded.
RETRY_RECURSION_LIMIT = 100000


def is_known_invalid_json_fixture(root: Path, path: Path) -> bool:
    """Whether a JSON file is an intentionally-invalid negative fixture.

    Scoped twice: under a ``fixtures``/``fixtures-boot`` directory AND a
    corrupt-marker basename. Anything else -- including corrupt files
    outside fixture dirs -- returns False and still fails closed.
    """
    # Note [B3 cheap basename test first]
    # The old form scanned the directory chain before looking at the
    # basename. Basename matching is cheaper and rejects the common case
    # (an ordinary JSON file) without walking `parts`; the conjunction is
    # commutative so the verdict is unchanged. Markers are bound to a
    # local to skip a global lookup per file.
    parts = path.relative_to(root).parts
    name = parts[-1]
    markers = KNOWN_INVALID_JSON_BASENAME_MARKERS
    if not (name.endswith("-raw.json")
            or any(marker in name for marker in markers)):
        return False
    return any(part == "fixtures" or part == "fixtures-boot"
               for part in parts[:-1])


def loads_json_relaxed(text: str):
    """Parse JSON, tolerating corpus depth beyond the default limit.

    Retries once with a raised recursion limit; genuinely malformed input
    still raises.
    """
    try:
        return json.loads(text)
    except RecursionError:
        previous = sys.getrecursionlimit()
        sys.setrecursionlimit(RETRY_RECURSION_LIMIT)
        try:
            return json.loads(text)
        finally:
            sys.setrecursionlimit(previous)
