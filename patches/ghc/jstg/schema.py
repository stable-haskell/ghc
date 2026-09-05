#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Generate schemas/jstg-v1.schema.json from the live policy modules.

AC9 forbids a handwritten second description of the format. This module
projects features.py constants and the record kinds documented in
canonical.py into JSON Schema + a feature registry. It does not parse a
bundle and it does not define a document dataclass.
"""
from __future__ import annotations

import json
import re
from pathlib import Path

import features

HERE = Path(__file__).resolve().parent
REPO = HERE.parents[2]
SCHEMA_PATH = REPO / "schemas" / "jstg-v1.schema.json"

#: Grammar lines in canonical.py's module docstring name the v1 record kinds.
_KIND_LINE = re.compile(
    r"^[ \t]+(stg|export|ref|status)[ \t]+<",
    re.M,
)


def record_kinds(canonical_src: str | None = None) -> list[str]:
    """Record kinds as they appear in canonical.py, first-seen order."""
    src = canonical_src
    if src is None:
        src = (HERE / "canonical.py").read_text(encoding="utf-8")
    out: list[str] = []
    for kind in _KIND_LINE.findall(src):
        if kind not in out:
            out.append(kind)
    if not out:
        raise ValueError("FAIL-CLOSED: no record kinds found in canonical.py")
    return out


def document() -> dict:
    """JSON-serialisable schema + registry, sourced from features.py."""
    kinds = record_kinds()
    registry = {
        "magic": features.MAGIC,
        "knownHeaders": sorted(features.KNOWN_HEADERS),
        "optionalPrefix": features.OPTIONAL_PREFIX,
        "recordKinds": kinds,
        "requireKeys": sorted(features.REQUIRE_KEYS),
        "supportedFeatures": sorted(features.SUPPORTED_FEATURES),
    }
    return {
        "$id": "jstg-v1.schema.json",
        "$schema": "https://json-schema.org/draft/2020-12/schema",
        "description": (
            "Generated from patches/ghc/jstg/features.py and "
            "patches/ghc/jstg/canonical.py. Do not edit by hand; "
            "run schema.py."
        ),
        "featureRegistry": registry,
        "properties": {
            "headers": {
                "items": {
                    "items": {"type": "string"},
                    "minItems": 2,
                    "prefixItems": [
                        {"type": "string"},
                        {"type": "string"},
                    ],
                    "type": "array",
                },
                "type": "array",
            },
            "magic": {"const": features.MAGIC, "type": "string"},
            "records": {
                "items": {
                    "minItems": 2,
                    "prefixItems": [
                        {"type": "string"},
                        {"items": {"type": "string"}, "type": "array"},
                    ],
                    "type": "array",
                },
                "type": "array",
            },
        },
        "required": ["magic", "headers", "records"],
        "title": "JSTG v1 adapter bundle",
        "type": "object",
    }


def generate() -> str:
    """Canonical JSON text (sorted keys, trailing newline)."""
    return json.dumps(document(), indent=2, sort_keys=True) + "\n"


def write_schema(path: Path | None = None) -> Path:
    dest = path if path is not None else SCHEMA_PATH
    dest.parent.mkdir(parents=True, exist_ok=True)
    dest.write_text(generate(), encoding="utf-8")
    return dest


if __name__ == "__main__":
    written = write_schema()
    raise SystemExit(0 if written.is_file() else 2)
