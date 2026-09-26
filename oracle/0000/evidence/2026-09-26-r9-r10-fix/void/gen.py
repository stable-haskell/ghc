# SPDX-License-Identifier: Apache-2.0
"""Reconstructed LR-1 void-result two-module program (review §LR-1).

The review-cited `scratchpad/lr/void/gen.py` was not present in any worktree.
This regenerates the same shape: VA.entry :: Int# -> Int# calls
VB.f :: Int# -> (# #) (type_reps:[]) then returns 42#.

Usage (from repo root, after jvm jars exist):

  python3 oracle/0000/evidence/2026-09-26-r9-r10-fix/void/gen.py
  java -cp .build/jvm/rts:.build/jvm/compiler ghcjvm.compiler.Main \\
    --jar /tmp/void-lr1.jar \\
    oracle/0000/evidence/2026-09-26-r9-r10-fix/void/VB.jstg.json \\
    oracle/0000/evidence/2026-09-26-r9-r10-fix/void/VA.jstg.json
  java -cp .build/jvm/rts:.build/jvm/compiler ghcjvm.rts.Main \\
    /tmp/void-lr1.jar VA.entry 0
"""
from __future__ import annotations

import json
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[5]
sys.path.insert(0, str(ROOT))
from jstg2.validate import validate  # noqa: E402


def canon(o):
    if isinstance(o, dict):
        return {k: canon(o[k]) for k in sorted(o)}
    if isinstance(o, list):
        return [canon(x) for x in o]
    return o


def dump(path: Path, obj) -> None:
    raw = json.dumps(canon(obj), separators=(",", ":"), ensure_ascii=False)
    path.write_text(raw, encoding="utf-8")
    validate(raw.encode("utf-8"))
    print("ok", path, "bytes", len(raw))


UNIT_CON_ID = {
    "entity": "constructor",
    "module": "GHC.Internal.Types",
    "name": "(##)",
    "ns": "d",
    "unit": "ghc-internal",
}
UNIT_CON = {
    "id": UNIT_CON_ID,
    "rep_arity": 0,
    "tag": 1,
    "tycon": {
        "entity": "tycon",
        "module": "GHC.Internal.Types",
        "name": "Unit#",
        "ns": "t",
        "unit": "ghc-internal",
    },
    "unboxed": "tuple",
}
PROFILE = {
    "jstg_abi": "jstg-2.0-draft",
    "machine_model": "jvm64",
    "profile_id": "stable-ghc-9.14",
    "source_profile": "stable-ghc-9.14",
    "word_bits": 64,
}
PRODUCER = {"frontend": "hand", "ghc": "9.14"}
VB_HASH = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"


def main() -> None:
    out = Path(__file__).resolve().parent
    vb = {
        "bindings": [
            {
                "binds": [
                    {
                        "binder": {
                            "exported": True,
                            "id": {
                                "entity": "binding",
                                "module": "VB",
                                "name": "f",
                                "ns": "v",
                                "unit": "main",
                            },
                            "reps": ["lifted"],
                        },
                        "rhs": {
                            "args": [
                                {
                                    "id": {
                                        "entity": "binding",
                                        "name": "x",
                                        "ns": "v",
                                        "ord": 0,
                                    },
                                    "reps": ["int"],
                                }
                            ],
                            "body": {
                                "arg_reps": [],
                                "args": [],
                                "con": UNIT_CON_ID,
                                "e": "con",
                            },
                            "ccs": "dont-care",
                            "free": [],
                            "kind": "closure",
                            "type_reps": [],
                            "update": "reentrant",
                        },
                    }
                ],
                "kind": "bind",
                "rec": False,
            }
        ],
        "constructors": [UNIT_CON],
        "externals": [],
        "format": "jstg",
        "interface": {"hash": VB_HASH, "imports": []},
        "module": {"name": "VB", "unit": "main"},
        "opt": "-O1",
        "opt_flags": ["Opt_ForceRecomp"],
        "producer": PRODUCER,
        "profile": PROFILE,
        "requires": [],
        "tycons": [
            {
                "constructors": [{"id": UNIT_CON_ID, "tag": 1}],
                "id": UNIT_CON["tycon"],
            }
        ],
        "version": "2.0-draft",
    }
    va = {
        "bindings": [
            {
                "binds": [
                    {
                        "binder": {
                            "exported": True,
                            "id": {
                                "entity": "binding",
                                "module": "VA",
                                "name": "entry",
                                "ns": "v",
                                "unit": "main",
                            },
                            "reps": ["lifted"],
                        },
                        "rhs": {
                            "args": [
                                {
                                    "id": {
                                        "entity": "binding",
                                        "name": "n",
                                        "ns": "v",
                                        "ord": 0,
                                    },
                                    "reps": ["int"],
                                }
                            ],
                            "body": {
                                "alt_type": {"arity": 0, "t": "multi"},
                                "alts": [
                                    {
                                        "binders": [],
                                        "con": {"c": "data", "con": UNIT_CON_ID},
                                        "rhs": {
                                            "e": "lit",
                                            "lit": {
                                                "l": "number",
                                                "type": "int",
                                                "value": "42",
                                            },
                                        },
                                    }
                                ],
                                "binder": {
                                    "id": {
                                        "entity": "binding",
                                        "name": "void",
                                        "ns": "v",
                                        "ord": 0,
                                    },
                                    "reps": [],
                                },
                                "e": "case",
                                "scrut": {
                                    "args": [
                                        {
                                            "lit": {
                                                "l": "number",
                                                "type": "int",
                                                "value": "0",
                                            }
                                        }
                                    ],
                                    "e": "app",
                                    "fun": {
                                        "entity": "binding",
                                        "module": "VB",
                                        "name": "f",
                                        "ns": "v",
                                        "unit": "main",
                                    },
                                },
                            },
                            "ccs": "dont-care",
                            "free": [],
                            "kind": "closure",
                            "type_reps": ["int"],
                            "update": "reentrant",
                        },
                    }
                ],
                "kind": "bind",
                "rec": False,
            }
        ],
        "constructors": [UNIT_CON],
        "externals": [
            {
                "arity": 1,
                "details": "other",
                "id": {
                    "entity": "binding",
                    "module": "VB",
                    "name": "f",
                    "ns": "v",
                    "unit": "main",
                },
                "lf": "function",
                "reps": ["int"],
            }
        ],
        "format": "jstg",
        "interface": {
            "hash": "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa",
            "imports": [{"hash": VB_HASH, "module": "VB"}],
        },
        "module": {"name": "VA", "unit": "main"},
        "opt": "-O1",
        "opt_flags": ["Opt_ForceRecomp"],
        "producer": PRODUCER,
        "profile": PROFILE,
        "requires": [],
        "tycons": [
            {
                "constructors": [{"id": UNIT_CON_ID, "tag": 1}],
                "id": UNIT_CON["tycon"],
            }
        ],
        "version": "2.0-draft",
    }
    dump(out / "VB.jstg.json", vb)
    dump(out / "VA.jstg.json", va)


if __name__ == "__main__":
    main()
