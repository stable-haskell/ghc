#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Derive a PruneCore decide-model (MODEL.json) from an assembled program JAR.

Metadata-only extractor: observes ZIP entry names/sizes/CRCs/compression
with stdlib ``zipfile`` only, and extracts binding/static-def metadata
records (canonical identities, ref edges, roots) from the jar's real
``entry.json`` and ``.link.json`` manifests using the committed oracle's
own canonical-identity helpers (mechanical extraction; the closure itself
is computed by the ``PruneCoreCheck --decide`` binary under test).

What this script is NOT: it performs no payload DCE (every ZIP payload is
recorded verbatim as a ``payload`` row), makes no class-byte claims
(payload rows carry only name/size/crc metadata, never content), and uses
no hand-rolled ZIP parsing and no hashing/crypto of any kind.

The program JAR is opt-in: ``--program PATH`` or the ``PRUNE_REAL_JAR``
environment variable. When no JAR is supplied or the path is absent, the
script LOUDLY SKIPS (exit 0 with a SKIP notice) instead of failing.

Long canonical qualified IDs are relabelled to compact ``m<N>`` names 1:1
(the decide binary treats names opaquely). Output is deterministic bytes:
``json.dumps(model, sort_keys=True, indent=2)`` plus a trailing newline.
"""
from __future__ import annotations

import argparse
import importlib.util
import json
import os
import sys
import zipfile
from pathlib import Path
from typing import Any

SCRIPT_DIR = Path(__file__).resolve().parent
ORACLE_PATH = SCRIPT_DIR / "prune_executable_metadata.py"
JAR_ENV_VAR = "PRUNE_REAL_JAR"


def _load_oracle() -> Any:
    spec = importlib.util.spec_from_file_location(
        "prune_executable_metadata_derive", ORACLE_PATH
    )
    if spec is None or spec.loader is None:
        raise RuntimeError(f"cannot load oracle helper at {ORACLE_PATH}")
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


def derive_model(
    program: Path, dest: Path
) -> tuple[dict[str, Any], dict[str, str]]:
    """Build the decide-model document plus compact-to-canonical map."""
    pruner = _load_oracle()
    snapshot = program.read_bytes()
    (infos, contents, manifests, bindings, root_key, by_path,
     _constructors, entry_doc, _comment) = pruner._read_program(snapshot)

    compact: dict[str, str] = {}

    def cid(key: str) -> str:
        if key not in compact:
            compact[key] = f"m{len(compact) + 1}"
        return compact[key]

    # Deterministic labelling: sorted roots first, then bindings in
    # manifest/file order, then static-def keys in file order. (Label
    # order must not depend on set iteration, which varies by hash seed.)
    roots = pruner._roots(root_key, entry_doc, bindings)
    for key in sorted(roots):
        cid(key)
    for key in bindings:
        cid(key)

    link_names = [n for n in contents if n.endswith(".link.json")]
    refs: list[list[Any]] = []
    # Binding identity keys in manifest/file order, recorded once and
    # reused by the entry-inventory pass below (no second _identity_key
    # sweep over the same bindings).
    binding_keys: list[str] = []
    for name in link_names:
        doc = manifests[by_path[name]]
        for binding in doc["bindings"]:
            key = pruner._identity_key(binding.get("id"), name)
            binding_keys.append(key)
            refs_value = binding.get("refs")
            if isinstance(refs_value, list):
                deps = [
                    pruner._identity_key(ref, name)
                    for ref in refs_value
                    if isinstance(ref, dict) and ref.get("entity") == "binding"
                ]
                refs.append([cid(key), [cid(dep) for dep in deps]])
            elif binding.get("kind") == "addr":
                # Oracle keeps addr bindings without refs and traverses
                # nothing; an empty row reproduces exactly that.
                refs.append([cid(key), []])
            # Otherwise the row is omitted: a reachable name with no
            # refs array is a refusal on both sides.

    statics: list[list[Any]] = []
    static_keys: list[str] = []
    unkeyable = 0
    for name in link_names:
        doc = manifests[by_path[name]]
        rows = doc.get("static_defs")
        if not isinstance(rows, list):
            continue
        for definition in rows:
            try:
                key = pruner._identity_key(definition.get("id"), name)
            except Exception:
                # Unkeyable rows are kept verbatim by the oracle and
                # owned by the production Linker; they never enter
                # this model (counted, not silently dropped).
                unkeyable += 1
                continue
            cid(key)
            static_keys.append(key)
            deps: list[str] = []
            args = definition.get("args")
            if isinstance(args, list):
                for arg in args:
                    if (
                        isinstance(arg, dict)
                        and isinstance(arg.get("static"), dict)
                        and arg["static"].get("entity") == "binding"
                        and arg.get("kind") != "constructor"
                    ):
                        try:
                            deps.append(cid(pruner._identity_key(arg["static"], name)))
                        except Exception:
                            pass
            statics.append([cid(key), deps])

    archive = zipfile.ZipFile(program, "r")
    entries: list[dict[str, Any]] = []
    with archive:
        for info in archive.infolist():
            if info.is_dir():
                continue
            entries.append(
                {
                    "name": info.filename,
                    "kind": "payload",
                    "size": info.file_size,
                    "crc": info.CRC,
                    "compressed": info.compress_type != zipfile.ZIP_STORED,
                    "crcOk": True,
                }
            )
    seen: set[str] = set()
    for key in binding_keys:
        if key in seen:
            continue
        seen.add(key)
        entries.append(
            {
                "name": cid(key),
                "kind": "binding",
                "size": 0,
                "crc": 0,
                "compressed": False,
                "crcOk": True,
            }
        )
    for key in static_keys:
        entries.append(
            {
                "name": cid(key),
                "kind": "static",
                "size": 0,
                "crc": 0,
                "compressed": False,
                "crcOk": True,
            }
        )

    _ = infos  # Entry order/bytes observed via the archive pass above.
    model = {
        "source": str(program),
        "dest": str(dest),
        "aliases": [],
        "roots": sorted(cid(key) for key in roots),
        "refs": refs,
        "statics": statics,
        "entries": entries,
        "unkeyable_static_defs": unkeyable,
    }
    return model, {v: k for k, v in compact.items()}


def render_model(model: dict[str, Any]) -> bytes:
    """Deterministic MODEL.json bytes."""
    return (json.dumps(model, sort_keys=True, indent=2) + "\n").encode("utf-8")


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--program", type=Path, default=None,
                        help=f"program JAR (default: ${JAR_ENV_VAR})")
    parser.add_argument("--out", type=Path, required=True,
                        help="where to write MODEL.json")
    parser.add_argument("--dest", type=Path, default=None,
                        help="destination recorded in the model "
                             "(default: <program>.pruned.jar)")
    args = parser.parse_args(argv)

    program = args.program
    if program is None:
        env_path = os.environ.get(JAR_ENV_VAR)
        program = Path(env_path) if env_path else None
    if program is None or not program.is_file():
        print(
            f"derive-prune-model: SKIP (opt-in): no program JAR "
            f"(pass --program or set ${JAR_ENV_VAR}; "
            f"integrator runs the real leg at intake)",
            flush=True,
        )
        return 0

    dest = args.dest
    if dest is None:
        dest = program.with_name(program.name + ".pruned.jar")
    try:
        model, _ = derive_model(program, dest)
    except Exception as exc:  # Oracle refusal or unreadable JAR: loud, nonzero.
        print(f"derive-prune-model: refused: {exc}", file=sys.stderr, flush=True)
        return 1
    args.out.parent.mkdir(parents=True, exist_ok=True)
    args.out.write_bytes(render_model(model))
    print(json.dumps({
        "model": str(args.out.resolve()),
        "entries": len(model["entries"]),
        "roots": len(model["roots"]),
        "unkeyable_static_defs": model["unkeyable_static_defs"],
    }, sort_keys=True), flush=True)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
