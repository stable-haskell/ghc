#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Check actual ManagedSpan module exports, not the pure-list fixture models.

The qualification owner must produce three fresh documents with the bound frontend under the existing
sandbox/resource/cleanup driver. This checker starts no process, has no cache
defaults, and does not establish freshness or compiler/source provenance.

Select a route BEFORE reading documents; it must match the bound producer.
For each LEVEL in O0/O1/O2, the ordinary qualified producer argv is:
  FRONTEND --jstg-out ABS_RUN/LEVEL -LEVEL -no-link
    -outputdir ABS_RUN/LEVEL/ghc -hide-all-packages -package base ABS_SOURCE
Use an owned source copy and owned HOME/TMPDIR; this route does not redirect
outputs for you. Bind its explicit output flags and writable roots. No dump,
keep-intermediate or other extra flags are implied by this example.

The separately identified conservative route, only with a producer bound for it:
  FRONTEND --jstg-out ABS_RUN/LEVEL --jstg-only -LEVEL -no-link
    -hide-all-packages -package base ABS_SOURCE
Do not add --make: frontend/app/Main.hs already loads all targets. No main-is
or link is needed for this exported library module. The jstg-only route still
runs native assembler/interface stages; its qualified implementation redirects
artifacts to owned scratch. Support cannot be inferred for another binary.

Then, with the expected home-unit id bound before reading the outputs:
  python3 -B check_export_shapes.py --route ordinary --unit main
    --o0 ABS_RUN/O0/GHC.JVM.Internal.ManagedSpan.jstg.json
    --o1 ABS_RUN/O1/GHC.JVM.Internal.ManagedSpan.jstg.json
    --o2 ABS_RUN/O2/GHC.JVM.Internal.ManagedSpan.jstg.json

Use --route conservative-jstg-only for that separately bound route. Neither
selector upgrades or qualifies a producer. Both require the fixed native profile.
This proves only the four
source-defined foreign-call shapes, including reachability from their exported
wrappers, under that header. It admits no hosted profile, JVM implementation,
native ABI equivalence, managed-object lifetime, or executed span roundtrip.
Goal31 defines the lanes; Export.hs defines binder ids/reps and foreign nodes.
Empty reps mean the zero-width State# lane, as in existing Admission checks.
Exit 0: all three shapes match; 1: known contract mismatch; 2: unsupported
structure/input. Unknown shapes never become passes or expected failures.
"""

import argparse
import hashlib
import json
import sys
from pathlib import Path

MODULE = "GHC.JVM.Internal.ManagedSpan"
PROFILE = {"profile_id": "stable-ghc-9.14", "source_profile": "stable-ghc-9.14",
           "jstg_abi": "jstg-2.2-draft", "machine_model": "jvm64", "word_bits": 64}
PRODUCERS = {
    "ordinary": {"ghc": "9.14", "frontend": "ghc-jvm-frontend 0.1"},
    "conservative-jstg-only": {"ghc": "9.14", "frontend": "ghc-jvm-frontend 0.1 (conservative-jstg-only)"},
}
FEATURES = frozenset({"bignat", "ffi", "prim-call", "profiling", "rubbish", "ticks", "vec"})
# Independently fixed Goal31 signatures. Final argument is the IO state token;
# foreign result_reps contains the value lane, without a runtime state value.
CALLS = {
    "cRealm": ("ghcjvm_s0_realm_v1", ("void",), ("word",)),
    "cCapture": ("ghcjvm_s0_capture_v1", ("unlifted", "int", "int", "void"), ("word",)),
    "cWriteback": ("ghcjvm_s0_writeback_v1", ("word", "word", "unlifted", "int", "int", "void"), ("int",)),
    "cRelease": ("ghcjvm_s0_release_v1", ("word", "word", "void"), ("int",)),
}
MAX_BYTES = 8 * 1024 * 1024
MAX_NODES = 200000


class Unsupported(ValueError):
    pass


class Mismatch(ValueError):
    pass


def require(holds, reason):
    if not holds:
        raise Mismatch(reason)


def check_producer(value, route):
    require(route in PRODUCERS, "unknown producer route")
    require(value == PRODUCERS[route], "pinned producer/version or route mismatch")


def object_without_duplicates(pairs):
    result = {}
    for key, value in pairs:
        if key in result:
            raise Unsupported(f"duplicate JSON key {key!r}")
        result[key] = value
    return result


def reject_constant(token):
    raise Unsupported(f"non-JSON numeric constant {token!r}")


def objects(value):
    pending = [value]
    count = 0
    while pending:
        current = pending.pop()
        count += 1
        if count > MAX_NODES:
            raise Unsupported("document traversal exceeds node bound")
        if isinstance(current, dict):
            yield current
            pending.extend(current.values())
        elif isinstance(current, list):
            pending.extend(current)


def identity(value):
    if not isinstance(value, dict) or value.get("entity") != "binding":
        raise Unsupported("foreign argument/reference has no binding identity")
    if not isinstance(value.get("name"), str):
        raise Unsupported("binding identity has no string name")
    # Export.nsFields represents term record selectors as ns:f with the
    # parent type name. Keep that parent in the canonical key. Type/data
    # identities are not term graph nodes and must not pass this reader.
    namespace = value.get("ns")
    allowed = {"entity", "name", "ns", "ord", "unit", "module"}
    if namespace == "f":
        allowed.add("parent")
        if not isinstance(value.get("parent"), str):
            raise Unsupported("record-field binding identity lacks string parent")
    if namespace not in {"v", "f"} or set(value) - allowed:
        raise Unsupported("unknown binding identity shape/namespace")
    if "ord" in value and (type(value["ord"]) is not int or value["ord"] < 0):
        raise Unsupported("binding ordinal is not a nonnegative integer")
    if "unit" in value or "module" in value:
        if not isinstance(value.get("unit"), str) or not isinstance(value.get("module"), str):
            raise Unsupported("incomplete global binding identity")
    return json.dumps(value, sort_keys=True, separators=(",", ":"))


def representations(value):
    if not isinstance(value, list) or any(not isinstance(rep, str) for rep in value):
        raise Unsupported("missing or non-string representation list")
    return tuple(value)


def add_binder(table, binder):
    if not isinstance(binder, dict) or "id" not in binder or "reps" not in binder:
        raise Unsupported("binder lacks id/reps")
    key = identity(binder["id"])
    reps = representations(binder["reps"])
    if key in table and table[key] != reps:
        raise Unsupported("ambiguous binding representation")
    table[key] = reps


def argument_lane(arg, table):
    if not isinstance(arg, dict) or set(arg) != {"var"}:
        raise Unsupported("foreign argument is not a bound variable; inspect actual export")
    key = identity(arg["var"])
    if key not in table:
        raise Unsupported(f"unresolved foreign argument: {key}")
    reps = table[key]
    if not reps:
        return "void"
    if len(reps) != 1:
        raise Unsupported(f"multi-representation foreign argument: {reps}")
    return reps[0]


def check_document(doc, level, unit, route):
    if not isinstance(doc, dict):
        raise Unsupported("JSTG document is not an object")
    require(doc.get("format") == "jstg" and doc.get("version") == "2.2-draft", "format/version mismatch")
    require(doc.get("profile") == PROFILE, "expected unchanged native five-key profile")
    require(type(doc["profile"]["word_bits"]) is int, "word_bits must be an integer")
    check_producer(doc.get("producer"), route)
    require(doc.get("module") == {"unit": unit, "name": MODULE}, "module/unit mismatch")
    require(doc.get("opt") == "-" + level, f"document is not a {level} export")
    flags = doc.get("opt_flags")
    if not isinstance(flags, list) or any(not isinstance(flag, str) for flag in flags):
        raise Unsupported("missing/non-string opt_flags")
    require("Opt_ForceRecomp" in flags, "producer force-recomp flag missing")
    features = doc.get("requires")
    if not isinstance(features, list) or any(not isinstance(feature, str) for feature in features):
        raise Unsupported("missing/non-string requires")
    require(features == sorted(set(features)) and "ffi" in features, "requires must be sorted/unique and include ffi")
    require(all(feature in FEATURES for feature in features), "unknown native required feature")
    require("managed-snapshot-v1" not in features, "unwired native producer unexpectedly claims hosted feature")
    interface = doc.get("interface")
    if not isinstance(interface, dict) or not isinstance(interface.get("hash"), str):
        raise Unsupported("missing interface hash")
    require(len(interface["hash"]) == 32 and all(c in "0123456789abcdef" for c in interface["hash"]), "invalid interface hash")

    groups, externals = doc.get("bindings"), doc.get("externals")
    if not isinstance(groups, list) or not isinstance(externals, list):
        raise Unsupported("missing bindings/externals arrays")
    globals_table, bindings = {}, {}
    for external in externals:
        if not isinstance(external, dict):
            raise Unsupported("non-object external")
        if "reps" in external:
            add_binder(globals_table, external)
    for group in groups:
        if not isinstance(group, dict):
            raise Unsupported("non-object top binding group")
        if group.get("kind") == "string":
            add_binder(globals_table, group.get("binder"))
            continue
        if group.get("kind") != "bind" or not isinstance(group.get("binds"), list):
            raise Unsupported("unknown top binding group")
        for binding in group["binds"]:
            if not isinstance(binding, dict) or not isinstance(binding.get("rhs"), dict):
                raise Unsupported("top binding lacks rhs")
            binder = binding.get("binder")
            add_binder(globals_table, binder)
            require(binder["id"].get("unit") == unit and binder["id"].get("module") == MODULE,
                    "top binding has wrong unit/module")
            key = identity(binder["id"])
            if key in bindings:
                raise Unsupported("duplicate top binding id")
            bindings[key] = binding

    graph, found = {}, {}
    expected_labels = {row[0] for row in CALLS.values()}
    for owner, binding in bindings.items():
        # Export.resetLocals resets ords per top binding. Resolve local reps
        # within that binding, never by a document-global name heuristic.
        table = dict(globals_table)
        nodes = list(objects(binding["rhs"]))
        for node in nodes:
            if "id" in node and "reps" in node:
                add_binder(table, node)
        graph[owner] = set()
        for node in nodes:
            reference = node.get("var")
            if node.get("e") == "app":
                reference = node.get("fun")
            if reference is not None:
                graph[owner].add(identity(reference))
            op = node.get("op")
            if node.get("e") != "op" or not isinstance(op, dict) or op.get("k") != "foreign":
                continue
            label = op.get("label")
            if not isinstance(label, str):
                raise Unsupported("foreign label is not a string")
            require(label in expected_labels, f"unexpected foreign label {label!r}")
            require(op.get("is_function") is True, f"foreign target is not a function: {label}")
            require(op == {"k": "foreign", "conv": "ccall", "safety": "unsafe",
                           "target": "static", "label": label, "is_function": True},
                    f"foreign metadata mismatch: {label}")
            if not isinstance(node.get("args"), list):
                raise Unsupported("foreign op lacks args")
            shape = (tuple(argument_lane(arg, table) for arg in node["args"]),
                     representations(node.get("result_reps")))
            found.setdefault(label, []).append((owner, shape))

    summary = {}
    for name, (label, args, result) in CALLS.items():
        roots = [key for key, binding in bindings.items()
                 if binding["binder"]["id"].get("name") == name
                 and binding["binder"]["id"].get("ns") == "v"
                 and binding["binder"].get("exported") is True]
        require(len(roots) == 1, f"missing/ambiguous exported wrapper {name}")
        reachable, pending = set(), roots[:]
        while pending:
            key = pending.pop()
            if key not in reachable:
                reachable.add(key)
                pending.extend(graph.get(key, set()) - reachable)
        calls = found.get(label, [])
        require(bool(calls), f"missing actual foreign op {label}")
        require(any(owner in reachable for owner, _ in calls), f"foreign op is unreachable from {name}")
        for _, shape in calls:
            require(shape == (args, result), f"{label}: expected {(args, result)}, observed {shape}")
        summary[label] = {"args": args, "result": result, "occurrences": len(calls)}
    return summary


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--route", required=True, choices=tuple(PRODUCERS),
                        help="expected producer route, bound before export; never inferred")
    parser.add_argument("--unit", required=True, help="expected producer home-unit id, bound before export")
    for level in ("O0", "O1", "O2"):
        parser.add_argument("--" + level.lower(), dest=level, type=Path, required=True)
    options = parser.parse_args()
    seen, records, context = set(), [], "inputs"
    try:
        for level in ("O0", "O1", "O2"):
            supplied = getattr(options, level)
            context = f"{level} {str(supplied)!r}"
            if not supplied.is_absolute():
                raise Unsupported("document paths must be explicit absolute paths")
            path = supplied.resolve(strict=True)
            stat = path.stat()
            file_id = (stat.st_dev, stat.st_ino)
            require(file_id not in seen, "each optimization level needs a distinct document")
            seen.add(file_id)
            with path.open("rb") as stream:
                raw = stream.read(MAX_BYTES + 1)
            if len(raw) > MAX_BYTES:
                raise Unsupported("document exceeds 8 MiB bound")
            doc = json.loads(raw.decode("utf-8"), object_pairs_hook=object_without_duplicates,
                             parse_constant=reject_constant)
            records.append({"opt": level, "path": str(path), "sha256": hashlib.sha256(raw).hexdigest(),
                            "calls": check_document(doc, level, options.unit, options.route)})
    except Mismatch as error:
        print(f"FAIL export shape ({context}): {error}", file=sys.stderr)
        return 1
    except (OSError, UnicodeError, ValueError, RuntimeError) as error:
        print(f"UNSUPPORTED export shape/input ({context}): {error}", file=sys.stderr)
        return 2
    print(json.dumps({"route": options.route,
                      "scope": "native-header export shape only; freshness/provenance are caller-bound",
                      "documents": records}, sort_keys=True))
    print("PASS O0/O1/O2 actual foreign-call shapes; no hosted/JVM/lifetime qualification")
    return 0


if __name__ == "__main__":
    sys.exit(main())
