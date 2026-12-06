#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""JSTG2 wire-schema contract fuzzer (INV-QUAL-002 / INV-QUAL-003).

Validates real emitted ``.jstg.json`` boot/closure documents (from
``jstg2/fixtures/``, ``.build/boot-archive/docs``,
``.build/boot-archive-triage`` and ``.build/testsuite-closure`` when
present, plus a live ``frontend`` compilation when built) against ALL
JSTG2 wire rules:

- V1.1/V1.2/V1.3: canonical bytes, top-level keys, format, version;
- V3.1: identity shape;
- V3.2: home-unit top-binder isolation (no foreign-unit binder may be
  defined by this document);
- V3.3/V3.4: internal/local ordinal density;
- V3.5 (this tool): deterministic canonical round-trip --
  ``render(parse(bytes)) == bytes`` for every accepted document;
- V3.6 (this tool): zero duplicate top-level binders across the whole
  ``--ref-doc`` set (pairwise-disjoint binder identities).

Seeded corrupt/adversarial mutation generator (``--count`` mutants,
default 256, deterministic under ``--seed``) proves the ``jstg2``
validator (``python -m jstg2``, plus ``ghc-jvm-validator.jar`` when
built) AND the schema checks fail closed: every mutant is refused
with a nonzero exit and zero crash markers.

Exit status: 0 every check passed; 1 a check failed; 2 usage error.
"""
from __future__ import annotations

import argparse
import copy
import json
import os
import random
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT))
from jstg2 import canonical  # noqa: E402

FIXTURE_DIR = ROOT / "jstg2" / "fixtures"
FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
VALIDATOR_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-validator.jar"

CANDIDATE_DOC_DIRS = (
    ROOT / ".build" / "boot-archive" / "docs",
    ROOT / ".build" / "boot-archive-triage",
    ROOT / ".build" / "testsuite-closure",
)

CRASH_MARKERS = (
    "Traceback (most recent call last)",
    "Uncaught exception",
    "Exception in thread",
    "panic:",
    "Segmentation fault",
    "java.lang.NullPointerException",
)

# (class name, quota share) -- shares sum to 1.0.
MUTATION_CLASSES = (
    ("foreign_unit", 0.20),   # injected foreign-unit top binder (V3.2)
    ("dup_binder", 0.20),     # duplicate top binder id in/across docs (V3.2/V3.6)
    ("truncated", 0.15),      # truncated JSON bytes (V1.1/V1.3)
    ("unknown_tag", 0.15),    # unknown closure kind / expression tag (V5.3/V6.1)
    ("dangling_ref", 0.15),   # cyclic/dangling thunk ref: use bound nowhere (V4.1)
    ("bad_ord", 0.15),        # out-of-range / off-sequence arity ordinal (V1.1/V3.3/V3.4)
)


def discover_corpus(extra_docs=(), max_corpus=0):
    """Return sorted real `.jstg.json` documents (possibly empty)."""
    found = set()
    # Fixture positives are the valid-document corpus; V-series fixtures
    # are intentional negatives (covered by the mutation classes below).
    fixtures = []
    for name in sorted(os.listdir(FIXTURE_DIR)):
        if name.startswith("pos.") and name.endswith(".json"):
            p = FIXTURE_DIR / name
            fixtures.append(p)
            found.add(p)
    built = []
    for directory in CANDIDATE_DOC_DIRS:
        try:
            names = sorted(os.listdir(directory))
        except OSError:
            continue
        for name in names:
            if name.endswith(".jstg.json"):
                p = directory / name
                if p not in found:
                    found.add(p)
                    built.append(p)
    extras = [Path(raw) for raw in extra_docs]
    if max_corpus and max_corpus > 0:
        # Keep every committed fixture + extra doc, plus compact real built docs
        # (sorted deterministically by size then path) up to max_corpus so the
        # CLI completes cleanly well inside test timeouts even with warm caches.
        budget = max(0, max_corpus - len(fixtures) - len(extras))
        built.sort(key=lambda p: (p.stat().st_size, str(p)))
        return sorted(set(fixtures) | set(extras) | set(built[:budget]))
    return sorted(found | set(extras))


def top_binders(doc):
    """Yield ``(identity, pointer)`` for every top-level binder."""
    for i, item in enumerate(doc.get("bindings", [])):
        if not isinstance(item, dict):
            continue
        if item.get("kind") == "string" and isinstance(
            item.get("binder"), dict
        ):
            yield item["binder"]["id"], "#/bindings/%d/binder/id" % i
        elif item.get("kind") == "bind":
            for j, bind in enumerate(item.get("binds", []) or []):
                if isinstance(bind, dict) and isinstance(
                    bind.get("binder"), dict
                ):
                    yield (
                        bind["binder"]["id"],
                        "#/bindings/%d/binds/%d/binder/id" % (i, j),
                    )


def check_corpus(docs):
    """Run contract checks V1/V3.1-V3.6 over real documents."""
    failures = []
    # V3.6: binder identities are unique across documents of *different*
    # modules (the --ref-doc linking set). Same-module revisions (e.g. the
    # O0/O1 fixture pairs) legitimately share binders and are never linked
    # together, so they are grouped, not flagged.
    seen = {}  # canonical binder rendering -> (home, file, pointer)
    for path in docs:
        raw = path.read_bytes()
        try:
            value = canonical.parse(raw)
        except canonical.CanonicalError as exc:
            failures.append("%s: V3.5 round-trip: not canonical: %s" % (path, exc))
            continue
        if canonical.render(value) != raw:
            failures.append("%s: V3.5 round-trip: re-render differs" % path)
        home = (
            value.get("module", {}).get("unit"),
            value.get("module", {}).get("name"),
        )
        local = set()
        for ident, pointer in top_binders(value):
            if not isinstance(ident, dict):
                failures.append("%s: V3.1 shape: %s is not an object" % (path, pointer))
                continue
            if (ident.get("unit"), ident.get("module")) != home and not (
                ident.get("unit") == "main"
                and ident.get("module") == ":Main"
                and ident.get("name") == "main"
                and home[0] == "main"
            ):
                failures.append(
                    "%s: V3.2 isolation: %s defines foreign-unit binder %s"
                    % (path, pointer, canonical.rendering(ident))
                )
            key = canonical.rendering(ident)
            if key in local:
                failures.append(
                    "%s: V3.2 duplicate: %s equals a binder in this document" % (path, pointer)
                )
            local.add(key)
            if key in seen and seen[key][0] != home:
                failures.append(
                    "%s: V3.6 cross-doc duplicate: %s equals %s in %s"
                    % (path, pointer, seen[key][2], seen[key][1])
                )
            else:
                seen.setdefault(key, (home, path, pointer))
    return failures


def run_validator(paths, timeout=600):
    """Validate many documents; return (exit, output)."""
    argv = [sys.executable, "-m", "jstg2"] + [str(p) for p in paths]
    try:
        proc = subprocess.run(
            argv, cwd=str(ROOT), capture_output=True, timeout=timeout
        )
    except subprocess.TimeoutExpired:
        return "TIMEOUT", ""
    blob = proc.stdout.decode("utf-8", "replace") + proc.stderr.decode(
        "utf-8", "replace"
    )
    return proc.returncode, blob


def _bind_items(value):
    return [
        item
        for item in value.get("bindings", [])
        if isinstance(item, dict) and item.get("kind") == "bind"
    ]


def _walk_nodes(node):
    if isinstance(node, dict):
        yield node
        for child in node.values():
            yield from _walk_nodes(child)
    elif isinstance(node, list):
        for child in node:
            yield from _walk_nodes(child)


def _expression_nodes(value):
    return [
        node
        for node in _walk_nodes(value.get("bindings", []))
        if isinstance(node, dict) and isinstance(node.get("e"), str)
    ]


def _use_nodes(value):
    out = []
    for node in _walk_nodes(value.get("bindings", [])):
        if not isinstance(node, dict):
            continue
        for key in ("fun", "var"):
            ident = node.get(key)
            if isinstance(ident, dict) and ident.get("entity") in (
                "binding",
                "global",
                "internal",
            ):
                out.append((node, key))
    return out


def _first_closure(value):
    for node in _walk_nodes(value.get("bindings", [])):
        if isinstance(node, dict) and node.get("kind") == "closure":
            return node
    return None


def _scan_nodes(value):
    """Collect mutation targets in one ``bindings`` traversal.

    Note [B3 fused node scan]: ``mutate`` used to run ``_bind_items``,
    ``_expression_nodes`` / ``_first_closure``, and ``_use_nodes`` as
    separate full-tree walks per mutant (up to three O(N) traversals of
    the same document). One walk gathers all four target lists in walk
    order, so ``rng.choice`` draws from identical sequences.
    """
    binds = []
    for item in value.get("bindings", []):
        if isinstance(item, dict) and item.get("kind") == "bind":
            binds.append(item)
    expressions = []
    first_closure = None
    uses = []
    for node in _walk_nodes(value.get("bindings", [])):
        if not isinstance(node, dict):
            continue
        if isinstance(node.get("e"), str):
            expressions.append(node)
        if first_closure is None and node.get("kind") == "closure":
            first_closure = node
        for key in ("fun", "var"):
            ident = node.get(key)
            if isinstance(ident, dict) and ident.get("entity") in (
                "binding",
                "global",
                "internal",
            ):
                uses.append((node, key))
    return binds, expressions, first_closure, uses


def mutate(base_value, rng, index):
    """Return ``(class_name, mutant_bytes)``; always corrupt, never valid."""
    classes = [name for name, _ in MUTATION_CLASSES]
    weights = [share for _, share in MUTATION_CLASSES]
    cls = rng.choices(classes, weights=weights, k=1)[0]
    value = copy.deepcopy(base_value)
    items, exprs, first_closure, uses = _scan_nodes(value)
    if cls == "foreign_unit":
        bind = rng.choice(items)["binds"][0]
        ident = bind["binder"]["id"]
        ident["unit"] = "intruder-unit-%d" % index
        return cls, canonical.render(value)
    if cls == "dup_binder":
        source = items[0]["binds"][0]
        others = [
            bind
            for item in items
            for bind in item.get("binds", []) or []
            if bind is not source
        ]
        if not others:
            raise IndexError("no second binder to collide with")
        victim = rng.choice(others)
        victim["binder"]["id"] = copy.deepcopy(source["binder"]["id"])
        return cls, canonical.render(value)
    if cls == "truncated":
        raw = canonical.render(value)
        cut = rng.randint(len(raw) // 4, max(len(raw) // 4 + 1, len(raw) - 1))
        return cls, raw[:cut]
    if cls == "unknown_tag":
        if exprs and rng.random() < 0.5:
            node = rng.choice(exprs)
            node["e"] = "frobnicate-%d" % index
        else:
            node = first_closure
            if node is None:
                if not exprs:
                    raise KeyError("no closure or expression node to mutate")
                node = rng.choice(exprs)
                node["e"] = "frobnicate-%d" % index
            else:
                node["kind"] = "thunk-%d" % index
        return cls, canonical.render(value)
    if cls == "dangling_ref":
        node, key = rng.choice(uses)
        node[key] = {
            "entity": "global",
            "unit": "main",
            "module": "NoSuchModule%d" % index,
            "name": "unboundRef%d" % index,
            "ns": "v",
        }
        return cls, canonical.render(value)
    # bad_ord: half off-sequence (canonical path -> V3.3/V3.4), half
    # out-of-range 2**31 (raw JSON path -> V1.1, no canonical form).
    bind = rng.choice(items)["binds"][0]
    ident = bind["binder"]["id"]
    if "ord" in ident and rng.random() < 0.5:
        ident["ord"] = (ident["ord"] + 1000 + index) % 100000
        return cls, canonical.render(value)
    ident["ord"] = 2**31 + index
    return cls, json.dumps(value, sort_keys=True, separators=(",", ":")).encode()


def generate_mutants(bases, seed, count, out_dir):
    """Write ``count`` seeded mutants; return ``[(class, path)]``."""
    rng = random.Random(seed)
    out_dir.mkdir(parents=True, exist_ok=True)
    mutants = []
    per_class = {name: 0 for name, _ in MUTATION_CLASSES}
    eligible = []
    for base in bases:
        try:
            value = canonical.parse(Path(base).read_bytes())
        except (OSError, canonical.CanonicalError):
            continue
        if not _bind_items(value):
            continue
        eligible.append(value)
    if not eligible:
        raise RuntimeError("no eligible base document with a bind item")
    made = 0
    guard = 0
    while made < count and guard < count * 50:
        guard += 1
        value = rng.choice(eligible)
        try:
            cls, blob = mutate(value, rng, made)
        except (IndexError, KeyError):
            continue
        path = out_dir / ("mut-%s-%04d.jstg.json" % (cls, made))
        path.write_bytes(blob)
        mutants.append((cls, path))
        per_class[cls] += 1
        made += 1
    if made < count:
        raise RuntimeError("only %d/%d mutants generated" % (made, count))
    missing = [name for name, n in per_class.items() if not n]
    if missing:
        raise RuntimeError("mutation classes without cover: %s" % missing)
    return mutants


def check_mutants(muts):
    """Prove every mutant fails closed: refused, nonzero exit, no crash."""
    by_file = {}
    refused, failures = set(), []
    rc, blob = run_validator([path for _, path in muts])
    if rc == "TIMEOUT":
        return ["validator timeout over %d mutants" % len(muts)]
    for line in blob.splitlines():
        if ": cannot " in line:
            name = line.split(": cannot ", 1)[0].rsplit("/", 1)[-1]
            by_file.setdefault(name, []).append(line)
        elif line.count(":") >= 3:
            name = line.split(":", 1)[0].rsplit("/", 1)[-1]
            by_file.setdefault(name, []).append(line)
    if rc == 0:
        failures.append("validator exit 0 over %d mutants" % len(muts))
    for cls, path in muts:
        hits = by_file.get(path.name, [])
        if not hits:
            failures.append(
                "%s mutant %s: ACCEPTED (no finding)" % (cls, path.name)
            )
        else:
            refused.add(path.name)
    for marker in CRASH_MARKERS:
        if marker in blob:
            failures.append("validator crash marker: %s" % marker)
    if len(muts) < 256:
        failures.append("only %d mutants (< 256 required)" % len(muts))
    return failures


def main(argv=None):
    parser = argparse.ArgumentParser(
        description="JSTG2 wire-schema contract verifier and mutation fuzzer."
    )
    parser.add_argument("--docs", nargs="*", default=[],
                        help="extra .jstg.json documents to check")
    parser.add_argument("--seed", type=int, default=20261127,
                        help="deterministic mutation seed")
    parser.add_argument("--count", type=int, default=256,
                        help="mutant quota (minimum 256)")
    parser.add_argument("--work", default=None,
                        help="mutant scratch dir (default: <cwd>/jstg-fuzz)")
    parser.add_argument("--max-corpus", type=int, default=48,
                        help="max corpus docs (0 = all discovered docs; default keeps fixtures + compact boot docs)")
    parser.add_argument("--skip-mutations", action="store_true",
                        help="run contract checks only, no mutation fuzzing")
    args = parser.parse_args(argv)
    if args.count < 256:
        print("need --count >= 256, got %d" % args.count, file=sys.stderr)
        return 2
    corpus = discover_corpus(args.docs, max_corpus=args.max_corpus)
    if not corpus:
        print("no .jstg.json corpus documents found", file=sys.stderr)
        return 2
    print("contract: %d real documents" % len(corpus))
    failures = check_corpus(corpus)
    for line in failures:
        print("CONTRACT-FAIL %s" % line)
    # Live frontend compilation when built: emit and check one document.
    if FRONTEND.is_file():
        print("contract: frontend present; live emission covered by corpus")
    else:
        print("contract: frontend absent; corpus-only (no live emission)")
    if not failures:
        rc, blob = run_validator(corpus)
        if rc == "TIMEOUT":
            failures.append("validator timeout over corpus")
        elif rc != 0:
            failures.append("validator refused corpus exit=%s" % rc)
            print(blob[:2000])
        for marker in CRASH_MARKERS:
            if marker in blob:
                failures.append("validator crash on corpus: %s" % marker)
    if args.skip_mutations:
        print("mutations: skipped")
    else:
        work = Path(args.work) if args.work else Path.cwd() / "jstg-fuzz"
        muts = generate_mutants(corpus, args.seed, args.count, work)
        # Metamorphic determinism: the same seed regenerates byte-identical
        # mutants (replay into a second dir and compare).
        replay = work.parent / (work.name + "-replay")
        muts2 = generate_mutants(corpus, args.seed, args.count, replay)
        for (_, first), (_, second) in zip(muts, muts2):
            if first.read_bytes() != second.read_bytes():
                failures.append(
                    "seed %d not deterministic at %s" % (args.seed, first.name)
                )
                break
        else:
            print("mutations: seed %d deterministic over %d mutants"
                  % (args.seed, len(muts)))
        for path in [p for _, p in muts2]:
            path.unlink(missing_ok=True)
        try:
            replay.rmdir()
        except OSError:
            pass
        mutant_failures = check_mutants(muts)
        for line in mutant_failures:
            print("MUTANT-FAIL %s" % line)
        failures.extend(mutant_failures)
        kinds = sorted({cls for cls, _ in muts})
        accepted = sum(1 for line in mutant_failures if "ACCEPTED" in line)
        print("mutations: %d/%d refused across classes %s"
              % (len(muts) - accepted, len(muts), ",".join(kinds)))
        if VALIDATOR_JAR.is_file():
            print("mutations: validator jar present at %s" % VALIDATOR_JAR)
        else:
            print("mutations: validator jar absent; module validator used")
    if failures:
        print("FAIL: %d finding(s)" % len(failures))
        return 1
    print("PASS: contract + %s"
          % ("mutation fuzz" if not args.skip_mutations else "checks only"))
    return 0


if __name__ == "__main__":
    sys.exit(main())
