# SPDX-License-Identifier: Apache-2.0
"""Validator for JSTG v2 module documents (docs/spec/JSTG-V2.md, Revision 4: 2.3-draft with opt_facts, also accepting 2.2-draft, 2.1-draft and pre-Revision-2 2.0-draft).

validate(data) checks, in this order, and stops after the first phase that
finds anything:

1. V1.3 (a JSON object, not a v1 bundle), V1.1 (canonical bytes), V1.2
   (top-level keys, format, version);
2. structure against schemas/jstg-v2.schema.json;
3. the semantic rules of sections 2-9.

A document is valid when the returned list is empty. The validator never
repairs a document.

Structure: every constraint comes from the schema. The walk validates each node
against its own schema definition with nested nodes removed ("shallow"
definitions) and descends into the nested nodes itself, so a failure is
reported under the rule of the node that owns it. Together the shallow checks
are the whole schema; test_depth.py checks that both agree on every fixture.
jsonschema on the whole document recurses through every nesting level: measured
on 2026-09-14 it raised RecursionError at 100 nested cases under the default
limit, and took 98 s for 3000 nested cases with a raised limit.

The walks recurse once per nesting level in pure Python, so validate() raises
the interpreter's recursion limit while it runs and restores it afterwards.

Paths are JSON pointers written as URI fragments: "#" is the document,
"#/bindings/3/binds/0/rhs" a node inside it.
"""

import contextlib
import json
import pathlib
import sys
import threading
from collections.abc import Iterator
from functools import lru_cache

import jsonschema

from . import canonical, header
from .finding import Finding, rule_key

__all__ = ["Finding", "rule_key", "raised_recursion", "validate"]


def _recursion_state():
    """Process-wide recursion-guard state, shared without imports.

    The triple ``[lock, active_list, baseline]`` lives on
    ``sys.__dict__`` so ``jstg2.validate``, ``recursion_guard`` and
    ``backend.recursion_guard`` share the single lock and
    active-caller stack with no cross-package import and no
    ``sys.path`` mutation (installed ``jstg2`` ships without
    ``backend/``).
    """
    return sys.__dict__.setdefault(
        "_ghc_jvm_recursion_state", [threading.Lock(), [], None]
    )


@contextlib.contextmanager
def raised_recursion(needed: int) -> Iterator[None]:
    """Raise the process recursion limit to at least ``needed``.

    The entry baseline is captured once by the outermost caller and
    restored when the last active caller exits. Nested or overlapping
    callers only ever raise further; they never lower the limit while
    another caller is still inside.
    """
    state = _recursion_state()
    lock, active = state[0], state[1]
    with lock:
        if not active:
            if state[2] is None:
                state[2] = sys.getrecursionlimit()
            sys.setrecursionlimit(max(state[2], needed))
        elif needed > sys.getrecursionlimit():
            sys.setrecursionlimit(needed)
        active.append(sys.getrecursionlimit())
    try:
        yield
    finally:
        with lock:
            active.pop()
            if not active:
                baseline = state[2]
                try:
                    sys.setrecursionlimit(baseline)
                except RecursionError:
                    # A caller exiting from a frame deeper than the
                    # baseline allows: keep the current (minimum
                    # needed) depth instead of crashing the restore,
                    # and keep state[2] so the next outermost exit
                    # restores the true baseline.
                    pass
                else:
                    state[2] = None

SCHEMA_PATH = pathlib.Path(__file__).resolve().parent.parent / "schemas" / "jstg-v2.schema.json"
V1_MAGIC = b"GHC-JVM-ADAPTER-BUNDLE-v0"


def _escape(part):
    return str(part).replace("~", "~0").replace("/", "~1")


def _suffix(parts):
    return "".join("/" + _escape(p) for p in parts)


def _list(value):
    return value if isinstance(value, list) else []


def _root_main(ident):
    """GHC's root-main binder, inserted into the main module (spec V3.2).

    ``:Main.main`` is a global binding in unit ``main``. Its Name's module is
    ``:Main`` (``rOOT_MAIN``) while the binding lives in the main module's
    document. Pinned ``ghc-src`` ``2c2ebfa8``, ``GHC.Tc.Module`` Note
    [Root-main Id].
    """
    return (
        isinstance(ident, dict)
        and ident.get("entity") == "binding"
        and ident.get("unit") == "main"
        and ident.get("module") == ":Main"
        and ident.get("name") == "main"
        and ident.get("ns") == "v"
        and "ord" not in ident
        and "parent" not in ident
    )


def _show(ident):
    """A short human-readable form of an identity, for messages."""
    if not isinstance(ident, dict):
        return repr(ident)
    text = str(ident.get("name"))
    if "module" in ident:
        text = f"{ident.get('unit')}:{ident.get('module')}.{text}"
    if "ord" in ident:
        text += f"#{ident['ord']}"
    if ident.get("ns") not in ("v", None) or "parent" in ident:
        text += f" (ns {ident.get('ns')}" + (f", parent {ident['parent']}" if "parent" in ident else "") + ")"
    return text


# --------------------------------------------------------------------------
# Schema, whole and shallow

# Definitions that are part of the node that refers to them. Every other
# definition is a node of its own, which the structure walk visits.
LEAF_DEFS = frozenset(["name", "nat", "tag", "hex", "ns", "parentRule", "ccs", "tickKind", "conv", "safety"])


def _node_ref(schema):
    ref = schema.get("$ref") if isinstance(schema, dict) else None
    return isinstance(ref, str) and ref.startswith("#/$defs/") and ref[len("#/$defs/") :] not in LEAF_DEFS


def _strip(schema):
    """Replace references to node definitions by the empty schema."""
    if isinstance(schema, list):
        return [_strip(s) for s in schema]
    if not isinstance(schema, dict):
        return schema
    if _node_ref(schema):
        return {}
    out = {}
    for key, value in schema.items():
        if key == "oneOf" and all(_node_ref(branch) for branch in value):
            continue  # a union of nodes: the walk dispatches on it
        out[key] = _strip(value)
    return out


class _Schema:
    def __init__(self, path=SCHEMA_PATH):
        schema = json.loads(pathlib.Path(path).read_text("utf-8"))
        # Keys the spec defines and this schema may predate (header.py); the
        # header rules check them.
        for key in header.SCHEMA_ADDED_KEYS:
            schema.setdefault("properties", {}).setdefault(key, {})
        draft = jsonschema.Draft202012Validator
        draft.check_schema(schema)
        self.full = draft(schema)
        defs = {name: _strip(d) for name, d in schema["$defs"].items()}
        root = _strip({k: v for k, v in schema.items() if k not in ("$defs", "$id", "$schema")})
        root["$defs"] = defs
        self.root = draft(root)
        self.defs = {name: draft({"$defs": defs, "$ref": f"#/$defs/{name}"}) for name in defs}


@lru_cache(maxsize=1)
def schema():
    return _Schema()


def _describe(error):
    """A short message for a schema error; picks the branch a union meant."""
    if error.validator == "oneOf" and error.context:
        branches = {}
        for sub in error.context:
            branches.setdefault(sub.relative_schema_path[0], []).append(sub)
        meant = [errs for errs in branches.values() if not any(s.validator == "const" for s in errs)]
        if len(meant) == 1:
            sub = min(meant[0], key=lambda s: len(s.path))
            where = _suffix(sub.relative_path)
            return (f"at {where}: " if where else "") + _describe(sub)
    message = error.message.replace("\n", " ")
    return message if len(message) <= 240 else message[:237] + "..."


# --------------------------------------------------------------------------
# Phase 2: structure


IDENTITY_KINDS = ("globalBinding", "internalBinding", "localBinding", "constructorIdentity", "tyconIdentity")
KIND_LABEL = {
    "globalBinding": "a global binding",
    "internalBinding": "an internal top-level binding",
    "localBinding": "a local binding",
    "constructorIdentity": "a constructor",
    "tyconIdentity": "a type constructor",
}
BINDING = ("globalBinding", "internalBinding", "localBinding")
TOP_BINDING = ("globalBinding", "internalBinding")
LOCAL = ("localBinding",)
GLOBAL = ("globalBinding",)
CONSTRUCTOR = ("constructorIdentity",)
TYCON = ("tyconIdentity",)

EXPR_DEFS = {
    "app": "appExpr",
    "lit": "litExpr",
    "con": "conExpr",
    "op": "opExpr",
    "case": "caseExpr",
    "let": "letExpr",
    "let-no-escape": "letExpr",
    "tick": "tickExpr",
}

# Keys of an expression whose own shape a later rule states: alts (V6.4,
# non-empty before Revision 3; the empty form is gated on 2.2-draft by V6.4'c),
# let groups (V6.5), arg_reps (V6.2). Their elements are nodes of their own.
EXPR_KEY_RULES = {
    "case": {"alts": "V6.4"},
    "let": {"binds": "V6.5"},
    "let-no-escape": {"binds": "V6.5"},
    "con": {"arg_reps": "V6.2"},
}


def _closest_identity(node):
    if not isinstance(node, dict):
        return "localBinding"
    entity = node.get("entity")
    if entity == "constructor":
        return "constructorIdentity"
    if entity == "tycon":
        return "tyconIdentity"
    if "unit" in node or "module" in node:
        return "internalBinding" if "ord" in node else "globalBinding"
    return "localBinding"


# Definitions whose instances are flat metadata (identity shapes excluded:
# those go through identity() below): binders, arguments, literals, reps,
# ops, alt heads, and table entries. Small enough to canonicalize for
# memoization. Every other definition keeps today's uncached validation;
# that is the safe default for node shapes that embed whole subtrees
# (closures, expressions, alts, items), where serializing a cache key on
# every nesting level would cost O(size times depth).
_CACHEABLE_CHECK_DEFS = frozenset([
    "binder", "topBinder", "reps", "rep", "arg", "lit", "op",
    "altCon", "altType", "constructorEntry", "tyconEntry", "externalEntry",
])

# Upper bound on one cached canonical node (bytes) and on each memo table;
# both bound memory on adversarial inputs without changing any finding.
_CHECK_CACHE_MAX_BYTES = 8192
_CHECK_CACHE_MAX_ENTRIES = 131072


def _canonical_key(node):
    """Canonical bytes of a node for memo lookup, or None when unsuitable."""
    try:
        text = json.dumps(node, sort_keys=True, separators=(",", ":"))
    except (TypeError, ValueError):
        return None
    if len(text) > _CHECK_CACHE_MAX_BYTES:
        return None
    return text


class _Structure:
    def __init__(self, findings):
        self.schema = schema()
        self.findings = findings
        # Memo tables for this document only: (def, rule, key-rules, node)
        # findings-suffixes for check(), (identity-kind, node) booleans for
        # _is_valid(). Every entry is a pure function of the cached bytes,
        # so a hit replays byte-identical findings at the current path.
        self._check_cache = {}
        self._valid_cache = {}

    def add(self, rule, path, message):
        self.findings.append(Finding(rule, path, message))

    def _is_valid(self, kind, node):
        """Memoized schema validity of one node against one definition."""
        text = _canonical_key(node)
        if text is None:
            return self.schema.defs[kind].is_valid(node)
        key = (kind, text)
        hit = self._valid_cache.get(key)
        if hit is None:
            hit = self.schema.defs[kind].is_valid(node)
            if len(self._valid_cache) < _CHECK_CACHE_MAX_ENTRIES:
                self._valid_cache[key] = hit
        return hit

    def check(self, name, node, path, rule, key_rules=None):
        """Validate node against its shallow definition. key_rules maps a key of
        node to the rule that owns an error on that key's value itself."""
        frozen = tuple(sorted(key_rules.items())) if key_rules else None
        ckey = None
        if name in _CACHEABLE_CHECK_DEFS:
            text = _canonical_key(node)
            if text is not None:
                ckey = (name, rule, frozen, text)
                hit = self._check_cache.get(ckey)
                if hit is not None:
                    ok, cached = hit
                    for owner, suffix, message in cached:
                        self.add(owner, path + suffix, message)
                    return ok
        errors = sorted(self.schema.defs[name].iter_errors(node), key=lambda e: [str(p) for p in e.path])
        cached = []
        for error in errors:
            owner = rule
            if key_rules and len(error.path) == 1:
                owner = key_rules.get(error.path[0], rule)
            suffix = _suffix(error.path)
            message = _describe(error)
            cached.append((owner, suffix, message))
            self.add(owner, path + suffix, message)
        ok = not errors
        if ckey is not None and len(self._check_cache) < _CHECK_CACHE_MAX_ENTRIES:
            self._check_cache[ckey] = (ok, cached)
        return ok

    def identity(self, node, path, allowed, wrong_rule):
        allowed = tuple(allowed)
        # Fast path first: an allowed kind that matches ends the call with
        # no findings, exactly as the full scan below would. Only when no
        # allowed kind matches is the remainder needed for the message.
        for kind in allowed:
            if self._is_valid(kind, node):
                return
        kinds = [k for k in IDENTITY_KINDS if k not in allowed and self._is_valid(k, node)]
        if kinds:
            wanted = " or ".join(KIND_LABEL[k] for k in allowed)
            self.add(wrong_rule, path, f"{KIND_LABEL[kinds[0]]} identity where {wanted} identity is required")
            return
        self.check(_closest_identity(node), node, path, "V3.1")

    def document(self, doc):
        for error in sorted(self.schema.root.iter_errors(doc), key=lambda e: [str(p) for p in e.path]):
            top = error.path[0] if error.path else None
            self.add(header.section_rule(top), "#" + _suffix(error.path), _describe(error))
        for k, item in enumerate(_list(doc.get("bindings"))):
            self.item(item, f"#/bindings/{k}")
        for k, entry in enumerate(_list(doc.get("constructors"))):
            self.constructor_entry(entry, f"#/constructors/{k}")
        for k, entry in enumerate(_list(doc.get("tycons"))):
            self.tycon_entry(entry, f"#/tycons/{k}")
        for k, entry in enumerate(_list(doc.get("externals"))):
            self.external_entry(entry, f"#/externals/{k}")

    def item(self, item, path):
        kind = item.get("kind") if isinstance(item, dict) else None
        if kind == "bind":
            self.check("bindItem", item, path, "V5.1")
            for j, bind in enumerate(_list(item.get("binds"))):
                if isinstance(bind, dict):
                    if "binder" in bind:
                        self.top_binder(bind["binder"], f"{path}/binds/{j}/binder")
                    if "rhs" in bind:
                        self.rhs(bind["rhs"], f"{path}/binds/{j}/rhs")
        elif kind == "string":
            self.check("stringItem", item, path, "V5.1")
            if "binder" in item:
                self.top_binder(item["binder"], path + "/binder")
        else:
            self.add("V5.1", path, "a bindings element is a bind item or a string item")

    def top_binder(self, node, path):
        self.check("topBinder", node, path, "V5.2")
        if isinstance(node, dict):
            if "id" in node:
                self.identity(node["id"], path + "/id", TOP_BINDING, "V3.2")
            if "reps" in node:
                self.reps(node["reps"], path + "/reps")

    def binder(self, node, path):
        self.check("binder", node, path, "V5.2")
        if isinstance(node, dict):
            if "id" in node:
                self.identity(node["id"], path + "/id", LOCAL, "V3.4")
            if "reps" in node:
                self.reps(node["reps"], path + "/reps")

    def reps(self, node, path):
        self.check("reps", node, path, "V8.1")
        for k, rep in enumerate(_list(node)):
            self.check("rep", rep, f"{path}/{k}", "V8.1")

    def rhs(self, node, path):
        kind = node.get("kind") if isinstance(node, dict) else None
        if kind == "closure":
            self.check("closure", node, path, "V5.3")
            for k, arg in enumerate(_list(node.get("args"))):
                self.binder(arg, f"{path}/args/{k}")
            if "body" in node:
                self.expr(node["body"], path + "/body")
            for k, ident in enumerate(_list(node.get("free"))):
                self.identity(ident, f"{path}/free/{k}", BINDING, "V4.2")
            if "type_reps" in node:
                self.reps(node["type_reps"], path + "/type_reps")
        elif kind == "con":
            self.check("conRhs", node, path, "V5.4")
            if "con" in node:
                self.identity(node["con"], path + "/con", CONSTRUCTOR, "V5.4")
            self.args(node.get("args"), path + "/args")
        else:
            self.add("V5.3", path, "a right-hand side is a closure (kind closure) or a constructor (kind con)")

    def args(self, node, path):
        for k, arg in enumerate(_list(node)):
            here = f"{path}/{k}"
            if self.check("arg", arg, here, "V7.1"):
                if "var" in arg:
                    self.identity(arg["var"], here + "/var", BINDING, "V4.1")
                else:
                    self.lit(arg["lit"], here + "/lit")

    def lit(self, node, path):
        self.check("lit", node, path, "V7.2")
        if isinstance(node, dict) and node.get("l") == "rubbish" and "reps" in node:
            self.reps(node["reps"], path + "/reps")

    def expr(self, node, path):
        e = node.get("e") if isinstance(node, dict) else None
        if not isinstance(e, str) or e not in EXPR_DEFS:
            self.add("V6.1", path, f"not an expression: e is {e!r}")
            return
        self.check(EXPR_DEFS[e], node, path, "V6.1", EXPR_KEY_RULES.get(e))
        if e == "app":
            if "fun" in node:
                self.identity(node["fun"], path + "/fun", BINDING, "V4.1")
            self.args(node.get("args"), path + "/args")
        elif e == "lit":
            if "lit" in node:
                self.lit(node["lit"], path + "/lit")
        elif e == "con":
            if "con" in node:
                self.identity(node["con"], path + "/con", CONSTRUCTOR, "V6.1")
            self.args(node.get("args"), path + "/args")
            for k, reps in enumerate(_list(node.get("arg_reps"))):
                self.reps(reps, f"{path}/arg_reps/{k}")
        elif e == "op":
            if "op" in node:
                self.check("op", node["op"], path + "/op", "V6.3")
            self.args(node.get("args"), path + "/args")
            if "result_reps" in node:
                self.reps(node["result_reps"], path + "/result_reps")
            if "result_tycon" in node:
                self.identity(node["result_tycon"], path + "/result_tycon", TYCON, "V6.6")
        elif e == "case":
            if "scrut" in node:
                self.expr(node["scrut"], path + "/scrut")
            if "binder" in node:
                self.binder(node["binder"], path + "/binder")
            if "alt_type" in node:
                self.alt_type(node["alt_type"], path + "/alt_type")
            for k, alt in enumerate(_list(node.get("alts"))):
                self.alt(alt, f"{path}/alts/{k}")
        elif e in ("let", "let-no-escape"):
            for k, bind in enumerate(_list(node.get("binds"))):
                if isinstance(bind, dict):
                    if "binder" in bind:
                        self.binder(bind["binder"], f"{path}/binds/{k}/binder")
                    if "rhs" in bind:
                        self.rhs(bind["rhs"], f"{path}/binds/{k}/rhs")
            if "body" in node:
                self.expr(node["body"], path + "/body")
        elif e == "tick":
            if "body" in node:
                self.expr(node["body"], path + "/body")

    def alt_type(self, node, path):
        self.check("altType", node, path, "V6.4")
        if isinstance(node, dict):
            if node.get("t") == "alg" and "tycon" in node:
                self.identity(node["tycon"], path + "/tycon", TYCON, "V6.4")
            if node.get("t") == "prim" and "rep" in node:
                self.check("rep", node["rep"], path + "/rep", "V8.1")

    def alt(self, node, path):
        self.check("alt", node, path, "V6.4")
        if not isinstance(node, dict):
            return
        for k, binder in enumerate(_list(node.get("binders"))):
            self.binder(binder, f"{path}/binders/{k}")
        con = node.get("con")
        if con is not None and self.check("altCon", con, path + "/con", "V6.4"):
            if con["c"] == "data":
                self.identity(con["con"], path + "/con/con", CONSTRUCTOR, "V6.4")
            elif con["c"] == "lit":
                self.lit(con["lit"], path + "/con/lit")
        if "rhs" in node:
            self.expr(node["rhs"], path + "/rhs")

    def constructor_entry(self, node, path):
        self.check("constructorEntry", node, path, "V9.1")
        if isinstance(node, dict):
            if "id" in node:
                self.identity(node["id"], path + "/id", CONSTRUCTOR, "V9.1")
            if "tycon" in node:
                self.identity(node["tycon"], path + "/tycon", TYCON, "V9.1")
            if "field_reps" in node:
                self.reps(node["field_reps"], path + "/field_reps")

    def tycon_entry(self, node, path):
        self.check("tyconEntry", node, path, "V9.2")
        if isinstance(node, dict):
            if "id" in node:
                self.identity(node["id"], path + "/id", TYCON, "V9.2")
            # Governor correction of V9.1 (2026-09-14): a listed constructor needs no
            # constructors entry, but its id is still a constructor identity.
            for k, con in enumerate(_list(node.get("constructors"))):
                if isinstance(con, dict) and "id" in con:
                    self.identity(con["id"], f"{path}/constructors/{k}/id", CONSTRUCTOR, "V9.1")

    def external_entry(self, node, path):
        self.check("externalEntry", node, path, "V9.4")
        if isinstance(node, dict):
            if "id" in node:
                self.identity(node["id"], path + "/id", GLOBAL, "V4.3")
            if "reps" in node:
                self.reps(node["reps"], path + "/reps")


# --------------------------------------------------------------------------
# Phase 3: semantic rules of sections 2-9, on a structurally valid document

RANGES = {
    "int": (-(2**63), 2**63 - 1),
    "int64": (-(2**63), 2**63 - 1),
    "int8": (-(2**7), 2**7 - 1),
    "int16": (-(2**15), 2**15 - 1),
    "int32": (-(2**31), 2**31 - 1),
    "word": (0, 2**64 - 1),
    "word64": (0, 2**64 - 1),
    "word8": (0, 2**8 - 1),
    "word16": (0, 2**16 - 1),
    "word32": (0, 2**32 - 1),
}
MAX_CODE_POINT = 0x10FFFF

class _RenderingMemo:
    """Memoized canonical rendering of identities (phase-3 hot path).

    ``canonical.rendering`` is a pure-Python character loop (~75us per
    identity); phase 3 renders every identity occurrence (100k+ on big
    -O1 documents) while only thousands are distinct. The rendering is a
    pure function of the input value, so a hit replays the byte-identical
    string. The table is bounded and shared across documents in one
    process; entries never go stale, and concurrent writers at worst
    compute the same string twice (CPython dict stores are atomic).
    """

    def __init__(self):
        self._cache = {}

    def __call__(self, value):
        try:
            key = json.dumps(value, sort_keys=True, separators=(",", ":"))
        except (TypeError, ValueError):
            return canonical.rendering(value)
        hit = self._cache.get(key)
        if hit is None:
            hit = canonical.rendering(value)
            if len(self._cache) < _CHECK_CACHE_MAX_ENTRIES:
                self._cache[key] = hit
        return hit


R = _RenderingMemo()

# Revision 3 (SHOW-A1-SDR): versions older than 2.2-draft refuse the
# empty-alts shape and the dead_end key (V6.4'c version gate).
PRE_2_2_VERSIONS = frozenset(("2.0-draft", "2.1-draft"))

# Revision 4 (W22A): the 2.3-draft optimization facts on a binds[] entry.
OPT_FACT_KEYS = ("tag_sig", "one_shot", "strictness", "cpr")
TAG_SIGS = frozenset(
    (
        "unknown",
        "whnf",
        "con_tag_1",
        "con_tag_2",
        "con_tag_3",
        "con_tag_4",
        "con_tag_5",
        "con_tag_6",
        "con_tag_7",
        "con_tag_8",
    )
)
CPRS = frozenset(("none", "flat_con"))


def _local_binders(rhs, path, out):
    """Append (binder, path) for the binders of a right-hand side, in the pre-order of section 4."""
    if rhs["kind"] == "closure":
        for k, arg in enumerate(rhs["args"]):
            out.append((arg, f"{path}/args/{k}"))
        _expr_binders(rhs["body"], path + "/body", out)


def _expr_binders(expr, path, out):
    e = expr["e"]
    if e == "case":
        _expr_binders(expr["scrut"], path + "/scrut", out)
        out.append((expr["binder"], path + "/binder"))
        for a, alt in enumerate(expr["alts"]):
            for k, binder in enumerate(alt["binders"]):
                out.append((binder, f"{path}/alts/{a}/binders/{k}"))
            _expr_binders(alt["rhs"], f"{path}/alts/{a}/rhs", out)
    elif e in ("let", "let-no-escape"):
        for k, bind in enumerate(expr["binds"]):
            out.append((bind["binder"], f"{path}/binds/{k}/binder"))
        for k, bind in enumerate(expr["binds"]):
            _local_binders(bind["rhs"], f"{path}/binds/{k}/rhs", out)
        _expr_binders(expr["body"], path + "/body", out)
    elif e == "tick":
        _expr_binders(expr["body"], path + "/body", out)


class _Semantics:
    def __init__(self, doc, findings):
        self.doc = doc
        self.findings = findings
        self.home = (doc["module"]["unit"], doc["module"]["name"])
        self.features = {}  # feature -> path of the first construct needing it
        self.used_constructors = {}  # rendering -> (identity, first path)
        self.used_tycons = {}  # rendering -> (identity, first path)
        self.top = {}  # rendering -> path of the top-level binder
        self.top_closures = {}  # rendering -> closure rhs of a top-level bind
        self.top_kinds = {}  # rendering -> "closure", another rhs kind, or "string"
        for item in doc["bindings"]:
            if item["kind"] == "string":
                self.top_kinds.setdefault(R(item["binder"]["id"]), "string")
                continue
            for bind in item["binds"]:
                rendering = R(bind["binder"]["id"])
                rhs = bind["rhs"]
                if rhs["kind"] == "closure":
                    self.top_closures.setdefault(rendering, rhs)
                    self.top_kinds.setdefault(rendering, "closure")
                else:
                    self.top_kinds.setdefault(rendering, rhs["kind"])
        self.external_entries = {}  # rendering -> externals[] entry
        for entry in doc["externals"]:
            self.external_entries.setdefault(R(entry["id"]), entry)
        self.external_ids = set(self.external_entries)
        self.resolved = set()  # renderings resolved through externals
        self.scope = {}  # rendering of a local identity -> nesting count
        self.tycon_table = {}
        for entry in doc["tycons"]:
            self.tycon_table.setdefault(R(entry["id"]), entry)
        self.constructor_table = {}
        for entry in doc["constructors"]:
            self.constructor_table.setdefault(R(entry["id"]), entry)
        self.result_tycons = {}  # rendering -> (identity, site path), for the V9.1 extension

    def add(self, rule, path, message):
        self.findings.append(Finding(rule, path, message))

    def feature(self, name, path):
        self.features.setdefault(name, path)

    def run(self):
        doc = self.doc
        self.findings.extend(header.header(doc))
        self.top_binders()
        for i, item in enumerate(doc["bindings"]):
            if item["kind"] == "string":
                self.reps(item["binder"]["reps"], f"#/bindings/{i}/binder/reps")
                continue
            if not item["rec"] and len(item["binds"]) != 1:
                self.add("V5.1", f"#/bindings/{i}/binds", f"a non-recursive group has exactly one BIND, not {len(item['binds'])}")
            for j, bind in enumerate(item["binds"]):
                path = f"#/bindings/{i}/binds/{j}"
                self.reps(bind["binder"]["reps"], path + "/binder/reps")
                self.local_ordinals(bind["rhs"], path + "/rhs")
                self.rhs(bind["rhs"], path + "/rhs", top=True)
                self.opt_facts(bind, path)
        self.tables()
        self.externals()
        self.exact_features()

    # -- section 2 --------------------------------------------------------

    def exact_features(self):
        declared = self.doc["requires"]
        for name, path in sorted(self.features.items()):
            if name not in declared:
                self.add("V2.5", path, f"this construct needs feature {name!r}, which requires does not list")
        for k, name in enumerate(declared):
            if name not in self.features:
                self.add("V2.5", f"#/requires/{k}", f"feature {name!r} is listed, but no construct in the document needs it")

    # -- section 3 --------------------------------------------------------

    def top_binders(self):
        binders = []
        for i, item in enumerate(self.doc["bindings"]):
            if item["kind"] == "string":
                binders.append((item["binder"]["id"], f"#/bindings/{i}/binder/id"))
            else:
                for j, bind in enumerate(item["binds"]):
                    binders.append((bind["binder"]["id"], f"#/bindings/{i}/binds/{j}/binder/id"))
        next_ordinal = {}
        for ident, path in binders:
            rendering = R(ident)
            if (ident["unit"], ident["module"]) != self.home and not (
                _root_main(ident) and self.home[0] == "main"
            ):
                self.add(
                    "V3.2",
                    path,
                    f"top-level binder {_show(ident)} is not in this document's module {self.home[0]}:{self.home[1]}",
                )
            if rendering in self.top:
                self.add("V3.2", path, f"top-level binder {_show(ident)} equals the binder at {self.top[rendering]}")
            else:
                self.top[rendering] = path
            if "ord" in ident:
                key = (ident["ns"], ident.get("parent"), ident["name"])
                expected = next_ordinal.get(key, 0)
                next_ordinal[key] = expected + 1
                if ident["ord"] != expected:
                    self.add(
                        "V3.3",
                        path + "/ord",
                        f"internal top-level binder {_show(ident)} has ordinal {ident['ord']}; document order gives {expected}",
                    )

    def local_ordinals(self, rhs, path):
        binders = []
        _local_binders(rhs, path, binders)
        next_ordinal = {}
        bound = {}
        for binder, where in binders:
            ident = binder["id"]
            key = (ident["ns"], ident.get("parent"), ident["name"])
            expected = next_ordinal.get(key, 0)
            next_ordinal[key] = expected + 1
            rendering = R(ident)
            if rendering in bound:
                self.add("V3.4", where + "/id", f"local identity {_show(ident)} is bound again; first bound at {bound[rendering]}")
            else:
                bound[rendering] = where
            if ident["ord"] != expected:
                self.add(
                    "V3.4",
                    where + "/id/ord",
                    f"local binder {_show(ident)} has ordinal {ident['ord']}; pre-order gives {expected}",
                )

    # -- section 4 and the walk -------------------------------------------

    def enter(self, binders):
        for binder in binders:
            key = R(binder["id"])
            self.scope[key] = self.scope.get(key, 0) + 1

    def leave(self, binders):
        for binder in binders:
            key = R(binder["id"])
            self.scope[key] -= 1
            if not self.scope[key]:
                del self.scope[key]

    def use(self, ident, path):
        rendering = R(ident)
        if "unit" not in ident:
            if rendering not in self.scope:
                self.add("V4.1", path, f"local identity {_show(ident)} is not in scope here")
        elif rendering in self.top:
            return
        elif rendering in self.external_ids:
            if (ident["unit"], ident["module"]) == self.home:
                self.add("V4.1", path, f"{_show(ident)} is listed in externals but is in this document's module and is not a top-level binder")
            else:
                self.resolved.add(rendering)
        else:
            self.add("V4.1", path, f"{_show(ident)} is neither a top-level binder of this document nor listed in externals")

    def reps(self, reps, path):
        for k, rep in enumerate(reps):
            self.rep(rep, f"{path}/{k}")

    def rep(self, rep, path):
        if rep.startswith("vec:"):
            self.feature("vec", path)

    def args(self, args, path):
        for k, arg in enumerate(args):
            if "var" in arg:
                self.use(arg["var"], f"{path}/{k}/var")
            else:
                self.lit(arg["lit"], f"{path}/{k}/lit")

    def lit(self, lit, path):
        kind = lit["l"]
        if kind == "number":
            if lit["type"] == "bignat":
                self.feature("bignat", path)
                return
            low, high = RANGES[lit["type"]]
            value = lit["value"]
            if len(value.lstrip("-")) > 20 or not low <= int(value) <= high:
                self.add("V7.2", path + "/value", f"value {value} does not fit type {lit['type']}")
        elif kind == "char":
            if len(lit["value"]) > 7 or int(lit["value"]) > MAX_CODE_POINT:
                self.add("V7.2", path + "/value", f"char value {lit['value']} is not a code point")
        elif kind == "rubbish":
            self.feature("rubbish", path)
            self.reps(lit["reps"], path + "/reps")
        elif kind == "label":
            self.feature("ffi", path)

    def ccs(self, rhs, path):
        if rhs["ccs"] == "singleton":
            self.feature("profiling", path + "/ccs")

    def rhs(self, rhs, path, top=False):
        self.ccs(rhs, path)
        if rhs["kind"] == "con":
            self.use_constructor(rhs["con"], path + "/con")
            if "ticks" in rhs:
                self.feature("ticks", path + "/ticks")
            self.args(rhs["args"], path + "/args")
            return
        if "dead_end" in rhs:
            if self.doc["version"] in PRE_2_2_VERSIONS:
                self.add(
                    "V6.4",
                    path + "/dead_end",
                    f"dead_end is present on version {self.doc['version']}; the key needs 2.2-draft",
                )
            if not (top and rhs["update"] == "reentrant" and rhs["args"]):
                self.add(
                    "V6.4",
                    path + "/dead_end",
                    "dead_end is carried only by a top-level reentrant closure with arguments",
                )
        seen = {}
        for k, ident in enumerate(rhs["free"]):
            where = f"{path}/free/{k}"
            self.use(ident, where)
            rendering = R(ident)
            if top:
                self.add("V4.2", where, f"a top-level closure's free is empty; it holds {_show(ident)}")
            elif "unit" in ident:
                self.add("V4.2", where, f"free holds only local identities; {_show(ident)} is not local")
            elif rendering not in self.scope:
                self.add("V4.2", where, f"free variable {_show(ident)} is not in scope where the closure is defined")
            if rendering in seen:
                self.add("V4.2", where, f"free holds {_show(ident)} twice (also at {seen[rendering]})")
            else:
                seen[rendering] = where
        if "type_reps" in rhs:
            self.reps(rhs["type_reps"], path + "/type_reps")
        for k, arg in enumerate(rhs["args"]):
            self.reps(arg["reps"], f"{path}/args/{k}/reps")
        self.enter(rhs["args"])
        self.expr(rhs["body"], path + "/body")
        self.leave(rhs["args"])

    def opt_facts(self, bind, path):
        """V-opt (Revision 4, W22A): the 2.3-draft optimization facts on
        one binds[] entry, mirroring Reader.java. The keys are refused on
        older documents; every present value is validated strictly:
        tag_sig/cpr enums, booleans-only one_shot, S/L/A strictness, and
        lengths exactly matching the closure argument count (closure RHS
        only; one_shot/strictness on a constructor RHS is refused)."""
        present = [key for key in OPT_FACT_KEYS if key in bind]
        if not present:
            return
        if self.doc["version"] != "2.3-draft":
            for key in present:
                self.add(
                    "V-opt",
                    path + "/" + key,
                    f"{key} is present on version {self.doc['version']}; the key needs 2.3-draft",
                )
            return
        rhs = bind["rhs"]
        if "tag_sig" in bind and bind["tag_sig"] not in TAG_SIGS:
            self.add("V-opt", path + "/tag_sig", f"unknown tag_sig {bind['tag_sig']!r}")
        if "cpr" in bind and bind["cpr"] not in CPRS:
            self.add("V-opt", path + "/cpr", f"unknown cpr {bind['cpr']!r}")
        for key in ("one_shot", "strictness"):
            if key not in bind:
                continue
            if rhs["kind"] != "closure":
                self.add(
                    "V-opt",
                    path + "/" + key,
                    f"{key} on a {rhs['kind']} right-hand side needs a closure RHS",
                )
                continue
            values = bind[key]
            if key == "one_shot":
                if any(value is not True and value is not False for value in values):
                    self.add("V-opt", path + "/one_shot", "one_shot holds non-boolean entries")
                    continue
            elif any(value != "S" and value != "L" and value != "A" for value in values):
                self.add("V-opt", path + "/strictness", "strictness holds tokens outside S/L/A")
                continue
            if len(values) != len(rhs["args"]):
                self.add(
                    "V-opt",
                    path + "/" + key,
                    f"{key} has length {len(values)} but the closure has {len(rhs['args'])} arguments",
                )

    def use_constructor(self, ident, path):
        self.used_constructors.setdefault(R(ident), (ident, path))

    def expr(self, expr, path):
        e = expr["e"]
        if e == "app":
            self.use(expr["fun"], path + "/fun")
            self.args(expr["args"], path + "/args")
        elif e == "lit":
            self.lit(expr["lit"], path + "/lit")
        elif e == "con":
            self.use_constructor(expr["con"], path + "/con")
            self.args(expr["args"], path + "/args")
            # Governor correction of V6.2 (2026-09-14): GHC's unariser always
            # writes an empty list, so a non-empty arg_reps is refused.
            if expr["arg_reps"]:
                self.add("V6.2", path + "/arg_reps", f"arg_reps is always empty; it has {len(expr['arg_reps'])} elements")
            for k, reps in enumerate(expr["arg_reps"]):
                self.reps(reps, f"{path}/arg_reps/{k}")
        elif e == "op":
            kind = expr["op"]["k"]
            if kind == "primcall":
                self.feature("prim-call", path + "/op")
            elif kind == "foreign":
                self.feature("ffi", path + "/op")
            self.args(expr["args"], path + "/args")
            self.reps(expr["result_reps"], path + "/result_reps")
            self.op_result_tycon(expr, path)
        elif e == "case":
            self.case(expr, path)
        elif e in ("let", "let-no-escape"):
            self.let(expr, path)
        elif e == "tick":
            self.feature("ticks", path)
            self.expr(expr["body"], path + "/body")

    # V6.6 (Revision 2): the closed primop list whose sites carry result_tycon.
    RESULT_TYCON_PRIMOPS = frozenset(["tagToEnum#"])

    def op_result_tycon(self, expr, path):
        op = expr["op"]
        is_tagtoenum = op["k"] == "primop" and op.get("name") in self.RESULT_TYCON_PRIMOPS
        if "result_tycon" not in expr:
            if is_tagtoenum:
                self.add("V6.6", path, "a tagToEnum# op expression carries result_tycon; a missing field is never defaulted")
            return
        ident = expr["result_tycon"]
        where = path + "/result_tycon"
        self.used_tycons.setdefault(R(ident), (ident, where))
        self.result_tycons.setdefault(R(ident), (ident, where))
        if not is_tagtoenum:
            self.add("V6.6", where, "result_tycon is present exactly on tagToEnum# op expressions")
            return
        if len(expr["args"]) != 1:
            self.add("V6.6", path + "/args", f"a tagToEnum# op expression has exactly one argument, not {len(expr['args'])}")
        if expr["result_reps"] != ["lifted"]:
            self.add("V6.6", path + "/result_reps", f"a tagToEnum# op expression returns [\"lifted\"], not {expr['result_reps']!r}")
        entry = self.tycon_table.get(R(ident))
        if entry is None:
            return  # refused under V9.2 as a used tycon without an entry
        listed = entry["constructors"]
        if not listed:
            self.add("V6.6", where, f"type constructor {_show(ident)} lists no constructors; an enumeration has n >= 1")
            return
        for con in listed:
            found = self.constructor_table.get(R(con["id"]))
            if found is None:
                continue  # refused under V9.1: every constructor of a named tycon has an entry
            if found.get("rep_arity") != 0 or found.get("field_reps") != []:
                self.add(
                    "V6.6",
                    where,
                    f"type constructor {_show(ident)} is not an enumeration: constructor {_show(con['id'])} takes fields",
                )

    def case(self, expr, path):
        self.expr(expr["scrut"], path + "/scrut")
        binder = expr["binder"]
        self.reps(binder["reps"], path + "/binder/reps")
        alt_type = expr["alt_type"]
        alts = expr["alts"]
        if not alts:
            self.empty_alts(expr, path)
        tycon_constructors = None
        if alt_type["t"] == "alg":
            key = R(alt_type["tycon"])
            self.used_tycons.setdefault(key, (alt_type["tycon"], path + "/alt_type/tycon"))
            entry = self.tycon_table.get(key)
            if entry is not None:
                tycon_constructors = {R(c["id"]) for c in entry["constructors"]}
        elif alt_type["t"] == "prim":
            self.rep(alt_type["rep"], path + "/alt_type/rep")
        defaults = [k for k, alt in enumerate(alts) if alt["con"]["c"] == "default"]
        for k in defaults[1:]:
            self.add("V6.4", f"{path}/alts/{k}/con", "at most one alternative is default")
        if defaults and defaults[0] != 0:
            self.add("V6.4", f"{path}/alts/{defaults[0]}/con", "the default alternative is the first")
        self.enter([binder])
        for k, alt in enumerate(alts):
            here = f"{path}/alts/{k}"
            con = alt["con"]
            if con["c"] != "data" and alt["binders"]:
                self.add("V6.4", here + "/binders", f"only a data alternative has binders; this one is {con['c']}")
            if con["c"] == "data":
                self.use_constructor(con["con"], here + "/con/con")
                if alt_type["t"] == "prim":
                    self.add("V6.4", here + "/con", "under prim, alternatives are default or lit")
                if tycon_constructors is not None and R(con["con"]) not in tycon_constructors:
                    self.add(
                        "V6.4",
                        here + "/con/con",
                        f"constructor {_show(con['con'])} is not a constructor of {_show(alt_type['tycon'])}",
                    )
            elif con["c"] == "lit":
                self.lit(con["lit"], here + "/con/lit")
            for b, alt_binder in enumerate(alt["binders"]):
                self.reps(alt_binder["reps"], f"{here}/binders/{b}/reps")
            self.enter(alt["binders"])
            self.expr(alt["rhs"], here + "/rhs")
            self.leave(alt["binders"])
        self.leave([binder])

    # V6.4' (Revision 3, SHOW-A1): the empty-alts shape. V6.4'a checks the
    # shape, V6.4'c gates it on version 2.2-draft, V6.4'd (ii)/(iii) checks the
    # callee's dead_end presence. Every finding reports rule id exactly V6.4.
    # Binder-vs-callee rep equality and saturation are Admission V6.4'b, not
    # validator rules: the validator accepts a well-formed claim it cannot
    # disprove, and the compiler re-checks it per binding.
    def empty_alts(self, expr, path):
        if self.doc["version"] in PRE_2_2_VERSIONS:
            self.add(
                "V6.4",
                path + "/alts",
                f"alts is empty on version {self.doc['version']}; the empty-alts shape needs 2.2-draft",
            )
        scrut = expr["scrut"]
        if scrut["e"] != "app":
            self.add("V6.4", path + "/scrut", "the scrutinee of a case with no alternatives is an application")
            return
        fun = scrut["fun"]
        if "unit" not in fun:
            self.add("V6.4", path + "/scrut/fun", "the callee of a case with no alternatives must not be a local identity")
            return
        binder_reps = expr["binder"]["reps"]
        if not binder_reps or "boxed" in binder_reps:
            self.add(
                "V6.4",
                path + "/binder/reps",
                "the binder of a case with no alternatives has a non-empty, boxed-free rep list",
            )
        else:
            self.empty_alts_alt_type(expr["alt_type"], binder_reps, path + "/alt_type")
        self.empty_alts_callee(fun, path + "/scrut/fun")

    def empty_alts_alt_type(self, alt_type, binder_reps, path):
        """V6.4'a alt_type check: the D3/SDA-8 length rule, mechanically."""

        def mismatch(want):
            self.add("V6.4", path, f"a {len(binder_reps)}-lane empty case has alt_type {want}")

        lanes = len(binder_reps)
        got = alt_type["t"]
        if lanes >= 2:
            if got != "multi" or alt_type.get("arity") != lanes:
                mismatch(f"multi with arity {lanes}")
        elif binder_reps[0] == "lifted":
            if got != "poly":
                mismatch("poly")
        elif got != "prim" or alt_type.get("rep") != binder_reps[0]:
            mismatch(f"prim with rep {binder_reps[0]}")

    def empty_alts_callee(self, fun, path):
        """V6.4'd (ii)/(iii): the callee carries dead_end in this document."""

        def missing(where):
            self.add("V6.4", path, f"the callee {_show(fun)} of a case with no alternatives carries no dead_end claim in {where}")

        key = R(fun)
        if key in self.top_kinds:
            callee = self.top_closures.get(key)
            if callee is None or not callee.get("dead_end"):
                missing("this document's bindings")
        elif key in self.external_entries:
            if not self.external_entries[key].get("dead_end"):
                missing("this document's externals")
        # Else V4.1 owns the unresolvable fun (use() already reported it).

    def let(self, expr, path):
        binds = expr["binds"]
        if not expr["rec"] and len(binds) != 1:
            self.add("V6.5", path + "/binds", f"a non-recursive {expr['e']} has exactly one element in binds, not {len(binds)}")
        binders = [bind["binder"] for bind in binds]
        for k, binder in enumerate(binders):
            self.reps(binder["reps"], f"{path}/binds/{k}/binder/reps")
        if expr["rec"]:
            self.enter(binders)
        for k, bind in enumerate(binds):
            self.rhs(bind["rhs"], f"{path}/binds/{k}/rhs")
            self.opt_facts(bind, f"{path}/binds/{k}")
        if not expr["rec"]:
            self.enter(binders)
        self.expr(expr["body"], path + "/body")
        self.leave(binders)

    # -- section 9 and V4.3 -----------------------------------------------

    def sorted_ids(self, entries, path, rule, what):
        seen = {}
        previous = None
        for k, entry in enumerate(entries):
            rendering = R(entry["id"])
            if rendering in seen:
                self.add(rule, f"{path}/{k}/id", f"{what} {_show(entry['id'])} occurs twice (also at {path}/{seen[rendering]})")
            else:
                seen[rendering] = k
                if previous is not None and rendering < previous:
                    self.add(rule, f"{path}/{k}/id", f"{what} entries are not sorted by the canonical rendering of id")
            previous = rendering
        return seen

    def tables(self):
        # V9.1 as corrected by the governor (2026-09-14): a constructor is used
        # when it occurs in bindings (a con expression, a data alternative, a
        # con right-hand side); the lists inside tycons do not count. A local
        # (let-bound) con right-hand side counts too; see the report.
        # V9.2: a type constructor is used by an alg alternative type or by a
        # constructors entry's tycon, which V9.3 must look up.
        doc = self.doc
        constructors = doc["constructors"]
        table = self.sorted_ids(constructors, "#/constructors", "V9.1", "constructor")
        for rendering, (ident, path) in self.used_constructors.items():
            if rendering not in table:
                self.add("V9.1", path, f"constructor {_show(ident)} is used but has no entry in constructors")
        # V6.6/V9.1 (Revision 2): every constructor listed by a tycon named by
        # result_tycon has an entry; the tycons-listing exemption does not cover them.
        for rendering, (ident, site) in self.result_tycons.items():
            entry = self.tycon_table.get(rendering)
            if entry is None:
                continue  # V9.2 owns the missing tycon entry
            for con in entry["constructors"]:
                if R(con["id"]) not in table:
                    self.add(
                        "V9.1",
                        site,
                        f"constructor {_show(con['id'])} of {_show(ident)} is named by result_tycon but has no entry in constructors",
                    )
        self.sorted_ids(doc["tycons"], "#/tycons", "V9.2", "type constructor")
        for k, entry in enumerate(doc["tycons"]):
            for m, con in enumerate(entry["constructors"]):
                if con["tag"] != m + 1:
                    self.add("V9.2", f"#/tycons/{k}/constructors/{m}/tag", f"tag {con['tag']} where the tags run 1..n in order ({m + 1})")
        used_tycons = dict(self.used_tycons)
        for k, entry in enumerate(constructors):
            used_tycons.setdefault(R(entry["tycon"]), (entry["tycon"], f"#/constructors/{k}/tycon"))
            if "field_reps" in entry:
                self.reps(entry["field_reps"], f"#/constructors/{k}/field_reps")
        for rendering, (ident, path) in used_tycons.items():
            if rendering not in self.tycon_table:
                self.add("V9.2", path, f"type constructor {_show(ident)} is used but has no entry in tycons")
        for k, entry in enumerate(constructors):
            tycon = self.tycon_table.get(R(entry["tycon"]))
            if tycon is None:
                continue
            listed = [c for c in tycon["constructors"] if R(c["id"]) == R(entry["id"])]
            if not listed:
                self.add("V9.3", f"#/constructors/{k}/tycon", f"{_show(entry['tycon'])} does not list constructor {_show(entry['id'])}")
            elif all(c["tag"] != entry["tag"] for c in listed):
                self.add(
                    "V9.3",
                    f"#/constructors/{k}/tag",
                    f"constructor {_show(entry['id'])} has tag {entry['tag']}; {_show(entry['tycon'])} lists it with tag {listed[0]['tag']}",
                )

    def externals(self):
        entries = self.doc["externals"]
        self.sorted_ids(entries, "#/externals", "V4.3", "external")
        for k, entry in enumerate(entries):
            ident = entry["id"]
            if "reps" in entry:
                self.reps(entry["reps"], f"#/externals/{k}/reps")
            if "dead_end" in entry:
                if self.doc["version"] in PRE_2_2_VERSIONS:
                    self.add(
                        "V6.4",
                        f"#/externals/{k}/dead_end",
                        f"dead_end is present on version {self.doc['version']}; the key needs 2.2-draft",
                    )
                if entry.get("lf") != "function":
                    self.add(
                        "V6.4",
                        f"#/externals/{k}/dead_end",
                        "dead_end on an externals entry needs lf function",
                    )
            if (ident["unit"], ident["module"]) == self.home:
                self.add("V4.3", f"#/externals/{k}/id", f"external {_show(ident)} is in this document's module")
            elif R(ident) not in self.resolved:
                self.add("V4.3", f"#/externals/{k}/id", f"external {_show(ident)} is not used by this document")


# --------------------------------------------------------------------------
# Entry point


def _is_json_object(data):
    """Whether lenient JSON reading of the bytes gives an object (V1.3 versus V1.1)."""
    text = data.decode("utf-8", errors="replace").lstrip("﻿")
    try:
        return isinstance(json.loads(text), dict)
    except RecursionError:
        return text.lstrip().startswith("{")
    except ValueError:
        return False


def _sorted(findings):
    return sorted(findings, key=lambda f: rule_key(f.rule))


RECURSION_LIMIT = 100_000


@contextlib.contextmanager
def _deep_recursion():
    """Let the walks follow deep nesting; restore the caller's limit afterwards.

    Shares the process-wide guard with the backend (D-012): nested or
    overlapping callers only ever raise further and the entry baseline
    is restored when the last active caller exits.
    """
    with raised_recursion(RECURSION_LIMIT):
        yield


def validate(data):
    """Return the findings for one JSTG v2 document given as bytes; [] means valid."""
    data = bytes(data)
    if data.split(b"\n", 1)[0] == V1_MAGIC:
        return [Finding("V1.3", "#", "a JSTG v1 bundle (first line GHC-JVM-ADAPTER-BUNDLE-v0), not a v2 document")]
    try:
        doc = canonical.parse(data)
    except canonical.CanonicalError as exc:
        if _is_json_object(data):
            return [Finding("V1.1", "#", f"not canonical JSON: {exc}")]
        return [Finding("V1.3", "#", "the input is not a JSON object")]
    if not isinstance(doc, dict):
        kind = {list: "array", str: "string", bool: "boolean", int: "number"}[type(doc)]
        return [Finding("V1.3", "#", f"the input is a JSON {kind}, not an object")]

    findings = header.top_level(doc)
    if findings:
        return _sorted(findings)

    with _deep_recursion():
        findings.extend(header.profile(doc))
        findings.extend(header.interface(doc))
        _Structure(findings).document(doc)
        if not findings:
            _Semantics(doc, findings).run()
    return _sorted(findings)
