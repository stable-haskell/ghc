# SPDX-License-Identifier: Apache-2.0
"""Build the derived fixtures of jstg2/fixtures/ from its real documents.

    python3 -m jstg2.make_fixtures          write the derived fixtures
    python3 -m jstg2.make_fixtures --check  exit 1 if a file on disk differs

The real documents pos.*.json are frontend output, byte for byte. Each file is
checked to be exactly its capture, whose sha256 CAPTURES records.
This program never runs the frontend and never changes them. PROVENANCE.json
says how they were made. Every other fixture is built here, so each mutation
can be reviewed in one place:

- RULE.neg.WHAT.EXT: a minimal mutation of one real document. It must give
  findings, all of rule RULE, except that removing a header key is also a V1.2
  finding at that key (refused_only_for). It stays canonical JSON unless RULE
  is V1.1, or V1.3 needs a non-object.
- RULE.pos.synthetic-WHAT.json: a valid mutation, for constructs the frontend
  does not produce here (ticks, profiling, rubbish, bignat, arg_reps) or
  boundaries. It must give no finding.
- INDEX.json: {rule: {"negative": [...], "positive": [...]}}. A real document is
  a positive for every rule whose construct it contains.

Generation stops with an error if any of these conditions fails.
"""

import copy
import hashlib
import json
import pathlib
import sys

from . import canonical, header
from .validate import validate

HERE = pathlib.Path(__file__).resolve().parent
ROOT = HERE.parent
FIXTURES = HERE / "fixtures"
V1_BUNDLE = ROOT / "patches" / "ghc" / "corpus" / "observed" / "bundle.txt"
R = canonical.rendering

C2 = "pos.C2Data-O1.json"
C4 = "pos.C4Rec-O0.json"
C4O1 = "pos.C4Rec-O1.json"
C5 = "pos.C5Unar-O1.json"
C6 = "pos.C6Xmod-O0.json"
F1 = "pos.F1Ffi-O1.json"
F2 = "pos.F2Lits-O1.json"
F3 = "pos.F3PrimCall-O1.json"
F4 = "pos.F4Vec-O1.json"

CORPUS = ["C1Prim", "C2Data", "C3Clos", "C4Rec", "C5Unar", "C6Xmod"]
FEATURES = ["F1Ffi", "F2Lits", "F3PrimCall", "F4Vec"]
RUNS = [
    {"flags": ["-O0", "-no-link"], "sources": [f"oracle/0002/corpus/{m}.hs" for m in CORPUS], "documents": [f"pos.{m}-O0.json" for m in CORPUS]},
    {"flags": ["-O1", "-no-link"], "sources": [f"oracle/0002/corpus/{m}.hs" for m in CORPUS], "documents": [f"pos.{m}-O1.json" for m in CORPUS]},
    {"flags": ["-O1", "-no-link"], "sources": [f"jstg2/fixtures/src/{m}.hs" for m in FEATURES], "documents": [f"pos.{m}-O1.json" for m in FEATURES]},
]
FRONTEND = {
    "binary": ".build/frontend/bin/ghc-jvm-frontend",
    "binary_sha256": "1821c0626e7e6ecead88eea1298c1acdcc85f39077ccf82e83d7bdf37591fcbf",
    "store_path": "/nix/store/w70i03aim3y24xfm5zr4yywvfi2inab3-ghc-jvm-frontend-0.1",
}
COMMAND = (
    "nix develop <repo> -c ghc-jvm-frontend --jstg-out OUT FLAGS... -outputdir OBJ SOURCES..., "
    "with SOURCES copied to a scratch directory; two runs per flag set gave identical bytes"
)
# sha256 of each document as the frontend wrote it.
CAPTURES = {
    "pos.C1Prim-O0.json": "4c687990e76ffd1bf3499c12e62127c2fafa1b95475c99a7347741a709c82bdc",
    "pos.C1Prim-O1.json": "786b0d672221b41a1da90fea9ca07d9dbaa8e1a1b532bf0cd453803c5cf29cce",
    "pos.C2Data-O0.json": "dc4f2c0a76e8d67a407a8b36ac5f04376e27976859e126c6b4e6700d722b2510",
    "pos.C2Data-O1.json": "c2089265743fbbb71b12039f4e51e9610b64890d86b477896c55555a01cf9c61",
    "pos.C3Clos-O0.json": "00783b0e833f5eb99828705e7739ec7aaaded1a91cd9e92975cc876f5b799cd5",
    "pos.C3Clos-O1.json": "094775e4785b82c8039bdef5d84472640b5c4e605030001c8c86524adec58e06",
    "pos.C4Rec-O0.json": "cfebe25c9f69e380cba2c0b1306654f05bc09ef9b3c1a68d5ed76351c3f3bf61",
    "pos.C4Rec-O1.json": "65111fa363ee3cbda343a22911730a5a364fc166cabc4b49bd1a93237931f492",
    "pos.C5Unar-O0.json": "41830e1c58bc5a759af6496d0acba82fc8c999916c96d32312e295c61352c41b",
    "pos.C5Unar-O1.json": "e750716bba0360aa1acb9b199a44c9f78c2af157f80caadfa016d391f953f3df",
    "pos.C6Xmod-O0.json": "a6c5b357719753df1f8caa2ef1480892f19368c023254b31cfd8d57fa2d9ba49",
    "pos.C6Xmod-O1.json": "32f0d33777e112b1da78a057657731ac6f3c25ad593b12eecd25aaf8083a3a57",
    "pos.F1Ffi-O1.json": "d191a54ddd783be688f0ee26a42cdd1737faa298c7b84b955638e27b5c61f206",
    "pos.F2Lits-O1.json": "805290523d5821357302b6c6ffa133bde7b6f8e7dc1b08a1e1b475b6bf4a0e71",
    "pos.F3PrimCall-O1.json": "e6c577efa4f354db0fe06335f7f56463b81a47789fd5cae0f0444a22c6e471f5",
    "pos.F4Vec-O1.json": "e38138b756ee045f4634e49cc1cd10001cca9e3f497a2090d3f11b9a3f7c676e",
}


def refused_only_for(rule, findings):
    """A negative is refused for its rule and no other. Removing a header key
    is also a V1.2 finding at that key (header.top_level), which is allowed."""
    if rule not in {f.rule for f in findings}:
        return False
    for finding in findings:
        if finding.rule == rule:
            continue
        key = finding.path[len("#/") :]
        if not (finding.rule == "V1.2" and finding.path.startswith("#/") and header.HEADER_RULES.get(key) == rule):
            return False
    return True


# --------------------------------------------------------------------------
# Tree helpers


def walk(value, path=()):
    """Every value with its path, parents before children, keys in canonical order."""
    yield path, value
    if isinstance(value, dict):
        for key in sorted(value):
            yield from walk(value[key], path + (key,))
    elif isinstance(value, list):
        for index, item in enumerate(value):
            yield from walk(item, path + (index,))


def first(tree, predicate):
    for _, node in walk(tree):
        if isinstance(node, dict) and predicate(node):
            return node
    raise LookupError("no node matches")


def bind(doc, name):
    """The top-level {binder, rhs} whose binder has this name."""
    for item in doc["bindings"]:
        for entry in item.get("binds", []):
            if entry["binder"]["id"]["name"] == name:
                return entry
    raise KeyError(name)


def item_index(doc, name):
    for index, item in enumerate(doc["bindings"]):
        binders = [item["binder"]] if item["kind"] == "string" else [b["binder"] for b in item["binds"]]
        if any(b["id"]["name"] == name for b in binders):
            return index
    raise KeyError(name)


def local(name, ordinal):
    return {"entity": "binding", "name": name, "ns": "v", "ord": ordinal}


def global_(unit, module, name):
    return {"entity": "binding", "module": module, "name": name, "ns": "v", "unit": unit}


def internal(unit, module, name, ordinal):
    return {"entity": "binding", "module": module, "name": name, "ns": "v", "ord": ordinal, "unit": unit}


def constructor(unit, module, name):
    return {"entity": "constructor", "module": module, "name": name, "ns": "d", "unit": unit}


def rename(tree, old, new):
    """Replace every occurrence of identity old inside tree by new."""
    wanted = R(old)
    count = 0

    def visit(container, key):
        nonlocal count
        value = container[key]
        if isinstance(value, dict):
            if "entity" in value and R(value) == wanted:
                container[key] = copy.deepcopy(new)
                count += 1
                return
            for k in list(value):
                visit(value, k)
        elif isinstance(value, list):
            for k in range(len(value)):
                visit(value, k)

    for key in list(tree) if isinstance(tree, dict) else range(len(tree)):
        visit(tree, key)
    if not count:
        raise LookupError(f"identity {wanted} does not occur")


def replace_once(data, old, new):
    if old not in data:
        raise LookupError(f"{old!r} does not occur")
    return data.replace(old, new, 1)


def by_id(entries):
    entries.sort(key=lambda entry: R(entry["id"]))


def swap_tup(doc):
    return bind(doc, "swapTup")["rhs"]


def pick_case(doc):
    return bind(doc, "pickSum")["rhs"]["body"]


def mix_lets(doc):
    """C6Xmod: the outer and inner non-recursive let of mix."""
    outer = bind(doc, "mix")["rhs"]["body"]["alts"][0]["rhs"]
    assert outer["e"] == "let" and outer["body"]["e"] == "let"
    return outer, outer["body"]


def vec_list(doc):
    for _, node in walk(doc["bindings"]):
        if isinstance(node, list):
            for index, item in enumerate(node):
                if isinstance(item, str) and item.startswith("vec:"):
                    return node, index
    raise LookupError("no vec representation")


# --------------------------------------------------------------------------
# Registry

NEGATIVES = []  # (name, rule, base, build(doc, data))
SYNTHETIC = []  # (name, rule, base, build(doc))


def negative(rule, what, base, ext="json"):
    def register(build):
        NEGATIVES.append((f"{rule}.neg.{what}.{ext}", rule, base, build))
        return build

    return register


def synthetic(rule, what, base):
    def register(build):
        SYNTHETIC.append((f"{rule}.pos.synthetic-{what}.json", rule, base, build))
        return build

    return register


# -- V1: document and encoding ---------------------------------------------


@negative("V1.1", "trailing-newline", C5)
def _(doc, data):
    return data + b"\n"


# Not JSON at all: `.bin`, so the repository's JSON check (make validate) does
# not read it as a broken JSON file.
@negative("V1.1", "byte-order-mark", C5, ext="bin")
def _(doc, data):
    return canonical.BOM + data


@negative("V1.1", "indented", C5)
def _(doc, data):
    return json.dumps(doc, indent=1, sort_keys=True, ensure_ascii=False).encode("utf-8")


@negative("V1.1", "unsorted-keys", C5)
def _(doc, data):
    return replace_once(data, b'"module":{"name":"C5Unar","unit":"main"}', b'"module":{"unit":"main","name":"C5Unar"}')


@negative("V1.1", "duplicate-key", C5)
def _(doc, data):
    return replace_once(data, b'"module":{"name":"C5Unar","unit":"main"}', b'"module":{"name":"C5Unar","name":"C5Unar","unit":"main"}')


@negative("V1.1", "escaped-letter", C5)
def _(doc, data):
    return replace_once(data, b'"name":"swapTup"', b'"name":"\\u0073wapTup"')


@negative("V1.1", "short-escape", C5)
def _(doc, data):
    return replace_once(data, b'"frontend":"ghc-jvm-frontend 0.1"', b'"frontend":"ghc-jvm-frontend\\/0.1"')


@negative("V1.1", "fraction", C5)
def _(doc, data):
    return replace_once(data, b'"rep_arity":2', b'"rep_arity":2.0')


@negative("V1.1", "null", C5)
def _(doc, data):
    return replace_once(data, b'"opt":"-O1"', b'"opt":null')


# Not UTF-8, so not JSON: `.bin`, as for byte-order-mark above.
@negative("V1.1", "invalid-utf8", C5, ext="bin")
def _(doc, data):
    return replace_once(data, b'"name":"swapTup"', b'"name":"swap\xffTup"')


@negative("V1.2", "version-2.0", C5)
def _(doc, data):
    doc["version"] = "2.0"


@negative("V1.2", "format-not-jstg", C5)
def _(doc, data):
    doc["format"] = "jstg-v1"


@negative("V1.2", "missing-version", C5)
def _(doc, data):
    del doc["version"]


@negative("V1.2", "unknown-top-level-key", C5)
def _(doc, data):
    doc["comment"] = "not a v2 key"


@synthetic("V1.2", "version-2-1", C5)
def _(doc):
    """Revision 2: the producer version; readers accept it and 2.0-draft."""
    doc["version"] = "2.1-draft"
    doc["profile"]["jstg_abi"] = "jstg-2.1-draft"


@negative("V1.3", "array", C5)
def _(doc, data):
    return [doc]


@negative("V1.3", "string", C5)
def _(doc, data):
    return "GHC-JVM-ADAPTER-BUNDLE-v0"


@negative("V1.3", "v1-bundle", C5, ext="txt")
def _(doc, data):
    return V1_BUNDLE.read_bytes()


# -- V2: header ------------------------------------------------------------


@negative("V2.1", "producer-missing-ghc", C5)
def _(doc, data):
    del doc["producer"]["ghc"]


@negative("V2.1", "producer-ghc-not-string", C5)
def _(doc, data):
    doc["producer"]["ghc"] = 914


@negative("V2.2", "empty-module-name", C5)
def _(doc, data):
    doc["module"]["name"] = ""


@negative("V2.2", "module-extra-key", C5)
def _(doc, data):
    doc["module"]["package"] = "main"


@negative("V2.3", "opt-flags-unsorted", C5)
def _(doc, data):
    flags = doc["opt_flags"]
    flags[0], flags[1] = flags[1], flags[0]


@negative("V2.3", "opt-flags-duplicate", C5)
def _(doc, data):
    doc["opt_flags"].insert(1, doc["opt_flags"][0])


@negative("V2.3", "opt-not-string", C5)
def _(doc, data):
    doc["opt"] = 1


@negative("V2.4", "unknown-feature", C5)
def _(doc, data):
    doc["requires"] = ["threads"]


@negative("V2.4", "requires-unsorted", F1)
def _(doc, data):
    label = first(doc["bindings"], lambda n: n.get("l") == "label")
    label.clear()
    label.update({"l": "rubbish", "reps": ["addr"]})
    doc["requires"] = ["rubbish", "ffi"]


@negative("V2.6", "missing-profile", C5)
def _(doc, data):
    del doc["profile"]


@negative("V2.6", "profile-extra-key", C5)
def _(doc, data):
    doc["profile"]["rts_abi"] = "ghc-jvm-rts-0.1-draft"


@negative("V2.6", "profile-missing-source-profile", C5)
def _(doc, data):
    del doc["profile"]["source_profile"]


@negative("V2.6", "jstg-abi-not-version", C5)
def _(doc, data):
    doc["profile"]["jstg_abi"] = "jstg-0.1-draft"


@negative("V2.6", "machine-model-not-jvm64", C5)
def _(doc, data):
    doc["profile"]["machine_model"] = "jvm32"


@negative("V2.6", "word-bits-not-64", C5)
def _(doc, data):
    doc["profile"]["word_bits"] = 32


@negative("V2.6", "word-bits-not-number", C5)
def _(doc, data):
    doc["profile"]["word_bits"] = "64"


@negative("V2.6", "profile-id-not-string", C5)
def _(doc, data):
    doc["profile"]["profile_id"] = 1


@negative("V2.6", "profile-not-object", C5)
def _(doc, data):
    doc["profile"] = ["jstg-2.0-draft"]


@negative("V2.7", "missing-interface", C5)
def _(doc, data):
    del doc["interface"]


@negative("V2.7", "interface-not-object", C5)
def _(doc, data):
    doc["interface"] = [doc["interface"]["hash"]]


@negative("V2.7", "interface-extra-key", C5)
def _(doc, data):
    doc["interface"]["unit"] = "main"


@negative("V2.7", "hash-uppercase", C5)
def _(doc, data):
    doc["interface"]["hash"] = doc["interface"]["hash"].upper().replace("0", "A")


@negative("V2.7", "hash-short", C5)
def _(doc, data):
    doc["interface"]["hash"] = doc["interface"]["hash"][:30]


@negative("V2.7", "import-extra-key", C5)
def _(doc, data):
    doc["interface"]["imports"] = [{"hash": doc["interface"]["hash"], "module": "A", "unit": "main"}]


@negative("V2.7", "import-module-empty", C5)
def _(doc, data):
    doc["interface"]["imports"] = [{"hash": doc["interface"]["hash"], "module": ""}]


@negative("V2.7", "imports-unsorted", C5)
def _(doc, data):
    h = doc["interface"]["hash"]
    doc["interface"]["imports"] = [{"hash": h, "module": "B"}, {"hash": h, "module": "A"}]


@negative("V2.7", "imports-duplicate", C5)
def _(doc, data):
    h = doc["interface"]["hash"]
    doc["interface"]["imports"] = [{"hash": h, "module": "A"}, {"hash": h, "module": "A"}]


def wrap_tick(doc, kind="source"):
    rhs = swap_tup(doc)
    rhs["body"] = {"body": rhs["body"], "e": "tick", "tick": kind}


def default_op_arg(doc):
    op = pick_case(doc)["alts"][0]["rhs"]
    assert op["e"] == "op" and op["args"][0]["var"] == local("us", 1)
    return op["args"][0]


def literal_alt_rhs(doc):
    alt = pick_case(doc)["alts"][1]
    assert alt["con"]["c"] == "lit" and alt["rhs"]["e"] == "lit"
    return alt["rhs"]["lit"]


@negative("V2.5", "undeclared-ffi", F1)
def _(doc, data):
    doc["requires"] = []


@negative("V2.5", "undeclared-prim-call", F3)
def _(doc, data):
    doc["requires"] = []


@negative("V2.5", "undeclared-vec", F4)
def _(doc, data):
    doc["requires"] = []


@negative("V2.5", "undeclared-ticks-expression", C5)
def _(doc, data):
    wrap_tick(doc)


@negative("V2.5", "undeclared-ticks-on-con", C5)
def _(doc, data):
    bind(doc, "$trModule3")["rhs"]["ticks"] = ["prof"]


@negative("V2.5", "undeclared-profiling", C5)
def _(doc, data):
    bind(doc, "$trModule3")["rhs"]["ccs"] = "singleton"


@negative("V2.5", "undeclared-rubbish", C5)
def _(doc, data):
    set_default_op_arg(doc, {"lit": {"l": "rubbish", "reps": ["word"]}})


@negative("V2.5", "undeclared-bignat", C5)
def _(doc, data):
    literal_alt_rhs(doc)["type"] = "bignat"


@negative("V2.5", "undeclared-ffi-label", C5)
def _(doc, data):
    set_default_op_arg(doc, {"lit": {"l": "label", "name": "getpid", "what": "function"}})


@negative("V2.5", "extra-feature", C5)
def _(doc, data):
    doc["requires"] = ["ticks"]


def set_default_op_arg(doc, arg):
    default_op_arg(doc)
    pick_case(doc)["alts"][0]["rhs"]["args"][0] = arg


@synthetic("V2.5", "ticks-profiling-rubbish-bignat", C5)
def _(doc):
    wrap_tick(doc)
    con = bind(doc, "$trModule3")["rhs"]
    con["ticks"] = ["prof"]
    con["ccs"] = "singleton"
    set_default_op_arg(doc, {"lit": {"l": "rubbish", "reps": ["word"]}})
    literal_alt_rhs(doc)["type"] = "bignat"
    doc["requires"] = ["bignat", "profiling", "rubbish", "ticks"]


@synthetic("V2.5", "label-only-ffi", C5)
def _(doc):
    set_default_op_arg(doc, {"lit": {"l": "label", "name": "getpid", "what": "function"}})
    doc["requires"] = ["ffi"]


# -- V3: identities ----------------------------------------------------------


@negative("V3.1", "parent-on-value", C5)
def _(doc, data):
    swap_tup(doc)["body"]["args"][0]["var"]["parent"] = "T"


@negative("V3.1", "unknown-namespace", C5)
def _(doc, data):
    swap_tup(doc)["body"]["con"]["ns"] = "x"


@negative("V3.1", "ordinal-not-number", C5)
def _(doc, data):
    swap_tup(doc)["args"][0]["id"]["ord"] = "0"


@negative("V3.1", "field-without-parent", F2)
def _(doc, data):
    ident = first(doc["bindings"], lambda n: "binder" in n and n["binder"]["id"]["ns"] == "f")["binder"]["id"]
    del ident["parent"]


@negative("V3.2", "binder-in-other-module", C5)
def _(doc, data):
    bind(doc, "pickSum")["binder"]["id"]["module"] = "C5Other"


@negative("V3.2", "colon-main-wrong-name", C5)
def _(doc, data):
    """Module :Main is not enough: the root-main exception is name main only."""
    bind(doc, "pickSum")["binder"]["id"]["module"] = ":Main"


@synthetic("V3.2", "root-main", "pos.C1Prim-O0.json")
def _(doc):
    """Frontend :Main.main lives in the main module's document (Hello V3.2)."""
    clone = copy.deepcopy(bind(doc, "addPrim"))
    ident = clone["binder"]["id"]
    ident["module"] = ":Main"
    ident["name"] = "main"
    ident.pop("ord", None)
    doc["bindings"].append({"binds": [clone], "kind": "bind", "rec": False})


@negative("V3.2", "binders-equal", C5)
def _(doc, data):
    bind(doc, "pickSum")["binder"]["id"]["name"] = "swapTup"


@negative("V3.2", "local-identity-at-top-level", C5)
def _(doc, data):
    bind(doc, "pickSum")["binder"]["id"] = local("pickSum", 0)


@synthetic("V3.3", "shared-internal-name", C6)
def _(doc):
    rename(doc, internal("main", "C6Xmod", "$trModule1", 0), internal("main", "C6Xmod", "$trModule3", 1))


@negative("V3.3", "internal-ordinal-gap", C6)
def _(doc, data):
    rename(doc, internal("main", "C6Xmod", "$trModule2", 0), internal("main", "C6Xmod", "$trModule2", 1))


@negative("V3.3", "internal-ordinals-against-document-order", C6)
def _(doc, data):
    rename(doc, internal("main", "C6Xmod", "$trModule3", 0), internal("main", "C6Xmod", "$trModule3", 1))
    rename(doc, internal("main", "C6Xmod", "$trModule1", 0), internal("main", "C6Xmod", "$trModule3", 0))


@negative("V3.4", "merged-local-binders", C4)
def _(doc, data):
    """Goal 0022 N8: odd's k#0 and even's k#1 in parity become one identity."""
    group = bind(doc, "parity")["rhs"]["body"]
    assert group["e"] == "let-no-escape"
    even = next(b for b in group["binds"] if b["binder"]["id"]["name"] == "even")
    rename(even["rhs"], local("k", 1), local("k", 0))


@negative("V3.4", "ordinal-gap", C5)
def _(doc, data):
    binder = pick_case(doc)["binder"]["id"]
    assert binder == local("tag", 0)
    binder["ord"] = 1


@negative("V3.4", "pre-order-swapped", C4)
def _(doc, data):
    group = bind(doc, "parity")["rhs"]["body"]
    odd = next(b for b in group["binds"] if b["binder"]["id"]["name"] == "odd")
    rename(odd["rhs"], local("parity_sat", 0), local("parity_sat", 99))
    rename(odd["rhs"], local("parity_sat", 1), local("parity_sat", 0))
    rename(odd["rhs"], local("parity_sat", 99), local("parity_sat", 1))


@negative("V3.4", "global-identity-as-local-binder", C5)
def _(doc, data):
    swap_tup(doc)["args"][0]["id"] = global_("main", "C5Unar", "us")


# -- V4: resolution ----------------------------------------------------------


@negative("V4.1", "local-out-of-scope", C4)
def _(doc, data):
    app = first(bind(doc, "fac")["rhs"], lambda n: n.get("e") == "app" and n["fun"].get("name") == "*")
    assert app["args"][2]["var"] == local("fac_sat", 0)
    app["args"][2]["var"] = local("fac_sat", 1)


@negative("V4.1", "binder-of-another-alternative", C2)
def _(doc, data):
    case = bind(doc, "$wsize")["rhs"]["body"]
    assert case["alts"][1]["binders"][0]["id"] == local("bx", 0) and case["alts"][0]["rhs"]["e"] == "lit"
    case["alts"][0]["rhs"] = {"args": [], "e": "app", "fun": local("bx", 0)}


@negative("V4.1", "case-binder-in-scrutinee", C5)
def _(doc, data):
    pick_case(doc)["scrut"]["fun"] = local("tag", 0)


@negative("V4.1", "non-recursive-let-self-reference", C6)
def _(doc, data):
    _, inner = mix_lets(doc)
    inner["binds"][0]["rhs"]["args"][0]["var"] = local("mix_sat", 1)


@negative("V4.1", "unlisted-external", C6)
def _(doc, data):
    _, inner = mix_lets(doc)
    inner["body"]["args"].append({"var": global_("ghc-internal", "GHC.Internal.Num", "$fNumInt")})


@negative("V4.1", "own-module-not-a-binder", C6)
def _(doc, data):
    _, inner = mix_lets(doc)
    inner["body"]["args"].append({"var": global_("main", "C6Xmod", "nothing")})


@negative("V4.1", "constructor-identity-as-argument", C5)
def _(doc, data):
    swap_tup(doc)["body"]["args"][0]["var"] = constructor("ghc-internal", "GHC.Internal.Types", "(#,#)")


def nested_closure_with_free(doc):
    return first(bind(doc, "parity")["rhs"]["body"], lambda n: n.get("kind") == "closure" and n["free"])


@negative("V4.2", "free-duplicate", C4)
def _(doc, data):
    closure = nested_closure_with_free(doc)
    closure["free"].append(copy.deepcopy(closure["free"][0]))


@negative("V4.2", "global-in-free", C4)
def _(doc, data):
    nested_closure_with_free(doc)["free"].append(global_("main", "C4Rec", "fac"))


@negative("V4.2", "top-level-closure-free", C5)
def _(doc, data):
    swap_tup(doc)["free"] = [global_("main", "C5Unar", "swapTup")]


@negative("V4.2", "constructor-in-free", C5)
def _(doc, data):
    swap_tup(doc)["free"] = [constructor("ghc-internal", "GHC.Internal.Types", "(#,#)")]


def external(ident):
    return {"arity": 0, "details": "other", "id": ident, "lf": "absent", "reps": ["lifted"]}


@negative("V4.3", "externals-unsorted", C6)
def _(doc, data):
    doc["externals"].reverse()


@negative("V4.3", "external-twice", C6)
def _(doc, data):
    doc["externals"].insert(1, copy.deepcopy(doc["externals"][0]))


@negative("V4.3", "unused-external", C6)
def _(doc, data):
    doc["externals"].append(external(global_("ghc-internal", "GHC.Internal.Num", "negate")))
    by_id(doc["externals"])


@negative("V4.3", "external-in-own-module", C6)
def _(doc, data):
    doc["externals"].append(external(global_("main", "C6Xmod", "mix")))
    by_id(doc["externals"])


@negative("V4.3", "local-identity-in-externals", C6)
def _(doc, data):
    doc["externals"].append(external(local("n", 0)))


# -- V5: bindings ------------------------------------------------------------


@negative("V5.1", "non-recursive-group-with-two-binds", C5)
def _(doc, data):
    i, j = item_index(doc, "swapTup"), item_index(doc, "pickSum")
    assert j == i + 1
    doc["bindings"][i]["binds"] += doc["bindings"][j]["binds"]
    del doc["bindings"][j]


@negative("V5.1", "string-bytes-uppercase", C5)
def _(doc, data):
    item = doc["bindings"][item_index(doc, "$trModule2")]
    item["bytes"] = item["bytes"].upper()


@negative("V5.1", "string-bytes-odd-length", C5)
def _(doc, data):
    item = doc["bindings"][item_index(doc, "$trModule2")]
    item["bytes"] = item["bytes"][:-1]


@negative("V5.1", "unknown-item-kind", C5)
def _(doc, data):
    doc["bindings"][item_index(doc, "swapTup")]["kind"] = "data"


@negative("V5.2", "top-binder-missing-exported", C5)
def _(doc, data):
    del bind(doc, "pickSum")["binder"]["exported"]


@negative("V5.2", "local-binder-extra-key", C5)
def _(doc, data):
    swap_tup(doc)["args"][0]["exported"] = False


@negative("V5.2", "local-binder-missing-reps", C5)
def _(doc, data):
    del swap_tup(doc)["args"][0]["reps"]


@negative("V5.3", "unknown-update-flag", C5)
def _(doc, data):
    swap_tup(doc)["update"] = "lazy"


@negative("V5.3", "closure-missing-free", C5)
def _(doc, data):
    del swap_tup(doc)["free"]


@negative("V5.3", "unknown-cost-centre-stack", C5)
def _(doc, data):
    swap_tup(doc)["ccs"] = "overhead"


@negative("V5.3", "unknown-right-hand-side-kind", C5)
def _(doc, data):
    swap_tup(doc)["kind"] = "thunk"


@negative("V5.4", "empty-ticks", C5)
def _(doc, data):
    bind(doc, "$trModule3")["rhs"]["ticks"] = []


@negative("V5.4", "unknown-tick-kind", C5)
def _(doc, data):
    bind(doc, "$trModule3")["rhs"]["ticks"] = ["cost-centre"]


@negative("V5.4", "con-missing-ccs", C5)
def _(doc, data):
    del bind(doc, "$trModule3")["rhs"]["ccs"]


@negative("V5.4", "con-is-a-binding-identity", C5)
def _(doc, data):
    bind(doc, "$trModule3")["rhs"]["con"] = global_("main", "C5Unar", "swapTup")


# -- V6: expressions ---------------------------------------------------------


@negative("V6.1", "app-with-extra-key", C5)
def _(doc, data):
    pick_case(doc)["scrut"]["arg_reps"] = []


@negative("V6.1", "unknown-expression", C5)
def _(doc, data):
    pick_case(doc)["scrut"] = {"e": "var", "var": local("us", 0)}


@negative("V6.1", "unknown-tick-kind", C5)
def _(doc, data):
    wrap_tick(doc, "cost-centre")


@negative("V6.1", "con-expression-missing-arg-reps", C5)
def _(doc, data):
    del swap_tup(doc)["body"]["arg_reps"]


@negative("V6.1", "con-expression-with-binding-identity", C5)
def _(doc, data):
    swap_tup(doc)["body"]["con"] = global_("main", "C5Unar", "pickSum")


@negative("V6.2", "arg-reps-one-per-argument", C5)
def _(doc, data):
    """Governor correction: arg_reps is always empty, even with one element per argument."""
    swap_tup(doc)["body"]["arg_reps"] = [["int"], ["int"]]


@negative("V6.2", "arg-reps-single", C5)
def _(doc, data):
    swap_tup(doc)["body"]["arg_reps"] = [["int"]]


@negative("V6.2", "arg-reps-not-array", C5)
def _(doc, data):
    swap_tup(doc)["body"]["arg_reps"] = "int"


def foreign(doc, target):
    return first(doc["bindings"], lambda n: n.get("k") == "foreign" and n["target"] == target)


@negative("V6.3", "foreign-unknown-convention", F1)
def _(doc, data):
    foreign(doc, "static")["conv"] = "cdecl"


@negative("V6.3", "static-foreign-missing-label", F1)
def _(doc, data):
    del foreign(doc, "static")["label"]


@negative("V6.3", "dynamic-foreign-with-label", F1)
def _(doc, data):
    foreign(doc, "dynamic")["label"] = "abs"


@negative("V6.3", "primop-empty-name", C5)
def _(doc, data):
    pick_case(doc)["alts"][0]["rhs"]["op"]["name"] = ""


@negative("V6.3", "primcall-missing-unit", F3)
def _(doc, data):
    del first(doc["bindings"], lambda n: n.get("k") == "primcall")["unit"]


@negative("V6.4", "default-not-first", C5)
def _(doc, data):
    pick_case(doc)["alts"].reverse()


@negative("V6.4", "two-defaults", C5)
def _(doc, data):
    pick_case(doc)["alts"][1]["con"] = {"c": "default"}


@negative("V6.4", "binders-on-literal-alternative", C5)
def _(doc, data):
    pick_case(doc)["alts"][1]["binders"] = [{"id": local("junk", 0), "reps": ["int"]}]


@negative("V6.4", "binders-on-default-alternative", C5)
def _(doc, data):
    pick_case(doc)["alts"][0]["binders"] = [{"id": local("junk", 0), "reps": ["int"]}]


@negative("V6.4", "data-alternative-under-prim", C5)
def _(doc, data):
    pick_case(doc)["alts"][1]["con"] = {"c": "data", "con": constructor("ghc-internal", "GHC.Internal.Types", "(#,#)")}


@negative("V6.4", "constructor-of-another-tycon", C6)
def _(doc, data):
    alt = bind(doc, "mix")["rhs"]["body"]["alts"][0]
    assert alt["con"]["con"]["name"] == "I#"
    alt["con"]["con"] = constructor("ghc-internal", "GHC.Internal.Types", "D#")


@negative("V6.4", "empty-alternatives", C5)
def _(doc, data):
    pick_case(doc)["alts"] = []


@negative("V6.4", "empty-alternatives-2-1", C5)
def _(doc, data):
    """SHOW-A1 SDA-4: the 2.1 empty-alts refusal (the existing negative is 2.0-draft)."""
    doc["version"] = "2.1-draft"
    doc["profile"]["jstg_abi"] = "jstg-2.1-draft"
    pick_case(doc)["alts"] = []


# -- SHOW-A1 (Revision 3): empty-alts positives and V6.4' negatives ---------
# Binder reps always equal the callee's type_reps, as the D4 binder rule
# requires; the validator does not check that equality (Admission V6.4'b
# does), but the fixtures stay truthful so no positive encodes a refused shape.


def _bump_2_2(doc):
    doc["version"] = "2.2-draft"
    doc["profile"]["jstg_abi"] = "jstg-2.2-draft"


def _empty_case(fun, args, binder_reps, alt_type):
    return {
        "e": "case",
        "scrut": {"e": "app", "fun": fun, "args": args},
        "binder": {"id": local("$jvm_empty_case", 0), "reps": binder_reps},
        "alt_type": alt_type,
        "alts": [],
    }


def _c5_vars():
    return [{"var": local("us", 0)}, {"var": local("us", 1)}]


def _c5_picksum_site(doc):
    """A truthful 1-lane site in swapTup over pickSum ([int], prim)."""
    bind(doc, "swapTup")["rhs"]["body"] = _empty_case(
        global_("main", "C5Unar", "pickSum"), _c5_vars(), ["int"], {"t": "prim", "rep": "int"}
    )


def _c5_swaptup_site(doc):
    """A truthful 2-lane site in pickSum over swapTup ([int, int], multi)."""
    bind(doc, "pickSum")["rhs"]["body"] = _empty_case(
        global_("main", "C5Unar", "swapTup"), _c5_vars(), ["int", "int"], {"t": "multi", "arity": 2}
    )


@synthetic("V6.4", "empty-alts-prim", C5)
def _(doc):
    """SHOW-A1: the 2.2 prim empty-alts positive (a 1-lane Show-shaped site)."""
    _bump_2_2(doc)
    bind(doc, "pickSum")["rhs"]["dead_end"] = True
    _c5_picksum_site(doc)


@synthetic("V6.4", "empty-alts-multi", C5)
def _(doc):
    """SHOW-A1: the 2.2 multi empty-alts positive (2 lanes, SA1-1)."""
    _bump_2_2(doc)
    bind(doc, "swapTup")["rhs"]["dead_end"] = True
    _c5_swaptup_site(doc)


@synthetic("V6.4", "empty-alts-two-bindings", C5)
def _(doc):
    """SHOW-A1 SDR-1: two bindings each reconstruct one site (both ord 0)."""
    _bump_2_2(doc)
    bind(doc, "pickSum")["rhs"]["dead_end"] = True
    bind(doc, "swapTup")["rhs"]["dead_end"] = True
    _c5_picksum_site(doc)
    _c5_swaptup_site(doc)


@negative("V6.4", "empty-alts-multi-arity", C5)
def _(doc, data):
    """SHOW-A1 V6.4'a: multi arity 3 over 2 binder lanes."""
    _bump_2_2(doc)
    bind(doc, "swapTup")["rhs"]["dead_end"] = True
    bind(doc, "pickSum")["rhs"]["body"] = _empty_case(
        global_("main", "C5Unar", "swapTup"), _c5_vars(), ["int", "int"], {"t": "multi", "arity": 3}
    )


@negative("V6.4", "empty-alts-word-typed-poly", C5)
def _(doc, data):
    """SHOW-A1 V6.4'a/SDA-8: a 1-lane word site typed poly, not prim."""
    _bump_2_2(doc)
    bind(doc, "pickSum")["rhs"]["dead_end"] = True
    bind(doc, "swapTup")["rhs"]["body"] = _empty_case(
        global_("main", "C5Unar", "pickSum"), _c5_vars(), ["word"], {"t": "poly"}
    )


@negative("V6.4", "empty-alts-unlifted-typed-poly", C5)
def _(doc, data):
    """SHOW-A1 V6.4'a/SDA-8: a single unlifted lane typed poly, not prim."""
    _bump_2_2(doc)
    bind(doc, "pickSum")["rhs"]["dead_end"] = True
    bind(doc, "swapTup")["rhs"]["body"] = _empty_case(
        global_("main", "C5Unar", "pickSum"), _c5_vars(), ["unlifted"], {"t": "poly"}
    )


@negative("V6.4", "empty-alts-missing-fact", C5)
def _(doc, data):
    """SHOW-A1 V6.4'd (ii): an intra-doc callee without dead_end."""
    _bump_2_2(doc)
    _c5_picksum_site(doc)


@negative("V6.4", "empty-alts-missing-external-fact", C6)
def _(doc, data):
    """SHOW-A1 V6.4'd (iii): an external callee without dead_end in externals[]."""
    _bump_2_2(doc)
    _, inner = mix_lets(doc)
    inner["body"] = {
        "e": "case",
        "scrut": inner["body"],
        "binder": {"id": local("$jvm_empty_case", 0), "reps": ["lifted"]},
        "alt_type": {"t": "poly"},
        "alts": [],
    }


@negative("V6.4", "empty-alts-dead-end-on-thunk", "pos.C3Clos-O1.json")
def _(doc, data):
    """SHOW-A1 V6.4'd (i): dead_end on a top-level thunk."""
    _bump_2_2(doc)
    bind(doc, "usePap")["rhs"]["dead_end"] = True


@negative("V6.4", "empty-alts-dead-end-on-let-closure", "pos.C3Clos-O1.json")
def _(doc, data):
    """SHOW-A1 V6.4'd (i): dead_end on a let-bound reentrant closure."""
    _bump_2_2(doc)
    for _, node in walk(doc["bindings"]):
        rhs = node.get("rhs") if isinstance(node, dict) else None
        if (
            isinstance(rhs, dict)
            and rhs.get("kind") == "closure"
            and node["binder"]["id"].get("name") == "capture_sat"
            and rhs.get("update") == "reentrant"
        ):
            rhs["dead_end"] = True
            return
    raise LookupError("no let-bound reentrant capture_sat closure")


@negative("V6.4", "empty-alts-dead-end-on-absent-external", C6)
def _(doc, data):
    """SHOW-A1 V6.4'd (i): dead_end on an externals[] entry with lf absent."""
    _bump_2_2(doc)
    assert doc["externals"][0]["lf"] == "absent"
    doc["externals"][0]["dead_end"] = True


@negative("V6.4", "dead-end-on-2-1", C5)
def _(doc, data):
    """SHOW-A1 V6.4'c/SDA-3: dead_end present on a 2.1-draft document."""
    doc["version"] = "2.1-draft"
    doc["profile"]["jstg_abi"] = "jstg-2.1-draft"
    bind(doc, "swapTup")["rhs"]["dead_end"] = True


@negative("V3.4", "empty-case-ordinal-second-binding", C5)
def _(doc, data):
    """SHOW-A1 SDR-1: the second binding's first site is ord 0, not 1."""
    _bump_2_2(doc)
    bind(doc, "pickSum")["rhs"]["dead_end"] = True
    bind(doc, "swapTup")["rhs"]["dead_end"] = True
    _c5_picksum_site(doc)
    site = _empty_case(global_("main", "C5Unar", "swapTup"), _c5_vars(), ["int", "int"], {"t": "multi", "arity": 2})
    site["binder"]["id"]["ord"] = 1
    bind(doc, "pickSum")["rhs"]["body"] = site


@negative("V6.4", "unknown-alternative-type", C5)
def _(doc, data):
    pick_case(doc)["alt_type"] = {"t": "unboxed"}


@negative("V6.5", "non-recursive-let-with-two-binds", C6)
def _(doc, data):
    outer, inner = mix_lets(doc)
    outer["binds"] += inner["binds"]
    outer["body"] = inner["body"]


@negative("V6.5", "let-with-no-binds", C6)
def _(doc, data):
    outer, _ = mix_lets(doc)
    outer["binds"] = []


# -- V6.6: result type constructors (Revision 2) -------------------------------


def first_op(doc):
    return first(doc["bindings"], lambda n: n.get("e") == "op")


def tycon_id(unit, module, name):
    return {"entity": "tycon", "module": module, "name": name, "ns": "t", "unit": unit}


def tagtoenum_site(doc, tycon_name):
    """The first primop as a tagToEnum# site naming tycon_name: one argument, lifted result."""
    site = first_op(doc)
    assert site["op"]["k"] == "primop"
    site["op"] = {"k": "primop", "name": "tagToEnum#"}
    site["args"] = site["args"][:1]
    site["result_reps"] = ["lifted"]
    site["result_tycon"] = copy.deepcopy(table_entry(doc["tycons"], tycon_name)["id"])
    return site


@synthetic("V6.6", "tagtoenum-bool", C4O1)
def _(doc):
    """A tagToEnum# @Bool site: one variable argument, lifted result."""
    tagtoenum_site(doc, "Bool")


@synthetic("V6.6", "tagtoenum-tag-0", C4O1)
def _(doc):
    tagtoenum_site(doc, "Bool")["args"] = [{"lit": {"l": "number", "type": "int", "value": "0"}}]


@synthetic("V6.6", "tagtoenum-tag-1", C4O1)
def _(doc):
    """t = n-1 for Bool (n = 2)."""
    tagtoenum_site(doc, "Bool")["args"] = [{"lit": {"l": "number", "type": "int", "value": "1"}}]


@synthetic("V6.6", "tagtoenum-tag-2", C4O1)
def _(doc):
    """t = n is out of range but NOT a validator refusal: the failure is runtime-only."""
    tagtoenum_site(doc, "Bool")["args"] = [{"lit": {"l": "number", "type": "int", "value": "2"}}]


@synthetic("V6.6", "tagtoenum-tag-neg1", C4O1)
def _(doc):
    """t = -1 is out of range but NOT a validator refusal."""
    tagtoenum_site(doc, "Bool")["args"] = [{"lit": {"l": "number", "type": "int", "value": "-1"}}]


@synthetic("V6.6", "tagtoenum-unit", C4O1)
def _(doc):
    """tagToEnum# @(): unit is an enumeration; its entries are added sorted."""
    unit = tycon_id("ghc-internal", "GHC.Internal.Types", "()")
    one = constructor("ghc-internal", "GHC.Internal.Types", "()")
    doc["tycons"].append({"constructors": [{"id": copy.deepcopy(one), "tag": 1}], "id": copy.deepcopy(unit)})
    by_id(doc["tycons"])
    doc["constructors"].append(
        {"field_reps": [], "id": copy.deepcopy(one), "rep_arity": 0, "tag": 1, "tycon": copy.deepcopy(unit)}
    )
    by_id(doc["constructors"])
    site = first_op(doc)
    site["op"] = {"k": "primop", "name": "tagToEnum#"}
    site["args"] = site["args"][:1]
    site["result_reps"] = ["lifted"]
    site["result_tycon"] = unit


@negative("V6.6", "tagtoenum-missing-field", C4O1)
def _(doc, data):
    """M4: a pre-Revision-2 tagToEnum# site has no field (it keeps two args and int reps)."""
    site = first_op(doc)
    assert site["op"]["k"] == "primop"
    site["op"] = {"k": "primop", "name": "tagToEnum#"}


@negative("V6.6", "raise-at-bool-field-present", C4O1)
def _(doc, data):
    """R1: raise# e :: Bool has an enumeration result type but takes no field."""
    site = first_op(doc)
    assert site["op"]["k"] == "primop"
    site["op"] = {"k": "primop", "name": "raise#"}
    site["result_tycon"] = copy.deepcopy(table_entry(doc["tycons"], "Bool")["id"])


@negative("V6.6", "field-on-non-enum-primop", C4O1)
def _(doc, data):
    """M3: the field on a primop outside the closed list."""
    first_op(doc)["result_tycon"] = copy.deepcopy(table_entry(doc["tycons"], "Bool")["id"])


@negative("V6.6", "non-enumeration-tycon", C4O1)
def _(doc, data):
    """M5: Int is not an enumeration (I# takes a field)."""
    tagtoenum_site(doc, "Int")


@negative("V6.6", "result-tycon-empty", C4O1)
def _(doc, data):
    """n >= 1: a tycon listing no constructors is not an enumeration."""
    doc["tycons"].append({"constructors": [], "id": tycon_id("base", "Data.Void", "Void")})
    by_id(doc["tycons"])
    tagtoenum_site(doc, "Void")


@negative("V6.6", "tagtoenum-two-args", C4O1)
def _(doc, data):
    """R8: a tagToEnum# site takes exactly one argument."""
    site = first_op(doc)
    assert site["op"]["k"] == "primop" and len(site["args"]) == 2
    site["op"] = {"k": "primop", "name": "tagToEnum#"}
    site["result_reps"] = ["lifted"]
    site["result_tycon"] = copy.deepcopy(table_entry(doc["tycons"], "Bool")["id"])


@negative("V6.6", "tagtoenum-result-reps-int", C4O1)
def _(doc, data):
    """R8: a tagToEnum# site returns lifted."""
    tagtoenum_site(doc, "Bool")["result_reps"] = ["int"]


@negative("V6.6", "field-on-foreign-op", F1)
def _(doc, data):
    assert first_op(doc)["op"]["k"] == "foreign"
    first_op(doc)["result_tycon"] = copy.deepcopy(table_entry(doc["tycons"], "Int")["id"])


@negative("V6.6", "field-on-primcall-op", F3)
def _(doc, data):
    assert first_op(doc)["op"]["k"] == "primcall"
    first_op(doc)["result_tycon"] = copy.deepcopy(table_entry(doc["tycons"], "Module")["id"])


# -- V-opt: 2.3-draft optimization facts (Revision 4, W22A) -------------------

# Token enums are structural (schemas/jstg-v2.schema.json); the semantic
# V-opt rule owns the version gate, the closure-only placement, and the
# per-argument arity match, mirroring Reader.java.


def _bump_2_3(doc):
    doc["version"] = "2.3-draft"
    doc["profile"]["jstg_abi"] = "jstg-2.3-draft"


@synthetic("V-opt", "opt-facts", C5)
def _(doc):
    """W22A: well-formed 2.3-draft facts on closure and con entries."""
    _bump_2_3(doc)
    entry = bind(doc, "swapTup")
    assert entry["rhs"]["kind"] == "closure" and len(entry["rhs"]["args"]) == 2
    entry["tag_sig"] = "whnf"
    entry["one_shot"] = [True, False]
    entry["strictness"] = ["S", "L"]
    entry["cpr"] = "flat_con"
    con = bind(doc, "$trModule3")
    assert con["rhs"]["kind"] == "con"
    con["tag_sig"] = "con_tag_1"


@negative("V-opt", "opt-facts-on-2-2", C5)
def _(doc, data):
    """W22A: facts need 2.3-draft; the 2.2 base refuses them."""
    bind(doc, "swapTup")["tag_sig"] = "whnf"


@negative("V-opt", "opt-facts-arity", C5)
def _(doc, data):
    """W22A: one_shot length must match the closure argument count."""
    _bump_2_3(doc)
    entry = bind(doc, "swapTup")
    assert entry["rhs"]["kind"] == "closure" and len(entry["rhs"]["args"]) == 2
    entry["one_shot"] = [True]
    entry["strictness"] = ["S", "L"]


@negative("V-opt", "opt-facts-con-one-shot", C5)
def _(doc, data):
    """W22A: one_shot rides closures only, never a constructor RHS."""
    _bump_2_3(doc)
    con = bind(doc, "$trModule3")
    assert con["rhs"]["kind"] == "con"
    con["one_shot"] = [True]


# -- V7: arguments and literals ----------------------------------------------


@negative("V7.1", "argument-with-var-and-lit", C5)
def _(doc, data):
    swap_tup(doc)["body"]["args"][0]["lit"] = {"l": "null-addr"}


@negative("V7.1", "argument-unknown-key", C5)
def _(doc, data):
    args = swap_tup(doc)["body"]["args"]
    args[0] = {"val": args[0]["var"]}


@negative("V7.1", "argument-empty", C5)
def _(doc, data):
    swap_tup(doc)["body"]["args"][0] = {}


def number(doc, kind):
    return first(doc["bindings"], lambda n: n.get("l") == "number" and n["type"] == kind)


@synthetic("V7.2", "boundaries", F2)
def _(doc):
    number(doc, "int")["value"] = "-9223372036854775808"
    number(doc, "int8")["value"] = "-128"
    number(doc, "word8")["value"] = "255"
    number(doc, "word")["value"] = "18446744073709551615"
    number(doc, "word64")["value"] = "18446744073709551615"
    first(doc["bindings"], lambda n: n.get("l") == "char")["value"] = "1114111"


@negative("V7.2", "int8-out-of-range", F2)
def _(doc, data):
    number(doc, "int8")["value"] = "128"


@negative("V7.2", "word8-out-of-range", F2)
def _(doc, data):
    number(doc, "word8")["value"] = "256"


@negative("V7.2", "word-negative", F2)
def _(doc, data):
    number(doc, "word")["value"] = "-1"


@negative("V7.2", "int-overflow", C5)
def _(doc, data):
    literal_alt_rhs(doc)["value"] = "9223372036854775808"


@negative("V7.2", "int-underflow", C5)
def _(doc, data):
    literal_alt_rhs(doc)["value"] = "-9223372036854775809"


@negative("V7.2", "char-not-a-code-point", F2)
def _(doc, data):
    first(doc["bindings"], lambda n: n.get("l") == "char")["value"] = "1114112"


@negative("V7.2", "number-leading-zero", C5)
def _(doc, data):
    literal_alt_rhs(doc)["value"] = "02"


@negative("V7.2", "float-bits-length", F2)
def _(doc, data):
    lit = first(doc["bindings"], lambda n: n.get("l") == "float")
    lit["bits"] = lit["bits"][:7]


@negative("V7.2", "unknown-literal-kind", C5)
def _(doc, data):
    literal_alt_rhs(doc)["l"] = "integer"


# -- V8: representations -----------------------------------------------------


@negative("V8.1", "unknown-rep", C5)
def _(doc, data):
    swap_tup(doc)["args"][0]["reps"] = ["int128"]


@negative("V8.1", "reps-not-array", C5)
def _(doc, data):
    swap_tup(doc)["type_reps"] = "int"


@negative("V8.1", "prim-alternative-rep", C5)
def _(doc, data):
    pick_case(doc)["alt_type"]["rep"] = "ptr"


@negative("V8.1", "vec-count-leading-zero", F4)
def _(doc, data):
    node, index = vec_list(doc)
    node[index] = "vec:02:double"


@negative("V8.1", "vec-unknown-element", F4)
def _(doc, data):
    node, index = vec_list(doc)
    node[index] = "vec:2:bool"


# -- V9: tables ---------------------------------------------------------------


def table_entry(entries, name):
    return next(entry for entry in entries if entry["id"]["name"] == name)


@negative("V9.1", "constructors-unsorted", C5)
def _(doc, data):
    table = doc["constructors"]
    table[0], table[1] = table[1], table[0]


@negative("V9.1", "constructor-twice", C5)
def _(doc, data):
    doc["constructors"].insert(1, copy.deepcopy(doc["constructors"][1]))


@negative("V9.1", "used-constructor-missing", C5)
def _(doc, data):
    doc["constructors"].remove(table_entry(doc["constructors"], "TrNameS"))


@negative("V9.1", "tag-zero", C5)
def _(doc, data):
    table_entry(doc["constructors"], "Module")["tag"] = 0


@negative("V9.1", "field-reps-and-unboxed", C5)
def _(doc, data):
    table_entry(doc["constructors"], "Module")["unboxed"] = "tuple"


@negative("V9.1", "used-local-con-constructor-missing", C4)
def _(doc, data):
    """IS occurs only in let-bound con right-hand sides of parity and fac."""
    doc["constructors"].remove(table_entry(doc["constructors"], "IS"))


@negative("V9.1", "tycon-listing-binding-identity", C5)
def _(doc, data):
    """Governor correction: a tycons listing needs no entry, but its id is a constructor identity."""
    listing = table_entry(doc["tycons"], "TrName")["constructors"][1]
    listing["id"] = global_("ghc-internal", "GHC.Internal.Types", "TrNameD")


@negative("V9.1", "result-tycon-constructor-missing", C4O1)
def _(doc, data):
    """Revision 2: every constructor of a result_tycon-named tycon needs an entry."""
    tagtoenum_site(doc, "Bool")
    doc["constructors"].remove(table_entry(doc["constructors"], "True"))


@negative("V9.2", "tycons-unsorted", C5)
def _(doc, data):
    table = doc["tycons"]
    table[0], table[1] = table[1], table[0]


@negative("V9.2", "tycon-twice", C5)
def _(doc, data):
    doc["tycons"].insert(1, copy.deepcopy(doc["tycons"][1]))


@negative("V9.2", "tags-not-one-to-n", C5)
def _(doc, data):
    listing = table_entry(doc["tycons"], "TrName")["constructors"]
    assert listing[1]["id"]["name"] == "TrNameD"
    listing[1]["tag"] = 3


@negative("V9.2", "tycon-of-constructor-entry-missing", C5)
def _(doc, data):
    doc["tycons"].remove(table_entry(doc["tycons"], "Tuple2#"))


@negative("V9.2", "tycon-of-alternative-missing", C6)
def _(doc, data):
    doc["tycons"].remove(table_entry(doc["tycons"], "Int"))


@negative("V9.2", "listing-tag-zero", C5)
def _(doc, data):
    table_entry(doc["tycons"], "Module")["constructors"][0]["tag"] = 0


@negative("V9.2", "result-tycon-unknown-tycon", C4O1)
def _(doc, data):
    """M1: a result_tycon naming no tycons entry is refused under V9.2."""
    site = tagtoenum_site(doc, "Bool")
    site["result_tycon"] = tycon_id("ghc-internal", "GHC.Internal.Types", "Ordering")


@negative("V9.3", "tag-disagrees", C5)
def _(doc, data):
    table_entry(doc["constructors"], "TrNameS")["tag"] = 2


@negative("V9.3", "tycon-does-not-list-constructor", C6)
def _(doc, data):
    table_entry(doc["constructors"], "I#")["tycon"] = copy.deepcopy(table_entry(doc["constructors"], "D#")["tycon"])


@negative("V9.4", "unknown-lf", C6)
def _(doc, data):
    doc["externals"][0]["lf"] = "strict"


@negative("V9.4", "unknown-details", C6)
def _(doc, data):
    doc["externals"][0]["details"] = "wrapper"


@negative("V9.4", "missing-arity", C6)
def _(doc, data):
    del doc["externals"][0]["arity"]


@negative("V9.4", "arity-not-number", C6)
def _(doc, data):
    doc["externals"][0]["arity"] = "0"


@negative("V9.4", "extra-key", C6)
def _(doc, data):
    doc["externals"][0]["unfolding"] = "none"


# --------------------------------------------------------------------------
# Positive coverage of real documents

ALWAYS = ["V1.1", "V1.2", "V1.3", "V2.1", "V2.2", "V2.3", "V2.5", "V2.6", "V2.7", "V3.1", "V3.2", "V4.1", "V5.1", "V5.2", "V8.1"]
EXPR_RULES = {"con": "V6.2", "op": "V6.3", "case": "V6.4", "let": "V6.5", "let-no-escape": "V6.5"}


def exercises(doc):
    """The rules whose constructs occur in a valid document."""
    rules = set(ALWAYS)
    for _, node in walk(doc["bindings"]):
        if not isinstance(node, dict):
            continue
        if node.get("kind") == "closure":
            rules.add("V5.3")
            if node["free"]:
                rules.add("V4.2")
        elif node.get("kind") == "con":
            rules.add("V5.4")
        if isinstance(node.get("e"), str):
            rules.add("V6.1")
            if node["e"] in EXPR_RULES:
                rules.add(EXPR_RULES[node["e"]])
        if set(node) in ({"var"}, {"lit"}):
            rules.add("V7.1")
        if "l" in node:
            rules.add("V7.2")
        if node.get("entity") == "binding" and "ord" in node:
            rules.add("V3.4" if "unit" not in node else "V3.3")
    if doc["requires"]:
        rules.add("V2.4")
    if doc["externals"]:
        rules.update(["V4.3", "V9.4"])
    if doc["constructors"]:
        rules.update(["V9.1", "V9.3"])
    if doc["tycons"]:
        rules.add("V9.2")
    return rules


# --------------------------------------------------------------------------
# Build


def _sha256(data):
    return hashlib.sha256(data).hexdigest()


def real_documents():
    names = sorted(path.name for path in FIXTURES.glob("pos.*.json"))
    expected = sorted(doc for run in RUNS for doc in run["documents"])
    if names != expected or sorted(CAPTURES) != expected:
        raise SystemExit(f"real documents on disk {names} differ from PROVENANCE runs {expected}")
    real = {name: (FIXTURES / name).read_bytes() for name in names}
    for name, data in real.items():
        if _sha256(data) != CAPTURES[name]:
            raise SystemExit(f"{name} is not its frontend capture")
    return real


def _render(result, doc):
    if isinstance(result, bytes):
        return result
    return canonical.render(doc if result is None else result)


def build():
    """Return {file name: bytes} for every derived fixture, INDEX.json and PROVENANCE.json."""
    real = real_documents()
    out = {}
    index = {}

    def entry(rule):
        return index.setdefault(rule, {"negative": [], "positive": []})

    for name, data in real.items():
        findings = validate(data)
        if findings:
            raise SystemExit(f"real document {name} is refused: {findings[0]}")
        for rule in exercises(canonical.parse(data)):
            entry(rule)["positive"].append(name)

    for name, rule, base, make in SYNTHETIC:
        doc = canonical.parse(real[base])
        make(doc)
        data = canonical.render(doc)
        findings = validate(data)
        if data == real[base] or findings:
            raise SystemExit(f"synthetic positive {name} is not a valid change of {base}: {findings[:1]}")
        out[name] = data
        entry(rule)["positive"].append(name)

    for name, rule, base, make in NEGATIVES:
        doc = canonical.parse(real[base])
        data = _render(make(doc, real[base]), doc)
        findings = validate(data)
        if data == real[base] or not refused_only_for(rule, findings):
            rules = sorted({f.rule for f in findings})
            raise SystemExit(f"negative {name} gives rules {rules}, not [{rule}]: {findings[:3]}")
        if rule not in ("V1.1", "V1.3"):
            canonical.parse(data)
        if name in out:
            raise SystemExit(f"duplicate fixture name {name}")
        out[name] = data
        entry(rule)["negative"].append(name)

    for rule in index.values():
        rule["negative"].sort()
        rule["positive"].sort()
    out["INDEX.json"] = (json.dumps(index, indent=2, sort_keys=True) + "\n").encode("utf-8")

    provenance = {
        "command": COMMAND,
        "derived": "every other fixture is built by python3 -m jstg2.make_fixtures from these documents",
        "frontend": FRONTEND,
        "runs": [
            {
                "documents": {doc: {"capture_sha256": CAPTURES[doc], "fixture_sha256": _sha256(real[doc])} for doc in run["documents"]},
                "flags": run["flags"],
                "sources": {src: _sha256((ROOT / src).read_bytes()) for src in run["sources"]},
            }
            for run in RUNS
        ],
    }
    out["PROVENANCE.json"] = (json.dumps(provenance, indent=2, sort_keys=True) + "\n").encode("utf-8")
    return out


def _derived_on_disk():
    return {path.name for path in FIXTURES.iterdir() if path.is_file() and not path.name.startswith("pos.")}


def main(argv=None):
    args = sys.argv[1:] if argv is None else list(argv)
    if args not in ([], ["--check"]):
        print("usage: python3 -m jstg2.make_fixtures [--check]", file=sys.stderr)
        return 2
    out = build()
    stale = sorted(_derived_on_disk() - out.keys())
    if args == ["--check"]:
        differ = sorted(name for name, data in out.items() if not (FIXTURES / name).is_file() or (FIXTURES / name).read_bytes() != data)
        for name in differ + stale:
            print(f"fixture out of date: {name}", file=sys.stderr)
        return 1 if differ or stale else 0
    for name in stale:
        (FIXTURES / name).unlink()
    for name, data in out.items():
        (FIXTURES / name).write_bytes(data)
    print(f"wrote {len(out)} files ({len(NEGATIVES)} negative, {len(SYNTHETIC)} synthetic positive) to {FIXTURES}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
