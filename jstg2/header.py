# SPDX-License-Identifier: Apache-2.0
"""Header rules of docs/spec/JSTG-V2.md, kept in one place because they change
with the spec draft: V1.2 (top-level keys, format, version), V2.3 (opt_flags),
V2.4 (requires) and V2.6 (profile), and the map from a top-level key to the
rule of its section.

This is the governor's final header text of 2026-09-14:

- V1.2: the top-level keys are bindings, constructors, externals, format,
  interface, module, opt, opt_flags, producer, profile, requires, tycons, version.
- Revision 2: the producer writes version 2.1-draft; readers also accept
  pre-Revision-2 2.0-draft. V6.6 is enforced on both.
- Revision 3: readers also accept 2.2-draft. The empty-alts shape and the
  dead_end key are valid only on 2.2-draft (V6.4'c version gate).
- V2.3: opt_flags are the Show names of the GeneralFlags on in the module's
  effective flags; a validator checks shape, sorting and uniqueness only.
- V2.6: profile is exactly {jstg_abi, machine_model, profile_id, source_profile:
  string; word_bits: number}. jstg_abi is "jstg-" + version. A reader refuses a
  profile it was not built for: this one is built for jvm64 and 64-bit words.
- V2.7: interface is exactly {hash, imports}; a hash is 32 lowercase hex digits;
  imports are objects of exactly {hash, module}, sorted by module, no duplicates.

schemas/jstg-v2.schema.json at this pin predates profile and forbids unknown
top-level keys. The spec is normative where the two differ, so the validator
adds each key of SCHEMA_ADDED_KEYS to the schema's root as an unconstrained
property when the schema does not define it, and profile() checks V2.6 itself.
"""

from .finding import Finding

FORMAT = "jstg"
VERSION = "2.3-draft"
# Revision 2 (TE-6/OD-2): the producer writes VERSION; readers also accept
# pre-Revision-2 documents. V6.6 is enforced on both, so an old document
# with a tagToEnum# site is refused for the missing field, not the version.
# Revision 3 (SHOW-A1-SDR/EXPORT-A): readers also accept 2.2-draft.
# Revision 4 (W22A): readers also accept 2.3-draft, and the exporter
# slice writes it (Export.hs), so VERSION is 2.3-draft here.
ACCEPTED_VERSIONS = ("2.0-draft", "2.1-draft", "2.2-draft", "2.3-draft")
TOP_KEYS = frozenset(
    [
        "bindings",
        "constructors",
        "externals",
        "format",
        "interface",
        "module",
        "opt",
        "opt_flags",
        "producer",
        "profile",
        "requires",
        "tycons",
        "version",
    ]
)

PROFILE_TYPES = {"jstg_abi": str, "machine_model": str, "profile_id": str, "source_profile": str, "word_bits": int}
MACHINE_MODEL = "jvm64"
WORD_BITS = 64
SCHEMA_ADDED_KEYS = ("profile",)

# Header keys whose own rule a missing key also breaks.
HEADER_RULES = {
    "producer": "V2.1",
    "module": "V2.2",
    "opt": "V2.3",
    "opt_flags": "V2.3",
    "requires": "V2.4",
    "profile": "V2.6",
    "interface": "V2.7",
}

SECTION_RULES = dict(
    HEADER_RULES,
    bindings="V5.1",
    constructors="V9.1",
    tycons="V9.2",
    externals="V9.4",
)


def _pointer(key):
    return key.replace("~", "~0").replace("/", "~1")


def section_rule(key):
    """The rule owning a schema failure under top-level key (V1.2 for the document itself)."""
    return SECTION_RULES.get(key, "V1.2")


def top_level(doc):
    """V1.2 on a JSON object: exactly the top-level keys, format jstg, an accepted version.

    A missing header key is also reported under the rule that defines it."""
    findings = []
    for key in sorted(TOP_KEYS - doc.keys()):
        findings.append(Finding("V1.2", "#/" + key, f"missing top-level key {key!r}"))
        if key in HEADER_RULES:
            findings.append(Finding(HEADER_RULES[key], "#/" + key, f"{key} is missing"))
    for key in sorted(doc.keys() - TOP_KEYS):
        findings.append(Finding("V1.2", "#/" + _pointer(key), f"unknown top-level key {key!r}"))
    if "format" in doc and doc["format"] != FORMAT:
        findings.append(Finding("V1.2", "#/format", f"format is {doc['format']!r}, not {FORMAT!r}"))
    if "version" in doc and doc["version"] not in ACCEPTED_VERSIONS:
        findings.append(Finding("V1.2", "#/version", f"version {doc['version']!r} is not one of {', '.join(ACCEPTED_VERSIONS)}"))
    return findings


def profile(doc):
    """V2.6 on a document that passed V1.2."""
    value = doc["profile"]
    if not isinstance(value, dict):
        return [Finding("V2.6", "#/profile", "profile is an object")]
    findings = []
    for key in sorted(PROFILE_TYPES.keys() - value.keys()):
        findings.append(Finding("V2.6", "#/profile", f"profile is missing {key!r}"))
    for key in sorted(value.keys() - PROFILE_TYPES.keys()):
        findings.append(Finding("V2.6", "#/profile/" + _pointer(key), f"unknown profile key {key!r}"))
    for key, kind in PROFILE_TYPES.items():
        if key in value and type(value[key]) is not kind:
            findings.append(Finding("V2.6", "#/profile/" + key, f"{key} is a {'string' if kind is str else 'number'}"))
    expected = {"jstg_abi": "jstg-" + doc["version"], "machine_model": MACHINE_MODEL, "word_bits": WORD_BITS}
    for key, want in expected.items():
        if type(value.get(key)) is PROFILE_TYPES[key] and value[key] != want:
            findings.append(Finding("V2.6", "#/profile/" + key, f"{key} is {value[key]!r}; this reader is built for {want!r}"))
    return findings


HEX = frozenset("0123456789abcdef")


def _hash(value, path):
    if type(value) is str and len(value) == 32 and set(value) <= HEX:
        return []
    return [Finding("V2.7", path, "a hash is 32 lowercase hexadecimal digits")]


def interface(doc):
    """V2.7 on a document that passed V1.2."""
    value = doc["interface"]
    if not isinstance(value, dict) or set(value) != {"hash", "imports"}:
        return [Finding("V2.7", "#/interface", "interface is an object with exactly hash and imports")]
    findings = _hash(value["hash"], "#/interface/hash")
    imports = value["imports"]
    if not isinstance(imports, list):
        return findings + [Finding("V2.7", "#/interface/imports", "imports is an array")]
    names = []
    for k, entry in enumerate(imports):
        path = f"#/interface/imports/{k}"
        if not isinstance(entry, dict) or set(entry) != {"hash", "module"}:
            findings.append(Finding("V2.7", path, "an import is an object with exactly hash and module"))
            continue
        findings += _hash(entry["hash"], path + "/hash")
        if type(entry["module"]) is not str or not entry["module"]:
            findings.append(Finding("V2.7", path + "/module", "module is a non-empty string"))
            continue
        names.append(entry["module"])
    if len(names) == len(imports):
        findings += _sorted_unique(names, "#/interface/imports", "V2.7", "imports")
    return findings


def _sorted_unique(values, path, rule, what):
    findings = []
    for k in range(1, len(values)):
        if values[k] == values[k - 1]:
            findings.append(Finding(rule, f"{path}/{k}", f"{what} holds {values[k]!r} twice"))
        elif values[k] < values[k - 1]:
            findings.append(Finding(rule, f"{path}/{k}", f"{what} is not sorted: {values[k]!r} follows {values[k - 1]!r}"))
    return findings


def header(doc):
    """V2.3 and V2.4 beyond the schema, on a structurally valid document: sorted, no duplicates."""
    return _sorted_unique(doc["opt_flags"], "#/opt_flags", "V2.3", "opt_flags") + _sorted_unique(
        doc["requires"], "#/requires", "V2.4", "requires"
    )
