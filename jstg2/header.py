# SPDX-License-Identifier: Apache-2.0
"""Header rules of docs/spec/JSTG-V2.md, kept in one place because they change
with the spec draft: V1.2 (top-level keys, format, version), V2.3 (opt_flags),
V2.4 (requires) and V2.6 (profile), and the map from a top-level key to the
rule of its section.

This is the governor's final header text of 2026-09-14:

- V1.2: the top-level keys are bindings, constructors, externals, format,
  module, opt, opt_flags, producer, profile, requires, tycons, version.
- V2.3: opt_flags are the Show names of the GeneralFlags on in the module's
  effective flags; a validator checks shape, sorting and uniqueness only.
- V2.6: profile is exactly {jstg_abi, machine_model, profile_id, source_profile:
  string; word_bits: number}. jstg_abi is "jstg-" + version. A reader refuses a
  profile it was not built for: this one is built for jvm64 and 64-bit words.

schemas/jstg-v2.schema.json at this pin predates profile and forbids unknown
top-level keys. The spec is normative where the two differ, so the validator
adds each key of SCHEMA_ADDED_KEYS to the schema's root as an unconstrained
property when the schema does not define it, and profile() checks V2.6 itself.
"""

from .finding import Finding

FORMAT = "jstg"
VERSION = "2.0-draft"
TOP_KEYS = frozenset(
    [
        "bindings",
        "constructors",
        "externals",
        "format",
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
    """V1.2 on a JSON object: exactly the top-level keys, format jstg, version 2.0-draft.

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
    if "version" in doc and doc["version"] != VERSION:
        findings.append(Finding("V1.2", "#/version", f"version {doc['version']!r} is not {VERSION!r}"))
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
