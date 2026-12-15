# SPDX-License-Identifier: Apache-2.0
"""Shared JSTG 2.3-draft closure fixtures (bindfixtures72).

Synthetic closure documents mirror the real pinned shape checked by
the hardened ``build_testsuite_closure`` validator: top-level
``format=jstg`` / ``version=2.3-draft``, a ``bindings`` list,
``module.name``/``module.unit`` taken from the ``CLOSURE_SPECS`` row,
and ``interface.hash`` (32 hex) with ``interface.imports``.  OOT
required-content markers become real binder ids, so the compact JSON
contains the marker substrings (``"name":"fromList"``, ``fromList1``,
...) as structured keys rather than appended trailing text.
"""
from __future__ import annotations

import hashlib
import json
from pathlib import Path

_PROFILE = {"jstg_abi": "jstg-2.3-draft", "machine_model": "jvm64",
            "profile_id": "stable-ghc-9.14",
            "source_profile": "stable-ghc-9.14", "word_bits": 64}
_PRODUCER = {"frontend": "ghc-jvm-frontend 0.1", "ghc": "9.14"}


def binder_name(needle: str) -> str:
    """Binder name carried by a required-content marker substring."""
    if needle.startswith('"name":"') and needle.endswith('"'):
        return needle[len('"name":"'):-1]
    return needle


def needles_by_file(oot_markers) -> dict[str, list[str]]:
    """Map each marked filename to its distinct marker substrings."""
    by_file: dict[str, list[str]] = {}
    for markers in oot_markers.values():
        for fname, needle in markers:
            found = by_file.setdefault(fname, [])
            if needle not in found:
                found.append(needle)
    return by_file


def _string_binding(module: str, unit: str, name: str) -> dict:
    return {"binder": {"exported": True,
                        "id": {"entity": "binding", "module": module,
                               "name": name, "ns": "v", "unit": unit},
                        "reps": ["addr"]},
            "bytes": name.encode("utf-8").hex(), "kind": "string"}


def closure_doc(spec, needles=()) -> dict:
    """One valid JSTG 2.3-draft document for a ``CLOSURE_SPECS`` row."""
    _out_name, unit, _src_rel, module = spec
    names: list[str] = []
    for needle in needles:
        name = binder_name(needle)
        if name not in names:
            names.append(name)
    bindings = [_string_binding(module, unit, name) for name in names]
    if not bindings:
        bindings = [_string_binding(module, unit, "$trModule")]
    digest = hashlib.sha256(f"{unit}/{module}".encode("utf-8")).hexdigest()
    return {"bindings": bindings, "constructors": [], "externals": [],
            "format": "jstg",
            "interface": {"hash": digest[:32], "imports": []},
            "module": {"name": module, "unit": unit},
            "opt": "-O1", "opt_flags": [], "producer": dict(_PRODUCER),
            "profile": dict(_PROFILE), "requires": [], "tycons": [],
            "version": "2.3-draft"}


def write_doc(path: Path, spec, needles=()) -> Path:
    """Write ``spec``'s document to ``path`` as compact sorted JSON."""
    path.parent.mkdir(parents=True, exist_ok=True)
    text = json.dumps(closure_doc(spec, needles),
                      separators=(",", ":"), sort_keys=True)
    path.write_text(text + "\n", encoding="utf-8")
    return path


def write_closure_tree(cdir: Path, specs, oot_markers) -> Path:
    """Write every spec document (with OOT markers) under ``cdir``."""
    by_file = needles_by_file(oot_markers)
    cdir.mkdir(parents=True, exist_ok=True)
    for spec in specs:
        write_doc(cdir / spec[0], spec, by_file.get(spec[0], ()))
    # The synthetic producer seals its output independently of the consumer.
    (cdir / ".frontend-documents").write_text("".join(
        f"{hashlib.sha256(path.read_bytes()).hexdigest()}  {path.name}\n"
        for path in sorted(cdir.glob("*.jstg.json"))), encoding="utf-8")
    return cdir


def make_oracle_lib(lib: Path, settings: str = "settings-v1\n") -> Path:
    """Oracle libdir carrying the ``settings`` + ``*.conf`` inputs the
    unified fingerprint hashes, mirroring a real pinned oracle."""
    lib.mkdir(parents=True, exist_ok=True)
    (lib / "settings").write_text(settings, encoding="utf-8")
    confd = lib / "package.conf.d"
    confd.mkdir(parents=True, exist_ok=True)
    (confd / "oracle.conf").write_text(
        "name: oracle\nversion: 9.14\n", encoding="utf-8")
    return lib


def module_from_hs_path(target: str) -> str:
    """Module name from the trailing capitalised path components."""
    parts: list[str] = []
    for part in reversed(Path(target).parts):
        name = part[:-3] if part.endswith(".hs") else part
        if name[:1].isupper():
            parts.append(name)
        else:
            break
    return ".".join(reversed(parts))


def emit_for_argv(argv, specs, oot_markers) -> None:
    """Fake-producer emission: one valid doc per ``.hs`` argv target."""
    out = Path(argv[argv.index("--jstg-out") + 1])
    by_file = needles_by_file(oot_markers)
    by_module = {spec[3]: spec for spec in specs}
    for target in argv:
        if not target.endswith(".hs"):
            continue
        module = module_from_hs_path(target)
        spec = by_module.get(module)
        if spec is None:
            spec = (module + ".jstg.json", "base-4.22.0.0", "", module)
        write_doc(out / (module + ".jstg.json"), spec,
                  by_file.get(spec[0], ()))


NUMERIC_VERSION = "9.14"
# One-line probe answer for fake stage1 producers. The product asks
# ``<exe> --numeric-version`` before any stamp/acceptance decision, so
# every stub must answer it explicitly (9.14) ahead of its existing
# generation code. The probe is not a generation invocation: it exits
# before any call counting, argv recording, settings mutation or
# emission, preserving the original generation producer call counts
# (including no-op hits) and failure/negative meaning.
NUMERIC_VERSION_GUARD = (
    "if sys.argv[1:]==['--numeric-version']: "
    "print('9.14');sys.exit(0)")


def make_version_stub(path: Path) -> Path:
    """Executable producer stub answering only ``--numeric-version``.

    For fixtures whose producer is never invoked for generation: the
    version probe gets ``9.14`` and any other invocation fails closed
    (exit 99) instead of silently emitting. A genuinely absent path
    stays absent at call sites that exercise the missing-producer
    refusal; this helper only writes a stub where one is intended.
    """
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text("#!/usr/bin/env python3\nimport sys\n"
                    + NUMERIC_VERSION_GUARD + "\n"
                    "sys.exit(99)\n", encoding="utf-8")
    path.chmod(0o755)
    return path


def emit_code() -> str:
    """Python snippet for fake stage1 producers: emit valid JSTG docs
    for every ``.hs`` target using this fixture and the real specs."""
    here = Path(__file__).resolve().parent
    scripts = here.parent.parent / "scripts"
    return ("import sys\n"
            + NUMERIC_VERSION_GUARD + "\n"
            f"sys.path.insert(0, {str(scripts)!r})\n"
            f"sys.path.insert(0, {str(here)!r})\n"
            "import build_testsuite_closure as _btc\n"
            "import closure_fixture72 as _fx\n"
            "_fx.emit_for_argv(sys.argv[1:], _btc.CLOSURE_SPECS, "
            "_btc.OOT_REQUIRED_CONTENT)\n")
