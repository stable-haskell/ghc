#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""demo_bootlib_index: build + validate the demo boot-library snapshot.

The demo driver compiles the user's source fresh every run and links it
against a prebuilt, validated boot-library closure (``base`` ``IO`` /
``Prelude`` JSTG documents). This tool installs that closure as a
snapshot directory ``DIR`` holding ``DIR/docs/<basename>`` copies plus
``DIR/bootlib.index.json``, and re-verifies it on demand. A missing,
changed, unvalidated, or main-program document fails closed; the driver
then refuses instead of substituting any cached program artifact.

Every document in the closure must be a library document that the
existing JSTG validator (``python -m jstg2``) accepts. A sha256 match
alone is never validation: ``build`` runs the validator over each
installed copy's bytes and refuses on any validator failure.

Index file schema (schema 1). A JSON object with exactly these keys::

    {
      "schema": 1,
      "profile": {"ghc_version": "<pinned GHC version>",
                  "ghc_src": "<pinned GHC source path>",
                  "frontend": "<pinned frontend tool path>",
                  "frontend_sha256": "<hex sha256 of the tool file>",
                  "jstg_abi": "<pinned JSTG ABI>"},
      "docs": [{"path": "<doc path relative to the index parent>",
                "sha256": "<hex sha256 of the installed doc bytes>"},
               ...]
    }

``build`` copies every docs-list entry into ``DIR/docs/<basename>``,
runs ``python -m jstg2`` over every installed copy (working directory
``--jstg2-home`` when given, else the repository root), refuses any
doc whose JSTG declares module ``Main`` (inspected from the real
``module`` JSON field; a doc carrying the ``:Main.main`` root-main
entry binder is likewise a main-program document), refuses any doc
whose ``profile.jstg_abi`` or ``producer.ghc`` differs from the pinned
``--jstg-abi`` / ``--ghc-version``, and writes the index. Stored doc
paths are relative to the index file's parent directory, so an
installed tree validates after a plain copy to ``PREFIX``.
``build`` fingerprints every installed doc at load and re-hashes
every doc after all validator and pin checks pass; any drift means
the validated bytes are gone, so the build is refused with rc 2 and
leaves no index and no receipt behind.

``validate`` re-verifies per-doc presence and sha256 (relative paths
resolved against the index parent), and requires ``schema == 1``, a
non-empty docs list, and all profile keys present. Exit 0 means valid,
1 means invalid; it never raises.

Validation receipts (schema 1). After a successful ``build`` the tool
additionally writes ``<snapshot>/validation-receipt.json`` (atomic:
temporary file plus ``os.replace``). A receipt is a JSON object with
exactly these keys::

    {
      "schema": 1,
      "index_sha256": "<hex sha256 of the index file bytes>",
      "profile": {<copy of the index profile block>},
      "frontend": {"path": "<pinned frontend path>",
                   "sha256": "<hex sha256 of the frontend tool>"},
      "docs": [{"path": "<doc path as built>",
                "sha256": "<hex sha256 of the doc bytes>"}, ...],
      "validator": {"files": {"jstg2/__init__.py": "<hex>",
                              "jstg2/__main__.py": "<hex>",
                              "jstg2/validate.py": "<hex>",
                              "jstg2/canonical.py": "<hex>",
                              "jstg2/header.py": "<hex>",
                              "jstg2/finding.py": "<hex>",
                              "schemas/jstg-v2.schema.json": "<hex>"}},
      "interpreter": {"executable": "<resolved sys.executable>",
                      "version": "<sys.version>"},
      "jsonschema": {"version": "<distribution version>",
                     "module": "<resolved jsonschema module file>",
                     "closure": [{"name": "<dist name>",
                                  "version": "<dist version>",
                                  "origin": "<resolved origin file>"},
                                 ...],
                     "uninstalled": ["<canonical dist name>", ...]}
    }

``docs`` is in canonical sorted-by-path order, so every docs-list feed
order (``-j1`` vs ``-j8`` vs reversed) mints byte-identical index bytes.
``validator.files`` binds every
``jstg2/*.py`` module the validator loads (``__init__``,
``__main__``, ``validate``, ``canonical``, ``header``, ``finding``,
resolved from the same validator home the validator subprocess runs
in, never a guessed path) plus the schema the validator reads, as
validator-home-relative paths (never absolute) so an installed or
relocated tree still matches by relative path plus hash. Validator
files and the schema are content-hashed, never store-gated.
``jsonschema.closure`` binds the complete resolved runtime closure:
a breadth-first walk from ``jsonschema`` over installed
distributions, following every ``requires`` entry including
``;``-gated ones (markers are never evaluated; installed presence is
over-approximated), each reached distribution by name, version, and
resolved origin file, sorted for determinism. ``jsonschema.uninstalled``
is the sorted canonical names of required-but-uninstalled
distributions, so a presence flip is a mismatch. The closure walk is
cycle-safe (seen-set) and capped (fail closed past the cap). The
receipt is opportunistic, never blocking: it is written only when
every interpreter-plus-closure origin (the interpreter, jsonschema,
and its closure distributions) resolves under ``/nix/store``;
otherwise the refusal is logged (naming the offending origin), any
previous receipt is preserved untouched, and the build still succeeds
with rc 0. A receipt never blesses a sha256 match alone: ``reuse``
fails closed on any unknown schema or missing key.

``reuse --index INDEX --receipt RECEIPT --frontend PATH
[--validator-home DIR]`` re-checks a minted receipt against current
reality and prints exactly one line: ``receipt: FRESH (N docs)`` with
exit 0 iff the index sha, the ordered doc list (bytes on disk,
resolved against the index parent), the profile block, the current
frontend bytes (``--frontend`` hashed live; the install path may
differ but the bytes must equal the receipt sha; the receipt's
recorded frontend path is never read), the validator files plus
schema, the interpreter identity, and the jsonschema binding all
exactly match; otherwise ``receipt: STALE (<class>: <detail>)`` with
exit 1, naming the first mismatch class (receipt, index, docs,
profile, frontend, validator, interpreter, jsonschema). It never
raises and never writes. The receipt carries the same trust as the
index: ``reuse`` proves nothing changed since the receipt was minted;
only ``build`` (full re-validation) may mint one. ``build`` captures
validator, interpreter, and closure identity before validation and
re-captures after; any delta refuses with rc 2, and the receipt
records the mutually-equal values.

There is deliberately no migration path: carried snapshots earn
receipts only via one full validation. Exact bindings or full
validation, nothing in between: carried evidence (hashes plus
provenance versions) cannot bind the exact interpreter and
dependency bytes, and matching versions against current origins
cannot prove the accepted run used those bytes, so minting a receipt
without re-running the validator would bless an unproven closure.

Note [Deterministic boot index]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
``build`` mints ``bootlib.index.json`` with ``docs`` rows sorted by path
(canonical sorted index) and rendered with sorted JSON keys, so the index
bytes and their sha256 are identical for every docs-list feed order:
``-j1`` sequential, ``-j8`` parallel sharded, or reversed. No wall-clock
enters the artifact (no timestamps are recorded anywhere); no new CLI
flag selects any of this. Downstream ``boot-archive-manifest.json``
preserves index order, so it inherits the canonical order, and
``boot-archive.jar`` assembly (``Main.writeJar``/``JarAsm``: ``TreeMap``
order plus fixed ``ENTRY_TIME``) is likewise schedule-blind.

Usage:
  demo_bootlib_index.py build --docs-list LIST --snapshot-dir DIR \\
      --ghc-version V --ghc-src PATH --frontend PATH --jstg-abi ABI \\
      [--out INDEX] [--jstg2-home DIR]
  demo_bootlib_index.py validate --index INDEX
  demo_bootlib_index.py reuse --index INDEX --receipt RECEIPT \\
      --frontend PATH [--validator-home DIR]
"""
from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

SCHEMA = 1
PROFILE_KEYS = ("ghc_version", "ghc_src", "frontend", "frontend_sha256", "jstg_abi")

RECEIPT_SCHEMA = 1
RECEIPT_NAME = "validation-receipt.json"
RECEIPT_KEYS = (
    "schema",
    "index_sha256",
    "profile",
    "frontend",
    "docs",
    "validator",
    "interpreter",
    "jsonschema",
)
# Immutable-closure root for the interpreter plus the resolved
# jsonschema dependency closure. Production value is always /nix/store.
_NIX_STORE = "/nix/store"
# Cap on distributions visited by the jsonschema closure walk. Past
# the cap the binding fails closed (unknowable, never truncated).
_CLOSURE_CAP = 200

# The jstg2 modules the validator loads for `python -m jstg2 DOC`:
# __main__ imports .validate, which imports .canonical, .header, and
# .finding (plus the package __init__ on every import).
VALIDATOR_MODULES = (
    "__init__.py",
    "__main__.py",
    "validate.py",
    "canonical.py",
    "header.py",
    "finding.py",
)
SCHEMA_REL = "schemas/jstg-v2.schema.json"

# This script lives at <repo>/scripts/demo_bootlib_index.py; the jstg2
# package lives at <repo>/jstg2 and runs as `python -m jstg2` from <repo>.
REPO_ROOT = Path(__file__).resolve().parent.parent


def _sha256(path: Path) -> str:
    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        for chunk in iter(lambda: handle.read(65536), b""):
            digest.update(chunk)
    return digest.hexdigest()


def _run_jstg_validator(doc: Path, jstg2_home: str | None) -> tuple[bool, str]:
    """Accept a doc only when `python -m jstg2 DOC` exits 0 on its bytes."""
    try:
        proc = subprocess.run(
            [sys.executable, "-m", "jstg2", str(doc)],
            cwd=jstg2_home or REPO_ROOT,
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            text=True,
            timeout=300,
        )
    except (OSError, subprocess.SubprocessError) as exc:
        return False, f"validator did not run: {exc}"
    if proc.returncode != 0:
        report = proc.stdout.strip() or f"exit {proc.returncode}"
        return False, f"validator refused (rc={proc.returncode}): {report}"
    return True, ""


def _main_program_reason(doc: object) -> str | None:
    """Why a parsed JSTG document is a main-program document, else None.

    Inspects actual JSTG fields: the document ``module`` (``Main`` in a
    program unit is the program module, spec JSTG-V2 §2/V3.2) and the
    top-level binder identities (the ``:Main.main`` root-main entry GHC
    inserts into the main module).
    """
    if not isinstance(doc, dict):
        return None
    module = doc.get("module")
    if isinstance(module, dict) and module.get("name") == "Main":
        return 'module.name is "Main"'
    bindings = doc.get("bindings")
    if not isinstance(bindings, list):
        return None
    for item in bindings:
        if not isinstance(item, dict):
            continue
        if item.get("kind") == "string":
            binders = [item.get("binder")]
        else:
            binds = item.get("binds")
            if not isinstance(binds, list):
                continue
            binders = [b.get("binder") for b in binds if isinstance(b, dict)]
        for binder in binders:
            if not isinstance(binder, dict):
                continue
            ident = binder.get("id")
            if (
                isinstance(ident, dict)
                and ident.get("entity") == "binding"
                and ident.get("unit") == "main"
                and ident.get("module") == ":Main"
                and ident.get("name") == "main"
                and ident.get("ns") == "v"
                and "ord" not in ident
                and "parent" not in ident
            ):
                return "root-main binder :Main.main present"
    return None


def _refuse(message: str) -> int:
    print(f"demo_bootlib_index: {message}", file=sys.stderr)
    return 2


def build(args: argparse.Namespace) -> int:
    try:
        names = [
            line.strip()
            for line in Path(args.docs_list).read_text(encoding="utf-8").splitlines()
            if line.strip()
        ]
    except OSError as exc:
        return _refuse(f"docs list unreadable: {exc}")
    if not names:
        return _refuse("docs list is empty; refusing empty library")
    # Duplicate install basenames (same file listed twice, or via two
    # spellings) would mint duplicate index rows and inflate every
    # downstream docs_validated count; refuse before copying anything.
    seen_basenames: set[str] = set()
    for name in names:
        base_name = Path(name).name
        if base_name in seen_basenames:
            return _refuse(f"duplicate doc in docs list: {name}")
        seen_basenames.add(base_name)
    frontend = Path(args.frontend)
    if not frontend.is_file():
        return _refuse(f"frontend tool missing: {args.frontend}")
    try:
        frontend_sha = _sha256(frontend)
    except OSError as exc:
        return _refuse(f"frontend tool unreadable: {exc}")
    snapshot = Path(args.snapshot_dir)
    docs_dir = snapshot / "docs"
    try:
        docs_dir.mkdir(parents=True, exist_ok=True)
    except OSError as exc:
        return _refuse(f"cannot create {docs_dir}: {exc}")
    out = (
        Path(args.out)
        if getattr(args, "out", None)
        else (snapshot / "bootlib.index.json")
    )
    # Pass 1: install every doc, fingerprinting each installed copy at load.
    installed: list[tuple[str, Path]] = []
    copied: list[Path] = []
    load_hashes: list[str] = []
    for name in names:
        src = Path(name)
        if not src.is_file():
            return _refuse(f"doc missing: {name}")
        dest = docs_dir / src.name
        if dest.exists():
            if dest.resolve() != src.resolve():
                return _refuse(f"basename collision in {docs_dir}: {src.name}")
        else:
            try:
                shutil.copyfile(src, dest)
            except OSError as exc:
                return _refuse(f"cannot install {name}: {exc}")
            copied.append(dest)
        installed.append((name, dest))
        try:
            load_hashes.append(_sha256(dest))
        except OSError as exc:
            for stale in copied:
                try:
                    stale.unlink()
                except OSError:
                    pass
            return _refuse(f"cannot hash installed {name}: {exc}")

    def fail(message: str) -> int:
        # A refused build leaves no index and no installed copies behind.
        for stale in copied:
            try:
                stale.unlink()
            except OSError:
                pass
        return _refuse(message)

    # Identity BEFORE validation: validator files, interpreter, and the
    # full jsonschema closure. Re-captured after validation; any delta
    # refuses, so the receipt binds the bytes that actually validated.
    validator_home = _validator_home_for(args.jstg2_home)
    identity_before, identity_reason = _capture_identity_bundle(validator_home)
    if identity_before is None:
        return fail(
            f"validator identity unknowable before validation: {identity_reason}"
        )

    # Pass 2: validate every installed copy with the existing validator.
    failures: list[str] = []
    for name, dest in installed:
        ok, report = _run_jstg_validator(dest.resolve(), args.jstg2_home)
        if not ok:
            failures.append(f"{name}: {report}")
    if failures:
        for stale in copied:
            try:
                stale.unlink()
            except OSError:
                pass
        for failure in failures:
            print(f"demo_bootlib_index: {failure}", file=sys.stderr)
        return 2
    # Pass 3: refuse main-program documents and pin mismatches, record hashes.
    rows = []
    for name, dest in installed:
        try:
            parsed = json.loads(dest.read_bytes().decode("utf-8"))
        except (OSError, ValueError) as exc:
            return fail(f"{name}: doc unreadable after validation: {exc}")
        reason = _main_program_reason(parsed)
        if reason is not None:
            return fail(f"{name}: main-program document refused ({reason})")
        profile = parsed.get("profile") if isinstance(parsed, dict) else None
        abi = profile.get("jstg_abi") if isinstance(profile, dict) else None
        if abi != args.jstg_abi:
            return fail(
                f"{name}: profile.jstg_abi {abi!r} != pinned {args.jstg_abi!r}"
            )
        producer = parsed.get("producer") if isinstance(parsed, dict) else None
        ghc = producer.get("ghc") if isinstance(producer, dict) else None
        if ghc != args.ghc_version:
            return fail(f"{name}: producer.ghc {ghc!r} != pinned {args.ghc_version!r}")
        try:
            rel = os.path.relpath(dest.resolve(), out.resolve().parent)
        except (OSError, ValueError) as exc:
            return fail(f"{name}: cannot relativize against index: {exc}")
        rows.append({"path": rel, "sha256": _sha256(dest)})
    # Canonical index order (see Note [Deterministic boot index] in the
    # module docstring): rows sort by path, so the minted index bytes and
    # their sha256 are identical for every docs-list feed order (-j1 vs
    # -j8 vs reversed). Install/drift fingerprints above stay positional;
    # only the minted artifact is canonical.
    rows.sort(key=lambda row: row["path"])
    # Pass 4: re-hash every installed copy AFTER all validator and pin
    # checks. Any drift since load means the validated bytes are gone.
    after_hashes: list[str] = []
    for name, dest in installed:
        try:
            after_hashes.append(_sha256(dest))
        except OSError as exc:
            return fail(f"{name}: doc unreadable after validation: {exc}")
    if not _fingerprints_equal(load_hashes, after_hashes):
        return fail("docs mutated during validation; refusing")
    # Pass 5: re-capture validator/interpreter/closure identity AFTER
    # all validator and pin checks. Any delta since BEFORE means the
    # accepted run's identity is unproven, so refuse with rc 2 and
    # leave no index and no receipt behind.
    identity_after, identity_reason = _capture_identity_bundle(validator_home)
    if identity_after is None:
        return fail(
            f"validator identity unknowable after validation: {identity_reason}"
        )
    identities_match, identity_detail = _identity_bundles_equal(
        identity_before, identity_after
    )
    if not identities_match:
        return fail(f"{identity_detail}; refusing")
    index = {
        "schema": SCHEMA,
        "profile": {
            "ghc_version": args.ghc_version,
            "ghc_src": args.ghc_src,
            "frontend": args.frontend,
            "frontend_sha256": frontend_sha,
            "jstg_abi": args.jstg_abi,
        },
        "docs": rows,
    }
    try:
        out.parent.mkdir(parents=True, exist_ok=True)
        out.write_text(
            json.dumps(index, indent=1, sort_keys=True) + "\n", encoding="utf-8"
        )
    except OSError as exc:
        return _refuse(f"cannot write {out}: {exc}")
    print(f"demo_bootlib_index: wrote {out} ({len(rows)} docs)")
    # The receipt is opportunistic: a refusal is logged but never fails
    # the build, so the return code is deliberately ignored here. The
    # receipt records the mutually-equal before/after identity values.
    _publish_build_receipt(
        snapshot=snapshot,
        index_path=out,
        profile=index["profile"],
        rows=rows,
        validator_home=validator_home,
        identity=identity_before,
    )
    return 0


def _invalid(message: str) -> None:
    print(f"demo_bootlib_index: INVALID {message}", file=sys.stderr)


def validate(args: argparse.Namespace) -> int:
    try:
        return _validate(args)
    except Exception as exc:  # never a traceback: invalid, not a crash
        _invalid(f"{args.index}: {exc}")
        return 1


def _validate(args: argparse.Namespace) -> int:
    try:
        index = json.loads(Path(args.index).read_text(encoding="utf-8"))
    except (OSError, ValueError) as exc:
        _invalid(f"index unreadable: {exc}")
        return 1
    if not isinstance(index, dict) or index.get("schema") != SCHEMA:
        _invalid(f"unknown schema (want {SCHEMA})")
        return 1
    profile = index.get("profile")
    if not isinstance(profile, dict) or any(
        k not in profile for k in PROFILE_KEYS
    ):
        _invalid("profile keys missing")
        return 1
    rows = index.get("docs")
    if not isinstance(rows, list) or not rows:
        _invalid("empty docs list")
        return 1
    base = Path(args.index).resolve().parent
    bad = 0
    for row in rows:
        if not isinstance(row, dict):
            _invalid("malformed doc row")
            bad += 1
            continue
        label = str(row.get("path", "?"))
        candidate = Path(label)
        if candidate.is_absolute():
            _invalid(f"{label} absolute path refuses (index paths are relative)")
            bad += 1
            continue
        path = base / candidate
        if not path.is_file():
            _invalid(f"{label} missing")
            bad += 1
            continue
        try:
            digest = _sha256(path)
        except OSError:
            _invalid(f"{label} unreadable")
            bad += 1
            continue
        if digest != row.get("sha256"):
            _invalid(f"{label} hash mismatch")
            bad += 1
    if bad:
        _invalid(f"{bad} of {len(rows)} docs bad")
        return 1
    print(f"demo_bootlib_index: valid ({len(rows)} docs)")
    return 0


def _abspath(path: str | Path) -> str:
    """A resolved absolute path string for origin identity."""
    return os.path.realpath(os.path.abspath(path))


def _under_nix_store(path: str | Path) -> bool:
    """True iff a path resolves under the immutable-closure root."""
    try:
        resolved = os.path.realpath(os.path.abspath(path))
    except OSError:
        return False
    root = _NIX_STORE.rstrip(os.sep) or os.sep
    prefix = root if root == os.sep else root + os.sep
    return resolved == root or resolved.startswith(prefix)


def _one_line(value: object) -> str:
    """Collapse a value to a single line for one-line verdicts."""
    return " ".join(str(value).split())


def _validator_home_for(jstg2_home: str | None) -> Path:
    """The validator home: the same directory the validator runs in."""
    return Path(jstg2_home) if jstg2_home else REPO_ROOT


def _validator_file_origins(home: Path) -> tuple[dict[str, Path], str]:
    """Validator-owned files as {home-relative path: candidate path}."""
    found: dict[str, Path] = {}
    for module in VALIDATOR_MODULES:
        candidate = home / "jstg2" / module
        if not candidate.is_file():
            return {}, f"validator file missing: {candidate}"
        found[f"jstg2/{module}"] = candidate
    schema = home / SCHEMA_REL
    if not schema.is_file():
        return {}, f"validator schema missing: {schema}"
    found[SCHEMA_REL] = schema
    return found, ""


def _fingerprints_equal(before: list[str], after: list[str]) -> bool:
    """True iff two ordered doc-hash lists are identical (mutation check)."""
    return len(before) == len(after) and all(
        first == second for first, second in zip(before, after)
    )


_REQ_NAME = re.compile(r"\s*([A-Za-z0-9_.\-]+)")
# Precompiled (was inline re.sub calls on every distribution-name lookup;
# one pattern serves both the "-" and "_" canonical spellings).
_CANON_SEP_RE = re.compile(r"[-_.]+")


def _canonical_dist_name(name: str) -> str:
    """Canonical distribution key: lower, runs of -_. collapsed to -."""
    return _CANON_SEP_RE.sub("-", name).lower()


def _dist_module_origin(dist, name: str) -> str | None:
    """Resolved origin file of a distribution's top-level module."""
    import importlib.util as importlib_util

    normalized = _CANON_SEP_RE.sub("_", name).lower()
    try:
        files = list(dist.files or [])
    except Exception:
        files = []
    tops: set[str] = set()
    for entry in files:
        first = str(entry).split("/")[0]
        if not first or first.startswith(".") or first == "__pycache__":
            continue
        if first.endswith((".dist-info", ".egg-info", ".egg")):
            continue
        tops.add(first)
    candidates = [normalized] if normalized in tops else []
    candidates.extend(sorted(tops - {normalized}))
    if normalized not in candidates:
        candidates.append(normalized)
    for candidate in candidates:
        try:
            spec = importlib_util.find_spec(candidate)
        except (ImportError, ValueError, AttributeError):
            continue
        if spec is None:
            continue
        origin = spec.origin
        if origin and origin != "namespace" and Path(origin).is_file():
            return _abspath(origin)
        locations = list(getattr(spec, "submodule_search_locations", None) or [])
        for location in locations:
            init = Path(location) / "__init__.py"
            if init.is_file():
                return _abspath(init)
    return None


def _gather_jsonschema_binding() -> tuple[dict | None, str]:
    """Current jsonschema binding, or (None, reason) when unknowable.

    Binds the complete resolved runtime closure: breadth-first from
    ``jsonschema`` over installed distributions, following every
    ``requires`` entry including ``;``-gated ones (markers are never
    evaluated; installed presence is over-approximated). Every reached
    installed distribution is recorded as {name, version, origin};
    every required-but-uninstalled name is recorded canonically in
    the sorted ``uninstalled`` list, so a presence flip mismatches.
    Cycle-safe via a seen-set; past ``_CLOSURE_CAP`` visits the
    binding fails closed. Shape: {"version", "module", "closure",
    "uninstalled"}; "closure" excludes the jsonschema root itself
    (bound by version/module) and is sorted by canonical name.
    """
    try:
        import jsonschema
    except ImportError as exc:
        return None, f"jsonschema not importable: {exc}"
    try:
        from importlib import metadata as md
    except ImportError as exc:
        return None, f"importlib.metadata unavailable: {exc}"
    try:
        version = md.version("jsonschema")
    except md.PackageNotFoundError as exc:
        return None, f"jsonschema distribution missing: {exc}"
    module_file = getattr(jsonschema, "__file__", None)
    if not module_file:
        return None, "jsonschema has no module file"
    try:
        root_requires = list(md.distribution("jsonschema").requires or [])
    except Exception as exc:
        return None, f"jsonschema metadata unreadable: {exc}"
    closure: list[dict[str, str]] = []
    by_canon: dict[str, dict[str, str]] = {}
    uninstalled: set[str] = set()
    seen: set[str] = set()
    seen.add(_canonical_dist_name("jsonschema"))
    queue: list[str] = []
    for req in root_requires:
        match = _REQ_NAME.match(req)
        if not match:
            continue
        name = match.group(1)
        canon = _canonical_dist_name(name)
        if canon in seen:
            continue
        seen.add(canon)
        queue.append(name)
    visits = 0
    head = 0
    # Index-pointer queue (was queue.pop(0), O(N) per visit): same BFS
    # visit order in amortized O(1) per visit.
    while head < len(queue):
        visits += 1
        if visits > _CLOSURE_CAP:
            return None, f"closure exceeds cap ({_CLOSURE_CAP})"
        name = queue[head]
        head += 1
        canon = _canonical_dist_name(name)
        try:
            dep_dist = md.distribution(name)
            dep_name = dep_dist.metadata["Name"]
            dep_version = dep_dist.version
        except md.PackageNotFoundError:
            uninstalled.add(canon)
            continue
        except Exception as exc:
            return None, f"metadata for {name} unreadable: {exc}"
        origin = _dist_module_origin(dep_dist, name)
        if origin is None:
            return None, f"origin for {name} unresolvable"
        if canon not in by_canon:
            entry = {"name": dep_name, "version": dep_version, "origin": origin}
            by_canon[canon] = entry
            closure.append(entry)
        try:
            sub_requires = list(dep_dist.requires or [])
        except Exception as exc:
            return None, f"metadata for {name} unreadable: {exc}"
        for req in sub_requires:
            match = _REQ_NAME.match(req)
            if not match:
                continue
            sub_name = match.group(1)
            sub_canon = _canonical_dist_name(sub_name)
            if sub_canon in seen:
                continue
            seen.add(sub_canon)
            queue.append(sub_name)
    closure.sort(
        key=lambda item: (
            _canonical_dist_name(item["name"]),
            item["name"],
            item["version"],
            item["origin"],
        )
    )
    return (
        {
            "version": version,
            "module": _abspath(module_file),
            "closure": closure,
            "uninstalled": sorted(uninstalled),
        },
        "",
    )


def _capture_validator_files(home: Path) -> tuple[dict[str, str] | None, str]:
    """Content hashes of the validator-owned files, or (None, reason)."""
    origins, reason = _validator_file_origins(home)
    if reason:
        return None, reason
    files: dict[str, str] = {}
    for rel, candidate in origins.items():
        try:
            files[rel] = _sha256(candidate)
        except OSError as exc:
            return None, f"validator file unreadable: {rel}: {exc}"
    return files, ""


def _capture_interpreter_identity() -> dict[str, str]:
    """Current interpreter identity (executable plus version)."""
    return {"executable": _abspath(sys.executable), "version": sys.version}


def _capture_identity_bundle(home: Path) -> tuple[dict | None, str]:
    """Validator files plus interpreter plus jsonschema closure, or refuse."""
    files, reason = _capture_validator_files(home)
    if files is None:
        return None, reason
    binding, reason = _gather_jsonschema_binding()
    if binding is None:
        return None, reason
    return (
        {
            "validator_files": files,
            "interpreter": _capture_interpreter_identity(),
            "jsonschema": binding,
        },
        "",
    )


def _identity_bundles_equal(before: dict, after: dict) -> tuple[bool, str]:
    """True iff two identity bundles are mutually equal (timing check).

    Compares validator file hashes, interpreter identity, and the full
    jsonschema binding (version, module, closure, uninstalled). Returns
    (False, detail) naming the first delta class.
    """
    if before.get("validator_files") != after.get("validator_files"):
        return False, "validator files mutated during validation"
    if before.get("interpreter") != after.get("interpreter"):
        return False, "interpreter mutated during validation"
    if before.get("jsonschema") != after.get("jsonschema"):
        return False, "jsonschema closure mutated during validation"
    return True, ""


def _collect_build_receipt(
    *,
    index_path: Path,
    profile: dict,
    rows: list,
    validator_home: Path,
    identity: dict | None = None,
) -> tuple[dict | None, str]:
    """Mint a build receipt, or (None, reason) when any binding refuses.

    When ``identity`` (a verified before/after bundle) is given, the
    receipt records those mutually-equal values instead of capturing
    a third time, closing the mint-time skew window.
    """
    if identity is None:
        bundle, reason = _capture_identity_bundle(validator_home)
        if bundle is None:
            return None, reason
        files = bundle["validator_files"]
        binding = bundle["jsonschema"]
        executable = bundle["interpreter"]["executable"]
        interp_version = bundle["interpreter"]["version"]
    else:
        try:
            files = identity["validator_files"]
            binding = identity["jsonschema"]
            executable = identity["interpreter"]["executable"]
            interp_version = identity["interpreter"]["version"]
        except (KeyError, TypeError) as exc:
            return None, f"identity bundle malformed: {exc}"
    # The store rule covers only the interpreter plus the resolved
    # jsonschema closure. Validator files and the schema live in the
    # workspace or an installed tree: they are content-hashed and
    # relocatable, never store-gated, so any fresh correct build can
    # mint a receipt.
    try:
        closure_origins = [dep["origin"] for dep in binding["closure"]]
        module_origin = binding["module"]
    except (KeyError, TypeError) as exc:
        return None, f"jsonschema binding malformed: {exc}"
    store_paths = [executable, module_origin] + closure_origins
    bad = sorted({path for path in store_paths if not _under_nix_store(path)})
    if bad:
        return None, "not under /nix/store: " + ", ".join(bad)
    try:
        index_sha = _sha256(index_path)
    except OSError as exc:
        return None, f"index unreadable: {exc}"
    receipt = {
        "schema": RECEIPT_SCHEMA,
        "index_sha256": index_sha,
        "profile": dict(profile),
        "frontend": {
            "path": profile["frontend"],
            "sha256": profile["frontend_sha256"],
        },
        "docs": [dict(row) for row in rows],
        "validator": {"files": files},
        "interpreter": {"executable": executable, "version": interp_version},
        "jsonschema": binding,
    }
    return receipt, ""


def _atomic_write_json(path: Path, payload: dict) -> None:
    """Write JSON atomically: temporary file in place plus os.replace."""
    path.parent.mkdir(parents=True, exist_ok=True)
    fd, tmp_name = tempfile.mkstemp(
        dir=str(path.parent), prefix=path.name + ".", suffix=".tmp"
    )
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as handle:
            handle.write(json.dumps(payload, indent=1, sort_keys=True) + "\n")
        os.replace(tmp_name, path)
    except BaseException:
        try:
            os.unlink(tmp_name)
        except OSError:
            pass
        raise


def _publish_build_receipt(
    *,
    snapshot: Path,
    index_path: Path,
    profile: dict,
    rows: list,
    validator_home: Path,
    identity: dict | None = None,
) -> int:
    """Write the build receipt; 2 when refused.

    A refusal writes nothing and preserves any previous receipt (and
    the index) untouched: only this invocation's own tmp file is ever
    removed, by the atomic writer itself.
    """
    dest = Path(snapshot) / RECEIPT_NAME
    receipt, reason = _collect_build_receipt(
        index_path=index_path,
        profile=profile,
        rows=rows,
        validator_home=validator_home,
        identity=identity,
    )
    if receipt is None:
        print(f"demo_bootlib_index: receipt refused: {reason}", file=sys.stderr)
        return 2
    try:
        _atomic_write_json(dest, receipt)
    except OSError as exc:
        print(
            f"demo_bootlib_index: receipt refused: cannot write {dest}: {exc}",
            file=sys.stderr,
        )
        return 2
    print(f"demo_bootlib_index: wrote {dest} ({len(rows)} docs)")
    return 0


def _reuse_check_parsed(
    receipt: object,
    index_arg: str,
    validator_home_arg: str | None,
    frontend_arg: str | None = None,
) -> tuple[bool, str]:
    """Fresh verdict for an already-parsed receipt object.

    This holds the single exact reuse binding: every receipt-shape,
    index, docs, profile, frontend, validator, interpreter, and
    jsonschema check lives here. Both the path-based ``_reuse_check``
    (which reads the receipt file) and the byte-consuming
    ``_reuse_check_bytes`` (which parses caller-held bytes, so a
    mutable receipt copy on disk cannot be swapped between read and
    verify) delegate here without reimplementation.
    """
    if not isinstance(receipt, dict) or receipt.get("schema") != RECEIPT_SCHEMA:
        return False, "receipt: STALE (receipt: unknown schema)"
    for key in RECEIPT_KEYS:
        if key not in receipt:
            return False, f"receipt: STALE (receipt: missing key: {key})"
    r_profile = receipt["profile"]
    r_frontend = receipt["frontend"]
    r_docs = receipt["docs"]
    r_validator = receipt["validator"]
    r_interpreter = receipt["interpreter"]
    r_jsonschema = receipt["jsonschema"]
    if (
        not isinstance(receipt["index_sha256"], str)
        or not isinstance(r_profile, dict)
        or not isinstance(r_frontend, dict)
        or not isinstance(r_docs, list)
        or not r_docs
        or not isinstance(r_validator, dict)
        or not isinstance(r_validator.get("files"), dict)
        or not isinstance(r_interpreter, dict)
        or not isinstance(r_jsonschema, dict)
        or not isinstance(r_jsonschema.get("closure"), list)
        or not isinstance(r_jsonschema.get("uninstalled"), list)
    ):
        return False, "receipt: STALE (receipt: malformed binding)"
    if r_frontend.get("path") != r_profile.get(
        "frontend"
    ) or r_frontend.get("sha256") != r_profile.get("frontend_sha256"):
        return False, "receipt: STALE (receipt: frontend differs from profile)"
    try:
        index_bytes = Path(index_arg).read_bytes()
    except OSError as exc:
        return False, f"receipt: STALE (index: unreadable: {_one_line(exc)})"
    if hashlib.sha256(index_bytes).hexdigest() != receipt["index_sha256"]:
        return False, "receipt: STALE (index: sha differs from receipt)"
    try:
        index = json.loads(index_bytes.decode("utf-8"))
    except ValueError:
        return False, "receipt: STALE (index: unparseable)"
    if not isinstance(index, dict):
        return False, "receipt: STALE (index: malformed)"
    if index.get("docs") != r_docs:
        return False, "receipt: STALE (docs: receipt docs differ from index)"
    base = Path(index_arg).resolve().parent
    for row in r_docs:
        if (
            not isinstance(row, dict)
            or not isinstance(row.get("path"), str)
            or not isinstance(row.get("sha256"), str)
        ):
            return False, "receipt: STALE (docs: receipt has malformed doc row)"
        label = row["path"]
        candidate = Path(label)
        if candidate.is_absolute():
            return False, f"receipt: STALE (docs: absolute path refuses: {_one_line(label)})"
        path = base / candidate
        if not path.is_file():
            return False, f"receipt: STALE (docs: missing: {_one_line(label)})"
        try:
            digest = _sha256(path)
        except OSError:
            return False, f"receipt: STALE (docs: unreadable: {_one_line(label)})"
        if digest != row["sha256"]:
            return (
                False,
                f"receipt: STALE (docs: hash mismatch: {_one_line(label)})",
            )
    if index.get("profile") != r_profile:
        return False, "receipt: STALE (profile: index profile differs from receipt)"
    # FRONTEND: hash the CURRENT binary live. The install path may
    # differ from the receipt's recorded path (never read it); the
    # bytes must equal the receipt sha.
    if not frontend_arg:
        return False, "receipt: STALE (frontend: no frontend path given)"
    current_frontend = Path(frontend_arg)
    if not current_frontend.is_file():
        return False, (
            f"receipt: STALE (frontend: missing: {_one_line(frontend_arg)})"
        )
    try:
        frontend_digest = _sha256(current_frontend)
    except OSError:
        return False, (
            f"receipt: STALE (frontend: unreadable: {_one_line(frontend_arg)})"
        )
    if frontend_digest != r_frontend.get("sha256"):
        return False, "receipt: STALE (frontend: bytes differ from receipt)"
    files = r_validator["files"]
    want_keys = {f"jstg2/{m}" for m in VALIDATOR_MODULES} | {SCHEMA_REL}
    if set(files.keys()) != want_keys:
        return False, "receipt: STALE (validator: key set differs from expected)"
    home = _validator_home_for(validator_home_arg)
    for rel, want in files.items():
        if not isinstance(rel, str) or not isinstance(want, str):
            return False, "receipt: STALE (validator: malformed file binding)"
        candidate = home / rel
        if not candidate.is_file():
            return False, f"receipt: STALE (validator: missing: {_one_line(rel)})"
        try:
            got = _sha256(candidate)
        except OSError:
            return False, f"receipt: STALE (validator: unreadable: {_one_line(rel)})"
        if got != want:
            return (
                False,
                f"receipt: STALE (validator: hash mismatch: {_one_line(rel)})",
            )
    if r_interpreter.get("executable") != _abspath(sys.executable):
        return False, "receipt: STALE (interpreter: executable differs from receipt)"
    if r_interpreter.get("version") != sys.version:
        return False, "receipt: STALE (interpreter: version differs from receipt)"
    binding, reason = _gather_jsonschema_binding()
    if binding is None:
        return False, f"receipt: STALE (jsonschema: unavailable: {_one_line(reason)})"
    if r_jsonschema.get("version") != binding["version"]:
        return False, "receipt: STALE (jsonschema: version differs from receipt)"
    if r_jsonschema.get("module") != binding["module"]:
        return False, "receipt: STALE (jsonschema: module differs from receipt)"
    if r_jsonschema.get("closure") != binding["closure"]:
        return False, "receipt: STALE (jsonschema: closure differs from receipt)"
    if r_jsonschema.get("uninstalled") != binding["uninstalled"]:
        return False, "receipt: STALE (jsonschema: uninstalled differs from receipt)"
    return True, f"receipt: FRESH ({len(r_docs)} docs)"


def _reuse_check(
    index_arg: str,
    receipt_arg: str,
    validator_home_arg: str | None,
    frontend_arg: str | None = None,
) -> tuple[bool, str]:
    """Fresh verdict for a receipt; (False, one-line STALE reason) else.

    ``frontend_arg`` is the CURRENT frontend tool path to hash live;
    the receipt's recorded frontend path is never read (installs
    relocate; bytes must match).
    """
    try:
        receipt = json.loads(Path(receipt_arg).read_text(encoding="utf-8"))
    except (OSError, ValueError) as exc:
        return False, f"receipt: STALE (receipt: unreadable: {_one_line(exc)})"
    return _reuse_check_parsed(receipt, index_arg, validator_home_arg, frontend_arg)


def _reuse_check_bytes(
    index_arg: str,
    receipt_bytes: bytes,
    validator_home_arg: str | None,
    frontend_arg: str | None = None,
) -> tuple[bool, str]:
    """Fresh verdict for caller-held receipt bytes; same binding as paths.

    Parses exactly the given bytes (no filesystem read for the
    receipt itself) and applies the single ``_reuse_check_parsed``
    binding, so the FRESH verdict always describes these bytes. A
    caller that pins these bytes (hash plus parse plus output use)
    is immune to a same-user replacement of any receipt file or
    temporary copy after the snapshot read.
    """
    if not isinstance(receipt_bytes, (bytes, bytearray)):
        return False, "receipt: STALE (receipt: unreadable: not bytes)"
    try:
        receipt = json.loads(bytes(receipt_bytes).decode("utf-8"))
    except (OSError, ValueError) as exc:
        return False, f"receipt: STALE (receipt: unreadable: {_one_line(exc)})"
    return _reuse_check_parsed(receipt, index_arg, validator_home_arg, frontend_arg)


def reuse(args: argparse.Namespace) -> int:
    try:
        fresh, line = _reuse_check(
            args.index,
            args.receipt,
            getattr(args, "validator_home", None),
            getattr(args, "frontend", None),
        )
    except Exception as exc:  # never a traceback: stale, not a crash
        print(f"receipt: STALE (receipt: {_one_line(exc)})")
        return 1
    print(line)
    return 0 if fresh else 1


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(prog="demo_bootlib_index")
    sub = parser.add_subparsers(dest="cmd", required=True)
    b = sub.add_parser("build")
    b.add_argument("--docs-list", required=True)
    b.add_argument("--snapshot-dir", required=True)
    b.add_argument("--ghc-version", required=True)
    b.add_argument("--ghc-src", required=True)
    b.add_argument("--frontend", required=True)
    b.add_argument("--jstg-abi", required=True)
    b.add_argument("--out", default=None)
    b.add_argument("--jstg2-home", default=None)
    v = sub.add_parser("validate")
    v.add_argument("--index", required=True)
    r = sub.add_parser("reuse")
    r.add_argument("--index", required=True)
    r.add_argument("--receipt", required=True)
    r.add_argument("--frontend", required=True)
    r.add_argument("--validator-home", default=None)
    args = parser.parse_args(argv)
    if args.cmd == "build":
        return build(args)
    if args.cmd == "validate":
        return validate(args)
    return reuse(args)


if __name__ == "__main__":
    sys.exit(main())
